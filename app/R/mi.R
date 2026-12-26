# 多重插補（multiple imputation；mice：Buuren & Groothuis-Oudshoorn, 2011）
#
# 在清理模式開啟後，迴歸類分析（線性、邏輯斯迴歸、調節、中介 Baron & Kenny）與 t 檢定、單因子變異數分析、
# 相關分析，會在原本的完全資料分析之後加上多重插補結果，並與完全資料分析並列（吳明燁、周玉慧，2009）。
# 插補模型包含分析用到的所有變項與使用者指定的輔助變項（劉正山、蘇毓淞，2015）；
# 連續變項用預測平均數配對（pmm），二分類別用邏輯斯迴歸，多分類別用多項式邏輯斯迴歸。
# 結果以 Rubin（1987）法則合併；自由度採 Barnard 與 Rubin（1999）的小樣本校正；多參數檢定用 D1（Li et al., 1991）。
#
# o（分析選項）：mi_on、mi_m（插補次數，預設 20）、mi_aux（輔助變項）

MI_SEED <- 20240601
MI_ANALYSES <- c("lm", "logit", "ologit", "mod", "med", "ttest", "paired", "anova", "anova2", "ancova", "chisq", "cor", "desc", "bg")
MI_CACHE <- new.env()

mi_is_cat <- function(v, ctx) !is.null(ctx$vtype[[v]]) && !identical(ctx$vtype[[v]], "cont")

# 插補（同樣的資料與設定只算一次）
mi_impute <- function(ctx, vars, o) {
  vars <- unique(c(vars, intersect(o$mi_aux %||% character(), names(ctx$dat))))
  vars <- intersect(vars, names(ctx$dat))
  if (length(vars) < 2) stop(T_("只有一個變項時沒有可以用來預測遺漏值的資訊；請多放幾個變項，或在清理模式的多重插補設定中加入輔助變項。"))
  m <- as.integer(o$mi_m %||% 20); if (is.na(m) || m < 2) m <- 20
  df <- as.data.frame(lapply(vars, function(v) {
    x <- ctx$dat[[v]]
    if (mi_is_cat(v, ctx)) factor(as.character(x), levels = var_levels(x, v, ctx$meta)$value) else suppressWarnings(as.numeric(x))
  }), stringsAsFactors = FALSE)
  names(df) <- paste0("v", seq_along(vars))
  key <- paste(c(vars, m, nrow(df), vapply(df, function(x) paste(sum(is.na(x)), if (is.factor(x)) paste(table(x), collapse = ",") else round(sum(x, na.rm = TRUE), 6)), "")), collapse = "|")
  hit <- MI_CACHE[[key]]
  if (!is.null(hit)) return(hit)
  miss <- colSums(is.na(df))
  imps <- if (!any(miss > 0)) replicate(m, df, simplify = FALSE) else {
    meth <- mice::make.method(df)
    imp <- suppressWarnings(mice::mice(df, m = m, maxit = 10, method = meth, printFlag = FALSE, seed = MI_SEED))
    lapply(seq_len(m), function(i) mice::complete(imp, i))
  }
  res <- list(imps = imps, vars = vars, map = stats::setNames(names(df), vars), miss = stats::setNames(miss, vars),
              n = nrow(df), m = m, n_cc = sum(stats::complete.cases(df)))
  if (length(ls(MI_CACHE)) > 20) rm(list = ls(MI_CACHE), envir = MI_CACHE)
  MI_CACHE[[key]] <- res
  res
}

# 遺漏值與插補摘要
mi_summary_table <- function(mi, ctx, used) {
  used <- intersect(used, mi$vars)
  aux <- setdiff(mi$vars, used)
  rows <- lapply(mi$vars, function(v) {
    k <- mi$miss[[v]]
    c(lab(v, ctx), if (v %in% aux) T_("輔助變項") else T_("分析變項"), format(k), fmt(100 * k / mi$n, 1),
      if (mi_is_cat(v, ctx)) T_("邏輯斯迴歸") else "pmm")
  })
  df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  df[[5]][mi$miss == 0] <- "—"
  apa_table(T_("遺漏值與多重插補摘要"), df,
    labels = c(T_("變項"), T_("用途"), T_("遺漏數"), T_("遺漏比例（%）"), T_("插補方法")),
    notes = c(sprintf(T_("<i>N</i> = %d，所有變項都沒有遺漏的完整樣本為 %d 人（%s%%）。插補 %d 次（mice，每次 10 次迭代），以 Rubin（1987）法則合併。"),
                      mi$n, mi$n_cc, fmt(100 * mi$n_cc / mi$n, 1), mi$m),
              T_("pmm 為預測平均數配對（連續變項）；類別變項以邏輯斯迴歸（二分）或多項式邏輯斯迴歸（多分）插補。多重插補假設資料為隨機遺漏（MAR）：遺漏與否只和已觀察到的變項有關；加入與遺漏有關的輔助變項可使此假設更合理（劉正山、蘇毓淞，2015）。")),
    writeup = {
      mx <- which.max(mi$miss)
      wu_par(sprintf(T_("本研究的有效樣本共 %d 人，其中所有分析變項都沒有遺漏的完整樣本為 %d 人（%s%%），遺漏比例最高的是%s（%s%%），遺漏情形如{TAB}所示。"),
                     mi$n, mi$n_cc, fmt(100 * mi$n_cc / mi$n, 1), wu_lab(mi$vars[mx], ctx), fmt(100 * mi$miss[[mx]] / mi$n, 1)),
             sprintf(T_("為避免直接刪除遺漏樣本造成的偏誤與檢定力損失，本研究採多重插補法（Rubin, 1987）處理遺漏值：以 R 的 mice 套件（Buuren & Groothuis-Oudshoorn, 2011）插補 %d 次，%s，再以 Rubin 法則合併各插補資料的分析結果。"),
                     mi$m, if (length(aux)) sprintf(T_("並納入%s作為輔助變項"), wu_and(vapply(aux, wu_lab, "", ctx = ctx))) else T_("插補模型包含所有分析變項")))
    })
}

# 一條迴歸式在各插補資料上的估計與 Rubin 合併
# terms：list(name, type = "num"/"cat"/"z"/"int"(交互作用：c(a, b))) ；fam：gaussian／binomial
mi_design <- function(dat, terms, map, ctx) {
  cols <- list(); labs <- character()
  zs <- function(x) (x - mean(x)) / stats::sd(x)
  for (t in terms) {
    if (t$type == "int") {
      cols[[length(cols) + 1]] <- cols[[t$a]] * cols[[t$b]]; labs <- c(labs, t$lab)
    } else {
      x <- dat[[map[[t$v]]]]
      if (is.factor(x)) {
        lv <- levels(x); vl <- var_levels(ctx$dat[[t$v]], t$v, ctx$meta)
        if (t$type == "z" && length(lv) == 2) { cols[[t$key %||% t$v]] <- as.numeric(x == lv[2]); labs <- c(labs, lab(t$v, ctx)); next }
        for (l in lv[-1]) { cols[[length(cols) + 1]] <- as.numeric(x == l)
          labs <- c(labs, sprintf(T_("%s：%s"), lab(t$v, ctx), vl$label[match(l, vl$value)] %||% l)) }
      } else {
        cols[[t$key %||% t$v]] <- if (t$type == "z") zs(x) else x; labs <- c(labs, lab(t$v, ctx))
      }
    }
  }
  X <- do.call(cbind, unname(cols)); colnames(X) <- paste0("x", seq_len(ncol(X)))
  list(X = X, labs = labs, keys = names(cols))
}

mi_pool_eq <- function(mi, ctx, dv, terms, fam = "gaussian") {
  if (fam == "ordinal") return(mi_pool_ologit(mi, ctx, dv, terms))
  fits <- lapply(mi$imps, function(dat) {
    y <- dat[[mi$map[[dv]]]]; if (is.factor(y)) y <- as.numeric(y == levels(y)[nlevels(y)])
    ds <- mi_design(dat, terms, mi$map, ctx)
    dd <- data.frame(y = y, ds$X)
    f <- if (fam == "binomial") stats::glm(y ~ ., data = dd, family = stats::binomial()) else stats::lm(y ~ ., data = dd)
    attr(f, "labs") <- ds$labs; f
  })
  pl <- mice::pool(mice::as.mira(fits))
  s <- summary(pl)
  fmi <- pl$pooled$fmi
  r2 <- if (fam == "gaussian") tryCatch(mice::pool.r.squared(mice::as.mira(fits))[1, "est"], error = function(e) NA) else NA
  labs <- attr(fits[[1]], "labs"); k <- nrow(s)
  list(s = s, fmi = fmi, labs = labs, rowlab = c(T_("常數"), labs), ord = c(seq_len(k)[-1], 1), r2 = r2, fits = fits)
}

# 依變項轉成有序因子（依數值排序；切點名稱用選項標籤）
mi_ord_y <- function(y, dv, ctx) {
  vl <- var_levels(ctx$dat[[dv]], dv, ctx$meta)
  y <- as.character(if (is.factor(y)) as.character(y) else y)
  vals <- vl$value[vl$value %in% unique(y[!is.na(y)])]
  factor(y, levels = vals, labels = vl$label[match(vals, vl$value)], ordered = TRUE)
}

# 序位邏輯斯（MASS::polr）：mice 的 pool 不支援切點，自行以 Rubin 法則合併（Barnard & Rubin, 1999 的自由度）
mi_pool_ologit <- function(mi, ctx, dv, terms) {
  fits <- lapply(mi$imps, function(dat) {
    ds <- mi_design(dat, terms, mi$map, ctx)
    dd <- data.frame(y = mi_ord_y(dat[[mi$map[[dv]]]], dv, ctx), ds$X)
    f <- MASS::polr(y ~ ., data = dd, method = "logistic", Hess = TRUE)
    list(b = c(stats::coef(f), f$zeta), V = stats::vcov(f), labs = ds$labs, cuts = names(f$zeta), n = nrow(dd))
  })
  nm <- names(fits[[1]]$b)
  Q <- vapply(fits, function(f) f$b[nm], numeric(length(nm)))
  U <- vapply(fits, function(f) diag(f$V)[nm], numeric(length(nm)))
  m <- length(fits); qb <- rowMeans(Q); ub <- rowMeans(U); bv <- apply(Q, 1, stats::var)
  tv <- ub + (1 + 1 / m) * bv
  lam <- pmax((1 + 1 / m) * bv / tv, 1e-12)
  dfcom <- fits[[1]]$n - length(nm)
  dfold <- (m - 1) / lam^2; dfobs <- (dfcom + 1) / (dfcom + 3) * dfcom * (1 - lam)
  dfr <- dfold * dfobs / (dfold + dfobs)
  rr <- (1 + 1 / m) * bv / ub; fmi <- (rr + 2 / (dfr + 3)) / (rr + 1)
  st <- qb / sqrt(tv)
  s <- data.frame(term = nm, estimate = qb, std.error = sqrt(tv), statistic = st, df = dfr, p.value = 2 * stats::pt(-abs(st), dfr))
  labs <- fits[[1]]$labs; cuts <- fits[[1]]$cuts
  list(s = s, fmi = fmi, labs = labs, rowlab = c(labs, sprintf(T_("切點（%s）"), gsub("\\|", if (identical(cur_lang(), "en")) " | " else "｜", cuts))),
       ord = seq_along(nm), r2 = NA)
}

# 完全資料（列刪除）的同一條迴歸式
cc_eq <- function(ctx, dv, terms, vars, fam = "gaussian") {
  sub <- ctx$dat[stats::complete.cases(ctx$dat[, intersect(vars, names(ctx$dat)), drop = FALSE]), , drop = FALSE]
  fake <- list(imps = list(as.data.frame(lapply(vars, function(v) {
    x <- sub[[v]]; if (mi_is_cat(v, ctx)) factor(as.character(x), levels = var_levels(ctx$dat[[v]], v, ctx$meta)$value) else suppressWarnings(as.numeric(x))
  }), col.names = paste0("v", seq_along(vars)))), map = stats::setNames(paste0("v", seq_along(vars)), vars))
  dat <- fake$imps[[1]]
  ds <- mi_design(dat, terms, fake$map, ctx)
  if (fam == "ordinal") {
    dd <- data.frame(y = mi_ord_y(dat[[fake$map[[dv]]]], dv, ctx), ds$X)
    f <- MASS::polr(y ~ ., data = dd, method = "logistic", Hess = TRUE)
    cf <- summary(f)$coefficients
    return(list(cf = cbind(cf[, 1:3, drop = FALSE], 2 * stats::pnorm(-abs(cf[, 3]))), n = nrow(dd), r2 = NA))
  }
  y <- dat[[fake$map[[dv]]]]; if (is.factor(y)) y <- as.numeric(y == levels(y)[nlevels(y)])
  dd <- data.frame(y = y, ds$X)
  f <- if (fam == "binomial") stats::glm(y ~ ., data = dd, family = stats::binomial()) else stats::lm(y ~ ., data = dd)
  list(cf = summary(f)$coefficients, n = nrow(dd), r2 = if (fam == "gaussian") summary(f)$r.squared else NA)
}

# 多條迴歸式（區塊）並列：完全資料 vs. 多重插補
mi_reg_table <- function(eqs, ctx, mi, title, fam = "gaussian") {
  d <- ctx$opts$d; mg <- ctx$opts$marginal
  rows <- list(); seps <- integer(); bold <- integer(); merges <- list(); rr <- 0
  wu_diff <- character(); wu_sig_mi <- character()
  for (e in eqs) {
    vars <- unique(c(e$dv, unlist(lapply(e$terms, function(t) t$v))))
    p <- tryCatch(mi_pool_eq(mi, ctx, e$dv, e$terms, fam), error = function(err) err)
    cc <- tryCatch(cc_eq(ctx, e$dv, e$terms, vars, fam), error = function(err) NULL)
    if (length(eqs) > 1 || !is.null(e$head)) {
      rows[[length(rows) + 1]] <- c(e$head %||% sprintf(T_("依變項：%s"), lab(e$dv, ctx)), rep("", 5)); rr <- rr + 1
      bold <- c(bold, rr); merges[[length(merges) + 1]] <- list(i = rr, j = 1:6)
    }
    if (inherits(p, "error")) { rows[[length(rows) + 1]] <- c(sprintf(T_("無法估計：%s"), conditionMessage(p)), rep("", 5)); rr <- rr + 1; next }
    s <- p$s
    for (i in p$ord) if (!is.null(cc) && i <= nrow(cc$cf) && !(p$rowlab[i] %in% c(T_("常數"))) && !startsWith(p$rowlab[i], T_("切點"))) {
      s_cc <- cc$cf[i, 4] < .05; s_mi <- s$p.value[i] < .05
      if (isTRUE(s_cc != s_mi) || isTRUE(sign(cc$cf[i, 1]) != sign(s$estimate[i]) && (s_cc || s_mi)))
        wu_diff <- c(wu_diff, sprintf(T_("%s（完全資料%s，多重插補%s）"), wu_q(p$rowlab[i]), if (isTRUE(s_cc)) T_("顯著") else T_("不顯著"), if (isTRUE(s_mi)) T_("顯著") else T_("不顯著")))
      else if (isTRUE(s_mi)) wu_sig_mi <- c(wu_sig_mi, sprintf(T_("%s（<i>B</i> = %s, %s）"), wu_q(p$rowlab[i]), fmt(s$estimate[i], d), wu_p(s$p.value[i])))
    }
    for (i in p$ord) {
      nm <- p$rowlab[i]
      ccb <- if (!is.null(cc) && i <= nrow(cc$cf)) paste0(fmt(cc$cf[i, 1], d), stars(cc$cf[i, 4], mg)) else ""
      ccs <- if (!is.null(cc) && i <= nrow(cc$cf)) fmt(cc$cf[i, 2], d) else ""
      rows[[length(rows) + 1]] <- c(nm, ccb, ccs, paste0(fmt(s$estimate[i], d), stars(s$p.value[i], mg)), fmt(s$std.error[i], d), fmt(p$fmi[i], d, FALSE))
      rr <- rr + 1
    }
    rows[[length(rows) + 1]] <- c("<i>N</i>", if (is.null(cc)) "" else format(cc$n), "", format(mi$n), "", ""); rr <- rr + 1
    merges <- c(merges, list(list(i = rr, j = 2:3), list(i = rr, j = 4:6)))
    if (fam == "gaussian") {
      rows[[length(rows) + 1]] <- c("<i>R</i>²", if (is.null(cc)) "" else fmt(cc$r2, d, FALSE), "", fmt(p$r2, d, FALSE), "", ""); rr <- rr + 1
      merges <- c(merges, list(list(i = rr, j = 2:3), list(i = rr, j = 4:6)))
    }
    seps <- c(seps, rr)
  }
  df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  coefw <- if (fam == "binomial") T_("係數為 logit 係數（<i>B</i>）。")
           else if (fam == "ordinal") T_("係數為累積 logit 係數（<i>B</i>，比例勝算模型）；切點為累積對數勝算的門檻值（例如「A｜B」為 A 與 B 之間的切點）。序位邏輯斯以 Rubin 法則逐一合併係數與切點，自由度依 Barnard 與 Rubin（1999）校正。")
           else T_("係數為未標準化係數（<i>B</i>）。")
  apa_table(title, df,
    labels = c(T_("變項"), "<i>B</i>", "<i>SE</i>", "<i>B</i>", "<i>SE</i>", "FMI"),
    top = list(list(values = c(T_("變項"), T_("完全資料分析"), sprintf(T_("多重插補（m = %d）"), mi$m)), widths = c(1, 2, 3))),
    hmerges = list(list(i = 1:2, j = 1)), seps = utils::head(seps, -1), bold_rows = bold, merges = merges,
    writeup = wu_par(sprintf(T_("完全資料分析與多重插補（m = %d）的結果並列於{TAB}。"), mi$m),
      if (length(wu_sig_mi)) sprintf(T_("多重插補結果顯示，%s達顯著。"), wu_some(wu_sig_mi, 8)) else "",
      if (!length(wu_diff)) T_("兩種分析的係數方向與顯著性皆一致，顯示研究結果不因遺漏值的處理方式而改變。")
      else sprintf(T_("兩種分析的結果大致相同，但%s的顯著性不同，可能與遺漏值有關，解讀時宜以多重插補的結果為主並說明差異。"), wu_and(wu_diff))),
    notes = c(T_("完全資料分析只使用所有變項都沒有遺漏的樣本（列刪除）；多重插補使用全部樣本，係數為各插補資料估計值的平均，標準誤合併了插補內與插補間的變異（Rubin, 1987）。"),
              coefw, T_("FMI 為遺漏資訊比例（fraction of missing information），表示估計值的變異有多少來自遺漏值。"),
              if (fam == "gaussian") T_("多重插補的 <i>R</i>² 以 Fisher <i>z</i> 轉換合併（Harel, 2009）。"),
              if (!is.null(ctx$w)) T_("多重插補結果未加權。"), star_note(mg)))
}

mi_terms <- function(vars, ctx, type_num = "num") lapply(vars, function(v) list(v = v, type = if (mi_is_cat(v, ctx)) "cat" else type_num))

# t 檢定：以 y ~ 組別 的迴歸合併兩組差異
mi_ttest_table <- function(dvs, group, ctx, mi) {
  d <- ctx$opts$d; mg <- ctx$opts$marginal
  rows <- lapply(dvs, function(v) {
    p <- mi_pool_eq(mi, ctx, v, list(list(v = group, type = "cat")))
    mus <- rowMeans(vapply(mi$imps, function(dat) { g <- dat[[mi$map[[group]]]]; y <- dat[[mi$map[[v]]]]; tapply(y, g, mean) }, numeric(2)))
    c(lab(v, ctx), fmt(mus[1], d), fmt(mus[2], d), paste0(fmt(p$s$estimate[2], d), stars(p$s$p.value[2], mg)), fmt(p$s$std.error[2], d),
      fmt(p$s$statistic[2], 2), fmt(p$s$df[2], 1), fmt(p$fmi[2], d, FALSE))
  })
  vl <- var_levels(ctx$dat[[group]], group, ctx$meta)$label
  apa_table(sprintf(T_("%s的平均數差異（多重插補，m = %d）"), lab(group, ctx), mi$m), as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE),
    labels = c(T_("變項"), vl[1], vl[2], sprintf(T_("差異（%s − %s）"), vl[2], vl[1]), "<i>SE</i>", "<i>t</i>", "<i>df</i>", "FMI"),
    notes = c(sprintf(T_("<i>N</i> = %d。平均數為各插補資料平均數的平均；差異以 Rubin 法則合併，自由度依 Barnard 與 Rubin（1999）校正。"), mi$n), star_note(mg)))
}

# 單因子變異數分析：組別效果以 D1 檢定合併
mi_anova_table <- function(dvs, group, ctx, mi) {
  d <- ctx$opts$d; mg <- ctx$opts$marginal
  vl <- var_levels(ctx$dat[[group]], group, ctx$meta)$label
  rows <- lapply(dvs, function(v) {
    f1 <- lapply(mi$imps, function(dat) stats::lm(dat[[mi$map[[v]]]] ~ dat[[mi$map[[group]]]]))
    f0 <- lapply(mi$imps, function(dat) stats::lm(dat[[mi$map[[v]]]] ~ 1))
    t1 <- tryCatch(mice::D1(mice::as.mira(f1), mice::as.mira(f0)), error = function(e) NULL)
    st <- if (is.null(t1)) c(NA, NA, NA, NA) else unlist(t1$result[1, c("F.value", "df1", "df2", "P(>F)")])
    mus <- rowMeans(vapply(mi$imps, function(dat) tapply(dat[[mi$map[[v]]]], dat[[mi$map[[group]]]], mean), numeric(length(vl))))
    c(lab(v, ctx), fmt(mus, d), paste0(fmt(st[1], 2), stars(st[4], mg)), sprintf("%d, %s", as.integer(st[2]), fmt(st[3], 1)))
  })
  apa_table(sprintf(T_("%s的單因子變異數分析（多重插補，m = %d）"), lab(group, ctx), mi$m), as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE),
    labels = c(T_("變項"), vl, "<i>F</i>", "<i>df</i>"),
    notes = c(sprintf(T_("<i>N</i> = %d。各組平均數為各插補資料平均數的平均；組別效果以 D1 多參數 Wald 檢定合併（Li, Raghunathan, & Rubin, 1991）。"), mi$n), star_note(mg)))
}

# 相關：Fisher z 轉換後以 Rubin 法則合併
mi_cor_table <- function(vars, ctx, mi) {
  d <- ctx$opts$d; mg <- ctx$opts$marginal; k <- length(vars)
  M <- matrix("", k, k)
  for (i in seq_len(k)) for (j in seq_len(k)) {
    if (j > i) next
    if (i == j) { M[i, j] <- "—"; next }
    zs <- vapply(mi$imps, function(dat) atanh(stats::cor(as.numeric(dat[[mi$map[[vars[i]]]]]), as.numeric(dat[[mi$map[[vars[j]]]]]))), 0)
    m <- length(zs); U <- 1 / (mi$n - 3); B <- stats::var(zs); Tv <- U + (1 + 1 / m) * B
    lam <- (1 + 1 / m) * B / Tv; dfo <- (mi$n - 3 + 1) / (mi$n - 3 + 3) * (mi$n - 3) * (1 - lam)
    dfm <- (m - 1) / max(lam^2, 1e-12); dfr <- 1 / (1 / dfm + 1 / dfo)
    zb <- mean(zs); p <- 2 * stats::pt(-abs(zb / sqrt(Tv)), dfr)
    M[i, j] <- paste0(fmt(tanh(zb), d, FALSE), stars(p, mg))
  }
  df <- data.frame(a = sprintf("%d. %s", seq_len(k), vapply(vars, lab, "", ctx = ctx)), M, stringsAsFactors = FALSE)
  apa_table(sprintf(T_("相關分析（多重插補，m = %d）"), mi$m), df, labels = c(T_("變項"), as.character(seq_len(k))),
    notes = c(sprintf(T_("<i>N</i> = %d。相關係數以 Fisher <i>z</i> 轉換後合併再轉回 <i>r</i>（Schafer, 1997）。"), mi$n), star_note(mg)))
}

# ---- 多參數 Wald 檢定的合併：D1（Li, Raghunathan, & Rubin, 1991） ----
# Q：m × k 的估計值矩陣；U：m 個 k × k 的變異數矩陣
mi_D1 <- function(Q, U, dfcom = Inf) {
  Q <- as.matrix(Q); m <- nrow(Q); k <- ncol(Q)
  qb <- colMeans(Q); Ub <- Reduce(`+`, U) / m; B <- if (m > 1) stats::cov(Q) else matrix(0, k, k)
  Ui <- solve(Ub)
  r <- (1 + 1 / m) * sum(diag(B %*% Ui)) / k
  D <- drop(t(qb) %*% Ui %*% qb) / (k * (1 + r))
  tt <- k * (m - 1)
  df2 <- if (r < 1e-10) dfcom else if (tt > 4) 4 + (tt - 4) * (1 + (1 - 2 / tt) / r)^2 else tt * (1 + 1 / k) * (1 + 1 / r)^2 / 2
  if (is.finite(dfcom)) df2 <- min(df2, dfcom)
  c(F = D, df1 = k, df2 = df2, p = stats::pf(D, k, df2, lower.tail = FALSE))
}

# 純量的 Rubin 合併（估計值向量與各自的變異數）
mi_rubin1 <- function(q, u, dfcom) {
  m <- length(q); qb <- mean(q); ub <- mean(u); b <- if (m > 1) stats::var(q) else 0
  tv <- ub + (1 + 1 / m) * b; lam <- max((1 + 1 / m) * b / tv, 1e-12)
  dfold <- (m - 1) / lam^2; dfobs <- (dfcom + 1) / (dfcom + 3) * dfcom * (1 - lam)
  df <- dfold * dfobs / (dfold + dfobs); rr <- (1 + 1 / m) * b / ub
  c(est = qb, se = sqrt(tv), t = qb / sqrt(tv), df = df, p = 2 * stats::pt(-abs(qb / sqrt(tv)), df), fmi = (rr + 2 / (df + 3)) / (rr + 1))
}

# 分組變項一律當類別插補
mi_cat_ctx <- function(ctx, vars) { for (v in vars) if (!mi_is_cat(v, ctx)) ctx$vtype[[v]] <- "1"; ctx }

# 型 III 效果（效果碼）在各插補資料上的 Wald 檢定，以 D1 合併
mi_type3 <- function(mi, fml_terms, dv, facs, covs) {
  fits <- lapply(mi$imps, function(dat) {
    dd <- data.frame(y = as.numeric(dat[[mi$map[[dv]]]]))
    for (i in seq_along(covs)) dd[[paste0("c", i)]] <- as.numeric(dat[[mi$map[[covs[i]]]]])
    for (i in seq_along(facs)) dd[[LETTERS[i]]] <- droplevels(factor(dat[[mi$map[[facs[i]]]]]))
    ct <- stats::setNames(rep(list("contr.sum"), length(facs)), LETTERS[seq_along(facs)])
    stats::lm(stats::as.formula(paste("y ~", fml_terms)), data = dd, contrasts = ct)
  })
  tl <- attr(stats::terms(fits[[1]]), "term.labels")
  res <- lapply(seq_along(tl), function(j) {
    idx <- which(fits[[1]]$assign == j)
    Q <- t(vapply(fits, function(f) stats::coef(f)[idx], numeric(length(idx))))
    if (length(idx) == 1) Q <- matrix(Q, ncol = 1)
    U <- lapply(fits, function(f) stats::vcov(f)[idx, idx, drop = FALSE])
    mi_D1(Q, U, stats::df.residual(fits[[1]]))
  })
  names(res) <- tl
  list(res = res, fits = fits)
}

mi_eff_table <- function(title, rows, ctx, mi, extra_note = character()) {
  mg <- ctx$opts$marginal
  df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  apa_table(title, df, labels = c(T_("依變項"), T_("效果"), "<i>F</i>", "<i>df</i>", "<i>p</i>"), merge_v = 1,
    notes = c(sprintf(T_("<i>N</i> = %d。各效果以型 III（效果碼）Wald 檢定在每份插補資料上估計，再以 D1 多參數檢定合併（Li, Raghunathan, & Rubin, 1991）；分母自由度為合併後的近似值。"), mi$n),
              extra_note, if (!is.null(ctx$w)) T_("多重插補結果未加權。"), star_note(mg)))
}
eff_row <- function(dvlab, efflab, st, mg) c(dvlab, efflab, paste0(fmt(st[["F"]], 2), stars(st[["p"]], mg)), sprintf("%d, %s", as.integer(st[["df1"]]), fmt(st[["df2"]], 1)), fmt_p(st[["p"]]))

# 二因子變異數分析
mi_anova2_table <- function(r, ctx, mi) {
  mg <- ctx$opts$marginal
  la <- lab(r$a, ctx); lb <- lab(r$b, ctx)
  rows <- unlist(lapply(r$dvs, function(v) {
    z <- mi_type3(mi, "A * B", v, c(r$a, r$b), character())$res
    list(eff_row(lab(v, ctx), la, z[["A"]], mg), eff_row(lab(v, ctx), lb, z[["B"]], mg), eff_row(lab(v, ctx), sprintf("%s × %s", la, lb), z[["A:B"]], mg))
  }), recursive = FALSE)
  mi_eff_table(sprintf(T_("二因子變異數分析（多重插補，m = %d）"), mi$m), rows, ctx, mi)
}

# 共變數分析：共變項、組別（與交互作用）效果；單一自變項時加調整後平均數
mi_ancova_tables <- function(r, ctx, mi) {
  d <- ctx$opts$d; mg <- ctx$opts$marginal
  g <- r$groups[seq_len(min(2, length(r$groups)))]
  pair <- length(r$covs) == length(r$dvs) && length(r$dvs) > 1
  rows <- list(); adj <- list()
  for (i in seq_along(r$dvs)) {
    v <- r$dvs[i]; cv <- if (pair) r$covs[i] else r$covs
    ft <- paste(c(paste0("c", seq_along(cv)), if (length(g) == 2) "A * B" else "A"), collapse = " + ")
    z <- mi_type3(mi, ft, v, g, cv)
    for (j in seq_along(cv)) rows[[length(rows) + 1]] <- eff_row(lab(v, ctx), sprintf(T_("%s（共變項）"), lab(cv[j], ctx)), z$res[[paste0("c", j)]], mg)
    rows[[length(rows) + 1]] <- eff_row(lab(v, ctx), lab(g[1], ctx), z$res[["A"]], mg)
    if (length(g) == 2) {
      rows[[length(rows) + 1]] <- eff_row(lab(v, ctx), lab(g[2], ctx), z$res[["B"]], mg)
      rows[[length(rows) + 1]] <- eff_row(lab(v, ctx), sprintf("%s × %s", lab(g[1], ctx), lab(g[2], ctx)), z$res[["A:B"]], mg)
    } else {
      # 調整後平均數：共變項取該插補資料的平均數
      lv <- levels(z$fits[[1]]$model$A)
      est <- lapply(z$fits, function(f) {
        nd <- data.frame(A = factor(lv, levels = lv))
        for (j in seq_along(cv)) nd[[paste0("c", j)]] <- mean(f$model[[paste0("c", j)]])
        L <- stats::model.matrix(stats::delete.response(stats::terms(f)), nd, contrasts.arg = f$contrasts, xlev = f$xlevels)
        list(q = drop(L %*% stats::coef(f)), u = diag(L %*% stats::vcov(f) %*% t(L)))
      })
      vl <- var_levels(ctx$dat[[g[1]]], g[1], ctx$meta)
      cells <- vapply(seq_along(lv), function(k) {
        p <- mi_rubin1(vapply(est, function(e) e$q[k], 0), vapply(est, function(e) e$u[k], 0), stats::df.residual(z$fits[[1]]))
        sprintf("%s (%s)", fmt(p[["est"]], d), fmt(p[["se"]], d))
      }, "")
      adj[[v]] <- list(lab = lab(v, ctx), cells = cells, levs = vl$label[match(lv, vl$value)] %||% lv)
    }
  }
  out <- list(mi_eff_table(sprintf(T_("共變數分析（多重插補，m = %d）"), mi$m), rows, ctx, mi))
  if (length(adj)) {
    levs <- adj[[1]]$levs
    adf <- as.data.frame(do.call(rbind, lapply(adj, function(a) c(a$lab, a$cells))), stringsAsFactors = FALSE)
    out <- c(out, list(apa_table(sprintf(T_("調整後平均數（多重插補，m = %d）"), mi$m), adf,
      labels = c(T_("依變項"), levs),
      notes = c(T_("表中為調整後平均數 (<i>SE</i>)：共變項取平均數時各組的預測值，各插補資料的估計以 Rubin 法則合併。")))))
  }
  out
}

# 成對樣本 t 檢定：差異分數的平均以 Rubin 法則合併
mi_paired_table <- function(r, ctx, mi) {
  d <- ctx$opts$d; mg <- ctx$opts$marginal
  k <- min(length(r$pre), length(r$post))
  rows <- lapply(seq_len(k), function(i) {
    a <- r$pre[i]; b <- r$post[i]
    st <- lapply(mi$imps, function(dat) { x <- as.numeric(dat[[mi$map[[a]]]]); y <- as.numeric(dat[[mi$map[[b]]]]); dd <- y - x
      c(ma = mean(x), mb = mean(y), q = mean(dd), u = stats::var(dd) / length(dd)) })
    S <- do.call(rbind, st)
    p <- mi_rubin1(S[, "q"], S[, "u"], mi$n - 1)
    c(sprintf("%s − %s", lab(b, ctx), lab(a, ctx)), fmt(mean(S[, "ma"]), d), fmt(mean(S[, "mb"]), d),
      paste0(fmt(p[["est"]], d), stars(p[["p"]], mg)), fmt(p[["se"]], d), fmt(p[["t"]], 2), fmt(p[["df"]], 1), fmt(p[["fmi"]], d, FALSE))
  })
  apa_table(sprintf(T_("成對樣本 t 檢定（多重插補，m = %d）"), mi$m), as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE),
    labels = c(T_("配對"), T_("前測平均數"), T_("後測平均數"), T_("差異"), "<i>SE</i>", "<i>t</i>", "<i>df</i>", "FMI"),
    notes = c(sprintf(T_("<i>N</i> = %d。平均數為各插補資料平均數的平均；差異（後 − 前）以 Rubin 法則合併，自由度依 Barnard 與 Rubin（1999）校正。"), mi$n), star_note(mg)))
}

# 卡方檢定：各插補資料的 χ² 以 D2 合併（Li, Meng, Raghunathan, & Rubin, 1991），交叉表為平均人數與直欄百分比
mi_chisq_tables <- function(r, ctx, mi) {
  d <- ctx$opts$d; mg <- ctx$opts$marginal
  cv <- r$col; cl <- var_levels(ctx$dat[[cv]], cv, ctx$meta)
  lapply(r$rows, function(rv) {
    rl <- var_levels(ctx$dat[[rv]], rv, ctx$meta)
    tabs <- lapply(mi$imps, function(dat) table(factor(as.character(dat[[mi$map[[rv]]]]), levels = rl$value), factor(as.character(dat[[mi$map[[cv]]]]), levels = cl$value)))
    chis <- vapply(tabs, function(tb) suppressWarnings(unname(stats::chisq.test(tb, correct = FALSE)$statistic)), 0)
    k <- (nrow(tabs[[1]]) - 1) * (ncol(tabs[[1]]) - 1); m <- length(chis)
    rr <- (1 + 1 / m) * stats::var(sqrt(chis))
    D2 <- (mean(chis) / k - (m + 1) / (m - 1) * rr) / (1 + rr); D2 <- max(D2, 0)
    df2 <- if (rr < 1e-10) Inf else k^(-3 / m) * (m - 1) * (1 + 1 / rr)^2
    pv <- stats::pf(D2, k, df2, lower.tail = FALSE)
    N <- Reduce(`+`, tabs) / m; P <- sweep(N, 2, colSums(N), "/") * 100
    cells <- matrix(sprintf("%s (%s%%)", fmt(N, 1), fmt(P, 1)), nrow(N))
    tdf <- data.frame(a = rl$label, cells, stringsAsFactors = FALSE)
    apa_table(sprintf(T_("%s與%s的交叉分析（多重插補，m = %d）"), lab(rv, ctx), lab(cv, ctx), mi$m), tdf,
      labels = c(lab(rv, ctx), cl$label),
      notes = c(sprintf(T_("<i>N</i> = %d。表中為各插補資料的平均人數（直欄百分比）。"), mi$n),
                sprintf(T_("χ² 以 D2 法合併（Li, Meng, Raghunathan, & Rubin, 1991）：<i>F</i>(%d, %s) = %s，%s（各插補資料 χ² 的平均 = %s）。"),
                        k, if (is.finite(df2)) fmt(df2, 1) else "∞", fmt(D2, 2), p_txt(pv), fmt(mean(chis), 2)),
                star_note(mg)))
  })
}

# 敘述統計：原始資料（各變項有效樣本）與多重插補後的平均數、標準差並列
mi_desc_table <- function(vars, ctx, mi) {
  d <- ctx$opts$d
  rows <- lapply(vars, function(v) {
    x <- suppressWarnings(as.numeric(ctx$dat[[v]])); ok <- !is.na(x)
    S <- t(vapply(mi$imps, function(dat) { y <- as.numeric(dat[[mi$map[[v]]]]); c(m = mean(y), s = stats::sd(y), u = stats::var(y) / length(y)) }, numeric(3)))
    p <- mi_rubin1(S[, "m"], S[, "u"], mi$n - 1)
    c(lab(v, ctx), format(sum(ok)), fmt(mean(x[ok]), d), fmt(stats::sd(x[ok]), d), fmt(p[["est"]], d), fmt(p[["se"]], d), fmt(mean(S[, "s"]), d), fmt(p[["fmi"]], d, FALSE))
  })
  apa_table(sprintf(T_("各變項敘述統計：原始資料與多重插補（m = %d）"), mi$m), as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE),
    labels = c(T_("變項"), "<i>n</i>", "<i>M</i>", "<i>SD</i>", "<i>M</i>", "<i>SE</i>", "<i>SD</i>", "FMI"),
    top = list(list(values = c(T_("變項"), T_("原始資料（有效樣本）"), sprintf(T_("多重插補（N = %d）"), mi$n)), widths = c(1, 3, 4))),
    hmerges = list(list(i = 1:2, j = 1)),
    notes = c(T_("多重插補的平均數為各插補資料平均數的平均，標準誤以 Rubin 法則合併；標準差為各插補資料標準差的平均。"),
              if (!is.null(ctx$w)) T_("多重插補結果未加權。")))
}

# 樣本背景（類別變項）：原始資料的有效百分比與插補後的百分比（劉正山，2010 的表 3）
mi_bg_table <- function(vars, ctx, mi) {
  rows <- list(); seps <- integer(); rr <- 0
  for (v in vars) {
    lv <- var_levels(ctx$dat[[v]], v, ctx$meta); x <- as.character(ctx$dat[[v]]); ok <- !is.na(x)
    P <- vapply(mi$imps, function(dat) { y <- as.character(dat[[mi$map[[v]]]]); vapply(lv$value, function(val) mean(y == val) * 100, 0) }, numeric(nrow(lv)))
    if (!is.matrix(P)) P <- matrix(P, nrow = nrow(lv))
    blk <- data.frame(a = sprintf(T_("%s\n（遺漏 %d 人）"), lab(v, ctx), sum(!ok)), b = lv$label,
      n = vapply(lv$value, function(val) format(sum(x[ok] == val)), ""),
      p = fmt(vapply(lv$value, function(val) mean(x[ok] == val) * 100, 0), 1),
      q = fmt(rowMeans(P), 1), s = sprintf("(%s)", fmt(apply(P, 1, stats::sd), 2)), stringsAsFactors = FALSE)
    rows[[v]] <- blk; rr <- rr + nrow(blk); seps <- c(seps, rr)
  }
  apa_table(sprintf(T_("樣本背景資料：原始資料與多重插補（m = %d）"), mi$m), do.call(rbind, rows),
    labels = c(T_("背景變項"), T_("類別"), T_("人數"), T_("有效百分比（%）"), T_("百分比（%）"), "(<i>SD</i>)"),
    top = list(list(values = c(T_("背景變項"), T_("類別"), T_("原始資料"), sprintf(T_("多重插補（N = %d）"), mi$n)), widths = c(1, 1, 2, 2))),
    hmerges = list(list(i = 1:2, j = 1), list(i = 1:2, j = 2)), seps = utils::head(seps, -1), merge_v = 1,
    notes = c(T_("原始資料的有效百分比以該題的有效樣本為分母；多重插補的百分比為各插補資料百分比的平均，括號內為各插補資料之間的標準差（劉正山，2010）。"),
              if (!is.null(ctx$w)) T_("多重插補結果未加權。")))
}

# 依分析類型產生多重插補的表格（附在原本的完全資料分析之後）
mi_tables <- function(an, r, ms, ctx, o) {
  ctx <- mi_cat_ctx(ctx, switch(an, ttest = r$groups, anova = r$group, anova2 = c(r$a, r$b), ancova = r$groups,
                                chisq = c(r$rows, r$col), bg = r$vars, character()))
  used <- switch(an,
    lm = , logit = , ologit = unique(unlist(lapply(ms, function(s) c(s$dv, s$ctrl, s$iv)))),
    mod = c(r$dv, r$iv, r$mod, r$ctrl), med = c(r$dv, r$iv, r$med, r$ctrl),
    ttest = c(r$dvs, r$groups), anova = c(r$dvs, r$group), cor = r$vars,
    paired = c(r$pre, r$post), anova2 = c(r$dvs, r$a, r$b), ancova = c(r$dvs, r$covs, r$groups),
    chisq = c(r$rows, r$col), desc = r$vars, bg = r$vars, character())
  used <- unique(used[nzchar(used)])
  if (length(used) < (if (an %in% c("desc", "bg")) 1 else 2)) return(list())
  if (an == "anova2" && (!length(r$a) || !length(r$b) || !length(r$dvs))) return(list())
  if (an == "ancova" && (!length(r$covs) || !length(r$groups) || !length(r$dvs))) return(list())
  if (an == "chisq" && (!length(r$rows) || !length(r$col))) return(list())
  mi <- tryCatch(mi_impute(ctx, used, o), error = function(e) e)
  if (inherits(mi, "error")) return(msg_table(T_("多重插補"), sprintf(T_("無法插補：%s"), conditionMessage(mi))))
  out <- list(mi_summary_table(mi, ctx, used))
  res <- tryCatch(switch(an,
    lm = , logit = , ologit = {
      eqs <- lapply(seq_along(ms), function(i) list(dv = ms[[i]]$dv, terms = mi_terms(c(ms[[i]]$ctrl, ms[[i]]$iv), ctx),
                                                    head = if (length(ms) > 1) sprintf(T_("模型%s"), zh_num(i))))
      list(mi_reg_table(eqs, ctx, mi, switch(an, lm = T_("線性迴歸分析：完全資料與多重插補比較"), logit = T_("邏輯斯迴歸分析：完全資料與多重插補比較"),
                                             T_("序位邏輯斯迴歸分析：完全資料與多重插補比較")),
                        switch(an, lm = "gaussian", logit = "binomial", "ordinal")))
    },
    mod = {
      tm <- c(mi_terms(r$ctrl, ctx), list(list(v = r$iv, type = "z", key = "X"), list(v = r$mod, type = "z", key = "W"),
                                          list(type = "int", a = "X", b = "W", lab = sprintf("%s × %s", lab(r$iv, ctx), lab(r$mod, ctx)))))
      list(mi_reg_table(list(list(dv = r$dv, terms = tm)), ctx, mi, T_("調節效果：完全資料與多重插補比較")))
    },
    med = {
      eqs <- c(lapply(r$med, function(m) list(dv = m, terms = mi_terms(c(r$ctrl, r$iv), ctx))),
               list(list(dv = r$dv, terms = mi_terms(c(r$ctrl, r$iv), ctx), head = sprintf(T_("依變項：%s（總效果）"), lab(r$dv, ctx))),
                    list(dv = r$dv, terms = mi_terms(c(r$ctrl, r$iv, r$med), ctx), head = sprintf(T_("依變項：%s（加入中介變項）"), lab(r$dv, ctx)))))
      list(mi_reg_table(eqs, ctx, mi, T_("中介效果（Baron & Kenny）：完全資料與多重插補比較")))
    },
    ttest = lapply(Filter(function(g) length(var_levels(ctx$dat[[g]], g, ctx$meta)$value) == 2, r$groups), function(g) mi_ttest_table(r$dvs, g, ctx, mi)),
    anova = if (length(r$group)) list(mi_anova_table(r$dvs, r$group, ctx, mi)),
    cor = if (length(r$vars) >= 2) list(mi_cor_table(r$vars, ctx, mi)),
    paired = if (length(r$pre) && length(r$post)) list(mi_paired_table(r, ctx, mi)),
    anova2 = list(mi_anova2_table(r, ctx, mi)),
    ancova = mi_ancova_tables(r, ctx, mi),
    chisq = mi_chisq_tables(r, ctx, mi),
    desc = list(mi_desc_table(r$vars, ctx, mi)),
    bg = list(mi_bg_table(r$vars, ctx, mi)),
    list()), error = function(e) msg_table(T_("多重插補"), sprintf(T_("無法合併：%s"), conditionMessage(e))))
  # 沒有專屬寫法的合併表：通用的寫法範例
  res <- lapply(res, function(tb) {
    if (inherits(tb, "apa_table") && !length(tb$writeup) && !identical(tb$labels, T_("訊息")))
      tb$writeup <- sprintf(T_("以多重插補（m = %d）處理遺漏值後的結果如{TAB}所示。各統計量以 Rubin（1987）法則合併；與前面的完全資料分析相比，若顯著性與方向一致，可說明研究結果不因遺漏值的處理方式而改變；若不一致，宜以多重插補的結果為主並說明差異。"), mi$m)
    tb
  })
  c(out, res)
}
