# 結構方程模型（lavaan）：驗證性因素分析、測量模型＋結構模型、間接效果、多群組比較
# 合併變項＝潛在變項，其題目＝觀察指標
#
# o（分析選項）：sem_est（MLR／ML／WLSMV）、sem_missing（listwise／fiml）、sem_ci（mc／boot）、sem_boot（次數）

SEM_CACHE <- new.env()
SEM_EST_LAB <- c(MLR = "穩健最大概似法（MLR）", ML = "最大概似法（ML）", WLSMV = "穩健加權最小平方法（WLSMV）")

# 同一構面的題目常有相同的題幹（例如「請問您同不同意以下敘述?」），表格中省略題幹只留題目內容
strip_stem <- function(labs) {
  if (length(labs) < 2) return(labs)
  ch <- strsplit(labs, "")
  n <- min(lengths(ch)); k <- 0
  while (k < n && length(unique(vapply(ch, `[`, "", k + 1))) == 1) k <- k + 1
  if (k < 4) return(labs)
  pre <- paste(ch[[1]][seq_len(k)], collapse = "")
  cut <- max(c(0, gregexpr(T_("[?？。：:」）)]"), pre)[[1]]))
  if (cut < 4) return(labs)
  out <- substring(labs, cut + 1)
  ifelse(nchar(trimws(out)) > 0, trimws(out), labs)
}

# ---- 建立 lavaan 模型與資料 ----
# latents：要放入的合併變項；eqs：list(list(dv=, iv=))；group：分組變項
sem_build <- function(ctx, latents, eqs = list(), group = NULL) {
  latents <- unique(c(latents, intersect(unlist(lapply(eqs, function(e) c(e$dv, e$iv))), names(ctx$comps))))
  for (cn in latents) if (length(ctx$comps[[cn]]) < 2)
    return(list(error = sprintf(T_("潛在變項「%s」只有 %d 題，至少需要 2 題（建議 3 題以上）。"), cn, length(ctx$comps[[cn]]))))
  n0 <- nrow(ctx$dat)
  cols <- list(); lab_map <- c(); node_of <- list(); meas <- list()
  # 潛在變項與題目
  for (i in seq_along(latents)) {
    cn <- latents[i]; f <- paste0("F", i)
    its <- ctx$comps[[cn]]
    inames <- character()
    ilabs <- strip_stem(vapply(its, lab, "", ctx = ctx))
    for (j in seq_along(its)) {
      nm <- paste0("i", length(cols) + 1)
      cols[[nm]] <- as.numeric(ctx$dat[[its[j]]]); lab_map[nm] <- ilabs[j]; inames <- c(inames, nm)
    }
    meas[[f]] <- inames; lab_map[f] <- lab(cn, ctx); node_of[[cn]] <- f
  }
  # 觀察變項（不是合併變項的預測變項或依變項）
  obs <- setdiff(unique(unlist(lapply(eqs, function(e) c(e$dv, e$iv)))), latents)
  dvs <- unique(unlist(lapply(eqs, `[[`, "dv")))
  for (v in obs) {
    t <- if (v %in% dvs) "cont" else get_type(v, ctx)
    if (v %in% dvs && !identical(get_type(v, ctx), "cont"))
      return(list(error = sprintf(T_("「%s」是類別變項，不能當結構模型的依變項。"), lab(v, ctx))))
    ex <- expand_var(ctx$dat[[v]], v, t, ctx$meta)
    hd <- ex$rows$label[ex$rows$header]
    rr <- ex$rows[!ex$rows$header, ]
    nn <- character()
    for (j in seq_len(ncol(ex$X))) {
      nm <- paste0("o", length(cols) + 1)
      cols[[nm]] <- ex$X[[j]]
      lab_map[nm] <- if (length(hd)) paste0(hd, T_("－"), trimws(rr$label[j])) else rr$label[j]
      nn <- c(nn, nm)
    }
    node_of[[v]] <- nn
  }
  dd <- as.data.frame(cols)
  if (!is.null(ctx$w)) dd$.w <- ctx$w
  G <- 1; glev <- NULL
  if (length(group)) {
    graw <- ctx$dat[[group]]
    lv <- var_levels(graw, group, ctx$meta)
    dd$.grp <- ifelse(is.na(graw), NA, lv$label[match(as.character(graw), lv$value)])
    glev <- lv$label[lv$label %in% unique(stats::na.omit(dd$.grp))]
    G <- length(glev)
    if (G < 2) return(list(error = T_("分組變項至少要有兩組。")))
  }
  list(dd = dd, meas = meas, node_of = node_of, lab_map = lab_map, latents = latents, G = G, glev = glev, group = group)
}

# 路徑：每條 pred → dv 給一個標籤（多群組時每組各一個）
sem_edges <- function(b, eqs) {
  ed <- list()
  for (e in eqs) {
    dvn <- b$node_of[[e$dv[1]]]
    if (length(dvn) != 1) next
    for (v in setdiff(e$iv, e$dv)) for (pn in b$node_of[[v]]) {
      if (any(vapply(ed, function(x) x$from == pn && x$to == dvn, TRUE))) next
      ed[[length(ed) + 1]] <- list(from = pn, to = dvn, lbl = paste0("p", length(ed) + 1))
    }
  }
  ed
}

sem_syntax <- function(b, edges, fs = names(b$meas)) {
  lines <- vapply(fs, function(f) paste(f, "=~", paste(b$meas[[f]], collapse = " + ")), "")
  tos <- unique(vapply(edges, `[[`, "", "to"))
  pre <- function(l) if (b$G > 1) sprintf("c(%s)*", paste0(l, "_g", seq_len(b$G), collapse = ",")) else paste0(l, "*")
  reg <- vapply(tos, function(t) {
    es <- Filter(function(e) e$to == t, edges)
    paste(t, "~", paste(vapply(es, function(e) paste0(pre(e$lbl), e$from), ""), collapse = " + "))
  }, "")
  paste(c(lines, reg), collapse = "\n")
}

sem_run <- function(b, syntax, o, group.equal = NULL, boot = 0) {
  est <- o$sem_est %||% "MLR"
  fiml <- identical(o$sem_missing, "fiml") && est != "WLSMV"
  dd <- b$dd
  use <- c(unlist(b$meas), grep("^o", names(dd), value = TRUE), if (b$G > 1) ".grp", if (".w" %in% names(dd)) ".w")
  use <- intersect(use, names(dd))
  dd <- dd[, use, drop = FALSE]
  if (b$G > 1) dd <- dd[!is.na(dd$.grp), , drop = FALSE]
  if (!fiml) dd <- dd[stats::complete.cases(dd), , drop = FALSE]
  key <- paste(syntax, est, fiml, paste(group.equal, collapse = ","), boot, nrow(dd), round(sum(as.matrix(dd[, unlist(b$meas), drop = FALSE]), na.rm = TRUE), 4),
               if (".w" %in% names(dd)) round(sum(dd$.w), 4), if (b$G > 1) paste(table(dd$.grp), collapse = ","))
  hit <- SEM_CACHE[[key]]
  if (!is.null(hit)) return(hit)
  args <- list(model = syntax, data = dd, estimator = est, missing = if (fiml) "ml" else "listwise")
  if (est == "WLSMV") args$ordered <- unlist(b$meas)
  if (".w" %in% names(dd)) args$sampling.weights <- ".w"
  if (b$G > 1) { args$group <- ".grp"; args$group.label <- b$glev }
  if (length(group.equal)) args$group.equal <- group.equal
  if (boot > 0) { args$se <- "bootstrap"; args$bootstrap <- boot; args$iseed <- 2026; if (est == "MLR") args$estimator <- "ML" }
  fit <- tryCatch(suppressWarnings(do.call(lavaan::sem, args)), error = function(e) e)
  res <- if (inherits(fit, "error")) list(error = conditionMessage(fit)) else
    if (!lavaan::lavInspect(fit, "converged")) list(error = T_("模型無法收斂，請檢查題目或簡化模型。")) else list(fit = fit, n = lavaan::lavInspect(fit, "nobs"))
  SEM_CACHE[[key]] <- res
  res
}

# ---- 適配度 ----
fit_values <- function(fit) {
  fm <- lavaan::fitMeasures(fit)
  g <- function(...) { for (a in c(...)) if (a %in% names(fm) && is.finite(fm[[a]])) return(unname(fm[[a]])); NA_real_ }
  rob <- is.finite(g("chisq.scaled"))
  if (rob) list(chisq = g("chisq.scaled"), df = g("df.scaled", "df"), p = g("pvalue.scaled"), cfi = g("cfi.robust", "cfi.scaled"),
                tli = g("tli.robust", "tli.scaled"), rmsea = g("rmsea.robust", "rmsea.scaled"),
                lo = g("rmsea.ci.lower.robust", "rmsea.ci.lower.scaled"), hi = g("rmsea.ci.upper.robust", "rmsea.ci.upper.scaled"),
                srmr = g("srmr"), robust = TRUE)
  else list(chisq = g("chisq"), df = g("df"), p = g("pvalue"), cfi = g("cfi"), tli = g("tli"), rmsea = g("rmsea"),
            lo = g("rmsea.ci.lower"), hi = g("rmsea.ci.upper"), srmr = g("srmr"), robust = FALSE)
}

fit_table <- function(fits, names_, ctx, o, title = T_("模型適配度")) {
  d <- ctx$opts$d
  fv <- lapply(fits, fit_values)
  col <- function(f) c(fmt(f$chisq, d), as.character(round(f$df)), fmt_p(f$p), fmt(f$chisq / f$df, d),
                       fmt(f$cfi, d, FALSE), fmt(f$tli, d, FALSE), fmt(f$rmsea, d, FALSE),
                       if (is.finite(f$lo)) sprintf("[%s, %s]", fmt(f$lo, d, FALSE), fmt(f$hi, d, FALSE)) else "", fmt(f$srmr, d, FALSE))
  df <- data.frame(a = c("χ²", "<i>df</i>", "<i>p</i>", T_("χ²／<i>df</i>"), "CFI", "TLI", "RMSEA", "RMSEA 90% CI", "SRMR"),
                   do.call(cbind, lapply(fv, col)),
                   s = c("", "", "> .05", "< 3", "≥ .90", "≥ .90", "≤ .08", "", "≤ .08"), stringsAsFactors = FALSE)
  est <- o$sem_est %||% "MLR"
  notes <- c(sprintf(T_("估計方法為%s%s。"), T_(SEM_EST_LAB[[est]]), if (fv[[1]]$robust) T_("，χ² 為校正後的值，CFI、TLI、RMSEA 為穩健版本") else ""),
             T_("χ² 檢定易受樣本數影響，大樣本時通常以其他指標判斷。"),
             weight_note(ctx))
  list(apa_table(title, df, labels = c(T_("適配指標"), names_, T_("建議標準")), notes = notes, writeup = wu_fit(fv[[length(fv)]], names_[length(fv)], d)))
}

# 適配度的寫法範例（以最後一個模型為主）
wu_fit <- function(f, nm, d) {
  good <- c(cfi = isTRUE(f$cfi >= .90), tli = isTRUE(f$tli >= .90), rmsea = isTRUE(f$rmsea <= .08), srmr = isTRUE(f$srmr <= .08))
  wu_par(sprintf(T_("模型適配度如{TAB}所示。%s的 χ²(%d) = %s, %s，χ²／<i>df</i> = %s；CFI = %s，TLI = %s，RMSEA = %s%s，SRMR = %s。"),
                 nm, as.integer(round(f$df)), fmt(f$chisq, 2), wu_p(f$p), fmt(f$chisq / f$df, 2), fmt(f$cfi, d, FALSE), fmt(f$tli, d, FALSE),
                 fmt(f$rmsea, d, FALSE), if (is.finite(f$lo)) sprintf(T_("（90%% CI [%s, %s]）"), fmt(f$lo, d, FALSE), fmt(f$hi, d, FALSE)) else "", fmt(f$srmr, d, FALSE)),
         if (all(good)) T_("各項指標皆符合建議標準（CFI、TLI ≥ .90，RMSEA、SRMR ≤ .08），顯示模型與資料的適配度良好。")
         else if (sum(good) >= 2) sprintf(T_("%s符合建議標準，%s未達標準，整體適配度尚可接受。"), wu_and(toupper(names(good)[good])), wu_and(toupper(names(good)[!good])))
         else T_("多數指標未達建議標準，模型適配度不佳，宜檢視修正指標或調整模型。"),
         if (wu_sig(f$p)) T_("χ² 檢定雖達顯著，但其易受樣本數影響，故以其他指標判斷。") else "")
}

# ---- 測量模型：負荷量、CR、AVE ----
measure_table <- function(fit, b, ctx, o, title = T_("測量模型分析")) {
  d <- ctx$opts$d; mg <- ctx$opts$marginal
  pe <- lavaan::parameterEstimates(fit)
  ss <- lavaan::standardizedSolution(fit)
  rows <- list(); merges <- list(); seps <- integer(); r <- 0; cr_ave <- list()
  r2 <- lavaan::lavInspect(fit, "r2")
  show_om <- isTRUE(ctx$opts$omega)
  pe1 <- if ("group" %in% names(pe)) pe[pe$group == 1, ] else pe
  first <- function(x) if (length(x)) x[1] else NA_real_
  for (f in names(b$meas)) {
    its <- b$meas[[f]]
    lam <- vapply(its, function(i) ss$est.std[ss$lhs == f & ss$op == "=~" & ss$rhs == i][1], 0)
    cr <- sum(lam)^2 / (sum(lam)^2 + sum(1 - lam^2)); ave <- mean(lam^2)
    cr_ave[[f]] <- c(cr = cr, ave = ave)
    # McDonald's ω：未標準化負荷量、因素變異數與殘差變異數（Raykov, 1997；McDonald, 1999）
    om <- NA_real_
    if (show_om) {
      lu <- vapply(its, function(i) first(pe1$est[pe1$lhs == f & pe1$op == "=~" & pe1$rhs == i]), 0)
      th <- vapply(its, function(i) first(pe1$est[pe1$lhs == i & pe1$op == "~~" & pe1$rhs == i]), 0)
      ph <- first(pe1$est[pe1$lhs == f & pe1$op == "~~" & pe1$rhs == f])
      if (all(is.finite(c(lu, th, ph)))) om <- sum(lu)^2 * ph / (sum(lu)^2 * ph + sum(th))
    }
    blk <- lapply(seq_along(its), function(k) {
      p <- pe[pe$lhs == f & pe$op == "=~" & pe$rhs == its[k], ][1, ]
      fixed <- is.na(p$se) || p$se == 0
      c(b$lab_map[[f]], b$lab_map[[its[k]]], paste0(fmt(p$est, d), if (fixed) "" else stars(p$pvalue, mg)),
        if (fixed) "—" else fmt(p$se, d), fmt(lam[k], d, FALSE), fmt(r2[[its[k]]], d, FALSE),
        if (k == 1) fmt(cr, d, FALSE) else "", if (show_om) (if (k == 1) fmt(om, d, FALSE) else ""), if (k == 1) fmt(ave, d, FALSE) else "")
    })
    rows <- c(rows, blk)
    idx <- r + seq_along(its)
    merges <- c(merges, lapply(7:(8 + show_om), function(j) list(i = idx, j = j)))
    r <- r + length(its); seps <- c(seps, r)
  }
  df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  notes <- c(T_("每個構面第一題的未標準化負荷量固定為 1，作為量尺設定，故無標準誤。"),
             T_("SMC 為題目的多元相關平方（<i>R</i>²）；CR 為組合信度，建議 ≥ .70；AVE 為平均變異萃取量，建議 ≥ .50。標準化負荷量建議 ≥ .50。"),
             if (show_om) T_("McDonald's ω 以未標準化負荷量計算：ω = (Σλ)²φ / [(Σλ)²φ + Σθ]，φ 為因素變異數、θ 為殘差變異數，建議 ≥ .70。"),
             weight_note(ctx), star_note(mg))
  all_lam <- unlist(lapply(names(b$meas), function(f) vapply(b$meas[[f]], function(i) ss$est.std[ss$lhs == f & ss$op == "=~" & ss$rhs == i][1], 0)))
  crs <- vapply(cr_ave, `[[`, 0, "cr"); aves <- vapply(cr_ave, `[[`, 0, "ave")
  low <- sum(all_lam < .50, na.rm = TRUE)
  wu_m <- wu_par(sprintf(T_("測量模型分析結果如{TAB}所示。各題的標準化負荷量%s%s；各構面的組合信度（CR）%s，平均變異萃取量（AVE）%s。"),
                         wu_range(all_lam, d), if (low) sprintf(T_("，其中 %d 題低於 .50"), low) else T_("，皆高於 .50 且達顯著"),
                         wu_range(crs, d), wu_range(aves, d)),
                 if (all(crs >= .70) && all(aves >= .50)) T_("CR 皆高於 .70、AVE 皆高於 .50，顯示各構面具有良好的組合信度與收斂效度。")
                 else T_("部分構面的 CR 低於 .70 或 AVE 低於 .50，收斂效度稍嫌不足。"))
  list(table = apa_table(title, df, labels = c(T_("構面"), T_("題目"), T_("未標準化負荷量"), "<i>SE</i>", T_("標準化負荷量"), "SMC", "CR", if (show_om) "ω", "AVE"),
                         seps = utils::head(seps, -1), merge_v = 1, merges = merges, left = 1:2, notes = notes, writeup = wu_m),
       cr_ave = cr_ave)
}

# ---- 區別效度：下三角為構面相關、對角線為 √AVE、上三角為 HTMT ----
discrim_table <- function(fit, b, ctx, cr_ave) {
  fs <- names(b$meas); k <- length(fs)
  if (k < 2) return(list())
  d <- ctx$opts$d; mg <- ctx$opts$marginal
  ss <- lavaan::standardizedSolution(fit)
  dd <- b$dd[, unlist(b$meas), drop = FALSE]
  ok <- stats::complete.cases(dd) & (if (".w" %in% names(b$dd)) !is.na(b$dd$.w) else TRUE)
  R <- if (".w" %in% names(b$dd)) stats::cov.wt(dd[ok, ], wt = b$dd$.w[ok], cor = TRUE)$cor else stats::cor(dd[ok, ])
  R <- abs(R)
  htmt <- function(a, c) {
    ia <- b$meas[[a]]; ic <- b$meas[[c]]
    mono <- function(ii) { m <- R[ii, ii]; mean(m[upper.tri(m)]) }
    mean(R[ia, ic]) / sqrt(mono(ia) * mono(ic))
  }
  M <- matrix("", k, k)
  flag_fl <- FALSE; flag_ht <- FALSE
  for (i in seq_len(k)) for (j in seq_len(k)) {
    if (i == j) M[i, j] <- paste0("<b>", fmt(sqrt(cr_ave[[fs[i]]][["ave"]]), d, FALSE), "</b>")
    else if (i > j) {
      rr <- ss[ss$op == "~~" & ((ss$lhs == fs[i] & ss$rhs == fs[j]) | (ss$lhs == fs[j] & ss$rhs == fs[i])), ][1, ]
      M[i, j] <- paste0(fmt(rr$est.std, d, FALSE), stars(rr$pvalue, mg))
      if (is.finite(rr$est.std) && abs(rr$est.std) > min(sqrt(cr_ave[[fs[i]]][["ave"]]), sqrt(cr_ave[[fs[j]]][["ave"]]))) flag_fl <- TRUE
    } else {
      h <- htmt(fs[i], fs[j]); M[i, j] <- fmt(h, d, FALSE); if (h >= .85) flag_ht <- TRUE
    }
  }
  df <- data.frame(a = paste0(seq_len(k), ". ", b$lab_map[fs]), M, stringsAsFactors = FALSE)
  notes <- c(T_("對角線粗體為 AVE 的平方根；下三角為構面間的相關係數；上三角為 HTMT 值。"),
             T_("Fornell 與 Larcker（1981）標準：AVE 的平方根應大於該構面與其他構面的相關；HTMT 應小於 .85（Henseler et al., 2015）。"),
             if (flag_fl || flag_ht) sprintf(T_("有構面組合未達%s標準，區別效度可能不足。"), paste(c(if (flag_fl) "Fornell–Larcker", if (flag_ht) "HTMT"), collapse = T_("與"))),
             star_note(mg))
  hts <- unlist(lapply(seq_len(k - 1), function(i) vapply((i + 1):k, function(j) htmt(fs[i], fs[j]), 0)))
  wu_d <- wu_par(T_("區別效度分析如{TAB}所示。"),
                 if (!flag_fl) T_("各構面 AVE 的平方根皆大於該構面與其他構面的相關，符合 Fornell 與 Larcker（1981）的標準；")
                 else T_("部分構面 AVE 的平方根小於構面間的相關，未完全符合 Fornell 與 Larcker（1981）的標準；"),
                 sprintf(T_("HTMT 值%s，%s。"), wu_range(hts, d), if (!flag_ht) T_("皆小於 .85，顯示各構面具有區別效度") else T_("部分大於 .85，區別效度可能不足")))
  list(apa_table(T_("區別效度分析"), df, labels = c(T_("構面"), as.character(seq_len(k))), notes = notes, writeup = wu_d))
}

# ---- 測量恆等性（多群組） ----
invariance_table <- function(b, syntax, ctx, o) {
  d <- ctx$opts$d
  cat_ <- identical(o$sem_est, "WLSMV")
  steps <- list(list(n = T_("形貌恆等（configural）"), ge = NULL),
                list(n = T_("量尺恆等（metric）"), ge = "loadings"),
                list(n = T_("純量恆等（scalar）"), ge = c("loadings", if (cat_) "thresholds" else "intercepts")),
                if (!cat_) list(n = T_("嚴格恆等（strict）"), ge = c("loadings", "intercepts", "residuals")))
  steps <- Filter(Negate(is.null), steps)
  fits <- lapply(steps, function(s) sem_run(b, syntax, o, group.equal = s$ge))
  if (any(vapply(fits, function(f) !is.null(f$error), TRUE)))
    return(msg_table(T_("測量恆等性檢定"), paste(T_("部分模型無法估計："), paste(unique(unlist(lapply(fits, `[[`, "error"))), collapse = T_("；")))))
  fv <- lapply(fits, function(f) fit_values(f$fit))
  rows <- lapply(seq_along(steps), function(i) {
    f <- fv[[i]]
    base <- c(steps[[i]]$n, fmt(f$chisq, d), as.character(round(f$df)), fmt(f$cfi, d, FALSE), fmt(f$tli, d, FALSE),
              fmt(f$rmsea, d, FALSE), fmt(f$srmr, d, FALSE))
    if (i == 1) return(c(base, "", "", "", "", ""))
    lr <- tryCatch(suppressWarnings(lavaan::lavTestLRT(fits[[i]]$fit, fits[[i - 1]]$fit)), error = function(e) NULL)
    dchi <- if (is.null(lr)) NA else lr[2, "Chisq diff"]; ddf <- if (is.null(lr)) NA else lr[2, "Df diff"]; pp <- if (is.null(lr)) NA else lr[2, "Pr(>Chisq)"]
    c(base, paste0(fmt(dchi, d), stars(pp, ctx$opts$marginal)), as.character(ddf),
      fmt(f$cfi - fv[[i - 1]]$cfi, d, FALSE), fmt(f$rmsea - fv[[i - 1]]$rmsea, d, FALSE), "")
  })
  df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  # 判斷（Chen, 2007）
  for (i in seq_along(steps)[-1]) {
    dc <- fv[[i]]$cfi - fv[[i - 1]]$cfi; dr <- fv[[i]]$rmsea - fv[[i - 1]]$rmsea
    df[i, 12] <- if (is.finite(dc) && dc >= -.01 && (!is.finite(dr) || dr <= .015)) T_("成立") else T_("不成立")
  }
  df[1, 12] <- if (is.finite(fv[[1]]$cfi) && fv[[1]]$cfi >= .90) T_("成立") else T_("需檢視")
  hold <- df[, 12] == T_("成立"); last_ok <- if (all(hold)) length(hold) else which(!hold)[1] - 1
  wu_inv <- wu_par(sprintf(T_("跨%s的測量恆等性檢定如{TAB}所示。"), wu_lab(b$group, ctx)),
                   if (last_ok == 0) T_("形貌恆等模型的適配度不佳，各組的因素結構可能不同，不宜進行後續的組間比較。")
                   else sprintf(T_("依 Chen（2007）的標準（ΔCFI ≥ −.010 且 ΔRMSEA ≤ .015），%s成立%s。"), steps[[last_ok]]$n,
                                if (last_ok < length(steps)) sprintf(T_("，%s則不成立"), steps[[last_ok + 1]]$n) else T_("，各層級的恆等性皆成立")),
                   if (last_ok >= 3) T_("因此可以比較各組的潛在平均數與路徑係數。") else if (last_ok == 2) T_("因此可以比較各組的路徑係數（相關、迴歸係數），但不宜直接比較平均數。") else "")
  list(apa_table(sprintf(T_("跨%s的測量恆等性檢定"), lab(b$group, ctx)), df, writeup = wu_inv,
    labels = c(T_("模型"), "χ²", "<i>df</i>", "CFI", "TLI", "RMSEA", "SRMR", "Δχ²", "Δ<i>df</i>", "ΔCFI", "ΔRMSEA", T_("判斷")),
    left = 1,
    notes = c(sprintf(T_("組別：%s（各組 <i>n</i> = %s）。"), paste(b$glev, collapse = T_("、")), paste(fits[[1]]$n, collapse = T_("、"))),
              T_("每個模型與上一個模型比較；Δχ² 為校正後的卡方差異檢定。"),
              T_("判斷標準：ΔCFI ≥ −.010 且 ΔRMSEA ≤ .015 表示恆等性成立（Chen, 2007）；形貌恆等以 CFI ≥ .90 判斷。"),
              star_note(ctx$opts$marginal))))
}

# ======================================================================
# 驗證性因素分析
# ======================================================================
cfa_tables <- function(r, ctx, o) {
  lat <- r$latents
  if (!length(lat)) return(list())
  lat <- intersect(lat, names(ctx$comps))
  if (!length(lat)) return(msg_table(T_("驗證性因素分析"), T_("請把中間欄建立的「合併變項」拖進格子，每個合併變項會成為一個潛在變項。")))
  b <- sem_build(ctx, lat, group = r$group)
  if (!is.null(b$error)) return(msg_table(T_("驗證性因素分析"), b$error))
  syn <- sem_syntax(b, list())
  b1 <- b; b1$G <- 1
  res <- sem_run(b1, syn, o)
  if (!is.null(res$error)) return(msg_table(T_("驗證性因素分析"), res$error))
  mt <- measure_table(res$fit, b, ctx, o, title = T_("驗證性因素分析之測量模型"))
  out <- c(fit_table(list(res$fit), sprintf(T_("測量模型（<i>N</i> = %d）"), res$n), ctx, o, title = T_("驗證性因素分析之模型適配度")),
           list(mt$table), discrim_table(res$fit, b, ctx, mt$cr_ave))
  if (b$G > 1) out <- c(out, invariance_table(b, syn, ctx, o))
  out
}

# ======================================================================
# 結構方程模型（兩階段：測量模型 → 結構模型）
# ======================================================================
sem_tables <- function(models, r, ctx, o) {
  eqs <- Filter(function(e) length(e$dv) && length(e$iv), models)
  if (!length(eqs)) return(list())
  ttl <- T_("結構方程模型")
  if (length(r$group) && r$group %in% unlist(lapply(eqs, function(e) c(e$dv, e$iv))))
    return(msg_table(ttl, sprintf(T_("分組變項「%s」不能同時放在路徑中。"), lab(r$group, ctx))))
  b <- sem_build(ctx, character(), eqs, group = r$group)
  if (!is.null(b$error)) return(msg_table(ttl, b$error))
  if (!length(b$meas)) return(msg_table(ttl, T_("模型中沒有潛在變項；請把合併變項放入路徑（全部為觀察變項時，請改用迴歸或中介分析）。")))
  edges <- sem_edges(b, eqs)
  if (!length(edges)) return(msg_table(ttl, T_("請至少設定一條路徑。")))
  d <- ctx$opts$d; mg <- ctx$opts$marginal
  out <- list()
  # 第一階段：測量模型（所有潛在變項互相相關）
  b1 <- b; b1$G <- 1
  mres <- sem_run(b1, sem_syntax(b1, list()), o)
  if (!is.null(mres$error)) return(msg_table(ttl, paste(T_("測量模型："), mres$error)))
  mt <- measure_table(mres$fit, b, ctx, o, title = T_("測量模型分析"))
  # 第二階段：結構模型（多群組時，負荷量設為相等以比較路徑）
  syn <- sem_syntax(b, edges)
  use_boot <- identical(o$sem_ci, "boot") && is.null(ctx$w) && b$G == 1
  sres <- sem_run(b, syn, o, group.equal = if (b$G > 1) "loadings")
  if (!is.null(sres$error)) return(msg_table(ttl, paste(T_("結構模型："), sres$error)))
  fit <- sres$fit
  out <- c(fit_table(list(mres$fit, fit), c(sprintf(T_("測量模型（<i>N</i> = %d）"), mres$n),
                                           sprintf(T_("結構模型（<i>N</i> = %s）"), paste(sres$n, collapse = T_("／")))), ctx, o),
           list(mt$table), discrim_table(mres$fit, b, ctx, mt$cr_ave))
  if (b$G > 1) out <- c(out, invariance_table(b, sem_syntax(b, list()), ctx, o))

  # ---- 路徑係數 ----
  pe <- lavaan::parameterEstimates(fit); ss <- lavaan::standardizedSolution(fit)
  r2 <- lavaan::lavInspect(fit, "r2"); if (b$G == 1) r2 <- list(r2)
  G <- b$G; glab <- if (G > 1) b$glev else ""
  plab <- function(l, g) if (G > 1) paste0(l, "_g", g) else l
  get_pe <- function(l, g) pe[pe$label == plab(l, g), ][1, ]
  get_ss <- function(l, g) ss[ss$label == plab(l, g), ][1, ]
  path_rows <- lapply(edges, function(e) {
    vals <- unlist(lapply(seq_len(G), function(g) {
      p <- get_pe(e$lbl, g); s <- get_ss(e$lbl, g)
      c(paste0(fmt(p$est, d), stars(p$pvalue, mg)), fmt(p$se, d), fmt(s$est.std, d, FALSE))
    }))
    wald <- if (G > 1) {
      cons <- paste(sprintf("%s == %s", plab(e$lbl, 1), vapply(2:G, function(g) plab(e$lbl, g), "")), collapse = "\n")
      wt <- tryCatch(lavaan::lavTestWald(fit, constraints = cons), error = function(err) NULL)
      if (is.null(wt)) "" else paste0(fmt(wt$stat, d), stars(wt$p.value, mg))
    }
    c(paste(b$lab_map[[e$to]], "←", b$lab_map[[e$from]]), vals, wald)
  })
  tos <- unique(vapply(edges, `[[`, "", "to"))
  r2_rows <- lapply(tos, function(t) c(paste0(b$lab_map[[t]], T_("的 <i>R</i>²")),
    unlist(lapply(seq_len(G), function(g) c(fmt(r2[[g]][[t]], d, FALSE), "", ""))), if (G > 1) ""))
  df <- as.data.frame(do.call(rbind, c(path_rows, r2_rows)), stringsAsFactors = FALSE)
  labels <- c(T_("路徑"), rep(c("<i>B</i>", "<i>SE</i>", "β"), G), if (G > 1) T_("組間差異 Wald χ²"))
  top <- if (G > 1) list(list(values = c(T_("路徑"), glab, T_("組間差異 Wald χ²")), widths = c(1, rep(3, G), 1))) else list()
  merges <- lapply(seq_along(r2_rows), function(i) list(i = length(path_rows) + i, j = 2:4))
  if (G > 1) merges <- unlist(lapply(seq_along(r2_rows), function(i) lapply(seq_len(G), function(g) list(i = length(path_rows) + i, j = 1 + (g - 1) * 3 + 1:3))), recursive = FALSE)
  notes <- c(T_("<i>B</i> 為未標準化路徑係數，β 為標準化路徑係數。"),
             if (G > 1) T_("多群組分析時各組的因素負荷量設為相等（量尺恆等），路徑係數各組自由估計；組間差異以 Wald 檢定檢驗該路徑在各組是否相等。"),
             weight_note(ctx), star_note(mg))
  wq <- function(x) wu_q(b$lab_map[[x]])
  wu_path <- vapply(seq_len(G), function(g) {
    st <- lapply(edges, function(e) { p <- get_pe(e$lbl, g); s <- get_ss(e$lbl, g); list(e = e, b = s$est.std, p = p$pvalue) })
    sg <- Filter(function(x) wu_sig(x$p), st); ns <- Filter(function(x) !wu_sig(x$p), st)
    wu_par(if (G > 1) sprintf(T_("在%s組中，"), glab[g]) else "",
           if (length(sg)) wu_end(paste(vapply(sg, function(x) wu_eff(wq(x$e$from), wq(x$e$to), x$b,
                                                                     sprintf("β = %s, %s", fmt(x$b, 2, FALSE), wu_p(x$p))), ""), collapse = T_("；"))) else T_("各路徑皆未達顯著。"),
           if (length(sg) && length(ns)) sprintf(T_("%s的路徑則未達顯著。"), wu_and(vapply(ns, function(x) sprintf("%s → %s", b$lab_map[[x$e$from]], b$lab_map[[x$e$to]]), ""))) else "",
           sprintf(T_("模型可解釋%s。"), wu_and(vapply(tos, function(t) sprintf(T_("%s %s%% 的變異"), wq(t), fmt(r2[[g]][[t]] * 100, 1)), ""))))
  }, "")
  out <- c(out, list(apa_table(if (G > 1) sprintf(T_("結構模型路徑係數（依%s分組）"), lab(b$group, ctx)) else T_("結構模型路徑係數"), df,
                               labels = labels, top = top, seps = length(path_rows), merges = merges, left = 1, notes = notes,
                               writeup = c(paste0(T_("結構模型的路徑係數如{TAB}所示。"), wu_path[1]), wu_path[-1]))))
  # ---- 路徑圖（單一群組） ----
  if (G == 1) {
    ids <- unique(c(vapply(edges, `[[`, "", "from"), tos))
    nodes <- data.frame(id = ids, label = unname(b$lab_map[ids]), shape = ifelse(ids %in% names(b$meas), "ellipse", "rect"),
                        r2 = ifelse(ids %in% tos, vapply(ids, function(t) if (t %in% names(r2[[1]])) paste0("<i>R</i>² = ", fmt(r2[[1]][[t]], d, FALSE)) else "", ""), ""),
                        stringsAsFactors = FALSE)
    ed <- do.call(rbind, lapply(edges, function(e) {
      p <- get_pe(e$lbl, 1); s <- get_ss(e$lbl, 1)
      data.frame(from = e$from, to = e$to, label = paste0(fmt(s$est.std, d, FALSE), stars(p$pvalue, mg)), dashed = FALSE, stringsAsFactors = FALSE)
    }))
    out <- c(out, list(apa_figure(T_("CB-SEM 結構模型"), "path", list(nodes = nodes, edges = ed),
      notes = c(T_("橢圓為潛在變項，長方形為觀察變項；線上數字為標準化路徑係數（β）。"), star_note(mg)))))
  }

  # ---- 間接效果 ----
  ind <- sem_indirect_paths(edges)
  if (length(ind)) {
    bfit <- NULL
    if (use_boot) {
      bres <- sem_run(b, syn, o, boot = as.integer(o$sem_boot %||% 1000))
      if (is.null(bres$error)) bfit <- bres$fit else use_boot <- FALSE
    }
    out <- c(out, sem_indirect_table(fit, bfit, ind, edges, b, ctx, o, use_boot))
  }
  out
}

# 從外生變項到最終依變項的所有間接路徑（至少兩段）
sem_indirect_paths <- function(edges) {
  froms <- vapply(edges, `[[`, "", "from"); tos <- vapply(edges, `[[`, "", "to")
  srcs <- setdiff(unique(froms), tos); sinks <- setdiff(unique(tos), froms)
  paths <- list()
  walk <- function(node, acc) {
    nxt <- which(froms == node)
    for (i in nxt) {
      a2 <- c(acc, i)
      if (tos[i] %in% sinks && length(a2) >= 2) paths[[length(paths) + 1]] <<- a2
      if (length(a2) < 6) walk(tos[i], a2)
    }
  }
  for (s in srcs) walk(s, integer())
  paths
}

sem_indirect_table <- function(fit, bfit, ind, edges, b, ctx, o, use_boot) {
  d <- ctx$opts$d; G <- b$G
  plab <- function(l, g) if (G > 1) paste0(l, "_g", g) else l
  cf <- lavaan::coef(fit)
  # 抽樣分配：Bootstrap 或蒙地卡羅
  if (use_boot) {
    draws <- lavaan::lavInspect(bfit, "boot")
    draws <- draws[stats::complete.cases(draws), , drop = FALSE]
    method <- sprintf(T_("Bootstrap 重抽 %d 次（以 ML 估計），以百分位數法估計 95%% 信賴區間"), nrow(draws))
  } else {
    V <- lavaan::vcov(fit)
    set.seed(2026); nd <- 20000
    L <- tryCatch(chol(V), error = function(e) NULL)
    if (is.null(L)) { ev <- eigen(V, symmetric = TRUE); L <- t(ev$vectors %*% diag(sqrt(pmax(ev$values, 0)))) }
    draws <- matrix(stats::rnorm(nd * length(cf)), nd) %*% L
    draws <- sweep(draws, 2, cf, "+"); colnames(draws) <- names(cf)
    method <- T_("蒙地卡羅法（20,000 次）估計 95% 信賴區間（Preacher & Selig, 2012）")
  }
  ss <- lavaan::standardizedSolution(fit)
  rows <- list(); seps <- integer(); rr <- 0; wi <- list(p = character(), e = numeric(), lo = numeric(), hi = numeric())
  for (g in seq_len(G)) {
    # 依「起點 → 終點」分組，加上直接效果、總間接效果、總效果
    ends <- unique(lapply(ind, function(p) c(edges[[p[1]]]$from, edges[[p[length(p)]]]$to)))
    for (en in ends) {
      ps <- Filter(function(p) edges[[p[1]]]$from == en[1] && edges[[p[length(p)]]]$to == en[2], ind)
      eff <- function(lbls) {
        nm <- plab(lbls, g)
        list(est = prod(cf[nm]), dr = apply(draws[, nm, drop = FALSE], 1, prod),
             std = prod(vapply(nm, function(l) ss$est.std[ss$label == l][1], 0)))
      }
      items <- lapply(ps, function(p) c(eff(vapply(edges[p], `[[`, "", "lbl")),
        list(name = paste(b$lab_map[c(edges[[p[1]]]$from, vapply(edges[p], `[[`, "", "to"))], collapse = " → "))))
      tot_ind <- list(est = sum(vapply(items, `[[`, 0, "est")), dr = Reduce(`+`, lapply(items, `[[`, "dr")),
                      std = sum(vapply(items, `[[`, 0, "std")), name = T_("總間接效果"))
      di <- Filter(function(e) e$from == en[1] && e$to == en[2], edges)
      extra <- list(if (length(items) > 1) tot_ind)
      if (length(di)) {
        de <- c(eff(di[[1]]$lbl), list(name = T_("直接效果")))
        extra <- c(extra, list(de, list(est = de$est + tot_ind$est, dr = de$dr + tot_ind$dr, std = de$std + tot_ind$std, name = T_("總效果"))))
      }
      allit <- c(items, Filter(Negate(is.null), extra))
      for (it in items) {
        ci0 <- stats::quantile(it$dr, c(.025, .975), na.rm = TRUE)
        wi$p <- c(wi$p, paste0(if (G > 1) sprintf(T_("（%s組）"), b$glev[g]) else "", it$name)); wi$e <- c(wi$e, it$est); wi$lo <- c(wi$lo, ci0[1]); wi$hi <- c(wi$hi, ci0[2])
      }
      for (it in allit) {
        ci <- stats::quantile(it$dr, c(.025, .975), na.rm = TRUE)
        sig <- if (ci[1] > 0 || ci[2] < 0) "*" else ""
        rows[[length(rows) + 1]] <- c(if (G > 1) b$glev[g], paste(b$lab_map[[en[1]]], "→", b$lab_map[[en[2]]]), it$name,
          paste0(fmt(it$est, d), sig), fmt(stats::sd(it$dr), d), fmt(ci[1], d), fmt(ci[2], d), fmt(it$std, d, FALSE))
      }
      rr <- rr + length(allit); seps <- c(seps, rr)
    }
  }
  df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  lead <- if (G > 1) c(T_("組別"), T_("自變項 → 依變項")) else T_("自變項 → 依變項")
  notes <- c(sprintf(T_("效果值為未標準化係數；以%s。"), method), T_("*95% 信賴區間不包含 0，表示該效果達顯著。"),
             T_("β 為標準化效果值（各段標準化路徑係數相乘）。"),
             if (identical(o$sem_ci, "boot") && !use_boot) T_("加權或多群組分析時無法使用 Bootstrap，已改用蒙地卡羅法。"))
  list(apa_table(T_("結構模型之間接效果分析"), df,
    labels = c(lead, T_("效果"), T_("效果值"), "<i>SE</i>", T_("下限"), T_("上限"), "β"),
    top = list(list(values = c(lead, T_("效果"), T_("效果值"), "<i>SE</i>", T_("95% 信賴區間"), "β"), widths = c(rep(1, length(lead) + 3), 2, 1))),
    seps = utils::head(seps, -1), merge_v = seq_along(lead), left = seq_len(length(lead) + 1), notes = notes,
    writeup = wu_boot(wi$p, wi$e, wi$lo, wi$hi, d, sprintf(T_("間接效果分析如{TAB}所示（以%s）。"), method))))
}
