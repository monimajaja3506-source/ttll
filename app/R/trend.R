# 跨年度合併分析（重複橫斷面資料）：每年訪問不同的人、題目相同，合併後比較年度差異
# 表格安排參考周玉慧、朱瑞玲（2008，臺灣社會學刊 41：59–95）：
#   各年度樣本背景 → 世代 × 年度人數 → 各年度平均數與百分比（年度差異檢定、事後比較）→ 趨勢圖
#   → 合併迴歸（年度、自變項、自變項 × 年度）→（選用）跨分類隨機效果模型（CCREM，世代與時期）
# r：dvs、year、iv、ctrl、bg、birth
# o：tr_int（檢定自變項 × 年度）、tr_fig（趨勢圖）、tr_ccrem（CCREM）、tr_width（幾年為一個世代）
# 檢定：未加權用變異數分析（Scheffé）與 Pearson 卡方；加權用抽樣設計的 Wald F（Scheffé 校正）與 Rao–Scott 卡方

trend_tables <- function(r, ctx, o = list()) {
  ttl <- T_("跨年度合併分析")
  if (!length(r$year)) return(if (length(unlist(r))) msg_table(ttl, T_("請放入年度變項。資料還分在各年的檔案時，先按上方的「合併各年」。")) else list())
  yv <- r$year[1]
  if (yv %in% c(r$dvs, r$iv, r$ctrl, r$bg)) return(msg_table(ttl, T_("年度變項不能同時放在其他格子。")))
  dup <- intersect(r$iv, r$ctrl); if (length(dup)) return(msg_table(ttl, sprintf(T_("「%s」同時放在自變項與控制變項，請移除其中一個。"), lab(dup[1], ctx))))
  yl <- var_levels(ctx$dat[[yv]], yv, ctx$meta); K <- nrow(yl)
  if (K < 2) return(msg_table(ttl, T_("年度變項只有一個年度，無法比較。")))
  if (K > 30) return(msg_table(ttl, T_("年度變項超過 30 個不同的值，請確認放入的是年度。")))
  # 排除年度遺漏者；加權時權數遺漏或為 0 者也不納入
  keep <- !is.na(ctx$dat[[yv]]) & (if (is.null(ctx$w)) TRUE else !is.na(ctx$w) & ctx$w > 0)
  ctx$dat <- ctx$dat[keep, , drop = FALSE]; if (!is.null(ctx$w)) ctx$w <- ctx$w[keep]
  Y <- list(v = yv, x = as.character(ctx$dat[[yv]]), val = yl$value, lab = yl$label, K = K)
  out <- c(tr_sample(r$bg, Y, ctx), if (length(r$birth)) tr_cohort_n(r$birth[1], Y, ctx, o))
  dvs <- unique(r$dvs)
  is_cat <- vapply(dvs, function(v) tr_kind(v, ctx) == "cat", NA)
  m <- tr_means(dvs[!is_cat], Y, ctx); p <- tr_pcts(dvs[is_cat], Y, ctx)
  out <- c(out, m$tab, p$tab, if (!isFALSE(o$tr_fig)) c(m$fig, p$fig))
  if (length(c(r$iv, r$ctrl))) for (v in dvs) out <- c(out, tr_reg(v, r, Y, ctx, o, is_cat[[v]]))
  # 三類以上的依變項：合併迴歸已經說明過，不再重複
  if (isTRUE(o$tr_ccrem)) for (v in dvs) if (!(is_cat[[v]] && length(c(r$iv, r$ctrl)) && length(unique(stats::na.omit(ctx$dat[[v]]))) != 2)) out <- c(out, tryCatch(tr_ccrem(v, r, Y, ctx, o, is_cat[[v]]), error = function(e) msg_table(T_("跨分類隨機效果模型"), conditionMessage(e))))
  out
}

tr_kind <- function(v, ctx) if (identical(get_type(v, ctx), "cont")) "cont" else "cat"
tr_01 <- function(x) { u <- unique(x[!is.na(x)]); length(u) <= 2 && all(as.character(u) %in% c("0", "1")) }
# 加權平均數與標準誤（線性化；未加權時等於 SD/√n）
tr_ms <- function(x, w) {
  ok <- !is.na(x); x <- x[ok]; w <- w[ok]; n <- length(x)
  if (n < 2) return(c(n = n, m = if (n) x else NA, s = NA, se = NA))
  m <- sum(w * x) / sum(w)
  c(n = n, m = m, s = wsd(x, w), se = sqrt(sum(w^2 * (x - m)^2) * n / (n - 1)) / sum(w))
}
tr_w <- function(ctx) w_or_1(ctx$w, nrow(ctx$dat))

# 年度差異：y 對年度的檢定與兩兩比較；adj = "scheffe" 或 "bonf"
tr_test <- function(y, Y, ctx, adj = "scheffe") {
  ok <- !is.na(y); g <- factor(Y$x[ok], levels = Y$val); yy <- y[ok]; w <- tr_w(ctx)[ok]
  g <- droplevels(g); k <- nlevels(g)
  if (k < 2 || stats::var(yy) == 0) return(list(F = NA, p = NA, df1 = NA, df2 = NA, post = character(), eta = NA))
  if (is.null(ctx$w)) {
    fit <- stats::lm(yy ~ g); a <- stats::anova(fit)
    F <- a$`F value`[1]; p <- a$`Pr(>F)`[1]; df2 <- a$Df[2]; eta <- a$`Sum Sq`[1] / sum(a$`Sum Sq`)
  } else {
    fit <- survey::svyglm(y ~ g, design_of(data.frame(y = yy, g = g, .w = w))); df2 <- stats::df.residual(fit); eta <- NA
    # 某些年度完全沒有人選（變異數為 0）時共變數矩陣不可逆，整體檢定留空
    b0 <- stats::coef(fit)[-1]; F <- tryCatch(drop(t(b0) %*% solve(stats::vcov(fit)[-1, -1, drop = FALSE], b0)) / (k - 1), error = function(e) NA_real_)
    p <- stats::pf(F, k - 1, df2, lower.tail = FALSE)
  }
  b <- stats::coef(fit); V <- stats::vcov(fit); post <- character(); L <- Y$lab[match(levels(g), Y$val)]
  if (isTRUE(p < .05) || adj == "bonf") for (i in 1:(k - 1)) for (j in (i + 1):k) {
    cc <- rep(0, k); if (i > 1) cc[i] <- 1; cc[j] <- cc[j] - 1
    e <- sum(cc * b); f <- e^2 / drop(t(cc) %*% V %*% cc)
    if (!is.finite(f)) next
    pp <- if (adj == "scheffe") stats::pf(f / (k - 1), k - 1, df2, lower.tail = FALSE)
          else min(1, stats::pf(f, 1, df2, lower.tail = FALSE) * k * (k - 1) / 2)
    if (isTRUE(pp < .05)) post <- c(post, if (e > 0) paste(L[i], ">", L[j]) else paste(L[j], ">", L[i]))
  }
  list(F = F, p = p, df1 = k - 1, df2 = df2, post = post, eta = eta)
}
# 類別變項 × 年度的卡方檢定
tr_chi <- function(x, Y, ctx) {
  ok <- !is.na(x); g <- factor(Y$x[ok]); z <- factor(as.character(x[ok]))
  if (nlevels(g) < 2 || nlevels(z) < 2) return(list(stat = NA, p = NA, txt = ""))
  if (is.null(ctx$w)) {
    t <- suppressWarnings(stats::chisq.test(table(z, g), correct = FALSE))
    list(stat = unname(t$statistic), p = t$p.value, df1 = unname(t$parameter), n = sum(ok), chi = TRUE)
  } else {
    t <- survey::svychisq(~z + g, design_of(data.frame(z = z, g = g, .w = tr_w(ctx)[ok])), statistic = "F")
    list(stat = unname(t$statistic), p = unname(t$p.value), df1 = unname(t$parameter[1]), df2 = unname(t$parameter[2]), n = sum(ok), chi = FALSE)
  }
}
tr_chi_lab <- function(ctx) if (is.null(ctx$w)) "χ²" else T_("Rao–Scott <i>F</i>")
tr_note_w <- function(ctx) if (!is.null(ctx$w)) T_("人數為未加權樣本數；平均數、標準差、百分比與檢定皆為加權後結果。")

# ---- 各年度樣本背景 ----
tr_sample <- function(vars, Y, ctx) {
  if (!length(vars)) return(list())
  d <- ctx$opts$d; w <- tr_w(ctx); rows <- list(); merges <- list(); seps <- integer(); r <- 0; sig <- character()
  for (v in unique(vars)) {
    x <- ctx$dat[[v]]
    if (tr_kind(v, ctx) == "cat") {
      lv <- var_levels(x, v, ctx$meta); t <- tr_chi(x, Y, ctx)
      cells <- lapply(seq_len(Y$K), function(k) { s <- Y$x == Y$val[k] & !is.na(x); wn <- vapply(lv$value, function(z) sum(w[s & as.character(x) == z]), 0)
        cbind(as.character(vapply(lv$value, function(z) sum(s & as.character(x) == z), 0)), if (sum(wn) > 0) fmt(wn / sum(wn) * 100, 1) else "") })
      b <- data.frame(a = lab(v, ctx), b = lv$label, do.call(cbind, cells), t = paste0(fmt(t$stat, d), stars(t$p, ctx$opts$marginal)), stringsAsFactors = FALSE)
      p <- t$p
    } else {
      xx <- as.numeric(x); t <- tr_test(xx, Y, ctx); p <- t$p
      cells <- lapply(Y$val, function(k) { z <- tr_ms(xx[Y$x == k], w[Y$x == k]); cbind(fmt(z["m"], d), sprintf("(%s)", fmt(z["s"], d))) })
      b <- data.frame(a = lab(v, ctx), b = T_("平均數（標準差）"), do.call(cbind, cells), t = paste0(fmt(t$F, d), stars(p, ctx$opts$marginal), "ᵃ"), stringsAsFactors = FALSE)
    }
    if (wu_sig(p)) sig <- c(sig, wu_lab(v, ctx))
    names(b) <- paste0("c", seq_along(b)); rows[[v]] <- b
    merges[[length(merges) + 1]] <- list(i = (r + 1):(r + nrow(b)), j = ncol(b)); r <- r + nrow(b); seps <- c(seps, r)
  }
  ny <- vapply(Y$val, function(k) sum(Y$x == k), 0L)
  anyc <- any(vapply(unique(vars), function(v) tr_kind(v, ctx) == "cont", NA))
  notes <- c(sprintf(T_("各年樣本數：%s；合計 %d 人。"), paste(sprintf("%s <i>n</i> = %d", Y$lab, ny), collapse = T_("、")), sum(ny)), weight_note(ctx), tr_note_w(ctx),
             if (anyc) T_("ᵃ 為各年平均數差異的 <i>F</i> 值。"), star_note(ctx$opts$marginal))
  list(apa_table(T_("各年度樣本背景"), do.call(rbind, rows),
    labels = c(T_("背景變項"), T_("類別"), rep(c(T_("人數"), "%"), Y$K), tr_chi_lab(ctx)),
    top = list(list(values = c("", Y$lab, ""), widths = c(2, rep(2, Y$K), 1))), seps = seps, merge_v = 1, merges = merges, left = 1:2, notes = notes,
    writeup = wu_par(sprintf(T_("本研究合併 %d 個年度的調查資料，共 %d 人（%s），各年度的樣本背景如{TAB}所示。"), Y$K, sum(ny), paste(sprintf("%s %d", Y$lab, ny), collapse = T_("、"))),
      if (length(sig)) sprintf(T_("各年度樣本在%s的分布有顯著差異，後續分析應將這些變項納入控制。"), wu_some(sig)) else T_("各年度樣本的背景分布沒有顯著差異。"))))
}

# ---- 世代 × 年度 ----
tr_cohort <- function(b, width) { b <- as.numeric(b); s <- floor(b / width) * width; ifelse(is.na(b), NA, s) }
tr_cohort_lab <- function(s, width) if (width == 1) as.character(s) else sprintf("%d–%d", as.integer(s), as.integer(s + width - 1))
tr_width <- function(o) { w <- suppressWarnings(as.integer(o$tr_width %||% 5)); if (is.na(w) || w < 1) 5L else w }
tr_cohort_n <- function(bv, Y, ctx, o) {
  wd <- tr_width(o); s <- suppressWarnings(tr_cohort(ctx$dat[[bv]], wd)); u <- sort(unique(s[!is.na(s)]))
  if (!length(u) || length(u) > 60) return(msg_table(T_("各世代在各年度的人數"), T_("出生年變項沒有可用的數值，或世代超過 60 個，請確認放入的是出生年。")))
  m <- table(factor(s, u), factor(Y$x, Y$val)); m <- unclass(cbind(m, rowSums(m))); m <- rbind(m, colSums(m))
  df <- data.frame(a = c(tr_cohort_lab(u, wd), T_("合計")), apply(m, 2, as.character), pc = fmt(m[, ncol(m)] / m[nrow(m), ncol(m)] * 100, 1), stringsAsFactors = FALSE)
  list(apa_table(T_("各世代在各年度的人數"), df, labels = c(T_("出生年"), Y$lab, T_("合計"), "%"), seps = length(u), left = 1,
    notes = c(sprintf(T_("每 %d 年為一個出生世代；數字為未加權人數，排除出生年遺漏者。"), wd)),
    writeup = wu_par(sprintf(T_("以每 %d 年為一個出生世代，共 %d 個世代，各世代在各年度的人數如{TAB}所示。"), wd, length(u)))))
}

# ---- 各年度平均數 ----
tr_means <- function(vars, Y, ctx) {
  if (!length(vars)) return(list())
  d <- ctx$opts$d; w <- tr_w(ctx); sd_on <- Y$K <= 5; rows <- list(); st <- list()
  for (v in vars) {
    x <- as.numeric(ctx$dat[[v]]); m <- vapply(Y$val, function(k) tr_ms(x[Y$x == k], w[Y$x == k]), numeric(4)); t <- tr_test(x, Y, ctx)
    cells <- unlist(lapply(seq_len(Y$K), function(k) c(fmt(m["m", k], d), if (sd_on) fmt(m["s", k], d))))
    rows[[v]] <- c(lab(v, ctx), as.character(sum(m["n", ])), cells, paste0(fmt(t$F, d), stars(t$p, ctx$opts$marginal)), paste(t$post, collapse = T_("；")))
    st[[v]] <- list(m = m, t = t, rng = range(x, na.rm = TRUE))
  }
  df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  per <- if (sd_on) 2 else 1
  tab <- apa_table(T_("各年度平均數與年度差異"), df, labels = c(T_("變項"), "<i>n</i>", rep(c("<i>M</i>", if (sd_on) "<i>SD</i>"), Y$K), "<i>F</i>", T_("事後比較")),
    top = list(list(values = c("", Y$lab, ""), widths = c(2, rep(per, Y$K), 2))), left = 1,
    notes = c(weight_note(ctx), tr_note_w(ctx), if (is.null(ctx$w)) T_("<i>F</i> 值為以年度為組別的單因子變異數分析。") else T_("<i>F</i> 值為加權後年度差異的 Wald 檢定。"),
              T_("事後比較採 Scheffé 法，只在 <i>F</i> 值達顯著時進行。"), star_note(ctx$opts$marginal)),
    writeup = tr_wu_means(st, Y, ctx))
  # 趨勢圖：量尺相同的變項畫在一起
  key <- vapply(st, function(s) paste(s$rng, collapse = "_"), ""); figs <- list()
  for (k in unique(key)) for (vs in split(vars[key == k], ceiling(seq_len(sum(key == k)) / 6))) {
    M <- do.call(rbind, lapply(st[vs], function(s) s$m["m", ])); S <- do.call(rbind, lapply(st[vs], function(s) s$m["se", ]))
    figs[[length(figs) + 1]] <- tr_fig(if (length(vs) == 1) sprintf(T_("%s的跨年度趨勢"), lab(vs, ctx)) else T_("各變項平均數的跨年度趨勢"), M, S, vapply(vs, lab, "", ctx = ctx), Y$lab, T_("平均數"), ctx)
  }
  list(tab = list(tab), fig = figs)
}
tr_dir_txt <- function(m, d, Y, unit = "") paste(sprintf("%s %s%s", Y$lab, fmt(m, d), unit), collapse = T_("、"))
tr_wu_means <- function(st, Y, ctx) {
  d <- ctx$opts$d; sg <- vapply(st, function(s) wu_sig(s$t$p), NA)
  s1 <- vapply(names(st)[sg], function(v) { s <- st[[v]]
    paste0(sprintf(T_("%s在各年度間有顯著差異，%s；各年平均數為 %s"), wu_lab(v, ctx), wu_F(s$t$F, s$t$df1, s$t$df2, s$t$p), tr_dir_txt(s$m["m", ], d, Y)),
           if (length(s$t$post)) sprintf(T_("，事後比較為 %s"), paste(s$t$post, collapse = T_("、"))) else T_("，但事後比較未發現任兩年之間有顯著差異"), if (wu_en()) "." else "。") }, "")
  ns <- names(st)[!sg]
  wu_par(T_("各年度的平均數與差異檢定如{TAB}所示。"), s1, if (length(ns)) sprintf(T_("%s在各年度間沒有顯著差異。"), wu_some(vapply(ns, wu_lab, "", ctx = ctx))))
}

# ---- 各年度百分比 ----
tr_pcts <- function(vars, Y, ctx) {
  if (!length(vars)) return(list())
  d <- ctx$opts$d; w <- tr_w(ctx); rows <- list(); merges <- list(); seps <- integer(); r <- 0; st <- list(); figs <- list()
  for (v in vars) {
    x <- ctx$dat[[v]]; lv <- var_levels(x, v, ctx$meta); one <- tr_01(x) && "1" %in% lv$value
    if (one) lv <- lv[lv$value == "1", ]
    t <- tr_chi(x, Y, ctx)
    z <- lapply(lv$value, function(k) { y <- ifelse(is.na(x), NA, as.numeric(as.character(x) == k))
      list(m = vapply(Y$val, function(g) tr_ms(y[Y$x == g], w[Y$x == g]), numeric(4)), post = if (isTRUE(t$p < .05)) tr_test(y, Y, ctx, "bonf")$post else character()) })
    M <- do.call(rbind, lapply(z, function(q) q$m["m", ] * 100)); S <- do.call(rbind, lapply(z, function(q) q$m["se", ] * 100))
    b <- data.frame(a = lab(v, ctx), b = lv$label, n = as.character(sum(!is.na(x))), matrix(fmt(M, 1), nrow(M)), ch = { z0 <- M[, Y$K] - M[, 1]; ifelse(is.na(z0), "", sprintf("%+.1f", z0)) },
                    t = paste0(fmt(t$stat, d), stars(t$p, ctx$opts$marginal)), p = vapply(z, function(q) paste(q$post, collapse = T_("；")), ""), stringsAsFactors = FALSE)
    names(b) <- paste0("c", seq_along(b)); rows[[v]] <- b; i <- (r + 1):(r + nrow(b)); nc <- ncol(b)
    merges <- c(merges, list(list(i = i, j = 3), list(i = i, j = nc - 1))); r <- r + nrow(b); seps <- c(seps, r)
    st[[v]] <- list(M = M, S = S, t = t, lv = lv, one = one, post = lapply(z, `[[`, "post"))
    # 只有兩類時兩條線互為鏡像，只畫第一類
    if (!one) { nn <- if (nrow(M) == 2) 1 else min(8, nrow(M))
      figs[[length(figs) + 1]] <- tr_fig(sprintf(T_("%s的跨年度趨勢"), lab(v, ctx)), M[seq_len(nn), , drop = FALSE], S[seq_len(nn), , drop = FALSE], lv$label[seq_len(nn)], Y$lab,
                                         if (nn == 1) sprintf(T_("「%s」的百分比"), lv$label[1]) else "%", ctx) }
  }
  ones <- vars[vapply(st, `[[`, NA, "one")]
  if (length(ones)) figs <- c(lapply(unname(split(ones, ceiling(seq_along(ones) / 6))), function(vs) {
    lb <- vapply(vs, lab, "", ctx = ctx); pf <- if (length(lb) > 1) common_prefix(lb) else ""; pf <- if (nchar(pf) >= 4 && all(nchar(lb) > nchar(pf))) pf else ""
    tr_fig(if (length(vs) == 1) sprintf(T_("%s的跨年度趨勢"), lb) else if (nzchar(pf)) sprintf(T_("%s的跨年度趨勢"), sub("[－：:（(、[:space:]-]+$", "", pf)) else T_("各項目百分比的跨年度趨勢"),
           do.call(rbind, lapply(st[vs], `[[`, "M")), do.call(rbind, lapply(st[vs], `[[`, "S")), substring(lb, nchar(pf) + 1), Y$lab, "%", ctx) }), figs)
  tab <- apa_table(T_("各年度百分比與年度差異"), do.call(rbind, rows),
    labels = c(T_("變項"), T_("類別"), "<i>n</i>", Y$lab, T_("變化"), tr_chi_lab(ctx), T_("事後比較")), seps = seps, merge_v = 1, merges = merges, left = 1:2,
    notes = c(sprintf(T_("各年欄位為有效百分比（%%）；變化為 %s 減 %s 的百分點。"), Y$lab[Y$K], Y$lab[1]), weight_note(ctx), tr_note_w(ctx),
              if (is.null(ctx$w)) T_("χ² 為 Pearson 卡方檢定。") else T_("檢定為 Rao–Scott 校正的卡方檢定（<i>F</i> 值）。"),
              T_("事後比較為各類別的年度兩兩比較（Bonferroni 校正），只在整體檢定達顯著時進行。"), star_note(ctx$opts$marginal)),
    writeup = tr_wu_pcts(st, Y, ctx))
  list(tab = list(tab), fig = figs)
}
tr_wu_pcts <- function(st, Y, ctx) {
  sg <- vapply(st, function(s) wu_sig(s$t$p), NA)
  s1 <- vapply(names(st)[sg], function(v) { s <- st[[v]]; t <- s$t
    k <- if (nrow(s$M) == 1) 1 else which.max(abs(s$M[, Y$K] - s$M[, 1]))
    stat <- if (t$chi) sprintf("χ²(%d, <i>N</i> = %d) = %s, %s", as.integer(t$df1), as.integer(t$n), fmt(t$stat, 2), wu_p(t$p)) else wu_F(t$stat, t$df1, t$df2, t$p)
    paste0(sprintf(T_("%s的分布在各年度間有顯著差異，%s"), wu_lab(v, ctx), stat),
           if (s$one) sprintf(T_("；各年比例為 %s"), tr_dir_txt(s$M[1, ], 1, Y, "%")) else sprintf(T_("；其中變化最大的是「%s」，各年比例為 %s"), s$lv$label[k], tr_dir_txt(s$M[k, ], 1, Y, "%")),
           if (length(s$post[[k]])) sprintf(T_("，事後比較為 %s"), paste(s$post[[k]], collapse = T_("、"))) else "", if (wu_en()) "." else "。") }, "")
  ns <- names(st)[!sg]
  wu_par(T_("各年度的百分比與差異檢定如{TAB}所示。"), s1, if (length(ns)) sprintf(T_("%s的分布在各年度間沒有顯著差異。"), wu_some(vapply(ns, wu_lab, "", ctx = ctx))))
}

# ---- 合併迴歸 ----
tr_reg <- function(dv, r, Y, ctx, o, cat) {
  iv <- setdiff(unique(r$iv), dv); ctrl <- setdiff(unique(r$ctrl), dv); yv <- Y$v
  ttl <- sprintf(T_("%s的跨年度合併迴歸分析"), lab(dv, ctx))
  nl <- length(unique(stats::na.omit(ctx$dat[[dv]])))
  if (cat && nl != 2) return(msg_table(ttl, T_("依變項有三個以上的類別，這裡只列趨勢表。要做迴歸，請先在「資料清理」合併成兩類，或改用多元邏輯斯迴歸並把年度放入自變項。")))
  if (!length(c(iv, ctrl))) return(list())
  fam <- if (cat) "logistic" else "linear"
  ctx$vtype[[yv]] <- Y$val[1]; ctx$opts$show_delta <- TRUE
  sv <- c(dv, yv, iv, ctrl)
  ms <- list(list(dv = dv, iv = yv, ctrl = ctrl, sample_vars = sv))
  ix <- list(); any_c <- FALSE
  if (length(iv)) ms <- c(ms, list(list(dv = dv, iv = c(yv, iv), ctrl = ctrl, sample_vars = sv)))
  if (length(iv) && !isFALSE(o$tr_int)) {
    cc <- stats::complete.cases(ctx$dat[, unique(sv), drop = FALSE]); w <- tr_w(ctx)
    for (v in iv) {
      ex <- expand_var(ctx$dat[[v]], v, get_type(v, ctx), ctx$meta); rr <- ex$rows[!ex$rows$header, ]; cont <- identical(get_type(v, ctx), "cont"); any_c <- any_c || cont
      hd <- ex$rows$label[ex$rows$header]
      for (j in seq_along(ex$X)) {
        x <- ex$X[[j]]; if (cont) x <- x - wmean(x[cc], w[cc])
        lb <- if (length(hd)) paste0(sub("[（(].*$", "", hd), T_("－"), trimws(rr$label[j])) else rr$label[j]
        nk <- character()
        for (k in 2:Y$K) { nm <- paste0(names(ex$X)[j], " × ", Y$val[k]); ctx$dat[[nm]] <- x * (Y$x == Y$val[k]); ctx$meta$label[[nm]] <- paste0(lb, " × ", Y$lab[k]); ctx$vtype[[nm]] <- "cont"; nk <- c(nk, nm) }
        ix[[length(ix) + 1]] <- list(v = v, key = names(ex$X)[j], lab = lb, inter = nk)
      }
    }
    ms <- c(ms, list(list(dv = dv, iv = c(yv, iv, unlist(lapply(ix, `[[`, "inter"))), ctrl = ctrl, sample_vars = sv)))
  }
  main <- reg_table(ms, ctx, fam, title = ttl, extra_notes = c(sprintf(T_("年度的參照組為 %s。"), Y$lab[1]),
    if (length(ix)) T_("含年度交互作用的模型中，自變項的係數是參照年度的效果，交互作用項是該年度與參照年度的效果差異。"),
    if (any_c) T_("計算交互作用項時，連續自變項先減去平均數。")))
  if (!length(ix)) return(main)
  f <- fit_model(ms[[3]], ctx, fam)
  if (!is.null(f$error)) return(main)
  c(main, tr_slopes(f, ix, iv, dv, Y, ctx, fam))
}
# 各年度的自變項效果（由含交互作用的模型計算）與交互作用檢定
tr_slopes <- function(f, ix, iv, dv, Y, ctx, fam) {
  d <- ctx$opts$d; mg <- ctx$opts$marginal; b <- stats::setNames(f$co$B, f$co$key); V <- f$vc; df <- f$info$df
  tF <- fam == "linear" || !is.null(ctx$w)
  pv <- function(z) if (tF) 2 * stats::pt(-abs(z), df) else 2 * stats::pnorm(-abs(z))
  res <- lapply(ix, function(q) {
    e <- lapply(seq_len(Y$K), function(k) { ks <- c(q$key, if (k > 1) q$inter[k - 1]); if (!all(ks %in% names(b))) return(c(NA, NA, NA))
      B <- sum(b[ks]); s <- sqrt(sum(V[ks, ks])); c(B, s, pv(B / s)) })
    list(q = q, e = do.call(rbind, e))
  })
  tst <- lapply(stats::setNames(iv, iv), function(v) {
    ks <- intersect(unlist(lapply(ix, function(q) if (q$v == v) q$inter)), names(b)); q <- length(ks); if (!q) return(list(s = NA, p = NA))
    W <- tryCatch(drop(t(b[ks]) %*% solve(V[ks, ks, drop = FALSE], b[ks])), error = function(e) NA)
    if (tF) list(s = W / q, p = stats::pf(W / q, q, df, lower.tail = FALSE), df1 = q, df2 = df) else list(s = W, p = stats::pchisq(W, q, lower.tail = FALSE), df1 = q)
  })
  rows <- lapply(res, function(z) c(z$q$lab, unlist(lapply(seq_len(Y$K), function(k) c(paste0(fmt(z$e[k, 1], d), stars(z$e[k, 3], mg)), fmt(z$e[k, 2], d)))),
                                    paste0(fmt(tst[[z$q$v]]$s, d), stars(tst[[z$q$v]]$p, mg))))
  vv <- vapply(ix, `[[`, "", "v"); merges <- lapply(unique(vv), function(v) list(i = which(vv == v), j = 2 + 2 * Y$K))
  tl <- if (tF) "<i>F</i>" else "Wald χ²"; yq <- wu_q(f$dv_lab)
  s1 <- vapply(iv, function(v) { t <- tst[[v]]; z <- res[vv == v]
    stat <- if (tF) wu_F(t$s, t$df1, t$df2, t$p) else sprintf("Wald χ²(%d) = %s, %s", as.integer(t$df1), fmt(t$s, 2), wu_p(t$p))
    if (is.na(t$p)) return("")
    if (wu_sig(t$p)) paste0(sprintf(T_("%s與%s的關係隨年度改變（%s）"), wu_lab(v, ctx), yq, stat),
      if (length(z) == 1) sprintf(T_("，各年的係數為 %s"), paste(sprintf("%s <i>B</i> = %s (%s)", Y$lab, fmt(z[[1]]$e[, 1], d), wu_p(z[[1]]$e[, 3])), collapse = T_("、"))) else "", if (wu_en()) "." else "。")
    else sprintf(T_("%s與%s的關係在各年度間沒有顯著差異（%s）。"), wu_lab(v, ctx), yq, stat) }, "")
  list(apa_table(sprintf(T_("各年度自變項對%s的效果"), lab(dv, ctx)), as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE),
    labels = c(T_("自變項"), rep(c("<i>B</i>", "<i>SE</i>"), Y$K), tl), top = list(list(values = c("", Y$lab, T_("年度差異")), widths = c(1, rep(2, Y$K), 1))),
    merges = merges, left = 1, notes = c(T_("由含年度交互作用的模型計算各年度的係數，控制變項的效果設為各年相同。最後一欄檢定各年度的係數是否相同。"),
      if (fam == "logistic") T_("<i>B</i> 為對數勝算比。"), weight_note(ctx), se_note(list(f), ctx), star_note(mg)),
    writeup = wu_par(T_("各年度的效果與年度差異檢定如{TAB}所示。"), s1)))
}

# ---- 跨分類隨機效果模型（CCREM） ----
tr_ccrem <- function(dv, r, Y, ctx, o, cat) {
  ttl <- sprintf(T_("%s的跨分類隨機效果模型"), lab(dv, ctx)); d <- ctx$opts$d; mg <- ctx$opts$marginal
  if (!length(r$birth)) return(msg_table(ttl, T_("請放入出生年，才能分出世代。")))
  y0 <- ctx$dat[[dv]]
  if (cat) { if (length(unique(stats::na.omit(y0))) != 2) return(msg_table(ttl, T_("依變項有三個以上的類別，無法估計。")))
    ty <- get_type(dv, ctx); y <- ifelse(is.na(y0), NA, as.numeric(as.character(y0) != ty)) } else y <- as.numeric(y0)
  wd <- tr_width(o); iv <- setdiff(unique(r$iv), dv); ctrl <- setdiff(unique(r$ctrl), dv)
  dd <- data.frame(y = y, .c = tr_cohort(ctx$dat[[r$birth[1]]], wd), .p = factor(Y$x, Y$val)); info <- list()
  for (v in c(ctrl, iv)) { ex <- expand_var(ctx$dat[[v]], v, get_type(v, ctx), ctx$meta); rr <- ex$rows[!ex$rows$header, ]; hd <- ex$rows$label[ex$rows$header]
    for (j in seq_along(ex$X)) { k <- paste0("x", length(info) + 1); dd[[k]] <- ex$X[[j]]
      info[[k]] <- list(iv = v %in% iv, cont = identical(get_type(v, ctx), "cont"), lab = if (length(hd)) paste0(sub("[（(].*$", "", hd), T_("－"), trimws(rr$label[j])) else rr$label[j]) } }
  dd <- dd[stats::complete.cases(dd), ]
  for (k in names(info)) { if (stats::var(dd[[k]]) == 0) { info[[k]] <- NULL; next }; if (info[[k]]$cont) dd[[k]] <- dd[[k]] - mean(dd[[k]]) }
  cs <- sort(unique(dd$.c)); dd$.c <- factor(dd$.c, cs); nc <- length(cs); np <- nlevels(droplevels(dd$.p))
  if (nrow(dd) < 50 || nc < 3) return(msg_table(ttl, T_("有效樣本或世代太少，無法估計。")))
  kc <- names(info)[!vapply(info, `[[`, NA, "iv")]; ki <- names(info)[vapply(info, `[[`, NA, "iv")]
  sets <- c(list(character()), if (length(kc)) list(kc), if (length(ki)) list(c(kc, ki)))
  # 概似比檢定的重估只需要概似值，不必計算標準誤用的導數
  est <- function(x, re = c("(1|.c)", "(1|.p)")) { cd <- length(re) == 2;  fm <- stats::as.formula(paste("y ~", paste(c("1", x, re), collapse = "+")))
    suppressMessages(suppressWarnings(if (cat) lme4::glmer(fm, dd, family = stats::binomial(), control = lme4::glmerControl(optimizer = "bobyqa", calc.derivs = cd)) else lmerTest::lmer(fm, dd, REML = TRUE))) }
  fits <- lapply(sets, function(x) { m <- est(x); vc <- as.data.frame(lme4::VarCorr(m)); g <- function(n) vc$vcov[vc$grp == n]; ll <- as.numeric(stats::logLik(m))
    pr <- function(re) stats::pchisq(max(0, 2 * (ll - as.numeric(stats::logLik(est(x, re))))), 1, lower.tail = FALSE) / 2
    v <- c(p = g(".p"), c = g(".c"), e = if (cat) pi^2 / 3 else g("Residual"))
    s <- summary(m)$coefficients
    list(m = m, b = data.frame(k = sub("(Intercept)", "0", rownames(s), fixed = TRUE), B = s[, 1], SE = s[, 2], p = s[, ncol(s)]), v = v, pv = c(p = pr("(1|.c)"), c = pr("(1|.p)")),
         re = lme4::ranef(m, condVar = TRUE), sing = lme4::isSingular(m), n = nrow(dd)) })
  M <- length(fits)
  frow <- function(k, l, s) c(s, l, unlist(lapply(fits, function(f) { b <- f$b[f$b$k == k, ]; if (nrow(b)) c(paste0(fmt(b$B, d), stars(b$p, mg)), fmt(b$SE, d)) else c("", "") })))
  vrow <- function(k, l) c(T_("變異數成分"), l, unlist(lapply(fits, function(f) c(paste0(fmt(f$v[k], d), if (k != "e") stars(f$pv[k], mg)), sprintf("%s%%", fmt(f$v[k] / sum(f$v) * 100, 2))))))
  rows <- c(list(frow("0", T_("截距"), T_("固定效果"))), lapply(names(info), function(k) frow(k, info[[k]]$lab, T_("固定效果"))),
            list(vrow("p", T_("時期效應")), vrow("c", T_("世代效應")), vrow("e", T_("個人效應"))), list(c(T_("模型資訊"), "<i>N</i>", unlist(lapply(fits, function(f) c(as.character(f$n), ""))))))
  nf <- 1 + length(info); by <- as.numeric(ctx$dat[[r$birth[1]]]); yrs <- suppressWarnings(as.numeric(Y$val)); span <- diff(range(yrs, na.rm = TRUE))
  warn <- c(if (np < 5) sprintf(T_("<b>注意：只有 %d 個年度。</b>時期的變異數由 %d 個數值估計，很不穩定，不宜解讀為「有」或「沒有」時期效應。"), np, np),
            if (is.finite(span) && span < 2 * wd) sprintf(T_("<b>注意：最早與最晚的年度只相隔 %d 年。</b>同一世代在各年度的年齡幾乎相同，世代差異與年齡差異無法分開；放入年齡為控制變項也不能解決。周玉慧、朱瑞玲（2008）的三次調查共相隔 10 年。"), as.integer(span)),
            if (any(vapply(fits, `[[`, NA, "sing"))) T_("至少一個模型的時期或世代變異數估計為 0（邊界解）。"))
  notes <- c(warn, T_("依周玉慧、朱瑞玲（2008）的分析步驟：模型一只有隨機效果，之後依序加入控制變項與自變項；世代與時期為互相交叉的隨機效果。"),
             T_("固定效果的兩欄為係數與標準誤；變異數成分的兩欄為變異數與占總變異的百分比，星號為概似比檢定。"), T_("連續變項以總平均數中心化。"),
             if (cat) T_("二分依變項採邏輯斯模型，個人層次的變異數固定為 π²/3。"), if (!is.null(ctx$w)) T_("這個模型沒有加權。"), star_note(mg))
  f1 <- fits[[1]]; pc <- f1$v / sum(f1$v) * 100
  t1 <- apa_table(ttl, as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE), labels = c("", "", rep(c("B", "SE"), M)),
    top = list(list(values = c("", paste0(T_("模型"), if (wu_en()) " " else "", zh_num(seq_len(M)))), widths = c(2, rep(2, M)))), seps = c(nf, nf + 3), merge_v = 1, left = 1:2, notes = notes,
    writeup = wu_par(sprintf(T_("以出生世代與調查年度為交叉的隨機效果，結果如{TAB}所示。在沒有加入任何變項的模型中，時期占總變異的 %s%%，世代占 %s%%，其餘為個人差異。"), fmt(pc["p"], 2), fmt(pc["c"], 2)),
      if (np < 5 || isTRUE(span < 2 * wd)) T_("由於調查年度少且相隔近，本研究不據此區分年齡、時期與世代效應。")))
  # 各時期、各世代的隨機效果（模型一與控制背景後）
  sh <- fits[seq_len(min(2, if (length(kc)) 2 else 1))]
  re <- function(f, g) { z <- f$re[[g]]; data.frame(k = rownames(z), e = z[[1]], s = sqrt(attr(z, "postVar")[1, 1, ])) }
  blk <- function(g, l, labf) { a <- lapply(sh, re, g); cbind(l, labf(a[[1]]$k), do.call(cbind, lapply(a, function(q) cbind(fmt(q$e, d), fmt(q$s, d))))) }
  cl <- function(k) tr_cohort_lab(as.numeric(k), wd)
  B1 <- blk(".p", T_("時期"), function(k) Y$lab[match(k, Y$val)]); B2 <- blk(".c", T_("世代"), cl)
  nm <- c(T_("未加入變項"), T_("加入控制變項"))[seq_along(sh)]
  t2 <- apa_table(sprintf(T_("%s的時期與世代隨機效果"), lab(dv, ctx)), as.data.frame(rbind(B1, B2), stringsAsFactors = FALSE), labels = c("", "", rep(c(T_("估計值"), "SE"), length(sh))),
    top = list(list(values = c("", nm), widths = c(2, rep(2, length(sh))))), seps = nrow(B1), merge_v = 1, left = 1:2, notes = c(T_("估計值為與總平均的差距（經收縮的估計值）。"), warn[seq_len(min(1, length(warn)))]))
  E <- lapply(sh, re, ".c")
  fg <- tr_fig(sprintf(T_("各出生世代的%s（世代隨機效果）"), lab(dv, ctx)), do.call(rbind, lapply(E, `[[`, "e")), NULL, nm, cl(E[[1]]$k), T_("與總平均的差距"), ctx, h0 = TRUE, xlab = T_("出生年"))
  list(t1, t2, fg)
}

# ---- 折線圖 ----
tr_fig <- function(title, M, S, names, x, ylab, ctx, h0 = FALSE, xlab = "") {
  ci <- !is.null(S) && nrow(M) <= 3
  apa_figure(title, "trend", list(m = unname(M), s = if (ci) unname(S), names = unname(names), x = x, ylab = ylab, xlab = xlab, h0 = h0),
             notes = c(if (ci) T_("垂直線為 95% 信賴區間。"), if (!h0) weight_note(ctx)))
}
draw_trend <- function(dat) {
  m <- dat$m; k <- nrow(m); p <- ncol(m); lo <- m; hi <- m
  if (!is.null(dat$s)) { lo <- m - 1.96 * dat$s; hi <- m + 1.96 * dat$s }
  rng <- range(c(lo, hi, if (dat$h0) 0), na.rm = TRUE); if (diff(rng) == 0) rng <- rng + c(-.5, .5); pad <- diff(rng) * .08
  leg_t <- if (k > 1) wrap_chars(dat$names, 40) else character()
  nl <- sum(lengths(strsplit(leg_t, "\n")))
  op <- graphics::par(mar = c(if (nzchar(dat$xlab)) 4 else 2.6, 4.6, 1 + 1.15 * nl, 1), family = FIG_FONT, mgp = c(2.7, .6, 0), tcl = -.3); on.exit(graphics::par(op))
  graphics::plot(NA, xlim = c(.7, p + .3), ylim = rng + c(-pad, pad), xaxt = "n", xlab = dat$xlab, ylab = dat$ylab, las = 1, bty = "l")
  graphics::axis(1, at = seq_len(p), labels = dat$x, cex.axis = if (p > 10) .65 else .95)
  if (dat$h0) graphics::abline(h = 0, col = "grey55", lty = 3)
  pch <- c(16, 17, 15, 1, 2, 0, 18, 5); off <- if (is.null(dat$s) || k == 1) rep(0, k) else seq(-.04, .04, length.out = k)
  for (g in seq_len(k)) {
    if (!is.null(dat$s)) graphics::segments(seq_len(p) + off[g], lo[g, ], seq_len(p) + off[g], hi[g, ], col = "grey45")
    graphics::lines(seq_len(p) + off[g], m[g, ], lty = ((g - 1) %% 6) + 1, lwd = 1.7); graphics::points(seq_len(p) + off[g], m[g, ], pch = pch[((g - 1) %% 8) + 1], cex = 1.2)
  }
  if (k > 1) { graphics::par(xpd = NA); u <- graphics::par("usr")
    graphics::legend(x = u[1], y = u[4], yjust = 0, legend = leg_t, lty = ((seq_len(k) - 1) %% 6) + 1, pch = pch[((seq_len(k) - 1) %% 8) + 1], lwd = 1.7, bty = "n", cex = .85, seg.len = 2.6) }
}
