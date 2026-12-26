# 二因子變異數分析、共變數分析（ANCOVA）、重複量數變異數分析（含混合設計）
#
# 共同做法（與 SPSS GLM 預設相同）：
#   型 III 平方和：自變項以效果碼（contr.sum）編碼，各效果以 Wald F 檢定，F × df × MSE 即為型 III 平方和
#   效果量：淨 η²（ηp² = SS效果 ÷（SS效果 + SS誤差））
#   調整後平均數：共變項設在平均數，另一個自變項的各水準等權平均（同 SPSS「估計邊際平均數」）
#   事後比較：Bonferroni 法，只在效果達顯著且水準在三個以上時進行
# 重複量數以多變量轉換計算（正交多項式對比），受試者間效果同樣為型 III；
#   Mauchly 球形檢定違反（p < .05）時，受試者內效果採 Greenhouse–Geisser 校正
#   單純主要效果採林清山（1992）／Kirk（1995）的合併誤差項：組別在各次測量用細格內誤差，測量在各組用「測量 × 群內受試」誤差

ind <- function() if (identical(cur_lang(), "en")) "  " else "　"
p_txt <- function(p) if (is.na(p)) "" else if (p < .001) "<i>p</i> < .001" else sprintf("<i>p</i> = %s", fmt(p, 3, FALSE))
ETA_P <- "ηp²"

# 分組變項轉成因子：只保留資料中出現的水準，標籤跟著對齊
fac_of <- function(v, ctx) {
  x <- ctx$dat[[v]]
  lv <- var_levels(x, v, ctx$meta)
  list(f = factor(as.character(x), levels = lv$value), lab = lv$label)
}

# Wald F（係數 idx 是否同時為 0）
wald_idx <- function(fit, idx) {
  b <- stats::coef(fit); nm <- names(b)[idx]; nm <- nm[!is.na(b[nm])]
  if (!length(nm)) return(c(F = NA_real_, df = 0))
  V <- stats::vcov(fit)[nm, nm, drop = FALSE]
  c(F = drop(t(b[nm]) %*% solve(V, b[nm])) / length(nm), df = length(nm))
}
# 對比矩陣 C（每列一個對比）的 Wald F
wald_L <- function(fit, C) {
  b <- stats::coef(fit); ok <- !is.na(b)
  C <- C[, ok, drop = FALSE]; b <- b[ok]; V <- stats::vcov(fit)[ok, ok, drop = FALSE]
  e <- C %*% b
  c(F = drop(t(e) %*% solve(C %*% V %*% t(C), e)) / nrow(C), df = nrow(C))
}
est_L <- function(fit, L) {
  b <- stats::coef(fit); ok <- !is.na(b)
  L <- L[, ok, drop = FALSE]; V <- stats::vcov(fit)[ok, ok, drop = FALSE]
  list(e = drop(L %*% b[ok]), se = sqrt(rowSums((L %*% V) * L)))
}

# 型 III 摘要（每個模型項一列）
t3_table <- function(fit) {
  X <- stats::model.matrix(fit); asg <- attr(X, "assign"); tl <- attr(stats::terms(fit), "term.labels")
  dfe <- fit$df.residual; mse <- summary(fit)$sigma^2
  out <- do.call(rbind, lapply(seq_along(tl), function(k) {
    w <- wald_idx(fit, which(asg == k)); q <- w[["df"]]; ss <- w[["F"]] * q * mse
    data.frame(term = tl[k], ss = ss, df = q, ms = ss / q, F = w[["F"]],
               p = stats::pf(w[["F"]], q, dfe, lower.tail = FALSE), stringsAsFactors = FALSE)
  }))
  out$eta <- out$ss / (out$ss + mse * dfe)
  list(tab = out, sse = mse * dfe, dfe = dfe, mse = mse)
}

# Bonferroni 兩兩比較：fn(i, j) 回傳 c(差, 標準誤, 自由度)；回傳顯著的配對（文字）
bonf_pairs <- function(k, fn, labs) {
  m <- k * (k - 1) / 2; res <- character()
  for (i in 1:(k - 1)) for (j in (i + 1):k) {
    z <- fn(i, j); if (any(!is.finite(z))) next
    p <- min(1, 2 * stats::pt(-abs(z[1] / z[2]), z[3]) * m)
    if (p < .05) res <- c(res, if (z[1] > 0) sprintf("%s > %s", labs[i], labs[j]) else sprintf("%s > %s", labs[j], labs[i]))
  }
  paste(res, collapse = T_("；"))
}

# ---- 一個依變項的二因子／共變數分析 ----
# facs：1～2 個分組變項；cvs：共變項
run_fact <- function(v, facs, cvs, ctx) {
  y <- as.numeric(ctx$dat[[v]])
  dd <- data.frame(y = y, .w = w_or_1(ctx$w, length(y)))
  cn <- character()
  for (j in seq_along(cvs)) { nm <- paste0("c", j); dd[[nm]] <- as.numeric(ctx$dat[[cvs[j]]]); cn <- c(cn, nm) }
  fl <- list()
  for (j in seq_along(facs)) { nm <- c("A", "B")[j]; fo <- fac_of(facs[j], ctx); dd[[nm]] <- fo$f; fl[[nm]] <- fo }
  dd <- dd[stats::complete.cases(dd), , drop = FALSE]
  for (nm in names(fl)) {
    keep <- levels(dd[[nm]]) %in% unique(as.character(dd[[nm]]))
    fl[[nm]]$lab <- fl[[nm]]$lab[keep]; dd[[nm]] <- droplevels(dd[[nm]])
  }
  if (nrow(dd) < 4 || any(vapply(names(fl), function(nm) nlevels(dd[[nm]]) < 2, TRUE)))
    return(list(error = sprintf(T_("%s的有效樣本或組別不足，無法分析。"), lab(v, ctx))))
  ctr <- stats::setNames(rep(list("contr.sum"), length(fl)), names(fl))
  fx <- if (length(fl) == 2) "A * B" else "A"
  fit <- stats::lm(stats::as.formula(paste("y ~", paste(c(cn, fx), collapse = " + "))), data = dd, weights = .w, contrasts = ctr)
  t3 <- t3_table(fit)
  # 細格：A 先、B 後（A 變動最快）
  grid <- if (length(fl) == 2) expand.grid(A = levels(dd$A), B = levels(dd$B)) else data.frame(A = factor(levels(dd$A), levels(dd$A)))
  grid$A <- factor(grid$A, levels(dd$A)); if (!is.null(grid$B)) grid$B <- factor(grid$B, levels(dd$B))
  for (c in cn) grid[[c]] <- stats::weighted.mean(dd[[c]], dd$.w)
  Lg <- stats::model.matrix(stats::delete.response(stats::terms(fit)), grid, contrasts.arg = ctr, xlev = fit$xlevels)
  key <- if (length(fl) == 2) paste(grid$A, grid$B, sep = "\r") else as.character(grid$A)
  dkey <- if (length(fl) == 2) paste(dd$A, dd$B, sep = "\r") else as.character(dd$A)
  cst <- t(vapply(key, function(k) {
    s <- dkey == k; w <- dd$.w[s]
    c(n = sum(s), m = if (any(s)) wmean(dd$y[s], w) else NA, sd = wsd(dd$y[s], w),
      cm = if (length(cn) && any(s)) wmean(dd$c1[s], w) else NA, csd = if (length(cn)) wsd(dd$c1[s], w) else NA)
  }, numeric(5)))
  adj <- est_L(fit, Lg)
  empty <- cst[, "n"] == 0
  # 各自變項的邊際（調整後）平均數
  marg <- lapply(names(fl), function(nm) {
    lv <- levels(dd[[nm]])
    t(vapply(lv, function(l) colMeans(Lg[grid[[nm]] == l, , drop = FALSE]), numeric(ncol(Lg))))
  })
  names(marg) <- names(fl)
  # 組內迴歸係數同質性：分組 × 共變項的交互作用
  slope <- NULL
  if (length(cn)) {
    dd$.cell <- factor(dkey)
    f2 <- tryCatch(stats::lm(stats::as.formula(paste("y ~", paste(c(cn, ".cell", paste0(".cell:", cn)), collapse = " + "))),
                             data = dd, weights = .w, contrasts = list(.cell = "contr.sum")), error = function(e) NULL)
    if (!is.null(f2)) {
      asg <- attr(stats::model.matrix(f2), "assign"); tl <- attr(stats::terms(f2), "term.labels")
      w <- wald_idx(f2, which(asg %in% grep(":", tl)))
      if (w[["df"]] > 0) slope <- c(F = w[["F"]], df1 = w[["df"]], df2 = f2$df.residual,
                                     p = stats::pf(w[["F"]], w[["df"]], f2$df.residual, lower.tail = FALSE))
    }
  }
  # Levene 檢定（同 SPSS UNIANOVA：以完整模型殘差的絕對值對細格做變異數分析；
  # 無共變項時即以細格平均數為中心的 Levene 檢定）
  cell <- factor(dkey)
  ares <- abs(stats::residuals(fit))
  lev <- tryCatch({ a <- stats::anova(stats::lm(ares ~ cell)); c(F = a$`F value`[1], df1 = a$Df[1], df2 = a$Df[2], p = a$`Pr(>F)`[1]) },
                  error = function(e) NULL)
  sst <- sum(dd$.w * (dd$y - stats::weighted.mean(dd$y, dd$.w))^2)
  list(fit = fit, t3 = t3, dd = dd, fl = fl, grid = grid, Lg = Lg, cst = cst, adj = adj, empty = empty,
       marg = marg, slope = slope, lev = lev, sst = sst, n = nrow(dd), cvs = cvs, facs = facs)
}

# 摘要表的列：共變項、A、B、A × B、誤差、全體
fact_rows <- function(z, ctx, show_total = TRUE) {
  d <- ctx$opts$d; mg <- ctx$opts$marginal
  tb <- z$t3$tab
  cvl <- vapply(z$cvs, lab, "", ctx = ctx); names(cvl) <- if (length(cvl)) paste0("c", seq_along(cvl))
  nm <- c(cvl,
          A = lab(z$facs[1], ctx), B = if (length(z$facs) > 1) lab(z$facs[2], ctx) else "",
          `A:B` = if (length(z$facs) > 1) paste(lab(z$facs[1], ctx), "×", lab(z$facs[2], ctx)) else "")
  rows <- data.frame(src = unname(nm[tb$term]), ss = fmt(tb$ss, d), df = as.character(tb$df), ms = fmt(tb$ms, d),
                     F = paste0(fmt(tb$F, d), stars(tb$p, mg)), eta = fmt(tb$eta, d, FALSE), stringsAsFactors = FALSE)
  rows <- rbind(rows, data.frame(src = T_("誤差"), ss = fmt(z$t3$sse, d), df = as.character(z$t3$dfe), ms = fmt(z$t3$mse, d), F = "", eta = ""))
  if (show_total) rows <- rbind(rows, data.frame(src = T_("全體"), ss = fmt(z$sst, d), df = as.character(z$n - 1), ms = "", F = "", eta = ""))
  rows
}
term_p <- function(z, term) { tb <- z$t3$tab; p <- tb$p[tb$term == term]; if (length(p)) p else NA }

# 主要效果的事後比較（調整後／邊際平均數，Bonferroni）
main_posthoc <- function(z, nm) {
  M <- z$marg[[nm]]; k <- nrow(M)
  if (k < 3 || !isTRUE(term_p(z, nm) < .05)) return("")
  bonf_pairs(k, function(i, j) { r <- est_L(z$fit, M[i, , drop = FALSE] - M[j, , drop = FALSE]); c(r$e, r$se, z$fit$df.residual) },
             z$fl[[nm]]$lab)
}

stat_note <- function(kind, items) {
  items <- items[nzchar(items)]
  if (!length(items)) return(character())
  sprintf(kind, paste(items, collapse = T_("；")))
}
# 寫法範例：一個依變項的型 III 效果（共變項、A、B、A × B）
wu_fact <- function(z, v, ctx, ancova = FALSE) {
  lab <- wu_lab; tb <- z$t3$tab
  nm <- function(term) switch(term, A = lab(z$facs[1], ctx), B = lab(z$facs[2], ctx), `A:B` = sprintf("%s × %s", lab(z$facs[1], ctx), lab(z$facs[2], ctx)),
                              lab(z$cvs[as.integer(sub("^c", "", term))], ctx))
  st <- function(r) sprintf("%s, ηp² = %s", wu_F(r$F, r$df, z$t3$dfe, r$p), fmt(r$eta, 3, FALSE))
  eff <- tb[!startsWith(tb$term, "c"), ]; cv <- tb[startsWith(tb$term, "c"), ]
  part <- vapply(seq_len(nrow(eff)), function(i) { r <- eff[i, ]
    sprintf(T_("%s的%s%s（%s）"), nm(r$term), if (r$term == "A:B") T_("交互作用") else T_("主要效果"), if (wu_sig(r$p)) T_("達顯著") else T_("未達顯著"), st(r)) }, "")
  pre <- if (ancova && nrow(cv)) sprintf(T_("排除共變項%s的影響後，"), wu_and(vapply(cv$term, nm, ""))) else ""
  s1 <- sprintf(T_("就%s而言，%s%s。"), lab(v, ctx), pre, paste(part, collapse = T_("；")))
  ph <- unlist(lapply(c("A", "B"), function(f) if (f %in% eff$term && !isTRUE(term_p(z, "A:B") < .05)) { p <- main_posthoc(z, f)
    if (nzchar(p)) sprintf(T_("%s的事後比較（Bonferroni）顯示%s"), nm(f), p) }))
  wu_par(s1, if (length(ph)) wu_end(paste(ph, collapse = T_("；"))) else "",
         if (isTRUE(term_p(z, "A:B") < .05)) T_("由於交互作用達顯著，應進一步檢視單純主要效果，而不直接解釋主要效果。") else "")
}

lev_item <- function(v, z, ctx) if (is.null(z$lev)) "" else
  sprintf(T_("%s <i>F</i>(%d, %d) = %s，%s"), lab(v, ctx), z$lev[["df1"]], z$lev[["df2"]], fmt(z$lev[["F"]], ctx$opts$d), p_txt(z$lev[["p"]]))

# ======================================================================
# 共變數分析（ANCOVA）
# r$dvs：依變項；r$covs：共變項（與依變項個數相同時依順序配對，否則全部共用）；r$groups：自變項 1～2 個
# ======================================================================
ancova_tables <- function(r, ctx) {
  dvs <- r$dvs; covs <- r$covs; gs <- utils::head(r$groups, 2)
  if (!length(dvs) || !length(gs)) return(list())
  if (!length(covs)) return(msg_table(T_("共變數分析"), T_("請放入至少一個共變項（例如前測分數）。")))
  d <- ctx$opts$d; mg <- ctx$opts$marginal
  paired <- length(covs) > 1 && length(covs) == length(dvs)
  res <- lapply(seq_along(dvs), function(i) run_fact(dvs[i], gs, if (paired) covs[i] else covs, ctx))
  names(res) <- dvs
  errs <- vapply(res, function(z) z$error %||% "", "")
  ok <- !nzchar(errs)
  if (!any(ok)) return(msg_table(T_("共變數分析"), paste(errs, collapse = " ")))
  two <- length(gs) == 2
  one_cov <- paired || length(covs) == 1
  # ---- 精簡表：各組的共變項、依變項、調整後平均數 ----
  rows <- list(); seps <- integer(); merges <- list(); rr <- 0
  for (v in dvs[ok]) {
    z <- res[[v]]; nc <- nrow(z$cst)
    glab <- if (two) paste(z$fl$A$lab[as.integer(z$grid$A)], "×", z$fl$B$lab[as.integer(z$grid$B)])
            else if (nc >= 3) sprintf("(%d) %s", seq_len(nc), z$fl$A$lab) else z$fl$A$lab
    blk <- data.frame(a = lab(v, ctx), b = glab, n = as.character(z$cst[, "n"]), stringsAsFactors = FALSE)
    if (one_cov) { blk$cm <- fmt(z$cst[, "cm"], d); blk$cs <- fmt(z$cst[, "csd"], d) }
    blk$ym <- fmt(z$cst[, "m"], d); blk$ys <- fmt(z$cst[, "sd"], d)
    blk$am <- ifelse(z$empty, "", fmt(z$adj$e, d)); blk$ase <- ifelse(z$empty, "", fmt(z$adj$se, d))
    if (!two) {
      tb <- z$t3$tab; a <- tb[tb$term == "A", ]
      blk$F <- paste0(fmt(a$F, d), stars(a$p, mg)); blk$eta <- fmt(a$eta, d, FALSE)
      blk$post <- main_posthoc(z, "A")
      if (nc >= 3 && nzchar(blk$post[1])) blk$post <- bonf_pairs(nc, function(i, j) {
        r0 <- est_L(z$fit, z$marg$A[i, , drop = FALSE] - z$marg$A[j, , drop = FALSE]); c(r0$e, r0$se, z$fit$df.residual) }, seq_len(nc))
      i <- (rr + 1):(rr + nc)
      jj <- ncol(blk) - 2:0
      for (j in jj) merges[[length(merges) + 1]] <- list(i = i, j = j)
    }
    rows[[v]] <- blk; rr <- rr + nc; seps <- c(seps, rr)
  }
  df1 <- do.call(rbind, rows)
  cov_head <- if (paired || length(covs) > 1) T_("共變項") else lab(covs[1], ctx)
  heads <- c(T_("依變項"), T_("組別"), "<i>n</i>")
  widths <- c(1, 1, 1); labels <- heads
  if (one_cov) { heads <- c(heads, cov_head); widths <- c(widths, 2); labels <- c(labels, "<i>M</i>", "<i>SD</i>") }
  heads <- c(heads, T_("依變項"), T_("調整後平均數")); widths <- c(widths, 2, 2); labels <- c(labels, "<i>M</i>", "<i>SD</i>", "<i>M</i>", "<i>SE</i>")
  if (!two) { heads <- c(heads, "<i>F</i>", ETA_P, T_("事後比較")); widths <- c(widths, 1, 1, 1); labels <- c(labels, "<i>F</i>", ETA_P, T_("事後比較")) }
  single <- which(widths == 1); pos <- cumsum(widths)[single]
  hm <- lapply(pos, function(j) list(i = 1:2, j = j))
  facs_lab <- paste(vapply(gs, lab, "", ctx = ctx), collapse = T_("與"))
  cov_list <- if (paired) T_("各依變項對應的共變項（依放入順序配對）") else paste(vapply(covs, lab, "", ctx = ctx), collapse = T_("、"))
  slope_items <- vapply(dvs[ok], function(v) { s <- res[[v]]$slope; if (is.null(s)) "" else
    sprintf(T_("%s <i>F</i>(%d, %d) = %s，%s"), lab(v, ctx), s[["df1"]], s[["df2"]], fmt(s[["F"]], d), p_txt(s[["p"]])) }, "")
  viol <- any(vapply(dvs[ok], function(v) isTRUE(res[[v]]$slope[["p"]] < .05), TRUE))
  notes1 <- c(sprintf(T_("共變項：%s。調整後平均數為共變項設在平均數時的估計值。"), cov_list),
              if (paired) T_("依變項與共變項依放入順序配對（例如各分量表的後測配對其前測）。"),
              if (!one_cov) T_("共變項有多個，表中不列共變項的平均數。"),
              stat_note(T_("組內迴歸係數同質性檢定：%s。"), slope_items),
              if (viol) T_("未符合組內迴歸係數同質性假設（<i>p</i> < .05）的依變項，共變數分析結果宜保守解讀。"),
              if (!two) T_("事後比較採 Bonferroni 法比較調整後平均數，只在 <i>F</i> 值達顯著且組別在三組以上時進行；數字為組別編號。"),
              if (two) T_("各效果的 <i>F</i> 值見共變數分析摘要表。"),
              T_("效果量為淨 η²（ηp²）。"), weight_note(ctx), star_note(mg))
  t1 <- apa_table(sprintf(T_("各依變項在%s的共變數分析結果"), facs_lab), df1, labels = labels,
                  top = list(list(values = heads, widths = widths)), hmerges = hm,
                  seps = seps, merge_v = 1, merges = merges, left = 2, notes = notes1)
  # ---- 摘要表 ----
  rows <- list(); seps <- integer(); rr <- 0; post_notes <- character()
  for (v in dvs[ok]) {
    z <- res[[v]]; fr <- fact_rows(z, ctx)
    rows[[v]] <- cbind(a = lab(v, ctx), fr); rr <- rr + nrow(fr); seps <- c(seps, rr)
    if (two) for (nm in c("A", "B")) {
      ph <- main_posthoc(z, nm)
      if (nzchar(ph)) post_notes <- c(post_notes, sprintf(T_("%s在%s的調整後平均數：%s"), lab(v, ctx), lab(gs[match(nm, c("A", "B"))], ctx), ph))
    }
  }
  int_sig <- two && any(vapply(dvs[ok], function(v) isTRUE(term_p(res[[v]], "A:B") < .05), TRUE))
  lev_items <- vapply(dvs[ok], function(v) lev_item(v, res[[v]], ctx), "")
  notes2 <- c(T_("採型 III 平方和；「全體」為校正後的總平方和。"),
              stat_note(T_("Levene 變異數同質性檢定：%s。"), lev_items),
              stat_note(T_("主要效果事後比較（Bonferroni 法）：%s。"), post_notes),
              if (int_sig) T_("交互作用達顯著的依變項，宜進一步檢定單純主要效果（可用「二因子變異數分析」並將共變項的影響納入解讀）。"),
              T_("效果量為淨 η²（ηp²）。"), weight_note(ctx), star_note(mg),
              if (any(!ok)) paste(errs[!ok], collapse = " "))
  wu_sl <- if (viol) T_("惟部分依變項未符合組內迴歸係數同質性假設，結果宜保守解讀。") else T_("各依變項皆符合組內迴歸係數同質性假設。")
  t2 <- apa_table(T_("共變數分析摘要表"), do.call(rbind, rows),
                  labels = c(T_("依變項"), T_("變異來源"), "<i>SS</i>", "<i>df</i>", "<i>MS</i>", "<i>F</i>", ETA_P),
                  seps = seps, merge_v = 1, left = 2, notes = notes2,
                  writeup = c(paste0(T_("共變數分析結果如{TAB}所示。"), if (any(nzchar(slope_items))) wu_sl else "", wu_fact(res[[dvs[ok][1]]], dvs[ok][1], ctx, TRUE)),
                              vapply(dvs[ok][-1], function(v) wu_fact(res[[v]], v, ctx, TRUE), "")))
  list(t1, t2)
}

# ======================================================================
# 二因子變異數分析（受試者間）
# r$dvs：依變項；r$a、r$b：兩個分組變項
# ======================================================================
anova2_tables <- function(r, ctx) {
  dvs <- r$dvs; gs <- c(r$a, r$b)
  if (!length(dvs) || length(gs) < 2) return(list())
  d <- ctx$opts$d; mg <- ctx$opts$marginal
  res <- lapply(dvs, function(v) run_fact(v, gs, character(), ctx)); names(res) <- dvs
  errs <- vapply(res, function(z) z$error %||% "", ""); ok <- !nzchar(errs)
  if (!any(ok)) return(msg_table(T_("二因子變異數分析"), paste(errs, collapse = " ")))
  la <- lab(gs[1], ctx); lb <- lab(gs[2], ctx)
  # ---- 細格平均數表：列為依變項 × A，欄為 B 的各水準與全體 ----
  rows <- list(); seps <- integer(); rr <- 0; blv <- NULL
  for (v in dvs[ok]) {
    z <- res[[v]]; dd <- z$dd; ka <- nlevels(dd$A); kb <- nlevels(dd$B)
    if (is.null(blv)) blv <- z$fl$B$lab
    if (!identical(blv, z$fl$B$lab)) next
    cs <- function(s) c(as.character(sum(s)), fmt(wmean(dd$y[s], dd$.w[s]), d), fmt(wsd(dd$y[s], dd$.w[s]), d))
    blk <- do.call(rbind, lapply(c(seq_len(ka), 0), function(i) {
      sa <- if (i == 0) rep(TRUE, nrow(dd)) else as.integer(dd$A) == i
      c(lab(v, ctx), if (i == 0) T_("全體") else z$fl$A$lab[i],
        unlist(lapply(seq_len(kb), function(j) cs(sa & as.integer(dd$B) == j))), cs(sa))
    }))
    blk <- as.data.frame(blk, stringsAsFactors = FALSE)
    rows[[v]] <- blk; rr <- rr + nrow(blk); seps <- c(seps, rr)
  }
  kb <- length(blv)
  heads <- c(T_("依變項"), la, blv, T_("全體")); widths <- c(1, 1, rep(3, kb + 1))
  labels <- c(T_("依變項"), la, rep(c("<i>n</i>", "<i>M</i>", "<i>SD</i>"), kb + 1))
  t1 <- apa_table(sprintf(T_("各依變項在%s與%s的平均數與標準差"), la, lb), do.call(rbind, rows), labels = labels,
                  top = list(list(values = c(T_("依變項"), la, lb, T_("全體")), widths = c(1, 1, kb * 3, 3)),
                             list(values = heads, widths = widths)),
                  hmerges = list(list(i = 1:3, j = 1), list(i = 1:3, j = 2), list(i = 1:2, j = 3 * kb + 3:5)),
                  seps = seps, merge_v = 1, left = 2, notes = c(weight_note(ctx)))
  # ---- 摘要表 ----
  rows <- list(); seps <- integer(); rr <- 0; post_notes <- character()
  for (v in dvs[ok]) {
    z <- res[[v]]; fr <- fact_rows(z, ctx)
    rows[[v]] <- cbind(a = lab(v, ctx), fr); rr <- rr + nrow(fr); seps <- c(seps, rr)
    if (!isTRUE(term_p(z, "A:B") < .05)) for (nm in c("A", "B")) {
      ph <- main_posthoc(z, nm)
      if (nzchar(ph)) post_notes <- c(post_notes, sprintf(T_("%s在%s：%s"), lab(v, ctx), lab(gs[match(nm, c("A", "B"))], ctx), ph))
    }
  }
  sig <- dvs[ok][vapply(dvs[ok], function(v) isTRUE(term_p(res[[v]], "A:B") < .05), TRUE)]
  lev_items <- vapply(dvs[ok], function(v) lev_item(v, res[[v]], ctx), "")
  notes2 <- c(T_("採型 III 平方和；「全體」為校正後的總平方和。"),
              stat_note(T_("Levene 變異數同質性檢定：%s。"), lev_items),
              stat_note(T_("主要效果事後比較（Bonferroni 法，比較邊際平均數；交互作用顯著時改看單純主要效果）：%s。"), post_notes),
              if (length(sig)) T_("交互作用達顯著者，進一步進行單純主要效果分析。"),
              T_("效果量為淨 η²（ηp²）。"), weight_note(ctx), star_note(mg),
              if (any(!ok)) paste(errs[!ok], collapse = " "))
  t2 <- apa_table(sprintf(T_("%s與%s之二因子變異數分析摘要表"), la, lb), do.call(rbind, rows),
                  labels = c(T_("依變項"), T_("變異來源"), "<i>SS</i>", "<i>df</i>", "<i>MS</i>", "<i>F</i>", ETA_P),
                  seps = seps, merge_v = 1, left = 2, notes = notes2,
                  writeup = c(paste0(T_("二因子變異數分析結果如{TAB}所示。"), wu_fact(res[[dvs[ok][1]]], dvs[ok][1], ctx)),
                              vapply(dvs[ok][-1], function(v) wu_fact(res[[v]], v, ctx), "")))
  out <- list(t1, t2)
  if (!length(sig)) return(out)
  # ---- 單純主要效果（以完整模型的誤差項檢定）----
  rows <- list(); seps <- integer(); rr <- 0; figs <- list()
  for (v in sig) {
    z <- res[[v]]; fit <- z$fit; ka <- nlevels(z$dd$A); kb <- nlevels(z$dd$B); L <- z$Lg
    cid <- function(i, j) which(as.integer(z$grid$A) == i & as.integer(z$grid$B) == j)
    simple <- function(k, other, idx_fun, labs) {
      C <- do.call(rbind, lapply(seq_len(k - 1), function(i) L[idx_fun(i), ] - L[idx_fun(k), ]))
      w <- wald_L(fit, C); q <- w[["df"]]; ss <- w[["F"]] * q * z$t3$mse
      p <- stats::pf(w[["F"]], q, z$t3$dfe, lower.tail = FALSE)
      post <- if (k >= 3 && p < .05) bonf_pairs(k, function(i, j) { r0 <- est_L(fit, L[idx_fun(i), , drop = FALSE] - L[idx_fun(j), , drop = FALSE]); c(r0$e, r0$se, z$t3$dfe) }, labs) else ""
      c(ss = ss, df = q, F = w[["F"]], p = p, post = post)
    }
    mk <- function(src, s) data.frame(src = src, ss = fmt(as.numeric(s[["ss"]]), d), df = s[["df"]], ms = fmt(as.numeric(s[["ss"]]) / as.numeric(s[["df"]]), d),
                                      F = paste0(fmt(as.numeric(s[["F"]]), d), stars(as.numeric(s[["p"]]), mg)),
                                      eta = fmt(as.numeric(s[["ss"]]) / (as.numeric(s[["ss"]]) + z$t3$sse), d, FALSE), post = s[["post"]], stringsAsFactors = FALSE)
    sa <- lapply(seq_len(kb), function(j) list(src = sprintf(T_("%s 在 %s"), la, z$fl$B$lab[j]), s = simple(ka, j, function(i) cid(i, j), z$fl$A$lab)))
    sb <- lapply(seq_len(ka), function(i) list(src = sprintf(T_("%s 在 %s"), lb, z$fl$A$lab[i]), s = simple(kb, i, function(j) cid(i, j), z$fl$B$lab)))
    blk <- rbind(
      do.call(rbind, lapply(sa, function(e) mk(e$src, e$s))),
      do.call(rbind, lapply(sb, function(e) mk(e$src, e$s))),
      data.frame(src = T_("誤差"), ss = fmt(z$t3$sse, d), df = as.character(z$t3$dfe), ms = fmt(z$t3$mse, d), F = "", eta = "", post = ""))
    se_all <- c(sa, sb)
    sgn <- Filter(function(e) wu_sig(as.numeric(e$s[["p"]])), se_all); nsg <- Filter(function(e) !wu_sig(as.numeric(e$s[["p"]])), se_all)
    wu_se <- c(get0("wu_se", inherits = FALSE, ifnotfound = character()), wu_par(
      sprintf(T_("就%s而言，"), wu_lab(v, ctx)),
      if (length(sgn)) wu_end(paste(vapply(sgn, function(e) sprintf(T_("%s的單純主要效果達顯著（%s）%s"), e$src,
        wu_F(as.numeric(e$s[["F"]]), as.numeric(e$s[["df"]]), z$t3$dfe, as.numeric(e$s[["p"]])),
        if (nzchar(e$s[["post"]])) sprintf(T_("，事後比較為 %s"), e$s[["post"]]) else ""), ""), collapse = T_("；"))) else T_("各單純主要效果皆未達顯著。"),
      if (length(sgn) && length(nsg)) sprintf(T_("%s的單純主要效果則未達顯著。"), wu_and(vapply(nsg, `[[`, "", "src"))) else ""))
    rows[[v]] <- cbind(a = lab(v, ctx), blk); rr <- rr + nrow(blk); seps <- c(seps, rr)
    m <- matrix(z$adj$e, nrow = ka)   # 列 A、欄 B
    figs[[length(figs) + 1]] <- apa_figure(sprintf(T_("%s與%s在%s上的交互作用圖"), la, lb, lab(v, ctx)), "interact",
      list(x = z$fl$A$lab, groups = z$fl$B$lab, m = t(m), xlab = la, ylab = lab(v, ctx), legend = lb),
      notes = T_("圖中為各細格的平均數。"))
  }
  t3 <- apa_table(T_("單純主要效果分析摘要表"), do.call(rbind, rows),
                  labels = c(T_("依變項"), T_("變異來源"), "<i>SS</i>", "<i>df</i>", "<i>MS</i>", "<i>F</i>", ETA_P, T_("事後比較")),
                  seps = seps, merge_v = 1, left = 2,
                  notes = c(T_("只列出交互作用達顯著的依變項；各單純主要效果以完整模型的誤差項檢定。"),
                            T_("事後比較採 Bonferroni 法，只在單純主要效果達顯著且水準在三個以上時進行。"),
                            T_("效果量為淨 η²（ηp²）。"), weight_note(ctx), star_note(mg)),
                  writeup = c(paste0(T_("由於交互作用達顯著，進一步進行單純主要效果分析，結果如{TAB}所示。"), wu_se[1]), wu_se[-1]))
  c(out, list(t3), figs)
}

# ======================================================================
# 重複量數變異數分析（單因子；放入分組變項時為混合設計）
# r$meas：各次測量（多個依變項時依序放）；r$group：受試者間分組變項（選填）；o$rm_k：每個依變項的測量次數
# ======================================================================
common_prefix <- function(s) {
  if (length(s) < 2) return("")
  ch <- strsplit(s, ""); n <- min(lengths(ch)); k <- 0
  while (k < n && all(vapply(ch, function(x) identical(x[k + 1], ch[[1]][k + 1]), TRUE))) k <- k + 1
  paste(ch[[1]][seq_len(k)], collapse = "")
}

rm_core <- function(Y, g) {
  n <- nrow(Y); k <- ncol(Y); p <- k - 1
  C <- stats::contr.poly(k)
  Z <- Y %*% C; s <- rowSums(Y) / sqrt(k)
  G <- if (is.null(g)) 1 else nlevels(g)
  X <- if (G == 1) matrix(1, n, 1) else stats::model.matrix(~ g, contrasts.arg = list(g = "contr.sum"))
  XtXi <- solve(crossprod(X)); dfe <- n - ncol(X)
  fitm <- function(y) { b <- XtXi %*% crossprod(X, y); list(b = b, e = y - X %*% b) }
  ssI <- function(b) b[1]^2 / XtXi[1, 1]
  ssG <- function(b) if (G > 1) drop(t(b[-1]) %*% solve(XtXi[-1, -1, drop = FALSE], b[-1])) else NA
  fb <- fitm(s); fz <- fitm(Z)
  E <- crossprod(fz$e)
  out <- list(n = n, k = k, p = p, G = G, dfe = dfe,
              ss_g = ssG(fb$b), ss_eb = sum(fb$e^2),
              ss_t = sum(apply(fz$b, 2, ssI)), ss_tg = if (G > 1) sum(apply(fz$b, 2, ssG)) else NA, ss_ew = sum(diag(E)),
              W = NA, chi = NA, mdf = NA, mp = NA, gg = 1)
  if (p > 1 && dfe > p) {
    S <- E / dfe
    W <- det(S) / (sum(diag(S)) / p)^p
    f <- dfe - (2 * p^2 + p + 2) / (6 * p)
    out$W <- W; out$chi <- -f * log(W); out$mdf <- p * (p + 1) / 2 - 1
    out$mp <- stats::pchisq(out$chi, out$mdf, lower.tail = FALSE)
    out$gg <- min(1, sum(diag(S))^2 / (p * sum(S * S)))
  }
  # 測量的兩兩比較（各組等權平均，同 SPSS）
  out$pair_t <- function(i, j) {
    f <- fitm(Y[, i] - Y[, j]); c(f$b[1], sqrt(XtXi[1, 1] * sum(f$e^2) / dfe), dfe)
  }
  out
}

rm_tables <- function(r, ctx, o = list()) {
  vars <- r$meas; g <- utils::head(r$group, 1)
  if (length(vars) < 2) return(list())
  d <- ctx$opts$d; mg <- ctx$opts$marginal
  k <- as.integer(o$rm_k %||% 0); if (is.na(k) || k < 2) k <- length(vars)
  if (length(vars) %% k != 0)
    return(msg_table(T_("重複量數變異數分析"), sprintf(T_("放入了 %d 個變項，無法平均分成每個依變項 %d 次測量；請檢查「測量次數」或放入的變項。"), length(vars), k)))
  sets <- split(vars, rep(seq_len(length(vars) / k), each = k))
  # 標籤像「聽力前測、聽力後測」時：相同的開頭是依變項名稱，其餘是測量名稱；否則用預設名稱
  split_lab <- function(lb) {
    pf <- common_prefix(lb); rest <- trimws(substring(lb, nchar(pf) + 1))
    pf <- trimws(sub("[_（(：:－-]+$", "", pf))
    if (nchar(pf) >= 2 && all(nzchar(rest)) && !anyDuplicated(rest) && all(nchar(rest) <= 6)) list(dv = pf, t = rest) else NULL
  }
  lab_sets <- lapply(sets, function(s) vapply(s, lab, "", ctx = ctx))
  sp1 <- split_lab(lab_sets[[1]])
  tl <- if (!is.null(sp1)) sp1$t
        else if (all(nchar(lab_sets[[1]]) <= 8) && !anyDuplicated(lab_sets[[1]])) unname(lab_sets[[1]])
        else if (k == 2) c(T_("前測"), T_("後測")) else sprintf(T_("第%s次測量"), zh_num(seq_len(k)))
  tln <- if (k >= 3) sprintf("(%d) %s", seq_len(k), tl) else tl
  dv_lab <- vapply(seq_along(sets), function(i) {
    sp <- split_lab(lab_sets[[i]]); lb <- unname(lab_sets[[i]])
    if (!is.null(sp)) sp$dv else if (length(sets) == 1) paste(lb, collapse = T_("、")) else lb[1]
  }, "")
  gf <- if (length(g)) fac_of(g, ctx) else NULL
  tname <- T_("測量階段"); gname <- if (length(g)) lab(g, ctx) else ""
  res <- lapply(seq_along(sets), function(i) {
    Y <- sapply(sets[[i]], function(v) as.numeric(ctx$dat[[v]]))
    ok <- stats::complete.cases(Y) & (if (length(g)) !is.na(gf$f) else TRUE)
    Y <- Y[ok, , drop = FALSE]; gg <- if (length(g)) droplevels(gf$f[ok]) else NULL
    glab <- if (length(g)) gf$lab[levels(gf$f) %in% levels(gg)] else character()
    if (nrow(Y) < k + 2 || (length(g) && nlevels(gg) < 2)) return(list(error = sprintf(T_("%s的有效樣本或組別不足，無法分析。"), dv_lab[i])))
    z <- rm_core(Y, gg); z$Y <- Y; z$g <- gg; z$glab <- glab; z
  })
  errs <- vapply(res, function(z) z$error %||% "", ""); ok <- !nzchar(errs)
  if (!any(ok)) return(msg_table(T_("重複量數變異數分析"), paste(errs, collapse = " ")))
  mixed <- length(g) > 0
  # ---- 平均數表 ----
  rows <- list(); seps <- integer(); rr <- 0
  for (i in which(ok)) {
    z <- res[[i]]; Y <- z$Y
    grp <- if (mixed) lapply(seq_len(z$G), function(h) as.integer(z$g) == h) else list(rep(TRUE, nrow(Y)))
    gl <- if (mixed) (if (z$G >= 3) sprintf("(%d) %s", seq_len(z$G), z$glab) else z$glab) else ""
    blk <- do.call(rbind, lapply(seq_along(grp), function(h) {
      s <- grp[[h]]
      c(dv_lab[i], if (mixed) gl[h], as.character(sum(s)), unlist(lapply(seq_len(k), function(t)
        c(fmt(mean(Y[s, t]), d), fmt(stats::sd(Y[s, t]), d)))))
    }))
    blk <- as.data.frame(blk, stringsAsFactors = FALSE)
    rows[[i]] <- blk; rr <- rr + nrow(blk); seps <- c(seps, rr)
  }
  pre <- c(T_("依變項"), if (mixed) gname, "<i>n</i>")
  t1 <- apa_table(if (mixed) sprintf(T_("%s × 測量階段在各依變項的平均數與標準差"), gname) else T_("各次測量的平均數與標準差"),
                  do.call(rbind, rows), labels = c(pre, rep(c("<i>M</i>", "<i>SD</i>"), k)),
                  top = list(list(values = c(pre, tln), widths = c(rep(1, length(pre)), rep(2, k)))),
                  hmerges = lapply(seq_along(pre), function(j) list(i = 1:2, j = j)),
                  seps = seps, merge_v = 1, left = 2,
                  notes = c(T_("各依變項以各次測量皆有作答的樣本分析。"), if (!is.null(ctx$w)) T_("本分析未加權。")))
  # ---- 摘要表 ----
  rows <- list(); seps <- integer(); rr <- 0; sph <- character(); figs <- list(); sig_int <- integer(); any_gg <- FALSE
  for (i in which(ok)) {
    z <- res[[i]]; p <- z$p; G <- z$G; dfe <- z$dfe
    use_gg <- isTRUE(z$mp < .05); eps <- if (use_gg) z$gg else 1; any_gg <- any_gg || use_gg
    dfw <- p * dfe
    Ft <- (z$ss_t / p) / (z$ss_ew / dfw); pt <- stats::pf(Ft, p * eps, dfw * eps, lower.tail = FALSE)
    fdf <- function(x) if (use_gg) fmt(x * eps, 2) else as.character(x)
    post_t <- if (k >= 3 && pt < .05) bonf_pairs(k, z$pair_t, seq_len(k)) else ""
    eta <- function(ss, se) fmt(ss / (ss + se), d, FALSE)
    if (mixed) {
      Fg <- (z$ss_g / (G - 1)) / (z$ss_eb / dfe); pg <- stats::pf(Fg, G - 1, dfe, lower.tail = FALSE)
      Ftg <- (z$ss_tg / ((G - 1) * p)) / (z$ss_ew / dfw); ptg <- stats::pf(Ftg, (G - 1) * p * eps, dfw * eps, lower.tail = FALSE)
      mb <- rowMeans(z$Y); mse_b <- z$ss_eb / dfe / k
      ng <- as.vector(table(z$g)); mg_ <- tapply(mb, z$g, mean)
      post_g <- if (G >= 3 && pg < .05) bonf_pairs(G, function(a, b) c(mg_[a] - mg_[b], sqrt(mse_b * (1 / ng[a] + 1 / ng[b])), dfe), seq_len(G)) else ""
      blk <- data.frame(
        src = c(T_("受試者間"), paste0(ind(), gname), paste0(ind(), T_("群內受試（誤差）")),
                T_("受試者內"), paste0(ind(), tname), paste0(ind(), gname, " × ", tname), paste0(ind(), T_("階段 × 群內受試（誤差）"))),
        ss = c("", fmt(z$ss_g, d), fmt(z$ss_eb, d), "", fmt(z$ss_t, d), fmt(z$ss_tg, d), fmt(z$ss_ew, d)),
        df = c("", G - 1, dfe, "", fdf(p), fdf((G - 1) * p), fdf(dfw)),
        ms = c("", fmt(z$ss_g / (G - 1), d), fmt(z$ss_eb / dfe, d), "", fmt(z$ss_t / p / eps, d), fmt(z$ss_tg / ((G - 1) * p) / eps, d), fmt(z$ss_ew / dfw / eps, d)),
        F = c("", paste0(fmt(Fg, d), stars(pg, mg)), "", "", paste0(fmt(Ft, d), stars(pt, mg)), paste0(fmt(Ftg, d), stars(ptg, mg)), ""),
        eta = c("", eta(z$ss_g, z$ss_eb), "", "", eta(z$ss_t, z$ss_ew), eta(z$ss_tg, z$ss_ew), ""),
        post = c("", post_g, "", "", post_t, "", ""), stringsAsFactors = FALSE)
      if (ptg < .05) sig_int <- c(sig_int, i)
    } else {
      blk <- data.frame(
        src = c(T_("受試者間"), T_("受試者內"), paste0(ind(), tname), paste0(ind(), T_("殘差（誤差）"))),
        ss = c(fmt(z$ss_eb, d), "", fmt(z$ss_t, d), fmt(z$ss_ew, d)),
        df = c(as.character(dfe), "", fdf(p), fdf(dfw)),
        ms = c(fmt(z$ss_eb / dfe, d), "", fmt(z$ss_t / p / eps, d), fmt(z$ss_ew / dfw / eps, d)),
        F = c("", "", paste0(fmt(Ft, d), stars(pt, mg)), ""),
        eta = c("", "", eta(z$ss_t, z$ss_ew), ""), post = c("", "", post_t, ""), stringsAsFactors = FALSE)
    }
    rows[[i]] <- cbind(a = dv_lab[i], blk); rr <- rr + nrow(blk); seps <- c(seps, rr)
    # 寫法範例
    etn <- function(ss, se) fmt(ss / (ss + se), 3, FALSE)
    mt_ <- colMeans(z$Y)
    t_txt <- sprintf(T_("測量階段的主要效果%s（%s, ηp² = %s）"), if (wu_sig(pt)) T_("達顯著") else T_("未達顯著"),
                     wu_F(Ft, p * eps, dfw * eps, pt), etn(z$ss_t, z$ss_ew))
    m_txt <- sprintf(T_("各次測量的平均數依序為%s"), paste(sprintf(T_("%s（<i>M</i> = %s）"), tl, fmt(mt_, d)), collapse = T_("、")))
    wu_rm <- c(get0("wu_rm", inherits = FALSE, ifnotfound = character()), wu_par(
      sprintf(T_("就%s而言，"), wu_q(dv_lab[i])),
      if (use_gg) sprintf(T_("因違反球形假設（Mauchly <i>W</i> = %s, %s），受試者內效果採 Greenhouse–Geisser 校正（ε = %s）。"), fmt(z$W, d, FALSE), wu_p(z$mp), fmt(z$gg, d, FALSE)) else "",
      if (mixed) sprintf(T_("%s的主要效果%s（%s, ηp² = %s）；%s；%s × 測量階段的交互作用%s（%s, ηp² = %s）。"), wu_q(gname), if (wu_sig(pg)) T_("達顯著") else T_("未達顯著"),
                         wu_F(Fg, G - 1, dfe, pg), etn(z$ss_g, z$ss_eb), t_txt, wu_q(gname), if (wu_sig(ptg)) T_("達顯著") else T_("未達顯著"),
                         wu_F(Ftg, (G - 1) * p * eps, dfw * eps, ptg), etn(z$ss_tg, z$ss_ew))
      else wu_end(t_txt),
      wu_end(m_txt),
      if (nzchar(post_t)) sprintf(T_("Bonferroni 事後比較顯示（數字為測量次序）%s。"), post_t) else "",
      if (mixed && wu_sig(ptg)) T_("由於交互作用達顯著，進一步檢視單純主要效果。") else ""))
    sph <- c(sph, if (k == 2) "" else if (is.na(z$W)) sprintf(T_("%s：樣本數不足，無法進行 Mauchly 球形檢定"), dv_lab[i])
                  else paste0(sprintf(T_("%s：Mauchly <i>W</i> = %s，χ²(%d) = %s，%s"), dv_lab[i], fmt(z$W, d, FALSE), z$mdf, fmt(z$chi, d), p_txt(z$mp)),
                              if (use_gg) sprintf(T_("，違反球形假設，受試者內效果採 Greenhouse–Geisser 校正（ε = %s）"), fmt(z$gg, d, FALSE))
                              else T_("，符合球形假設")))
  }
  notes2 <- c(if (mixed) T_("受試者間效果採型 III 平方和。"),
              if (k == 2) T_("只有兩次測量，不需檢定球形假設。") else stat_note(T_("球形檢定：%s。"), sph),
              if (any_gg) T_("經 Greenhouse–Geisser 校正者，自由度為校正後的值（可能有小數）。"),
              T_("事後比較採 Bonferroni 法，只在效果達顯著且水準在三個以上時進行；數字為測量次序或組別編號。"),
              if (length(sig_int)) T_("交互作用達顯著者，進一步進行單純主要效果分析。"),
              T_("效果量為淨 η²（ηp²）。"), if (!is.null(ctx$w)) T_("本分析未加權。"), star_note(mg),
              if (any(!ok)) paste(errs[!ok], collapse = " "))
  t2 <- apa_table(if (mixed) sprintf(T_("%s × 測量階段之混合設計二因子變異數分析摘要表"), gname) else T_("重複量數變異數分析摘要表"),
                  do.call(rbind, rows), labels = c(T_("依變項"), T_("變異來源"), "<i>SS</i>", "<i>df</i>", "<i>MS</i>", "<i>F</i>", ETA_P, T_("事後比較")),
                  seps = seps, merge_v = 1, left = 2, notes = notes2,
                  writeup = c(paste0(if (mixed) T_("混合設計二因子變異數分析結果如{TAB}所示。") else T_("重複量數變異數分析結果如{TAB}所示。"), wu_rm[1]), wu_rm[-1]))
  out <- list(t1, t2)
  if (!length(sig_int)) return(out)
  # ---- 單純主要效果（林清山／Kirk 的合併誤差項）----
  rows <- list(); seps <- integer(); rr <- 0
  for (i in sig_int) {
    z <- res[[i]]; Y <- z$Y; G <- z$G; p <- z$p; dfe <- z$dfe
    ng <- as.vector(table(z$g)); gi <- as.integer(z$g)
    mgt <- sapply(seq_len(k), function(t) tapply(Y[, t], z$g, mean))   # G × k
    mt <- colMeans(Y)
    dfw_cell <- k * dfe; ms_cell <- (z$ss_eb + z$ss_ew) / dfw_cell
    dfw <- p * dfe; ms_w <- z$ss_ew / dfw
    gl <- if (G >= 3) seq_len(G) else z$glab
    r_g <- lapply(seq_len(k), function(t) {
      ss <- sum(ng * (mgt[, t] - mt[t])^2); Fv <- (ss / (G - 1)) / ms_cell; pv <- stats::pf(Fv, G - 1, dfw_cell, lower.tail = FALSE)
      post <- if (G >= 3 && pv < .05) bonf_pairs(G, function(a, b) c(mgt[a, t] - mgt[b, t], sqrt(ms_cell * (1 / ng[a] + 1 / ng[b])), dfw_cell), seq_len(G)) else ""
      data.frame(src = sprintf(T_("%s 在 %s"), gname, tl[t]), ss = fmt(ss, d), df = as.character(G - 1), ms = fmt(ss / (G - 1), d),
                 F = paste0(fmt(Fv, d), stars(pv, mg)), eta = fmt(ss / (ss + ms_cell * dfw_cell), d, FALSE), post = post, stringsAsFactors = FALSE)
    })
    r_t <- lapply(seq_len(G), function(h) {
      Yh <- Y[gi == h, , drop = FALSE]
      ss <- ng[h] * sum((mgt[h, ] - mean(mgt[h, ]))^2); Fv <- (ss / p) / ms_w; pv <- stats::pf(Fv, p, dfw, lower.tail = FALSE)
      post <- if (k >= 3 && pv < .05) bonf_pairs(k, function(a, b) { dd <- Yh[, a] - Yh[, b]; c(mean(dd), stats::sd(dd) / sqrt(length(dd)), length(dd) - 1) }, seq_len(k)) else ""
      data.frame(src = sprintf(T_("%s 在 %s"), tname, z$glab[h]), ss = fmt(ss, d), df = as.character(p), ms = fmt(ss / p, d),
                 F = paste0(fmt(Fv, d), stars(pv, mg)), eta = fmt(ss / (ss + z$ss_ew), d, FALSE), post = post, stringsAsFactors = FALSE)
    })
    blk <- rbind(do.call(rbind, r_g),
                 data.frame(src = T_("細格內誤差"), ss = fmt(ms_cell * dfw_cell, d), df = as.character(dfw_cell), ms = fmt(ms_cell, d), F = "", eta = "", post = ""),
                 do.call(rbind, r_t),
                 data.frame(src = T_("階段 × 群內受試（誤差）"), ss = fmt(z$ss_ew, d), df = as.character(dfw), ms = fmt(ms_w, d), F = "", eta = "", post = ""))
    rows[[length(rows) + 1]] <- cbind(a = dv_lab[i], blk); rr <- rr + nrow(blk); seps <- c(seps, rr)
    allse <- rbind(do.call(rbind, r_g), do.call(rbind, r_t)); sgs <- allse$src[grepl("\\*", allse$F)]
    wu_rs <- c(get0("wu_rs", inherits = FALSE, ifnotfound = character()), sprintf(T_("就%s而言，%s。"), wu_q(dv_lab[i]),
      if (length(sgs)) sprintf(T_("%s的單純主要效果達顯著，其餘未達顯著（詳見表中的 <i>F</i> 值與事後比較）"), wu_and(sgs)) else T_("各單純主要效果皆未達顯著")))
    figs[[length(figs) + 1]] <- apa_figure(sprintf(T_("%s與測量階段在%s上的交互作用圖"), gname, dv_lab[i]), "interact",
      list(x = tl, groups = z$glab, m = mgt, xlab = tname, ylab = dv_lab[i], legend = gname),
      notes = T_("圖中為各組在各次測量的平均數。"))
  }
  t3 <- apa_table(T_("單純主要效果分析摘要表"), do.call(rbind, rows),
                  labels = c(T_("依變項"), T_("變異來源"), "<i>SS</i>", "<i>df</i>", "<i>MS</i>", "<i>F</i>", ETA_P, T_("事後比較")),
                  seps = seps, merge_v = 1, left = 2,
                  notes = c(T_("只列出交互作用達顯著的依變項。組別在各次測量的效果以細格內誤差（合併受試者間與受試者內誤差）檢定；測量階段在各組的效果以「階段 × 群內受試」誤差檢定（林清山，1992；Kirk, 1995）。"),
                            T_("事後比較採 Bonferroni 法，只在單純主要效果達顯著且水準在三個以上時進行；數字為測量次序或組別編號。"),
                            T_("效果量為淨 η²（ηp²）。"), star_note(mg)),
                  writeup = c(paste0(T_("由於交互作用達顯著，進一步進行單純主要效果分析，結果如{TAB}所示。"), wu_rs[1]), wu_rs[-1]))
  c(out, list(t3), figs)
}

# ---- 交互作用圖：x 軸為一個因子的各水準，每條線為另一個因子的一組（黑白可辨：線型與點形不同） ----
draw_interact <- function(dat) {
  m <- as.matrix(dat$m); k <- nrow(m); p <- ncol(m)
  per <- max(3L, floor(5.4 / p / .13) - 1L)
  labs <- wrap_chars(dat$x, per)
  nl <- max(vapply(strsplit(labs, "\n"), length, 1L))
  rng <- range(m, na.rm = TRUE); pad <- diff(rng) * .1 + .02 * max(1, abs(rng[2]))
  est_w <- max(nchar(dat$groups)) * .12 + .6
  nc_est <- max(1, min(k, 4, floor(6.3 / est_w)))
  op <- graphics::par(mar = c(1.05 * nl + 2.6, 4.6, 1.2 + 1.3 * ceiling(k / nc_est), 1), family = FIG_FONT, mgp = c(3, .6, 0), tcl = -.3)
  on.exit(graphics::par(op))
  graphics::plot(NA, xlim = c(.6, p + .4), ylim = rng + c(-pad, pad), xaxt = "n", xlab = "", ylab = wrap_chars(dat$ylab, 14), las = 1, bty = "l")
  graphics::axis(1, at = seq_len(p), labels = FALSE)
  usr0 <- graphics::par("usr")
  graphics::text(seq_len(p), usr0[3] - graphics::strheight("M") * 1.1, labs, adj = c(.5, 1), xpd = NA, cex = .9)
  graphics::mtext(dat$xlab, side = 1, line = 1.05 * nl + 1.2)
  pchs <- c(16, 17, 15, 1, 2, 0, 18, 5)
  for (g in seq_len(k)) {
    graphics::lines(seq_len(p), m[g, ], lty = ((g - 1) %% 6) + 1, lwd = 1.7)
    graphics::points(seq_len(p), m[g, ], pch = pchs[((g - 1) %% 8) + 1], cex = 1.2)  }
  graphics::par(xpd = NA)
  usr <- graphics::par("usr")
  full_w <- diff(graphics::grconvertX(c(0, 1), "ndc", "user"))
  leg <- function(nc, plot) graphics::legend(x = mean(usr[1:2]), y = usr[4], xjust = .5, yjust = 0, legend = dat$groups,
                   lty = ((seq_len(k) - 1) %% 6) + 1, pch = pchs[((seq_len(k) - 1) %% 8) + 1], lwd = 1.7,
                   ncol = nc, bty = "n", cex = .9, seg.len = 2.6, x.intersp = .6, plot = plot)
  nc <- min(k, 4)
  while (nc > 1 && leg(nc, FALSE)$rect$w > full_w * .98) nc <- nc - 1
  leg(nc, TRUE)
}
