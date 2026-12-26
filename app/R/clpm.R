# 交叉延宕模型：傳統 CLPM 與隨機截距 RI-CLPM（Hamaker et al., 2015；Mulder & Hamaker, 2021）
# r：x、y（各一個變項；寬格式各放 k 欄）、unit、time、ctrl（不隨時間改變的控制變項）
# o：cl_model（both／ri／clpm）、cl_eq（各期的延宕係數設為相同）、pn_miss（fiml／listwise）、pan_k
clpm_syntax <- function(K, ri, eq, nc = 0) {
  s <- function(...) sprintf(...); tt <- 2:K; L <- character()
  a <- if (ri) "wx" else "x"; b <- if (ri) "wy" else "y"
  if (ri) L <- c(L, paste("rx =~", paste0("1*x", 1:K, collapse = " + ")), paste("ry =~", paste0("1*y", 1:K, collapse = " + ")), s("wx%d =~ 1*x%d", 1:K, 1:K), s("wy%d =~ 1*y%d", 1:K, 1:K),
                 s("x%d ~~ 0*x%d", 1:K, 1:K), s("y%d ~~ 0*y%d", 1:K, 1:K), "rx ~~ rx", "ry ~~ ry", "rx ~~ ry", "rx ~~ 0*wx1 + 0*wy1", "ry ~~ 0*wx1 + 0*wy1")
  lb <- function(p, t) if (eq) p else paste0(p, t)
  for (t in tt) L <- c(L, s("%s%d ~ %s*%s%d + %s*%s%d", a, t, lb("ax", t), a, t - 1, lb("yx", t), b, t - 1), s("%s%d ~ %s*%s%d + %s*%s%d", b, t, lb("ay", t), b, t - 1, lb("xy", t), a, t - 1))
  L <- c(L, s("%s%d ~~ %s%d", a, 1:K, b, 1:K), s("%s%d ~~ %s%d", a, 1:K, a, 1:K), s("%s%d ~~ %s%d", b, 1:K, b, 1:K), s("x%d ~ 1", 1:K), s("y%d ~ 1", 1:K))
  if (nc) { cc <- paste0("c", seq_len(nc), collapse = " + "); L <- c(L, s("x%d ~ %s", 1:K, cc), s("y%d ~ %s", 1:K, cc)) }
  paste(L, collapse = "\n")
}
pn_lav <- function(syn, W, o, est = "MLR") {
  f <- tryCatch(suppressWarnings(lavaan::lavaan(syn, data = W, estimator = est, missing = if (identical(o$pn_miss, "listwise")) "listwise" else "ml", fixed.x = TRUE)), error = function(e) e)
  if (inherits(f, "error")) return(list(err = conditionMessage(f)))
  if (!lavaan::lavInspect(f, "converged")) return(list(err = T_("模型無法收斂。")))
  # 變異數為負、相關超過 1 等不合理的估計
  list(fit = f, bad = !isTRUE(suppressWarnings(lavaan::lavInspect(f, "post.check"))))
}
pn_wide <- function(P, xs, nm) { M <- pn_mat(P, xs); colnames(M) <- paste0(nm, seq_len(ncol(M))); as.data.frame(M) }
pn_miss_note <- function(o) if (identical(o$pn_miss, "listwise")) T_("遺漏值以完全排除法處理，只納入各波皆完整的個體。") else T_("遺漏值以完全訊息最大概似法（FIML）處理，部分波次缺席的個體也納入估計。")

clpm_tables <- function(r, ctx, o) {
  ttl <- T_("交叉延宕分析"); d <- ctx$opts$d; mg <- ctx$opts$marginal
  if (!length(r$x) || !length(r$y)) return(list())
  P <- tryCatch(pn_data(r, ctx, o, c("x", "y"), "ctrl"), error = function(e) e); if (inherits(P, "error")) return(msg_table(ttl, conditionMessage(P)))
  if (length(P$cols$x) != 1 || length(P$cols$y) != 1) return(msg_table(ttl, T_("X 與 Y 各只能放一個變項（寬格式時各放一個變項的所有波次）。")))
  K <- P$K; if (K > 12) return(msg_table(ttl, T_("波數超過 12，模型過大；請先篩選波次。")))
  xl <- P$lab[[P$cols$x]]; yl <- P$lab[[P$cols$y]]; W <- cbind(pn_wide(P, P$cols$x, "x"), pn_wide(P, P$cols$y, "y"))
  emp <- which(colSums(!is.na(W)) < 10); if (length(emp)) return(msg_table(ttl, sprintf(T_("%s的有效樣本不到 10 筆，請先篩選掉沒有詢問這些題目的波次。"), P$tlab[(emp[1] - 1) %% K + 1])))
  nc <- 0; if (length(r$ctrl)) { C <- tryCatch(pn_ti(P, r$ctrl, ctx), error = function(e) NULL); if (is.null(C)) return(msg_table(ttl, T_("控制變項沒有變異（只有一個類別或全部遺漏），請移除後再分析。"))) else { nc <- ncol(C); colnames(C) <- paste0("c", seq_len(nc)); W <- cbind(W, C); W <- W[stats::complete.cases(W[, colnames(C)]), ] } }
  W <- W[rowSums(!is.na(W[, seq_len(2 * K)])) > 0, ]
  # 尺度差很多時收斂較慢：除以標準差估計，再換算回原尺度
  sx <- stats::sd(unlist(W[, 1:K]), na.rm = TRUE); sy <- stats::sd(unlist(W[, K + 1:K]), na.rm = TRUE); if (!isTRUE(sx > 0 && sy > 0)) return(msg_table(ttl, T_("變項沒有變異，無法估計。")))
  W[, 1:K] <- W[, 1:K] / sx; W[, K + 1:K] <- W[, K + 1:K] / sy
  canri <- K >= 3; want <- o$cl_model %||% "both"; ms <- if (!canri) "clpm" else if (want == "both") c("clpm", "ri") else want; eq <- isTRUE(o$cl_eq) && K >= 3
  nmM <- c(clpm = "CLPM", ri = "RI-CLPM")
  F1 <- list(); F0 <- list(); for (m in ms) { F1[[m]] <- pn_lav(clpm_syntax(K, m == "ri", FALSE, nc), W, o); if (K >= 3) F0[[m]] <- pn_lav(clpm_syntax(K, m == "ri", TRUE, nc), W, o) }
  use <- if (eq) F0 else F1; er <- Filter(function(z) !is.null(z$err), use)
  if (length(er) == length(use)) return(msg_table(ttl, sprintf(T_("無法估計：%s"), er[[1]]$err)))
  good <- names(use)[vapply(use, function(z) is.null(z$err), NA)]; out <- list(); N <- lavaan::lavInspect(use[[good[1]]]$fit, "nobs")
  # 適配度比較
  allf <- list(); for (m in ms) { if (is.null(F1[[m]]$err)) allf[[paste0(nmM[[m]], T_("：係數可逐期不同"))]] <- F1[[m]]$fit; if (K >= 3 && is.null(F0[[m]]$err)) allf[[paste0(nmM[[m]], T_("：係數各期相同"))]] <- F0[[m]]$fit }
  eqt <- list(); if (K >= 3) for (m in ms) if (is.null(F1[[m]]$err) && is.null(F0[[m]]$err)) eqt[[m]] <- tryCatch({ a <- suppressWarnings(lavaan::lavTestLRT(F1[[m]]$fit, F0[[m]]$fit)); c(a[2, "Chisq diff"], a[2, "Df diff"], a[2, "Pr(>Chisq)"]) }, error = function(e) NULL)
  fv <- lapply(allf, fit_values); bic <- vapply(allf, stats::BIC, 0)
  ftd <- do.call(rbind, lapply(seq_along(fv), function(i) { f <- fv[[i]]; c(names(allf)[i], fmt(f$chisq, d), round(f$df), if (f$df > 0) fmt_p(f$p) else "", if (f$df > 0) c(fmt(f$cfi, d, FALSE), fmt(f$tli, d, FALSE), fmt(f$rmsea, d, FALSE)) else rep("—", 3), fmt(f$srmr, d, FALSE), fmt(bic[i], 1)) }))
  mainm <- if ("ri" %in% good) "ri" else good[1]; mf <- fit_values(use[[mainm]]$fit)
  out <- c(out, list(apa_table(T_("交叉延宕模型的適配度"), as.data.frame(ftd, stringsAsFactors = FALSE), labels = c(T_("模型"), "χ²", "<i>df</i>", "<i>p</i>", "CFI", "TLI", "RMSEA", "SRMR", "BIC"), left = 1,
    notes = c(sprintf(T_("<i>N</i> = %d。以穩健最大概似法（MLR）估計。"), N), pn_miss_note(o), T_("建議標準：CFI、TLI ≥ .90，RMSEA、SRMR ≤ .08；BIC 越小越好。"),
      vapply(names(eqt), function(m) sprintf(T_("%s 的延宕係數是否各期相同：Δχ²(%d) = %s，%s。"), nmM[[m]], as.integer(eqt[[m]][2]), fmt(eqt[[m]][1], 2), p_txt(eqt[[m]][3])), ""),
      if (K == 2) T_("只有兩波，CLPM 為飽和模型，適配度沒有意義；RI-CLPM 至少需要三波。"), if (K >= 3 && length(ms) == 2) T_("CLPM 沒有分開個體之間的穩定差異，係數混合了人與人的差異與同一個人的變化；RI-CLPM 以隨機截距分開，係數反映個人內的變化（Hamaker et al., 2015）。"), pn_nowt(ctx)),
    writeup = wu_par(if (mf$df > 0) sprintf(T_("本研究以 %d 波資料估計 %s，適配度如{TAB}所示：χ²(%d) = %s, %s，CFI = %s，TLI = %s，RMSEA = %s，SRMR = %s。"), K, nmM[[mainm]], as.integer(round(mf$df)), fmt(mf$chisq, 2), wu_p(mf$p), fmt(mf$cfi, d, FALSE), fmt(mf$tli, d, FALSE), fmt(mf$rmsea, d, FALSE), fmt(mf$srmr, d, FALSE)) else T_("只有兩波資料，模型為飽和模型，不解讀適配度。"),
      if (mf$df > 0 && !isTRUE(mf$cfi >= .90)) T_("模型適配度不佳，以下係數不宜解讀；應先檢查各波題目是否相同。") else "",
      if (!is.null(eqt[[mainm]])) (if (wu_sig(eqt[[mainm]][3])) T_("限制各期延宕係數相同後，適配度顯著變差，表示係數隨時期改變。") else T_("限制各期延宕係數相同後，適配度沒有顯著變差，表示各期係數可視為相同。")) else ""))))
  # 延宕係數
  pe <- lapply(use[good], function(z) lavaan::parameterEstimates(z$fit)); ss <- lapply(use[good], function(z) lavaan::standardizedSolution(z$fit))
  kinds <- list(list("x", "x", sprintf(T_("%s → %s（自我延宕）"), xl, xl), 1), list("y", "y", sprintf(T_("%s → %s（自我延宕）"), yl, yl), 1), list("x", "y", sprintf(T_("%s → %s"), xl, yl), sy / sx), list("y", "x", sprintf(T_("%s → %s"), yl, xl), sx / sy))
  g1 <- function(m, fr, to, t) { p <- if (m == "ri") "w" else ""; i <- pe[[m]]$lhs == paste0(p, to, t) & pe[[m]]$op == "~" & pe[[m]]$rhs == paste0(p, fr, t - 1); j <- ss[[m]]$lhs == paste0(p, to, t) & ss[[m]]$op == "~" & ss[[m]]$rhs == paste0(p, fr, t - 1)
    list(b = pe[[m]]$est[i], se = pe[[m]]$se[i], p = pe[[m]]$pvalue[i], beta = ss[[m]]$est.std[j]) }
  rows <- list(); seps <- integer(); res <- list()
  for (q in kinds) { for (t in if (eq) 2 else 2:K) {
      ce <- unlist(lapply(good, function(m) { z <- g1(m, q[[1]], q[[2]], t); be <- if (eq) range(vapply(2:K, function(u) g1(m, q[[1]], q[[2]], u)$beta, 0)) else z$beta
        c(paste0(fmt(z$b * q[[4]], d), stars(z$p, mg)), fmt(z$se * q[[4]], d), if (eq && diff(be) >= 5e-3) paste(fmt(be, 2, FALSE), collapse = "–") else fmt(mean(be), d, FALSE)) }))
      rows[[length(rows) + 1]] <- c(q[[3]], if (eq) T_("各期相同") else paste0(P$tlab[t - 1], " → ", P$tlab[t]), ce)
      z <- g1(mainm, q[[1]], q[[2]], t); res[[length(res) + 1]] <- list(fr = q[[1]], to = q[[2]], t = t, b = z$b * q[[4]], p = z$p, beta = z$beta) }
    seps <- c(seps, length(rows)) }
  ri_n <- NULL; if ("ri" %in% good) { v <- function(a, b) { i <- pe$ri$lhs == a & pe$ri$op == "~~" & pe$ri$rhs == b; c(pe$ri$est[i], pe$ri$pvalue[i]) }; rr <- ss$ri$est.std[ss$ri$lhs == "rx" & ss$ri$op == "~~" & ss$ri$rhs == "ry"]; vx <- v("rx", "rx"); vy <- v("ry", "ry")
    ri_n <- sprintf(T_("RI-CLPM 的隨機截距（個體之間的穩定差異）：%s的變異數 = %s%s，%s的變異數 = %s%s，兩者相關 %s%s。"), xl, fmt(vx[1] * sx^2, d), stars(vx[2], mg), yl, fmt(vy[1] * sy^2, d), stars(vy[2], mg), fmt(rr, d, FALSE), stars(v("rx", "ry")[2], mg)) }
  wn <- T_("平均影響"); cross <- Filter(function(z) z$fr != z$to, res); st1 <- function(fr) { q <- Filter(function(z) z$fr == fr, cross); s <- Filter(function(z) wu_sig(z$p), q); A <- if (fr == "x") xl else yl; B <- if (fr == "x") yl else xl
    if (!length(s)) sprintf(T_("前一期的%s對後一期的%s的延宕效果%s未達顯著。"), wu_q(A), wu_q(B), if (length(q) > 1) T_("在各期皆") else "")
    else if (eq) sprintf(T_("前一期的%s對後一期的%s具有顯著的%s延宕效果（<i>B</i> = %s, %s）。"), wu_q(A), wu_q(B), wu_dir(s[[1]]$b), fmt(s[[1]]$b, d), wu_p(s[[1]]$p))
    else sprintf(T_("前一期的%s對後一期的%s的延宕效果，在 %d 個期間中有 %d 個達顯著（%s）。"), wu_q(A), wu_q(B), length(q), length(s), paste(vapply(s, function(z) sprintf("%s → %s: β = %s, %s", P$tlab[z$t - 1], P$tlab[z$t], fmt(z$beta, 2, FALSE), wu_p(z$p)), ""), collapse = T_("；"))) }
  uneq <- length(unique(round(diff(P$tnum), 6))) > 1
  out <- c(out, list(apa_table(sprintf(T_("%s與%s的交叉延宕分析"), xl, yl), as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE), labels = c(T_("路徑"), T_("期間"), rep(c("<i>B</i>", "<i>SE</i>", "β"), length(good))),
    top = list(list(values = c("", nmM[good]), widths = c(2, rep(3, length(good))))), seps = seps, merge_v = 1, left = 1:2,
    notes = c(if (nc) sprintf(T_("各波的 X 與 Y 皆控制了%s。"), paste(vapply(r$ctrl, lab, "", ctx = ctx), collapse = T_("、"))), if (eq) T_("模型限制各期的延宕係數（未標準化）相同；β 因各期變異數不同而略有差異，列出範圍。"), ri_n,
      if (uneq) T_("各波的間隔不相等，不同期間的係數不能直接比較，也不宜限制為相同。"), if (any(vapply(use[good], `[[`, NA, "bad"))) T_("<b>注意：</b>模型出現不合理的估計（例如變異數為負），常見原因是隨機截距的變異很小或樣本太少，結果請勿直接解讀。"),
      if (length(er)) sprintf(T_("%s 無法估計：%s"), paste(nmM[names(er)], collapse = T_("、")), er[[1]]$err), T_("係數反映時間上的先後與預測關係；仍可能受到隨時間變動、未納入模型的因素影響。"), star_note(mg)),
    writeup = wu_par(sprintf(T_("%s 的延宕係數如{TAB}所示。"), nmM[[mainm]]), st1("x"), st1("y"), if (mainm == "ri") T_("由於 RI-CLPM 已分開個體之間的穩定差異，上述係數表示：當個人在某一期高於自己平常的水準時，下一期另一個變項相對於自己平常水準的變化。") else ""))))
  sr <- lapply(res, function(z) c(z, lab = paste0(fmt(z$beta, 2, FALSE), stars(z$p, mg)))); if (eq) sr <- do.call(c, lapply(2:K, function(t) lapply(res, function(z) { z$t <- t; w <- g1(mainm, z$fr, z$to, t); c(z, lab = paste0(fmt(w$beta, 2, FALSE), stars(z$p, mg))) })))
  if (K <= 8) out <- c(out, list(apa_figure(sprintf(T_("%s 的延宕路徑圖"), nmM[[mainm]]), "clpm", list(K = K, x = xl, y = yl, t = P$tlab, e = lapply(sr, function(z) list(fr = z$fr, to = z$to, t = z$t, lab = z$lab, sig = wu_sig(z$p)))),
    notes = c(T_("線上數字為標準化係數；實線為達顯著，虛線為未達顯著。圖中省略同一期的相關與隨機截距。"), star_note(mg)))))
  out
}
draw_clpm <- function(z) {
  op <- graphics::par(mai = c(.05, .05, .05, .05), family = FIG_FONT, xpd = NA); on.exit(graphics::par(op)); K <- z$K
  graphics::plot.new(); graphics::plot.window(c(0, 6.4), c(0, 3), xaxs = "i", yaxs = "i"); cx <- 1.0 + (seq_len(K) - .5) * 5.4 / K; cex <- if (K > 6) .62 else if (K > 4) .75 else .92; hw <- min(.42, 5.4 / K * .3); hh <- .2; yy <- c(x = 2.35, y = .6)
  for (v in c("x", "y")) { graphics::text(.45, yy[[v]], wrap_chars(z[[v]], 6), cex = .85); for (t in seq_len(K)) { graphics::rect(cx[t] - hw, yy[[v]] - hh, cx[t] + hw, yy[[v]] + hh); graphics::text(cx[t], yy[[v]], z$t[t], cex = cex) } }
  for (e in z$e) { x0 <- cx[e$t - 1] + hw; x1 <- cx[e$t] - hw; y0 <- yy[[e$fr]]; y1 <- yy[[e$to]]; if (e$fr != e$to) { s <- sign(y1 - y0); y0 <- y0 + s * hh * .6; y1 <- y1 - s * hh * .6 }
    graphics::arrows(x0, y0, x1, y1, length = .06, lty = if (e$sig) 1 else 2)
    at <- if (e$fr == e$to) .5 else .24; lx <- x0 + (x1 - x0) * at; ly <- y0 + (y1 - y0) * at + if (e$fr == e$to) (if (e$fr == "x") .17 else -.17) else 0
    w <- graphics::strwidth(e$lab, cex = cex * .95) / 2 + .02; h <- graphics::strheight(e$lab, cex = cex * .95) / 2 + .03; if (e$fr != e$to) graphics::rect(lx - w, ly - h, lx + w, ly + h, col = "white", border = NA); graphics::text(lx, ly, e$lab, cex = cex * .95) }
}
