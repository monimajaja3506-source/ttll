# 潛在成長曲線模型（LGCM）：無成長、線性、二次的比較，成長參數，以及背景變項對起始值與成長率的影響
# r：y（一個變項；寬格式放 k 欄）、unit、time、covs；o：gr_shape（auto／linear／quad）、pn_miss、pan_k
growth_syntax <- function(tm, shape, nc = 0) {
  K <- length(tm); y <- paste0("y", seq_len(K)); g <- c("i", if (shape != "none") "s", if (shape %in% c("quad", "quad0")) "q"); L <- paste("i =~", paste0("1*", y, collapse = " + "))
  if ("s" %in% g) L <- c(L, paste("s =~", paste0(format(tm, digits = 12, trim = TRUE), "*", y, collapse = " + "))); if ("q" %in% g) L <- c(L, paste("q =~", paste0(format(tm^2, digits = 12, trim = TRUE), "*", y, collapse = " + ")))
  L <- c(L, sprintf("%s ~~ %s", y, y), sprintf("%s ~ 0*1", y), sprintf("%s ~ 1", g)); rv <- if (shape == "quad0") c("i", "s") else g
  for (a in seq_along(rv)) for (b in a:length(rv)) L <- c(L, sprintf("%s ~~ %s", rv[a], rv[b])); if (shape == "quad0") L <- c(L, "q ~~ 0*q")
  if (nc) L <- c(L, sprintf("%s ~ %s", rv, paste0("c", seq_len(nc), collapse = " + "))); paste(L, collapse = "\n")
}
growth_tables <- function(r, ctx, o) {
  ttl <- T_("成長曲線分析"); d <- ctx$opts$d; mg <- ctx$opts$marginal; if (!length(r$y)) return(list())
  P <- tryCatch(pn_data(r, ctx, o, "y", "covs"), error = function(e) e); if (inherits(P, "error")) return(msg_table(ttl, conditionMessage(P)))
  if (length(P$cols$y) != 1) return(msg_table(ttl, T_("依變項只能放一個變項（寬格式時放這個變項的所有波次）。")))
  K <- P$K; if (K < 3) return(msg_table(ttl, T_("成長曲線至少需要三波資料；兩波請改用追蹤資料迴歸或交叉延宕分析。")))
  yl <- P$lab[[P$cols$y]]; W <- pn_wide(P, P$cols$y, "y"); kp <- colSums(!is.na(W)) >= 10; if (sum(kp) < 3) return(msg_table(ttl, T_("有足夠作答的波次少於三波。")))
  tl <- P$tlab[kp]; tn <- P$tnum[kp]; W <- W[, kp]; K <- ncol(W); names(W) <- paste0("y", seq_len(K)); tm <- tn - tn[1]
  # 時間以「最小間隔」為一單位（例如每兩年一次 → 0、1、2），避免尺度過大
  un <- min(diff(tn)); tm <- tm / un; sc <- max(1, max(tm) / 4)  # sc：內部縮放，報告時換回
  nc <- 0; if (length(r$covs)) { C <- tryCatch(pn_ti(P, r$covs, ctx), error = function(e) NULL); if (is.null(C)) return(msg_table(ttl, T_("背景變項沒有變異（只有一個類別或全部遺漏），請移除後再分析。"))) else { nc <- ncol(C); cn <- colnames(C); mc <- colMeans(C, na.rm = TRUE); isd <- apply(C, 2, function(z) all(z %in% c(0, 1, NA))); C <- sweep(C, 2, ifelse(isd, 0, mc)); colnames(C) <- paste0("c", seq_len(nc)); WC <- cbind(W, C) } }
  W <- W[rowSums(!is.na(W)) > 0, ]; sy <- stats::sd(unlist(W), na.rm = TRUE); if (!isTRUE(sy > 0)) return(msg_table(ttl, T_("變項沒有變異，無法估計。"))); W <- W / sy
  sh <- c("none", "linear", if (K >= 4) "quad"); fs <- lapply(stats::setNames(sh, sh), function(s) pn_lav(growth_syntax(tm / sc, s), W, o))
  # 二次項的個別差異估不出來時，改為只估平均的曲度
  if (K >= 4 && (!is.null(fs$quad$err) || isTRUE(fs$quad$bad))) { z <- pn_lav(growth_syntax(tm / sc, "quad0"), W, o); if (is.null(z$err)) { z$q0 <- TRUE; fs$quad <- z } }
  ok <- names(fs)[vapply(fs, function(z) is.null(z$err), NA)]; if (!any(c("linear", "quad") %in% ok)) return(msg_table(ttl, sprintf(T_("無法估計：%s"), fs$linear$err)))
  nmS <- c(none = T_("無成長（只有截距）"), linear = T_("線性成長"), quad = T_("二次成長")); bic <- vapply(ok, function(s) stats::BIC(fs[[s]]$fit), 0)
  want <- o$gr_shape %||% "auto"; pick <- if (want %in% ok && want != "none") want else { cc <- intersect(c("linear", "quad"), ok); g <- cc[!vapply(cc, function(s) isTRUE(fs[[s]]$bad), NA)]; if (length(g)) cc <- g; cc[which.min(bic[cc])] }
  lr <- function(a, b) tryCatch({ x <- suppressWarnings(lavaan::lavTestLRT(fs[[a]]$fit, fs[[b]]$fit)); c(x[2, "Chisq diff"], x[2, "Df diff"], x[2, "Pr(>Chisq)"]) }, error = function(e) rep(NA, 3))
  pr <- c(linear = "none", quad = "linear"); fv <- lapply(fs[ok], function(z) fit_values(z$fit)); N <- lavaan::lavInspect(fs[[pick]]$fit, "nobs")
  ftd <- do.call(rbind, lapply(ok, function(s) { f <- fv[[s]]; x <- if (!is.na(pr[s]) && pr[[s]] %in% ok) lr(s, pr[[s]]) else rep(NA, 3)
    c(nmS[[s]], fmt(f$chisq, d), round(f$df), fmt_p(f$p), fmt(f$cfi, d, FALSE), fmt(f$tli, d, FALSE), fmt(f$rmsea, d, FALSE), fmt(f$srmr, d, FALSE), fmt(bic[[s]], 1), if (is.na(x[1])) "" else sprintf("%s%s (%d)", fmt(x[1], 2), stars(x[3], mg), as.integer(x[2]))) }))
  f <- fv[[pick]]; ut <- if (P$wide) T_("每一波為一個時間單位") else if (un == 1) T_("時間單位為 1（例如 1 年或 1 波）") else sprintf(T_("時間以 %s 為一個單位"), format(un))
  out <- list(apa_table(sprintf(T_("%s的成長模型比較"), yl), as.data.frame(ftd, stringsAsFactors = FALSE), labels = c(T_("模型"), "χ²", "<i>df</i>", "<i>p</i>", "CFI", "TLI", "RMSEA", "SRMR", "BIC", T_("Δχ²（Δ<i>df</i>）")), left = 1,
    notes = c(sprintf(T_("<i>N</i> = %d。以穩健最大概似法（MLR）估計。"), N), pn_miss_note(o), T_("Δχ² 為與上一個模型的比較；BIC 越小越好。建議標準：CFI、TLI ≥ .90，RMSEA、SRMR ≤ .08。"), sprintf(T_("後續採用%s模型%s。"), nmS[[pick]], if (want %in% ok) T_("（依選項指定）") else T_("（BIC 較小）")),
      if (identical(names(which.min(bic)), "none")) T_("無成長模型的 BIC 最小，表示這段期間的變化很小，成長率的解讀宜保守。"),
      if (isTRUE(fs$quad$q0)) T_("二次項的個別差異無法穩定估計，二次模型只估計平均的曲度。"), if (K == 3) T_("只有三波，無法估計二次成長。"), pn_nowt(ctx)),
    writeup = wu_par(sprintf(T_("本研究以潛在成長曲線模型分析%s在 %d 波之間的變化，模型比較如{TAB}所示。"), wu_q(yl), K), sprintf(T_("%s模型的適配度為 χ²(%d) = %s, %s，CFI = %s，TLI = %s，RMSEA = %s，SRMR = %s。"), nmS[[pick]], as.integer(round(f$df)), fmt(f$chisq, 2), wu_p(f$p), fmt(f$cfi, d, FALSE), fmt(f$tli, d, FALSE), fmt(f$rmsea, d, FALSE), fmt(f$srmr, d, FALSE)), if (isTRUE(f$cfi >= .90 && f$srmr <= .10)) T_("故以此模型進行後續分析。") else T_("模型適配度不佳，成長參數不宜解讀；應檢查各波題目是否相同，或改用其他成長型態。"))))
  pe <- lavaan::parameterEstimates(fs[[pick]]$fit); ss <- lavaan::standardizedSolution(fs[[pick]]$fit); g <- c("i", "s", if (pick == "quad") "q"); gl <- c(i = T_("起始值（截距）"), s = T_("成長率（斜率）"), q = T_("曲度（二次項）")); k1 <- c(i = 1, s = 1 / sc, q = 1 / sc^2)
  gp <- function(a, op, b = "") { z <- pe[pe$lhs == a & pe$op == op & pe$rhs == b, ][1, ]; if (is.na(z$se) || z$se == 0) z$pvalue <- NA; z }
  rows <- lapply(g, function(v) { m <- gp(v, "~1"); s2 <- gp(v, "~~", v); c(gl[[v]], paste0(fmt(m$est * k1[[v]] * sy, d), stars(m$pvalue, mg)), fmt(m$se * k1[[v]] * sy, d), if (isTRUE(s2$est == 0)) c("—", "") else c(paste0(fmt(s2$est * (k1[[v]] * sy)^2, d), stars(s2$pvalue, mg)), fmt(s2$se * (k1[[v]] * sy)^2, d))) })
  is_ <- gp("i", "~~", "s"); r_is <- ss$est.std[ss$lhs == "i" & ss$op == "~~" & ss$rhs == "s"][1]; mi <- gp("i", "~1"); m1 <- gp("s", "~1"); vs <- gp("s", "~~", "s"); mq <- if (pick == "quad") gp("q", "~1") else NULL; bad <- isTRUE(fs[[pick]]$bad)
  out <- c(out, list(apa_table(sprintf(T_("%s的成長參數"), yl), as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE), labels = c(T_("成長因素"), T_("平均數"), "<i>SE</i>", T_("變異數"), "<i>SE</i>"), left = 1,
    notes = c(sprintf(T_("起始值為%s的估計水準；%s。"), tl[1], ut), T_("平均數表示整體的平均軌跡；變異數顯著表示個體之間的起始水準或變化速度不同。"), sprintf(T_("起始值與成長率的相關為 %s%s。"), if (isTRUE(abs(r_is) <= 1)) fmt(r_is, d, FALSE) else "—", if (isTRUE(abs(r_is) <= 1)) stars(is_$pvalue, mg) else ""),
      if (bad) T_("<b>注意：</b>模型出現不合理的估計（例如變異數為負），成長率的個別差異可能很小或樣本太少，變異數請勿解讀。"), star_note(mg)),
    writeup = wu_par(sprintf(T_("成長參數如{TAB}所示。%s的平均起始值為 %s。"), wu_q(yl), fmt(mi$est * sy, d)),
      if (pick == "linear") (if (wu_sig(m1$pvalue)) sprintf(T_("平均成長率為 %s（%s），表示整體而言隨時間顯著%s。"), fmt(m1$est * sy / sc, d), wu_p(m1$pvalue), if (m1$est > 0) T_("上升") else T_("下降")) else sprintf(T_("平均成長率為 %s（%s），整體而言沒有顯著的變化。"), fmt(m1$est * sy / sc, d), wu_p(m1$pvalue)))
      else sprintf(T_("線性項為 %s（%s），二次項為 %s（%s）。"), fmt(m1$est * sy / sc, d), wu_p(m1$pvalue), fmt(mq$est * sy / sc^2, d), wu_p(mq$pvalue)),
      if (bad) "" else if (wu_sig(vs$pvalue)) T_("成長率的變異數達顯著，表示個體之間的變化速度不同。") else T_("成長率的變異數未達顯著，表示個體之間的變化速度沒有明顯差異。"),
      if (!bad && wu_sig(is_$pvalue)) (if (r_is < 0) T_("起始值與成長率呈顯著負相關，起始水準越高者，後續上升較慢或下降較快。") else T_("起始值與成長率呈顯著正相關，起始水準越高者，後續上升較快或下降較慢。")) else ""))))
  # 平均軌跡圖
  T1 <- tm / sc; mu <- (mi$est + m1$est * T1 + (if (pick == "quad") mq$est * T1^2 else 0)) * sy
  cx <- ctx; cx$w <- NULL; fg <- tr_fig(sprintf(T_("%s的平均成長軌跡"), yl), rbind(colMeans(W, na.rm = TRUE) * sy, mu), NULL, c(T_("觀察平均數"), T_("模型估計")), tl, T_("平均數"), cx); if (!identical(o$pn_miss, "listwise")) fg$notes <- c(fg$notes, T_("觀察平均數只用各波有作答者計算；模型估計考慮了中途流失者，兩者可能略有差異。"))
  if (nc) {
    sp <- if (pick == "quad" && isTRUE(fs$quad$q0)) "quad0" else pick; X <- cbind(WC[, paste0("y", seq_len(K))] / sy, WC[, paste0("c", seq_len(nc)), drop = FALSE]); X <- X[stats::complete.cases(X[, -seq_len(K)]) & rowSums(!is.na(X[, seq_len(K)])) > 0, ]
    z <- pn_lav(growth_syntax(T1, sp, nc), X, o); tc <- sprintf(T_("背景變項對%s起始值與成長率的影響"), yl)
    if (!is.null(z$err)) out <- c(out, msg_table(tc, sprintf(T_("無法估計：%s"), z$err))) else {
      p2 <- lavaan::parameterEstimates(z$fit, rsquare = TRUE); s2 <- lavaan::standardizedSolution(z$fit); gv <- if (sp == "quad0") c("i", "s") else g; ef <- list()
      rw <- lapply(seq_len(nc), function(j) c(cn[j], unlist(lapply(gv, function(v) { e <- p2[p2$lhs == v & p2$op == "~" & p2$rhs == paste0("c", j), ][1, ]; be <- s2$est.std[s2$lhs == v & s2$op == "~" & s2$rhs == paste0("c", j)][1]; ef[[length(ef) + 1]] <<- list(v = v, x = cn[j], b = e$est * k1[[v]] * sy, p = e$pvalue); c(paste0(fmt(e$est * k1[[v]] * sy, d), stars(e$pvalue, mg)), fmt(e$se * k1[[v]] * sy, d), fmt(be, d, FALSE)) }))))
      r2 <- c("<i>R</i>²", unlist(lapply(gv, function(v) c(fmt(p2$est[p2$lhs == v & p2$op == "r2"][1], d, FALSE), "", "")))); f2 <- fit_values(z$fit); sg <- Filter(function(e) wu_sig(e$p), ef)
      out <- c(out, list(apa_table(tc, as.data.frame(do.call(rbind, c(rw, list(r2))), stringsAsFactors = FALSE), labels = c(T_("變項"), rep(c("<i>B</i>", "<i>SE</i>", "β"), length(gv))), top = list(list(values = c("", unname(gl[gv])), widths = c(1, rep(3, length(gv))))), seps = nc, left = 1,
        notes = c(sprintf(T_("<i>N</i> = %d；CFI = %s，TLI = %s，RMSEA = %s，SRMR = %s。"), lavaan::lavInspect(z$fit, "nobs"), fmt(f2$cfi, d, FALSE), fmt(f2$tli, d, FALSE), fmt(f2$rmsea, d, FALSE), fmt(f2$srmr, d, FALSE)), T_("長格式資料中，每個個體的背景變項取最早一筆有作答的值；連續變項以平均數中心化。背景變項遺漏者不納入。"), if (isTRUE(z$bad)) T_("<b>注意：</b>模型出現不合理的估計（例如變異數為負），結果請保守解讀。"), star_note(mg)),
        writeup = wu_par(T_("背景變項對成長因素的影響如{TAB}所示。"), if (length(sg)) wu_end(paste(vapply(sg, function(e) sprintf(T_("%s對%s有顯著的%s影響（<i>B</i> = %s, %s）"), wu_q(e$x), gl[[e$v]], wu_dir(e$b), fmt(e$b, d), wu_p(e$p)), ""), collapse = T_("；"))) else T_("各背景變項對起始值與成長率皆沒有顯著影響。")))))
    }
  }
  c(out, list(fg))
}
