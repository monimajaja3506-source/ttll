# 斷點迴歸（RDD）：rdrobust（Calonico, Cattaneo, & Titiunik, 2014）
#
# 表格參考 Huang（2021）Table 2、劉家樺與駱明慶（2026）表 6、段哲哲等（2022）表五：
#   各結果變項一欄；A 區為 MSE 最適頻寬，B 至 D 區為頻寬的 0.5、1.5、2 倍（穩健性）
#   每區列出斷點估計值、穩健 p 值、穩健 95% CI、頻寬、斷點左右的有效樣本
# 另有：共變項連續性檢定、分配變項密度檢定（Cattaneo, Jansson, & Ma, 2020；McCrary 檢定的改良）、斷點圖
# 模糊斷點：放入「實際接受處理」變項，估計值為斷點附近順從者的局部平均處理效果（LATE），並列出第一階段
#
# o：rdd_c（斷點）、rdd_kernel（triangular／epanechnikov／uniform）、rdd_p（局部多項式次數）

RDD_KERNEL_LAB <- c(triangular = "三角核", epanechnikov = "Epanechnikov 核", uniform = "均勻核")

rdd_one <- function(y, x, c, o, h = NULL, fuzzy = NULL, w = NULL) {
  args <- list(y = y, x = x, c = c, p = as.integer(o$rdd_p %||% 1), kernel = o$rdd_kernel %||% "triangular",
               vce = "nn", bwselect = "mserd")
  if (!is.null(h)) { args$h <- h; args$b <- h }
  if (!is.null(fuzzy)) args$fuzzy <- fuzzy
  if (!is.null(w)) args$weights <- w
  r <- suppressWarnings(do.call(rdrobust::rdrobust, args))
  list(est = r$coef[1, 1], se = r$se[1, 1], p_rb = r$pv[3, 1], ci = r$ci[3, ], h = r$bws[1, ],
       nl = r$N_h[1], nr = r$N_h[2], N = sum(r$N))
}

rdd_tables <- function(r, ctx, o) {
  if (!length(r$dvs) || !length(r$run)) return(list())
  d <- ctx$opts$d; mg <- ctx$opts$marginal
  if (!requireNamespace("rdrobust", quietly = TRUE)) return(msg_table(T_("斷點迴歸分析"), T_("需要 rdrobust 套件，請先執行「安裝套件.R」。")))
  c0 <- suppressWarnings(as.numeric(o$rdd_c %||% 0)); if (is.na(c0)) c0 <- 0
  x <- suppressWarnings(as.numeric(ctx$dat[[r$run]]))
  if (!any(x < c0, na.rm = TRUE) || !any(x >= c0, na.rm = TRUE))
    return(msg_table(T_("斷點迴歸分析"), sprintf(T_("分配變項「%s」在斷點 %s 的兩側都要有樣本；請確認選項中的斷點。"), lab(r$run, ctx), format(c0))))
  fz <- if (length(r$treat)) suppressWarnings(as.numeric(ctx$dat[[r$treat]])) else NULL
  w <- ctx$w
  kern <- o$rdd_kernel %||% "triangular"; pp <- as.integer(o$rdd_p %||% 1)
  mults <- c(1, .5, 1.5, 2)
  res <- lapply(r$dvs, function(v) {
    y <- suppressWarnings(as.numeric(ctx$dat[[v]]))
    ok <- !is.na(y) & !is.na(x) & (if (is.null(fz)) TRUE else !is.na(fz)) & (if (is.null(w)) TRUE else !is.na(w))
    a <- tryCatch(rdd_one(y[ok], x[ok], c0, o, fuzzy = if (!is.null(fz)) fz[ok], w = if (!is.null(w)) w[ok]), error = function(e) e)
    if (inherits(a, "error")) return(list(err = conditionMessage(a)))
    panels <- lapply(mults, function(m) if (m == 1) a else tryCatch(rdd_one(y[ok], x[ok], c0, o, h = a$h * m,
      fuzzy = if (!is.null(fz)) fz[ok], w = if (!is.null(w)) w[ok]), error = function(e) NULL))
    fs <- if (!is.null(fz)) tryCatch(rdd_one(fz[ok], x[ok], c0, o, h = a$h, w = if (!is.null(w)) w[ok]), error = function(e) NULL)
    pl <- tryCatch(suppressWarnings(rdrobust::rdplot(y[ok], x[ok], c = c0, hide = TRUE)), error = function(e) NULL)
    list(panels = panels, fs = fs, plot = pl, n = sum(ok))
  })
  names(res) <- r$dvs
  bad <- vapply(res, function(z) !is.null(z$err), TRUE)
  if (all(bad)) return(msg_table(T_("斷點迴歸分析"), sprintf(T_("無法估計：%s"), res[[1]]$err)))
  res <- res[!bad]
  hfmt <- function(h) if (abs(h[1] - h[2]) < 1e-8) sprintf("±%s", fmt(h[1], d)) else sprintf("[%s, %s]", fmt(-h[1], d), fmt(h[2], d))
  pan_rows <- function(z) {
    if (is.null(z)) return(rep("—", 5))
    c(paste0(fmt(z$est, d), stars(z$p_rb, mg)), fmt_p(z$p_rb), sprintf("[%s, %s]", fmt(z$ci[1], d), fmt(z$ci[2], d)),
      hfmt(z$h), sprintf("[%s, %s]", format(z$nl, big.mark = ","), format(z$nr, big.mark = ",")))
  }
  rl <- c(if (is.null(fz)) T_("斷點估計值") else T_("斷點估計值（LATE）"), T_("穩健 <i>p</i> 值"), T_("穩健 95% CI"), T_("頻寬 <i>h</i>"), T_("斷點左右有效樣本"))
  ptitle <- c(T_("A. MSE 最適頻寬"), T_("B. 頻寬 × 0.5"), T_("C. 頻寬 × 1.5"), T_("D. 頻寬 × 2"))
  rows <- list(); bold <- integer(); merges <- list(); rr <- 0; nc <- length(res) + 1
  for (k in seq_along(mults)) {
    rows[[length(rows) + 1]] <- c(ptitle[k], rep("", length(res))); rr <- rr + 1
    bold <- c(bold, rr); merges[[length(merges) + 1]] <- list(i = rr, j = 1:nc)
    cols <- lapply(res, function(z) pan_rows(z$panels[[k]]))
    blk <- cbind(rl, do.call(cbind, cols))
    if (k == 1 && !is.null(fz)) blk <- rbind(blk, c(T_("第一階段（處理機率的跳躍）"),
      vapply(res, function(z) if (is.null(z$fs)) "—" else sprintf("%s%s", fmt(z$fs$est, d), stars(z$fs$p_rb, mg)), "")))
    if (k == 1) blk <- rbind(blk, c(T_("樣本數"), vapply(res, function(z) format(z$n, big.mark = ","), "")))
    for (i in seq_len(nrow(blk))) rows[[length(rows) + 1]] <- blk[i, ]
    rr <- rr + nrow(blk)
  }
  df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  wu_rd <- vapply(names(res), function(v) {
    a <- res[[v]]$panels[[1]]; others <- Filter(Negate(is.null), res[[v]]$panels[-1])
    same <- all(vapply(others, function(z) sign(z$est) == sign(a$est) && wu_sig(z$p_rb) == wu_sig(a$p_rb), TRUE))
    sprintf(T_("就%s而言，斷點估計值為 %s（穩健 95%% CI [%s, %s], %s；頻寬 = %s，有效樣本 %d 人），%s%s"), wu_lab(v, ctx), fmt(a$est, d), fmt(a$ci[1], d), fmt(a$ci[2], d), wu_p(a$p_rb),
            fmt(a$h[1], d), as.integer(a$nl + a$nr),
            if (wu_sig(a$p_rb)) sprintf(T_("表示跨過斷點使%s顯著%s"), wu_lab(v, ctx), if (a$est > 0) T_("提高") else T_("降低")) else T_("斷點效果未達顯著"),
            if (length(others)) (if (same) T_("；改用 0.5 至 2 倍頻寬時結果一致，具穩健性") else T_("；不同頻寬下的結果不一致，宜審慎解讀")) else "")
  }, "")
  fz_note <- if (!is.null(fz)) sprintf(T_("模糊斷點：以「%s」為實際接受處理的變項，估計值為斷點附近順從者的局部平均處理效果（LATE）=（結果的跳躍）/（處理機率的跳躍）；第一階段為處理機率在斷點的跳躍。"), lab(r$treat, ctx))
  out <- list(apa_table(sprintf(T_("斷點迴歸分析：%s在 %s 的斷點效果"), lab(r$run, ctx), format(c0)), df,
    labels = c("", vapply(names(res), lab, "", ctx = ctx)), bold_rows = bold, merges = merges,
    notes = c(sprintf(T_("估計值為分配變項 ≥ %s（斷點右側）減去 < %s（左側）在斷點的差異。"), format(c0), format(c0)),
              sprintf(T_("採局部%s迴歸（%s 次）與%s加權（Calonico, Cattaneo, & Titiunik, 2014）；A 區頻寬為使均方誤差最小的最適頻寬（mserd），B 至 D 區為其 0.5、1.5、2 倍，用來檢查結果是否受頻寬影響。"),
                      if (pp == 1) T_("線性") else T_("多項式"), pp, T_(RDD_KERNEL_LAB[[kern]])),
              T_("顯著性與信賴區間採穩健偏誤校正推論（robust bias-corrected），標準誤以最近鄰法估計異質變異。"),
              fz_note, weight_note(ctx), star_note(mg)),
    writeup = c(paste0(sprintf(T_("本研究以%s為分配變項、%s為斷點，採局部線性迴歸與穩健偏誤校正推論（Calonico, Cattaneo, & Titiunik, 2014）估計斷點效果，結果如{TAB}所示。"),
                               wu_lab(r$run, ctx), format(c0)),
                       if (!is.null(fz)) sprintf(T_("由於實際接受處理與否並非完全由斷點決定，採模糊斷點設計，以%s為實際處理變項，估計值為斷點附近順從者的局部平均處理效果。"), wu_lab(r$treat, ctx)) else "",
                       wu_end(wu_rd[1])), if (length(wu_rd) > 1) vapply(wu_rd[-1], wu_end, ""))))

  # ---- 共變項連續性檢定 ----
  if (length(r$covs)) {
    crow <- lapply(r$covs, function(v) {
      y <- suppressWarnings(as.numeric(ctx$dat[[v]])); ok <- !is.na(y) & !is.na(x)
      z <- tryCatch(rdd_one(y[ok], x[ok], c0, o), error = function(e) NULL)
      c(lab(v, ctx), pan_rows(z))
    })
    cdf <- as.data.frame(do.call(rbind, crow), stringsAsFactors = FALSE)
    csig <- r$covs[grepl("\\*", cdf[[2]])]
    out <- c(out, list(apa_table(T_("共變項在斷點的連續性檢定"), cdf,
      labels = c(T_("共變項"), T_("斷點估計值"), T_("穩健 <i>p</i> 值"), T_("穩健 95% CI"), T_("頻寬 <i>h</i>"), T_("斷點左右有效樣本")),
      notes = c(T_("以各共變項為結果變項進行斷點迴歸（各自使用 MSE 最適頻寬）。共變項在斷點不應有跳躍；皆不顯著時，表示斷點兩側的樣本特性相似，支持斷點設計的有效性（Lee & Lemieux, 2010）。"),
                star_note(mg)),
      writeup = wu_par(T_("為檢驗斷點設計的有效性，本研究以各共變項為結果變項進行斷點迴歸，結果如{TAB}所示。"),
        if (!length(csig)) sprintf(T_("%s在斷點皆無顯著跳躍，顯示斷點兩側的樣本特性相似，支持斷點設計的有效性（Lee & Lemieux, 2010）。"), wu_and(vapply(r$covs, wu_lab, "", ctx = ctx)))
        else sprintf(T_("%s在斷點有顯著跳躍，斷點兩側的樣本特性可能不同，估計結果宜審慎解讀。"), wu_and(vapply(csig, wu_lab, "", ctx = ctx)))))))
  }

  # ---- 分配變項的密度檢定 ----
  if (requireNamespace("rddensity", quietly = TRUE)) {
    dn <- tryCatch(suppressWarnings(rddensity::rddensity(X = x[!is.na(x)], c = c0)), error = function(e) NULL)
    if (!is.null(dn)) {
      tv <- dn$test$t_jk; pv <- dn$test$p_jk
      ddf <- data.frame(a = c(T_("檢定統計量 <i>T</i>"), T_("<i>p</i> 值"), T_("頻寬（左／右）"), T_("有效樣本（左／右）")),
                        b = c(fmt(tv, 3), fmt_p(pv), sprintf(T_("%s ／ %s"), fmt(dn$h$left, d), fmt(dn$h$right, d)),
                              sprintf(T_("%s ／ %s"), format(dn$N$eff_left, big.mark = ","), format(dn$N$eff_right, big.mark = ","))),
                        stringsAsFactors = FALSE)
      out <- c(out, list(apa_table(sprintf(T_("%s在斷點的密度連續性檢定"), lab(r$run, ctx)), ddf, labels = c(T_("項目"), T_("結果")),
        notes = c(T_("以局部多項式密度估計檢定分配變項在斷點兩側的密度是否相同（Cattaneo, Jansson, & Ma, 2020；McCrary 檢定的改良版）。不顯著表示沒有證據顯示樣本會操弄分配變項而集中在斷點的某一側。"),
                  if (isTRUE(pv < .05)) T_("本檢定達顯著，斷點兩側的密度不同，需留意分配變項是否被操弄。") else T_("本檢定未達顯著，支持分配變項沒有被操弄。")),
        writeup = sprintf(T_("分配變項的密度檢定（Cattaneo, Jansson, & Ma, 2020）結果如{TAB}所示，<i>T</i> = %s, %s，%s。"), fmt(tv, 2), wu_p(pv),
                          if (isTRUE(pv < .05)) T_("斷點兩側的樣本密度有顯著差異，可能有操弄分配變項的情形") else T_("斷點兩側的樣本密度沒有顯著差異，沒有證據顯示樣本操弄分配變項")))))
    }
  }

  # ---- 斷點圖 ----
  for (v in names(res)[seq_len(min(4, length(res)))]) {
    pl <- res[[v]]$plot; if (is.null(pl)) next
    vb <- pl$vars_bins; vp <- pl$vars_poly
    out <- c(out, list(apa_figure(sprintf(T_("%s的斷點圖"), lab(v, ctx)), "rdplot",
      list(bx = vb$rdplot_mean_x, by = vb$rdplot_mean_y, px = vp$rdplot_x, py = vp$rdplot_y, cut = c0,
           xlab = lab(r$run, ctx), ylab = lab(v, ctx)),
      notes = T_("圓點為各區間（依資料自動決定區間數，rdplot）的平均數；曲線為斷點兩側分別配適的四次多項式；虛線為斷點。"))))
  }
  out
}

draw_rdplot <- function(dat) {
  op <- graphics::par(mar = c(4.2, 4.6, 1, 1), family = FIG_FONT, mgp = c(2.6, .6, 0), tcl = -.3)
  on.exit(graphics::par(op))
  yr <- range(c(dat$by, dat$py), na.rm = TRUE)
  graphics::plot(dat$bx, dat$by, pch = 1, cex = .8, xlab = dat$xlab, ylab = wrap_chars(dat$ylab, 14), ylim = yr, las = 1, bty = "l")
  l <- dat$px < dat$cut; rgt <- dat$px > dat$cut
  graphics::lines(dat$px[l], dat$py[l], lwd = 1.8)
  graphics::lines(dat$px[rgt], dat$py[rgt], lwd = 1.8)
  graphics::abline(v = dat$cut, lty = 2)
}
