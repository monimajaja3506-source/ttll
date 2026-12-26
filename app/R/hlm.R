# 多層次模型（兩層）：線性（lmerTest）、邏輯斯（lme4::glmer）；加權時用 WeMix
# r：dv、l1（第一層變項）、l2（第二層變項）、grp（分組變項）
# o：hlm_c1（第一層中心化：group／grand／none）、hlm_c2（第二層：grand／none）、hlm_gm（加入組平均數）、
#    hlm_slopes（隨機斜率的第一層變項）、hlm_cross（跨層交互作用，"第二層變項|第一層變項"）

HLM_CACHE <- new.env()
HLM_C1_LAB <- c(group = "組平均中心化", grand = "總平均中心化", none = "不中心化")

hlm_tables <- function(r, ctx, o, family = c("linear", "logistic")) {
  family <- match.arg(family)
  ttl <- if (family == "linear") T_("多層次線性模型分析") else T_("多層次邏輯斯迴歸分析")
  y <- r$dv; g <- r$grp; l1 <- r$l1; l2 <- r$l2
  if (!length(y) || !length(g)) return(list())
  y <- y[1]; g <- g[1]
  if (length(intersect(c(y, g), c(l1, l2))) || y == g || length(intersect(l1, l2)))
    return(msg_table(ttl, T_("依變項、分組變項、第一層與第二層變項不能重複。")))
  d <- ctx$opts$d; mg <- ctx$opts$marginal
  c1 <- o$hlm_c1 %||% "group"; c2 <- o$hlm_c2 %||% "grand"; add_gm <- isTRUE(o$hlm_gm) && c1 == "group"
  slopes <- intersect(o$hlm_slopes, l1)
  cross <- Filter(function(s) { p <- strsplit(s, "|", fixed = TRUE)[[1]]; length(p) == 2 && p[1] %in% l2 && p[2] %in% l1 }, o$hlm_cross %||% character())

  # ---- 依變項 ----
  yraw <- ctx$dat[[y]]; ylab <- lab(y, ctx)
  if (family == "logistic") {
    ty <- get_type(y, ctx)
    if (identical(ty, "cont")) {
      vals <- sort(unique(stats::na.omit(as.numeric(yraw))))
      if (!all(vals %in% c(0, 1))) return(msg_table(ttl, sprintf(T_("「%s」不是二分變項，無法做邏輯斯迴歸。"), ylab)))
      Y <- as.numeric(yraw)
    } else {
      Y <- ifelse(is.na(yraw), NA, as.numeric(as.character(yraw) != ty))
      ylab <- sprintf(T_("%s（%s=0）"), ylab, level_label(ty, y, yraw, ctx$meta))
    }
  } else Y <- as.numeric(yraw)

  # ---- 預測變項 ----
  n0 <- nrow(ctx$dat)
  cols <- list(); info <- list()
  add_var <- function(v, level) {
    t <- get_type(v, ctx)
    ex <- expand_var(ctx$dat[[v]], v, t, ctx$meta)
    hd <- ex$rows$label[ex$rows$header]; rr <- ex$rows[!ex$rows$header, ]
    ks <- character()
    for (j in seq_len(ncol(ex$X))) {
      k <- paste0("x", length(cols) + 1)
      cols[[k]] <<- ex$X[[j]]
      info[[k]] <<- list(var = v, level = level, cont = identical(t, "cont"),
                         label = if (length(hd)) paste0(hd, T_("－"), trimws(rr$label[j])) else rr$label[j])
      ks <- c(ks, k)
    }
    ks
  }
  k1 <- lapply(stats::setNames(l1, l1), add_var, level = 1)
  k2 <- lapply(stats::setNames(l2, l2), add_var, level = 2)
  dd <- data.frame(y = Y, .g = as.character(ctx$dat[[g]]), .w = ctx$w %||% rep(1, n0), stringsAsFactors = FALSE)
  if (length(cols)) dd <- cbind(dd, as.data.frame(cols))
  dd <- dd[stats::complete.cases(dd), , drop = FALSE]
  if (nrow(dd) < 10) return(msg_table(ttl, T_("有效樣本數不足。")))
  w <- dd$.w; wtd <- !is.null(ctx$w)
  ng <- length(unique(dd$.g))
  if (ng < 5) return(msg_table(ttl, sprintf(T_("分組變項「%s」只有 %d 組，組數太少，無法估計多層次模型。"), lab(g, ctx), ng)))

  # ---- 中心化 ----
  gmean <- function(x) { s <- rowsum(x * w, dd$.g); n <- rowsum(w, dd$.g); (s / n)[dd$.g, 1] }
  notes_c <- character(); not_const <- character()
  for (k in names(info)) {
    it <- info[[k]]; x <- dd[[k]]
    if (it$level == 1 && it$cont) {
      if (c1 == "group") {
        gm <- gmean(x); dd[[k]] <- x - gm
        if (add_gm) { nk <- paste0(k, "m"); dd[[nk]] <- gm - wmean(x, w)
          info[[nk]] <- list(var = it$var, level = 2, cont = TRUE, label = paste0(it$label, T_("（組平均）")), gm = TRUE) }
      } else if (c1 == "grand") dd[[k]] <- x - wmean(x, w)
    }
    if (it$level == 2) {
      if (any(tapply(x, dd$.g, function(z) length(unique(z)) > 1))) not_const <- c(not_const, it$label)
      if (it$cont && c2 == "grand") {
        gv <- tapply(x, dd$.g, mean); dd[[k]] <- x - mean(gv)
      }
    }
  }
  ks1 <- unlist(k1); ks2 <- c(unlist(k2), grep("^x[0-9]+m$", names(info), value = TRUE))
  ksl <- unlist(k1[slopes])
  kx <- character()
  for (s in cross) {
    p <- strsplit(s, "|", fixed = TRUE)[[1]]
    for (a in k2[[p[1]]]) for (bb in k1[[p[2]]]) {
      k <- paste0(a, "_", bb); dd[[k]] <- dd[[a]] * dd[[bb]]
      info[[k]] <- list(level = 3, label = paste0(info[[a]]$label, " × ", info[[bb]]$label))
      kx <- c(kx, k)
    }
  }

  # ---- 模型序列 ----
  re <- function(sl) if (length(sl)) sprintf("(1 + %s | .g)", paste(sl, collapse = " + ")) else "(1 | .g)"
  specs <- list(list(fx = character(), sl = character(), name = T_("零模型")))
  if (length(ks1)) specs[[length(specs) + 1]] <- list(fx = ks1, sl = character())
  if (length(ks2)) specs[[length(specs) + 1]] <- list(fx = c(ks1, ks2), sl = character())
  if (length(ksl) || length(kx)) specs[[length(specs) + 1]] <- list(fx = c(ks1, ks2, kx), sl = ksl)
  fit1 <- function(sp) {
    f <- stats::as.formula(paste("y ~", paste(c("1", sp$fx), collapse = " + "), "+", re(sp$sl)))
    key <- paste(deparse(f), family, wtd, nrow(dd), round(sum(dd$y * w), 6), round(sum(as.matrix(dd[, sp$fx, drop = FALSE])), 6), c1, c2)
    hit <- HLM_CACHE[[key]]; if (!is.null(hit)) return(hit)
    res <- tryCatch(suppressWarnings(suppressMessages({
      if (wtd) {
        dd2 <- dd; names(dd2)[names(dd2) == ".g"] <- "grpid"; dd2$wgt1 <- dd2$.w; dd2$wgt2 <- 1
        m <- WeMix::mix(stats::as.formula(sub(".g)", "grpid)", deparse(f, width.cutoff = 500L), fixed = TRUE)), data = dd2, weights = c("wgt1", "wgt2"), family = if (family == "logistic") stats::binomial(link = "logit"))
        ct <- summary(m)$coef
        list(B = stats::setNames(ct[, 1], rownames(ct)), SE = stats::setNames(ct[, 2], rownames(ct)), p = stats::setNames(2 * stats::pnorm(-abs(ct[, 1] / ct[, 2])), rownames(ct)), vc = m$varDF, dev = -2 * m$lnl,
             aic = NA, bic = NA, df = NA, npar = NA)
      } else {
        m <- if (family == "linear") lmerTest::lmer(f, data = dd, REML = FALSE)
             else lme4::glmer(f, data = dd, family = stats::binomial(), control = lme4::glmerControl(optimizer = "bobyqa"))
        ct <- summary(m)$coefficients
        pcol <- grep("^Pr", colnames(ct))
        list(B = stats::setNames(ct[, 1], rownames(ct)), SE = stats::setNames(ct[, 2], rownames(ct)), p = stats::setNames(ct[, pcol], rownames(ct)), vc = as.data.frame(lme4::VarCorr(m)),
             dev = -2 * as.numeric(stats::logLik(m)), aic = stats::AIC(m), bic = stats::BIC(m),
             npar = attr(stats::logLik(m), "df"), singular = lme4::isSingular(m))
      }
    })), error = function(e) list(error = conditionMessage(e)))
    HLM_CACHE[[key]] <- res
    res
  }
  fits <- lapply(specs, fit1)
  errs <- unlist(lapply(fits, `[[`, "error"))
  if (length(errs)) return(msg_table(ttl, paste(T_("模型無法估計："), errs[1])))

  # ---- 變異成分 ----
  s2_of <- function(f) if (family == "logistic") pi^2 / 3 else f$vc$vcov[f$vc$grp == "Residual"][1]
  t00_of <- function(f) f$vc$vcov[f$vc$grp != "Residual" & f$vc$var1 == "(Intercept)" & is.na(f$vc$var2)][1]
  t11_of <- function(f, k) { v <- f$vc$vcov[f$vc$grp != "Residual" & f$vc$var1 == k & is.na(f$vc$var2)]; if (length(v)) v[1] else NA }
  f0 <- fits[[1]]
  icc <- t00_of(f0) / (t00_of(f0) + s2_of(f0))

  # ---- 表格 ----
  show_or <- family == "logistic" && isTRUE(ctx$opts$show_or)
  stats_cols <- c("B", "SE", if (show_or) "OR"); ns <- length(stats_cols); M <- length(fits)
  cell <- function(f, k) {
    nm <- if (k == "(Intercept)") k else k
    if (!nm %in% names(f$B)) return(rep("", ns))
    c(paste0(fmt(f$B[[nm]], d), stars(f$p[[nm]], mg)), fmt(f$SE[[nm]], d), if (show_or) fmt(exp(f$B[[nm]]), d))
  }
  fx_rows <- list(list(sec = T_("固定效果"), lab = T_("截距"), k = "(Intercept)"))
  for (k in ks1) fx_rows[[length(fx_rows) + 1]] <- list(sec = T_("第一層"), lab = info[[k]]$label, k = k)
  for (k in ks2) fx_rows[[length(fx_rows) + 1]] <- list(sec = T_("第二層"), lab = info[[k]]$label, k = k)
  for (k in kx) fx_rows[[length(fx_rows) + 1]] <- list(sec = T_("跨層交互作用"), lab = info[[k]]$label, k = k)
  body <- lapply(fx_rows, function(rw) c(rw$sec, rw$lab, unlist(lapply(fits, cell, k = rw$k))))
  one <- function(vals) unlist(lapply(vals, function(v) c(v, rep("", ns - 1))))
  rand <- list(c(T_("隨機效果"), T_("截距變異（τ₀₀）"), one(lapply(fits, function(f) fmt(t00_of(f), d)))))
  for (k in ksl) rand[[length(rand) + 1]] <- c(T_("隨機效果"), sprintf(T_("%s斜率變異（τ₁₁）"), info[[k]]$label),
                                                one(lapply(fits, function(f) fmt(t11_of(f, k), d))))
  if (family == "linear") rand[[length(rand) + 1]] <- c(T_("隨機效果"), T_("組內變異（σ²）"), one(lapply(fits, function(f) fmt(s2_of(f), d))))
  r2w <- function(f) if (family == "linear") 1 - s2_of(f) / s2_of(f0) else NA
  r2b <- function(f) 1 - t00_of(f) / t00_of(f0)
  lrt <- function(i) {
    if (i == 1 || wtd) return("")
    a <- fits[[i - 1]]; b <- fits[[i]]
    chi <- a$dev - b$dev; df <- b$npar - a$npar
    if (!is.finite(chi) || df <= 0) return("")
    paste0(fmt(chi, d), stars(stats::pchisq(chi, df, lower.tail = FALSE), mg), T_("（"), df, T_("）"))
  }
  mi <- Filter(Negate(is.null), list(
    c(T_("模型資訊"), "ICC", one(c(list(fmt(icc, d, FALSE)), rep(list(""), M - 1)))),
    c(T_("模型資訊"), if (wtd) T_("−2 × 加權對數概似值") else T_("離異數（−2LL）"), one(lapply(fits, function(f) fmt(f$dev, d)))),
    if (!wtd) c(T_("模型資訊"), "AIC", one(lapply(fits, function(f) fmt(f$aic, d)))),
    if (!wtd) c(T_("模型資訊"), "BIC", one(lapply(fits, function(f) fmt(f$bic, d)))),
    if (!wtd && M > 1) c(T_("模型資訊"), T_("Δχ²（Δ<i>df</i>）"), one(lapply(seq_len(M), lrt))),
    if (family == "linear") c(T_("模型資訊"), T_("組內解釋變異（<i>R</i>²₁）"), one(c(list(""), lapply(fits[-1], function(f) fmt(r2w(f), d, FALSE))))),
    c(T_("模型資訊"), T_("組間解釋變異（<i>R</i>²₂）"), one(c(list(""), lapply(fits[-1], function(f) if (length(ksl) && identical(f, fits[[M]])) "" else fmt(r2b(f), d, FALSE))))),
    c(T_("模型資訊"), T_("<i>N</i>（第一層）"), one(rep(list(as.character(nrow(dd))), M))),
    c(T_("模型資訊"), sprintf(T_("組數（%s）"), if (nchar(lab(g, ctx)) > 12) g else lab(g, ctx)), one(rep(list(as.character(ng)), M)))))
  mat <- rbind(do.call(rbind, body), do.call(rbind, rand), do.call(rbind, mi))
  df <- as.data.frame(mat, stringsAsFactors = FALSE)
  nb <- length(body); nr <- length(rand)
  merges <- list()
  for (i in seq_len(nr + length(mi))) for (m in seq_len(M)) if (ns > 1) merges[[length(merges) + 1]] <- list(i = nb + i, j = 2 + (m - 1) * ns + 1:ns)
  stat_lab <- c(B = "<i>B</i>", SE = "<i>SE</i>", OR = "Exp(<i>B</i>)")
  mnames <- vapply(seq_len(M), function(i) if (i == 1) T_("模型一（零模型）") else paste0(T_("模型"), if (identical(cur_lang(), "en")) " " else "", zh_num(i)), "")
  top <- list(list(values = c(T_("變項"), mnames), widths = c(2, rep(ns, M))))
  hasn <- function(x) length(x) > 0
  notes <- c(sprintf(T_("依變項為%s；表中數值為%s%s。"), ylab, if (family == "linear") T_("未標準化係數（<i>B</i>）與標準誤（<i>SE</i>）") else T_("對數勝算係數（<i>B</i>）與標準誤（<i>SE</i>）"),
                     if (show_or) T_("，Exp(<i>B</i>) 為勝算比") else ""),
             sprintf(T_("第一層連續變項採%s%s；第二層連續變項%s。"), T_(HLM_C1_LAB[[c1]]), if (add_gm) T_("，並將各組平均數放入第二層以估計脈絡效果") else "",
                     if (c2 == "grand") T_("採總平均中心化") else T_("未中心化")),
             if (wtd) sprintf(T_("以 WeMix 進行加權估計（第一層權數：%s，第二層權數設為 1），標準誤為穩健標準誤；加權時無法計算 AIC、BIC 與概似比檢定。"), ctx$nm_weight)
             else sprintf(T_("以最大概似法估計%s。"), if (family == "linear") T_("；固定效果的 <i>p</i> 值以 Satterthwaite 法計算自由度") else ""),
             if (family == "logistic") T_("邏輯斯模型的組內變異固定為 π²／3（≈ 3.29），ICC 依此計算。"),
             if (!wtd && M > 1) T_("Δχ² 為與前一個模型比較的概似比檢定。"),
             if (family == "linear") T_("<i>R</i>²₁、<i>R</i>²₂ 為相對於零模型，組內與組間變異減少的比例（Raudenbush & Bryk, 2002）。")
             else T_("<i>R</i>²₂ 為相對於零模型，組間變異減少的比例。"),
             if (hasn(ksl)) T_("納入隨機斜率的模型，組間變異的意義改變，故不計算 <i>R</i>²₂。"),
             if (any(vapply(fits, function(f) isTRUE(f$singular), TRUE))) if (hasn(ksl)) T_("部分模型的隨機效果變異接近 0（奇異擬合），可考慮移除隨機斜率。") else T_("部分模型的組間變異接近 0（奇異擬合），表示各組之間差異很小，未必需要使用多層次模型。"),
             if (hasn(not_const)) sprintf(T_("提醒：%s在同一組內有不同的值，可能不是第二層變項。"), paste(unique(not_const), collapse = T_("、"))),
             if (ng < 20) sprintf(T_("組數只有 %d 組；多層次模型一般建議至少 20～30 組（Maas & Hox, 2005），組數少時第二層的變異數與標準誤估計不穩定，結果宜保守解讀。"), ng),
             star_note(mg))
  # ---- 寫法範例：ICC → 最後一個模型的固定效果 → 解釋變異 ----
  fl <- fits[[M]]
  frs <- Filter(function(rw) rw$k != "(Intercept)" && rw$k %in% names(fl$B), fx_rows)
  sg <- Filter(function(rw) wu_sig(fl$p[[rw$k]]), frs); ns_ <- Filter(function(rw) !wu_sig(fl$p[[rw$k]]), frs)
  bst <- function(rw) sprintf("<i>B</i> = %s, %s%s", fmt(fl$B[[rw$k]], d), wu_p(fl$p[[rw$k]]),
                              if (family == "logistic") sprintf(", <i>OR</i> = %s", fmt(exp(fl$B[[rw$k]]), 2)) else "")
  wu_h <- wu_par(
    sprintf(T_("多層次模型分析結果如{TAB}所示。零模型的組內相關係數（ICC）為 %s，表示%s %s%% 的變異來自%s之間的差異%s。"),
            fmt(icc, d, FALSE), wu_q(ylab), fmt(icc * 100, 1), wu_lab(g, ctx),
            if (isTRUE(icc >= .059)) T_("，屬中度以上的組間差異，適合採用多層次模型（Cohen, 1988）") else T_("，組間差異較小")),
    if (M > 1) sprintf(T_("在最後一個模型中，%s"), if (length(sg)) wu_end(paste(vapply(sg, function(rw) wu_eff(wu_q(rw$lab), wu_q(ylab), fl$B[[rw$k]], bst(rw)), ""), collapse = T_("；"))) else T_("各預測變項皆未達顯著。")) else "",
    if (M > 1 && length(sg) && length(ns_)) wu_eff_rest(wu_some(vapply(ns_, function(rw) wu_q(rw$lab), ""))) else "",
    if (M > 1 && family == "linear") { rw_ <- r2w(fl); rb_ <- if (!length(ksl)) r2b(fl) else NA
      paste0(if (isTRUE(rw_ >= 0)) sprintf(T_("相較於零模型，最後一個模型解釋了 %s%% 的組內變異%s。"), fmt(rw_ * 100, 1),
                                           if (isTRUE(rb_ >= 0)) sprintf(T_("與 %s%% 的組間變異"), fmt(rb_ * 100, 1)) else "") else "",
             if (isTRUE(rb_ < 0)) T_("組間變異並未減少（<i>R</i>²₂ 為負值，常見於組數少或組間變異很小時，不宜解讀為解釋力）。") else "") } else "",
    if (ng < 20) sprintf(T_("由於組數只有 %d 組，多層次模型的估計較不穩定，結果宜保守解讀。"), ng) else "")
  list(apa_table(ttl, df, labels = c(T_("變項"), T_("變項"), rep(stat_lab[stats_cols], M)), top = top,
                 seps = c(nb, nb + nr), merge_v = 1, merges = merges, left = 2, notes = notes,
                 hmerges = list(list(i = 1:2, j = 1:2)), writeup = wu_h))
}
