# 追蹤資料迴歸：混合 OLS、固定效果、隨機效果並排（王鼎銘、詹富堯，2006；彭建文等，2009）
#
# 資料格式：
#   長格式（預設）：每列是一個個體在一個時間點，需要「個體代號」與（選填）「時間」
#   寬格式（o$pan_k = 波數）：每列是一個個體，依變項放 k 個變項（各波），自變項每個也放 k 個（依序：自變項一的各波、自變項二的各波…）
# 估計（與 Stata xtreg 相同）：
#   固定效果：組內轉換；常數 = 總平均（xtreg, fe 的寫法）
#   隨機效果：Swamy–Arora 變異數成分，準組內轉換的 GLS
# 檢定：F 檢定（個體效果皆為 0：固定效果 vs. 混合 OLS）、Breusch–Pagan LM（隨機效果 vs. 混合 OLS）、
#       Hausman（固定效果 vs. 隨機效果）
# o：pan_k（0 = 長格式）、pan_twoway（加入時間固定效果）、pan_se（cluster／classic）

panel_long <- function(r, ctx, o) {
  k <- as.integer(o$pan_k %||% 0); if (is.na(k)) k <- 0
  if (k >= 2) {
    if (length(r$dv) != k) stop(sprintf(T_("寬格式：依變項要依序放入 %d 個變項（每一波一個），目前放了 %d 個。"), k, length(r$dv)))
    if (!length(r$iv) || length(r$iv) %% k != 0) stop(sprintf(T_("寬格式：自變項的個數要是波數（%d）的倍數，依序放入自變項一的各波、自變項二的各波……"), k))
    p <- length(r$iv) / k; n <- nrow(ctx$dat)
    sets <- split(r$iv, rep(seq_len(p), each = k))
    xl <- vapply(sets, function(s) { lb <- vapply(s, lab, "", ctx = ctx); pf <- trimws(sub("[_（(：:－-]+$", "", common_prefix(lb))); if (nchar(pf) >= 2) pf else lb[1] }, "")
    yl <- { lb <- vapply(r$dv, lab, "", ctx = ctx); pf <- trimws(sub("[_（(：:－-]+$", "", common_prefix(lb))); if (nchar(pf) >= 2) pf else lb[1] }
    y <- unlist(lapply(r$dv, function(v) suppressWarnings(as.numeric(ctx$dat[[v]]))))
    X <- vapply(sets, function(s) unlist(lapply(s, function(v) suppressWarnings(as.numeric(ctx$dat[[v]])))), numeric(n * k))
    if (!is.matrix(X)) X <- matrix(X, ncol = p)
    colnames(X) <- xl
    list(y = y, X = X, unit = rep(seq_len(n), k), time = rep(seq_len(k), each = n),
         tlab = sprintf(T_("第%d波"), seq_len(k)), ylab = yl, w = if (is.null(ctx$w)) NULL else rep(ctx$w, k), wide = TRUE)
  } else {
    if (length(r$dv) != 1) stop(T_("長格式只能放一個依變項；寬格式請在選項中設定波數。"))
    if (!length(r$unit)) stop(T_("請放入個體代號（例如受訪者編號、縣市）。"))
    X <- psm_design(r$iv, ctx)
    tm <- if (length(r$time)) ctx$dat[[r$time]] else NULL
    tl <- if (!is.null(tm)) time_levels(tm) else NULL
    list(y = suppressWarnings(as.numeric(ctx$dat[[r$dv]])), X = X, unit = ctx$dat[[r$unit]],
         time = if (!is.null(tm)) match(as.character(tm), as.character(tl)) else NULL,
         tlab = if (!is.null(tm)) level_label(tl, r$time, tm, ctx$meta) else NULL, ylab = lab(r$dv, ctx), w = ctx$w, wide = FALSE)
  }
}

panel_fit <- function(y, X, unit, TD, w = NULL, cluster = TRUE) {
  N <- length(y); K <- ncol(X); Xa <- cbind(X, TD); nT <- ncol(TD %||% matrix(nrow = N, ncol = 0))
  ui <- match(unit, unique(unit)); n <- max(ui); Ti <- tabulate(ui, n)
  colnames(Xa) <- c(paste0("x", seq_len(K)), if (nT) paste0("t", seq_len(nT)))
  vc <- function(fit, adj = 1) if (cluster) sandwich::vcovCL(fit, cluster = ui, type = "HC1") else stats::vcov(fit) * adj
  # 混合 OLS
  d0 <- data.frame(y = y, Xa)
  f0 <- stats::lm(y ~ ., data = d0, weights = w)
  V0 <- vc(f0)
  # 固定效果：y_it − ȳ_i + ȳ 對 X_it − X̄_i + X̄ 迴歸（xtreg, fe）
  Z <- cbind(y = y, Xa)
  gm <- if (is.null(w)) colMeans(Z) else colSums(Z * w) / sum(w)
  Zd <- demean_by(Z, ui, w)
  # 不隨時間改變的變項：組內轉換後應全為 0，去掉浮點誤差，讓它被判定為共線（被固定效果吸收）
  tiny <- colSums(Zd^2) <= 1e-10 * pmax(colSums(sweep(Z, 2, gm)^2), 1e-300)
  Zd[, tiny] <- 0
  Zd <- sweep(Zd, 2, gm, "+")
  d1 <- as.data.frame(Zd)
  f1 <- stats::lm(y ~ ., data = d1, weights = w)
  kf <- sum(!is.na(stats::coef(f1))) - 1
  dfe <- N - n - kf
  V1 <- vc(f1, stats::df.residual(f1) / dfe)
  ssr_fe <- sum((w %||% 1) * stats::residuals(f1)^2)
  sig_e2 <- ssr_fe / dfe
  r2w <- { yd <- Zd[, 1] - gm[1]; 1 - ssr_fe / sum((w %||% 1) * yd^2) }
  # 隨機效果（Swamy–Arora）
  mb <- rowsum(Z, ui) / Ti
  fb <- stats::lm(y ~ ., data = as.data.frame(mb))
  kb <- sum(!is.na(stats::coef(fb)))
  Tbar <- n / sum(1 / Ti)
  sig_u2 <- max(0, sum(stats::residuals(fb)^2) / (n - kb) - sig_e2 / Tbar)
  th <- 1 - sqrt(sig_e2 / (Ti * sig_u2 + sig_e2))
  thi <- th[ui]
  Zs <- Z - thi * mb[ui, , drop = FALSE]
  d2 <- data.frame(Zs, .c = 1 - thi); names(d2)[1] <- "y"
  f2 <- stats::lm(y ~ . - 1, data = d2, weights = w)
  V2 <- vc(f2)
  xb2 <- as.vector(cbind(Xa, 1) %*% stats::coef(f2)[c(colnames(Xa), ".c")])
  r2o <- suppressWarnings(stats::cor(y, xb2)^2)
  # 檢定
  # F 檢定的受限模型：與固定效果模型相同的自變項（被吸收的不隨時間改變變項不放；同 Stata）
  keep <- intersect(names(stats::coef(f1))[!is.na(stats::coef(f1))], colnames(Xa))
  f0r <- stats::lm(y ~ ., data = d0[, c("y", keep), drop = FALSE], weights = w)
  ssr_p <- sum((w %||% 1) * stats::residuals(f0r)^2)
  Fu <- ((ssr_p - ssr_fe) / (n - 1)) / (ssr_fe / dfe)
  e0 <- stats::residuals(f0); se_i <- rowsum(e0, ui)
  LM <- (N^2 / (2 * (sum(Ti^2) - N))) * (sum(se_i^2) / sum(e0^2) - 1)^2
  com <- intersect(names(stats::coef(f1))[!is.na(stats::coef(f1))], colnames(Xa))
  b1 <- stats::coef(f1)[com]; b2 <- stats::coef(f2)[com]
  Vd <- stats::vcov(f1)[com, com, drop = FALSE] * (stats::df.residual(f1) / dfe) - stats::vcov(f2)[com, com, drop = FALSE]
  ev <- eigen(Vd, symmetric = TRUE); pos <- ev$values > 1e-10 * max(abs(ev$values))
  H <- if (any(pos)) { dd <- b1 - b2; q <- crossprod(ev$vectors[, pos, drop = FALSE], dd); sum(q^2 / ev$values[pos]) } else NA
  dfH <- sum(pos)
  list(fits = list(f0, f1, f2), V = list(V0, V1, V2), n = n, N = N, Ti = Ti, K = K, nT = nT,
       r2 = c(summary(f0)$r.squared, r2w, r2o), sig = c(e = sqrt(sig_e2), u = sqrt(sig_u2)),
       Fu = c(F = Fu, df1 = n - 1, df2 = dfe, p = stats::pf(Fu, n - 1, dfe, lower.tail = FALSE)),
       LM = c(LM = LM, p = stats::pchisq(LM, 1, lower.tail = FALSE)),
       H = c(H = H, df = dfH, p = if (is.na(H)) NA else stats::pchisq(H, dfH, lower.tail = FALSE)),
       dfe = c(stats::df.residual(f0), dfe, stats::df.residual(f2)), theta = th)
}

panel_tables <- function(r, ctx, o) {
  if (!length(r$dv) || !length(r$iv)) return(list())
  d <- ctx$opts$d; mg <- ctx$opts$marginal
  pl <- tryCatch(panel_long(r, ctx, o), error = function(e) e)
  if (inherits(pl, "error")) return(msg_table(T_("追蹤資料迴歸分析"), conditionMessage(pl)))
  ok <- !is.na(pl$y) & stats::complete.cases(pl$X) & !is.na(pl$unit) & (if (is.null(pl$time)) TRUE else !is.na(pl$time)) &
    (if (is.null(pl$w)) TRUE else !is.na(pl$w))
  y <- pl$y[ok]; X <- pl$X[ok, , drop = FALSE]; unit <- pl$unit[ok]; w <- if (is.null(pl$w)) NULL else pl$w[ok]
  tw <- !isFALSE(o$pan_twoway) && !is.null(pl$time) && length(unique(pl$time[ok])) >= 2
  TD <- if (tw) { tt <- factor(pl$time[ok]); stats::model.matrix(~ tt)[, -1, drop = FALSE] } else NULL
  if (length(unique(unit)) < 3) return(msg_table(T_("追蹤資料迴歸分析"), T_("有效的個體少於 3 個，無法估計。")))
  if (max(table(unit)) < 2) return(msg_table(T_("追蹤資料迴歸分析"), T_("每個個體都只有一筆觀察值，不是追蹤資料；請確認個體代號，或在選項中設定寬格式的波數。")))
  cl <- !identical(o$pan_se, "classic")
  pf <- tryCatch(panel_fit(y, X, unit, TD, w, cl), error = function(e) e)
  if (inherits(pf, "error")) return(msg_table(T_("追蹤資料迴歸分析"), sprintf(T_("無法估計：%s"), conditionMessage(pf))))
  cell <- function(j, nm) {
    b <- stats::coef(pf$fits[[j]])[nm]; V <- pf$V[[j]]
    if (is.na(b) || !nm %in% rownames(V)) return(if (j == 2) T_("（被吸收）") else "—")
    se <- sqrt(V[nm, nm]); tv <- b / se
    p <- if (j == 3) 2 * stats::pnorm(-abs(tv)) else 2 * stats::pt(-abs(tv), if (cl) pf$n - 1 else pf$dfe[j])
    sprintf("%s%s\n(%s)", fmt(b, d), stars(p, mg), fmt(se, d))
  }
  K <- ncol(X); xn <- paste0("x", seq_len(K))
  rows <- lapply(seq_len(K), function(k) c(colnames(X)[k], vapply(1:3, function(j) cell(j, xn[k]), "")))
  cons <- c(T_("常數"), cell(1, "(Intercept)"), cell(2, "(Intercept)"), cell(3, ".c"))
  wald <- function(j) {
    nm <- intersect(c(xn, if (pf$nT) paste0("t", seq_len(pf$nT))), names(stats::coef(pf$fits[[j]]))[!is.na(stats::coef(pf$fits[[j]]))])
    b <- stats::coef(pf$fits[[j]])[nm]; V <- pf$V[[j]][nm, nm, drop = FALSE]
    W <- tryCatch(drop(t(b) %*% solve(V, b)), error = function(e) NA); q <- length(nm)
    if (j == 3) sprintf("χ²(%d) = %s%s", q, fmt(W, 2), stars(stats::pchisq(W, q, lower.tail = FALSE), mg))
    else { df2 <- if (cl) pf$n - 1 else pf$dfe[j]; sprintf("<i>F</i>(%d, %d) = %s%s", q, df2, fmt(W / q, 2), stars(stats::pf(W / q, q, df2, lower.tail = FALSE), mg)) }
  }
  bot <- list(
    c(T_("時間固定效果"), rep(if (tw) T_("是") else T_("否"), 3)),
    c(T_("觀察值數"), rep(format(pf$N, big.mark = ","), 3)),
    c(T_("個體數"), rep(format(pf$n, big.mark = ","), 3)),
    c(T_("<i>R</i>²"), fmt(pf$r2[1], d, FALSE), sprintf(T_("%s（組內）"), fmt(pf$r2[2], d, FALSE)), sprintf(T_("%s（整體）"), fmt(pf$r2[3], d, FALSE))),
    c(T_("整體檢定"), wald(1), wald(2), wald(3)))
  tests <- list(
    c(T_("F 檢定（個體效果皆為 0）"), sprintf(T_("<i>F</i>(%d, %d) = %s，%s"), pf$Fu[["df1"]], pf$Fu[["df2"]], fmt(pf$Fu[["F"]], 2), p_txt(pf$Fu[["p"]])), "", ""),
    c(T_("Breusch–Pagan LM 檢定"), sprintf(T_("χ²(1) = %s，%s"), fmt(pf$LM[["LM"]], 2), p_txt(pf$LM[["p"]])), "", ""),
    c(T_("Hausman 檢定"), if (is.na(pf$H[["H"]])) "—" else sprintf(T_("χ²(%d) = %s，%s"), pf$H[["df"]], fmt(pf$H[["H"]], 2), p_txt(pf$H[["p"]])), "", ""))
  df <- as.data.frame(do.call(rbind, c(rows, list(cons), bot, tests)), stringsAsFactors = FALSE)
  nr <- nrow(df)
  sugg <- if (isTRUE(pf$H[["p"]] < .05)) T_("Hausman 檢定顯著，個體效果與自變項相關，應採固定效果模型。")
          else if (isTRUE(pf$LM[["p"]] < .05)) T_("Hausman 檢定不顯著而 LM 檢定顯著，可採效率較高的隨機效果模型。")
          else if (isTRUE(pf$Fu[["p"]] < .05)) T_("F 檢定顯著，個體之間有差異，混合 OLS 不適用。")
          else T_("F 與 LM 檢定皆不顯著，個體之間沒有明顯差異，混合 OLS 即可。")
  se_txt <- if (cl) T_("括號內為以個體為叢集的穩健標準誤。") else T_("括號內為標準誤。")
  # 寫法範例：三個檢定 → 採用的模型 → 該模型中顯著的自變項
  jm <- if (isTRUE(pf$H[["p"]] < .05)) 2 else if (isTRUE(pf$LM[["p"]] < .05)) 3 else if (isTRUE(pf$Fu[["p"]] < .05)) 2 else 1
  mname <- c(T_("混合 OLS"), T_("固定效果模型"), T_("隨機效果模型"))[jm]
  coefs <- lapply(seq_len(K), function(k) {
    b <- stats::coef(pf$fits[[jm]])[xn[k]]; V <- pf$V[[jm]]
    if (is.na(b) || !xn[k] %in% rownames(V)) return(NULL)
    se <- sqrt(V[xn[k], xn[k]]); tv <- b / se
    list(lab = colnames(X)[k], b = b, p = if (jm == 3) 2 * stats::pnorm(-abs(tv)) else 2 * stats::pt(-abs(tv), if (cl) pf$n - 1 else pf$dfe[jm]))
  })
  coefs <- Filter(Negate(is.null), coefs)
  sgc <- Filter(function(z) wu_sig(z$p), coefs); nsc <- Filter(function(z) !wu_sig(z$p), coefs)
  wu_pn <- wu_par(
    sprintf(T_("追蹤資料迴歸分析結果如{TAB}所示（%d 個個體、%s 筆觀察值）。F 檢定%s（<i>F</i>(%d, %d) = %s, %s），Breusch–Pagan LM 檢定%s（χ²(1) = %s, %s），Hausman 檢定%s%s。"),
            pf$n, format(pf$N, big.mark = ","), if (wu_sig(pf$Fu[["p"]])) T_("達顯著") else T_("未達顯著"), as.integer(pf$Fu[["df1"]]), as.integer(pf$Fu[["df2"]]),
            fmt(pf$Fu[["F"]], 2), wu_p(pf$Fu[["p"]]), if (wu_sig(pf$LM[["p"]])) T_("達顯著") else T_("未達顯著"), fmt(pf$LM[["LM"]], 2), wu_p(pf$LM[["p"]]),
            if (wu_sig(pf$H[["p"]])) T_("達顯著") else T_("未達顯著"),
            if (is.na(pf$H[["H"]])) "" else sprintf(T_("（χ²(%d) = %s, %s）"), as.integer(pf$H[["df"]]), fmt(pf$H[["H"]], 2), wu_p(pf$H[["p"]]))),
    sprintf(T_("因此以%s的結果進行解釋。"), mname),
    if (length(sgc)) wu_end(paste(vapply(sgc, function(z) wu_eff(wu_q(z$lab), wu_q(pl$ylab), z$b, sprintf("<i>B</i> = %s, %s", fmt(z$b, d), wu_p(z$p))), ""), collapse = T_("；"))) else wu_eff_none(""),
    if (length(sgc) && length(nsc)) wu_eff_rest(wu_and(vapply(nsc, function(z) wu_q(z$lab), ""))) else "",
    if (jm == 2) T_("由於固定效果模型控制了不隨時間改變的個體特性，上述係數可解讀為同一個體在自變項改變時，依變項的平均變化。") else "")
  out <- list(apa_table(sprintf(T_("%s的追蹤資料迴歸分析"), pl$ylab), df,
    labels = c(T_("變項"), T_("混合 OLS"), T_("固定效果"), T_("隨機效果")),
    seps = c(K + 1, K + 1 + length(bot)),
    merges = lapply(nr - 2:0, function(i) list(i = i, j = 2:4)),
    notes = c(se_txt,
              T_("固定效果模型以組內轉換消除不隨時間改變的個體特性（不隨時間改變的變項因此被吸收），常數為總平均（同 Stata xtreg, fe）；隨機效果模型以 Swamy–Arora 法估計變異數成分，係數以 <i>z</i> 檢定。"),
              sprintf(T_("隨機效果模型的變異數成分：σ<sub>u</sub> = %s，σ<sub>e</sub> = %s，ρ = %s（個體效果占誤差變異的比例）。"),
                      fmt(pf$sig[["u"]], d), fmt(pf$sig[["e"]], d), fmt(pf$sig[["u"]]^2 / (pf$sig[["u"]]^2 + pf$sig[["e"]]^2), d, FALSE)),
              T_("F 檢定比較固定效果與混合 OLS；Breusch–Pagan LM 檢定比較隨機效果與混合 OLS；Hausman 檢定比較固定效果與隨機效果（以一般標準誤計算），顯著表示應採固定效果。"),
              sugg,
              if (pl$wide) T_("寬格式資料已轉成長格式（每位受訪者 × 每一波一列）分析。"),
              if (tw) T_("模型加入各期時間虛擬變項（雙向固定效果）。"),
              weight_note(ctx), star_note(mg)), writeup = wu_pn))
  out
}
