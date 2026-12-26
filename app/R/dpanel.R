# 動態追蹤資料模型：差分 GMM（Arellano & Bond, 1991）與系統 GMM（Blundell & Bond, 1998）
#   一階／二階段估計、Windmeijer（2005）有限樣本校正、AR(1)／AR(2)、Hansen 與 Sargan 檢定、工具變項收合（Roodman, 2009）
#   轉換方式為一階差分；時間虛擬變項只放在水準式（系統）或差分式（差分）的一般工具變項
# r：dv（1 個）、iv（嚴格外生）、endo（內生的自變項，用落後兩期以上的值當工具變項）、unit、time
# o：dp_model（sys／diff）、dp_step（2／1）、dp_lags（工具變項最多往前幾期，0 = 全部）、dp_collapse、dp_ylag（依變項落後期數 1–2）、pan_twoway

# 個體 × 時間的長資料 → 估計。y、X、W（內生）為 N×T 矩陣（或矩陣的 list）
dp_fit <- function(Y, X = list(), W = list(), p = 1, sys = TRUE, twostep = TRUE, maxlag = 0, collapse = TRUE, tw = TRUE) {
  n <- nrow(Y); K <- ncol(Y); D <- function(M) cbind(NA, M[, -1, drop = FALSE] - M[, -K, drop = FALSE]); L <- function(M, k) if (k == 0) M else cbind(matrix(NA_real_, n, k), M[, seq_len(K - k), drop = FALSE])
  ly <- lapply(seq_len(p), function(k) L(Y, k)); names(ly) <- paste0("L", seq_len(p), ".y"); R <- c(ly, W, X)
  at <- function(M, idx) M[idx]
  okv <- !is.na(Y) & Reduce(`&`, lapply(R, function(M) !is.na(M))); okd <- !is.na(D(Y)) & Reduce(`&`, lapply(R, function(M) !is.na(D(M))))
  if (!any(okd)) stop(T_("沒有任何個體有足夠的連續期數（至少需要連續三期）。"))
  if (sys) okv <- okv & rowSums(okd) > 0   # 只用差分式也有觀察值的個體
  id <- which(okd, arr.ind = TRUE); id <- id[order(id[, 1], id[, 2]), , drop = FALSE]; il <- if (sys) { z <- which(okv, arr.ind = TRUE); z[order(z[, 1], z[, 2]), , drop = FALSE] } else id[0, , drop = FALSE]
  nd <- nrow(id); nl <- nrow(il); z0 <- function(M) { M[is.na(M)] <- 0; M }
  reg <- vapply(R, function(M) c(D(M)[id], M[il]), numeric(nd + nl)); reg <- matrix(reg, nd + nl, dimnames = list(NULL, names(R))); y <- c(D(Y)[id], Y[il])
  tt <- sort(unique(c(id[, 2], il[, 2]))); TD <- NULL
  if (tw && length(tt) > 1) { TD <- vapply(tt[-1], function(t) c((id[, 2] == t) - (id[, 2] - 1 == t), as.numeric(il[, 2] == t)), numeric(nd + nl)); TD <- matrix(TD, nd + nl); colnames(TD) <- paste0("t", tt[-1]) }
  cons <- if (sys) c(rep(0, nd), rep(1, nl)) else if (!tw) NULL else NULL
  # GMM 型工具變項
  Z <- list(); add <- function(m, nm) if (any(m != 0)) Z[[nm]] <<- m
  gm <- function(M, from, nm) {
    top <- if (maxlag > 0) min(K - 1, from + maxlag - 1) else K - 1
    if (from <= top) for (k in from:top) { v <- z0(L(M, k))[id]; if (collapse) add(c(v, rep(0, nl)), paste0(nm, ".L", k)) else for (t in sort(unique(id[, 2]))) add(c(v * (id[, 2] == t), rep(0, nl)), paste0(nm, ".L", k, ".", t)) }
    if (sys) { v <- z0(L(D(M), from - 1))[il]; if (collapse) add(c(rep(0, nd), v), paste0(nm, ".D")) else for (t in sort(unique(il[, 2]))) add(c(rep(0, nd), v * (il[, 2] == t)), paste0(nm, ".D.", t)) }
  }
  gm(Y, 2, "y"); for (k in seq_along(W)) gm(W[[k]], 2, names(W)[k])
  # 嚴格外生：差分式與水準式都用自己的差分當工具變項，允許自變項與個體效果相關
  # （若水準式直接放水準值，自變項與個體效果相關時係數會偏誤，而且 Hansen 檢定看不出來）；不隨時間改變的變項只能放水準值
  XI <- list(); fixv <- character()
  for (k in names(X)) { M <- X[[k]]; if (nd) XI[[paste0(k, ".d")]] <- c(D(M)[id], rep(0, nl)); if (sys) { v <- z0(D(M))[il]; if (all(v == 0)) { v <- M[il]; fixv <- c(fixv, k) }; XI[[paste0(k, ".l")]] <- c(rep(0, nd), v) } }
  IV <- cbind(do.call(cbind, XI), TD, if (sys) c(rep(0, nd), rep(1, nl)))
  XX <- cbind(reg, TD, `(cons)` = cons); ZZ <- cbind(do.call(cbind, Z), IV); ngm <- length(Z)
  kq <- function(M) { q <- qr(M, tol = 1e-8); sort(q$pivot[seq_len(q$rank)]) }; sc <- sqrt(colSums(ZZ^2)); ZZ <- ZZ[, sc > 0, drop = FALSE]; ZZ <- sweep(ZZ, 2, sqrt(colMeans(ZZ^2)), "/"); ZZ <- ZZ[, kq(ZZ), drop = FALSE]
  sx <- sqrt(colMeans(XX^2)); kx <- which(sx > 0); kx <- kx[kq(sweep(XX[, kx, drop = FALSE], 2, sx[kx], "/"))]; XX <- XX[, kx, drop = FALSE]; sx <- sx[kx]; Xs <- sweep(XX, 2, sx, "/")
  if (ncol(ZZ) < ncol(Xs)) stop(T_("工具變項比要估計的係數少，模型無法識別；請增加工具變項的期數或減少自變項。"))
  g <- c(id[, 1], il[, 1]); gu <- match(g, sort(unique(g))); n_i <- max(gu)
  # 第一階段權重：差分式的誤差共變數（對角 2、相鄰 -1），水準式為 1，兩者之間 0（同 xtabond2 的 h(2)）
  HZ <- ZZ; HZ[seq_len(nd), ] <- 2 * ZZ[seq_len(nd), ]; key <- id[, 1] * (K + 2) + id[, 2]; pv <- match(key - 1, key); nxk <- match(key + 1, key); a <- which(!is.na(pv)); HZ[a, ] <- HZ[a, ] - ZZ[pv[a], ]; a <- which(!is.na(nxk)); HZ[a, ] <- HZ[a, ] - ZZ[nxk[a], ]
  inv <- function(M) tryCatch(chol2inv(chol(M)), error = function(e) MASS::ginv(M)); XZ <- crossprod(Xs, ZZ); Zy <- crossprod(ZZ, y)
  W1 <- inv(crossprod(ZZ, HZ)); M1 <- inv(XZ %*% W1 %*% t(XZ)); b1 <- drop(M1 %*% XZ %*% W1 %*% Zy); e1 <- drop(y - Xs %*% b1); G1 <- rowsum(ZZ * e1, gu); S1 <- crossprod(G1)
  V1r <- M1 %*% XZ %*% W1 %*% S1 %*% W1 %*% t(XZ) %*% M1; N_ <- nd + nl; kk <- ncol(Xs)
  s2 <- sum(e1[seq_len(nd)]^2) / (nd - kk) / 2; sarg <- drop(t(crossprod(ZZ, e1)) %*% W1 %*% crossprod(ZZ, e1)) / s2
  rkS <- qr(S1, tol = 1e-10)$rank; W2 <- if (rkS < ncol(S1)) MASS::ginv(S1) else inv(S1); M2 <- inv(XZ %*% W2 %*% t(XZ)); b2 <- drop(M2 %*% XZ %*% W2 %*% Zy); e2 <- drop(y - Xs %*% b2)
  hans <- drop(t(crossprod(ZZ, e2)) %*% W2 %*% crossprod(ZZ, e2))
  if (twostep) {   # Windmeijer 校正
    ze <- W2 %*% crossprod(ZZ, e2); Dm <- vapply(seq_len(kk), function(j) { Gx <- rowsum(ZZ * Xs[, j], gu); dS <- -(crossprod(Gx, G1) + crossprod(G1, Gx)); drop(-M2 %*% XZ %*% W2 %*% dS %*% ze) }, numeric(kk)); Dm <- matrix(Dm, kk)
    V <- M2 + Dm %*% M2 + M2 %*% t(Dm) + Dm %*% V1r %*% t(Dm); b <- b2; e <- e2; Mb <- M2; WW <- W2
  } else { V <- V1r; b <- b1; e <- e1; Mb <- M1; WW <- W1 }
  # Arellano–Bond 序列相關檢定（以差分式的殘差計算）
  ed <- e[seq_len(nd)]; gd <- gu[seq_len(nd)]
  ar <- lapply(1:2, function(m) { j <- match(key - m, key); w <- ifelse(is.na(j), 0, ed[j]); if (!any(w != 0)) return(c(NA, NA)); wv <- as.vector(rowsum(w * ed, gd)); num <- sum(w * ed)
    wX <- colSums(w * Xs[seq_len(nd), , drop = FALSE]); Gi <- rowsum(ZZ * e, gu); sm <- as.vector(rowsum(c(w * ed, rep(0, nl)), gu)); zs <- crossprod(Gi, sm)
    v <- sum(wv^2) - 2 * drop(wX %*% Mb %*% XZ %*% WW %*% zs) + drop(wX %*% V %*% wX); z <- num / sqrt(v); c(z, 2 * stats::pnorm(-abs(z))) })
  df <- ncol(ZZ) - kk; un <- 1 / sx; nm <- colnames(Xs); names(b) <- nm; V <- V * outer(un, un); dimnames(V) <- list(nm, nm)
  Ti <- tabulate(if (sys) gu[nd + seq_len(nl)] else gd, n_i); jx <- setdiff(nm, c("(cons)", colnames(TD))); bb <- b * un
  wald <- drop(t(bb[jx]) %*% solve(V[jx, jx], bb[jx]))
  list(b = bb, V = V, fixv = fixv, n = n_i, N = if (sys) nl else nd, nz = ncol(ZZ), df = df, hansen = hans, p_hansen = if (df > 0) stats::pchisq(hans, df, lower.tail = FALSE) else NA, sargan = sarg, p_sargan = if (df > 0) stats::pchisq(sarg, df, lower.tail = FALSE) else NA,
       ar1 = ar[[1]], ar2 = ar[[2]], wald = wald, wdf = length(jx), Ti = range(Ti[Ti > 0]))
}

dpanel_tables <- function(r, ctx, o) {
  ttl <- T_("動態追蹤資料模型（GMM）"); d <- ctx$opts$d; mg <- ctx$opts$marginal; if (!length(r$dv)) return(list())
  P <- tryCatch(pn_data(r, ctx, o, c("dv", "iv", "endo")), error = function(e) e); if (inherits(P, "error")) return(msg_table(ttl, conditionMessage(P)))
  if (length(P$cols$dv) != 1) return(msg_table(ttl, T_("依變項只能放一個變項（寬格式時放這個變項的所有波次）。")))
  cat <- vapply(c(r$iv, r$endo), function(v) { t <- get_type(v, ctx); !identical(t, "cont") && length(stats::na.omit(unique(ctx$dat[[v]]))) > 2 }, NA); if (any(cat)) return(msg_table(ttl, sprintf(T_("%s有兩個以上的類別；請先轉成 0／1 變項，或改設為連續變項。"), paste(vapply(c(r$iv, r$endo)[cat], lab, "", ctx = ctx), collapse = T_("、")))))
  gap <- diff(P$tnum); u <- min(gap); if (any(abs(gap / u - round(gap / u)) > 1e-6)) return(msg_table(ttl, T_("各波的間隔不一致，落後期無法對齊，不適合動態追蹤資料模型。")))
  # 中間缺的年度補成空的一欄，讓「落後一期」真的是一個時間單位
  pos <- round((P$tnum - P$tnum[1]) / u) + 1; K <- max(pos); if (K > 60) return(msg_table(ttl, T_("時間點過多，請先篩選年度。"))); mat <- function(nm) { M <- matrix(NA_real_, P$n, K); M[, pos] <- pn_mat(P, nm); M }
  if (P$K < 3) return(msg_table(ttl, T_("動態追蹤資料模型至少需要三波資料。")))
  Y <- mat(P$cols$dv); X <- lapply(P$cols$iv, mat); names(X) <- P$cols$iv; W <- lapply(P$cols$endo, mat); names(W) <- P$cols$endo; yl <- P$lab[[P$cols$dv]]
  p <- min(max(as.integer(o$dp_ylag %||% 1), 1), 2); ml <- as.integer(o$dp_lags %||% 0); two <- !identical(as.character(o$dp_step %||% "2"), "1"); sys <- !identical(o$dp_model, "diff"); col <- !isFALSE(o$dp_collapse); tw <- !isFALSE(o$pan_twoway)
  run <- function(s) tryCatch(dp_fit(Y, X, W, p, s, two, ml, col, tw), error = function(e) e); f <- list(run(FALSE), run(TRUE)); ok <- !vapply(f, inherits, NA, "error")
  jm <- if (sys) 2 else 1; if (!ok[jm]) return(msg_table(ttl, sprintf(T_("無法估計：%s"), conditionMessage(f[[jm]]))))
  # 對照：混合 OLS 會高估、固定效果會低估落後依變項的係數（Bond, 2002）
  bd <- tryCatch({ Lm <- function(M, k) cbind(matrix(NA_real_, nrow(M), k), M[, seq_len(K - k), drop = FALSE]); R <- c(lapply(seq_len(p), function(k) as.vector(Lm(Y, k))), lapply(W, as.vector), lapply(X, as.vector)); Q <- do.call(cbind, R); tv <- as.vector(col(Y)); iv <- as.vector(row(Y)); k <- !is.na(as.vector(Y)) & stats::complete.cases(Q)
    if (tw && length(unique(tv[k])) > 1) { TT <- outer(tv[k], sort(unique(tv[k]))[-1], "==") * 1 } else TT <- NULL; q <- cbind(Q[k, , drop = FALSE], TT); yy <- as.vector(Y)[k]; fe <- demean_by(cbind(yy, q), match(iv[k], unique(iv[k]))); c(ols = stats::lm.fit(cbind(1, q), yy)$coefficients[[2]], fe = stats::lm.fit(fe[, -1, drop = FALSE], fe[, 1])$coefficients[[1]]) }, error = function(e) NULL)
  keys <- c(paste0("L", seq_len(p), ".y"), names(W), names(X)); lbs <- c(vapply(seq_len(p), function(k) sprintf(T_("%s（前 %d 期）"), yl, k), ""), if (length(W)) paste0(P$lab[names(W)], "ᵃ"), unname(P$lab[names(X)]))
  g1 <- function(z, k) { if (inherits(z, "error") || !k %in% names(z$b)) return(NULL); s <- sqrt(z$V[k, k]); b <- z$b[[k]]; list(b = b, s = s, p = 2 * stats::pnorm(-abs(b / s))) }
  cell <- function(z, k) { q <- g1(z, k); if (is.null(q)) c("—", "", "") else c(paste0(fmt(q$b, d), stars(q$p, mg)), fmt(q$s, d), fmt(q$b / q$s, d)) }
  rows <- lapply(seq_along(keys), function(i) c(lbs[i], cell(f[[1]], keys[i]), cell(f[[2]], keys[i]))); sh <- function(fn) unlist(lapply(f, function(z) if (inherits(z, "error")) c("", "", "") else c(fn(z), "", "")))
  big <- function(x) format(x, big.mark = ","); tst <- function(s, df, p) if (is.na(p)) "—" else sprintf("%s (%d), %s", fmt(s, 2), df, p_txt(p)); az <- function(a) if (is.na(a[1])) "—" else sprintf("<i>z</i> = %s, %s", fmt(a[1], 2), p_txt(a[2]))
  bot <- list(c(T_("時間固定效果"), sh(function(z) if (tw) T_("是") else T_("否"))), c(T_("觀察值數"), sh(function(z) big(z$N))), c(T_("個體數"), sh(function(z) big(z$n))), c(T_("工具變項數"), sh(function(z) z$nz)), c("AR(1)", sh(function(z) az(z$ar1))), c("AR(2)", sh(function(z) az(z$ar2))),
    c(T_("Hansen 檢定 χ²（<i>df</i>）"), sh(function(z) tst(z$hansen, z$df, z$p_hansen))), c(T_("Sargan 檢定 χ²（<i>df</i>）"), sh(function(z) tst(z$sargan, z$df, z$p_sargan))), c(T_("Wald χ²（<i>df</i>）"), sh(function(z) sprintf("%s (%d)", fmt(z$wald, 2), z$wdf))))
  df <- as.data.frame(do.call(rbind, c(rows, bot)), stringsAsFactors = FALSE); nk <- length(keys); mr <- unlist(lapply(nk + seq_along(bot), function(i) list(list(i = i, j = 2:4), list(i = i, j = 5:7))), recursive = FALSE)
  z <- f[[jm]]; mn <- if (sys) T_("系統 GMM") else T_("差分 GMM"); ar2 <- z$ar2[2]; hp <- z$p_hansen; rho <- g1(z, "L1.y")
  inb <- if (!is.null(bd) && p == 1 && !is.null(rho)) rho$b >= min(bd) - 1e-9 && rho$b <= max(bd) + 1e-9 else NA
  warn <- c(if (wu_sig(ar2)) T_("<b>注意：</b>AR(2) 顯著，表示差分後的誤差有二階序列相關，落後兩期的工具變項不成立；可把依變項的落後期數改為 2 後再估計。"), if (is.na(ar2)) T_("期數不足，無法計算 AR(2)（至少需要連續五期）。"), if (wu_sig(hp)) T_("<b>注意：</b>Hansen 檢定顯著，表示工具變項可能不成立，這個模型的結果不宜採用。"),
    if (z$nz >= z$n) T_("<b>注意：</b>工具變項數不少於個體數，Hansen 檢定會失去效力；請勾選「收合工具變項」或限制期數。"), if (isTRUE(hp > .99)) T_("Hansen 檢定的 <i>p</i> 接近 1，常是工具變項過多的徵兆，不能當作模型正確的證據。"), if (isTRUE(z$df == 0)) T_("工具變項數等於係數數目（恰好識別），無法檢定工具變項的有效性。"), if (isTRUE(abs(rho$b) >= 1)) T_("<b>注意：</b>前一期依變項的係數絕對值大於或等於 1，數列可能不穩定，結果不宜採用。"))
  nt <- c(if (two) T_("採二階段估計，標準誤經 Windmeijer（2005）有限樣本校正。") else T_("採一階段估計，標準誤為穩健標準誤（以個體為叢集）。"), sprintf(T_("工具變項：依變項%s落後兩期以上的值%s%s。"), if (length(W)) T_("與內生自變項") else "", if (ml > 0) sprintf(T_("（最多 %d 期）"), ml) else "", if (col) T_("，並收合以減少數目（Roodman, 2009）") else ""),
    if (length(W)) T_("ᵃ 視為內生變項；其餘自變項視為嚴格外生。") else T_("自變項視為嚴格外生。"), if (length(z$fixv)) sprintf(T_("%s不隨時間改變，其係數假設與個體效果無關。"), paste(P$lab[z$fixv], collapse = T_("、"))), T_("系統 GMM 另外假設各變項的差分與個體效果無關。係數為依變項前一期相同時的短期效果。"), T_("判讀：AR(1) 通常顯著，AR(2) 應不顯著；Hansen 檢定應不顯著。Sargan 檢定在誤差變異不齊時不可靠，僅供參考。"),
    if (!is.null(bd)) sprintf(T_("對照：前一期依變項的係數，混合 OLS（通常高估）為 %s，固定效果（通常低估）為 %s；合理的 GMM 估計值應大致落在兩者之間。"), fmt(bd[["ols"]], d), fmt(bd[["fe"]], d)), warn, if (!all(ok)) sprintf(T_("%s 無法估計：%s"), c(T_("差分 GMM"), T_("系統 GMM"))[!ok], conditionMessage(f[!ok][[1]])), pn_nowt(ctx), star_note(mg))
  eff <- lapply(seq_along(keys)[-seq_len(p)], function(i) { q <- g1(z, keys[i]); if (!is.null(q)) c(q, lab = sub("ᵃ$", "", lbs[i])) }); eff <- Filter(Negate(is.null), eff); sg <- Filter(function(q) wu_sig(q$p), eff); ns <- Filter(function(q) !wu_sig(q$p), eff)
  val <- !wu_sig(ar2) && !wu_sig(hp) && !isTRUE(abs(rho$b) >= 1) && !is.na(hp) && !is.na(ar2)
  list(apa_table(sprintf(T_("%s的動態追蹤資料模型（GMM）"), yl), df, labels = c(T_("變項"), rep(c("<i>B</i>", "<i>SE</i>", "<i>z</i>"), 2)), top = list(list(values = c("", T_("差分 GMM"), T_("系統 GMM")), widths = c(1, 3, 3))), seps = nk, merges = mr, left = 1, notes = nt,
    writeup = wu_par(sprintf(T_("為處理前一期%s的影響與內生性，本研究採%s%s，結果如{TAB}所示（%s 個個體、%s 筆觀察值、%d 個工具變項）。"), wu_q(yl), if (two) T_("二階段") else T_("一階段"), mn, big(z$n), big(z$N), z$nz),
      if (!is.na(ar2) && !is.na(hp)) sprintf(T_("AR(2) 檢定%s（%s），Hansen 檢定%s（χ²(%d) = %s, %s），%s"), if (wu_sig(ar2)) T_("達顯著") else T_("未達顯著"), wu_p(ar2), if (wu_sig(hp)) T_("達顯著") else T_("未達顯著"), as.integer(z$df), fmt(z$hansen, 2), wu_p(hp), if (val) T_("支持模型設定與工具變項的有效性。") else T_("模型設定未通過檢定，以下係數不宜作為結論，應調整模型後重新估計。")) else T_("因期數或工具變項不足，無法完整檢定模型設定，結果應保守解讀。"),
      if (!is.null(rho)) sprintf(T_("前一期%s的係數為 %s（%s）%s"), wu_q(yl), fmt(rho$b, d), wu_p(rho$p), if (wu_sig(rho$p)) T_("，顯示具有延續性。") else T_("，未達顯著。")) else "", if (length(sg)) wu_end(paste(vapply(sg, function(q) wu_eff(wu_q(q$lab), wu_q(yl), q$b, sprintf("<i>B</i> = %s, %s", fmt(q$b, d), wu_p(q$p))), ""), collapse = T_("；"))) else if (length(ns)) wu_eff_none("") else "",
      if (length(sg) && length(ns)) wu_eff_rest(wu_and(vapply(ns, function(q) wu_q(q$lab), ""))) else "")))
}
