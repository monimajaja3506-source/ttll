# 類別依變項的追蹤資料迴歸（參考于若蓉、陳婉琪，2020；黃芳玫、林軒竹，2021）
#   二分：混合邏輯斯、固定效果（條件邏輯斯，Chamberlain, 1980）、隨機效果（自適應高斯求積 12 點，同 Stata xtlogit, re；reord_fit）
#   有序：混合序位邏輯斯、固定效果（BUC，Baetschmann et al., 2015）、隨機效果序位邏輯斯／probit（同 Stata xtologit、xtoprobit）
# r、o 與 panel_tables 相同；o$pl_link：隨機效果與混合模型的連結函數（logit／probit）

# 條件邏輯斯：各組（g）內以 y 的總和為條件的概似；遞迴計算，不需列舉所有組合
clg_prep <- function(y, X, g) {
  gi <- match(g, unique(g)); s <- rowsum(y, gi)[, 1]; Ti <- tabulate(gi); keep <- (s > 0 & s < Ti)[gi]
  y <- y[keep]; X <- X[keep, , drop = FALSE]; gi <- match(gi[keep], unique(gi[keep])); o <- order(gi)
  y <- y[o]; X <- X[o, , drop = FALSE]; gi <- gi[o]; Ti <- tabulate(gi); st <- cumsum(c(1, Ti))[seq_along(Ti)]
  list(y = y, X = X, g = gi, n = length(Ti), dropped = length(unique(g)) - length(Ti),
       cls = lapply(sort(unique(Ti)), function(k) { a <- which(Ti == k); matrix(outer(st[a], 0:(k - 1), "+"), length(a), k) }))
}
clg_eval <- function(b, z) {
  eta <- drop(z$X %*% b); p <- numeric(length(eta)); ll <- 0
  for (ix in z$cls) {
    k <- ncol(ix); G <- nrow(ix); E <- matrix(eta[ix], G, k); E <- E - apply(E, 1, max); th <- exp(E); Y <- matrix(z$y[ix], G, k); s <- rowSums(Y); S <- max(s)
    for (t in seq_len(k)) {   # 去掉第 t 個之後的基本對稱多項式
      e <- matrix(0, G, S + 1); e[, 1] <- 1
      for (u in seq_len(k)[-t]) for (j in S:1) e[, j + 1] <- e[, j + 1] + th[, u] * e[, j]
      a <- th[, t] * e[cbind(seq_len(G), s)]; den <- a + e[cbind(seq_len(G), s + 1)]; p[ix[, t]] <- a / den
    }
    ll <- ll + sum(rowSums(Y * E) - log(den))
  }
  list(ll = ll, U = (z$y - p) * z$X)
}
clg_fit <- function(y, X, g, cluster = NULL) {
  sdx <- apply(X, 2, stats::sd); X0 <- sweep(X, 2, sdx, "/"); z <- clg_prep(y, X0, g); if (!z$n) stop(T_("沒有任何個體的依變項隨時間改變，無法估計固定效果。"))
  # 不隨時間改變或共線的變項被固定效果吸收
  Xd <- demean_by(z$X, z$g); v <- colSums(Xd^2) > 1e-8 * nrow(Xd); q <- qr(Xd[, v, drop = FALSE], tol = 1e-7); use <- which(v)[sort(q$pivot[seq_len(q$rank)])]
  if (!length(use)) stop(T_("自變項都不隨時間改變，無法估計固定效果。"))
  z$X <- z$X[, use, drop = FALSE]; b <- rep(0, length(use)); cur <- clg_eval(b, z)
  hess <- function(b) { h <- 1e-4; H <- vapply(seq_along(b), function(j) { e <- replace(numeric(length(b)), j, h); (colSums(clg_eval(b + e, z)$U) - colSums(clg_eval(b - e, z)$U)) / (2 * h) }, numeric(length(b))); H <- matrix(H, length(b)); -(H + t(H)) / 2 }
  for (it in 1:40) { H <- hess(b); step <- solve(H, colSums(cur$U)); f <- 1; repeat { nx <- clg_eval(b + f * step, z); if (is.finite(nx$ll) && nx$ll >= cur$ll - 1e-10 || f < 1e-4) break; f <- f / 2 }
    b <- b + f * step; cur <- nx; if (max(abs(f * step)) < 1e-8) break }
  V <- solve(hess(b)); ll0 <- clg_eval(b * 0, z)$ll
  cl <- if (is.null(cluster)) z$g else { gi <- match(g, unique(g)); cu <- cluster[match(unique(gi[gi %in% gi]), gi)]; k0 <- rowsum(y, gi)[, 1]; Ti <- tabulate(gi); cu[k0 > 0 & k0 < Ti][z$g] }
  U <- rowsum(cur$U, cl); nc <- nrow(U); Vr <- V %*% crossprod(U) %*% V * nc / (nc - 1)
  s <- 1 / sdx[use]; D <- outer(s, s)
  list(use = use, b = b * s, V = V * D, Vr = Vr * D, ll = cur$ll, chi = 2 * (cur$ll - ll0), n = nc, N = nrow(z$X), sing = max(abs(b)) > 15)
}

# 隨機效果的二分／有序邏輯斯與 probit：y = 1..J，自適應高斯—埃爾米特求積（12 點），牛頓法
# 二分時與 lme4::glmer(nAGQ = 12) 相同，有序時與 ordinal::clmm 相同，但快很多（個體數上千時 clmm 要一分鐘以上）
reord_gh <- function(n) { i <- seq_len(n - 1); M <- matrix(0, n, n); M[cbind(i, i + 1)] <- M[cbind(i + 1, i)] <- sqrt(i / 2); e <- eigen(M, symmetric = TRUE); list(x = e$values, w = sqrt(pi) * e$vectors[1, ]^2) }
reord_fit <- function(y, X, g, link = "logit", Q = 12) {
  J <- max(y); m <- J - 1; K <- ncol(X); g <- match(g, unique(g)); n <- max(g); N <- length(y); gh <- reord_gh(Q)
  G <- if (link == "probit") stats::pnorm else stats::plogis; h <- if (link == "probit") stats::dnorm else stats::dlogis
  hi <- y <= m; lo <- y > 1; f0 <- if (J == 2) { z <- stats::glm(as.numeric(y == 2) ~ X, family = stats::binomial(link)); c(-stats::coef(z)[[1]], stats::coef(z)[-1]) } else { z <- ordinal::clm(factor(y, ordered = TRUE) ~ X, link = link); c(z$alpha, z$beta) }
  th <- c(unname(f0) * 1.2, log(.8)); mu <- rep(0, n); sd <- rep(1, n)
  ev <- function(th, mu, sd) {
    a <- th[seq_len(m)]; if (is.unsorted(a, strictly = TRUE)) return(list(ll = -Inf)); su <- exp(th[m + K + 1]); eta <- drop(X %*% th[m + seq_len(K)])
    A <- mu + sd * outer(rep(sqrt(2), n), gh$x); E <- eta + su * A[g, , drop = FALSE]; u <- c(a, Inf)[y] - E; l <- c(-Inf, a)[y] - E
    P <- pmax(ifelse(l > 0, G(-l) - G(-u), G(u) - G(l)), 1e-300); hu <- h(u) / P; hl <- h(l) / P
    LL <- rowsum(log(P), g) + stats::dnorm(A, log = TRUE) + log(sqrt(2) * sd) + rep(log(gh$w) + gh$x^2, each = n); mx <- do.call(pmax, as.data.frame(LL)); W <- exp(LL - mx); s <- rowSums(W); W <- W / s
    Wg <- W[g, , drop = FALSE]; dU <- rowSums(Wg * hu); dL <- rowSums(Wg * hl); de <- -(hu - hl)
    Sc <- cbind(vapply(seq_len(m), function(j) (y == j) * dU - (y == j + 1) * dL, numeric(N)), X * (dL - dU), su * rowSums(Wg * de * A[g, , drop = FALSE])); gr <- colSums(Sc)
    pm <- rowSums(W * A); list(ll = sum(mx + log(s)), gr = gr, Sc = Sc, pm = pm, ps = sqrt(pmax(rowSums(W * (A - pm)^2), 1e-6)))
  }
  hess <- function(th) { H <- vapply(seq_along(th), function(j) { e <- replace(numeric(length(th)), j, 1e-4); (ev(th + e, mu, sd)$gr - ev(th - e, mu, sd)$gr) / 2e-4 }, numeric(length(th))); -(H + t(H)) / 2 }
  adapt <- function(th, k = 15) for (i in seq_len(k)) { z <- ev(th, mu, sd); d <- max(abs(z$pm - mu), abs(z$ps - sd)); mu <<- z$pm; sd <<- z$ps; if (d < 1e-6) break }
  ok <- FALSE; adapt(th)
  # 先用各個體分數的外積（BHHH）逼近，接近最大值後改用黑塞矩陣（算一次重複使用，不夠快再更新）
  H <- NULL; last <- Inf
  for (it in 1:80) {
    cur <- ev(th, mu, sd); if (is.null(H)) B <- crossprod(rowsum(cur$Sc, g)) else B <- H
    e <- eigen(B, symmetric = TRUE); v <- pmax(abs(e$values), 1e-6 * max(abs(e$values))); st <- drop(e$vectors %*% (crossprod(e$vectors, cur$gr) / v)); f <- min(1, 2 / max(abs(st)))
    repeat { nx <- ev(th + f * st, mu, sd); if (is.finite(nx$ll) && nx$ll >= cur$ll - 1e-7 || f < 1e-5) break; f <- f / 2 }
    th <- th + f * st; big <- max(abs(f * st)); adapt(th, if (big < .01) 4 else 2)
    if (big < 1e-5) { ok <- TRUE; break }
    if (th[m + K + 1] < -6) break   # 個體間變異為 0
    if (is.null(H)) { if (big < .15 || it > 25) H <- hess(th) } else if (big > .3 * last) H <- hess(th)
    last <- big
  }
  adapt(th)
  V <- tryCatch(solve(hess(th)), error = function(e) MASS::ginv(hess(th))); i <- m + seq_len(K); b <- th[i]; names(b) <- colnames(X); V <- V[i, i, drop = FALSE]; dimnames(V) <- list(names(b), names(b))
  list(b = b, V = V, su = exp(th[m + K + 1]), alpha = th[seq_len(m)], ll = ev(th, mu, sd)$ll, conv = ok || th[m + K + 1] < -6)
}

plogit_tables <- function(r, ctx, o) {
  ttl <- T_("類別依變項的追蹤資料迴歸"); d <- ctx$opts$d; mg <- ctx$opts$marginal
  if (!length(r$dv) || !length(r$iv)) return(list())
  pl <- tryCatch(panel_long(r, ctx, o), error = function(e) e); if (inherits(pl, "error")) return(msg_table(ttl, conditionMessage(pl)))
  ok <- !is.na(pl$y) & stats::complete.cases(pl$X) & !is.na(pl$unit) & (if (is.null(pl$time)) TRUE else !is.na(pl$time))
  y0 <- pl$y[ok]; X <- pl$X[ok, , drop = FALSE]; g <- pl$unit[ok]; g <- match(g, unique(g)); n <- max(g, 0)
  lv <- var_levels(ctx$dat[[r$dv[1]]], r$dv[1], ctx$meta); lv <- lv[as.numeric(lv$value) %in% y0, ]; J <- nrow(lv)
  if (J < 2) return(msg_table(ttl, T_("依變項只有一個類別，無法估計。")))
  if (J > 7) return(msg_table(ttl, T_("依變項超過 7 個類別，請改用「追蹤資料迴歸（固定／隨機效果）」當作連續變項分析。")))
  if (n < 3 || max(tabulate(g)) < 2) return(msg_table(ttl, T_("每個個體都只有一筆觀察值，不是追蹤資料；請確認個體代號，或在選項中設定寬格式的波數。")))
  bin <- J == 2; ref <- if (bin && !pl$wide) { t <- get_type(r$dv[1], ctx); if (identical(t, "cont") || !t %in% lv$value) lv$value[1] else t } else lv$value[1]
  yo <- if (bin) as.numeric(as.character(y0) != ref) else match(y0, as.numeric(lv$value))
  tw <- !isFALSE(o$pan_twoway) && !is.null(pl$time) && length(unique(pl$time[ok])) >= 2
  TD <- if (tw) { tt <- factor(pl$time[ok]); m <- stats::model.matrix(~tt)[, -1, drop = FALSE]; colnames(m) <- paste0("t", seq_len(ncol(m))); m }
  K <- ncol(X); xn <- paste0("x", seq_len(K)); XA <- cbind(X, TD); colnames(XA) <- c(xn, colnames(TD))
  # 共線的變項先排除
  q <- qr(cbind(1, XA), tol = 1e-7); XA <- XA[, setdiff(sort(q$pivot[seq_len(q$rank)]), 1) - 1, drop = FALSE]; kn <- colnames(XA)
  sdx <- apply(XA, 2, stats::sd); Xs <- sweep(XA, 2, sdx, "/"); un <- function(b, V) { s <- 1 / sdx[names(b)]; list(b = b * s, V = V * outer(s, s)) }
  probit <- identical(o$pl_link, "probit"); lk <- if (probit) "probit" else "logit"; cl <- !identical(o$pan_se, "classic")
  dd <- data.frame(Xs, y = yo, .g = factor(g)); rhs <- paste(kn, collapse = " + ")
  fit <- tryCatch({
    fe <- tryCatch(if (bin) clg_fit(yo, XA, g, NULL) else { cu <- 2:J; L <- length(yo)
        clg_fit(unlist(lapply(cu, function(k) as.numeric(yo >= k))), XA[rep(seq_len(L), length(cu)), , drop = FALSE], rep((cu - 2) * n, each = L) + rep(g, length(cu)), rep(g, length(cu))) }, error = function(e) list(err = conditionMessage(e)))
    if (bin) {
      f0 <- stats::glm(stats::as.formula(paste("y ~", rhs)), stats::binomial(lk), dd); b0 <- stats::coef(f0)[kn]; V0 <- (if (cl) sandwich::vcovCL(f0, g, type = "HC1") else stats::vcov(f0))[kn, kn, drop = FALSE]; l0 <- as.numeric(stats::logLik(f0))
    } else {
      dd$y <- factor(dd$y, ordered = TRUE); fm <- stats::as.formula(paste("y ~", rhs))
      f0 <- ordinal::clm(fm, data = dd, link = lk); b0 <- stats::coef(f0)[kn]; l0 <- as.numeric(stats::logLik(f0)); V0 <- (if (cl) clm_vcl(f0, Xs, yo, g, lk) else stats::vcov(f0))[kn, kn, drop = FALSE]
    }
    f2 <- reord_fit(if (bin) yo + 1 else yo, Xs, g, lk); u0 <- un(b0, V0); u2 <- un(f2$b, f2$V); list(fe = fe, p = u0, r = u2, l0 = l0, l2 = f2$ll, su = f2$su, cv = f2$conv)
  }, error = function(e) e)
  if (inherits(fit, "error")) return(msg_table(ttl, sprintf(T_("無法估計：%s"), conditionMessage(fit))))
  fe <- fit$fe; if (is.null(fe$err)) { fb <- fe$b; names(fb) <- kn[fe$use]; fV <- fe$V; fVr <- fe$Vr; dimnames(fV) <- dimnames(fVr) <- list(names(fb), names(fb)); fV2 <- if (cl || !bin) fVr else fV } else { fb <- numeric(); fV <- fV2 <- matrix(0, 0, 0) }
  mods <- list(fit$p, list(b = fb, V = fV2), fit$r); or <- !isFALSE(ctx$opts$show_or) && !probit; es <- 2 + or
  get <- function(j, k) { b <- mods[[j]]$b; if (!k %in% names(b)) return(NULL); s <- sqrt(mods[[j]]$V[k, k]); list(b = unname(b[k]), s = s, p = 2 * stats::pnorm(-abs(unname(b[k]) / s))) }
  cell <- function(j, k) { z <- get(j, k); if (is.null(z)) return(c(if (j == 2) T_("（被吸收）") else "—", rep("", es - 1))); c(paste0(fmt(z$b, d), stars(z$p, mg)), fmt(z$s, d), if (or) fmt(exp(z$b), d)) }
  rows <- lapply(seq_len(K), function(k) c(colnames(X)[k], unlist(lapply(1:3, cell, k = xn[k]))))
  one <- function(v) unlist(lapply(v, function(x) c(x, rep("", es - 1)))); big <- function(x) format(x, big.mark = ",")
  wald <- function(j) { b <- mods[[j]]$b; if (!length(b)) return(""); W <- tryCatch(drop(t(b) %*% solve(mods[[j]]$V, b)), error = function(e) NA); sprintf("%s%s (%d)", fmt(W, 2), stars(stats::pchisq(W, length(b), lower.tail = FALSE), mg), length(b)) }
  e2 <- if (probit) 1 else pi^2 / 3; rho <- fit$su^2 / (fit$su^2 + e2); LR <- max(0, 2 * (fit$l2 - fit$l0)); pLR <- stats::pchisq(LR, 1, lower.tail = FALSE) / 2
  # Hausman：固定效果（條件邏輯斯）與隨機效果；probit 與 BUC 的係數不能直接比較
  H <- list(H = NA, p = NA)
  if (bin && !probit && length(fb)) { cm <- intersect(names(fb), names(fit$r$b)); Vd <- fV[cm, cm, drop = FALSE] - fit$r$V[cm, cm, drop = FALSE]; sc <- sqrt(diag(fV[cm, cm, drop = FALSE])); ev <- eigen(Vd / outer(sc, sc), symmetric = TRUE); ps <- ev$values > 1e-8
    if (any(ps)) { q <- crossprod(ev$vectors[, ps, drop = FALSE], (fb[cm] - fit$r$b[cm]) / sc); h <- sum(q^2 / ev$values[ps]); H <- list(H = h, df = sum(ps), p = stats::pchisq(h, sum(ps), lower.tail = FALSE), neg = !all(ps)) } }
  bot <- list(c(T_("時間固定效果"), one(rep(if (tw) T_("是") else T_("否"), 3))), c(T_("觀察值數"), one(c(big(length(yo)), if (length(fb)) big(if (bin) fe$N else sum(ave(yo, g, FUN = function(z) max(z) > min(z)) > 0)) else "", big(length(yo))))),
              c(T_("個體數"), one(c(big(n), if (length(fb)) big(fe$n) else "", big(n)))), c(T_("Wald χ²（<i>df</i>）"), one(vapply(1:3, wald, ""))), c("Log likelihood", one(c(fmt(fit$l0, d), if (length(fb)) fmt(fe$ll, d) else "", fmt(fit$l2, d)))),
              c(T_("個體效果的標準差 σ"), one(c("", "", fmt(fit$su, d)))), c("ρ", one(c("", "", fmt(rho, d, FALSE)))))
  df <- as.data.frame(do.call(rbind, c(rows, bot)), stringsAsFactors = FALSE); nr <- nrow(df)
  jm <- if (wu_sig(H$p) || (!bin && !probit && length(fb))) 2 else if (wu_sig(pLR)) 3 else 1
  mname <- c(T_("混合模型"), T_("固定效果模型"), T_("隨機效果模型"))[jm]
  eff <- Filter(Negate(is.null), lapply(seq_len(K), function(k) { z <- get(jm, xn[k]); if (!is.null(z)) c(z, lab = colnames(X)[k]) })); sg <- Filter(function(z) wu_sig(z$p), eff); ns <- Filter(function(z) !wu_sig(z$p), eff)
  dvl <- if (bin) sprintf(T_("%s（%s=0）"), pl$ylab, lv$label[match(ref, lv$value)]) else pl$ylab
  mt <- if (bin) (if (probit) "probit" else T_("邏輯斯")) else if (probit) T_("序位 probit") else T_("序位邏輯斯")
  sm <- if (length(sg)) wu_end(paste(vapply(sg, function(z) wu_eff(wu_q(z$lab), wu_q(dvl), z$b, sprintf("<i>B</i> = %s%s, %s", fmt(z$b, d), if (probit) "" else sprintf(", <i>OR</i> = %s", fmt(exp(z$b), 2)), wu_p(z$p))), ""), collapse = T_("；"))) else wu_eff_none("")
  notes <- c(sprintf(T_("依變項：%s。混合模型為一般的%s迴歸，%s；隨機效果模型假設個體效果為常態分配且與自變項無關。"), if (bin) dvl else paste0(pl$ylab, " (", paste(lv$label, collapse = " < "), ")"), mt, if (cl) T_("標準誤以個體為叢集") else T_("採一般標準誤")),
    if (bin) sprintf(T_("固定效果模型為條件邏輯斯迴歸，只用到依變項曾經改變的個體；其餘 %s 個個體不提供資訊。不隨時間改變的變項被吸收。"), big(n - (if (length(fb)) fe$n else 0)))
    else T_("固定效果模型為 BUC 估計法（Baetschmann et al., 2015）：把有序依變項在每個切點拆成二分，合併進行條件邏輯斯迴歸，標準誤以個體為叢集。"),
    if (!bin) T_("這個模型假設類別有高低順序（如上列）；類別沒有順序時（例如職業、工作狀況），請先合併成兩類再分析。"),
    if (!is.null(fe$err)) sprintf(T_("固定效果模型無法估計：%s"), fe$err), if (probit) T_("固定效果沒有 probit 的估計式，該欄為 logit 係數，不能與其他兩欄直接比較大小。"),
    sprintf(T_("隨機效果與混合模型的概似比檢定：χ²(1) = %s，%s；顯著表示同一個體的各次觀察值相關。"), fmt(LR, 2), p_txt(pLR)),
    if (!is.na(H$H)) sprintf(T_("Hausman 檢定（固定效果與隨機效果）：χ²(%d) = %s，%s；顯著表示個體效果與自變項相關，應採固定效果。"), H$df, fmt(H$H, 2), p_txt(H$p)),
    if (isTRUE(H$neg)) T_("Hausman 檢定的共變數差異矩陣不是正定，只用其中正定的部分計算，請保守解讀。"),
    if (!fit$cv) T_("提醒：隨機效果模型的收斂檢查未完全通過，請簡化模型後確認結果是否穩定。"), if (isTRUE(fe$sing)) T_("提醒：固定效果模型有很大的係數，可能有完全分離的情形。"), pn_nowt(ctx), star_note(mg))
  list(apa_table(sprintf(T_("%s的追蹤資料%s迴歸分析"), pl$ylab, mt), df, labels = c(T_("變項"), rep(c("<i>B</i>", "<i>SE</i>", if (or) "Exp(<i>B</i>)"), 3)),
    top = list(list(values = c("", T_("混合模型"), T_("固定效果"), T_("隨機效果")), widths = c(1, es, es, es))), seps = K, left = 1, notes = notes,
    writeup = wu_par(sprintf(T_("%s的追蹤資料%s迴歸結果如{TAB}所示（%s 個個體、%s 筆觀察值）。"), wu_q(pl$ylab), mt, big(n), big(length(yo))),
      sprintf(T_("隨機效果模型的 ρ = %s，表示約 %s%% 的變異來自個體之間的差異。"), fmt(rho, d, FALSE), fmt(rho * 100, 0)),
      if (!is.na(H$H)) sprintf(T_("Hausman 檢定%s（χ²(%d) = %s, %s）。"), if (wu_sig(H$p)) T_("達顯著") else T_("未達顯著"), as.integer(H$df), fmt(H$H, 2), wu_p(H$p)) else if (jm == 2) T_("固定效果模型不需要假設個體效果與自變項無關，條件較寬鬆。") else "",
      sprintf(T_("因此以%s的結果進行解釋。"), mname), sm, if (length(sg) && length(ns)) wu_eff_rest(wu_and(vapply(ns, function(z) wu_q(z$lab), ""))) else "")))
}
# 混合序位模型的叢集穩健共變數
clm_vcl <- function(f, X, y, g, link) {
  G <- if (link == "probit") stats::pnorm else stats::plogis; h <- if (link == "probit") stats::dnorm else stats::dlogis
  a <- c(-Inf, f$alpha, Inf); eta <- drop(X %*% f$beta[colnames(X)]); u <- a[y + 1] - eta; l <- a[y] - eta; p <- pmax(G(u) - G(l), 1e-300); hu <- h(u) / p; hl <- h(l) / p
  A <- matrix(0, length(y), length(f$alpha)); i <- seq_along(y); k <- y <= length(f$alpha); A[cbind(i[k], y[k])] <- hu[k]; k <- y > 1; A[cbind(i[k], y[k] - 1)] <- A[cbind(i[k], y[k] - 1)] - hl[k]
  S <- rowsum(cbind(A, -(hu - hl) * X), g); V <- stats::vcov(f); m <- nrow(S); R <- V %*% crossprod(S) %*% V * m / (m - 1); dimnames(R) <- dimnames(V); R
}
