# 廣義結構方程模型（GSEM）：多條迴歸式同時估計，依變項可為連續、二元、有序、無序類別或計數變項
# 可加入「共通潛在變數 L」（L ~ N(0, 1)）進入每條式子，處理未觀測因素造成的內生性（Huang, 2015；林啟耀, 2018）
# 估計：最大概似法，以 Gauss–Hermite 數值積分處理 L；加權時為擬最大概似法＋穩健（sandwich）標準誤
#
# o（分析選項）：gsem_L（是否加入 L）、gsem_fam（list：依變項 = 模型）、gsem_base（list：依變項 = 參照類別的數值）

GSEM_CACHE <- new.env()
GSEM_FAM_LAB <- c(linear = "線性迴歸", logit = "二元邏輯斯迴歸", ologit = "順序邏輯斯迴歸", mlogit = "多項邏輯斯迴歸",
                  poisson = "Poisson 迴歸", nbreg = "負二項迴歸")
GSEM_Q <- 12

# Gauss–Hermite 節點與權重（權重函數 exp(−t²)），Golub–Welsch 法
gh_nodes <- function(Q) {
  i <- seq_len(Q - 1); Jm <- matrix(0, Q, Q); Jm[cbind(i, i + 1)] <- sqrt(i / 2); Jm[cbind(i + 1, i)] <- sqrt(i / 2)
  e <- eigen(Jm, symmetric = TRUE)
  list(t = e$values, h = sqrt(pi) * e$vectors[1, ]^2)
}
# ---- 各模型的對數概似與導數 ----
# eta：n × Q 矩陣（mlogit 為 list）；回傳 lf（n × Q）、g（對每個線性預測式的導數，list）、gx（額外參數的導數，list）
fam_eval <- function(fam, y, eta, ex) {
  switch(fam,
    linear = {
      s <- ex[1]; sg <- exp(s); r <- y - eta[[1]]
      list(lf = -s - .5 * log(2 * pi) - r^2 / (2 * sg^2), g = list(r / sg^2), gx = list(-1 + r^2 / sg^2))
    },
    logit = {
      e <- eta[[1]]
      sp <- pmax(e, 0) + log1p(exp(-abs(e)))   # log(1 + exp(e))
      list(lf = y * e - sp, g = list(y - exp(e - sp)), gx = list())
    },
    poisson = {
      e <- eta[[1]]; mu <- exp(e)
      list(lf = y * e - mu - lgamma(y + 1), g = list(y - mu), gx = list())
    },
    nbreg = {
      e <- eta[[1]]; mu <- exp(e); a <- exp(ex[1]); r <- 1 / a
      lf <- lgamma(y + r) - lgamma(r) - lgamma(y + 1) + r * log(r / (r + mu)) + y * log(mu / (r + mu))
      dr <- digamma(y + r) - digamma(r) + log(r / (r + mu)) + 1 - (r + y) / (r + mu)
      list(lf = lf, g = list((y - mu) / (1 + a * mu)), gx = list(-r * dr))
    },
    ologit = {
      e <- eta[[1]]; K <- length(ex) + 1
      tau <- cumsum(c(ex[1], exp(ex[-1])))
      up <- c(tau, Inf)[y]; lo <- c(-Inf, tau)[y]
      Fu <- stats::plogis(up - e); Fl <- stats::plogis(lo - e)
      fu <- ifelse(is.finite(up), stats::dlogis(up - e), 0); fl <- ifelse(is.finite(lo), stats::dlogis(lo - e), 0)
      pr <- pmax(Fu - Fl, 1e-300)
      dt <- lapply(seq_len(K - 1), function(m) ((y == m) * fu - (y == m + 1) * fl) / pr)
      # τ_m = θ_1 + Σ_{j≤m} exp(θ_j)（j ≥ 2）
      gx <- lapply(seq_len(K - 1), function(m) {
        if (m == 1) Reduce(`+`, dt) else exp(ex[m]) * Reduce(`+`, dt[m:(K - 1)])
      })
      list(lf = log(pr), g = list(-(fu - fl) / pr), gx = gx)
    },
    mlogit = {
      # y：1..K，類別 1 為參照組；eta：K − 1 個矩陣
      K <- length(eta) + 1
      mx <- Reduce(pmax, eta, 0 * eta[[1]])
      den <- exp(-mx) + Reduce(`+`, lapply(eta, function(e) exp(e - mx)))
      lse <- mx + log(den)
      num <- 0 * eta[[1]]; for (k in 2:K) num <- num + (y == k) * eta[[k - 1]]
      list(lf = num - lse, g = lapply(2:K, function(k) (y == k) - exp(eta[[k - 1]] - lse)), gx = list())
    })
}

# ---- 模型設定 ----
# eqs：list(list(y = 整數或數值向量, X = 設計矩陣（含常數，ologit 不含）, fam, K, lp = 線性預測式個數, nx = 額外參數個數))
gsem_layout <- function(eqs, useL, fixed) {
  idx <- list(); pos <- 0
  for (e in seq_along(eqs)) {
    q <- eqs[[e]]; p <- ncol(q$X)
    beta <- lapply(seq_len(q$lp), function(k) { r <- pos + seq_len(p); pos <<- pos + p; r })
    lam <- lapply(seq_len(q$lp), function(k) {
      if (!useL || (e == fixed[1] && k == fixed[2])) return(NA_integer_)
      pos <<- pos + 1; pos })
    ex <- if (q$nx) { r <- pos + seq_len(q$nx); pos <- pos + q$nx; r } else integer()
    idx[[e]] <- list(beta = beta, lam = lam, ex = ex)
  }
  list(idx = idx, np = pos)
}

# 適應性 Gauss–Hermite 積分（同 Stata gsem 預設）：節點以每位受訪者 L 的後驗平均數與標準差為中心
# ad：環境，存放每位受訪者目前的後驗平均數 mu 與標準差 sg
gsem_ll <- function(theta, eqs, lay, gh, w, useL, ad, grad = TRUE, obs = FALSE, moments = FALSE) {
  n <- length(eqs[[1]]$y)
  if (useL) {
    Q <- length(gh$t)
    Lm <- ad$mu + sqrt(2) * ad$sg %o% gh$t
    S <- matrix(rep(log(gh$h) + gh$t^2, each = n), n, Q) + log(sqrt(2) * ad$sg) + stats::dnorm(Lm, log = TRUE)
  } else { Q <- 1; Lm <- matrix(0, n, 1); S <- matrix(0, n, 1) }
  parts <- vector("list", length(eqs))
  for (e in seq_along(eqs)) {
    q <- eqs[[e]]; ix <- lay$idx[[e]]
    eta <- lapply(seq_len(q$lp), function(k) {
      lin <- as.numeric(q$X %*% theta[ix$beta[[k]]])
      lam <- if (!useL) 0 else if (is.na(ix$lam[[k]])) 1 else theta[ix$lam[[k]]]
      lin + lam * Lm
    })
    fe <- fam_eval(q$fam, matrix(q$y, n, Q), eta, theta[ix$ex])
    S <- S + fe$lf; parts[[e]] <- fe
  }
  mx <- S[cbind(seq_len(n), max.col(S, ties.method = "first"))]; lli <- mx + log(rowSums(exp(S - mx)))
  if (moments) {
    post <- exp(S - lli); mu <- rowSums(post * Lm)
    return(list(ll = sum(w * lli), mu = mu, sg = sqrt(pmax(rowSums(post * Lm^2) - mu^2, 1e-8))))
  }
  if (!grad) return(sum(w * lli))
  post <- exp(S - lli)
  G <- matrix(0, n, lay$np)
  for (e in seq_along(eqs)) {
    q <- eqs[[e]]; ix <- lay$idx[[e]]; fe <- parts[[e]]
    for (k in seq_len(q$lp)) {
      pg <- post * fe$g[[k]]
      G[, ix$beta[[k]]] <- q$X * rowSums(pg)
      if (useL && !is.na(ix$lam[[k]])) G[, ix$lam[[k]]] <- rowSums(pg * Lm)
    }
    for (m in seq_along(ix$ex)) G[, ix$ex[m]] <- rowSums(post * fe$gx[[m]])
  }
  if (obs) return(list(ll = sum(w * lli), G = G))
  list(ll = sum(w * lli), g = colSums(G * w))
}

# 在參數 theta 下更新每位受訪者的積分中心（反覆到穩定）
gsem_adapt <- function(theta, eqs, lay, gh, w, ad, maxit = 20) {
  for (it in seq_len(maxit)) {
    m <- gsem_ll(theta, eqs, lay, gh, w, TRUE, ad, moments = TRUE)
    ok <- is.finite(m$mu) & is.finite(m$sg)
    d <- max(c(abs(m$mu - ad$mu)[ok], abs(log(m$sg / ad$sg))[ok]), 0)
    ad$mu[ok] <- m$mu[ok]; ad$sg[ok] <- m$sg[ok]
    if (d < 1e-6) break
  }
  invisible(ad)
}
# 起始值：各式子分開估計（不含 L）
gsem_start <- function(eqs, lay, useL) {
  th <- numeric(lay$np)
  for (e in seq_along(eqs)) {
    q <- eqs[[e]]; ix <- lay$idx[[e]]
    st <- tryCatch(switch(q$fam,
      linear = { f <- stats::lm.fit(q$X, q$y); list(b = list(f$coefficients), ex = log(stats::sd(f$residuals))) },
      logit = list(b = list(stats::glm.fit(q$X, q$y, family = stats::binomial())$coefficients)),
      poisson = list(b = list(stats::glm.fit(q$X, q$y, family = stats::poisson())$coefficients)),
      nbreg = list(b = list(stats::glm.fit(q$X, q$y, family = stats::poisson())$coefficients), ex = 0),
      ologit = { cp <- stats::qlogis(cumsum(tabulate(q$y, q$K))[-q$K] / length(q$y)); list(b = list(rep(0, ncol(q$X))), ex = c(cp[1], log(pmax(diff(cp), .05)))) },
      mlogit = { pr <- tabulate(q$y, q$K) / length(q$y); list(b = lapply(2:q$K, function(k) c(log(pr[k] / pr[1]), rep(0, ncol(q$X) - 1)))) }),
      error = function(err) NULL)
    for (k in seq_len(q$lp)) {
      b <- if (is.null(st)) rep(0, ncol(q$X)) else st$b[[k]]; b[!is.finite(b)] <- 0
      th[ix$beta[[k]]] <- b
      if (useL && !is.na(ix$lam[[k]])) th[ix$lam[[k]]] <- .3
    }
    if (length(ix$ex)) th[ix$ex] <- if (is.null(st$ex)) 0 else st$ex
  }
  th
}

gsem_fit <- function(eqs, w, useL, fixed) {
  gh <- gh_nodes(GSEM_Q); lay <- gsem_layout(eqs, useL, fixed)
  n <- length(eqs[[1]]$y)
  ad <- new.env(); ad$mu <- rep(0, n); ad$sg <- rep(1, n)
  th0 <- gsem_start(eqs, lay, useL)
  f <- function(t) { v <- -gsem_ll(t, eqs, lay, gh, w, useL, ad, grad = FALSE); if (is.finite(v)) v else 1e300 }
  g <- function(t) -gsem_ll(t, eqs, lay, gh, w, useL, ad)$g
  li <- unlist(lapply(lay$idx, `[[`, "lam")); li <- li[!is.na(li)]
  # 交替進行：固定積分中心下最佳化 → 在新的估計值更新積分中心，直到估計值穩定
  run <- function(th) {
    ad$mu <- rep(0, n); ad$sg <- rep(1, n)
    for (outer in seq_len(if (useL) 6 else 1)) {
      if (useL) gsem_adapt(th, eqs, lay, gh, w, ad)
      op <- stats::nlminb(th, f, g, control = list(iter.max = 500, eval.max = 1000, rel.tol = 1e-10, x.tol = 1e-8))
      dth <- max(abs(op$par - th)); th <- op$par
      if (outer > 1 && dth < 1e-4) break
    }
    list(th = th, mu = ad$mu, sg = ad$sg, ll = -op$objective)
  }
  best <- run(th0)
  # λ 的正負號可能落在不同的局部極大值：從相反的起始值再估一次，取概似值較高者
  if (useL && length(li)) {
    th1 <- th0; th1[li] <- -th0[li]
    alt <- run(th1)
    if (is.finite(alt$ll) && alt$ll > best$ll + 1e-6) best <- alt
  }
  th <- best$th; ad$mu <- best$mu; ad$sg <- best$sg
  if (useL) gsem_adapt(th, eqs, lay, gh, w, ad)
  ll <- gsem_ll(th, eqs, lay, gh, w, useL, ad, grad = FALSE)
  gmax <- max(abs(gsem_ll(th, eqs, lay, gh, w, useL, ad)$g))
  # Hessian：解析梯度的數值微分（積分中心固定在估計值的後驗分配）
  p <- length(th); H <- matrix(0, p, p)
  for (k in seq_len(p)) {
    h <- 1e-5 * max(1, abs(th[k])); tp <- th; tm <- th; tp[k] <- tp[k] + h; tm[k] <- tm[k] - h
    H[, k] <- (gsem_ll(tp, eqs, lay, gh, w, useL, ad)$g - gsem_ll(tm, eqs, lay, gh, w, useL, ad)$g) / (2 * h)
  }
  H <- (H + t(H)) / 2
  Hi <- tryCatch(solve(-H), error = function(e) NULL)
  sing <- is.null(Hi) || any(!is.finite(diag(Hi))) || any(diag(Hi) < 0)
  if (is.null(Hi)) Hi <- MASS::ginv(-H)
  weighted <- any(abs(w - 1) > 1e-8)
  V <- if (weighted) {
    G <- gsem_ll(th, eqs, lay, gh, w, useL, ad, obs = TRUE)$G * w
    Hi %*% crossprod(G) %*% Hi * n / (n - 1)
  } else Hi
  bound <- length(li) > 0 && any(abs(th[li]) > 15)
  list(theta = th, V = V, ll = ll, conv = gmax < 1e-2, lay = lay, singular = sing, grad_max = gmax, bound = bound)
}
# ---- 建立資料 ----
gsem_build <- function(ctx, models, o) {
  eqs_in <- Filter(function(e) length(e$dv) && length(e$iv), models)
  dvs <- vapply(eqs_in, function(e) e$dv[1], "")
  if (anyDuplicated(dvs)) return(list(error = sprintf(T_("「%s」設定了兩條式子；每個依變項只能有一條式子。"), lab(dvs[duplicated(dvs)][1], ctx))))
  allv <- unique(unlist(lapply(eqs_in, function(e) c(e$dv, e$iv))))
  d <- ctx$dat; n0 <- nrow(d)
  ok <- if (is.null(ctx$w)) rep(TRUE, n0) else !is.na(ctx$w) & ctx$w > 0
  for (v in allv) ok <- ok & !is.na(d[[v]])
  fams <- o$gsem_fam %||% list(); bases <- o$gsem_base %||% list()
  out <- list(); info <- list()
  for (e in eqs_in) {
    v <- e$dv[1]; fam <- fams[[v]] %||% "linear"; y <- as.numeric(d[[v]])
    lv <- var_levels(d[[v]][ok], v, ctx$meta)
    if (fam %in% c("logit", "mlogit", "ologit")) {
      if (nrow(lv) < 2) return(list(error = sprintf(T_("「%s」只有一個類別。"), lab(v, ctx))))
      if (fam == "logit" && nrow(lv) != 2) return(list(error = sprintf(T_("「%s」有 %d 個類別，二元邏輯斯迴歸只能用於兩個類別；請改用多項或順序邏輯斯迴歸。"), lab(v, ctx), nrow(lv))))
      base <- bases[[v]] %||% lv$value[1]; if (!base %in% lv$value) base <- lv$value[1]
      levs <- if (fam == "ologit") lv$value else c(base, setdiff(lv$value, base))
      yc <- match(as.character(d[[v]]), levs)
      if (fam == "logit") yc <- yc - 1
      info[[v]] <- list(levs = levs, labs = lv$label[match(levs, lv$value)])
    } else if (fam %in% c("poisson", "nbreg")) {
      if (any(y[ok] < 0 | y[ok] != round(y[ok]))) return(list(error = sprintf(T_("「%s」不是非負整數，不能用計數模型。"), lab(v, ctx))))
      yc <- y
    } else yc <- y
    # 預測變項：類別變項轉成虛擬變項
    cols <- list(); rows <- list()
    for (p in setdiff(e$iv, v)) {
      ex <- expand_var(d[[p]], p, get_type(p, ctx), ctx$meta)
      for (j in seq_along(ex$X)) cols[[names(ex$X)[j]]] <- ex$X[[j]]
      rows[[p]] <- ex$rows
    }
    Xp <- if (length(cols)) as.matrix(as.data.frame(cols, check.names = FALSE)) else matrix(numeric(0), n0, 0)
    out[[v]] <- list(v = v, fam = fam, yraw = yc, Xp = Xp, rows = rows, iv = setdiff(e$iv, v))
  }
  # 共通樣本（完全資料）
  for (q in out) ok <- ok & !is.na(q$yraw) & stats::complete.cases(q$Xp)
  n <- sum(ok)
  eqs <- lapply(out, function(q) {
    X <- q$Xp[ok, , drop = FALSE]
    keep <- apply(X, 2, function(x) length(unique(x)) > 1); X <- X[, keep, drop = FALSE]
    if (q$fam != "ologit") X <- cbind(`(常數)` = 1, X)
    K <- if (q$fam %in% c("mlogit", "ologit")) length(info[[q$v]]$levs) else NA
    list(v = q$v, fam = q$fam, y = q$yraw[ok], X = X, K = K, rows = q$rows, iv = q$iv,
         lp = if (q$fam == "mlogit") K - 1 else 1,
         nx = switch(q$fam, linear = 1, nbreg = 1, ologit = K - 1, 0))
  })
  w <- if (is.null(ctx$w)) rep(1, n) else { ww <- ctx$w[ok]; ww / mean(ww) }
  list(eqs = unname(eqs), w = w, n = n, n0 = n0, info = info)
}

# 固定為 1 的 λ：最後一條「最終依變項」（不預測其他變項）式子的第一個線性預測式
gsem_fixed <- function(eqs) {
  dvs <- vapply(eqs, `[[`, "", "v")
  sinks <- which(!vapply(eqs, function(q) any(vapply(eqs, function(q2) q$v %in% q2$iv, TRUE)), TRUE))
  nonlin <- which(vapply(eqs, function(q) q$fam != "linear", TRUE))
  # 連續依變項的式子不固定 λ（固定為 1 會強迫該依變項的殘差變異數至少為 1）
  cand <- c(rev(intersect(sinks, nonlin)), rev(nonlin))
  e <- if (length(cand)) cand[1] else NA
  c(e, 1)
}

# 參數估計值與標準誤
gsem_par <- function(fit, idx) {
  est <- fit$theta[idx]; se <- sqrt(pmax(diag(fit$V)[idx], 0)); z <- est / se
  list(est = est, se = se, p = 2 * stats::pnorm(-abs(z)))
}

# ======================================================================
# GSEM 表格
# ======================================================================
gsem_tables <- function(models, r, ctx, o) {
  ttl <- T_("廣義結構方程模型（GSEM）")
  if (!length(Filter(function(e) length(e$dv) && length(e$iv), models))) return(list())
  b <- gsem_build(ctx, models, o)
  if (!is.null(b$error)) return(msg_table(ttl, b$error))
  eqs <- b$eqs
  if (b$n < 30) return(msg_table(ttl, sprintf(T_("有效樣本只有 %d 人，無法估計。"), b$n)))
  useL <- isTRUE(o$gsem_L %||% TRUE) && length(eqs) >= 2
  fixed <- gsem_fixed(eqs)
  if (useL && is.na(fixed[1])) return(msg_table(ttl, T_("所有依變項都是連續變項時，共通潛在變數 L 無法識別；請取消「共通潛在變數 L」，或改用 CB-SEM（可估計誤差相關）。")))
  key <- paste(useL, paste(fixed, collapse = ","), b$n, sum(b$w), paste(vapply(eqs, function(q) paste(q$v, q$fam, ncol(q$X), sum(q$y), sum(q$X)), ""), collapse = "|"))
  res <- GSEM_CACHE[[key]]
  if (is.null(res)) {
    fit <- tryCatch(gsem_fit(eqs, b$w, useL, fixed), error = function(e) e)
    if (inherits(fit, "error")) return(msg_table(ttl, paste(T_("估計失敗："), conditionMessage(fit))))
    # 虛無模型：每條式子只有常數（不含 L）
    eq0 <- lapply(eqs, function(q) { q$X <- q$X[, if (q$fam == "ologit") integer() else 1, drop = FALSE]; q })
    f0 <- tryCatch(gsem_fit(eq0, b$w, FALSE, fixed), error = function(e) NULL)
    res <- list(fit = fit, ll0 = if (is.null(f0)) NA else f0$ll, np0 = if (is.null(f0)) NA else length(f0$theta))
    GSEM_CACHE[[key]] <- res
  }
  fit <- res$fit
  d <- ctx$opts$d; mg <- ctx$opts$marginal; show_or <- isTRUE(ctx$opts$show_or)
  weighted <- !is.null(ctx$w)
  unstable <- FALSE
  cell <- function(pp, k) {
    bad <- !is.finite(pp$se[k]) || pp$se[k] > 50 || abs(pp$est[k]) > 15
    if (bad) unstable <<- TRUE
    c(paste0(fmt(pp$est[k], d), if (bad) "†" else stars(pp$p[k], mg)), if (is.finite(pp$se[k])) fmt(pp$se[k], d) else "—")
  }
  # 排除限制（工具變項）：出現在中介式子、但沒有進入最終依變項式子的預測變項
  sinks <- which(!vapply(eqs, function(q) any(vapply(eqs, function(q2) q$v %in% q2$iv, TRUE)), TRUE))
  sink_iv <- unique(unlist(lapply(eqs[sinks], `[[`, "iv")))
  med_iv <- unique(unlist(lapply(eqs[-sinks], `[[`, "iv")))
  instr <- setdiff(med_iv, c(sink_iv, vapply(eqs, `[[`, "", "v")))
  out <- list(); edge_lab <- list()
  for (e in seq_along(eqs)) {
    q <- eqs[[e]]; ix <- fit$lay$idx[[e]]; inf <- b$info[[q$v]]
    nlp <- q$lp
    pars <- lapply(seq_len(nlp), function(k) gsem_par(fit, ix$beta[[k]]))
    xn <- colnames(q$X)
    per <- if (show_or && q$fam != "linear") 3 else 2
    rows <- list(); bold <- integer()
    add_row <- function(label, vals) rows[[length(rows) + 1]] <<- c(label, vals)
    for (p in q$iv) {
      rr <- q$rows[[p]]
      for (i in seq_len(nrow(rr))) {
        if (rr$header[i]) { add_row(rr$label[i], rep("", nlp * per)); next }
        j <- match(rr$key[i], xn)
        vals <- unlist(lapply(seq_len(nlp), function(k) {
          if (is.na(j)) return(rep("—", per))
          cc <- cell(pars[[k]], j)
          if (per == 3) c(cc, fmt(exp(pars[[k]]$est[j]), d)) else cc
        }))
        add_row(rr$label[i], vals)
        if (!is.na(j) && nlp == 1 && nrow(rr) == 1)
          edge_lab[[length(edge_lab) + 1]] <- list(from = p, to = q$v, label = paste0(fmt(pars[[1]]$est[j], d), stars(pars[[1]]$p[j], mg)))
      }
    }
    if (useL) add_row(T_("<i>L</i>（λ）"), unlist(lapply(seq_len(nlp), function(k) {
      if (is.na(ix$lam[[k]])) return(c(T_("1（固定）"), "", if (per == 3) ""))
      pp <- gsem_par(fit, ix$lam[[k]])
      if (abs(pp$est) > 15) return(c(paste0(fmt(pp$est, d), "‡"), "—", if (per == 3) ""))
      c(cell(pp, 1), if (per == 3) "")
    })))
    if (q$fam == "ologit") {
      tau_idx <- ix$ex
      th <- fit$theta[tau_idx]; tau <- cumsum(c(th[1], exp(th[-1])))
      Jm <- matrix(0, length(th), length(th)); for (m in seq_along(th)) Jm[m:length(th), m] <- if (m == 1) 1 else exp(th[m])
      Vt <- Jm %*% fit$V[tau_idx, tau_idx] %*% t(Jm)
      for (m in seq_along(tau)) add_row(sprintf(T_("切點 %d（%s｜%s）"), m, inf$labs[m], inf$labs[m + 1]),
        c(fmt(tau[m], d), fmt(sqrt(Vt[m, m]), d), if (per == 3) ""))
    }
    if (q$fam == "linear") { s <- gsem_par(fit, ix$ex); add_row(T_("殘差標準差 σ"), c(fmt(exp(s$est), d), fmt(exp(s$est) * s$se, d))) }
    if (q$fam == "nbreg") { s <- gsem_par(fit, ix$ex); add_row(T_("過度離散 α"), c(fmt(exp(s$est), d), fmt(exp(s$est) * s$se, d), if (per == 3) "")) }
    if (q$fam != "ologit") {
      j <- 1
      add_row(T_("常數"), unlist(lapply(seq_len(nlp), function(k) c(cell(pars[[k]], j), if (per == 3) ""))))
    }
    df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
    sub <- if (per == 3) c("<i>B</i>", "<i>SE</i>", if (q$fam %in% c("poisson", "nbreg")) "IRR" else "OR") else c("<i>B</i>", "<i>SE</i>")
    if (nlp > 1) {
      heads <- sprintf(T_("%s／%s"), inf$labs[-1], inf$labs[1])
      labels <- c("", rep(sub, nlp)); top <- list(list(values = c("", heads), widths = c(1, rep(per, nlp))))
    } else { labels <- c("", sub); top <- list() }
    nm <- lab(q$v, ctx)
    fam_txt <- T_(GSEM_FAM_LAB[[q$fam]])
    notes <- c(
      switch(q$fam,
        mlogit = sprintf(T_("依變項為無序類別變項，採多項邏輯斯迴歸，參照類別為「%s」；係數為相對於參照類別的對數勝算。"), inf$labs[1]),
        logit = sprintf(T_("依變項為二元變項，採邏輯斯迴歸，預測「%s」（相對於「%s」）的對數勝算。"), inf$labs[2], inf$labs[1]),
        ologit = T_("依變項為有序類別變項，採順序邏輯斯迴歸（比例勝算模型）；係數為處於較高類別的對數勝算。"),
        poisson = T_("依變項為計數變項，採 Poisson 迴歸；係數為對數期望次數。"),
        nbreg = T_("依變項為計數變項，採負二項迴歸（NB2）；係數為對數期望次數。"),
        linear = T_("依變項為連續變項，採線性迴歸。")),
      if (per == 3) sprintf(T_("%s為 exp(<i>B</i>)。"), if (q$fam %in% c("poisson", "nbreg")) T_("IRR（發生率比）") else T_("OR（勝算比）")))
    if (e == length(eqs)) {
      lr <- 2 * (fit$ll - res$ll0); dfm <- length(fit$theta) - res$np0
      info_rows <- list(c(T_("樣本數"), as.character(b$n)), c("log-likelihood", fmt(fit$ll, d)),
        c(sprintf(T_("LR χ²（<i>df</i> = %d）"), dfm), paste0(fmt(lr, d), stars(stats::pchisq(lr, dfm, lower.tail = FALSE), mg))),
        c(T_("pseudo-<i>R</i>²（McFadden）"), fmt(1 - fit$ll / res$ll0, d, FALSE)),
        c("AIC", fmt(-2 * fit$ll + 2 * length(fit$theta), d)), c("BIC", fmt(-2 * fit$ll + log(b$n) * length(fit$theta), d)))
      nb <- nrow(df)
      for (ir in info_rows) df[nrow(df) + 1, ] <- c(ir[1], ir[2], rep("", ncol(df) - 2))
      merges <- lapply(seq_along(info_rows), function(i) list(i = nb + i, j = 2:ncol(df)))
      seps <- nb
      allnotes <- c(notes,
        sprintf(T_("各式子以 GSEM 同時估計（最大概似法%s），共 %d 條式子：%s。"), if (useL) sprintf(T_("，以 %d 個節點的 Gauss–Hermite 數值積分處理 <i>L</i>"), GSEM_Q) else "",
                length(eqs), paste(vapply(eqs, function(q) sprintf(T_("%s（%s）"), lab(q$v, ctx), T_(GSEM_FAM_LAB[[q$fam]])), ""), collapse = T_("、"))),
        if (useL) {
          fq <- eqs[[fixed[1]]]
          sprintf(T_("<i>L</i> 為共通潛在變數（<i>L</i> ~ <i>N</i>(0, 1)），代表同時影響各依變項的未觀測因素；λ 為 <i>L</i> 在各式子的係數，%s式子的 λ 固定為 1 以利識別（Huang, 2015）。λ 顯著表示存在未觀測因素造成的內生性。"),
                  paste0(T_("「"), lab(fq$v, ctx), T_("」"), if (fq$fam == "mlogit") sprintf(T_("第一個比較（%s）"), sprintf(T_("%s／%s"), b$info[[fq$v]]$labs[2], b$info[[fq$v]]$labs[1])) else ""))
        },
        if (useL && length(instr)) sprintf(T_("排除限制（工具變項）：%s只進入中介變項的式子。"), paste(vapply(instr, function(v) paste0(T_("「"), lab(v, ctx), T_("」")), ""), collapse = T_("、"))),
        if (useL && !length(instr)) T_("提醒：沒有任何預測變項只進入中介變項的式子（工具變項）；此時 <i>L</i> 只能靠函數形式識別，估計可能不穩定。"),
        T_("LR χ² 為與每條式子只有常數的模型相比；pseudo-<i>R</i>² = 1 − LL／LL0（LL0 為只有常數的模型）。"),
        if (weighted) sprintf(T_("採加權擬最大概似估計（權數變項：%s），標準誤為穩健標準誤；log-likelihood 與 LR χ² 為擬概似值，僅供參考。"), ctx$nm_weight),
        if (fit$singular) T_("資訊矩陣無法求反矩陣（模型可能無法識別），標準誤以廣義反矩陣計算，請簡化模型。"),
        if (isTRUE(fit$bound)) T_("‡ λ 的估計值趨向無限大（絕對值 > 15），表示 <i>L</i> 幾乎完全決定該式子的某些類別，模型無法識別（類似完全分離）；建議取消 <i>L</i>、合併依變項的類別，或加入工具變項後重新估計。"),
        if (!isTRUE(fit$bound) && (!fit$conv || fit$grad_max > 1e-2)) T_("提醒：最佳化未完全收斂，結果僅供參考。"),
        if (unstable) T_("† 估計值或標準誤過大（可能因樣本數過少或完全分離），估計不穩定，不宜解讀。"),
        if (length(sinks) < length(eqs)) T_("依變項為類別或計數變項時，間接效果沒有單一的算法，故 GSEM 不計算間接效果；中介變項與依變項都是連續變項時，可改用 CB-SEM 計算間接效果。"),
        star_note(mg))
      out <- c(out, list(apa_table(sprintf(T_("「%s」之 GSEM 估計結果（%s）"), nm, fam_txt), df, labels = labels, top = top,
                                   seps = seps, merges = merges, left = 1, notes = allnotes, writeup = wu_par(sprintf(T_("「%s」的 GSEM 估計結果如{TAB}所示。"), nm), T_("各係數的解讀方式與對應的迴歸相同：連續依變項為未標準化係數，二元與序位依變項為 logit 係數（可轉換為勝算比），計數依變項為對數期望次數的變化。"), if (useL) T_("若共通潛在變數 <i>L</i> 的係數 λ 達顯著，表示各式子之間存在未觀測因素造成的內生性，應以同時估計的 GSEM 結果為準（Huang, 2015）。") else ""))))
    } else {
      out <- c(out, list(apa_table(sprintf(T_("「%s」之 GSEM 估計結果（%s）"), nm, fam_txt), df, labels = labels, top = top, left = 1,
                                   notes = c(notes, T_("模型資訊見最後一張表。"), if (unstable) T_("† 估計值或標準誤過大（可能因樣本數過少或完全分離），估計不穩定，不宜解讀。"), star_note(mg)))))
    }
    unstable <- FALSE
  }
  # ---- 路徑圖 ----
  allv <- unique(c(unlist(lapply(eqs, `[[`, "iv")), vapply(eqs, `[[`, "", "v")))
  nodes <- data.frame(id = allv, label = vapply(allv, lab, "", ctx = ctx), shape = "rect", r2 = "", stringsAsFactors = FALSE)
  ed <- do.call(rbind, lapply(eqs, function(q) data.frame(from = q$iv, to = q$v, label = "", dashed = FALSE, stringsAsFactors = FALSE)))
  for (el in edge_lab) ed$label[ed$from == el$from & ed$to == el$to] <- el$label
  if (useL) {
    nodes <- rbind(nodes, data.frame(id = ".L", label = "L", shape = "ellipse", r2 = "", stringsAsFactors = FALSE))
    ed <- rbind(ed, data.frame(from = ".L", to = vapply(eqs, `[[`, "", "v"), label = "", dashed = TRUE, stringsAsFactors = FALSE))
  }
  out <- c(out, list(apa_figure(T_("GSEM 分析架構"), "path", list(nodes = nodes, edges = ed),
    notes = c(T_("線上數字為未標準化係數（只標示單一係數的路徑；類別預測變項或多項邏輯斯迴歸的係數見表）。"),
              if (useL) T_("虛線為共通潛在變數 <i>L</i>。"), star_note(mg)))))
  out
}
