# 偏最小平方法結構方程模型（PLS-SEM）
# 演算法：Lohmöller（1989）的 PLS 路徑模型演算法，內部權重採路徑加權法（SmartPLS 預設）
# 合併變項＝構面（反映性：Mode A；形成性：Mode B），其他變項為單題構面
# 報告內容依 Hair 等人（2019, 2022）：測量模型、區別效度、路徑係數、f²、R²、Q²、間接效果、PLSpredict
#
# o（分析選項）：pls_boot（Bootstrap 次數）、pls_missing（listwise／mean）、pls_plsc、pls_q2bf、pls_q2pred、
#               pls_modes（list：合併變項名稱 = "A"／"B"）

PLS_CACHE <- new.env()

# ---- 核心演算法 ----
# X：n × p 原始資料矩陣；blocks：每個構面的題目欄位（整數）；modes："A"／"B"；P：J × J，P[i, j] = 1 表示 i → j
# w：權數（NULL 表示不加權）；w0：起始外部權重（Bootstrap 時用原樣本的結果加快收斂）
pls_core <- function(X, blocks, modes, P, w = NULL, w0 = NULL, tol = 1e-7, maxit = 300) {
  n <- nrow(X); J <- length(blocks)
  w <- if (is.null(w)) rep(1 / n, n) else w / sum(w)
  mu <- colSums(X * w); Xc <- sweep(X, 2, mu)
  sdv <- sqrt(colSums(Xc^2 * w))
  if (any(!is.finite(sdv) | sdv < 1e-12)) return(NULL)
  Z <- sweep(Xc, 2, sdv, "/")
  zb <- lapply(blocks, function(b) Z[, b, drop = FALSE])
  score <- function(j, wt) zb[[j]] %*% wt
  norm1 <- function(j, wt) { s <- score(j, wt); wt / sqrt(sum(w * s^2)) }
  wt <- if (is.null(w0)) lapply(seq_len(J), function(j) norm1(j, rep(1, length(blocks[[j]])))) else w0
  Y <- vapply(seq_len(J), function(j) as.numeric(score(j, wt[[j]])), numeric(n))
  if (n == 1) Y <- matrix(Y, 1)
  conv <- FALSE
  for (it in seq_len(maxit)) {
    C <- crossprod(Y * w, Y)
    E <- matrix(0, J, J)
    for (j in seq_len(J)) {
      pred <- which(P[, j] == 1); succ <- which(P[j, ] == 1)
      if (length(pred)) E[pred, j] <- tryCatch(solve(C[pred, pred, drop = FALSE], C[pred, j]), error = function(e) C[pred, j])
      if (length(succ)) E[succ, j] <- C[succ, j]
    }
    Zin <- Y %*% E
    new <- lapply(seq_len(J), function(j) {
      if (length(blocks[[j]]) == 1) return(norm1(j, 1))
      cz <- crossprod(zb[[j]] * w, Zin[, j])
      v <- if (modes[j] == "B") tryCatch(solve(crossprod(zb[[j]] * w, zb[[j]]), cz), error = function(e) cz) else cz
      norm1(j, as.numeric(v))
    })
    d <- max(abs(unlist(new) - unlist(wt)))
    wt <- lapply(new, as.numeric)
    Y <- vapply(seq_len(J), function(j) as.numeric(score(j, wt[[j]])), numeric(n))
    if (n == 1) Y <- matrix(Y, 1)
    if (is.finite(d) && d < tol) { conv <- TRUE; break }
  }
  C <- crossprod(Y * w, Y)
  load <- lapply(seq_len(J), function(j) as.numeric(crossprod(zb[[j]] * w, Y[, j])))
  list(wt = wt, load = load, C = C, Y = Y, Z = Z, w = w, mu = mu, sd = sdv, conv = conv, iter = it)
}

# ρA（Dijkstra & Henseler, 2015）
pls_rhoA <- function(S, wt) {
  if (length(wt) < 2) return(1)
  num <- as.numeric(t(wt) %*% (S - diag(diag(S))) %*% wt)
  ww <- wt %*% t(wt)
  den <- as.numeric(t(wt) %*% (ww - diag(diag(ww))) %*% wt)
  sum(wt^2)^2 * num / den
}

# 由構面相關矩陣算路徑係數與 R²（PLSc 時使用校正後的相關矩陣）
pls_paths <- function(C, P) {
  J <- nrow(C); B <- matrix(0, J, J); r2 <- rep(NA_real_, J)
  for (j in seq_len(J)) {
    pred <- which(P[, j] == 1)
    if (!length(pred)) next
    b <- tryCatch(solve(C[pred, pred, drop = FALSE], C[pred, j]), error = function(e) rep(NA_real_, length(pred)))
    B[pred, j] <- b; r2[j] <- sum(b * C[pred, j])
  }
  list(B = B, r2 = r2)
}

# 一次完整估計：權重、負荷量、（PLSc 校正）、路徑、R²
pls_estimate <- function(X, spec, w = NULL, w0 = NULL, plsc = FALSE) {
  cr <- pls_core(X, spec$blocks, spec$modes, spec$P, w = w, w0 = w0)
  if (is.null(cr)) return(NULL)
  J <- length(spec$blocks)
  S <- lapply(seq_len(J), function(j) { zb <- cr$Z[, spec$blocks[[j]], drop = FALSE]; crossprod(zb * cr$w, zb) })
  rhoA <- vapply(seq_len(J), function(j) if (spec$modes[j] == "A") pls_rhoA(S[[j]], cr$wt[[j]]) else 1, 0)
  C <- cr$C; load <- cr$load
  if (plsc) {
    q <- sqrt(pmax(rhoA, 1e-6)); Cc <- C / outer(q, q); diag(Cc) <- 1; C <- Cc
    load <- lapply(seq_len(J), function(j) if (spec$modes[j] == "A" && length(cr$wt[[j]]) > 1)
      cr$wt[[j]] * sqrt(rhoA[j]) / sum(cr$wt[[j]]^2) else load[[j]])
  }
  pp <- pls_paths(C, spec$P)
  cr$load <- load; cr$S <- S; cr$rhoA <- rhoA; cr$Cuse <- C; cr$B <- pp$B; cr$r2 <- pp$r2
  cr
}

# 特定間接效果（路徑係數相乘）
pls_ind_vals <- function(B, ind) vapply(ind, function(p) prod(B[cbind(p[-length(p)], p[-1])]), 0)

# 從外生構面到最終依變項的所有間接路徑（構面編號序列，至少經過一個中介）
pls_ind_paths <- function(P) {
  J <- nrow(P); src <- which(colSums(P) == 0 & rowSums(P) > 0)
  out <- list()
  walk <- function(node, acc) {
    for (k in which(P[node, ] == 1)) {
      a2 <- c(acc, k)
      if (length(a2) >= 3) out[[length(out) + 1]] <<- a2
      if (length(a2) < 7) walk(k, a2)
    }
  }
  for (s in seq_len(J)) if (rowSums(P)[s] > 0) walk(s, s)
  out
}

# ---- 建立模型 ----
# eqs：list(list(dv=, iv=))；modes：list(合併變項 = "A"／"B")
pls_build <- function(ctx, eqs, modes = list(), missing = "listwise") {
  vars <- unique(unlist(lapply(eqs, function(e) c(e$dv, e$iv))))
  comps <- intersect(vars, names(ctx$comps))
  dvs <- unique(unlist(lapply(eqs, `[[`, "dv")))
  cols <- list(); lab_map <- c(); blocks <- list(); cnames <- character(); clab <- character(); node_of <- list()
  cmode <- character(); is_comp <- logical(); ilab <- c()
  for (v in vars) {
    if (v %in% comps) {
      its <- ctx$comps[[v]]
      il <- strip_stem(vapply(its, lab, "", ctx = ctx))
      idx <- integer()
      for (k in seq_along(its)) {
        nm <- paste0("i", length(cols) + 1); cols[[nm]] <- as.numeric(ctx$dat[[its[k]]])
        ilab[nm] <- il[k]; idx <- c(idx, length(cols))
      }
      cn <- paste0("F", length(blocks) + 1)
      blocks[[cn]] <- idx; clab[cn] <- v; node_of[[v]] <- cn
      cmode[cn] <- if (identical(modes[[v]], "B")) "B" else "A"; is_comp[cn] <- TRUE
    } else {
      t <- if (v %in% dvs) "cont" else get_type(v, ctx)
      if (v %in% dvs && !identical(get_type(v, ctx), "cont"))
        return(list(error = sprintf(T_("「%s」是類別變項，PLS-SEM 的依變項需為連續變項或合併變項。"), lab(v, ctx))))
      ex <- expand_var(ctx$dat[[v]], v, t, ctx$meta)
      hd <- ex$rows$label[ex$rows$header]; rr <- ex$rows[!ex$rows$header, ]
      nn <- character()
      for (j in seq_len(ncol(ex$X))) {
        nm <- paste0("i", length(cols) + 1); cols[[nm]] <- ex$X[[j]]
        l <- if (length(hd)) paste0(hd, T_("－"), trimws(rr$label[j])) else rr$label[j]
        ilab[nm] <- l
        cn <- paste0("F", length(blocks) + 1)
        blocks[[cn]] <- length(cols); clab[cn] <- l; cmode[cn] <- "A"; is_comp[cn] <- FALSE; nn <- c(nn, cn)
      }
      node_of[[v]] <- nn
    }
  }
  X <- as.matrix(as.data.frame(cols))
  w <- ctx$w
  ok <- if (is.null(w)) rep(TRUE, nrow(X)) else !is.na(w) & w > 0
  n_all <- sum(ok); n_imp <- 0
  if (missing == "mean") {
    # 平均數插補（SmartPLS 預設）：結構中所有觀察值都需有值的單題構面仍以完全資料處理
    single <- unlist(lapply(names(blocks), function(cn) if (!is_comp[[cn]]) blocks[[cn]]))
    ok <- ok & stats::complete.cases(X[, single, drop = FALSE])
    for (k in setdiff(seq_len(ncol(X)), single)) {
      miss <- ok & is.na(X[, k]); n_imp <- n_imp + sum(miss)
      X[miss, k] <- mean(X[ok, k], na.rm = TRUE)
    }
  }
  ok <- ok & stats::complete.cases(X)
  X <- X[ok, , drop = FALSE]; if (!is.null(w)) w <- w[ok]
  J <- length(blocks); P <- matrix(0, J, J, dimnames = list(names(blocks), names(blocks)))
  edges <- list()
  for (e in eqs) {
    tos <- node_of[[e$dv[1]]]; if (length(tos) != 1) next
    for (v in setdiff(e$iv, e$dv)) for (fr in node_of[[v]]) {
      if (P[fr, tos] == 1) next
      P[fr, tos] <- 1; edges[[length(edges) + 1]] <- list(from = fr, to = tos)
    }
  }
  # 不在任何路徑上的構面（例如類別變項只有一組）移除
  keep <- rowSums(P) + colSums(P) > 0
  list(X = X, w = w, blocks = unname(blocks), cnames = names(blocks), clab = clab, ilab = ilab, modes = unname(cmode),
       is_comp = unname(is_comp), P = unname(P), edges = edges, n = nrow(X), n_all = n_all, n_imp = n_imp,
       keep = keep, node_of = node_of, missing = missing)
}

# 依名稱取構面編號
pls_idx <- function(b, cn) match(cn, b$cnames)

# ---- Bootstrap ----
pls_boot <- function(b, est, B, plsc) {
  key <- paste("boot", B, plsc, b$n, sum(b$X), paste(b$modes, collapse = ""), paste(b$P, collapse = ""), if (!is.null(b$w)) sum(b$w))
  hit <- PLS_CACHE[[key]]; if (!is.null(hit)) return(hit)
  set.seed(2026)
  J <- length(b$blocks); ind <- pls_ind_paths(b$P)
  np <- sum(b$P); ni <- ncol(b$X)
  pth <- matrix(NA_real_, B, np); wts <- matrix(NA_real_, B, ni); lds <- matrix(NA_real_, B, ni)
  inds <- matrix(NA_real_, B, length(ind)); tots <- matrix(NA_real_, B, J * J)
  pidx <- which(b$P == 1)
  for (r in seq_len(B)) {
    s <- sample.int(b$n, b$n, replace = TRUE)
    e <- tryCatch(pls_estimate(b$X[s, , drop = FALSE], b, w = if (!is.null(b$w)) b$w[s], w0 = est$wt, plsc = plsc), error = function(err) NULL)
    if (is.null(e)) next
    pth[r, ] <- e$B[pidx]
    wts[r, ] <- unlist(lapply(seq_len(J), function(j) e$wt[[j]]))[order(unlist(b$blocks))]
    lds[r, ] <- unlist(e$load)[order(unlist(b$blocks))]
    if (length(ind)) inds[r, ] <- pls_ind_vals(e$B, ind)
  }
  res <- list(paths = pth, wts = wts, lds = lds, inds = inds, ind = ind, pidx = pidx, B = B)
  PLS_CACHE[[key]] <- res
  res
}

boot_stats <- function(est, draws) {
  ok <- draws[is.finite(draws)]
  se <- stats::sd(ok); t <- est / se
  list(se = se, t = t, p = 2 * stats::pt(-abs(t), df = max(1, length(ok) - 1)),
       lo = unname(stats::quantile(ok, .025)), hi = unname(stats::quantile(ok, .975)))
}

# ---- Blindfolding Q²（交叉驗證重疊，Stone–Geisser） ----
pls_blindfold <- function(b, plsc, D = 7) {
  if (b$n %% D == 0) D <- D + 1
  key <- paste("bf", D, plsc, b$n, sum(b$X), paste(b$modes, collapse = ""), paste(b$P, collapse = ""))
  hit <- PLS_CACHE[[key]]; if (!is.null(hit)) return(hit)
  J <- length(b$blocks); endo <- which(colSums(b$P) > 0)
  Z0 <- scale(b$X)
  q2 <- stats::setNames(rep(NA_real_, J), b$cnames)
  for (j in endo) {
    cols <- b$blocks[[j]]; k <- length(cols); sse <- 0; sso <- 0
    pos <- matrix(seq_len(b$n * k), b$n, k, byrow = TRUE)
    for (r in 0:(D - 1)) {
      om <- (pos - 1) %% D == r
      Zm <- Z0; sub <- Zm[, cols, drop = FALSE]; sub[om] <- 0; Zm[, cols] <- sub
      e <- tryCatch(pls_estimate(Zm, b, plsc = plsc), error = function(err) NULL)
      if (is.null(e)) next
      pred <- which(b$P[, j] == 1)
      yhat <- e$Y[, pred, drop = FALSE] %*% e$B[pred, j]
      lam <- e$load[[j]]
      zhat <- outer(as.numeric(yhat), lam)
      zt <- Z0[, cols, drop = FALSE]
      sse <- sse + sum((zt[om] - zhat[om])^2); sso <- sso + sum(zt[om]^2)
    }
    q2[j] <- 1 - sse / sso
  }
  res <- list(q2 = q2, D = D)
  PLS_CACHE[[key]] <- res
  res
}

# ---- PLSpredict（Shmueli et al., 2016, 2019）：10 折交叉驗證重複 10 次，與線性迴歸基準比較 ----
pls_predict <- function(b, plsc, k = 10, reps = 10) {
  key <- paste("pp", k, reps, plsc, b$n, sum(b$X), paste(b$modes, collapse = ""), paste(b$P, collapse = ""))
  hit <- PLS_CACHE[[key]]; if (!is.null(hit)) return(hit)
  J <- length(b$blocks); endo <- which(colSums(b$P) > 0); exo <- which(colSums(b$P) == 0)
  tcols <- unlist(b$blocks[endo]); xcols <- unlist(b$blocks[exo])
  ord <- c(); rem <- seq_len(J)
  while (length(rem)) { nx <- rem[vapply(rem, function(j) all(which(b$P[, j] == 1) %in% ord), TRUE)]; if (!length(nx)) break; ord <- c(ord, nx); rem <- setdiff(rem, nx) }
  set.seed(2026)
  se_pls <- matrix(0, reps, length(tcols)); se_lm <- se_pls; se_naive <- se_pls; ae_pls <- se_pls; ae_lm <- se_pls
  for (r in seq_len(reps)) {
    fold <- sample(rep(seq_len(k), length.out = b$n))
    for (f in seq_len(k)) {
      tr <- fold != f; te <- !tr
      e <- tryCatch(pls_estimate(b$X[tr, , drop = FALSE], b, plsc = plsc), error = function(err) NULL)
      if (is.null(e)) next
      Zte <- sweep(sweep(b$X[te, , drop = FALSE], 2, e$mu), 2, e$sd, "/")
      Yh <- matrix(0, sum(te), J)
      for (j in ord) {
        if (j %in% exo) Yh[, j] <- Zte[, b$blocks[[j]], drop = FALSE] %*% e$wt[[j]]
        else { pr <- which(b$P[, j] == 1); Yh[, j] <- Yh[, pr, drop = FALSE] %*% e$B[pr, j] }
      }
      for (m in seq_along(tcols)) {
        col <- tcols[m]; j <- which(vapply(b$blocks, function(bb) col %in% bb, TRUE))
        lam <- e$load[[j]][match(col, b$blocks[[j]])]
        yhat <- e$mu[col] + e$sd[col] * lam * Yh[, j]
        y <- b$X[te, col]
        Xtr <- cbind(1, b$X[tr, xcols, drop = FALSE]); cf <- tryCatch(qr.coef(qr(Xtr), b$X[tr, col]), error = function(err) NULL)
        cf[is.na(cf)] <- 0
        ylm <- cbind(1, b$X[te, xcols, drop = FALSE]) %*% cf
        se_pls[r, m] <- se_pls[r, m] + sum((y - yhat)^2); se_lm[r, m] <- se_lm[r, m] + sum((y - ylm)^2)
        se_naive[r, m] <- se_naive[r, m] + sum((y - mean(b$X[tr, col]))^2)
        ae_pls[r, m] <- ae_pls[r, m] + sum(abs(y - yhat)); ae_lm[r, m] <- ae_lm[r, m] + sum(abs(y - ylm))
      }
    }
  }
  res <- data.frame(col = tcols,
    q2 = 1 - colMeans(se_pls) / colMeans(se_naive),
    rmse_pls = colMeans(sqrt(se_pls / b$n)), rmse_lm = colMeans(sqrt(se_lm / b$n)),
    mae_pls = colMeans(ae_pls / b$n), mae_lm = colMeans(ae_lm / b$n))
  PLS_CACHE[[key]] <- res
  res
}

# 各題的平均數、標準差（原始量尺）
pls_item_desc <- function(b, col) c(m = wmean(b$X[, col], b$w), s = wsd(b$X[, col], b$w))

# ======================================================================
# PLS-SEM 表格
# ======================================================================
pls_tables <- function(models, r, ctx, o) {
  eqs <- Filter(function(e) length(e$dv) && length(e$iv), models)
  if (!length(eqs)) return(list())
  ttl <- "PLS-SEM"
  b <- pls_build(ctx, eqs, o$pls_modes %||% list(), o$pls_missing %||% "listwise")
  if (!is.null(b$error)) return(msg_table(ttl, b$error))
  if (!length(b$edges)) return(msg_table(ttl, T_("請至少設定一條路徑。")))
  if (!all(b$keep)) return(msg_table(ttl, T_("有變項無法放入模型（例如類別變項只有一組），請檢查路徑。")))
  if (b$n < 30) return(msg_table(ttl, sprintf(T_("有效樣本只有 %d 人，無法估計。"), b$n)))
  plsc <- isTRUE(o$pls_plsc)
  est <- pls_estimate(b$X, b, w = b$w, plsc = plsc)
  if (is.null(est)) return(msg_table(ttl, T_("有題目的變異數為 0，無法估計。")))
  if (!est$conv) return(msg_table(ttl, T_("PLS 演算法沒有收斂（300 次疊代），請檢查模型。")))
  nb <- as.integer(o$pls_boot %||% 5000)
  bt <- pls_boot(b, est, nb, plsc)
  d <- ctx$opts$d; mg <- ctx$opts$marginal
  J <- length(b$blocks); ordc <- order(unlist(b$blocks))
  colpos <- function(col) match(col, unlist(b$blocks)[ordc])
  meth <- if (plsc) T_("一致性 PLS（PLSc；Dijkstra & Henseler, 2015）") else T_("PLS 路徑模型演算法（路徑加權法）")
  wnote <- if (!is.null(ctx$w)) sprintf(T_("採加權 PLS（WPLS；Becker & Ismail, 2016），權數變項：%s。"), ctx$nm_weight)
  mnote <- if (b$missing == "mean") sprintf(T_("遺漏值以題目平均數插補（共 %d 個值），平均數插補會低估變異。"), b$n_imp)
           else sprintf(T_("遺漏值採完全資料（有效樣本 %d 人）。"), b$n)
  bnote <- sprintf(T_("顯著性以 Bootstrap 重抽 %s 次估計（百分位數法 95%% 信賴區間）。"), format(nb, big.mark = ","))
  out <- list()

  # ---- 反映性構面 ----
  refl <- which(b$modes == "A" & b$is_comp)
  rel <- list()
  if (length(refl)) {
    rows <- list(); merges <- list(); seps <- integer(); rr <- 0; lowl <- FALSE
    for (j in refl) {
      cols <- b$blocks[[j]]; lam <- est$load[[j]]
      R <- est$S[[j]]; k <- length(cols); rbar <- mean(R[upper.tri(R)])
      alpha <- k * rbar / (1 + (k - 1) * rbar)
      cr <- sum(lam)^2 / (sum(lam)^2 + sum(1 - lam^2)); ave <- mean(lam^2)
      rel[[b$cnames[j]]] <- c(alpha = alpha, rhoA = est$rhoA[j], cr = cr, ave = ave)
      if (any(lam < .708)) lowl <- TRUE
      for (m in seq_along(cols)) {
        ds <- pls_item_desc(b, cols[m])
        lt <- boot_stats(lam[m], bt$lds[, colpos(cols[m])])
        rows[[length(rows) + 1]] <- c(b$clab[[j]], b$ilab[[cols[m]]], fmt(ds[["m"]], d), fmt(ds[["s"]], d),
          paste0(fmt(lam[m], d, FALSE), stars(lt$p, mg)), fmt(lt$t, d),
          if (m == 1) c(fmt(alpha, d, FALSE), fmt(est$rhoA[j], d, FALSE), fmt(cr, d, FALSE), fmt(ave, d, FALSE)) else rep("", 4))
      }
      idx <- rr + seq_along(cols)
      merges <- c(merges, lapply(7:10, function(jj) list(i = idx, j = jj)))
      rr <- rr + k; seps <- c(seps, rr)
    }
    df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
    notes <- c(T_("負荷量建議 ≥ .708；Cronbach's α、ρA、CR（ρC）建議介於 .70 至 .95；AVE 建議 ≥ .50（Hair et al., 2022）。"),
               if (lowl) T_("有題目的負荷量低於 .708；負荷量介於 .40 至 .708 的題目，刪除後能提高 CR 或 AVE 時才考慮刪除。"),
               if (plsc) T_("負荷量為一致性 PLS 校正後的值。"), mnote, wnote, bnote, star_note(mg))
    out <- c(out, list(apa_table(T_("反映性構面的測量模型"), df,
      labels = c(T_("構面"), T_("題目"), "<i>M</i>", "<i>SD</i>", T_("負荷量"), "<i>t</i>", "α", "ρA", "CR", "AVE"),
      seps = utils::head(seps, -1), merge_v = 1, merges = merges, left = 1:2, notes = notes,
      writeup = {
        L <- unlist(lapply(refl, function(j) est$load[[j]])); R <- do.call(rbind, rel)
        ok <- all(R[, "cr"] >= .70) && all(R[, "ave"] >= .50)
        wu_par(sprintf(T_("反映性構面的測量模型如{TAB}所示。各題的負荷量%s%s；各構面的 Cronbach's α %s，ρA %s，組合信度（CR）%s，平均變異萃取量（AVE）%s。"),
                       wu_range(L, d), if (any(L < .708)) sprintf(T_("，其中 %d 題低於 .708"), sum(L < .708)) else T_("，皆高於 .708"),
                       wu_range(R[, "alpha"], d), wu_range(R[, "rhoA"], d), wu_range(R[, "cr"], d), wu_range(R[, "ave"], d)),
               if (ok) T_("各項指標皆符合 Hair 等人（2022）的建議，顯示具有良好的信度與收斂效度。") else T_("部分指標未達 Hair 等人（2022）的建議值，信度或收斂效度稍嫌不足。"))
      })))
  }

  # ---- 形成性構面 ----
  form <- which(b$modes == "B" & b$is_comp)
  if (length(form)) {
    rows <- list(); seps <- integer(); rr <- 0; anydel <- FALSE
    for (j in form) {
      cols <- b$blocks[[j]]; S <- est$S[[j]]
      vif <- tryCatch(diag(solve(S)), error = function(e) rep(NA_real_, length(cols)))
      for (m in seq_along(cols)) {
        ds <- pls_item_desc(b, cols[m])
        ws <- boot_stats(est$wt[[j]][m], bt$wts[, colpos(cols[m])])
        ls <- boot_stats(est$load[[j]][m], bt$lds[, colpos(cols[m])])
        wsig <- ws$lo > 0 || ws$hi < 0
        verdict <- if (wsig) T_("保留") else if (est$load[[j]][m] >= .5) T_("保留（負荷量 ≥ .50）")
                   else if (ls$p < .05) T_("考慮刪除") else T_("建議刪除")
        if (verdict %in% c(T_("考慮刪除"), T_("建議刪除"))) anydel <- TRUE
        rows[[length(rows) + 1]] <- c(b$clab[[j]], b$ilab[[cols[m]]], fmt(ds[["m"]], d), fmt(ds[["s"]], d),
          paste0(fmt(est$wt[[j]][m], d), stars(ws$p, mg)), fmt(ws$t, d), sprintf("[%s, %s]", fmt(ws$lo, d), fmt(ws$hi, d)),
          paste0(fmt(est$load[[j]][m], d, FALSE), stars(ls$p, mg)), fmt(vif[m], d), verdict)
      }
      rr <- rr + length(cols); seps <- c(seps, rr)
    }
    df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
    notes <- c(T_("形成性構面不適用 α、CR、AVE；以題目的共線性（VIF 建議 < 3，最多 < 5）與外部權重的顯著性評估。"),
               T_("判斷依 Hair 等人（2022）：外部權重顯著者保留；不顯著但外部負荷量 ≥ .50 者具絕對重要性，仍保留；負荷量 < .50 但顯著者考慮刪除；兩者皆不顯著者建議刪除。有理論依據時仍可保留（Cenfetelli & Bassellier, 2009）。"),
               if (anydel) T_("刪除題目後請重新執行分析。"), mnote, wnote, bnote, star_note(mg))
    out <- c(out, list(apa_table(T_("形成性構面的測量模型"), df,
      labels = c(T_("構面"), T_("題目"), "<i>M</i>", "<i>SD</i>", T_("外部權重"), "<i>t</i>", "95% CI", T_("外部負荷量"), "VIF", T_("判斷")),
      seps = utils::head(seps, -1), merge_v = 1, left = c(1:2, 10), notes = notes)))
  }

  # ---- 區別效度（反映性、多題構面） ----
  if (length(refl) >= 2) {
    k <- length(refl); dd <- scale(b$X); M <- matrix("", k, k); fl_bad <- FALSE; ht_bad <- FALSE
    Rall <- if (is.null(b$w)) stats::cor(b$X) else stats::cov.wt(b$X, wt = b$w, cor = TRUE)$cor
    htmt <- function(a, c) {
      ia <- b$blocks[[a]]; ic <- b$blocks[[c]]
      mono <- function(ii) { m <- Rall[ii, ii]; mean(m[upper.tri(m)]) }
      mean(Rall[ia, ic]) / sqrt(mono(ia) * mono(ic))
    }
    for (i in seq_len(k)) for (j in seq_len(k)) {
      a <- refl[i]; c <- refl[j]
      if (i == j) M[i, j] <- paste0("<b>", fmt(sqrt(rel[[b$cnames[a]]][["ave"]]), d, FALSE), "</b>")
      else if (i > j) {
        rr <- est$Cuse[a, c]; M[i, j] <- fmt(rr, d, FALSE)
        if (abs(rr) > min(sqrt(rel[[b$cnames[a]]][["ave"]]), sqrt(rel[[b$cnames[c]]][["ave"]]))) fl_bad <- TRUE
      } else { h <- htmt(a, c); M[i, j] <- fmt(h, d, FALSE); if (h >= .85) ht_bad <- TRUE }
    }
    df <- data.frame(a = paste0(seq_len(k), ". ", b$clab[refl]), M, stringsAsFactors = FALSE)
    out <- c(out, list(apa_table(T_("區別效度"), df, labels = c(T_("構面"), as.character(seq_len(k))),
      notes = c(T_("對角線粗體為 AVE 的平方根；下三角為構面間的相關係數（Fornell–Larcker 準則）；上三角為 HTMT 值。"),
                T_("HTMT 建議 < .85（構念相近時 < .90；Henseler et al., 2015）；AVE 的平方根應大於該構面與其他構面的相關（Fornell & Larcker, 1981）。"),
                if (fl_bad || ht_bad) sprintf(T_("有構面組合未達%s標準，區別效度可能不足。"), paste(c(if (fl_bad) "Fornell–Larcker", if (ht_bad) "HTMT"), collapse = T_("與"))),
                T_("只列出反映性的多題構面。")))))
  }

  # ---- 結構模型：路徑係數 ----
  endo <- which(colSums(b$P) > 0)
  rows <- list(); edge_lab <- list(); wp <- list()
  for (k in seq_along(bt$pidx)) {
    pi <- bt$pidx[k]; fr <- (pi - 1) %% J + 1; to <- (pi - 1) %/% J + 1
    st <- boot_stats(est$B[fr, to], bt$paths[, k])
    pred <- which(b$P[, to] == 1)
    vif <- if (length(pred) > 1) diag(solve(est$Cuse[pred, pred]))[match(fr, pred)] else 1
    r2ex <- if (length(pred) > 1) pls_paths(est$Cuse[c(setdiff(pred, fr), to), c(setdiff(pred, fr), to)],
                                           rbind(cbind(matrix(0, length(pred) - 1, length(pred) - 1), 1), 0))$r2[length(pred)] else 0
    f2 <- (est$r2[to] - r2ex) / (1 - est$r2[to])
    rows[[k]] <- list(to = to, v = c(paste(b$clab[[fr]], "→", b$clab[[to]]), paste0(fmt(est$B[fr, to], d, FALSE), stars(st$p, mg)), fmt(st$se, d, FALSE),
                     fmt(st$t, d), fmt_p(st$p), sprintf("[%s, %s]", fmt(st$lo, d, FALSE), fmt(st$hi, d, FALSE)), fmt(f2, d, FALSE), fmt(vif, d)))
    edge_lab[[k]] <- list(from = b$cnames[fr], to = b$cnames[to], label = paste0(fmt(est$B[fr, to], d, FALSE), stars(st$p, mg)))
    wp[[k]] <- list(fr = fr, to = to, b = est$B[fr, to], p = st$p, f2 = f2)
  }
  wq <- function(j) wu_q(b$clab[[j]])
  f2w <- function(f) if (f >= .35) T_("大") else if (f >= .15) T_("中") else if (f >= .02) T_("小") else T_("極小")
  sgp <- Filter(function(x) wu_sig(x$p), wp); nsp <- Filter(function(x) !wu_sig(x$p), wp)
  wu_pls <- wu_par(sprintf(T_("結構模型的路徑係數如{TAB}所示（Bootstrap 重抽 %s 次）。"), format(nb, big.mark = ",")),
    if (length(sgp)) wu_end(paste(vapply(sgp, function(x) wu_eff(wq(x$fr), wq(x$to), x$b,
      sprintf(T_("β = %s, %s, <i>f</i>² = %s，%s效果"), fmt(x$b, 2, FALSE), wu_p(x$p), fmt(x$f2, 2, FALSE), f2w(x$f2))), ""), collapse = T_("；")))
    else T_("各路徑皆未達顯著。"),
    if (length(sgp) && length(nsp)) sprintf(T_("%s的路徑則未達顯著。"), wu_and(vapply(nsp, function(x) sprintf("%s → %s", b$clab[[x$fr]], b$clab[[x$to]]), ""))) else "")
  rows <- rows[order(vapply(rows, `[[`, 0, "to"))]
  df <- as.data.frame(do.call(rbind, lapply(rows, `[[`, "v")), stringsAsFactors = FALSE)
  seps <- cumsum(table(factor(vapply(rows, `[[`, 0, "to"), levels = endo)))
  out <- c(out, list(apa_table(T_("結構模型路徑係數"), df,
    labels = c(T_("路徑"), "β", "<i>SE</i>", "<i>t</i>", "<i>p</i>", "95% CI", "<i>f</i>²", "VIF"),
    seps = utils::head(seps, -1), left = 1,
    notes = c(paste0(T_("β 為標準化路徑係數；"), if (plsc) T_("採一致性 PLS（PLSc）校正。") else T_("以 PLS 路徑模型演算法估計。")),
              T_("<i>f</i>² 為效果量：.02、.15、.35 分別為小、中、大效果（Cohen, 1988）；VIF 為構面間的共線性，建議 < 3（Hair et al., 2022）。"),
              mnote, wnote, bnote, star_note(mg)), writeup = wu_pls)))

  # ---- 解釋力與預測相關性 ----
  bf <- if (!isFALSE(o$pls_q2bf)) pls_blindfold(b, plsc)
  r2rows <- lapply(endo, function(j) {
    np <- sum(b$P[, j]); adj <- 1 - (1 - est$r2[j]) * (b$n - 1) / (b$n - np - 1)
    c(b$clab[[j]], fmt(est$r2[j], d, FALSE), fmt(adj, d, FALSE), if (!is.null(bf)) fmt(bf$q2[j], d, FALSE))
  })
  df <- as.data.frame(do.call(rbind, r2rows), stringsAsFactors = FALSE)
  out <- c(out, list(apa_table(T_("內生構面的解釋力與預測相關性"), df,
    labels = c(T_("內生構面"), "<i>R</i>²", T_("調整後 <i>R</i>²"), if (!is.null(bf)) "<i>Q</i>²"),
    notes = c(T_("<i>R</i>² 為 .75、.50、.25 分別表示解釋力高、中、低（Hair et al., 2022）。"),
              if (!is.null(bf)) sprintf(T_("<i>Q</i>² 以 blindfolding 法（省略距離 <i>D</i> = %d）計算交叉驗證重疊（cross-validated redundancy）；<i>Q</i>² > 0 表示具預測相關性，.02、.15、.35 分別為低、中、高（Stone, 1974; Geisser, 1974）。"), bf$D),
              mnote, wnote),
    writeup = wu_par(sprintf(T_("內生構面的解釋力如{TAB}所示：%s。"), wu_and(vapply(endo, function(j) {
      r2 <- est$r2[j]; lv <- if (r2 >= .75) T_("高") else if (r2 >= .50) T_("中") else if (r2 >= .25) T_("低") else T_("偏低")
      sprintf(T_("%s的 <i>R</i>² 為 %s（解釋力%s）"), wu_q(b$clab[[j]]), fmt(r2, d, FALSE), lv) }, ""))),
      if (!is.null(bf)) sprintf(T_("各內生構面的 <i>Q</i>² %s，%s。"), wu_range(bf$q2[endo], d), if (all(bf$q2[endo] > 0)) T_("皆大於 0，具有預測相關性") else T_("部分不大於 0，預測相關性不足")) else ""))))

  # ---- 間接效果 ----
  if (length(bt$ind)) {
    rows <- list(); wind <- list()
    for (k in seq_along(bt$ind)) {
      p <- bt$ind[[k]]; fr <- p[1]; to <- p[length(p)]
      val <- pls_ind_vals(est$B, list(p)); st <- boot_stats(val, bt$inds[, k])
      isig <- st$lo > 0 || st$hi < 0
      dk <- which(bt$pidx == (to - 1) * J + fr)
      if (length(dk)) {
        ds <- boot_stats(est$B[fr, to], bt$paths[, dk]); dsig <- ds$lo > 0 || ds$hi < 0
        dtxt <- paste0(fmt(est$B[fr, to], d, FALSE), stars(ds$p, mg))
        type <- if (isig && dsig) (if (sign(val) == sign(est$B[fr, to])) T_("互補型部分中介") else T_("競爭型部分中介"))
                else if (isig) T_("完全中介（僅間接效果）") else if (dsig) T_("無中介（僅直接效果）") else T_("無效果")
      } else { dtxt <- "—"; type <- if (isig) T_("間接效果顯著（未設定直接路徑）") else T_("間接效果不顯著") }
      rows[[k]] <- c(paste(b$clab[p], collapse = " → "), paste0(fmt(val, d, FALSE), stars(st$p, mg)), fmt(st$se, d, FALSE), fmt(st$t, d),
                     sprintf("[%s, %s]", fmt(st$lo, d, FALSE), fmt(st$hi, d, FALSE)), dtxt, type)
      wind[[k]] <- sprintf(T_("%s的間接效果為 %s（95%% CI [%s, %s]），屬%s"), paste(b$clab[p], collapse = " → "), fmt(val, d, FALSE),
                           fmt(st$lo, d, FALSE), fmt(st$hi, d, FALSE), type)
    }
    df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
    out <- c(out, list(apa_table(T_("間接效果分析"), df,
      labels = c(T_("路徑"), T_("間接效果"), "<i>SE</i>", "<i>t</i>", "95% CI", T_("直接效果"), T_("中介類型")), left = c(1, 7),
      notes = c(T_("間接效果為各段標準化路徑係數相乘；95% 信賴區間不包含 0 表示顯著。"),
                T_("中介類型依 Zhao 等人（2010）判斷；直接效果為同一起點到終點的直接路徑。"), bnote, star_note(mg)),
      writeup = wu_par(T_("間接效果分析如{TAB}所示。"), wu_end(paste(unlist(wind), collapse = T_("；"))), T_("中介類型依 Zhao 等人（2010）判斷。")))))
  }

  # ---- PLSpredict ----
  if (!isFALSE(o$pls_q2pred)) {
    pp <- pls_predict(b, plsc)
    better <- sum(pp$rmse_pls < pp$rmse_lm); tot <- nrow(pp)
    verdict <- if (any(pp$q2 <= 0)) T_("有題目的 <i>Q</i>²predict ≤ 0，模型缺乏預測力") else
      if (better == tot) T_("所有題目的 PLS 預測誤差都小於線性迴歸，預測力高") else
      if (better > tot / 2) T_("多數題目的 PLS 預測誤差小於線性迴歸，預測力中等") else
      if (better > 0) T_("少數題目的 PLS 預測誤差小於線性迴歸，預測力低") else T_("所有題目的 PLS 預測誤差都大於線性迴歸，缺乏預測力")
    df <- data.frame(
      a = vapply(pp$col, function(cl) { j <- which(vapply(b$blocks, function(bb) cl %in% bb, TRUE)); b$clab[[j]] }, ""),
      i = vapply(pp$col, function(cl) b$ilab[[cl]], ""),
      q = fmt(pp$q2, d, FALSE), r1 = fmt(pp$rmse_pls, d), r2 = fmt(pp$rmse_lm, d), df = fmt(pp$rmse_pls - pp$rmse_lm, d),
      m1 = fmt(pp$mae_pls, d), m2 = fmt(pp$mae_lm, d), stringsAsFactors = FALSE)
    out <- c(out, list(apa_table(T_("PLSpredict 預測力評估"), df,
      labels = c(T_("構面"), T_("題目"), "<i>Q</i>²predict", "PLS", "LM", T_("差異"), "PLS", "LM"),
      top = list(list(values = c(T_("構面"), T_("題目"), "<i>Q</i>²predict", "RMSE", "MAE"), widths = c(1, 1, 1, 3, 2))),
      merge_v = 1, left = 1:2,
      notes = c(T_("以 10 折交叉驗證重複 10 次，預測內生構面的各題目（Shmueli et al., 2016, 2019）；LM 為以外生構面所有題目預測的線性迴歸基準。"),
                paste0(T_("判斷："), verdict, T_("（Shmueli et al., 2019）。預測誤差分布偏態明顯時，改看 MAE。")),
                if (!is.null(ctx$w)) T_("預測力評估未使用加權。")))))
  }

  # ---- 共同方法變異：完全共線性 VIF（Kock, 2015） ----
  if (isTRUE(o$pls_cmv) || isTRUE(ctx$opts$inc_cmv)) {
    keepc <- which(b$is_comp | colSums(b$P) > 0 | rowSums(b$P) > 0)
    if (length(keepc) >= 2) out <- c(out, pls_full_vif(est$Y[, keepc, drop = FALSE], b$clab[keepc], ctx))
  }

  # ---- 路徑圖 ----
  nodes <- data.frame(id = b$cnames, label = b$clab, shape = ifelse(b$is_comp, "ellipse", "rect"),
                      r2 = ifelse(seq_len(J) %in% endo, paste0("<i>R</i>² = ", fmt(est$r2, d, FALSE)), ""), stringsAsFactors = FALSE)
  ed <- do.call(rbind, lapply(edge_lab, function(e) data.frame(from = e$from, to = e$to, label = e$label, dashed = FALSE, stringsAsFactors = FALSE)))
  out <- c(out, list(apa_figure(T_("PLS-SEM 結構模型"), "path", list(nodes = nodes, edges = ed),
    notes = c(T_("橢圓為構面，長方形為單題的觀察變項；線上數字為標準化路徑係數。"), star_note(mg)))))
  out
}
