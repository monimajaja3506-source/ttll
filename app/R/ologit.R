# 序位邏輯斯迴歸（比例勝算模型）
# 未加權：MASS::polr；加權：survey::svyolr（設計基礎標準誤）
# 穩健標準誤：以分數函數自行計算 Huber–White（HC1）或叢集穩健（CR1）

# 依變項：依數值排序的類別（至少 3 類）
olog_y <- function(dv, ctx) {
  x <- ctx$dat[[dv]]
  lv <- var_levels(x, dv, ctx$meta)
  if (nrow(lv) < 3) return(list(error = sprintf(T_("「%s」少於 3 個類別，請改用邏輯斯迴歸。"), lab(dv, ctx))))
  if (nrow(lv) > 10) return(list(error = sprintf(T_("「%s」有 %d 個不同的值，類別太多，較適合當連續變項做線性迴歸。"), lab(dv, ctx), nrow(lv))))
  list(y = factor(as.character(x), levels = lv$value, ordered = TRUE), labels = lv$label)
}

# 每位受訪者的分數向量（對 β 與切點），用於穩健標準誤
olog_scores <- function(X, yi, beta, zeta) {
  eta <- drop(X %*% beta); J <- length(zeta) + 1
  th <- c(-Inf, zeta, Inf)
  a <- th[yi + 1] - eta; b <- th[yi] - eta
  Fa <- stats::plogis(a); Fb <- stats::plogis(b); fa <- stats::dlogis(a); fb <- stats::dlogis(b)
  pr <- pmax(Fa - Fb, 1e-12)
  sb <- -X * ((fa - fb) / pr)
  sz <- matrix(0, nrow(X), J - 1)
  for (j in seq_len(J - 1)) sz[, j] <- (yi == j) * fa / pr - (yi == j + 1) * fb / pr
  cbind(sb, sz)
}

# 期望資訊矩陣（Fisher 資訊）的反矩陣：SPSS PLUM 的標準誤以此計算
# （MASS::polr 用觀察資訊，兩者在大樣本下相同，但小數第三位可能不同）
olog_evcov <- function(X, beta, zeta, Vnames) {
  eta <- drop(X %*% beta); m <- length(zeta); k <- ncol(X)
  f <- sapply(zeta, function(z) stats::dlogis(z - eta)); Fc <- sapply(zeta, function(z) stats::plogis(z - eta))
  f <- cbind(0, matrix(f, ncol = m), 0); Fc <- cbind(0, matrix(Fc, ncol = m), 1)
  I <- matrix(0, k + m, k + m)
  for (j in seq_len(m + 1)) {
    pj <- pmax(Fc[, j + 1] - Fc[, j], 1e-12)
    D <- cbind(-X * (f[, j + 1] - f[, j]), matrix(0, nrow(X), m))
    if (j <= m) D[, k + j] <- f[, j + 1]
    if (j > 1) D[, k + j - 1] <- -f[, j]
    I <- I + crossprod(D, D / pj)
  }
  V <- tryCatch(solve(I), error = function(e) NULL)
  if (!is.null(V)) dimnames(V) <- list(Vnames, Vnames)
  V
}

# SPSS 的平行線檢定（概似比）：比例勝算模型與各切點有不同斜率的一般模型比較 −2LL
olog_general_lr <- function(X, yi, beta, zeta, ll1) {
  m <- length(zeta); k <- ncol(X)
  nll <- function(par) {
    th <- par[seq_len(m)]; B <- matrix(par[-seq_len(m)], k, m)
    Fc <- cbind(0, stats::plogis(matrix(th, nrow(X), m, byrow = TRUE) - X %*% B), 1)
    -sum(log(pmax(Fc[cbind(seq_along(yi), yi + 1)] - Fc[cbind(seq_along(yi), yi)], 1e-12)))
  }
  o <- tryCatch(stats::optim(c(zeta, rep(beta, m)), nll, method = "BFGS", control = list(maxit = 2000, reltol = 1e-12)),
                error = function(e) NULL)
  if (is.null(o) || o$convergence != 0) return(NULL)
  chi <- max(0, 2 * (-o$value - ll1)); dfv <- k * (m - 1)
  c(chi, dfv, stats::pchisq(chi, dfv, lower.tail = FALSE))
}

fit_ologit <- function(spec, ctx) {
  if (!length(spec$dv) || !length(c(spec$iv, spec$ctrl))) return(NULL)
  dv <- spec$dv[1]
  yy <- olog_y(dv, ctx); if (!is.null(yy$error)) return(yy)
  preds <- c(spec$iv, spec$ctrl)
  ex <- lapply(preds, function(v) expand_var(ctx$dat[[v]], v, get_type(v, ctx), ctx$meta))
  X <- do.call(cbind, lapply(ex, `[[`, "X"))
  rows <- do.call(rbind, Map(function(e, v) cbind(e$rows, var = v, section = if (v %in% spec$iv) T_("自變項") else T_("控制變項")), ex, preds))
  keys <- names(X); safe <- paste0("x", seq_along(keys)); names(X) <- safe
  dd <- data.frame(y = yy$y, X)
  if (!is.null(ctx$w)) dd$.w <- ctx$w
  cl_var <- ctx$opts$cluster
  if (length(cl_var) && nzchar(cl_var[1])) dd$.cl <- as.character(ctx$dat[[cl_var[1]]])
  if (length(spec$sample_vars)) dd <- dd[stats::complete.cases(ctx$dat[, spec$sample_vars, drop = FALSE]), , drop = FALSE]
  dd <- dd[stats::complete.cases(dd), , drop = FALSE]
  dd$y <- droplevels(dd$y)
  keep <- vapply(safe, function(s) stats::var(dd[[s]]) > 0, logical(1)); safe <- safe[keep]; keys <- keys[keep]
  n <- nrow(dd); J <- nlevels(dd$y)
  if (J < 3) return(list(error = T_("有效樣本中依變項少於 3 個類別。")))
  if (n <= length(safe) + J || !length(safe)) return(list(error = T_("有效樣本數不足，無法估計模型。")))
  ylabs <- yy$labels[match(levels(dd$y), levels(yy$y))]
  fml <- stats::as.formula(paste("y ~", paste(safe, collapse = " + ")))
  w <- ctx$w
  se_type <- if (".cl" %in% names(dd)) "cluster" else (ctx$opts$se %||% "classic")
  info <- list(N = n, J = J, k = length(safe))
  if (is.null(w)) {
    # 收斂標準設嚴一些（預設會讓切點在小數第三位與 SPSS 不同）
    fit <- tryCatch(MASS::polr(fml, data = dd, method = "logistic", Hess = TRUE, control = list(reltol = 1e-12, maxit = 1000)),
                    error = function(e) tryCatch(MASS::polr(fml, data = dd, method = "logistic", Hess = TRUE), error = function(e2) e2))
    if (inherits(fit, "error")) return(list(error = paste(T_("模型無法估計："), conditionMessage(fit))))
    beta <- stats::coef(fit); zeta <- fit$zeta
    V <- stats::vcov(fit)
    if (se_type == "classic") {
      Ve <- olog_evcov(as.matrix(dd[, safe, drop = FALSE]), beta[safe], zeta, rownames(V))
      if (!is.null(Ve)) V <- Ve
    } else {
      Xm <- as.matrix(dd[, safe, drop = FALSE]); S <- olog_scores(Xm, as.integer(dd$y), beta, zeta)
      p <- ncol(S)
      if (se_type == "cluster") {
        U <- rowsum(S, dd$.cl); G <- nrow(U); meat <- crossprod(U) * G / (G - 1); info$G <- G
      } else meat <- crossprod(S) * n / (n - p)
      V <- V %*% meat %*% V; dimnames(V) <- dimnames(stats::vcov(fit))
    }
    ll1 <- as.numeric(stats::logLik(fit))
    ll0 <- as.numeric(stats::logLik(MASS::polr(y ~ 1, data = dd, method = "logistic")))
    info$m2ll <- -2 * ll1
    if (se_type == "classic") { info$chi <- 2 * (ll1 - ll0); info$chip <- stats::pchisq(info$chi, length(safe), lower.tail = FALSE) }
    else {
      b <- beta[safe]; W <- tryCatch(as.numeric(t(b) %*% solve(V[safe, safe], b)), error = function(e) NA)
      info$chi <- W; info$chip <- stats::pchisq(W, length(safe), lower.tail = FALSE); info$wald <- TRUE
    }
    cs <- 1 - exp(2 / n * (ll0 - ll1)); info$nk <- cs / (1 - exp(2 * ll0 / n)); info$mcf <- 1 - ll1 / ll0
  } else {
    des <- design_of(dd)
    fit <- tryCatch(suppressWarnings(survey::svyolr(fml, des, method = "logistic")), error = function(e) e)
    if (inherits(fit, "error")) return(list(error = paste(T_("模型無法估計："), conditionMessage(fit))))
    beta <- stats::coef(fit)[safe]; zeta <- fit$zeta
    V <- stats::vcov(fit)
    b <- beta; W <- tryCatch(as.numeric(t(b) %*% solve(V[safe, safe], b)), error = function(e) NA)
    info$chi <- W; info$chip <- stats::pchisq(W, length(safe), lower.tail = FALSE); info$wald <- TRUE
    se_type <- if (".cl" %in% names(dd)) "cluster" else "classic"
  }
  se <- sqrt(diag(V))
  z <- beta[safe] / se[safe]
  co <- data.frame(key = keys, B = unname(beta[safe]), SE = unname(se[safe]), p = unname(2 * stats::pnorm(-abs(z))), stringsAsFactors = FALSE)
  co$OR <- exp(co$B); co$beta <- NA; co$vif <- NA
  co$lo <- co$B - stats::qnorm(.975) * co$SE; co$hi <- co$B + stats::qnorm(.975) * co$SE
  zn <- names(zeta)
  cut <- data.frame(label = paste0(ylabs[-J], T_("｜"), ylabs[-1]), B = unname(zeta), SE = unname(se[zn]), stringsAsFactors = FALSE)
  info$se_type <- se_type
  list(co = co, cut = cut, rows = rows, info = info, dv_lab = lab(dv, ctx), ylabs = ylabs,
       dd = dd, safe = safe, keys = keys, beta = beta[safe], zeta = zeta, V = V, w = w)
}

ologit_table <- function(models, ctx, title = NULL) {
  fits <- lapply(models, fit_ologit, ctx = ctx)
  errs <- unlist(lapply(fits, function(f) f$error))
  fits <- Filter(function(f) !is.null(f) && is.null(f$error), fits)
  if (!length(fits)) return(if (length(errs)) msg_table(T_("序位邏輯斯迴歸分析"), errs[1]) else list())
  d <- ctx$opts$d; mg <- ctx$opts$marginal; o <- ctx$opts
  stats_cols <- c(if (!isFALSE(o$show_b)) c("B", "SE"), if (isTRUE(o$show_or)) "OR")
  if (!length(stats_cols)) stats_cols <- c("B", "SE")
  if (isTRUE(o$show_ci)) stats_cols <- c(stats_cols, "ci")
  ci_or <- "OR" %in% stats_cols
  star_on <- intersect(c("B", "OR"), stats_cols)[1]
  ns <- length(stats_cols); M <- length(fits)
  stat_lab <- c(B = "<i>B</i>", SE = "<i>SE</i>", OR = "Exp(<i>B</i>)", ci = "95% CI")
  allrows <- do.call(rbind, lapply(fits, `[[`, "rows"))
  allrows <- allrows[!duplicated(allrows$key), ]
  allrows <- rbind(allrows[allrows$section == T_("控制變項"), ], allrows[allrows$section == T_("自變項"), ])
  cell <- function(f, key, s) {
    r <- f$co[f$co$key == key, ]
    if (!nrow(r)) return("")
    switch(s, B = paste0(fmt(r$B, d), if (star_on == "B") stars(r$p, mg) else ""), SE = fmt(r$SE, d),
           OR = paste0(fmt(r$OR, d), if (star_on == "OR") stars(r$p, mg) else ""), ci = ci_txt(r$lo, r$hi, d, ci_or))
  }
  body <- lapply(seq_len(nrow(allrows)), function(i) {
    rr <- allrows[i, ]
    c(rr$section, rr$label, unlist(lapply(fits, function(f) if (rr$header) rep("", ns) else vapply(stats_cols, function(s) cell(f, rr$key, s), ""))))
  })
  # 切點：同一個依變項才會對齊
  cuts <- unique(unlist(lapply(fits, function(f) f$cut$label)))
  cut_rows <- lapply(cuts, function(cl) c(T_("切點"), cl, unlist(lapply(fits, function(f) {
    r <- f$cut[f$cut$label == cl, ]
    if (!nrow(r)) return(rep("", ns))
    vapply(stats_cols, function(s) switch(s, B = fmt(r$B, d), SE = fmt(r$SE, d), ""), "")
  }))))
  wtd <- !is.null(ctx$w)
  one <- function(vals) unlist(lapply(vals, function(v) c(v, rep("", ns - 1))))
  hier <- isTRUE(o$show_delta) && M > 1 && !wtd
  dchi <- function(i) {
    if (i == 1) return("")
    chi <- fits[[i - 1]]$info$m2ll - fits[[i]]$info$m2ll; q <- fits[[i]]$info$k - fits[[i - 1]]$info$k
    if (q <= 0) return("")
    paste0(fmt(chi, d), stars(stats::pchisq(chi, q, lower.tail = FALSE), mg), T_("（"), q, T_("）"))
  }
  info_rows <- Filter(Negate(is.null), list(
    c(T_("模型資訊"), "<i>N</i>", one(lapply(fits, function(f) as.character(f$info$N)))),
    if (!wtd) c(T_("模型資訊"), "−2LL", one(lapply(fits, function(f) fmt(f$info$m2ll, d)))),
    if (hier) c(T_("模型資訊"), T_("Δχ²（Δ<i>df</i>）"), one(lapply(seq_len(M), dchi))),
    c(T_("模型資訊"), if (isTRUE(fits[[1]]$info$wald)) "Wald χ²" else T_("模型 χ²"), one(lapply(fits, function(f) paste0(fmt(f$info$chi, d), stars(f$info$chip, mg))))),
    if (!wtd) c(T_("模型資訊"), "Nagelkerke <i>R</i>²", one(lapply(fits, function(f) fmt(f$info$nk, d, FALSE)))),
    if (hier) c(T_("模型資訊"), "Δ Nagelkerke <i>R</i>²", one(lapply(seq_len(M), function(i) if (i == 1) "" else fmt(fits[[i]]$info$nk - fits[[i - 1]]$info$nk, d, FALSE)))),
    if (!wtd) c(T_("模型資訊"), "McFadden <i>R</i>²", one(lapply(fits, function(f) fmt(f$info$mcf, d, FALSE))))))
  mat <- rbind(do.call(rbind, body), do.call(rbind, cut_rows), do.call(rbind, info_rows))
  df <- as.data.frame(mat, stringsAsFactors = FALSE)
  nb <- length(body); nc <- length(cut_rows)
  merges <- list()
  if (ns > 1) for (k in seq_along(info_rows)) for (m in seq_len(M)) merges[[length(merges) + 1]] <- list(i = nb + nc + k, j = 2 + (m - 1) * ns + 1:ns)
  dvl <- vapply(fits, `[[`, "", "dv_lab"); rl <- rle(dvl)
  top1 <- list(values = c(T_("變項"), paste0(T_("依變項："), rl$values)), widths = c(2, rl$lengths * ns))
  top2 <- list(values = c(T_("變項"), paste0(T_("模型"), if (identical(cur_lang(), "en")) " " else "", zh_num(seq_len(M)))), widths = c(2, rep(ns, M)))
  st <- fits[[1]]$info$se_type
  notes <- c(sprintf(T_("依變項類別由低到高：%s。表中數值為%s；係數為正表示傾向較高的類別。"), paste(fits[[1]]$ylabs, collapse = T_("＜")),
                     paste(c(if ("B" %in% stats_cols) T_("對數勝算係數（<i>B</i>）"), if ("SE" %in% stats_cols) T_("標準誤（<i>SE</i>）"),
                             if ("OR" %in% stats_cols) T_("勝算比（Exp(<i>B</i>)）"),
                             if ("ci" %in% stats_cols) (if (ci_or) T_("Exp(<i>B</i>) 的 95% 信賴區間（95% CI）") else T_("<i>B</i> 的 95% 信賴區間（95% CI）"))), collapse = T_("、"))),
             T_("切點為累積對數勝算的門檻值（例如「A｜B」為 A 與 B 之間的切點）。"),
             weight_note(ctx),
             if (st == "cluster") sprintf(T_("標準誤為以「%s」為叢集的叢集穩健標準誤。"), lab(ctx$opts$cluster[1], ctx))
             else if (st %in% c("HC1", "HC3") && !wtd) T_("標準誤為穩健標準誤（Huber–White，HC1）；模型整體檢定為穩健 Wald 檢定。"),
             if (wtd) T_("加權分析的標準誤本身即為穩健標準誤；加權時無法計算 −2LL 與虛擬 <i>R</i>²。"),
             if (hier) T_("Δχ² 為與前一個模型比較的概似比檢定（−2LL 的差），Δ Nagelkerke <i>R</i>² 為與前一個模型相比的變化量；各模型使用相同樣本。")
             else if (isTRUE(o$show_delta) && wtd) T_("加權時無法計算概似比檢定，請比較各模型的 Wald χ²；各模型使用相同樣本。"),
             star_note(mg), errs)
  out <- list(apa_table(title %||% T_("序位邏輯斯迴歸分析模型"), df, labels = c(T_("變項"), T_("變項"), rep(stat_lab[stats_cols], M)), top = list(top1, top2),
                        seps = c(sum(allrows$section == T_("控制變項")), nb, nb + nc), merge_v = 1, merges = merges, left = 2, notes = notes,
                        hmerges = list(list(i = 1:3, j = 1:2)),
                        writeup = wu_reg(fits, allrows, ctx, "logistic", T_("序位邏輯斯迴歸分析結果如{TAB}所示（係數為正表示傾向較高的類別）。"))))
  last <- fits[[length(fits)]]
  c(out, brant_table(last, ctx), olog_prob_table(last, models[[length(models)]], ctx))
}

# ---- 平行線檢定（Brant, 1990）：依每個切點做二元邏輯斯，檢驗各係數是否相同 ----
brant_table <- function(f, ctx) {
  dd <- f$dd; J <- f$info$J; safe <- f$safe; d <- ctx$opts$d
  X <- cbind(1, as.matrix(dd[, safe, drop = FALSE])); k <- length(safe)
  w <- if (is.null(ctx$w)) rep(1, nrow(dd)) else dd$.w / mean(dd$.w)
  yi <- as.integer(dd$y)
  bs <- list(); pis <- list()
  for (j in seq_len(J - 1)) {
    z <- as.numeric(yi > j)
    g <- suppressWarnings(stats::glm.fit(X, z, weights = w, family = stats::binomial()))
    bs[[j]] <- g$coefficients; pis[[j]] <- g$fitted.values
  }
  if (any(vapply(bs, function(b) any(!is.finite(b)), TRUE))) return(list())
  # 各二元模型係數的共變數（Brant, 1990）
  m <- J - 1
  Xw <- function(v) crossprod(X, X * (w * v))
  inv <- lapply(seq_len(m), function(j) tryCatch(solve(Xw(pis[[j]] * (1 - pis[[j]]))), error = function(e) NULL))
  if (any(vapply(inv, is.null, TRUE))) return(list())
  P <- k + 1
  Vall <- matrix(0, m * P, m * P)
  for (j in seq_len(m)) for (l in j:m) {
    blk <- inv[[j]] %*% Xw(pis[[l]] - pis[[j]] * pis[[l]]) %*% inv[[l]]
    ij <- (j - 1) * P + seq_len(P); il <- (l - 1) * P + seq_len(P)
    Vall[ij, il] <- blk; Vall[il, ij] <- t(blk)
  }
  ball <- unlist(bs)
  # 只比較斜率（排除截距）
  idx_of <- function(vars) {
    D <- NULL
    for (j in 2:m) for (v in vars) {
      r <- numeric(m * P); r[v + 1] <- 1; r[(j - 1) * P + v + 1] <- -1; D <- rbind(D, r)
    }
    D
  }
  wald <- function(D) {
    db <- D %*% ball; S <- D %*% Vall %*% t(D)
    st <- tryCatch(as.numeric(t(db) %*% solve(S, db)), error = function(e) NA)
    c(st, nrow(D), stats::pchisq(st, nrow(D), lower.tail = FALSE))
  }
  res <- rbind(wald(idx_of(seq_len(k))), t(vapply(seq_len(k), function(v) wald(idx_of(v)), numeric(3))))
  labs <- c(T_("整體模型"), f$rows$label[match(f$keys, f$rows$key)])
  # 未加權時另列 SPSS 的平行線檢定（概似比檢定）
  lr <- if (is.null(ctx$w)) olog_general_lr(X[, -1, drop = FALSE], yi, f$beta, f$zeta, -f$info$m2ll / 2)
  if (!is.null(lr)) { res <- rbind(res[1, , drop = FALSE], lr, res[-1, , drop = FALSE])
                      labs <- c(labs[1], T_("整體模型（概似比檢定）"), labs[-1]) }
  df <- data.frame(a = labs, chi = paste0(fmt(res[, 1], d), stars(res[, 3], ctx$opts$marginal)), df = as.character(res[, 2]),
                   p = fmt_p(res[, 3]), r = ifelse(is.na(res[, 3]), "", ifelse(res[, 3] < .05, T_("不成立"), T_("成立"))), stringsAsFactors = FALSE)
  vr <- seq_len(nrow(df)) > (if (!is.null(lr)) 2 else 1)
  bad <- df$a[vr][res[vr, 3] < .05 & !is.na(res[vr, 3])]
  list(apa_table(T_("平行線檢定（Brant 檢定）"), df, labels = c(T_("變項"), "χ²", "<i>df</i>", "<i>p</i>", T_("比例勝算假設")), seps = if (!is.null(lr)) 2 else 1,
    notes = c(T_("依據最後一個模型檢定；<i>p</i> < .05 表示該變項在不同切點的效果不同，違反比例勝算假設。"),
              if (!is.null(lr)) T_("「整體模型」為 Brant（1990）Wald 檢定；「整體模型（概似比檢定）」比較比例勝算模型與各切點斜率不同的一般模型的 −2LL，即 SPSS 的平行線檢定。兩者結論不同時，宜保守解讀。"),
              if (length(bad)) sprintf(T_("違反假設的變項：%s；可考慮改用多項式邏輯斯迴歸，或將依變項合併為二分類。"), paste(bad, collapse = T_("、"))),
              if (!is.null(ctx$w)) T_("加權時為近似檢定。"), star_note(ctx$opts$marginal))))
}

# ---- 預測機率：各自變項在不同水準時落在每個類別的機率（其他變項固定在平均數） ----
olog_prob_table <- function(f, spec, ctx) {
  ivs <- spec$iv
  if (!length(ivs)) return(list())
  d <- ctx$opts$d; dd <- f$dd; safe <- f$safe; keys <- f$keys
  w <- if (is.null(ctx$w)) rep(1, nrow(dd)) else dd$.w
  base <- vapply(safe, function(s) sum(dd[[s]] * w) / sum(w), 0)
  prob <- function(x) { eta <- sum(f$beta * x); cp <- stats::plogis(f$zeta - eta); diff(c(0, cp, 1)) }
  rows <- list(); seps <- integer(); r <- 0
  for (v in ivs) {
    kv <- safe[keys == v | startsWith(keys, paste0(v, "::"))]
    if (!length(kv)) next
    t <- get_type(v, ctx)
    if (identical(t, "cont")) {
      m <- base[kv]; s <- sqrt(sum(w * (dd[[kv]] - m)^2) / sum(w))
      lv <- c(m - s, m, m + s); ll <- c(T_("低（平均數 − 1 個標準差）"), T_("平均數"), T_("高（平均數 + 1 個標準差）"))
      pts <- lapply(lv, function(val) { x <- base; x[kv] <- val; x })
    } else {
      lvl <- var_levels(ctx$dat[[v]], v, ctx$meta)
      ll <- lvl$label
      pts <- lapply(lvl$value, function(val) { x <- base; x[kv] <- 0; k2 <- safe[keys == paste0(v, "::", val)]; if (length(k2)) x[k2] <- 1; x })
    }
    pr <- t(vapply(pts, prob, numeric(f$info$J)))
    rows[[v]] <- data.frame(a = lab(v, ctx), b = ll, matrix(fmt(pr, d, FALSE), nrow = length(ll)), stringsAsFactors = FALSE)
    r <- r + length(ll); seps <- c(seps, r)
  }
  if (!length(rows)) return(list())
  df <- do.call(rbind, rows)
  list(apa_table(T_("序位邏輯斯迴歸之預測機率"), df, labels = c(T_("自變項"), T_("水準"), f$ylabs),
    top = list(list(values = c(T_("自變項"), T_("水準"), paste0(T_("依變項："), f$dv_lab)), widths = c(1, 1, f$info$J))),
    seps = utils::head(seps, -1), merge_v = 1, left = 1:2,
    notes = c(T_("依據最後一個模型計算；其他變項固定在平均數（類別變項為各組比例）。每列機率加總為 1。"), weight_note(ctx))))
}
