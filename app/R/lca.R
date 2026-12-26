# 潛在類別分析（Latent Class Analysis, LCA）
#
# 指標為類別變項（是非題、參與與否、李克特題也可，但類別越多參數越多）。
# 估計：EM 演算法，多組隨機起始值（固定亂數種子，每次結果都一樣），取對數概似最高的解。
# 遺漏值：所有指標都遺漏的受訪者排除；部分遺漏者以有作答的指標估計（完全訊息最大概似，同 Mplus 預設）。
# 類別依人數由多到少編號。
# 存成變項的定義：list(kind = "lca", name, vars, k, labels, centers)
#   centers：存檔當時各類別的條件機率（攤平成一列），重新估計時用來對應，讓名稱跟著同一類走。

LCA_STARTS <- 20
LCA_MAXIT <- 2000

# 指標的 one-hot 矩陣
lca_prepare <- function(d, vars, meta = NULL) {
  miss <- setdiff(vars, names(d))
  if (length(miss)) stop(sprintf(T_("找不到潛在類別指標：%s"), paste(miss, collapse = T_("、"))))
  lv <- lapply(vars, function(v) var_levels(d[[v]], v, meta %||% list(label = list(), vlab = list())))
  big <- vars[vapply(lv, nrow, 0L) > 10]
  if (length(big)) stop(sprintf(T_("「%s」的類別超過 10 個，不適合當潛在類別指標（連續變項請改用集群分析）。"), paste(big, collapse = T_("、"))))
  one <- vars[vapply(lv, nrow, 0L) < 2]
  if (length(one)) stop(sprintf(T_("「%s」只有一個值，無法當潛在類別指標。"), paste(one, collapse = T_("、"))))
  xs <- lapply(seq_along(vars), function(j) match(as.character(d[[vars[j]]]), lv[[j]]$value))
  obs <- Reduce(`|`, lapply(xs, function(x) !is.na(x)))
  idx <- which(obs)
  if (length(idx) < 20) stop(T_("可以分析的受訪者太少（至少要 20 人有作答）。"))
  R <- vapply(lv, nrow, 0L); blk <- rep(seq_along(vars), R)
  Y <- do.call(cbind, lapply(seq_along(vars), function(j) {
    x <- xs[[j]][idx]; m <- matrix(0, length(idx), R[j]); ok <- !is.na(x); m[cbind(which(ok), x[ok])] <- 1; m }))
  list(Y = Y, R = R, blk = blk, idx = idx, n_all = nrow(d), n_miss_all = nrow(d) - length(idx),
       n_part = sum(rowSums(Y) < length(vars)), lv = lv, vars = vars)
}

# 一組起始值的 EM
lca_em <- function(Y, R, blk, K, theta0, pi0, tol = 1e-8, maxit = LCA_MAXIT) {
  th <- theta0; pk <- pi0; ll_old <- -Inf
  for (it in seq_len(maxit)) {
    L <- Y %*% log(th) + rep(log(pk), each = nrow(Y))       # n × K
    mx <- L[cbind(seq_len(nrow(L)), max.col(L, ties.method = "first"))]; P <- exp(L - mx); s <- rowSums(P)
    ll <- sum(log(s) + mx); post <- P / s
    pk <- colMeans(post)
    num <- crossprod(Y, post)                               # 各類別在各選項的期望次數
    den <- rowsum(num, blk)[blk, , drop = FALSE]            # 該題有作答的期望人數
    th <- pmax(num / pmax(den, 1e-12), 1e-10)
    th <- th / rowsum(th, blk)[blk, , drop = FALSE]
    if (abs(ll - ll_old) < tol * (1 + abs(ll))) break
    ll_old <- ll
  }
  list(theta = th, pi = pk, ll = ll, post = post, iter = it, conv = it < maxit)
}

lca_fit <- function(pr, K, seed = 1, starts = LCA_STARTS) {
  Y <- pr$Y; R <- pr$R; blk <- pr$blk; n <- nrow(Y)
  marg <- colSums(Y) / rowsum(colSums(Y), blk)[blk]
  best <- NULL; lls <- numeric()
  with_seed(seed + K, {
    # 第一階段：各組起始值先跑到大致收斂；第二階段：最好的幾組再精細收斂（同 Mplus 的兩階段起始值策略）
    runs <- lapply(seq_len(if (K == 1) 1 else starts), function(s) {
      th0 <- if (K == 1) matrix(marg, ncol = 1)
             else vapply(seq_len(K), function(k) { v <- marg * stats::runif(length(marg), .5, 1.5); v / rowsum(v, blk)[blk] }, numeric(length(marg)))
      lca_em(Y, R, blk, K, matrix(th0, ncol = K), rep(1 / K, K), tol = 1e-6, maxit = 300)
    })
    ll1 <- vapply(runs, `[[`, 0, "ll")
    # 第一階段對數概似值接近最高者（相差 1 以內，最多 6 組，至少 4 組）進入第二階段
    ord <- order(-ll1); top <- ord[ll1[ord] > max(ll1) - 1]; top <- utils::head(if (length(top) < 4) utils::head(ord, 4) else top, 6)
    fin <- lapply(runs[top], function(f) lca_em(Y, R, blk, K, f$theta, f$pi))
    lls <- vapply(fin, `[[`, 0, "ll")
    best <- fin[[which.max(lls)]]
    lls <- ll1   # 最佳解重複次數：第一階段的解與最佳解的對數概似值相差 1 以內
  })
  # 依人數由多到少重新排序
  o <- order(-best$pi); best$pi <- best$pi[o]; best$theta <- best$theta[, o, drop = FALSE]; best$post <- best$post[, o, drop = FALSE]
  npar <- (K - 1) + K * sum(R - 1)
  best$npar <- npar; best$K <- K; best$n <- n
  best$aic <- -2 * best$ll + 2 * npar; best$bic <- -2 * best$ll + log(n) * npar
  best$abic <- -2 * best$ll + log((n + 2) / 24) * npar
  best$entropy <- if (K == 1) NA_real_ else { p <- pmax(best$post, 1e-300); 1 - sum(-p * log(p)) / (n * log(K)) }
  best$cl <- max.col(best$post, ties.method = "first")
  best$size_modal <- tabulate(best$cl, K)
  best$rep <- sum(lls > best$ll - 1)   # 最佳解被重複找到的次數
  best$starts <- length(lls)
  best
}

lca_match_classes <- function(f, centers) {
  ctr <- t(f$theta); old <- as.matrix(centers)
  if (!identical(dim(old), dim(ctr))) return(f)
  p <- clus_match(ctr, old)
  th <- f$theta; th[, p] <- f$theta; f$theta <- th
  pi <- f$pi; pi[p] <- f$pi; f$pi <- pi
  po <- f$post; po[, p] <- f$post; f$post <- po
  f$cl <- p[f$cl]; f$size_modal <- tabulate(f$cl, f$K)
  f
}

# 存成變項：依目前資料重新估計，用存檔時的條件機率對應類別
lca_assign <- function(d, def) {
  pr <- lca_prepare(d, def$vars, def$meta)
  f <- lca_fit(pr, def$k)
  if (!is.null(def$centers)) f <- lca_match_classes(f, def$centers)
  x <- rep(NA_real_, nrow(d)); x[pr$idx] <- f$cl
  list(x = x, sizes = f$size_modal, centers = t(f$theta), cl = f$cl)
}

lca_tables <- function(vars, ctx, o = list()) {
  vars <- unique(vars)
  if (length(vars) < 3) return(msg_table(T_("潛在類別分析"), T_("請放入至少 3 個類別指標。")))
  d <- ctx$opts$d
  pr <- lca_prepare(ctx$dat, vars, ctx$meta)
  n <- nrow(pr$Y)
  kmax <- max(2L, min(as.integer(o$lca_max %||% 6), 10L))
  k_sel <- suppressWarnings(as.integer(o$lca_k %||% 0)); if (is.na(k_sel)) k_sel <- 0L
  kmax <- max(kmax, k_sel)
  ncell <- prod(pr$R)
  fits <- list()
  for (K in seq_len(kmax)) {
    npar <- (K - 1) + K * sum(pr$R - 1)
    if (npar >= min(n, ncell) - 1 && K > 1) break
    fits[[K]] <- lca_fit(pr, K)
  }
  ks <- seq_along(fits)
  bics <- vapply(fits, `[[`, 0, "bic")
  k_bic <- ks[which.min(bics)]
  k_use <- if (k_sel >= 2 && k_sel %in% ks) k_sel else if (k_sel == 0 && k_bic >= 2) k_bic else NA

  # 共用說明
  samp_note <- sprintf(T_("分析樣本 <i>n</i> = %d（全體 %d 人%s）%s。"), n, pr$n_all,
    if (pr$n_miss_all) sprintf(T_("，%d 人所有指標皆遺漏而排除"), pr$n_miss_all) else "",
    if (pr$n_part) sprintf(T_("；%d 人有部分指標遺漏，以有作答的指標估計（完全訊息最大概似法）"), pr$n_part) else "")
  w_note <- if (!is.null(ctx$w)) sprintf(T_("潛在類別分析未使用加權（目前設定的權數變項：%s）。"), ctx$nm_weight) else character()
  est_note <- sprintf(T_("以 EM 演算法估計，每個模型使用 %d 組隨機起始值（固定亂數種子），取對數概似值最高的解。"), LCA_STARTS)

  # ---- 表：模型比較 ----
  cmp <- data.frame(
    a = paste0(ks, T_(" 類")),
    ll = fmt(vapply(fits, `[[`, 0, "ll"), 2),
    np = as.character(vapply(fits, `[[`, 0, "npar")),
    aic = fmt(vapply(fits, `[[`, 0, "aic"), 2),
    bic = fmt(bics, 2),
    abic = fmt(vapply(fits, `[[`, 0, "abic"), 2),
    ent = vapply(fits, function(f) if (is.na(f$entropy)) "—" else fmt(f$entropy, d, FALSE), ""),
    sm = vapply(fits, function(f) fmt(min(f$pi) * 100, 1), ""),
    rp = vapply(fits, function(f) if (f$K == 1) "—" else sprintf("%d/%d", f$rep, f$starts), ""),
    stringsAsFactors = FALSE)
  t_cmp <- apa_table(sprintf(T_("不同類別數的潛在類別模型比較（1 至 %d 類）"), max(ks)), cmp,
    labels = c(T_("類別數"), "LL", T_("參數個數"), "AIC", "BIC", "aBIC", T_("熵值"), T_("最小類別（%）"), T_("最佳解重複次數")),
    bold_rows = if (!is.na(k_use)) which(ks == k_use) else integer(),
    notes = c(samp_note, sprintf(T_("潛在類別指標：%s。"), paste(vapply(vars, lab, "", ctx = ctx), collapse = T_("、"))), est_note,
      T_("LL 為對數概似值；AIC、BIC 與樣本數調整 BIC（aBIC）越小表示模型越好，其中 BIC 判斷類別數的表現最穩定（Nylund et al., 2007）。熵值介於 0 至 1，越接近 1 表示分類越明確（一般以 .80 以上為佳）。最小類別比例過低（例如低於 5%）時，該類別不易解釋。"),
      T_("最佳解重複次數為各組起始值的解與最佳解的對數概似值相差 1 以內的次數；次數太少時，表示可能停在局部最大值，模型的解較不穩定。"),
      if (!is.na(k_use)) sprintf(T_("粗體為本研究採用的 %d 類模型%s。"), k_use, if (k_sel == 0) T_("（BIC 最小）") else ""),
      w_note),
    writeup = {
      if (is.na(k_use)) wu_par(sprintf(T_("本研究以潛在類別分析，依 %d 個指標比較 1 至 %d 類模型，結果如{TAB}所示。"), length(vars), max(ks)),
                               if (k_bic == 1) T_("BIC 在 1 類模型最小，表示這些指標之間沒有明顯的潛在類型（各指標的作答大致彼此獨立）；若理論上預期有類型，可在「類別數」指定類別數檢視其他模型，或調整指標。")
                               else sprintf(T_("BIC 在 %d 類模型最小。"), k_bic))
      else { f <- fits[[k_use]]
        wu_par(sprintf(T_("本研究以潛在類別分析，依 %d 個指標比較 1 至 %d 類模型，結果如{TAB}所示。"), length(vars), max(ks)),
               sprintf(T_("%d 類模型的 BIC 為 %s%s，熵值為 %s%s，最小類別占 %s%%，故選擇 %d 類模型。"), k_use, fmt(f$bic, 2),
                       if (k_use == k_bic) T_("，為各模型中最小") else sprintf(T_("（BIC 最小者為 %d 類模型，但考量類別的可解釋性）"), k_bic),
                       fmt(f$entropy, 2, FALSE), if (isTRUE(f$entropy >= .8)) T_("，分類明確") else if (isTRUE(f$entropy < .6)) T_("，分類不甚明確，解釋時宜保守") else "",
                       fmt(min(f$pi) * 100, 1), k_use)) }
    })
  out <- list(t_cmp)
  if (is.na(k_use) || k_use < 2) return(out)

  # ---- 表：各類別的條件機率（剖面表） ----
  f <- fits[[k_use]]
  def <- Filter(function(df) identical(df$kind, "lca") && identical(as.character(df$vars), vars) && identical(as.integer(df$k), as.integer(k_use)), ctx$clusters %||% list())
  def <- if (length(def)) def[[1]] else NULL
  if (!is.null(def) && !is.null(def$centers)) f <- lca_match_classes(f, def$centers)
  glabs <- if (!is.null(def)) clus_def_labels(def) else sprintf(T_("第%d類"), seq_len(k_use))
  gdisp <- ifelse(glabs == sprintf(T_("第%d類"), seq_len(k_use)), glabs, sprintf("%d. %s", seq_len(k_use), glabs))
  rows <- list(); seps <- integer(); r <- 0; hl <- list()
  for (j in seq_along(vars)) {
    ix <- which(pr$blk == j); lvj <- pr$lv[[j]]
    tt <- f$theta[ix, , drop = FALSE]
    # 二分題只列第二個選項（例如「是」「有參與」）
    show <- if (length(ix) == 2) 2L else seq_along(ix)
    marg <- colSums(pr$Y[, ix, drop = FALSE]) / sum(pr$Y[, ix, drop = FALSE])
    blk <- data.frame(a = lab(vars[j], ctx), b = lvj$label[show], all = fmt(marg[show], d, FALSE),
                      matrix(fmt(tt[show, , drop = FALSE], d, FALSE), nrow = length(show)), stringsAsFactors = FALSE)
    rows[[j]] <- blk; r <- r + nrow(blk); seps <- c(seps, r)
  }
  prof <- do.call(rbind, rows); names(prof) <- paste0("c", seq_len(ncol(prof)))
  pct <- f$pi * 100
  # 寫法：各類別的特徵（條件機率 ≥ .70 或 ≤ .30 的二分題；多選項題列出機率 ≥ .60 的選項）
  desc <- vapply(seq_len(k_use), function(i) {
    hi <- character(); lo <- character(); most <- character()
    for (j in seq_along(vars)) {
      ix <- which(pr$blk == j); tt <- f$theta[ix, i]
      if (length(ix) == 2) {
        it <- sprintf(T_("%s為「%s」"), wu_lab(vars[j], ctx), pr$lv[[j]]$label[2])
        if (tt[2] >= .7) hi <- c(hi, it) else if (tt[2] <= .3) lo <- c(lo, it)
      } else if (max(tt) >= .6) most <- c(most, sprintf(T_("%s多為「%s」"), wu_lab(vars[j], ctx), pr$lv[[j]]$label[which.max(tt)]))
    }
    parts <- c(if (length(hi)) sprintf(T_("%s的機率高"), wu_and(hi)), if (length(lo)) sprintf(T_("%s的機率低"), wu_and(lo)), if (length(most)) wu_and(most))
    sprintf(T_("%s（占 %s%%）%s"), gdisp[i], fmt(pct[i], 1),
            if (length(parts)) paste(parts, collapse = T_("，")) else T_("在各指標的機率皆居中"))
  }, "")
  wu_prof <- wu_par(sprintf(T_("%d 類模型各類別的條件機率如{TAB}所示。"), k_use), wu_end(paste(desc, collapse = T_("；"))),
                           T_("（二分題以條件機率 .70 以上為「高」、.30 以下為「低」；可依這些特徵為各類別命名。）"))
  t_prof <- apa_table(sprintf(T_("各潛在類別的條件機率（%d 類模型%s）"), k_use, if (!is.null(def)) sprintf(T_("，%s"), def$name) else ""), prof,
    labels = c(T_("指標"), T_("選項"), T_("全體"), sprintf(T_("%s\n（%s%%）"), gdisp, fmt(pct, 1))),
    seps = utils::head(seps, -1), merge_v = 1, left = 1:2,
    notes = c(T_("表中數值為各類別的受訪者在該題選擇該選項的機率（條件機率）；二分題只列出第二個選項（例如「是」「有」）的機率，另一個選項為 1 減去此值。類別比例為模型估計的潛在類別機率。"),
              T_("條件機率高於 .70 或低於 .30 的題目通常用來描述與命名類別。"), samp_note, w_note),
    writeup = wu_prof)

  # ---- 表：分類品質（平均後驗機率） ----
  avp <- t(vapply(seq_len(k_use), function(i) { s <- f$cl == i; if (!any(s)) rep(NA_real_, k_use) else colMeans(f$post[s, , drop = FALSE]) }, numeric(k_use)))
  cq <- data.frame(a = gdisp, n = as.character(f$size_modal), matrix(fmt(avp, d, FALSE), nrow = k_use), stringsAsFactors = FALSE)
  t_cq <- apa_table(T_("潛在類別的分類品質（依最可能類別分組的平均後驗機率）"), cq,
    labels = c(T_("最可能類別"), "<i>n</i>", gdisp),
    top = list(list(values = c(T_("最可能類別"), "<i>n</i>", T_("屬於各類別的平均後驗機率")), widths = c(1, 1, k_use))),
    notes = c(T_("每位受訪者依後驗機率最高的類別歸類；對角線為歸入該類者屬於該類的平均機率，一般以 .70 以上表示分類良好（Nagin, 2005）。"),
              sprintf(T_("熵值 = %s。"), fmt(f$entropy, d, FALSE))))

  c(out, list(t_prof, t_cq))
}
