# 編碼者間信度（內容分析）
#
# 資料格式：每位編碼者一欄、每個分析單位（新聞、廣告、段落）一列。
# 多個類目時依序放入：類目一的編碼者 A、B、類目二的編碼者 A、B……，並設定「每個類目的編碼者人數」。
# 指標：
#   相互同意度與信度：P̄ = 各對編碼者完全相同的比例之平均；信度 = nP̄ / [1 + (n − 1)P̄]（Holsti, 1969；王石番, 1991）
#   Cohen's κ（兩位）、加權 κ（兩位，順序：線性權數；等距：二次權數）、Fleiss' κ（三位以上）
#   Krippendorff's α（可處理遺漏與任意人數；名目、順序、等距），以分析單位重抽的 bootstrap 求 95% 信賴區間

AGR_LEVEL_LAB <- c(nominal = "名目", ordinal = "順序", interval = "等距")

# 把各編碼者的編碼轉成數值矩陣（列 = 分析單位，欄 = 編碼者）
agr_matrix <- function(vars, ctx) {
  X <- vapply(vars, function(v) suppressWarnings(as.numeric(ctx$dat[[v]])), numeric(nrow(ctx$dat)))
  if (!is.matrix(X)) X <- matrix(X, ncol = length(vars), dimnames = list(NULL, vars))
  X
}

# 兩兩完全相同的比例（只用兩人都有編碼的單位）
agr_pct <- function(X) {
  pr <- utils::combn(ncol(X), 2)
  p <- apply(pr, 2, function(ij) { ok <- !is.na(X[, ij[1]]) & !is.na(X[, ij[2]]); if (!any(ok)) NA else mean(X[ok, ij[1]] == X[ok, ij[2]]) })
  mean(p, na.rm = TRUE)
}

# Cohen's κ 與加權 κ；z 檢定用虛無假設下的標準誤（Fleiss, Cohen, & Everitt, 1969）
agr_cohen <- function(a, b, weight = c("none", "linear", "quadratic")) {
  weight <- match.arg(weight)
  ok <- !is.na(a) & !is.na(b); a <- a[ok]; b <- b[ok]; n <- length(a)
  cats <- sort(unique(c(a, b))); k <- length(cats)
  if (n < 2 || k < 2) return(c(k = if (k == 1 && n > 0) 1 else NA, z = NA, p = NA, n = n))
  O <- table(factor(a, cats), factor(b, cats)) / n
  r <- rowSums(O); cc <- colSums(O); E <- outer(r, cc)
  idx <- seq_len(k)
  W <- switch(weight, none = diag(k),
              linear = 1 - abs(outer(idx, idx, "-")) / (k - 1),
              quadratic = 1 - (outer(idx, idx, "-") / (k - 1))^2)
  po <- sum(W * O); pe <- sum(W * E)
  kap <- (po - pe) / (1 - pe)
  wr <- as.vector(W %*% cc); wc <- as.vector(t(W) %*% r)
  v0 <- (sum(E * (W - outer(wr, wc, "+"))^2) - pe^2) / (n * (1 - pe)^2)
  z <- if (is.finite(v0) && v0 > 0) kap / sqrt(v0) else NA
  c(k = kap, z = z, p = if (is.na(z)) NA else 2 * stats::pnorm(-abs(z)), n = n)
}

# Fleiss' κ：只用所有編碼者都有編碼的單位；z 檢定（Fleiss, Nee, & Landis, 1979）
agr_fleiss <- function(X) {
  X <- X[stats::complete.cases(X), , drop = FALSE]
  N <- nrow(X); m <- ncol(X)
  cats <- sort(unique(as.vector(X)))
  if (N < 2 || length(cats) < 2) return(c(k = NA, z = NA, p = NA, n = N))
  cnt <- vapply(cats, function(cc) rowSums(X == cc), numeric(N))
  if (!is.matrix(cnt)) cnt <- matrix(cnt, nrow = N)
  pj <- colSums(cnt) / (N * m)
  Pi <- (rowSums(cnt^2) - m) / (m * (m - 1))
  Pb <- mean(Pi); Pe <- sum(pj^2)
  kap <- (Pb - Pe) / (1 - Pe)
  qj <- 1 - pj
  v0 <- 2 / (N * m * (m - 1)) * (sum(pj * qj)^2 - sum(pj * qj * (qj - pj))) / sum(pj * qj)^2
  z <- if (is.finite(v0) && v0 > 0) kap / sqrt(v0) else NA
  c(k = kap, z = z, p = if (is.na(z)) NA else 2 * stats::pnorm(-abs(z)), n = N)
}

# Krippendorff's α（Krippendorff, 2004, 2011）：以巧合矩陣計算，可處理遺漏值
# 每個單位在各類別的編碼人數（列 = 單位，欄 = 類別）；只留至少兩人編碼的單位
agr_counts <- function(X) {
  X <- X[rowSums(!is.na(X)) >= 2, , drop = FALSE]
  cats <- sort(unique(as.vector(X[!is.na(X)])))
  Tm <- vapply(cats, function(cc) rowSums(X == cc, na.rm = TRUE), numeric(nrow(X)))
  if (!is.matrix(Tm)) Tm <- matrix(Tm, nrow = nrow(X))
  list(T = Tm, cats = cats)
}
agr_kripp <- function(X, level = "nominal", cnt = NULL) {
  cnt <- cnt %||% agr_counts(X)
  Tm <- cnt$T; cats <- cnt$cats; K <- length(cats)
  if (nrow(Tm) < 2) return(NA_real_)
  if (K < 2) return(if (K == 1) 1 else NA_real_)
  # 巧合矩陣：O = Σ_u (t_u t_uᵀ − diag(t_u)) / (m_u − 1)
  mu <- rowSums(Tm); Tw <- Tm / (mu - 1)
  O <- crossprod(Tw, Tm) - diag(colSums(Tw), K)
  nc <- rowSums(O); n <- sum(nc)
  D2 <- switch(level,
    interval = outer(cats, cats, "-")^2,
    ordinal = {
      cs <- cumsum(nc)
      outer(seq_len(K), seq_len(K), Vectorize(function(c, k) {
        lo <- min(c, k); hi <- max(c, k)
        (sum(nc[lo:hi]) - (nc[c] + nc[k]) / 2)^2
      }))
    },
    1 - diag(K))
  Do <- sum(O * D2); De <- sum(outer(nc, nc) * D2) / (n - 1)
  if (De <= 0) return(NA_real_)
  1 - Do / De
}

agr_kripp_ci <- function(X, level, B = 1000) {
  cnt <- agr_counts(X); n <- nrow(cnt$T)
  if (n < 5) return(c(NA, NA))
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()))
  set.seed(20240601)
  a <- vapply(seq_len(B), function(b) {
    i <- sample.int(n, replace = TRUE); Tb <- cnt$T[i, , drop = FALSE]; keep <- colSums(Tb) > 0
    agr_kripp(NULL, level, list(T = Tb[, keep, drop = FALSE], cats = cnt$cats[keep]))
  }, 0)
  stats::quantile(a, c(.025, .975), na.rm = TRUE, names = FALSE)
}

agree_tables <- function(r, ctx, o) {
  vars <- r$codes
  if (length(vars) < 2) return(list())
  d <- ctx$opts$d; mg <- ctx$opts$marginal
  level <- o$agr_level %||% "nominal"; if (!level %in% names(AGR_LEVEL_LAB)) level <- "nominal"
  k <- as.integer(o$agr_k %||% 0); if (is.na(k) || k < 2 || k > length(vars)) k <- length(vars)
  if (length(vars) %% k != 0) return(msg_table(T_("編碼者間信度分析"), sprintf(T_("放入了 %d 個變項，不是每個類目編碼者人數（%d）的倍數；請確認每個類目都放了所有編碼者的編碼。"), length(vars), k)))
  sets <- split(vars, rep(seq_len(length(vars) / k), each = k))
  cat_lab <- function(s) {
    lb <- vapply(s, lab, "", ctx = ctx)
    pf <- trimws(sub("[_（(：:－-]+$", "", common_prefix(lb)))
    if (nchar(pf) >= 2) pf else lb[1]
  }
  wt <- switch(level, ordinal = "linear", interval = "quadratic", "none")
  show_w <- k == 2 && level != "nominal"
  res <- lapply(sets, function(s) {
    X <- agr_matrix(s, ctx)
    n_u <- sum(rowSums(!is.na(X)) >= 2)
    P <- agr_pct(X); rel <- k * P / (1 + (k - 1) * P)
    kp <- if (k == 2) agr_cohen(X[, 1], X[, 2]) else agr_fleiss(X)
    kw <- if (show_w) agr_cohen(X[, 1], X[, 2], wt) else NULL
    a <- agr_kripp(X, level); ci <- agr_kripp_ci(X, level)
    list(lab = cat_lab(s), n = n_u, P = P, rel = rel, kp = kp, kw = kw, a = a, ci = ci, X = X, vars = s)
  })
  kst <- function(v) if (is.na(v["k"])) "—" else paste0(fmt(v["k"], d, FALSE), stars(v["p"], mg))
  df <- do.call(rbind, lapply(res, function(z) data.frame(
    a = z$lab, n = as.character(z$n), P = fmt(z$P, d, FALSE), rel = fmt(z$rel, d, FALSE),
    kp = kst(z$kp), kw = if (show_w) kst(z$kw) else NA,
    al = if (is.na(z$a)) "—" else fmt(z$a, d, FALSE),
    ci = if (any(is.na(z$ci))) "—" else sprintf("[%s, %s]", fmt(z$ci[1], d, FALSE), fmt(z$ci[2], d, FALSE)),
    stringsAsFactors = FALSE)))
  if (!show_w) df$kw <- NULL
  klab <- if (k == 2) "Cohen's κ" else "Fleiss' κ"
  wlab <- sprintf(T_("加權 κ（%s）"), if (wt == "linear") T_("線性") else T_("二次"))
  labels <- c(T_("類目"), T_("分析單位數"), T_("相互同意度"), T_("信度"), klab, if (show_w) wlab, "Krippendorff's α", T_("α 的 95% CI"))
  notes <- c(sprintf(T_("每個類目由 %d 位編碼者獨立編碼；分析單位數為至少兩位編碼者都有編碼的單位數。"), k),
             sprintf(T_("相互同意度為各對編碼者編碼完全相同的比例之平均（P̄）；信度 = %dP̄ / [1 + %dP̄]（Holsti, 1969；王石番, 1991），一般要求 ≥ .80。"), k, k - 1),
             if (k == 2) T_("Cohen's κ 校正了機率造成的一致（Cohen, 1960）；Fleiss（1981）建議 > .75 為極佳、.40 至 .75 為尚可、< .40 為不佳，Landis 與 Koch（1977）以 > .80 為幾乎完全一致。")
             else T_("Fleiss' κ 適用於三位以上編碼者，只使用所有編碼者都有編碼的單位（Fleiss, 1971）；判讀標準同 Cohen's κ：> .75 為極佳、.40 至 .75 為尚可、< .40 為不佳。"),
             if (show_w) sprintf(T_("加權 κ 以%s權數計算，相鄰類別的不一致只算部分不一致（Cohen, 1968）。"), if (wt == "linear") T_("線性") else T_("二次")),
             sprintf(T_("Krippendorff's α 以%s尺度計算，可容許遺漏值與任意人數；α ≥ .80 可接受，.667 ≤ α < .80 只適合暫時性結論（Krippendorff, 2004）。95%% CI 為以分析單位重抽 1,000 次的 bootstrap 百分位數區間。"), T_(AGR_LEVEL_LAB[[level]])),
             T_("κ 的顯著性為檢定一致程度是否高於機率（κ = 0）的 <i>z</i> 檢定。"),
             if (!is.null(ctx$w)) T_("編碼者間信度不加權。"), star_note(mg))
  kv <- vapply(res, function(z) z$kp[["k"]], 0); av <- vapply(res, function(z) z$a, 0)
  Pv <- vapply(res, function(z) z$P, 0); rv <- vapply(res, function(z) z$rel, 0)
  low <- vapply(res, function(z) z$lab, "")[!(av >= .80) %in% TRUE]
  wu_a <- wu_par(sprintf(T_("本研究由 %d 位編碼者獨立編碼，編碼者間信度如{TAB}所示。"), k),
    sprintf(T_("各類目的相互同意度%s，信度%s；%s %s，Krippendorff's α（%s尺度）%s。"),
            wu_range(Pv, d), wu_range(rv, d), klab, wu_range(kv, d), T_(AGR_LEVEL_LAB[[level]]), wu_range(av, d)),
    if (!length(low)) T_("各類目的 α 皆達 .80 以上，顯示編碼具有良好的信度（Krippendorff, 2004）。")
    else sprintf(T_("其中%s的 α 未達 .80，建議修訂類目定義或加強編碼者訓練後重新檢驗。"), wu_and(wu_q(low))))
  out <- list(apa_table(T_("編碼者間信度分析"), df, labels = labels, notes = notes, writeup = wu_a))
  # 只有一個類目、兩位編碼者時，附上編碼者交叉表（看哪些類別最常不一致）
  if (length(res) == 1 && k == 2) {
    z <- res[[1]]; X <- z$X; ok <- stats::complete.cases(X)
    cats <- sort(unique(as.vector(X[ok, ])))
    if (length(cats) >= 2 && length(cats) <= 12) {
      vl <- var_levels(ctx$dat[[z$vars[1]]], z$vars[1], ctx$meta)
      clab <- vapply(cats, function(cv) { i <- match(as.character(cv), vl$value); if (is.na(i)) as.character(cv) else vl$label[i] }, "")
      tb <- table(factor(X[ok, 1], cats), factor(X[ok, 2], cats))
      M <- matrix(as.character(tb), nrow(tb))
      diag(M) <- paste0("<b>", diag(M), "</b>")
      tdf <- data.frame(a = clab, M, t = as.character(rowSums(tb)), stringsAsFactors = FALSE)
      tdf <- rbind(tdf, as.data.frame(as.list(c(T_("合計"), as.character(colSums(tb)), as.character(sum(tb)))), stringsAsFactors = FALSE, col.names = names(tdf)))
      l1 <- lab(z$vars[1], ctx); l2 <- lab(z$vars[2], ctx)
      out <- c(out, list(apa_table(sprintf(T_("%s：編碼者交叉表"), z$lab), tdf,
        labels = c(l1, clab, T_("合計")),
        top = list(list(values = c(sprintf(T_("%s ＼ %s"), l1, l2), l2, T_("合計")), widths = c(1, length(cats), 1))),
        hmerges = list(list(i = 1:2, j = 1), list(i = 1:2, j = length(cats) + 2)),
        notes = c(sprintf(T_("粗體為兩位編碼者一致的單位數，共 %d 個（%s%%）。"), sum(diag(tb)), fmt(sum(diag(tb)) / sum(tb) * 100, 1))))))
    }
  }
  out
}
