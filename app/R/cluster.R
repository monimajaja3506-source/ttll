# 集群分析（兩階段：Ward 階層式集群分析 → 以各群重心為起始點的 K 平均法）
#
# 分群結果每次都一樣（不用隨機起始點）；集群依人數由多到少編號。
# 存成變項的集群（「活的」變項）定義：
#   list(name, vars, k, std, outl, labels, centers)
#   centers：存檔當時各群的重心，重新分群時用來對應，讓各群名稱跟著同一群走

CLUS_MAX_N <- 10000

# 分群用的資料：完全排除法 →（選擇）排除多變量極端值 →（選擇）轉成 z 分數
clus_prepare <- function(d, vars, std = TRUE, outl = FALSE) {
  miss <- setdiff(vars, names(d))
  if (length(miss)) stop(sprintf(T_("找不到集群變項：%s"), paste(miss, collapse = T_("、"))))
  X <- vapply(vars, function(v) suppressWarnings(as.numeric(d[[v]])), numeric(nrow(d)))
  if (!is.matrix(X)) X <- matrix(X, nrow = nrow(d), dimnames = list(NULL, vars))
  ok <- stats::complete.cases(X)
  idx <- which(ok); Xr <- X[ok, , drop = FALSE]
  # 多變量極端值：Mahalanobis 距離，p < .001（Tabachnick & Fidell）
  n_out <- NA_integer_; removed <- 0L
  if (nrow(Xr) > ncol(Xr) + 2) {
    D2 <- tryCatch(stats::mahalanobis(Xr, colMeans(Xr), stats::cov(Xr)), error = function(e) NULL)
    if (!is.null(D2)) {
      flag <- stats::pchisq(D2, ncol(Xr), lower.tail = FALSE) < .001
      n_out <- sum(flag)
      if (isTRUE(outl) && any(flag)) { Xr <- Xr[!flag, , drop = FALSE]; idx <- idx[!flag]; removed <- sum(flag) }
    }
  }
  if (nrow(Xr) < 10) stop(T_("可以分群的受訪者太少（集群變項都有作答的不到 10 人）。"))
  if (nrow(Xr) > CLUS_MAX_N) stop(sprintf(T_("可以分群的受訪者有 %d 人，超過 %d 人時階層式集群分析需要太多記憶體，目前無法計算。"), nrow(Xr), CLUS_MAX_N))
  mu <- colMeans(Xr); sds <- apply(Xr, 2, stats::sd)
  if (any(!is.finite(sds) | sds == 0)) stop(sprintf(T_("「%s」所有人的數值都相同，無法用來分群。"), paste(vars[!is.finite(sds) | sds == 0], collapse = T_("、"))))
  Z <- sweep(sweep(Xr, 2, mu), 2, sds, "/")
  list(X = if (isTRUE(std)) Z else Xr, Z = Z, raw = Xr, idx = idx, n_all = nrow(d), n_miss = sum(!ok),
       n_out = n_out, removed = removed)
}

clus_hc <- function(X) stats::hclust(stats::dist(X), method = "ward.D2")

# 某個群數的兩階段結果：Ward 分 k 群 → 各群重心 → K 平均法
clus_k <- function(X, hc, k) {
  init <- stats::cutree(hc, k)
  ctr0 <- rowsum(X, init) / as.vector(tabulate(init, k))
  km <- tryCatch(suppressWarnings(stats::kmeans(X, ctr0, iter.max = 100)), error = function(e) NULL)
  cl <- if (is.null(km)) init else as.integer(km$cluster)
  # 依人數由多到少重新編號（人數相同時依原本順序）
  sz <- tabulate(cl, k); ord <- order(-sz, seq_len(k)); cl <- match(cl, ord)
  sz <- tabulate(cl, k)
  ctr <- rowsum(X, cl) / sz
  list(cl = cl, centers = ctr, sizes = sz, k = k, km_ok = !is.null(km))
}

# 群數比較的指標
clus_index <- function(X, s, dd = NULL) {
  n <- nrow(X); k <- s$k
  tot <- sum(sweep(X, 2, colMeans(X))^2)
  W <- sum((X - s$centers[s$cl, , drop = FALSE])^2)
  B <- tot - W
  sil <- if (!is.null(dd) && requireNamespace("cluster", quietly = TRUE))
    tryCatch(mean(cluster::silhouette(s$cl, dd)[, 3]), error = function(e) NA_real_) else NA_real_
  c(r2 = B / tot, ch = (B / (k - 1)) / (W / (n - k)), sil = sil)
}

# 重新分群後，把新的各群對應到存檔時的各群（重心距離總和最小）
clus_match <- function(new_ctr, old_ctr) {
  k <- nrow(new_ctr)
  C <- outer(seq_len(k), seq_len(k), Vectorize(function(i, j) sum((new_ctr[i, ] - old_ctr[j, ])^2)))
  if (k <= 7) {
    perms <- function(v) if (length(v) <= 1) list(v) else unlist(lapply(seq_along(v), function(i) lapply(perms(v[-i]), function(p) c(v[i], p))), recursive = FALSE)
    best <- NULL; bc <- Inf
    for (p in perms(seq_len(k))) { cst <- sum(C[cbind(seq_len(k), p)]); if (cst < bc) { bc <- cst; best <- p } }
    return(best)
  }
  p <- integer(k); used <- logical(k)
  for (i in order(apply(C, 1, min))) { j <- which(!used)[which.min(C[i, !used])]; p[i] <- j; used[j] <- TRUE }
  p
}

# 依存檔的定義重新分群（用目前的資料）
# 回傳 x：與 d 同列數的集群編號（沒有參與分群的為 NA）、sizes、centers
clus_assign <- function(d, def, pr = NULL) {
  # 傾向分數配對存成的變項也用同一套機制（清理步驟改變時自動重新配對）
  if (identical(def$kind, "psm")) return(psm_assign(d, def))
  if (identical(def$kind, "lca")) return(lca_assign(d, def))
  pr <- pr %||% clus_prepare(d, def$vars, !isFALSE(def$std), isTRUE(def$outl))
  if (def$k >= nrow(pr$X)) stop(T_("群數比可以分群的人數還多。"))
  s <- clus_k(pr$X, clus_hc(pr$X), def$k)
  if (!is.null(def$centers) && identical(dim(as.matrix(def$centers)), dim(s$centers))) {
    p <- clus_match(s$centers, as.matrix(def$centers))
    ctr <- s$centers; ctr[p, ] <- s$centers; sz <- s$sizes; sz[p] <- s$sizes
    s$cl <- p[s$cl]; s$centers <- ctr; s$sizes <- sz
  }
  x <- rep(NA_real_, nrow(d)); x[pr$idx] <- s$cl
  list(x = x, sizes = s$sizes, centers = s$centers, cl = s$cl, pr = pr)
}

clus_def_labels <- function(def) {
  l <- unlist(def$labels); k <- def$k
  if (length(l) != k) l <- sprintf(if (identical(def$kind, "lca")) T_("第%d類") else T_("第%d群"), seq_len(k))
  l
}

# 把存成變項的集群加到資料與標籤裡；壞掉的（例如變項被刪掉）略過
clus_add <- function(d, m, defs) {
  info <- list()
  for (def in defs) {
    r <- tryCatch(clus_assign(d, def), error = function(e) e)
    if (inherits(r, "error")) { info[[def$name]] <- list(error = conditionMessage(r)); next }
    d[[def$name]] <- r$x
    m$label[[def$name]] <- def$name
    m$vlab[[def$name]] <- stats::setNames(as.numeric(seq_len(def$k)), clus_def_labels(def))
    info[[def$name]] <- list(sizes = r$sizes)
  }
  list(dat = d, meta = m, info = info)
}

# Scheffé 事後比較（與單因子變異數分析相同的寫法）
scheffe_txt <- function(m, n, mse, dfe) {
  k <- length(m); res <- character()
  for (i in 1:(k - 1)) for (j in (i + 1):k) {
    if (n[i] < 2 || n[j] < 2) next
    fs <- (m[i] - m[j])^2 / (mse * (1 / n[i] + 1 / n[j])) / (k - 1)
    if (stats::pf(fs, k - 1, dfe, lower.tail = FALSE) < .05)
      res <- c(res, if (m[i] > m[j]) sprintf("%d > %d", i, j) else sprintf("%d > %d", j, i))
  }
  paste(res, collapse = T_("；"))
}

# ======================================================================
# 集群分析的表格與剖面圖
# o：clus_k（0 = 還沒選群數）、clus_std、clus_outl
# ======================================================================
clus_tables <- function(vars, ctx, o = list()) {
  vars <- unique(vars)
  if (length(vars) < 2) return(list())
  bad <- vars[vapply(vars, function(v) !identical(get_type(v, ctx), "cont"), logical(1))]
  if (length(bad)) stop(sprintf(T_("集群變項需為連續變項（題目或合併變項），「%s」目前是類別變項。"),
                                paste(vapply(bad, lab, "", ctx = ctx), collapse = T_("」「"))))
  d <- ctx$opts$d; std <- !isFALSE(o$clus_std); outl <- isTRUE(o$clus_outl)
  k <- suppressWarnings(as.integer(o$clus_k %||% 0)); if (is.na(k)) k <- 0L
  pr <- clus_prepare(ctx$dat, vars, std, outl)
  X <- pr$X; n <- nrow(X)
  dd <- stats::dist(X); hc <- stats::hclust(dd, method = "ward.D2")
  kmax <- min(max(6L, k), n - 1L); ks <- 2:kmax
  fits <- lapply(ks, function(kk) clus_k(X, hc, kk))
  idx <- lapply(fits, function(s) clus_index(X, s, dd))

  # 共用的說明
  samp_note <- sprintf(T_("分群樣本 <i>n</i> = %d（全體 %d 人%s%s）。"), n, pr$n_all,
    if (pr$n_miss) sprintf(T_("，%d 人因集群變項有遺漏值而排除"), pr$n_miss) else "",
    if (pr$removed) sprintf(T_("，%d 人為多變量極端值而排除"), pr$removed) else "")
  out_note <- if (is.na(pr$n_out)) character()
    else if (pr$removed) sprintf(T_("多變量極端值以 Mahalanobis 距離判定（<i>p</i> < .001），共 %d 人，已排除。"), pr$removed)
    else if (pr$n_out > 0) sprintf(T_("以 Mahalanobis 距離檢查（<i>p</i> < .001），有 %d 人為多變量極端值，未排除。"), pr$n_out)
    else T_("以 Mahalanobis 距離檢查（<i>p</i> < .001），沒有多變量極端值。")
  std_note <- if (std) T_("分群前各集群變項先轉換為 <i>z</i> 分數。") else T_("分群使用原始分數（未標準化）。")
  w_note <- if (!is.null(ctx$w)) sprintf(T_("集群分析未使用加權（目前設定的權數變項：%s）。"), ctx$nm_weight) else character()
  vars_note <- sprintf(T_("集群變項：%s。"), paste(vapply(vars, lab, "", ctx = ctx), collapse = T_("、")))

  # ---- 表：群數比較 ----
  cmp <- data.frame(
    a = paste0(ks, T_(" 群")),
    b = vapply(fits, function(s) paste(s$sizes, collapse = T_("／")), ""),
    c = vapply(fits, function(s) fmt(min(s$sizes) / n * 100, 1), ""),
    e = fmt(vapply(idx, `[[`, 0, "r2"), d, FALSE),
    f = fmt(vapply(idx, `[[`, 0, "ch"), 2),
    g = fmt(vapply(idx, `[[`, 0, "sil"), d, FALSE), stringsAsFactors = FALSE)
  t_cmp <- apa_table(sprintf(T_("不同群數的集群分析結果比較（%d 至 %d 群）"), min(ks), max(ks)), cmp,
    labels = c(T_("群數"), T_("各群人數"), T_("最小群（%）"), "<i>R</i>²", T_("CH 指標"), T_("平均輪廓係數")),
    bold_rows = if (k %in% ks) which(ks == k) else integer(),
    notes = c(samp_note, std_note,
      T_("各群數皆以兩階段法分群：先以 Ward 法（平方歐氏距離）進行階層式集群分析，再以各群重心為起始點進行 K 平均法集群分析。"),
      T_("<i>R</i>² 為群間離均差平方和占總離均差平方和的比例（解釋變異量）；CH 指標（Caliński–Harabasz）與平均輪廓係數越大，表示群內越相近、群間越分明。最小群的比例過低時，該群不易解釋。"),
      if (k %in% ks) sprintf(T_("粗體為本研究採用的 %d 群。"), k), out_note, w_note))

  # ---- 表：凝聚係數 ----
  coef <- cumsum(hc$height^2 / 2)          # 第 i 次合併後（剩 n - i 群）的群內離均差平方和
  coef_k <- function(kk) if (kk >= n) 0 else coef[n - kk]
  kk <- seq(min(10L, n - 1L), 1L)
  cv <- vapply(kk, coef_k, 0); prev <- vapply(kk + 1L, coef_k, 0)
  inc <- cv - prev
  agg <- data.frame(a = as.character(kk), b = fmt(cv, d), c = fmt(inc, d),
                    e = ifelse(prev > 0, fmt(inc / prev * 100, 2), ""), stringsAsFactors = FALSE)
  t_agg <- apa_table(T_("階層式集群分析凝聚係數表（Ward 法）"), agg,
    labels = c(T_("集群數"), T_("凝聚係數"), T_("係數增加量"), T_("增加百分比（%）")),
    notes = c(T_("凝聚係數為各群的群內離均差平方和（同 SPSS 凝聚過程表的係數）；係數增加量為由多一群合併成此群數時係數的增加，增加百分比 = 增加量 ÷ 合併前的係數。"),
              T_("增加量明顯變大時，表示合併了差異較大的兩群，群數宜停在合併之前。")))

  out <- list(t_cmp, t_agg)
  if (k < 2 || !(k %in% ks)) return(out)

  # ---- 表：各集群在集群變項的平均數（剖面表） ----
  s <- fits[[which(ks == k)]]
  # 已存成變項的同一組設定：沿用它的群序與名稱
  def <- Filter(function(df) identical(as.character(df$vars), vars) && identical(as.integer(df$k), k) &&
                  identical(!isFALSE(df$std), std) && identical(isTRUE(df$outl), outl), ctx$clusters %||% list())
  def <- if (length(def)) def[[1]] else NULL
  if (!is.null(def) && identical(dim(as.matrix(def$centers)), dim(s$centers))) {
    p <- clus_match(s$centers, as.matrix(def$centers))
    sz <- s$sizes; sz[p] <- s$sizes; s$cl <- p[s$cl]; s$sizes <- sz
  }
  glabs <- if (!is.null(def)) clus_def_labels(def) else sprintf(T_("第%d群"), seq_len(k))
  # 自己取的名稱前面加編號（事後比較用編號）；預設的「第1群」本身就有編號
  gdisp <- ifelse(glabs == sprintf(T_("第%d群"), seq_len(k)), glabs, sprintf("%d. %s", seq_len(k), glabs))
  cl <- s$cl; sizes <- s$sizes; R <- pr$raw
  ms <- function(x) sprintf("%s (%s)", fmt(mean(x), d), fmt(stats::sd(x), d))
  rows <- lapply(seq_along(vars), function(j) {
    y <- R[, j]; g <- factor(cl, levels = seq_len(k))
    tab <- summary(stats::aov(y ~ g))[[1]]
    Fv <- tab$`F value`[1]; pv <- tab$`Pr(>F)`[1]
    eta <- tab$`Sum Sq`[1] / sum(tab$`Sum Sq`)
    gm <- vapply(seq_len(k), function(i) mean(y[cl == i]), 0)
    post <- if (isTRUE(pv < .05)) scheffe_txt(gm, sizes, tab$`Mean Sq`[2], tab$Df[2]) else ""
    c(lab(vars[j], ctx), ms(y), vapply(seq_len(k), function(i) ms(y[cl == i]), ""),
      paste0(fmt(Fv, 2), stars(pv, ctx$opts$marginal)), fmt(eta, d, FALSE), post)
  })
  prof <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  names(prof) <- paste0("c", seq_len(ncol(prof)))
  pct <- sizes / n * 100
  ttl <- if (!is.null(def)) sprintf(T_("各集群在集群變項的平均數（%s，K 平均法集群分析結果）"), def$name)
         else T_("各集群在集群變項的平均數（K 平均法集群分析結果）")
  t_prof <- apa_table(ttl, prof,
    labels = c(T_("集群變項"), sprintf(T_("全體\n（<i>n</i> = %d）"), n),
               sprintf(T_("%s\n（<i>n</i> = %d，%s%%）"), gdisp, sizes, fmt(pct, 1)),
               "<i>F</i>", "η²", T_("事後比較")),
    notes = c(sprintf(T_("本研究以兩階段集群分析將受訪者分為 %d 群：先以 Ward 法（平方歐氏距離）進行階層式集群分析，計算各群重心，再以各群重心為起始點進行 K 平均法集群分析。"), k),
              paste0(std_note, T_("表中數值為原始分數的平均數（標準差）。")),
              samp_note,
              T_("事後比較採 Scheffé 法；數字為集群編號。由於集群是依這些變項分出來的，各變項在集群間的差異通常都會顯著，<i>F</i> 值與 η² 主要用來說明各變項區分集群的程度。"),
              if (pr$removed) out_note, w_note, star_note(ctx$opts$marginal)),
    writeup = {
      zm0 <- rowsum(pr$Z, cl) / sizes
      desc <- vapply(seq_len(k), function(i) {
        hi <- vars[zm0[i, ] >= .5]; lo <- vars[zm0[i, ] <= -.5]
        sprintf(T_("%s（%d 人，%s%%）%s"), gdisp[i], sizes[i], fmt(pct[i], 1),
                if (length(hi) || length(lo)) paste0(if (length(hi)) sprintf(T_("在%s偏高"), wu_and(vapply(hi, wu_lab, "", ctx = ctx))) else "",
                                                     if (length(hi) && length(lo)) T_("，") else "",
                                                     if (length(lo)) sprintf(T_("在%s偏低"), wu_and(vapply(lo, wu_lab, "", ctx = ctx))) else "")
                else T_("在各變項皆接近全體平均"))
      }, "")
      wu_par(sprintf(T_("本研究以兩階段集群分析（Ward 法結合 K 平均法）將 %d 位受訪者分為 %d 群，各群的特徵如{TAB}所示。"), n, k),
             wu_end(paste(desc, collapse = T_("；"))),
             T_("（「偏高」「偏低」指該群的標準化平均數高於或低於全體平均 0.5 個標準差以上。可依這些特徵為各群命名。）"))
    })

  # ---- 圖：剖面圖（各群的 z 分數平均數，0 = 全體平均） ----
  zm <- rowsum(pr$Z, cl) / sizes
  fig <- apa_figure(sprintf(T_("各集群在集群變項的標準化平均數%s"), if (!is.null(def)) sprintf(T_("（%s）"), def$name) else ""),
    kind = "profile",
    data = list(z = unname(zm), vars = unname(vapply(vars, lab, "", ctx = ctx)),
                groups = sprintf(T_("%s（n = %d）"), gdisp, sizes)),
    notes = T_("縱軸為各集群在集群變項的平均數（以 <i>z</i> 分數表示），0 代表全體分群樣本的平均數；高於 0 表示該群在此變項高於全體平均。"))
  c(out, list(t_prof, fig))
}
