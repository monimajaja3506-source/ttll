# 第二階段：探索性因素分析、中介效果、調節效果

fmt_p <- function(p) ifelse(is.na(p), "", ifelse(p < .001, "< .001", fmt(p, 3, FALSE)))

msg_table <- function(title, msg) list(apa_table(title, data.frame(a = msg), labels = T_("訊息")))

# 萃取與轉軸方法：涵蓋 JASP 的全部選項（另加主成分分析）
EXTRACT_LAB <- c(pc = "主成分分析法", minres = "最小殘差法", ml = "最大概似法", pa = "主軸因子法",
                 ols = "一般最小平方法", wls = "加權最小平方法", gls = "概化最小平方法",
                 minchi = "最小卡方法", minrank = "最小秩法")
ROTATE_ORTH <- c(varimax = "最大變異法（Varimax）", quartimax = "四次方最大法（Quartimax）",
                 equamax = "均等最大法（Equamax）", bentlerT = "Bentler 正交轉軸法（bentlerT）",
                 geominT = "Geomin 正交轉軸法（geominT）")
ROTATE_OBL <- c(promax = "最優斜交法（Promax）", oblimin = "直接斜交法（Oblimin）",
                simplimax = "Simplimax 斜交轉軸法", bentlerQ = "Bentler 斜交轉軸法（bentlerQ）",
                biquartimin = "雙四次方最小法（Biquartimin）", cluster = "叢集轉軸法（Cluster）",
                geominQ = "Geomin 斜交轉軸法（geominQ）")
ROTATE_LAB <- c(ROTATE_ORTH, ROTATE_OBL, none = "未轉軸")
OBLIQUE <- names(ROTATE_OBL)

# ======================================================================
# 探索性因素分析
# o：extract、rotate、nf_mode（parallel / eigen / fixed）、nf、hide_small
# ======================================================================
# 因素分析核心：回傳排序並調整正負號後的負荷量等（探索性因素分析與量表效度共用）
# o$nf_mode 可為 one（只萃取一個因素）、parallel、eigen、fixed
# psych 的 Varimax 用 stats::varimax 預設的收斂標準（eps = 1e-5），轉軸未完全收斂，
# 轉軸後平方和負荷量會和 SPSS 差到小數第三位；改為先不轉軸，再以嚴格收斂標準做 Kaiser 常態化 Varimax
psy_efa <- function(m, nf, extract, rot, gam = list()) {
  vmx <- identical(rot, "varimax") && nf > 1
  fit <- if (extract == "pc") do.call(psych::principal, c(list(m, nfactors = nf, rotate = if (vmx) "none" else rot), gam))
         else do.call(psych::fa, c(list(m, nfactors = nf, fm = extract, rotate = if (vmx) "none" else rot), gam))
  if (vmx) {
    L0 <- unclass(fit$loadings)[, seq_len(nf), drop = FALSE]
    L1 <- unclass(stats::varimax(L0, normalize = TRUE, eps = 1e-12)$loadings)
    dimnames(L1) <- dimnames(L0)
    fit$loadings <- structure(L1, class = "loadings"); fit$Vaccounted <- NULL
  }
  fit
}
efa_fit <- function(m, o) {
  p <- ncol(m)
  R <- stats::cor(m)
  ev <- eigen(R, symmetric = TRUE, only.values = TRUE)$values
  pa <- NULL
  nf <- switch(o$nf_mode %||% "one",
    one = 1L,
    fixed = as.integer(o$nf %||% 1),
    eigen = sum(ev > 1),
    parallel = {
      set.seed(2026)
      utils::capture.output(pa <- suppressWarnings(suppressMessages(
        psych::fa.parallel(m, fa = "pc", plot = FALSE, n.iter = 50))))
      pa$ncomp
    })
  if (is.na(nf) || nf < 1) nf <- 1
  nf <- as.integer(min(nf, p - 1))
  rotate <- if (nf == 1) "none" else o$rotate %||% "varimax"
  # Biquartimin 即 γ = 0.5 的 Oblimin（psych 內建的 biquartimin 在新版會出錯，改用 GPArotation 計算，結果相同）
  rot <- if (rotate == "biquartimin") "oblimin" else rotate
  gam <- if (rotate == "biquartimin") list(gam = 0.5) else list()
  extract <- o$extract %||% "pc"
  fit <- tryCatch(suppressWarnings(suppressMessages(psy_efa(m, nf, extract, rot, gam))),
    error = function(e) e)
  if (inherits(fit, "error")) return(list(error = conditionMessage(fit)))
  L <- unclass(fit$loadings)[, seq_len(nf), drop = FALSE]
  va <- fit$Vaccounted
  ss <- if (!is.null(va) && "SS loadings" %in% rownames(va)) va["SS loadings", seq_len(nf)] else colSums(L^2)
  ord <- order(-ss); L <- L[, ord, drop = FALSE]; ss <- ss[ord]
  sg <- ifelse(colSums(L) < 0, -1, 1)
  L <- sweep(L, 2, sg, "*")
  Phi <- if (!is.null(fit$Phi)) fit$Phi[ord, ord, drop = FALSE] * outer(sg, sg) else NULL
  list(nf = nf, L = L, h2 = as.numeric(fit$communality), ss = ss, pv = ss / p * 100, pa = pa, Phi = Phi,
       rotate = rotate, extract = extract, oblique = rotate %in% OBLIQUE, n_eigen1 = sum(ev > 1))
}

efa_tables <- function(items, ctx, o) {
  if (length(items) < 3) return(list())
  d <- ctx$opts$d
  m <- sapply(items, function(v) as.numeric(ctx$dat[[v]]))
  m <- m[stats::complete.cases(m), , drop = FALSE]
  n <- nrow(m); p <- ncol(m)
  if (n < p + 2) return(msg_table(T_("探索性因素分析"), T_("有效樣本數不足，無法進行因素分析。")))
  R <- stats::cor(m)
  ev <- eigen(R, symmetric = TRUE, only.values = TRUE)$values
  pa <- NULL
  nf <- switch(o$nf_mode,
    fixed = as.integer(o$nf %||% 1),
    eigen = sum(ev > 1),
    parallel = {
      set.seed(2026)
      utils::capture.output(pa <- suppressWarnings(suppressMessages(
        psych::fa.parallel(m, fa = "pc", plot = FALSE, n.iter = 50))))
      pa$ncomp
    })
  if (is.na(nf) || nf < 1) nf <- 1
  nf <- min(nf, p - 1)
  # Biquartimin 即 γ = 0.5 的 Oblimin（psych 內建的 biquartimin 在新版會出錯，改用 GPArotation 計算，結果相同）
  rot <- if (o$rotate == "biquartimin") "oblimin" else o$rotate
  gam <- if (o$rotate == "biquartimin") list(gam = 0.5) else list()
  fit <- tryCatch(suppressWarnings(suppressMessages(psy_efa(m, nf, o$extract, rot, gam))),
    error = function(e) e)
  if (inherits(fit, "error")) return(msg_table(T_("探索性因素分析"), paste(T_("因素分析無法估計："), conditionMessage(fit))))

  L <- unclass(fit$loadings)[, seq_len(nf), drop = FALSE]
  va <- fit$Vaccounted
  ss <- if (!is.null(va) && "SS loadings" %in% rownames(va)) va["SS loadings", seq_len(nf)] else colSums(L^2)
  ord <- order(-ss); L <- L[, ord, drop = FALSE]; ss <- ss[ord]
  L <- sweep(L, 2, ifelse(colSums(L) < 0, -1, 1), "*")
  Phi <- if (!is.null(fit$Phi)) fit$Phi[ord, ord, drop = FALSE] * outer(sign(colSums(unclass(fit$loadings)[, ord, drop = FALSE])), sign(colSums(unclass(fit$loadings)[, ord, drop = FALSE]))) else NULL
  h2 <- fit$communality[items]
  prim <- apply(abs(L), 1, which.max)
  io <- order(prim, -abs(L[cbind(seq_len(p), prim)]))

  # ---- KMO 與 Bartlett ----
  e <- efa_one(m)
  t_kmo <- apa_table(T_("KMO 與 Bartlett 球形檢定"), data.frame(
      a = c(T_("KMO 取樣適切性量數"), T_("Bartlett 球形檢定"), "", ""),
      b = c("", T_("近似卡方分配"), T_("自由度"), T_("顯著性")),
      c = c(fmt(e$kmo, d, FALSE), fmt(e$bart, d), as.character(e$bart_df), fmt_p(e$bart_p))),
    labels = c(T_("檢定"), "", T_("數值")), merge_v = 1, left = 1:2, hmerges = list(list(i = 1, j = 1:2)),
    notes = sprintf(T_("<i>N</i> = %d。"), n))

  # ---- 因素負荷量 ----
  fac_names <- paste0(T_("因素"), zh_num(seq_len(nf)))
  cells <- sapply(seq_len(nf), function(j) {
    v <- fmt(L[io, j], d, FALSE)
    if (isTRUE(o$hide_small)) v[abs(L[io, j]) < .30] <- ""
    is_p <- prim[io] == j
    v[is_p] <- paste0("<b>", v[is_p], "</b>")
    v
  })
  if (nf == 1) cells <- matrix(cells, ncol = 1)
  body <- data.frame(a = vapply(items[io], lab, "", ctx = ctx), cells, h = fmt(h2[io], d, FALSE), stringsAsFactors = FALSE)
  oblique <- o$rotate %in% OBLIQUE
  pv <- ss / p * 100
  foot <- data.frame(
    a = c(if (o$rotate == "none") T_("特徵值") else T_("轉軸後平方和負荷量"), T_("解釋變異量（%）"), if (!oblique) T_("累積解釋變異量（%）")),
    rbind(fmt(ss, d), fmt(pv, d), if (!oblique) fmt(cumsum(pv), d)), h = "", stringsAsFactors = FALSE)
  names(foot) <- names(body)
  notes <- c(sprintf(T_("萃取方法：%s；轉軸方法：%s。"), T_(EXTRACT_LAB[o$extract]), T_(ROTATE_LAB[o$rotate])),
             switch(o$nf_mode, parallel = T_("因素個數依平行分析決定。"), eigen = T_("因素個數依特徵值大於 1 決定。"),
                    fixed = T_("因素個數由研究者自訂。")),
             T_("粗體為各題目負荷量最高的因素。"))
  if (oblique) notes <- c(notes, T_("斜交轉軸下呈現樣式矩陣（pattern matrix）；因素間有相關，故不呈現累積解釋變異量。"))
  if (isTRUE(o$hide_small)) notes <- c(notes, T_("絕對值小於 .30 的負荷量不顯示。"))
  weak <- items[apply(abs(L), 1, max) < .40]
  if (length(weak)) notes <- c(notes, sprintf(T_("%s 的最高負荷量小於 .40，可考慮刪除。"), paste(weak, collapse = T_("、"))))
  if (!is.null(ctx$w)) notes <- c(notes, T_("因素分析未加權。"))
  wu_efa <- wu_par(sprintf(T_("探索性因素分析結果如{TAB}所示。KMO 值為 %s，Bartlett 球形檢定達%s（χ²(%d) = %s, %s），%s。以%s萃取、%s轉軸後，共得到 %d 個因素，%s；各題在所屬因素的負荷量%s%s。"),
      fmt(e$kmo, d, FALSE), if (wu_sig(e$bart_p)) T_("顯著") else T_("不顯著"), as.integer(e$bart_df), fmt(e$bart, 2), wu_p(e$bart_p),
      if (isTRUE(e$kmo >= .70) && wu_sig(e$bart_p)) T_("適合進行因素分析") else if (wu_sig(e$bart_p)) T_("尚可進行因素分析") else T_("不太適合進行因素分析"),
      T_(EXTRACT_LAB[o$extract]), T_(ROTATE_LAB[o$rotate]), nf,
      if (oblique) sprintf(T_("各因素解釋變異量%s%%"), wu_range(pv, 2, TRUE)) else sprintf(T_("累積解釋變異量為 %s%%"), fmt(sum(pv), 2)),
      wu_range(abs(L[cbind(seq_len(p), prim)]), d),
      if (length(weak)) sprintf(T_("，其中%s的負荷量小於 .40，可考慮刪除"), wu_some(vapply(weak, wu_lab, "", ctx = ctx))) else T_("，皆大於 .40")))
  t_load <- apa_table(T_("探索性因素分析之因素負荷量"), rbind(body, foot),
                      labels = c(T_("題目"), fac_names, T_("共同性")), seps = p, left = 1, notes = notes, writeup = wu_efa)
  out <- list(t_kmo, t_load)

  # ---- 斜交轉軸：因素相關 ----
  if (oblique && nf > 1 && !is.null(Phi)) {
    cm <- matrix("", nf, nf)
    for (i in 1:nf) for (j in 1:nf) cm[i, j] <- if (i == j) "—" else if (i > j) fmt(Phi[i, j], d, FALSE) else ""
    out <- c(out, list(apa_table(T_("因素間相關矩陣"), data.frame(a = fac_names, cm), labels = c(T_("因素"), fac_names))))
  }
  # ---- 平行分析 ----
  if (!is.null(pa)) {
    k <- min(p, max(nf + 3, 5))
    out <- c(out, list(apa_table(T_("平行分析結果"), data.frame(
      a = as.character(seq_len(k)), b = fmt(pa$pc.values[1:k], d), c = fmt(pa$pc.sim[1:k], d),
      r = ifelse(seq_len(k) <= nf, T_("保留"), "")),
      labels = c(T_("成分"), T_("實際資料特徵值"), T_("隨機資料特徵值平均"), T_("結果")),
      notes = T_("隨機資料以 50 次模擬計算；實際特徵值大於隨機特徵值的成分予以保留。"))))
  }
  out
}

# ======================================================================
# 中介效果：Baron & Kenny 逐步迴歸＋Bootstrap 間接效果
# ======================================================================
MED_CACHE <- new.env()   # 同樣設定不重複做 Bootstrap

med_tables <- function(r, ctx, B = 5000, show = c("bk", "boot"), o = list()) {
  y <- r$dv; x <- r$iv; ms <- r$med; ctrl <- r$ctrl
  if (!length(y) || !length(x) || !length(ms)) return(list())
  y <- y[1]; x <- x[1]
  if (y %in% c(x, ms) || x %in% ms) return(msg_table(T_("中介效果分析"), T_("依變項、自變項與中介變項不能重複。")))
  serial <- identical(o$med_struct, "serial") && length(ms) >= 2
  if (length(r$mod)) {
    if (serial) return(msg_table(T_("中介效果分析"), T_("序列中介目前不能同時放入調節變項；請改選「平行中介」，或移除調節變項。")))
    return(modmed_tables(r, ctx, B, show, o))
  }
  if (serial) return(serial_tables(r, ctx, B, show))
  allv <- unique(c(y, x, ms, ctrl))
  specs <- c(lapply(ms, function(m) list(dv = m, ctrl = ctrl, iv = x, sample_vars = allv)),
             list(list(dv = y, ctrl = ctrl, iv = x, sample_vars = allv)),
             list(list(dv = y, ctrl = ctrl, iv = c(x, ms), sample_vars = allv)))
  bk <- reg_table(specs, ctx, title = T_("中介效果之逐步迴歸分析（Baron & Kenny）"))
  bk[[1]]$notes <- append(bk[[1]]$notes, sprintf(T_("　　各模型使用相同樣本。前 %d 個模型檢驗自變項對中介變項的影響，最後兩個模型分別檢驗自變項的總效果，以及納入中介變項後的直接效果。"), length(ms)), after = 1)
  if (length(bk) && !is.null(bk[[1]]$df)) bk[[1]]$writeup <- wu_med_bk(specs, ctx, x, ms, y)

  if (!"boot" %in% show) return(if ("bk" %in% show) bk else list())
  # ---- Bootstrap ----
  n0 <- nrow(ctx$dat)
  ex <- lapply(ctrl, function(v) expand_var(ctx$dat[[v]], v, get_type(v, ctx), ctx$meta)$X)
  C <- if (length(ex)) as.matrix(do.call(cbind, ex)) else matrix(numeric(0), n0, 0)
  Y <- as.numeric(ctx$dat[[y]]); X <- as.numeric(ctx$dat[[x]])
  M <- sapply(ms, function(v) as.numeric(ctx$dat[[v]])); if (!is.matrix(M)) M <- matrix(M, ncol = length(ms))
  w <- ctx$w %||% rep(1, n0)
  ok <- stats::complete.cases(cbind(Y, X, M, C, w))
  Y <- Y[ok]; X <- X[ok]; M <- M[ok, , drop = FALSE]; C <- C[ok, , drop = FALSE]; w <- w[ok]
  if (ncol(C)) C <- C[, apply(C, 2, stats::var) > 0, drop = FALSE]
  n <- length(Y); k <- length(ms)
  if (n < ncol(C) + k + 5) return(c(bk, msg_table(T_("中介效果之 Bootstrap 分析"), T_("有效樣本數不足。"))))
  # 以正規方程式求係數（比 qr 快）；重抽時若矩陣不可逆就記為 NA
  est <- function(idx) {
    sw <- sqrt(w[idx]); Xi <- X[idx]; Mi <- M[idx, , drop = FALSE]
    base <- cbind(1, Xi, C[idx, , drop = FALSE]) * sw
    full <- cbind(1, Xi, Mi, C[idx, , drop = FALSE]) * sw
    tryCatch({
      ab <- solve(crossprod(base), crossprod(base, cbind(Mi, Y[idx]) * sw))
      cf <- solve(crossprod(full), crossprod(full, Y[idx] * sw))
      a <- ab[2, seq_len(k)]; b <- cf[2 + seq_len(k), 1]
      c(ab[2, k + 1], cf[2, 1], a * b, sum(a * b))
    }, error = function(e) rep(NA_real_, k + 3))
  }
  pt <- est(seq_len(n))
  key <- paste(y, x, paste(ms, collapse = ","), paste(colnames(C), collapse = ","), B, n, round(sum(w * Y), 6), round(sum(X * M), 6))
  bs <- MED_CACHE[[key]]
  if (is.null(bs)) {
    set.seed(2026)
    bs <- vapply(seq_len(B), function(i) est(sample.int(n, n, replace = TRUE)), numeric(length(pt)))
    MED_CACHE[[key]] <- bs
  }
  se <- apply(bs, 1, stats::sd, na.rm = TRUE)
  ci <- apply(bs, 1, stats::quantile, probs = c(.025, .975), na.rm = TRUE)
  d <- ctx$opts$d
  xl <- lab(x, ctx); yl <- lab(y, ctx); ml <- vapply(ms, lab, "", ctx = ctx)
  rows <- c(T_("總效果（<i>c</i>）"), T_("直接效果（<i>c</i>′）"), if (k == 1) T_("間接效果（<i>a</i> × <i>b</i>）") else paste0(T_("間接效果"), seq_len(k)),
            if (k > 1) T_("總間接效果"))
  paths <- c(paste(xl, "→", yl), paste(xl, "→", yl), paste(xl, "→", ml, "→", yl), if (k > 1) T_("所有間接路徑合計"))
  idx <- if (k > 1) seq_along(pt) else 1:3
  sig <- ifelse(ci[1, idx] > 0 | ci[2, idx] < 0, "*", "")
  df <- data.frame(a = rows, b = paths, e = paste0(fmt(pt[idx], d), sig), s = fmt(se[idx], d),
                   l = fmt(ci[1, idx], d), u = fmt(ci[2, idx], d), stringsAsFactors = FALSE)
  notes <- c(sprintf(T_("效果值為未標準化係數；採 Bootstrap 重抽 %d 次，以百分位數法估計 95%% 信賴區間（<i>N</i> = %d）。"), B, n),
             T_("*95% 信賴區間不包含 0，表示該效果達顯著。"),
             if (length(ctrl)) T_("已納入控制變項。"),
             if (!is.null(ctx$w)) T_("Bootstrap 時以權數進行加權最小平方估計。"))
  ind <- vapply(seq_len(k), function(j) {
    lo <- ci[1, 2 + j]; hi <- ci[2, 2 + j]; sg <- lo > 0 | hi < 0
    sprintf(T_("%s透過%s影響%s的間接效果為 %s（95%% CI [%s, %s]），%s"), wu_q(xl), wu_q(ml[j]), wu_q(yl), fmt(pt[2 + j], d), fmt(lo, d), fmt(hi, d),
            if (isTRUE(sg)) T_("信賴區間不包含 0，中介效果成立") else T_("信賴區間包含 0，中介效果不成立"))
  }, "")
  dsig <- ci[1, 2] > 0 | ci[2, 2] < 0
  wu_b <- wu_par(sprintf(T_("Bootstrap 分析結果如{TAB}所示（重抽 %d 次）。"), B), wu_end(paste(ind, collapse = T_("；"))),
                 sprintf(T_("納入中介變項後，直接效果為 %s（95%% CI [%s, %s]），%s。"), fmt(pt[2], d), fmt(ci[1, 2], d), fmt(ci[2, 2], d),
                         if (isTRUE(dsig)) T_("仍達顯著") else T_("不再顯著")))
  boot <- apa_table(T_("中介效果之 Bootstrap 分析"), df,
                    labels = c(T_("效果"), T_("路徑"), T_("效果值"), "Boot <i>SE</i>", T_("下限"), T_("上限")),
                    top = list(list(values = c(T_("效果"), T_("路徑"), T_("效果值"), "Boot <i>SE</i>", T_("Bootstrap 95% 信賴區間")), widths = c(1, 1, 1, 1, 2))),
                    seps = 2, left = 1:2, notes = notes, writeup = wu_b)
  c(if ("bk" %in% show) bk, list(boot))
}

# Baron 與 Kenny（1986）四步驟的寫法範例
wu_med_bk <- function(specs, ctx, x, ms, y) {
  lab <- wu_lab
  fs <- lapply(specs, fit_model, ctx = ctx, family = "linear")
  if (any(vapply(fs, function(f) is.null(f) || !is.null(f$error), TRUE))) return(character())
  getb <- function(f, v) { r <- f$co[f$co$key == v, ]; if (!nrow(r)) c(b = NA, p = NA) else c(b = r$beta, p = r$p) }
  bs <- function(z) sprintf("β = %s, %s", fmt(z[["b"]], 2, FALSE), wu_p(z[["p"]]))
  k <- length(ms); a <- lapply(seq_len(k), function(j) getb(fs[[j]], x))
  ctot <- getb(fs[[k + 1]], x); cdir <- getb(fs[[k + 2]], x); b <- lapply(ms, function(m) getb(fs[[k + 2]], m))
  s1 <- sprintf(T_("中介效果依 Baron 與 Kenny（1986）的步驟檢驗，結果如{TAB}所示。首先，%s對%s的總效果%s（%s）。"), lab(x, ctx), lab(y, ctx),
                if (wu_sig(ctot[["p"]])) T_("達顯著") else T_("未達顯著"), bs(ctot))
  s2 <- wu_end(paste(vapply(seq_len(k), function(j) sprintf(T_("%s對%s的影響%s（%s）"), lab(x, ctx), lab(ms[j], ctx),
                                                            if (wu_sig(a[[j]][["p"]])) T_("達顯著") else T_("未達顯著"), bs(a[[j]])), ""), collapse = T_("；")))
  s3 <- sprintf(T_("同時納入中介變項後，%s；%s對%s的直接效果%s（%s）%s。"),
                paste(vapply(seq_len(k), function(j) sprintf(T_("%s對%s的影響%s（%s）"), lab(ms[j], ctx), lab(y, ctx),
                                                             if (wu_sig(b[[j]][["p"]])) T_("達顯著") else T_("未達顯著"), bs(b[[j]])), ""), collapse = T_("，")),
                lab(x, ctx), lab(y, ctx), if (wu_sig(cdir[["p"]])) T_("仍達顯著") else T_("不再顯著"), bs(cdir),
                if (wu_sig(cdir[["p"]]) && abs(cdir[["b"]]) < abs(ctot[["b"]])) sprintf(T_("，但較總效果（β = %s）降低"), fmt(ctot[["b"]], 2, FALSE)) else "")
  ok_med <- vapply(seq_len(k), function(j) wu_sig(a[[j]][["p"]]) && wu_sig(b[[j]][["p"]]), TRUE)
  s4 <- if (!any(ok_med)) T_("由於中介路徑未同時達顯著，中介效果不成立。")
        else sprintf(T_("因此，%s在%s與%s之間具有%s中介效果。"), wu_and(vapply(ms[ok_med], lab, "", ctx = ctx)), lab(x, ctx), lab(y, ctx),
                     if (wu_sig(cdir[["p"]])) T_("部分") else T_("完全"))
  wu_par(s1, s2, s3, s4, T_("建議再以 Bootstrap 信賴區間確認間接效果是否顯著。"))
}

# ---- 序列中介與被調節中介共用的工具 ----
# vars：具名的數值向量清單；回傳有效樣本的矩陣、控制變項矩陣與權數
med_data <- function(ctx, vars, ctrl) {
  n0 <- nrow(ctx$dat)
  ex <- lapply(ctrl, function(v) expand_var(ctx$dat[[v]], v, get_type(v, ctx), ctx$meta)$X)
  C <- if (length(ex)) as.matrix(do.call(cbind, ex)) else matrix(numeric(0), n0, 0)
  V <- do.call(cbind, vars); colnames(V) <- names(vars)
  w <- ctx$w %||% rep(1, n0)
  ok <- stats::complete.cases(cbind(V, C, w))
  C <- C[ok, , drop = FALSE]
  if (ncol(C)) C <- C[, apply(C, 2, stats::var) > 0, drop = FALSE]
  list(V = V[ok, , drop = FALSE], C = C, w = w[ok], ok = ok, n = sum(ok))
}

# 加權最小平方（正規方程式）
wls_coef <- function(D, y, sw) { Dw <- D * sw; solve(crossprod(Dw), crossprod(Dw, y * sw)) }

boot_run <- function(key, n, B, est) {
  bs <- MED_CACHE[[key]]
  if (is.null(bs)) {
    set.seed(2026)
    bs <- vapply(seq_len(B), function(i) est(sample.int(n, n, replace = TRUE)), numeric(length(est(seq_len(n)))))
    if (!is.matrix(bs)) bs <- matrix(bs, nrow = 1)
    MED_CACHE[[key]] <- bs
  }
  bs
}

boot_ci <- function(bs) {
  list(se = apply(bs, 1, stats::sd, na.rm = TRUE),
       ci = apply(bs, 1, stats::quantile, probs = c(.025, .975), na.rm = TRUE))
}

sig_ci <- function(lo, hi) ifelse(!is.na(lo) & (lo > 0 | hi < 0), "*", "")

# ======================================================================
# 序列中介（PROCESS Model 6）：M1 → M2 → … 依放入順序
# ======================================================================
serial_tables <- function(r, ctx, B = 5000, show = c("bk", "boot")) {
  y <- r$dv[1]; x <- r$iv[1]; ms <- r$med; ctrl <- r$ctrl; k <- length(ms)
  if (k > 4) return(msg_table(T_("序列中介分析"), T_("序列中介最多放 4 個中介變項。")))
  allv <- unique(c(y, x, ms, ctrl)); d <- ctx$opts$d
  xl <- lab(x, ctx); yl <- lab(y, ctx); ml <- vapply(ms, lab, "", ctx = ctx)
  out <- list()
  if ("bk" %in% show) {
    specs <- c(lapply(seq_len(k), function(j) list(dv = ms[j], ctrl = ctrl, iv = c(x, ms[seq_len(j - 1)]), sample_vars = allv)),
               list(list(dv = y, ctrl = ctrl, iv = x, sample_vars = allv)),
               list(list(dv = y, ctrl = ctrl, iv = c(x, ms), sample_vars = allv)))
    out <- reg_table(specs, ctx, title = T_("序列中介之迴歸分析（PROCESS Model 6）"))
    out[[1]]$notes <- append(out[[1]]$notes, sprintf(T_("　　各模型使用相同樣本。中介變項依放入順序排列（%s），每個中介變項以自變項及排在前面的中介變項預測；最後兩個模型分別為總效果與直接效果。"),
      paste(ml, collapse = " → ")), after = 1)
  }
  if (!"boot" %in% show) return(out)
  dd <- med_data(ctx, c(list(Y = as.numeric(ctx$dat[[y]]), X = as.numeric(ctx$dat[[x]])),
                        stats::setNames(lapply(ms, function(v) as.numeric(ctx$dat[[v]])), paste0("M", seq_len(k)))), ctrl)
  n <- dd$n
  if (n < ncol(dd$C) + k + 5) return(c(out, msg_table(T_("序列中介之 Bootstrap 分析"), T_("有效樣本數不足。"))))
  Y <- dd$V[, "Y"]; X <- dd$V[, "X"]; M <- dd$V[, paste0("M", seq_len(k)), drop = FALSE]; C <- dd$C; w <- dd$w
  paths <- unlist(lapply(seq_len(k), function(s) utils::combn(k, s, simplify = FALSE)), recursive = FALSE)
  paths <- paths[order(vapply(paths, `[`, 0, 1), vapply(paths, length, 0))]   # 依第一個中介變項排序
  est <- function(idx) {
    sw <- sqrt(w[idx]); Xi <- X[idx]; Mi <- M[idx, , drop = FALSE]; Ci <- C[idx, , drop = FALSE]
    tryCatch({
      a <- numeric(k); dm <- matrix(0, k, k)
      for (j in seq_len(k)) {
        cf <- wls_coef(cbind(1, Xi, Mi[, seq_len(j - 1), drop = FALSE], Ci), Mi[, j], sw)
        a[j] <- cf[2]; if (j > 1) dm[seq_len(j - 1), j] <- cf[2 + seq_len(j - 1)]
      }
      ct <- wls_coef(cbind(1, Xi, Ci), Y[idx], sw)[2]
      cf <- wls_coef(cbind(1, Xi, Mi, Ci), Y[idx], sw); b <- cf[2 + seq_len(k)]
      ind <- vapply(paths, function(s) {
        e <- a[s[1]]
        if (length(s) > 1) for (i in 2:length(s)) e <- e * dm[s[i - 1], s[i]]
        e * b[s[length(s)]]
      }, 0)
      c(ct, cf[2], ind, sum(ind))
    }, error = function(e) rep(NA_real_, length(paths) + 3))
  }
  pt <- est(seq_len(n))
  key <- paste("serial", y, x, paste(ms, collapse = ","), paste(colnames(C), collapse = ","), B, n, round(sum(w * Y), 6), round(sum(X * M[, 1]), 6))
  bc <- boot_ci(boot_run(key, n, B, est))
  rows <- c(T_("總效果（<i>c</i>）"), T_("直接效果（<i>c</i>′）"), paste0(T_("間接效果"), seq_along(paths)), T_("總間接效果"))
  plab <- c(paste(xl, "→", yl), paste(xl, "→", yl),
            vapply(paths, function(s) paste(c(xl, ml[s], yl), collapse = " → "), ""), T_("所有間接路徑合計"))
  df <- data.frame(a = rows, b = plab, e = paste0(fmt(pt, d), sig_ci(bc$ci[1, ], bc$ci[2, ])), s = fmt(bc$se, d),
                   l = fmt(bc$ci[1, ], d), u = fmt(bc$ci[2, ], d), stringsAsFactors = FALSE)
  notes <- c(sprintf(T_("效果值為未標準化係數；採 Bootstrap 重抽 %d 次，以百分位數法估計 95%% 信賴區間（<i>N</i> = %d）。"), B, n),
             T_("*95% 信賴區間不包含 0，表示該效果達顯著。"),
             if (length(ctrl)) T_("已納入控制變項。"),
             if (!is.null(ctx$w)) T_("Bootstrap 時以權數進行加權最小平方估計。"))
  c(out, list(apa_table(T_("序列中介之 Bootstrap 分析（PROCESS Model 6）"), df,
    labels = c(T_("效果"), T_("路徑"), T_("效果值"), "Boot <i>SE</i>", T_("下限"), T_("上限")),
    top = list(list(values = c(T_("效果"), T_("路徑"), T_("效果值"), "Boot <i>SE</i>", T_("Bootstrap 95% 信賴區間")), widths = c(1, 1, 1, 1, 2))),
    seps = c(2, length(rows) - 1), left = 1:2, notes = notes,
    writeup = wu_boot(plab[2 + seq_along(paths)], pt[2 + seq_along(paths)], bc$ci[1, 2 + seq_along(paths)], bc$ci[2, 2 + seq_along(paths)], d,
                      sprintf(T_("序列中介的 Bootstrap 分析結果如{TAB}所示（重抽 %d 次）。"), B)))))
}

# Bootstrap 間接效果的寫法範例：信賴區間不含 0 的路徑逐一寫，其餘合併
wu_boot <- function(paths, est, lo, hi, d, intro) {
  sg <- !is.na(lo) & (lo > 0 | hi < 0)
  one <- function(i) sprintf(T_("%s的間接效果為 %s（95%% CI [%s, %s]）"), paths[i], fmt(est[i], d), fmt(lo[i], d), fmt(hi[i], d))
  s1 <- if (any(sg)) sprintf(T_("%s，信賴區間皆不包含 0，間接效果達顯著。"), paste(vapply(which(sg), one, ""), collapse = T_("；"))) else ""
  s2 <- if (any(!sg)) sprintf(if (any(sg)) T_("其餘路徑（%s）的信賴區間包含 0，間接效果不顯著。") else T_("各間接路徑（%s）的信賴區間皆包含 0，間接效果皆不顯著。"),
                             paste(paths[!sg], collapse = T_("；"))) else ""
  wu_par(intro, s1, s2)
}

# ======================================================================
# 被調節的中介（PROCESS Model 5、7、8、14、15、58、59）
# o$med_wpaths：W 調節的路徑，"a"（X→M）、"b"（M→Y）、"c"（X→Y 直接效果）
# ======================================================================
MODMED_NUM <- c(a = 7, c = 5, ac = 8, b = 14, bc = 15, ab = 58, abc = 59)
modmed_model <- function(paths) {
  k <- paste(intersect(c("a", "b", "c"), paths), collapse = "")
  if (!nzchar(k)) NA else MODMED_NUM[[k]]
}

modmed_tables <- function(r, ctx, B = 5000, show = c("bk", "boot"), o = list()) {
  y <- r$dv[1]; x <- r$iv[1]; ms <- r$med; ctrl <- r$ctrl; wv <- r$mod[1]; k <- length(ms)
  ttl <- T_("被調節的中介效果分析")
  if (wv %in% c(y, x, ms)) return(msg_table(ttl, T_("調節變項不能與依變項、自變項或中介變項重複。")))
  wp <- intersect(c("a", "b", "c"), o$med_wpaths %||% "a")
  if (!length(wp)) return(msg_table(ttl, T_("請在分析選項勾選調節變項影響的路徑（X → M、M → Y 或 X → Y）。")))
  pa <- "a" %in% wp; pb <- "b" %in% wp; pc <- "c" %in% wp
  mn <- modmed_model(wp); d <- ctx$opts$d
  xl <- lab(x, ctx); yl <- lab(y, ctx); ml <- vapply(ms, lab, "", ctx = ctx); wl <- lab(wv, ctx)
  # 調節變項：連續或兩組類別（0/1）
  wtype <- get_type(wv, ctx); wraw <- ctx$dat[[wv]]
  if (identical(wtype, "cont")) Wv <- as.numeric(wraw) else {
    lv <- var_levels(wraw, wv, ctx$meta)
    if (nrow(lv) != 2) return(msg_table(ttl, T_("類別型調節變項目前只支援兩組；請改為連續變項，或先合併組別。")))
    Wv <- ifelse(is.na(wraw), NA, as.numeric(as.character(wraw) != wtype))
  }
  dd <- med_data(ctx, c(list(Y = as.numeric(ctx$dat[[y]]), X = as.numeric(ctx$dat[[x]]), W = Wv),
                        stats::setNames(lapply(ms, function(v) as.numeric(ctx$dat[[v]])), paste0("M", seq_len(k)))), ctrl)
  n <- dd$n; w <- dd$w
  if (n < ncol(dd$C) + 2 * k + 8) return(msg_table(ttl, T_("有效樣本數不足。")))
  wo <- if (is.null(ctx$w)) NULL else w
  # 平均數中心化（類別調節變項維持 0/1）
  Xc <- dd$V[, "X"] - wmean(dd$V[, "X"], wo)
  if (identical(wtype, "cont")) {
    Wc <- dd$V[, "W"] - wmean(dd$V[, "W"], wo); s <- wsd(dd$V[, "W"], wo); mW <- wmean(dd$V[, "W"], wo)
    lev <- c(-s, 0, s); lev_lab <- c(T_("低（平均數 − 1 個標準差）"), T_("平均數"), T_("高（平均數 + 1 個標準差）")); lev_raw <- mW + lev
    wlab <- paste0(wl, T_("（平均數中心化）"))
  } else {
    Wc <- dd$V[, "W"]; lev <- c(0, 1)
    refl <- lv$label[lv$value == wtype]; other <- lv$label[lv$value != wtype]
    lev_lab <- c(refl, other); lev_raw <- NULL; wlab <- sprintf(T_("%s（%s=0）"), wl, refl)
  }
  M <- dd$V[, paste0("M", seq_len(k)), drop = FALSE]
  Mc <- if (pb) sweep(M, 2, apply(M, 2, wmean, w = wo)) else M
  Y <- dd$V[, "Y"]; C <- dd$C

  # ---- 迴歸係數表（用 reg_table，會套用權數、穩健標準誤） ----
  cx <- ctx; n0 <- nrow(ctx$dat)
  inj <- function(nm, v, label) {
    full <- rep(NA_real_, n0); full[dd$ok] <- v
    cx$dat[[nm]] <<- full; cx$meta$label[[nm]] <<- label; cx$vtype[[nm]] <<- "cont"
  }
  inj(".xc", Xc, paste0(xl, T_("（平均數中心化）"))); inj(".wc", Wc, wlab); inj(".xw", Xc * Wc, paste0(xl, " × ", wl))
  mvars <- ms
  if (pb) {
    mvars <- paste0(".mc", seq_len(k))
    for (j in seq_len(k)) {
      inj(mvars[j], Mc[, j], paste0(ml[j], T_("（平均數中心化）")))
      inj(paste0(".mw", j), Mc[, j] * Wc, paste0(ml[j], " × ", wl))
    }
  }
  allv <- unique(c(y, x, ms, wv, ctrl, ".xc"))
  specs <- c(lapply(seq_len(k), function(j) list(dv = ms[j], ctrl = ctrl, iv = c(".xc", if (pa) c(".wc", ".xw")), sample_vars = allv)),
             list(list(dv = y, ctrl = ctrl, iv = c(".xc", mvars, if (pb || pc) ".wc", if (pb) paste0(".mw", seq_len(k)), if (pc) ".xw"), sample_vars = allv)))
  out <- list()
  fy <- fit_model(specs[[k + 1]], cx)
  if ("bk" %in% show) {
    out <- reg_table(specs, cx, title = sprintf(T_("被調節的中介效果之迴歸分析（PROCESS Model %d）"), mn))
    out[[1]]$notes <- append(out[[1]]$notes, sprintf(T_("　　各模型使用相同樣本。%s以平均數中心化後再相乘；前 %d 個模型預測中介變項，最後一個模型預測依變項。"),
      paste(c(xl, if (identical(wtype, "cont")) wl, if (pb) T_("中介變項")), collapse = T_("、")), k), after = 1)
  }
  # ---- 直接效果（依變項模型的係數與變異數，含穩健標準誤） ----
  if (!is.null(fy) && is.null(fy$error)) {
    bb <- stats::setNames(fy$co$B, fy$co$key); V <- fy$vc
    dlev <- if (pc) lev else 0
    dr <- lapply(dlev, function(v) {
      e <- bb[".xc"] + (if (pc) bb[".xw"] * v else 0)
      se <- sqrt(V[".xc", ".xc"] + (if (pc) v^2 * V[".xw", ".xw"] + 2 * v * V[".xc", ".xw"] else 0))
      tv <- e / se; p <- 2 * stats::pt(-abs(tv), fy$info$df); tc <- stats::qt(.975, fy$info$df)
      c(paste0(fmt(e, d), stars(p, ctx$opts$marginal)), fmt(se, d), fmt(tv, d), fmt(e - tc * se, d), fmt(e + tc * se, d))
    })
    ddf <- data.frame(a = if (pc) lev_lab else T_("（未受調節）"), do.call(rbind, dr), stringsAsFactors = FALSE)
    if (pc && !is.null(lev_raw)) ddf$a <- sprintf(T_("%s（%s）"), ddf$a, fmt(lev_raw, d))
    out <- c(out, list(apa_table(sprintf(T_("%s對%s的%s直接效果"), xl, yl, if (pc) T_("條件") else ""), ddf,
      labels = c(paste0(wl, T_("的水準")), T_("效果值"), "<i>SE</i>", "<i>t</i>", T_("下限"), T_("上限")),
      top = list(list(values = c(paste0(wl, T_("的水準")), T_("效果值"), "<i>SE</i>", "<i>t</i>", T_("95% 信賴區間")), widths = c(1, 1, 1, 1, 2))),
      notes = c(if (pc) sprintf(T_("直接效果受%s調節，表中為%s在不同水準下的直接效果。"), wl, wl)
                else sprintf(T_("本模型中%s未調節直接效果。"), wl), star_note(ctx$opts$marginal)))))
  }
  if (!"boot" %in% show) return(out)

  # ---- Bootstrap 條件間接效果與被調節的中介指標 ----
  L <- if (pa || pb) length(lev) else 1
  has_index <- xor(pa, pb)
  est <- function(idx) {
    sw <- sqrt(w[idx]); xi <- Xc[idx]; wi <- Wc[idx]; Ci <- C[idx, , drop = FALSE]
    tryCatch({
      Dm <- cbind(1, xi, if (pa) cbind(wi, xi * wi), Ci)
      am <- wls_coef(Dm, M[idx, , drop = FALSE], sw)          # 一次估計所有中介變項
      Mi <- Mc[idx, , drop = FALSE]
      Dy <- cbind(1, xi, Mi, if (pb || pc) wi, if (pb) Mi * wi, if (pc) xi * wi, Ci)
      cy <- wls_coef(Dy, Y[idx], sw)[, 1]
      b1 <- cy[2 + seq_len(k)]
      b3 <- if (pb) cy[2 + k + 1 + seq_len(k)] else rep(0, k)
      unlist(lapply(seq_len(k), function(j) {
        a1 <- am[2, j]; a3 <- if (pa) am[4, j] else 0
        vv <- if (L == 1) 0 else lev
        c((a1 + a3 * vv) * (b1[j] + b3[j] * vv), if (has_index) (if (pa) a3 * b1[j] else a1 * b3[j]))
      }))
    }, error = function(e) rep(NA_real_, k * (L + has_index)))
  }
  pt <- est(seq_len(n))
  key <- paste("modmed", y, x, wv, paste(ms, collapse = ","), paste(wp, collapse = ""), paste(colnames(C), collapse = ","), B, n,
               round(sum(w * Y), 6), round(sum(Xc * Wc), 6))
  bc <- boot_ci(boot_run(key, n, B, est))
  per <- L + has_index
  rows <- list(); seps <- integer()
  for (j in seq_len(k)) {
    ii <- (j - 1) * per + seq_len(per)
    lv_txt <- if (L == 1) T_("（未受調節）") else if (!is.null(lev_raw)) sprintf(T_("%s（%s）"), lev_lab, fmt(lev_raw, d)) else lev_lab
    rows[[j]] <- data.frame(m = ml[j], a = c(lv_txt, if (has_index) T_("被調節的中介指標")),
                            e = paste0(fmt(pt[ii], d), sig_ci(bc$ci[1, ii], bc$ci[2, ii])), s = fmt(bc$se[ii], d),
                            l = fmt(bc$ci[1, ii], d), u = fmt(bc$ci[2, ii], d), row.names = NULL, stringsAsFactors = FALSE)
    seps <- c(seps, j * per)
  }
  df <- do.call(rbind, rows)
  notes <- c(sprintf(T_("效果值為%s經由中介變項對%s的未標準化間接效果；採 Bootstrap 重抽 %d 次，以百分位數法估計 95%% 信賴區間（<i>N</i> = %d）。"), xl, yl, B, n),
             T_("*95% 信賴區間不包含 0，表示該效果達顯著。"),
             if (has_index) T_("被調節的中介指標（Hayes, 2015）的信賴區間不包含 0，表示間接效果會隨調節變項的水準而改變。"),
             if (pa && pb) T_("本模型中調節變項同時調節前、後半段路徑，間接效果與調節變項並非線性關係，因此沒有單一的被調節中介指標；可比較不同水準下的條件間接效果。"),
             if (!pa && !pb) T_("本模型中調節變項只調節直接效果，間接效果不隨調節變項改變。"),
             if (length(ctrl)) T_("已納入控制變項。"),
             if (!is.null(ctx$w)) T_("Bootstrap 時以權數進行加權最小平方估計。"))
  c(out, list(apa_table(sprintf(T_("條件間接效果之 Bootstrap 分析（PROCESS Model %d）"), mn), df,
    labels = c(T_("中介變項"), paste0(wl, T_("的水準")), T_("效果值"), "Boot <i>SE</i>", T_("下限"), T_("上限")),
    top = list(list(values = c(T_("中介變項"), paste0(wl, T_("的水準")), T_("效果值"), "Boot <i>SE</i>", T_("Bootstrap 95% 信賴區間")), widths = c(1, 1, 1, 1, 2))),
    seps = seps, merge_v = 1, left = 1:2, notes = notes, writeup = {
      lv_txt <- if (L == 1) T_("（未受調節）") else lev_lab
      idx_txt <- if (has_index) vapply(seq_len(k), function(j) {
        ii <- j * per; lo <- bc$ci[1, ii]; hi <- bc$ci[2, ii]; sg <- !is.na(lo) & (lo > 0 | hi < 0)
        sprintf(T_("經由%s的被調節中介指標為 %s（95%% CI [%s, %s]），%s"), wu_q(ml[j]), fmt(pt[ii], d), fmt(lo, d), fmt(hi, d),
                if (sg) sprintf(T_("信賴區間不包含 0，表示間接效果會隨%s改變"), wu_q(wl)) else sprintf(T_("信賴區間包含 0，間接效果未隨%s顯著改變"), wu_q(wl)))
      }, "") else character()
      cond <- unlist(lapply(seq_len(k), function(j) {
        ii <- (j - 1) * per + seq_len(L)
        vapply(seq_len(L), function(l) {
          lo <- bc$ci[1, ii[l]]; hi <- bc$ci[2, ii[l]]; sg <- !is.na(lo) & (lo > 0 | hi < 0)
          sprintf(T_("%s為%s時，經由%s的間接效果為 %s（95%% CI [%s, %s]，%s）"), wu_q(wl), lv_txt[l], wu_q(ml[j]), fmt(pt[ii[l]], d), fmt(lo, d), fmt(hi, d),
                  if (sg) T_("顯著") else T_("不顯著"))
        }, "")
      }))
      wu_par(sprintf(T_("被調節的中介效果以 Bootstrap 重抽 %d 次檢驗，結果如{TAB}所示。"), B),
             if (length(idx_txt)) wu_end(paste(idx_txt, collapse = T_("；"))) else "",
             wu_end(paste(cond, collapse = T_("；"))))
    })))
}

# ======================================================================
# 因果中介分析（Imai, Keele, & Tingley, 2010；R 套件 mediation）
# o：causal_sims（模擬次數）、causal_int（自變項 × 中介變項交互作用）、causal_sens（敏感度分析）
# ======================================================================
CAUSAL_CACHE <- new.env()

causal_tables <- function(r, ctx, o) {
  y <- r$dv; x <- r$iv; ms <- r$med; ctrl <- r$ctrl
  if (!length(y) || !length(x) || !length(ms)) return(list())
  y <- y[1]; x <- x[1]
  if (y %in% c(x, ms) || x %in% ms) return(list())
  d <- ctx$opts$d; sims <- as.integer(o$causal_sims %||% 1000); inter <- isTRUE(o$causal_int)
  n0 <- nrow(ctx$dat)
  ex <- lapply(ctrl, function(v) expand_var(ctx$dat[[v]], v, get_type(v, ctx), ctx$meta)$X)
  C <- if (length(ex)) do.call(cbind, ex) else NULL
  xt <- get_type(x, ctx); xraw <- ctx$dat[[x]]
  X <- if (identical(xt, "cont")) as.numeric(xraw) else ifelse(is.na(xraw), NA, as.numeric(as.character(xraw) != xt))
  w <- ctx$w %||% rep(1, n0)
  rows <- list(); sens <- list(); merges <- list(); seps <- integer(); rr <- 0; nn <- NA
  for (m in ms) {
    dd <- data.frame(Y = as.numeric(ctx$dat[[y]]), X = X, M = as.numeric(ctx$dat[[m]]), .w = w)
    if (!is.null(C)) { cc <- as.data.frame(C); names(cc) <- paste0("c", seq_len(ncol(cc))); dd <- cbind(dd, cc) }
    dd <- dd[stats::complete.cases(dd), , drop = FALSE]
    cn <- grep("^c[0-9]+$", names(dd), value = TRUE)
    cn <- cn[vapply(cn, function(k) stats::var(dd[[k]]) > 0, logical(1))]
    rhs <- paste(c("X", cn), collapse = " + ")
    fm <- stats::as.formula(paste("M ~", rhs))
    fy <- stats::as.formula(paste("Y ~", paste(c("X", "M", if (inter) "X:M", cn), collapse = " + ")))
    cv <- if (identical(xt, "cont")) mean(dd$X) else 0
    tv <- cv + 1
    key <- paste(y, x, m, paste(cn, collapse = ","), sims, inter, nrow(dd), round(sum(dd$.w * dd$Y), 6), isTRUE(o$causal_sens))
    res <- CAUSAL_CACHE[[key]]
    if (is.null(res)) {
      mm <- stats::lm(fm, data = dd, weights = .w); my <- stats::lm(fy, data = dd, weights = .w)
      set.seed(2026)
      out <- suppressMessages(mediation::mediate(mm, my, treat = "X", mediator = "M", control.value = cv, treat.value = tv, sims = sims))
      sn <- NULL
      # 敏感度分析：線性模型且無交互作用時有解析解（Imai, Keele, & Yamamoto, 2010），
      # ACME = 0 時的 ρ 等於中介變項模型與「不含中介變項的依變項模型」殘差的相關，結果與 medsens() 相同但快很多
      if (isTRUE(o$causal_sens) && !inter && is.null(ctx$w)) {
        ry <- stats::lm(stats::as.formula(paste("Y ~", rhs)), data = dd)
        rho <- stats::cor(stats::residuals(mm), stats::residuals(ry))
        sn <- list(err.cr.d = rho, R2star.d.thresh = rho^2,
                   R2tilde.d.thresh = rho^2 * (1 - summary(mm)$r.squared) * (1 - summary(my)$r.squared))
      }
      res <- list(out = out, sn = sn, n = nrow(dd))
      CAUSAL_CACHE[[key]] <- res
    }
    out <- res$out; nn <- res$n
    eff <- function(lab_, est, ci, p) c(lab_, paste0(fmt(est, d), stars(p, ctx$opts$marginal)), fmt(ci[1], d), fmt(ci[2], d), fmt_p(p))
    blk <- if (inter) rbind(
      eff(T_("ACME（控制組）"), out$d0, out$d0.ci, out$d0.p), eff(T_("ACME（處理組）"), out$d1, out$d1.ci, out$d1.p),
      eff(T_("ADE（控制組）"), out$z0, out$z0.ci, out$z0.p), eff(T_("ADE（處理組）"), out$z1, out$z1.ci, out$z1.p),
      eff(T_("平均因果中介效果（ACME）"), out$d.avg, out$d.avg.ci, out$d.avg.p),
      eff(T_("平均直接效果（ADE）"), out$z.avg, out$z.avg.ci, out$z.avg.p),
      eff(T_("總效果"), out$tau.coef, out$tau.ci, out$tau.p), eff(T_("中介比例"), out$n.avg, out$n.avg.ci, out$n.avg.p))
    else rbind(
      eff(T_("平均因果中介效果（ACME）"), out$d.avg, out$d.avg.ci, out$d.avg.p),
      eff(T_("平均直接效果（ADE）"), out$z.avg, out$z.avg.ci, out$z.avg.p),
      eff(T_("總效果"), out$tau.coef, out$tau.ci, out$tau.p), eff(T_("中介比例"), out$n.avg, out$n.avg.ci, out$n.avg.p))
    rows[[m]] <- data.frame(a = lab(m, ctx), blk, stringsAsFactors = FALSE)
    wu_c <- c(get0("wu_c", inherits = FALSE, ifnotfound = character()),
      sprintf(T_("以%s為中介變項時，平均因果中介效果（ACME）為 %s（95%% CI [%s, %s], %s），平均直接效果（ADE）為 %s（95%% CI [%s, %s], %s），中介比例為 %s"),
              wu_lab(m, ctx), fmt(out$d.avg, d), fmt(out$d.avg.ci[1], d), fmt(out$d.avg.ci[2], d), wu_p(out$d.avg.p),
              fmt(out$z.avg, d), fmt(out$z.avg.ci[1], d), fmt(out$z.avg.ci[2], d), wu_p(out$z.avg.p), fmt(out$n.avg, 2)))
    rr <- rr + nrow(blk); seps <- c(seps, rr)
    if (!is.null(res$sn)) sens[[m]] <- data.frame(a = lab(m, ctx), r = fmt(res$sn$err.cr.d, 2, FALSE),
      s = fmt(res$sn$R2star.d.thresh, d, FALSE), t = fmt(res$sn$R2tilde.d.thresh, d, FALSE), stringsAsFactors = FALSE)
  }
  df <- do.call(rbind, rows)
  notes <- c(sprintf(T_("效果為%s時的變化；以準貝氏蒙地卡羅法模擬 %d 次估計 95%% 信賴區間（<i>N</i> = %d）。"),
                     if (identical(xt, "cont")) sprintf(T_("%s由平均數增加 1 個單位"), lab(x, ctx))
                     else sprintf(T_("%s由「%s」變為另一組"), lab(x, ctx), level_label(xt, x, xraw, ctx$meta)), sims, nn),
             if (length(ms) > 1) T_("多個中介變項時，各中介變項分別估計。"),
             if (inter) T_("模型納入自變項與中介變項的交互作用，因此分別呈現控制組與處理組的效果（反事實定義，同 PROCESS 4.2）。"),
             if (length(ctrl)) T_("已納入控制變項。"),
             if (!is.null(ctx$w)) T_("估計時使用權數。"),
             star_note(ctx$opts$marginal))
  out <- list(apa_table(T_("因果中介分析（Imai, Keele, & Tingley, 2010）"), df,
                        labels = c(T_("中介變項"), T_("效果"), T_("估計值"), T_("下限"), T_("上限"), "<i>p</i>"),
                        top = list(list(values = c(T_("中介變項"), T_("效果"), T_("估計值"), T_("95% 信賴區間"), "<i>p</i>"), widths = c(1, 1, 1, 2, 1))),
                        seps = seps, merge_v = 1, left = 1:2, notes = notes,
                        writeup = wu_par(sprintf(T_("因果中介分析（Imai, Keele, & Tingley, 2010）結果如{TAB}所示（模擬 %d 次）。"), sims),
                                         wu_end(paste(wu_c, collapse = T_("；"))),
                                         T_("ACME 的信賴區間不包含 0 時，表示中介效果成立。"))))
  if (length(sens)) {
    out <- c(out, list(apa_table(T_("因果中介分析之敏感度分析"), do.call(rbind, sens),
      labels = c(T_("中介變項"), T_("ACME 為 0 時的 ρ"), T_("<i>R</i>²*（中介）× <i>R</i>²*（依變項）"), T_("<i>R̃</i>²（中介）× <i>R̃</i>²（依變項）")),
      notes = c(T_("ρ 為中介變項模型與依變項模型殘差的相關；當未觀察到的干擾因素使 ρ 達到此值時，ACME 會變為 0。絕對值愈大，結論愈不受遺漏變項影響。"),
                T_("<i>R</i>²* 為未觀察干擾因素可解釋的殘差變異比例；<i>R̃</i>² 為可解釋的總變異比例。")))))
  } else if (isTRUE(o$causal_sens) && (inter || !is.null(ctx$w))) {
    out[[1]]$notes <- append(out[[1]]$notes, T_("　　敏感度分析目前只支援未加權、且未納入交互作用的模型，因此未呈現。"), after = length(out[[1]]$notes) - 1)
  }
  out
}

# ======================================================================
# 調節效果：Z 分數交互作用項＋階層迴歸＋簡單斜率
# ======================================================================
mod_tables <- function(r, ctx, o = list()) {
  y <- r$dv; x <- r$iv; wv <- r$mod; ctrl <- r$ctrl
  if (!length(y) || !length(x) || !length(wv)) return(list())
  y <- y[1]; x <- x[1]; wv <- wv[1]
  if (length(unique(c(y, x, wv))) < 3) return(msg_table(T_("調節效果分析"), T_("依變項、自變項與調節變項不能重複。")))
  allv <- unique(c(y, x, wv, ctrl))
  ok <- stats::complete.cases(ctx$dat[, allv, drop = FALSE]) & (if (is.null(ctx$w)) TRUE else !is.na(ctx$w))
  wo <- if (is.null(ctx$w)) NULL else ctx$w[ok]
  zs <- function(v) { out <- rep(NA_real_, length(v)); out[ok] <- (v[ok] - wmean(v[ok], wo)) / wsd(v[ok], wo); out }
  xv <- as.numeric(ctx$dat[[x]])
  zx <- zs(xv)
  wtype <- get_type(wv, ctx)
  xl <- lab(x, ctx); wl <- lab(wv, ctx); yl <- lab(y, ctx)
  if (identical(wtype, "cont")) {
    zw <- zs(as.numeric(ctx$dat[[wv]]))
    wlab <- paste0(wl, T_("（Z 分數）")); intlab <- paste0(xl, " × ", wl, T_("（Z 分數）"))
    lv_vals <- c(-1, 0, 1); lv_labs <- c(T_("低（平均數 − 1 個標準差）"), T_("平均數"), T_("高（平均數 + 1 個標準差）"))
  } else {
    lv <- var_levels(ctx$dat[[wv]], wv, ctx$meta)
    if (nrow(lv) != 2) return(msg_table(T_("調節效果分析"), T_("類別型調節變項目前只支援兩組；請改為連續變項，或先合併組別。")))
    raw <- ctx$dat[[wv]]
    zw <- ifelse(is.na(raw), NA, as.numeric(as.character(raw) != wtype)); zw[!ok] <- NA
    other <- lv$label[lv$value != wtype]; refl <- lv$label[lv$value == wtype]
    wlab <- sprintf(T_("%s（%s=0）"), wl, refl); intlab <- sprintf(T_("%s（Z 分數）× %s"), xl, wl)
    lv_vals <- c(0, 1); lv_labs <- c(refl, other)
  }
  cx <- ctx
  cx$dat[[".zx"]] <- zx; cx$dat[[".zw"]] <- zw; cx$dat[[".int"]] <- zx * zw
  cx$meta$label[[".zx"]] <- paste0(xl, T_("（Z 分數）")); cx$meta$label[[".zw"]] <- wlab; cx$meta$label[[".int"]] <- intlab
  cx$vtype[c(".zx", ".zw", ".int")] <- list("cont", "cont", "cont")
  cx$opts$show_delta <- TRUE
  sv <- unique(c(allv, ".zx", ".zw"))
  specs <- c(if (length(ctrl)) list(list(dv = y, ctrl = ctrl, iv = character(), sample_vars = sv)),
             list(list(dv = y, ctrl = ctrl, iv = c(".zx", ".zw"), sample_vars = sv)),
             list(list(dv = y, ctrl = ctrl, iv = c(".zx", ".zw", ".int"), sample_vars = sv)))
  hr <- reg_table(specs, cx, title = T_("調節效果之階層迴歸分析"))

  f3 <- fit_model(specs[[length(specs)]], cx)
  if (is.null(f3) || !is.null(f3$error)) return(hr)
  b <- stats::setNames(f3$co$B, f3$co$key); V <- f3$vc; d <- ctx$opts$d
  ss <- lapply(lv_vals, function(v) {
    est <- b[".zx"] + b[".int"] * v
    se <- sqrt(V[".zx", ".zx"] + v^2 * V[".int", ".int"] + 2 * v * V[".zx", ".int"])
    tv <- est / se; p <- 2 * stats::pt(-abs(tv), f3$info$df)
    c(paste0(fmt(est, d), stars(p, ctx$opts$marginal)), fmt(se, d), fmt(tv, d))
  })
  sdf <- data.frame(a = lv_labs, do.call(rbind, ss), stringsAsFactors = FALSE)
  jn <- NULL; jn_note <- NULL
  if (identical(wtype, "cont") && !isFALSE(o$jn)) {
    wraw <- as.numeric(ctx$dat[[wv]])[ok]
    mw <- wmean(wraw, wo); sw <- wsd(wraw, wo)
    jj <- jn_points(b[".zx"], b[".int"], V[".zx", ".zx"], V[".int", ".int"], V[".zx", ".int"], f3$info$df,
                    (wraw - mw) / sw, wo)
    rawv <- function(z) mw + z * sw
    seg_txt <- function(s) sprintf(T_("%s介於 %s 至 %s 時，效果顯著為%s"), wl, fmt(rawv(s$lo), d), fmt(rawv(s$hi), d), if (s$est > 0) T_("正") else T_("負"))
    sig <- Filter(function(s) s$sig, jj$segs)
    jn_note <- if (!length(sig)) sprintf(T_("Johnson–Neyman 法：在觀察範圍內（%s = %s 至 %s），%s的效果皆未達顯著。"), wl, fmt(rawv(jj$zmin), d), fmt(rawv(jj$zmax), d), xl)
               else if (length(sig) == length(jj$segs)) sprintf(T_("Johnson–Neyman 法：在觀察範圍內（%s = %s 至 %s），%s的效果皆達顯著。"), wl, fmt(rawv(jj$zmin), d), fmt(rawv(jj$zmax), d), xl)
               else paste0(T_("Johnson–Neyman 法："), paste(vapply(sig, seg_txt, ""), collapse = T_("；")), T_("。"))
    if (length(jj$roots)) {
      jdf <- data.frame(a = fmt(rawv(jj$roots), d), z = fmt(jj$roots, d), e = fmt(jj$est, d), s = fmt(jj$se, d),
                        t = fmt(jj$t, d), p = fmt(jj$below, 1), q = fmt(100 - jj$below, 1), stringsAsFactors = FALSE)
      jn <- apa_table(sprintf(T_("%s對%s效果之 Johnson–Neyman 顯著區間"), xl, yl), jdf,
        labels = c(paste0(wl, T_("（原始分數）")), T_("Z 分數"), T_("簡單斜率（<i>B</i>）"), "<i>SE</i>", "<i>t</i>", T_("低於此值（%）"), T_("高於此值（%）")),
        notes = c(sprintf(T_("表中為%s對%s的效果剛好達到 <i>p</i> = .05 的%s數值（轉折點）。"), xl, yl, wl), sub(T_("^Johnson–Neyman 法："), "", jn_note),
                  if (!is.null(ctx$w)) T_("百分比為加權後的樣本比例。")))
      jn_note <- NULL
    }
  }
  # ---- 寫法範例 ----
  ir <- f3$co[f3$co$key == ".int", ]
  f2 <- fit_model(specs[[length(specs) - 1]], cx)
  dz <- if (!is.null(f2) && is.null(f2$error)) delta_r2(list(f2, f3), 2) else NULL
  int_sig <- nrow(ir) && wu_sig(ir$p)
  sl_txt <- vapply(seq_along(lv_vals), function(i) {
    v <- lv_vals[i]; est <- b[".zx"] + b[".int"] * v
    se <- sqrt(V[".zx", ".zx"] + v^2 * V[".int", ".int"] + 2 * v * V[".zx", ".int"]); p <- 2 * stats::pt(-abs(est / se), f3$info$df)
    sprintf(T_("%s為%s時，%s的效果為 <i>B</i> = %s, %s"), wu_q(wl), lv_labs[i], wu_q(xl), fmt(est, d), wu_p(p))
  }, "")
  if (length(hr) && !is.null(hr[[1]]$df) && nrow(ir)) hr[[1]]$writeup <- wu_par(
    sprintf(T_("調節效果以階層迴歸檢驗，結果如{TAB}所示。在最後一個模型中，%s與%s的交互作用項%s（β = %s, %s）%s。"),
            wu_q(xl), wu_q(wl), if (int_sig) T_("達顯著") else T_("未達顯著"), fmt(ir$beta, 2, FALSE), wu_p(ir$p),
            if (!is.null(dz)) sprintf(T_("，加入交互作用項後 Δ<i>R</i>² = %s（Δ<i>F</i> = %s, %s）"), fmt(dz$dr2, d, FALSE), fmt(dz$dF, 2), wu_p(dz$p)) else ""),
    if (int_sig) sprintf(T_("表示%s會調節%s對%s的影響。"), wu_q(wl), wu_q(xl), wu_q(yl)) else sprintf(T_("表示%s並未調節%s對%s的影響。"), wu_q(wl), wu_q(xl), wu_q(yl)))
  wu_sl <- if (int_sig) wu_par(sprintf(T_("簡單斜率分析如{TAB}所示。%s"), wu_end(paste(sl_txt, collapse = T_("；")))),
                               if (!is.null(jn_note)) jn_note else if (!is.null(jn)) T_("Johnson–Neyman 顯著區間的轉折點見下一張表。") else "")
           else character()
  slope <- apa_table(sprintf(T_("%s對%s的簡單斜率分析"), xl, yl), sdf,
    labels = c(paste0(wl, T_("的水準")), T_("簡單斜率（<i>B</i>）"), "<i>SE</i>", "<i>t</i>"),
    notes = c(sprintf(T_("簡單斜率為%s（Z 分數）在%s不同水準下對%s的效果，依據最後一個模型估計。"), xl, wl, yl),
              jn_note, star_note(ctx$opts$marginal)), writeup = wu_sl)
  c(hr, list(slope), if (!is.null(jn)) list(jn))
}

# Johnson–Neyman：求效果 b1 + b3·w 剛好 p = .05 的 w（z 為觀察到的調節變項值，用來決定範圍與百分比）
jn_points <- function(b1, b3, V11, V33, V13, df, z, wts = NULL) {
  b1 <- unname(b1); b3 <- unname(b3)
  tc <- stats::qt(.975, df)
  A <- b3^2 - tc^2 * V33; Bq <- 2 * (b1 * b3 - tc^2 * V13); Cq <- b1^2 - tc^2 * V11
  roots <- if (abs(A) < 1e-12) (if (abs(Bq) > 1e-12) -Cq / Bq else numeric()) else {
    disc <- Bq^2 - 4 * A * Cq
    if (disc < 0) numeric() else (-Bq + c(-1, 1) * sqrt(disc)) / (2 * A)
  }
  zmin <- min(z); zmax <- max(z)
  roots <- sort(roots[roots > zmin & roots < zmax])
  se_at <- function(w) sqrt(V11 + w^2 * V33 + 2 * w * V13)
  bd <- c(zmin, roots, zmax)
  segs <- lapply(seq_len(length(bd) - 1), function(i) {
    m <- (bd[i] + bd[i + 1]) / 2; e <- b1 + b3 * m
    list(lo = bd[i], hi = bd[i + 1], est = e, sig = abs(e / se_at(m)) > tc)
  })
  ww <- w_or_1(wts, length(z))
  list(roots = roots, est = b1 + b3 * roots, se = se_at(roots), t = (b1 + b3 * roots) / se_at(roots),
       below = vapply(roots, function(r) 100 * sum(ww[z < r]) / sum(ww), 0), segs = segs, zmin = zmin, zmax = zmax)
}
