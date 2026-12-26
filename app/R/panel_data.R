# 追蹤資料（同一批人／單位多次測量）共用的讀法，以及「追蹤資料總覽」
#
# 資料格式與「追蹤資料迴歸」相同：
#   長格式（預設）：每列是一個個體在一個時間點，需要個體代號與時間
#   寬格式（o$pan_k = 波數）：每列是一個個體；隨時間變動的變項依序放各波（變項一的各波、變項二的各波…），不變的變項只放一欄
#
# pn_data()：tv = 隨時間變動的角色、ti = 不隨時間變動的角色
#   回傳 d（.id、.t 與各變項）、cols（角色 → 欄名）、lab（欄名 → 名稱）、src（欄名 → 原變項）、ti（每個個體一列）、K、tlab、tnum
pn_data <- function(r, ctx, o, tv, ti = character()) {
  k <- suppressWarnings(as.integer(o$pan_k %||% 0)); if (is.na(k)) k <- 0
  num <- function(v) suppressWarnings(as.numeric(ctx$dat[[v]]))
  cols <- list(); labs <- character(); src <- character(); L <- list(); nv <- 0
  if (k >= 2) {
    n <- nrow(ctx$dat); id <- rep(seq_len(n), k); tt <- rep(seq_len(k), each = n)
    for (role in tv) {
      vs <- r[[role]]; if (!length(vs)) next
      if (length(vs) %% k != 0) stop(sprintf(T_("寬格式：「%s」的變項個數要是波數（%d）的倍數，依序放入變項一的各波、變項二的各波……"), pn_role(role), k))
      for (s in unname(split(vs, rep(seq_len(length(vs) / k), each = k)))) {
        nv <- nv + 1; nm <- paste0("v", nv); lb <- vapply(s, lab, "", ctx = ctx); pf <- trimws(sub("[_（(：:－-]+$", "", common_prefix(lb)))
        L[[nm]] <- unlist(lapply(s, num)); labs[nm] <- if (nchar(pf) >= 2) pf else lb[1]; src[nm] <- s[1]; cols[[role]] <- c(cols[[role]], nm)
      }
    }
    tnum <- seq_len(k); tlab <- sprintf(T_("第%d波"), seq_len(k)); T0 <- ctx$dat; idu <- seq_len(n)
  } else {
    if (!length(r$unit)) stop(T_("請放入個體代號（例如受訪者編號、縣市）。寬格式（每波一欄）請在選項中設定波數。"))
    if (!length(r$time)) stop(T_("請放入時間變項（年度、波次）。寬格式（每波一欄）請在選項中設定波數。"))
    tm <- ctx$dat[[r$time[1]]]; tl <- time_levels(tm); k <- length(tl)
    if (k < 2) stop(T_("時間變項只有一個時間點，不是追蹤資料。"))
    if (k > 60) stop(T_("時間變項超過 60 個不同的值，請確認放入的是年度或波次。"))
    id <- as.character(ctx$dat[[r$unit[1]]]); tt <- match(as.character(tm), as.character(tl))
    for (role in tv) for (v in r[[role]]) { nv <- nv + 1; nm <- paste0("v", nv); L[[nm]] <- num(v); labs[nm] <- lab(v, ctx); src[nm] <- v; cols[[role]] <- c(cols[[role]], nm) }
    tnum <- suppressWarnings(as.numeric(as.character(tl))); if (anyNA(tnum)) tnum <- seq_len(k)
    tlab <- as.character(level_label(tl, r$time[1], tm, ctx$meta)); T0 <- NULL; idu <- NULL
  }
  d <- data.frame(.id = id, .t = tt, stringsAsFactors = FALSE); for (nm in names(L)) d[[nm]] <- L[[nm]]
  ok <- !is.na(d$.id) & nzchar(as.character(d$.id)) & !is.na(d$.t)
  if (is.null(T0)) {
    du <- duplicated(d[ok, c(".id", ".t")])
    if (any(du)) stop(sprintf(T_("同一個個體在同一個時間點有兩筆以上的資料（%d 筆），請確認個體代號與時間變項。"), sum(du)))
    # 不變的變項：取每個個體最早一筆有作答的值
    idu <- unique(d$.id[ok]); T0 <- list()
    for (role in ti) for (v in r[[role]]) { x <- ctx$dat[[v]]; g <- which(ok & !is.na(x)); g <- g[order(d$.t[g])]; T0[[v]] <- x[g[match(idu, d$.id[g])]] }
    T0 <- as.data.frame(T0, check.names = FALSE, stringsAsFactors = FALSE)
    if (!nrow(T0)) T0 <- data.frame(row.names = seq_along(idu))
  }
  d <- d[ok, , drop = FALSE]; d$.id <- match(d$.id, idu)
  list(d = d, cols = cols, lab = labs, src = src, ti = T0, n = length(idu), K = k, tlab = tlab, tnum = tnum, wide = as.integer(o$pan_k %||% 0) %in% 2:999)
}
pn_role <- function(role) switch(role, vars = T_("要觀察的變項"), dv = T_("依變項"), iv = T_("自變項"), x = "X", y = "Y", endo = T_("內生的自變項"), role)
# 個體 × 時間的矩陣
pn_mat <- function(P, nm) { M <- matrix(NA_real_, P$n, P$K); M[cbind(P$d$.id, P$d$.t)] <- P$d[[nm]]; M }
# 不變的變項 → 虛擬變項／連續變項矩陣
pn_ti <- function(P, vars, ctx) { cx <- ctx; cx$dat <- P$ti; psm_design(vars, cx) }
pn_nowt <- function(ctx) if (!is.null(ctx$w)) T_("這個分析沒有加權；若資料附有縱貫權數，請在方法中說明未加權。")
# 組間、組內標準差（同 Stata xtsum）與 ICC（單因子隨機效果變異數分析，不平衡時用 n0）
pn_bw <- function(x, id) {
  ok <- !is.na(x); x <- x[ok]; g <- match(id[ok], unique(id[ok])); N <- length(x); n <- max(g, 0); if (n < 2 || N <= n) return(list(sd = stats::sd(x), b = NA, w = NA, icc = NA))
  Ti <- tabulate(g, n); m <- as.vector(rowsum(x, g)) / Ti; e <- x - m[g]
  msw <- sum(e^2) / (N - n); msb <- sum(Ti * (m - mean(x))^2) / (n - 1); n0 <- (N - sum(Ti^2) / N) / (n - 1)
  s2 <- max(0, (msb - msw) / n0)
  list(sd = stats::sd(x), b = stats::sd(m), w = sqrt(sum(e^2) / (N - 1)), icc = if (s2 + msw > 0) s2 / (s2 + msw) else NA)
}

# ---- 追蹤資料總覽 ----
# r：vars（各波變項）、unit、time、base（比較流失的背景變項）
pdesc_tables <- function(r, ctx, o) {
  ttl <- T_("追蹤資料總覽"); d <- ctx$opts$d; mg <- ctx$opts$marginal
  if (!length(r$vars)) return(list())
  P <- tryCatch(pn_data(r, ctx, o, "vars", "base"), error = function(e) e)
  if (inherits(P, "error")) return(msg_table(ttl, conditionMessage(P)))
  D <- P$d; vs <- P$cols$vars; K <- P$K
  A <- matrix(FALSE, P$n, K); A[cbind(D$.id, D$.t)] <- rowSums(!is.na(D[, vs, drop = FALSE])) > 0
  A <- A[rowSums(A) > 0, , drop = FALSE]; ids <- which(seq_len(P$n) %in% D$.id[rowSums(!is.na(D[, vs, drop = FALSE])) > 0]); n <- nrow(A)
  if (max(rowSums(A)) < 2) return(msg_table(ttl, T_("每個個體都只有一筆觀察值，不是追蹤資料；請確認個體代號，或在選項中設定寬格式的波數。")))
  nt <- colSums(A); nw <- rowSums(A); first <- A[, 1]
  # 各波參與
  prev <- c(NA, vapply(2:K, function(t) sum(A[, t] & A[, t - 1]), 0)); new <- vapply(seq_len(K), function(t) sum(A[, t] & (if (t == 1) TRUE else rowSums(A[, seq_len(t - 1), drop = FALSE]) == 0)), 0)
  back <- c(0, vapply(2:K, function(t) sum(A[, t] & !A[, t - 1] & rowSums(A[, seq_len(t - 1), drop = FALSE]) > 0), 0))
  f1 <- vapply(seq_len(K), function(t) sum(A[, t] & first), 0)
  t1 <- apa_table(T_("各波參與人數與留存率"), data.frame(a = P$tlab, b = nt, c = f1, e = fmt(f1 / max(1, sum(first)) * 100, 1), f = ifelse(is.na(prev), "", prev),
      g = c("", fmt(prev[-1] / pmax(nt[-K], 1) * 100, 1)), h = c("", new[-1]), i = c("", back[-1]), stringsAsFactors = FALSE),
    labels = c(T_("時間"), T_("參與人數"), T_("第一波受訪者中仍參與"), "%", T_("前一波也參與"), T_("前一波留存率（%）"), T_("新加入"), T_("中斷後回來")), left = 1,
    notes = c(sprintf(T_("共 %s 個個體、%s 筆觀察值；%s 個（%s%%）參與了全部 %d 波。"), format(n, big.mark = ","), format(sum(A), big.mark = ","), format(sum(nw == K), big.mark = ","), fmt(mean(nw == K) * 100, 1), K),
              T_("所選變項中至少有一題作答，才算參與該波。"), pn_nowt(ctx)),
    writeup = wu_par(sprintf(T_("本研究為 %d 波的追蹤資料，共 %s 個個體、%s 筆觀察值，各波參與情形如{TAB}所示。"), K, format(n, big.mark = ","), format(sum(A), big.mark = ",")),
      sprintf(T_("第一波的 %s 個受訪者中，%s%% 參與了最後一波；全部個體中，%s%% 參與了每一波。"), format(sum(first), big.mark = ","), fmt(f1[K] / max(1, sum(first)) * 100, 1), fmt(mean(nw == K) * 100, 1))))
  # 參與組型
  pt <- apply(A, 1, function(z) paste(ifelse(z, "●", "○"), collapse = "")); tb <- sort(table(pt), decreasing = TRUE); hd <- utils::head(tb, 12)
  pd <- data.frame(a = names(hd), b = as.character(hd), c = fmt(as.vector(hd) / n * 100, 1), stringsAsFactors = FALSE)
  if (length(tb) > 12) pd <- rbind(pd, c(sprintf(T_("其他 %d 種組型"), length(tb) - 12), sum(tb[-(1:12)]), fmt(sum(tb[-(1:12)]) / n * 100, 1)))
  t2 <- apa_table(T_("參與組型"), pd, labels = c(T_("各波參與情形"), T_("個體數"), "%"), left = 1, notes = sprintf(T_("由左至右為%s至%s；● 為參與，○ 為未參與。"), P$tlab[1], P$tlab[K]))
  out <- list(t1, t2)
  cat <- vapply(vs, function(v) !identical(get_type(P$src[[v]], ctx), "cont"), NA)
  # 連續變項：各波平均數、組間與組內差異
  if (any(!cat)) {
    st <- lapply(vs[!cat], function(v) { M <- pn_mat(P, v); list(m = colMeans(M, na.rm = TRUE), s = apply(M, 2, stats::sd, na.rm = TRUE), n = colSums(!is.na(M)), bw = pn_bw(D[[v]], D$.id)) })
    names(st) <- vs[!cat]
    df <- do.call(rbind, lapply(names(st), function(v) { s <- st[[v]]; c(P$lab[[v]], if (K <= 6) sprintf("%s\n(%s)", fmt(s$m, d), fmt(s$s, d)) else fmt(s$m, 2), fmt(c(s$bw$sd, s$bw$b, s$bw$w), d), fmt(s$bw$icc, d, FALSE)) }))
    hi <- vapply(st, function(s) isTRUE(s$bw$icc >= .5), NA)
    out <- c(out, list(apa_table(T_("各波平均數與個體間、個體內差異"), as.data.frame(df, stringsAsFactors = FALSE),
      labels = c(T_("變項"), P$tlab, T_("整體"), T_("個體間"), T_("個體內"), "ICC"), top = list(list(values = c("", if (K <= 6) T_("平均數（標準差）") else T_("平均數"), T_("標準差"), ""), widths = c(1, K, 3, 1))), left = 1,
      notes = c(T_("個體間標準差為各個體平均數的標準差；個體內標準差為同一個體各波與自己平均數的差異（同 Stata xtsum）。"),
                T_("ICC 為個體間差異占總變異的比例。ICC 越高，表示變項越穩定；ICC 接近 1 時，同一個體幾乎沒有變化，固定效果與個人內的分析會缺乏資訊。"), pn_nowt(ctx)),
      writeup = wu_par(T_("各變項在各波的平均數與變異來源如{TAB}所示。"), vapply(names(st), function(v) sprintf(T_("%s的 ICC 為 %s，表示約 %s%% 的變異來自個體之間，其餘為同一個體隨時間的變化。"), wu_q(P$lab[[v]]), fmt(st[[v]]$bw$icc, d, FALSE), fmt(st[[v]]$bw$icc * 100, 0)), "")))))
    rg <- vapply(names(st), function(v) paste(range(D[[v]], na.rm = TRUE), collapse = "_"), "")
    for (g in unique(rg)) for (u in unname(split(names(st)[rg == g], ceiling(seq_len(sum(rg == g)) / 6)))) {
      M <- do.call(rbind, lapply(st[u], `[[`, "m")); S <- do.call(rbind, lapply(st[u], function(s) s$s / sqrt(s$n))); cx <- ctx; cx$w <- NULL
      out <- c(out, list(tr_fig(if (length(u) == 1) sprintf(T_("%s的各波平均數"), P$lab[[u]]) else T_("各變項的各波平均數"), M, S, unname(P$lab[u]), P$tlab, T_("平均數"), cx)))
    }
  }
  # 類別變項：各波百分比與轉換機率
  for (v in vs[cat]) {
    s <- P$src[[v]]; lv <- var_levels(ctx$dat[[s]], s, ctx$meta); if (nrow(lv) > 12) next
    M <- pn_mat(P, v); val <- as.numeric(lv$value)
    a <- as.vector(M[, -K]); b <- as.vector(M[, -1]); ok <- !is.na(a) & !is.na(b); X <- table(factor(a[ok], val), factor(b[ok], val)); rs <- rowSums(X)
    pw <- vapply(seq_len(K), function(t) fmt(100 * tabulate(match(M[, t], val), length(val)) / max(1, sum(!is.na(M[, t]))), 1), character(length(val)))
    out <- c(out, list(apa_table(sprintf(T_("%s的各波分布與前後兩波的轉換"), P$lab[[v]]), data.frame(lv$label, matrix(pw, length(val)), fmt(X / pmax(rs, 1) * 100, 1), as.character(rs), stringsAsFactors = FALSE),
      labels = c(T_("類別"), P$tlab, lv$label, "<i>n</i>"), top = list(list(values = c("", T_("各波百分比"), T_("下一波的類別（列百分比）")), widths = c(1, K, length(val) + 1))), left = 1,
      notes = c(T_("右側為轉換機率：前一波屬於該列類別的觀察值中，下一波屬於各類別的百分比；只計算相鄰兩波都有作答者。"), pn_nowt(ctx)),
      writeup = wu_par(sprintf(T_("%s的各波分布與轉換情形如{TAB}所示。"), wu_q(P$lab[[v]])), sprintf(T_("相鄰兩波之間，%s%% 的觀察值維持相同的類別。"), fmt(sum(diag(X)) / max(1, sum(X)) * 100, 1))))))
  }
  # 流失分析：第一波受訪者中，全程參與者與曾缺席者的比較
  if (sum(first) >= 20) {
    F1 <- ids[first]; stay <- nw[first] == K
    if (min(sum(stay), sum(!stay)) >= 5) {
      rows <- list(); sig <- character()
      cmp <- function(x, lb, is_cat, lv = NULL) {
        if (is_cat) { ok <- !is.na(x); tt <- table(factor(as.character(x[ok]), lv$value), stay[ok]); tt <- tt[rowSums(tt) > 0, , drop = FALSE]; if (nrow(tt) < 2 || ncol(tt) < 2) return()
          q <- suppressWarnings(stats::chisq.test(tt, correct = FALSE)); pc <- fmt(sweep(tt, 2, colSums(tt), "/") * 100, 1); pc <- matrix(pc, nrow(tt))
          rows[[length(rows) + 1]] <<- cbind(c(lb, rep("", nrow(tt) - 1)), lv$label[match(rownames(tt), lv$value)], paste0(pc[, 2], "%"), paste0(pc[, 1], "%"), c(paste0("χ² = ", fmt(q$statistic, d), stars(q$p.value, mg)), rep("", nrow(tt) - 1))); p <- q$p.value
        } else { x <- as.numeric(x); a <- x[stay & !is.na(x)]; b <- x[!stay & !is.na(x)]; if (length(a) < 2 || length(b) < 2 || stats::var(c(a, b)) == 0) return()
          q <- stats::t.test(a, b); rows[[length(rows) + 1]] <<- cbind(lb, T_("平均數（標準差）"), sprintf("%s (%s)", fmt(mean(a), d), fmt(stats::sd(a), d)), sprintf("%s (%s)", fmt(mean(b), d), fmt(stats::sd(b), d)), paste0("<i>t</i> = ", fmt(q$statistic, d), stars(q$p.value, mg))); p <- q$p.value }
        if (wu_sig(p)) sig <<- c(sig, wu_q(lb))
      }
      for (v in vs) { s <- P$src[[v]]; x <- pn_mat(P, v)[F1, 1]; cmp(x, sprintf(T_("%s（第一波）"), P$lab[[v]]), cat[[v]], var_levels(ctx$dat[[s]], s, ctx$meta)) }
      for (v in r$base) { x <- P$ti[[v]][F1]; cmp(x, lab(v, ctx), !identical(get_type(v, ctx), "cont"), var_levels(ctx$dat[[v]], v, ctx$meta)) }
      if (length(rows)) out <- c(out, list(apa_table(T_("流失分析：全程參與者與曾缺席者的比較"), as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE),
        labels = c(T_("變項"), T_("類別"), sprintf(T_("全程參與（<i>n</i> = %d）"), sum(stay)), sprintf(T_("曾缺席（<i>n</i> = %d）"), sum(!stay)), T_("差異檢定")), left = 1:2,
        notes = c(T_("只比較第一波的受訪者；平均數以 Welch <i>t</i> 檢定，類別以卡方檢定。"), T_("兩組有顯著差異時，表示流失不是隨機的；後續分析宜將這些變項納入控制，並以完全訊息最大概似法（FIML）處理遺漏值。"), star_note(mg)),
        writeup = wu_par(T_("流失分析如{TAB}所示。"), if (length(sig)) sprintf(T_("全程參與者與曾缺席者在%s有顯著差異，顯示樣本流失並非完全隨機。"), wu_some(sig)) else T_("全程參與者與曾缺席者在各變項上皆沒有顯著差異。")))))
    }
  }
  out
}
