# 傾向分數配對（PSM）
#
# 流程（Rosenbaum & Rubin, 1983；Caliendo & Kopeinig, 2008）：
#   1. 邏輯斯迴歸估計傾向分數（處理變項 ~ 配對變項）
#   2. 配對：最近鄰配對（MatchIt；caliper 以傾向分數 logit 的標準差為單位，Austin, 2011）或核配對（Epanechnikov）
#   3. 平衡檢定：配對前後的平均數、標準化偏誤（%）、偏誤降低比例、t 檢定（同 Stata pstest）
#   4. 平均處理效果（ATT）：配對前差異與配對後差異並列
#   5. 敏感度分析：不同配對方法、不同整飾比例（李敦義，2011；廖錦文等，2016）、Rosenbaum 界限（蒙志成，2014）
#
# o（分析選項）：psm_method（nearest／kernel）、psm_ratio、psm_caliper（0 = 不設）、psm_replace、psm_bw

PSM_SEED <- 20240601

with_seed <- function(seed, expr) {
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()) else rm(".Random.seed", envir = globalenv()))
  set.seed(seed); expr
}

# 處理變項轉 0/1：兩個類別，編碼較大（或排在後面）的類別為實驗組
psm_treat <- function(v, ctx) {
  f <- fac_of(v, ctx)
  if (length(f$lab) != 2) stop(sprintf(T_("處理變項「%s」需要剛好兩個類別（目前有 %d 個）。"), lab(v, ctx), length(f$lab)))
  list(t = ifelse(is.na(f$f), NA, as.integer(f$f) - 1L), labs = f$lab)
}

# 配對變項的設計矩陣：類別變項轉成虛擬變項（第一個類別為參照組），欄名為表格上的名稱
psm_design <- function(covs, ctx) {
  cols <- list(); vmap <- character()
  for (v in covs) {
    if (identical(ctx$vtype[[v]], "cont") || is.null(ctx$vtype[[v]]) && is.numeric(ctx$dat[[v]]) && length(unique(stats::na.omit(ctx$dat[[v]]))) > 10) {
      cols[[lab(v, ctx)]] <- suppressWarnings(as.numeric(ctx$dat[[v]])); vmap <- c(vmap, v)
    } else {
      f <- fac_of(v, ctx); lv <- levels(f$f)
      if (length(lv) < 2) next
      for (j in seq_along(lv)[-1]) { cols[[sprintf(T_("%s：%s"), lab(v, ctx), f$lab[j])]] <- ifelse(is.na(f$f), NA, as.numeric(f$f == lv[j])); vmap <- c(vmap, v) }
    }
  }
  X <- do.call(cbind, cols); if (is.null(X)) stop(T_("沒有可用的配對變項。"))
  colnames(X) <- names(cols)
  X
}

psm_fit_ps <- function(t, X) {
  dd <- data.frame(.t = t, X, check.names = FALSE)
  names(dd) <- c(".t", paste0("x", seq_len(ncol(X))))
  fit <- suppressWarnings(stats::glm(.t ~ ., data = dd, family = stats::binomial()))
  fit
}

# 最近鄰配對（MatchIt）：回傳每個人的配對權數（未配對 = 0）與配對組別
psm_nearest <- function(t, lp, ratio = 1, caliper = .2, replace = FALSE) {
  dd <- data.frame(.t = t, .lp = lp)
  args <- list(formula = .t ~ .lp, data = dd, method = "nearest", distance = stats::plogis(lp),
               ratio = ratio, replace = replace, m.order = "largest")
  if (caliper > 0) {
    args$distance <- lp
    args$caliper <- caliper * stats::sd(lp); args$std.caliper <- FALSE
  }
  m <- suppressWarnings(do.call(MatchIt::matchit, args))
  w <- m$weights; sc <- if (!is.null(m$subclass)) as.integer(m$subclass) else rep(NA_integer_, length(t))
  list(w = w, subclass = sc)
}

# 核配對（Epanechnikov；psmatch2 預設頻寬 .06）：每位實驗組成員對應控制組的加權平均
psm_kernel_w <- function(t, ps, bw = .06) {
  it <- which(t == 1); ic <- which(t == 0)
  pc <- ps[ic]; o <- order(pc); pc <- pc[o]; ic <- ic[o]
  w <- numeric(length(t))
  for (i in it) {
    lo <- findInterval(ps[i] - bw, pc) + 1; hi <- findInterval(ps[i] + bw, pc)
    if (hi < lo) next
    u <- (pc[lo:hi] - ps[i]) / bw; k <- .75 * (1 - u^2); k[k < 0] <- 0
    if (sum(k) <= 0) next
    w[i] <- 1; w[ic[lo:hi]] <- w[ic[lo:hi]] + k / sum(k)
  }
  w
}

# 依權數算 ATT（實驗組權數 1；控制組權數加總 = 配對到的實驗組人數）
psm_att <- function(y, t, w) {
  ok <- !is.na(y) & w > 0
  yt <- y[ok & t == 1]; wt <- w[ok & t == 1]; yc <- y[ok & t == 0]; wc <- w[ok & t == 0]
  if (!length(yt) || !length(yc)) return(c(mt = NA, mc = NA, att = NA, nt = 0, nc = 0))
  mt <- sum(wt * yt) / sum(wt); mc <- sum(wc * yc) / sum(wc)
  c(mt = mt, mc = mc, att = mt - mc, nt = length(yt), nc = length(yc))
}

# 配對後 ATT 的標準誤：不放回的最近鄰以配對組為叢集的穩健標準誤（Abadie & Spiess, 2022；MatchIt 建議），
# 放回時用 HC3 穩健標準誤
psm_att_se <- function(y, t, w, subclass, replace) {
  ok <- !is.na(y) & w > 0
  dd <- data.frame(y = y[ok], t = t[ok], w = w[ok], s = subclass[ok])
  fit <- stats::lm(y ~ t, data = dd, weights = w)
  V <- if (!replace && !all(is.na(dd$s))) sandwich::vcovCL(fit, cluster = ~s, type = "HC1") else sandwich::vcovHC(fit, type = "HC3")
  sqrt(V[2, 2])
}

# 核配對的 bootstrap 標準誤（重抽整個流程：傾向分數 → 配對 → ATT）
psm_kernel_boot <- function(ys, t, X, bw, trim = 0, B = 200) {
  n <- length(t)
  with_seed(PSM_SEED, {
    est <- matrix(NA_real_, B, length(ys))
    for (b in seq_len(B)) {
      idx <- c(sample(which(t == 1), replace = TRUE), sample(which(t == 0), replace = TRUE))
      fit <- tryCatch(psm_fit_ps(t[idx], X[idx, , drop = FALSE]), error = function(e) NULL)
      if (is.null(fit)) next
      ps <- stats::fitted(fit); tb <- t[idx]
      if (trim > 0) { keep <- psm_trim_keep(tb, ps, trim); ps <- ps[keep]; tb <- tb[keep]; idx <- idx[keep] }
      w <- psm_kernel_w(tb, ps, bw)
      est[b, ] <- vapply(ys, function(y) psm_att(y[idx], tb, w)[["att"]], 0)
    }
    apply(est, 2, stats::sd, na.rm = TRUE)
  })
}

# 整飾（trimming）：剔除控制組傾向分數密度最低的 x% 實驗組（psmatch2 的 trim 選項）
psm_trim_keep <- function(t, ps, pct) {
  keep <- rep(TRUE, length(t))
  if (pct <= 0) return(keep)
  dc <- stats::density(ps[t == 0], from = 0, to = 1, n = 512)
  f <- stats::approx(dc$x, dc$y, ps[t == 1])$y
  cut <- stats::quantile(f, pct, type = 1, names = FALSE)
  drop <- which(t == 1)[f <= cut][seq_len(ceiling(sum(t == 1) * pct))]
  keep[drop[!is.na(drop)]] <- FALSE
  keep
}

# Rosenbaum 界限（Wilcoxon 符號等級檢定；Rosenbaum, 2002）：配對差異 d，依效果方向檢定
rosen_bounds <- function(d, gammas) {
  d <- d[!is.na(d) & d != 0]
  if (length(d) < 5) return(NULL)
  if (sum(d) < 0) d <- -d
  r <- rank(abs(d)); Tp <- sum(r[d > 0]); S1 <- sum(r); S2 <- sum(r^2)
  t(vapply(gammas, function(g) {
    pu <- g / (1 + g); pl <- 1 / (1 + g)
    c(gamma = g, up = stats::pnorm((Tp - pu * S1) / sqrt(pu * (1 - pu) * S2), lower.tail = FALSE),
      lo = stats::pnorm((Tp - pl * S1) / sqrt(pl * (1 - pl) * S2), lower.tail = FALSE))
  }, numeric(3)))
}

# 依設定配對（主分析、存成變項共用）
psm_match <- function(t, X, o, trim = 0) {
  fit <- psm_fit_ps(t, X)
  ps <- stats::fitted(fit); lp <- stats::predict(fit, type = "link")
  keep <- psm_trim_keep(t, ps, trim)
  method <- o$psm_method %||% "nearest"
  w <- numeric(length(t)); sc <- rep(NA_integer_, length(t))
  if (method == "kernel") {
    w[keep] <- psm_kernel_w(t[keep], ps[keep], o$psm_bw %||% .06)
  } else {
    m <- psm_nearest(t[keep], lp[keep], o$psm_ratio %||% 1, o$psm_caliper %||% .2, isTRUE(o$psm_replace))
    w[keep] <- m$w; sc[keep] <- m$subclass
  }
  list(fit = fit, ps = ps, lp = lp, w = w, subclass = sc, keep = keep)
}

psm_method_txt <- function(o) {
  if (identical(o$psm_method, "kernel")) return(sprintf(T_("核配對（Epanechnikov，頻寬 = %s）"), fmt(o$psm_bw %||% .06, 2, FALSE)))
  cal <- o$psm_caliper %||% .2
  sprintf(T_("1 對 %d 最近鄰配對（%s%s）"), as.integer(o$psm_ratio %||% 1),
          if (isTRUE(o$psm_replace)) T_("可重複使用控制組") else T_("不放回"),
          if (cal > 0) sprintf(T_("，caliper = %s 個傾向分數 logit 標準差"), fmt(cal, 2, FALSE)) else T_("，不設 caliper"))
}

# 共用的資料準備：處理變項、配對變項都有效的樣本
psm_data <- function(r, ctx) {
  tr <- psm_treat(r$treat, ctx)
  X <- psm_design(r$covs, ctx)
  ok <- !is.na(tr$t) & stats::complete.cases(X)
  if (sum(tr$t[ok] == 1) < 5 || sum(tr$t[ok] == 0) < 5) stop(T_("實驗組或控制組的有效樣本少於 5 人，無法配對。"))
  list(t = tr$t[ok], X = X[ok, , drop = FALSE], idx = which(ok), labs = tr$labs)
}

psm_tables <- function(r, ctx, o) {
  if (!length(r$treat) || !length(r$covs)) return(list())
  d <- ctx$opts$d; mg <- ctx$opts$marginal
  pdx <- tryCatch(psm_data(r, ctx), error = function(e) e)
  if (inherits(pdx, "error")) return(msg_table(T_("傾向分數配對"), conditionMessage(pdx)))
  t <- pdx$t; X <- pdx$X; gl <- pdx$labs
  ys <- lapply(r$dvs, function(v) suppressWarnings(as.numeric(ctx$dat[[v]]))[pdx$idx]); names(ys) <- r$dvs
  mm <- tryCatch(psm_match(t, X, o), error = function(e) e)
  if (inherits(mm, "error")) return(msg_table(T_("傾向分數配對"), sprintf(T_("無法配對：%s"), conditionMessage(mm))))
  fit <- mm$fit; w <- mm$w; nt <- sum(t == 1); nc <- sum(t == 0)
  out <- list()

  # ---- 表一：傾向分數模型（邏輯斯迴歸） ----
  cf <- summary(fit)$coefficients
  rn <- c(colnames(X), T_("常數"))
  ord <- c(2:nrow(cf), 1)
  cdf <- data.frame(a = rn, b = paste0(fmt(cf[ord, 1], d), stars(cf[ord, 4], mg)), se = fmt(cf[ord, 2], d),
                    z = fmt(cf[ord, 3], 2), or = c(fmt(exp(cf[ord[-length(ord)], 1]), d), ""), stringsAsFactors = FALSE)
  ll1 <- as.numeric(stats::logLik(fit)); fit0 <- stats::glm(t ~ 1, family = stats::binomial())
  ll0 <- as.numeric(stats::logLik(fit0)); lr <- 2 * (ll1 - ll0); dfm <- length(stats::coef(fit)) - 1
  bot <- data.frame(a = c("Log likelihood", sprintf("LR χ²(%d)", dfm), T_("Pseudo <i>R</i>²（McFadden）"), "<i>N</i>"),
                    b = c(fmt(ll1, d), paste0(fmt(lr, 2), stars(stats::pchisq(lr, dfm, lower.tail = FALSE), mg)),
                          fmt(1 - ll1 / ll0, d, FALSE), as.character(length(t))), se = "", z = "", or = "", stringsAsFactors = FALSE)
  out <- c(out, list(apa_table(sprintf(T_("%s的傾向分數模型（邏輯斯迴歸）"), lab(r$treat, ctx)), rbind(cdf, bot),
    labels = c(T_("配對變項"), "<i>B</i>", "<i>SE</i>", "<i>z</i>", "Exp(<i>B</i>)"),
    seps = nrow(cdf), merges = lapply(nrow(cdf) + 1:4, function(i) list(i = i, j = 2:5)),
    notes = c(sprintf(T_("依變項為是否屬於%s（1 = %s，0 = %s）。類別配對變項以第一個類別為參照組。"), lab(r$treat, ctx), gl[2], gl[1]),
              if (!is.null(ctx$w)) T_("傾向分數模型與配對不加權。"), star_note(mg)))))

  # ---- 表二：配對前後的平衡檢定 ----
  Xb <- cbind(X, ps = mm$ps); colnames(Xb)[ncol(Xb)] <- T_("傾向分數")
  wt <- w; wt[t == 1 & w > 0] <- 1
  bal <- t(vapply(seq_len(ncol(Xb)), function(j) {
    x <- Xb[, j]
    m1 <- mean(x[t == 1]); m0 <- mean(x[t == 0]); sp <- sqrt((stats::var(x[t == 1]) + stats::var(x[t == 0])) / 2)
    b0 <- if (sp > 0) 100 * (m1 - m0) / sp else NA
    tt0 <- tryCatch(stats::t.test(x[t == 1], x[t == 0], var.equal = TRUE), error = function(e) NULL)
    sel <- w > 0
    a1 <- sum(w[sel & t == 1] * x[sel & t == 1]) / sum(w[sel & t == 1]); a0 <- sum(w[sel & t == 0] * x[sel & t == 0]) / sum(w[sel & t == 0])
    b1 <- if (sp > 0) 100 * (a1 - a0) / sp else NA
    f1 <- tryCatch(summary(stats::lm(x[sel] ~ t[sel], weights = w[sel]))$coefficients, error = function(e) NULL)
    t1 <- if (!is.null(f1) && nrow(f1) >= 2) f1[2, 3:4] else c(NA, NA)
    c(m1, m0, b0, if (is.null(tt0)) c(NA, NA) else c(tt0$statistic, tt0$p.value), a1, a0, b1, t1,
      if (is.finite(b0) && abs(b0) >= 1) 100 * (1 - abs(b1) / abs(b0)) else NA)
  }, numeric(11)))
  bdf <- data.frame(a = colnames(Xb), m1 = fmt(bal[, 1], d), m0 = fmt(bal[, 2], d), b0 = fmt(bal[, 3], 1),
                    t0 = paste0(fmt(bal[, 4], 2), stars(bal[, 5], mg)),
                    a1 = fmt(bal[, 6], d), a0 = fmt(bal[, 7], d), b1 = fmt(bal[, 8], 1),
                    t1 = paste0(fmt(bal[, 9], 2), stars(bal[, 10], mg)), rd = ifelse(is.na(bal[, 11]), "—", fmt(bal[, 11], 1)), stringsAsFactors = FALSE)
  nb <- ncol(X); mb0 <- mean(abs(bal[seq_len(nb), 3]), na.rm = TRUE); mb1 <- mean(abs(bal[seq_len(nb), 8]), na.rm = TRUE)
  n_un <- sum(t == 1 & w == 0)
  out <- c(out, list(apa_table(T_("配對前後的平衡檢定"), bdf,
    labels = c(T_("配對變項"), gl[2], gl[1], T_("標準化偏誤（%）"), "<i>t</i>", gl[2], gl[1], T_("標準化偏誤（%）"), "<i>t</i>", T_("偏誤降低（%）")),
    top = list(list(values = c(T_("配對變項"), T_("配對前"), T_("配對後"), T_("偏誤降低（%）")), widths = c(1, 4, 4, 1))),
    hmerges = list(list(i = 1:2, j = 1), list(i = 1:2, j = 10)),
    seps = nb,
    notes = c(sprintf(T_("配對方法：%s。"), psm_method_txt(o)),
              T_("標準化偏誤 = 100 ×（實驗組平均數 − 控制組平均數）/ 配對前兩組變異數平均的平方根（Rosenbaum & Rubin, 1985）；|標準化偏誤| < 5% 一般視為平衡良好，< 10% 可接受。配對後的平均數與 <i>t</i> 檢定以配對權數計算；配對前 |標準化偏誤| < 1% 時不計算偏誤降低（以「—」表示）。"),
              sprintf(T_("配對變項的平均 |標準化偏誤|：配對前 %s%%，配對後 %s%%。"), fmt(mb0, 1), fmt(mb1, 1)),
              sprintf(T_("%s %d 人中有 %d 人配對成功（%s%%），%s %d 人中有 %d 人被配對使用；配對成功比例為 %s%%。"),
                      gl[2], nt, sum(t == 1 & w > 0), fmt(100 * mean(w[t == 1] > 0), 1), gl[1], nc, sum(t == 0 & w > 0),
                      fmt(100 * (sum(w > 0)) / length(t), 2)),
              if (n_un > 0) sprintf(T_("%d 位%s成員在共同支持區（caliper）外，沒有配對到控制組，ATT 只推論到配對成功者。"), n_un, gl[2]),
              star_note(mg)),
    writeup = wu_par(sprintf(T_("本研究以邏輯斯迴歸估計傾向分數，採%s。配對結果如{TAB}所示，%s %d 人中有 %d 人配對成功。"), psm_method_txt(o), gl[2], nt, sum(t == 1 & w > 0)),
      sprintf(T_("配對變項的平均 |標準化偏誤| 由配對前的 %s%% 降為配對後的 %s%%，%s。"), fmt(mb0, 1), fmt(mb1, 1),
              if (all(abs(bal[seq_len(nb), 8]) < 10, na.rm = TRUE)) T_("各變項配對後的標準化偏誤皆小於 10%，顯示兩組在配對變項上已達平衡")
              else T_("部分變項配對後的標準化偏誤仍大於 10%，平衡不夠理想，可考慮調整配對變項或 caliper"))))))

  # ---- 表三：平均處理效果（ATT） ----
  if (length(r$dvs)) {
    replace <- isTRUE(o$psm_replace)
    rows <- list(); seps <- integer(); rr <- 0
    for (v in r$dvs) {
      y <- ys[[v]]
      u <- psm_att(y, t, as.numeric(rep(1, length(t))))
      tt <- tryCatch(stats::t.test(y[t == 1], y[t == 0], var.equal = TRUE), error = function(e) NULL)
      su <- if (is.null(tt)) NA else tt$stderr
      a <- psm_att(y, t, w)
      sa <- if (identical(o$psm_method, "kernel")) psm_kernel_boot(list(y), t, X, o$psm_bw %||% .06, B = 200) else
        tryCatch(psm_att_se(y, t, w, mm$subclass, replace), error = function(e) NA)
      ta <- a[["att"]] / sa; dfa <- a[["nt"]] + a[["nc"]] - 2; pa <- 2 * stats::pt(-abs(ta), max(1, dfa))
      tu <- u[["att"]] / su; pu <- if (is.null(tt)) NA else tt$p.value
      wu_att <- c(get0("wu_att", inherits = FALSE, ifnotfound = character()), sprintf(T_("就%s而言，配對前%s與%s的差異為 %s（%s），配對後的 ATT 為 %s（<i>SE</i> = %s, <i>t</i> = %s, %s），%s。"),
        wu_lab(v, ctx), gl[2], gl[1], fmt(u[["att"]], d), wu_p(pu), fmt(a[["att"]], d), fmt(sa, d), fmt(ta, 2), wu_p(pa),
        if (wu_sig(pa)) sprintf(T_("顯示%s對%s具有顯著的%s處理效果"), wu_q(gl[2]), wu_lab(v, ctx), wu_dir(a[["att"]]))
        else if (wu_sig(pu)) T_("配對前的差異在控制選擇偏誤後不再顯著") else T_("處理效果未達顯著")))
      rows[[v]] <- data.frame(a = lab(v, ctx), b = c(T_("配對前差異"), "ATT"),
        m1 = c(sprintf("%s [%d]", fmt(u[["mt"]], d), u[["nt"]]), sprintf("%s [%d]", fmt(a[["mt"]], d), a[["nt"]])),
        m0 = c(sprintf("%s [%d]", fmt(u[["mc"]], d), u[["nc"]]), sprintf("%s [%d]", fmt(a[["mc"]], d), a[["nc"]])),
        df = c(paste0(fmt(u[["att"]], d), stars(pu, mg)), paste0(fmt(a[["att"]], d), stars(pa, mg))),
        se = c(fmt(su, d), fmt(sa, d)), t = c(fmt(tu, 2), fmt(ta, 2)), stringsAsFactors = FALSE)
      rr <- rr + 2; seps <- c(seps, rr)
    }
    out <- c(out, list(apa_table(T_("配對前後的平均處理效果"), do.call(rbind, rows),
      labels = c(T_("結果變項"), T_("比較"), gl[2], gl[1], T_("差異"), "<i>SE</i>", "<i>t</i>"),
      seps = utils::head(seps, -1), merge_v = 1,
      notes = c(sprintf(T_("%s為實驗組，%s為控制組；括號內為人數。ATT（處理組的平均處理效果）為實驗組成員與其配對控制組的平均差異。"), gl[2], gl[1]),
                sprintf(T_("配對方法：%s。"), psm_method_txt(o)),
                if (identical(o$psm_method, "kernel")) T_("ATT 的標準誤以 bootstrap 重抽 200 次估計（每次重新估計傾向分數與配對）。")
                else if (replace) T_("ATT 的標準誤為 HC3 穩健標準誤。") else T_("ATT 的標準誤為以配對組為叢集的穩健標準誤（Abadie & Spiess, 2022）。"),
                T_("配對前差異為獨立樣本 <i>t</i> 檢定。"), star_note(mg)),
      writeup = c(paste0(T_("配對前後的平均處理效果如{TAB}所示。"), wu_att[1]), wu_att[-1]))))

    # ---- 表四：敏感度分析（不同配對方法、整飾比例） ----
    alt <- list(
      list(g = T_("不同的配對方法"), lab = T_("1 對 1 最近鄰（不設 caliper）"), o = list(psm_method = "nearest", psm_ratio = 1, psm_caliper = 0)),
      list(g = T_("不同的配對方法"), lab = T_("1 對 1 最近鄰（caliper = 0.2）"), o = list(psm_method = "nearest", psm_ratio = 1, psm_caliper = .2)),
      list(g = T_("不同的配對方法"), lab = T_("1 對 1 最近鄰（caliper = 0.1）"), o = list(psm_method = "nearest", psm_ratio = 1, psm_caliper = .1)),
      list(g = T_("不同的配對方法"), lab = T_("1 對 3 最近鄰（可重複，caliper = 0.2）"), o = list(psm_method = "nearest", psm_ratio = 3, psm_caliper = .2, psm_replace = TRUE)),
      list(g = T_("不同的配對方法"), lab = T_("核配對（頻寬 = .01）"), o = list(psm_method = "kernel", psm_bw = .01)),
      list(g = T_("不同的配對方法"), lab = T_("核配對（頻寬 = .06）"), o = list(psm_method = "kernel", psm_bw = .06)),
      list(g = T_("不同的整飾比例（主分析的配對方法）"), lab = T_("整飾 2%"), o = o, trim = .02),
      list(g = T_("不同的整飾比例（主分析的配對方法）"), lab = T_("整飾 5%"), o = o, trim = .05),
      list(g = T_("不同的整飾比例（主分析的配對方法）"), lab = T_("整飾 10%"), o = o, trim = .10))
    srows <- lapply(alt, function(a) {
      oo <- utils::modifyList(list(psm_method = "nearest", psm_ratio = 1, psm_caliper = .2, psm_replace = FALSE, psm_bw = .06), a$o)
      tr <- a$trim %||% 0
      m2 <- tryCatch(psm_match(t, X, oo, tr), error = function(e) NULL)
      if (is.null(m2)) return(c(a$lab, "", "", rep("—", length(r$dvs))))
      kern <- identical(oo$psm_method, "kernel")
      se_k <- if (kern) psm_kernel_boot(ys, t, X, oo$psm_bw, tr, B = 100) else NULL
      cells <- vapply(seq_along(r$dvs), function(j) {
        y <- ys[[j]]; a2 <- psm_att(y, t, m2$w)
        s2 <- if (kern) se_k[j] else tryCatch(psm_att_se(y, t, m2$w, m2$subclass, isTRUE(oo$psm_replace)), error = function(e) NA)
        p2 <- 2 * stats::pt(-abs(a2[["att"]] / s2), max(1, a2[["nt"]] + a2[["nc"]] - 2))
        sprintf("%s%s (%s)", fmt(a2[["att"]], d), stars(p2, mg), fmt(s2, d))
      }, "")
      c(a$lab, as.character(sum(t == 1 & m2$w > 0)), as.character(sum(t == 0 & m2$w > 0)), cells)
    })
    sdf <- as.data.frame(do.call(rbind, srows), stringsAsFactors = FALSE)
    grp <- vapply(alt, `[[`, "", "g")
    sdf <- cbind(g = grp, sdf)
    out <- c(out, list(apa_table(T_("ATT 的敏感度分析"), sdf,
      labels = c("", T_("配對方法"), gl[2], gl[1], vapply(r$dvs, lab, "", ctx = ctx)),
      top = list(list(values = c("", T_("配對方法"), T_("配對成功人數"), "ATT (<i>SE</i>)"), widths = c(1, 1, 2, length(r$dvs)))),
      hmerges = list(list(i = 1:2, j = 1), list(i = 1:2, j = 2)),
      merge_v = 1, seps = 6, left = 1:2,
      notes = c(T_("敏感度分析檢視 ATT 是否因配對方法或樣本整飾而改變；估計值方向與顯著性一致時，結果具穩健性（李敦義，2011；廖錦文等，2016）。"),
                T_("核配對的標準誤以 bootstrap 重抽 100 次估計。整飾為剔除控制組傾向分數密度最低的實驗組成員（同 Stata psmatch2 的 trim 選項）。"),
                star_note(mg)),
      writeup = T_("為檢驗結果的穩健性，本研究改變配對方法（不同 caliper、1 對 3 配對、核配對）並剔除部分極端樣本重新估計 ATT，結果如{TAB}所示。若各方法的估計值方向與顯著性一致，表示處理效果不受配對方法影響，結果具穩健性；請依表中結果改寫本段。"))))

    # ---- 表五：Rosenbaum 界限（1 對 1 不放回配對時） ----
    if (!identical(o$psm_method, "kernel") && (o$psm_ratio %||% 1) == 1 && !replace && any(!is.na(mm$subclass))) {
      gams <- seq(1, 3, by = .25)
      rb <- lapply(r$dvs, function(v) {
        y <- ys[[v]]; sc <- mm$subclass; sel <- !is.na(sc) & w > 0
        dd <- data.frame(s = sc[sel], t = t[sel], y = y[sel])
        dd <- dd[!is.na(dd$y), ]
        pr <- merge(dd[dd$t == 1, c("s", "y")], dd[dd$t == 0, c("s", "y")], by = "s")
        rosen_bounds(pr$y.x - pr$y.y, gams)
      })
      if (!all(vapply(rb, is.null, TRUE))) {
        rdf <- data.frame(g = fmt(gams, 2), stringsAsFactors = FALSE)
        for (j in seq_along(rb)) {
          z <- rb[[j]]
          rdf[[paste0("u", j)]] <- if (is.null(z)) "—" else fmt_p(z[, "up"])
          rdf[[paste0("l", j)]] <- if (is.null(z)) "—" else fmt_p(z[, "lo"])
        }
        crit <- vapply(rb, function(z) if (is.null(z)) NA_real_ else { k <- which(z[, "up"] > .05)[1]; if (is.na(k)) Inf else z[k, "gamma"] }, 0)
        ctxt <- vapply(seq_along(r$dvs), function(j) if (is.na(crit[j])) "" else if (is.infinite(crit[j])) sprintf(T_("%s在 Γ = 3 時仍顯著"), lab(r$dvs[j], ctx))
                       else if (crit[j] == 1) sprintf(T_("%s在 Γ = 1 時即不顯著"), lab(r$dvs[j], ctx))
                       else sprintf(T_("%s在 Γ = %s 時不再顯著"), lab(r$dvs[j], ctx), fmt(crit[j], 2)), "")
        out <- c(out, list(apa_table(T_("Rosenbaum 界限敏感度分析"), rdf,
          labels = c("Γ", rep(c(T_("上界 <i>p</i>（sig+）"), T_("下界 <i>p</i>（sig−）")), length(r$dvs))),
          top = list(list(values = c("Γ", vapply(r$dvs, lab, "", ctx = ctx)), widths = c(1, rep(2, length(r$dvs))))),
          hmerges = list(list(i = 1:2, j = 1)),
          notes = c(T_("Γ 為未觀察到的干擾因素使配對的兩人接受處理的勝算相差的倍數；Γ = 1 表示沒有隱藏偏誤。上界 <i>p</i> 是在該程度的隱藏偏誤下最不利的顯著水準，若在 Γ 稍大於 1 時即超過 .05，代表結果對隱藏偏誤敏感（Rosenbaum, 2002；DiPrete & Gangl, 2004）。"),
                    T_("以配對組差異的 Wilcoxon 符號等級檢定計算，依估計效果的方向進行單尾檢定。"),
                    if (any(nzchar(ctxt))) paste0(paste(ctxt[nzchar(ctxt)], collapse = T_("；")), T_("。"))),
          writeup = wu_par(T_("為評估未觀察到的干擾因素可能造成的隱藏偏誤，本研究進行 Rosenbaum（2002）界限敏感度分析，結果如{TAB}所示。"),
                           if (any(nzchar(ctxt))) wu_end(paste(ctxt[nzchar(ctxt)], collapse = T_("；"))) else "",
                           T_("Γ 臨界值越大，表示需要越強的隱藏偏誤才會推翻結論，結果越穩健。")))))
      }
    }
  }

  # ---- 圖：配對前後的傾向分數分布 ----
  out <- c(out, list(apa_figure(T_("配對前後的傾向分數分布"), "psdist",
    list(ps = mm$ps, t = t, w = w, groups = rev(gl), titles = c(T_("配對前"), T_("配對後")), xlab = T_("傾向分數")),
    notes = sprintf(T_("橫軸上方為%s、下方為%s；配對後只呈現配對成功的樣本（核配對時為使用到的控制組）。"), gl[2], gl[1]))))
  out
}

# 存成變項：1 = 配對成功的實驗組、2 = 配對到的控制組、未配對為遺漏值
psm_assign <- function(d, def) {
  ctx <- list(dat = d, meta = def$meta, vtype = def$vtype)
  r <- list(treat = def$vars[1], covs = def$vars[-1])
  pdx <- psm_data(r, ctx)
  mm <- psm_match(pdx$t, pdx$X, def$o)
  x <- rep(NA_real_, nrow(d))
  x[pdx$idx[pdx$t == 1 & mm$w > 0]] <- 1; x[pdx$idx[pdx$t == 0 & mm$w > 0]] <- 2
  list(x = x, sizes = c(sum(x == 1, na.rm = TRUE), sum(x == 2, na.rm = TRUE)), centers = NULL)
}

# ---- 傾向分數分布圖：左右兩格（配對前、配對後），實驗組畫在橫軸上方、控制組在下方 ----
draw_psdist <- function(dat) {
  op <- graphics::par(mfrow = c(1, 2), mar = c(3.6, 4, 2.2, .8), family = FIG_FONT, mgp = c(2.2, .6, 0), tcl = -.3)
  on.exit(graphics::par(op))
  br <- seq(0, 1, by = .05)
  panel <- function(ps, t, ttl) {
    h1 <- graphics::hist(ps[t == 1], breaks = br, plot = FALSE)$counts
    h0 <- graphics::hist(ps[t == 0], breaks = br, plot = FALSE)$counts
    p1 <- h1 / max(1, sum(h1)); p0 <- h0 / max(1, sum(h0))
    ym <- max(c(p1, p0, .05)) * 1.1
    graphics::plot(NA, xlim = c(0, 1), ylim = c(-ym, ym), xlab = dat$xlab, ylab = "", yaxt = "n", bty = "l", main = ttl, font.main = 1, cex.main = 1)
    at <- pretty(c(0, ym), 3); graphics::axis(2, at = c(-at, at), labels = paste0(round(c(at, at) * 100), "%"), las = 1, cex.axis = .8)
    graphics::rect(br[-length(br)], 0, br[-1], p1, col = "grey35", border = "white")
    graphics::rect(br[-length(br)], -p0, br[-1], 0, col = "grey85", border = "grey40")
    graphics::abline(h = 0, lwd = 1)
    u <- graphics::par("usr")
    graphics::text(u[1] + .02, ym * .9, sprintf("%s (n = %d)", dat$groups[1], sum(t == 1)), adj = c(0, .5), cex = .8)
    graphics::text(u[1] + .02, -ym * .9, sprintf("%s (n = %d)", dat$groups[2], sum(t == 0)), adj = c(0, .5), cex = .8)
  }
  panel(dat$ps, dat$t, dat$titles[1])
  sel <- dat$w > 0
  panel(dat$ps[sel], dat$t[sel], dat$titles[2])
}
