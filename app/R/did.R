# 差異中之差異（DID）與事件研究
#
# 兩組兩期：Y = β0 + β1 處理組 + β2 處理後 + δ（處理組 × 處理後）+ 控制變項
#   δ 即 DID 估計值（李春長等，2017 的「差異中之差異法算式表」）
# 有個體代號時加做雙向固定效果（個體 + 時間固定效果；黃紀，2018）；標準誤以個體為叢集
# 時間有三期以上時加做事件研究：處理組 × 各期虛擬變項（以政策前一期為參照），
#   檢驗政策前各期係數是否皆為 0（平行趨勢；Angrist & Pischke, 2009）
#
# o（分析選項）：did_t0（政策開始的時間值；空白時取時間變項的最後一期為處理後）

# 依組別把矩陣各欄減去組平均（固定效果的組內轉換）
demean_by <- function(M, g, w = NULL) {
  M <- as.matrix(M)
  if (is.null(w)) {
    mu <- rowsum(M, g) / as.vector(table(g)[as.character(sort(unique(g)))])
  } else {
    mu <- rowsum(M * w, g) / as.vector(rowsum(w, g))
  }
  M - mu[match(g, sort(unique(g))), , drop = FALSE]
}

# 時間變項的各期（數值就依數值排序）
time_levels <- function(x) {
  u <- unique(x[!is.na(x)])
  if (is.numeric(u)) sort(u) else sort(u)
}

# 叢集穩健或 HC1 標準誤的係數表
coef_tab <- function(fit, cluster = NULL) {
  V <- if (!is.null(cluster)) sandwich::vcovCL(fit, cluster = cluster, type = "HC1") else sandwich::vcovHC(fit, type = "HC1")
  b <- stats::coef(fit); ok <- !is.na(b); b <- b[ok]; V <- V[names(b), names(b), drop = FALSE]
  se <- sqrt(diag(V)); tv <- b / se
  dfr <- if (!is.null(cluster)) length(unique(cluster)) - 1 else stats::df.residual(fit)
  list(b = b, se = se, t = tv, p = 2 * stats::pt(-abs(tv), dfr), V = V, df = dfr)
}

cell_bse <- function(ct, nm, d, mg) {
  if (!nm %in% names(ct$b)) return("")
  sprintf("%s%s\n(%s)", fmt(ct$b[[nm]], d), stars(ct$p[[nm]], mg), fmt(ct$se[[nm]], d))
}

did_tables <- function(r, ctx, o) {
  if (!length(r$dvs) || !length(r$treat) || !length(r$time)) return(list())
  d <- ctx$opts$d; mg <- ctx$opts$marginal
  tf <- fac_of(r$treat, ctx)
  if (length(tf$lab) != 2) return(msg_table(T_("差異中之差異分析"), sprintf(T_("處理組變項「%s」需要剛好兩個類別（例如 0 = 控制組、1 = 實驗組）。"), lab(r$treat, ctx))))
  G <- ifelse(is.na(tf$f), NA, as.integer(tf$f) - 1L); gl <- tf$lab
  tm <- ctx$dat[[r$time]]; tl <- time_levels(tm)
  if (length(tl) < 2) return(msg_table(T_("差異中之差異分析"), T_("時間變項至少要有兩期。")))
  t0 <- o$did_t0
  t0 <- if (is.null(t0) || is.na(t0) || !nzchar(as.character(t0))) tl[length(tl)] else t0
  tpos <- match(as.character(tm), as.character(tl))
  k0 <- if (is.numeric(tl)) which(tl >= as.numeric(t0))[1] else match(as.character(t0), as.character(tl))
  if (is.na(k0) || k0 < 2) return(msg_table(T_("差異中之差異分析"), sprintf(T_("政策開始時間「%s」之前沒有任何時期；請在選項中設定政策開始的時間（時間變項的值）。"), t0)))
  post <- as.integer(tpos >= k0)
  tlab <- level_label(tl, r$time, tm, ctx$meta)
  unit <- if (length(r$unit)) ctx$dat[[r$unit]] else NULL
  w <- ctx$w
  ctrl <- r$ctrl %||% character()
  Xc <- if (length(ctrl)) psm_design(ctrl, ctx) else NULL
  out <- list(); reg_cols <- list(); evs <- list()

  for (v in r$dvs) {
    y <- suppressWarnings(as.numeric(ctx$dat[[v]]))
    ok <- !is.na(y) & !is.na(G) & !is.na(tpos) & (if (is.null(w)) TRUE else !is.na(w)) &
      (if (is.null(Xc)) TRUE else stats::complete.cases(Xc)) & (if (is.null(unit)) TRUE else !is.na(unit))
    dd <- data.frame(y = y[ok], G = G[ok], P = post[ok], tp = tpos[ok])
    if (!is.null(Xc)) dd <- cbind(dd, setNames(as.data.frame(Xc[ok, , drop = FALSE]), paste0("c", seq_len(ncol(Xc)))))
    ww <- if (is.null(w)) NULL else w[ok]; cl <- if (is.null(unit)) NULL else unit[ok]
    if (length(unique(dd$G)) < 2 || length(unique(dd$P)) < 2) next
    # ---- 平均數 2×2 ----
    wm <- function(s) { if (!any(s)) return(NA); if (is.null(ww)) mean(dd$y[s]) else sum(ww[s] * dd$y[s]) / sum(ww[s]) }
    M <- matrix(c(wm(dd$G == 0 & dd$P == 0), wm(dd$G == 0 & dd$P == 1), wm(dd$G == 1 & dd$P == 0), wm(dd$G == 1 & dd$P == 1)), 2, byrow = TRUE)
    nn <- matrix(c(sum(dd$G == 0 & dd$P == 0), sum(dd$G == 0 & dd$P == 1), sum(dd$G == 1 & dd$P == 0), sum(dd$G == 1 & dd$P == 1)), 2, byrow = TRUE)
    # ---- 迴歸 ----
    cn <- grep("^c", names(dd), value = TRUE)
    f1 <- stats::lm(y ~ G + P + G:P, data = dd, weights = ww)
    ct1 <- coef_tab(f1, cl)
    models <- list(list(lab = T_("基本模型"), ct = ct1, fit = f1, fe = FALSE))
    if (length(cn)) {
      f2 <- stats::lm(stats::as.formula(paste("y ~ G + P + G:P +", paste(cn, collapse = " + "))), data = dd, weights = ww)
      models[[2]] <- list(lab = T_("加入控制變項"), ct = coef_tab(f2, cl), fit = f2, fe = FALSE)
    }
    if (!is.null(cl)) {
      # 雙向固定效果：個體固定效果（組內轉換）＋時間虛擬變項
      TD <- stats::model.matrix(~ factor(tp), dd)[, -1, drop = FALSE]
      Z <- cbind(y = dd$y, GP = dd$G * dd$P, if (length(cn)) as.matrix(dd[, cn, drop = FALSE]), TD)
      Zd <- demean_by(Z, cl, ww)
      zd <- as.data.frame(Zd); names(zd) <- c("y", "GP", cn, paste0("t", seq_len(ncol(TD))))
      f3 <- stats::lm(y ~ . - 1, data = zd, weights = ww)
      ct3 <- coef_tab(f3, cl); names(ct3$b)[names(ct3$b) == "GP"] <- "G:P"
      names(ct3$se)[names(ct3$se) == "GP"] <- "G:P"; names(ct3$p)[names(ct3$p) == "GP"] <- "G:P"
      r2w <- 1 - sum(stats::residuals(f3)^2 * (ww %||% 1)) / sum(zd$y^2 * (ww %||% 1))
      models[[length(models) + 1]] <- list(lab = T_("雙向固定效果"), ct = ct3, fit = f3, fe = TRUE, r2w = r2w, ng = length(unique(cl)))
    }
    reg_cols[[v]] <- list(models = models, cn = cn, n = nrow(dd), M = M, nn = nn)
    # ---- 事件研究（三期以上） ----
    if (length(tl) >= 3) {
      ref <- k0 - 1
      ks <- setdiff(sort(unique(dd$tp)), ref)
      ED <- vapply(ks, function(k) as.numeric(dd$G == 1 & dd$tp == k), numeric(nrow(dd)))
      if (!is.matrix(ED)) ED <- matrix(ED, ncol = length(ks))
      colnames(ED) <- paste0("e", ks)
      TD <- stats::model.matrix(~ factor(tp), dd)[, -1, drop = FALSE]; colnames(TD) <- paste0("t", seq_len(ncol(TD)))
      if (!is.null(cl)) {
        Z <- cbind(y = dd$y, ED, if (length(cn)) as.matrix(dd[, cn, drop = FALSE]), TD)
        zd <- as.data.frame(demean_by(Z, cl, ww))
        fe <- stats::lm(y ~ . - 1, data = zd, weights = ww)
      } else {
        zd <- data.frame(y = dd$y, G = dd$G, ED, if (length(cn)) dd[, cn, drop = FALSE], TD)
        fe <- stats::lm(y ~ ., data = zd, weights = ww)
      }
      ce <- coef_tab(fe, cl)
      pre <- intersect(paste0("e", ks[ks < ref]), names(ce$b))
      ftest <- NULL
      if (length(pre)) {
        bb <- ce$b[pre]; VV <- ce$V[pre, pre, drop = FALSE]
        Fv <- tryCatch(drop(t(bb) %*% solve(VV, bb)) / length(pre), error = function(e) NA)
        ftest <- c(F = Fv, df1 = length(pre), df2 = ce$df, p = stats::pf(Fv, length(pre), ce$df, lower.tail = FALSE))
      }
      evs[[v]] <- list(ks = ks, ce = ce, ref = ref, ftest = ftest,
                       gm = rbind(tapply(dd$y[dd$G == 0], factor(dd$tp[dd$G == 0], levels = seq_along(tl)), mean),
                                  tapply(dd$y[dd$G == 1], factor(dd$tp[dd$G == 1], levels = seq_along(tl)), mean)))
    }
  }
  if (!length(reg_cols)) return(msg_table(T_("差異中之差異分析"), T_("有效樣本中實驗組、控制組或處理前後缺少其中一類，無法估計。")))
  pre_lab <- if (k0 - 1 == 1) tlab[1] else sprintf("%s–%s", tlab[1], tlab[k0 - 1])
  post_lab <- if (k0 == length(tl)) tlab[k0] else sprintf("%s–%s", tlab[k0], tlab[length(tl)])

  # ---- 表一：差異中之差異算式表（平均數） ----
  rows <- list(); seps <- integer(); rr <- 0
  for (v in names(reg_cols)) {
    z <- reg_cols[[v]]; M <- z$M; nn <- z$nn
    ct <- z$models[[1]]$ct
    did_p <- ct$p[["G:P"]]
    rl <- c(if (grepl("控制|對照|[Cc]ontrol", gl[1])) gl[1] else sprintf(T_("%s（控制組）"), gl[1]),
            if (grepl("實驗|處理|[Tt]reat", gl[2])) gl[2] else sprintf(T_("%s（實驗組）"), gl[2]))
    blk <- data.frame(a = lab(v, ctx), b = c(rl, T_("實驗組與控制組之差異")),
      pre = c(sprintf("%s [%d]", fmt(M[1, 1], d), nn[1, 1]), sprintf("%s [%d]", fmt(M[2, 1], d), nn[2, 1]), fmt(M[2, 1] - M[1, 1], d)),
      pst = c(sprintf("%s [%d]", fmt(M[1, 2], d), nn[1, 2]), sprintf("%s [%d]", fmt(M[2, 2], d), nn[2, 2]), fmt(M[2, 2] - M[1, 2], d)),
      df = c(fmt(M[1, 2] - M[1, 1], d), fmt(M[2, 2] - M[2, 1], d), paste0("<b>", fmt((M[2, 2] - M[2, 1]) - (M[1, 2] - M[1, 1]), d), stars(did_p, mg), "</b>")),
      stringsAsFactors = FALSE)
    rows[[v]] <- blk; rr <- rr + 3; seps <- c(seps, rr)
  }
  multi <- length(reg_cols) > 1
  t1 <- do.call(rbind, rows); if (!multi) t1$a <- NULL
  out <- c(out, list(apa_table(T_("差異中之差異法算式表"), t1,
    labels = c(if (multi) T_("結果變項"), "", sprintf(T_("處理前（%s）"), pre_lab), sprintf(T_("處理後（%s）"), post_lab), T_("處理前後之差異")),
    seps = utils::head(seps, -1), merge_v = if (multi) 1 else integer(), left = if (multi) 1:2 else 1,
    notes = c(T_("表中為各組平均數，括號內為人數；右下角粗體為差異中之差異（DID）估計值 =（實驗組處理後 − 處理前）−（控制組處理後 − 處理前），其顯著性依基本迴歸模型中「處理組 × 處理後」的係數檢定。"),
              weight_note(ctx), star_note(mg)),
    writeup = {
      wd <- vapply(names(reg_cols), function(v) {
        z <- reg_cols[[v]]; M <- z$M; ct <- z$models[[1]]$ct; dd_ <- (M[2, 2] - M[2, 1]) - (M[1, 2] - M[1, 1])
        sprintf(T_("就%s而言，%s在政策後的變化為 %s，%s為 %s，兩者相減的差異中之差異估計值為 %s（%s），%s"), wu_lab(v, ctx), gl[2], fmt(M[2, 2] - M[2, 1], d),
                gl[1], fmt(M[1, 2] - M[1, 1], d), fmt(dd_, d), wu_p(ct$p[["G:P"]]),
                if (wu_sig(ct$p[["G:P"]])) sprintf(T_("表示政策使%s的%s顯著%s"), gl[2], wu_lab(v, ctx), if (dd_ > 0) T_("提高") else T_("降低")) else T_("政策效果未達顯著"))
      }, "")
      c(paste0(T_("差異中之差異法的計算如{TAB}所示。"), wu_end(wd[1])), if (length(wd) > 1) vapply(wd[-1], wu_end, ""))
    })))

  # ---- 表二：迴歸估計 ----
  cols <- list(); heads <- character(); tops <- character(); widths <- integer()
  ctrl_lab <- if (!is.null(Xc)) colnames(Xc) else character()
  rn <- c(sprintf(T_("處理組（%s）"), gl[2]), T_("處理後"), sprintf(T_("處理組 × 處理後（DID）")), ctrl_lab, T_("常數"))
  keys <- c("G", "P", "G:P", if (length(ctrl_lab)) paste0("c", seq_along(ctrl_lab)), "(Intercept)")
  for (v in names(reg_cols)) {
    z <- reg_cols[[v]]
    for (m in z$models) {
      cells <- vapply(keys, function(k) cell_bse(m$ct, k, d, mg), "")
      if (m$fe) cells[keys %in% c("G", "P", "(Intercept)")] <- T_("（被固定效果吸收）")
      sm <- summary(m$fit)
      bot <- c(if (m$fe) T_("是") else T_("否"), if (m$fe) T_("是") else T_("否"), format(z$n, big.mark = ","),
               if (m$fe) fmt(m$r2w, d, FALSE) else fmt(sm$r.squared, d, FALSE),
               if (m$fe) "" else fmt(sm$adj.r.squared, d, FALSE))
      cols[[length(cols) + 1]] <- c(cells, bot)
      heads <- c(heads, sprintf("(%d) %s", length(cols), m$lab))
    }
    tops <- c(tops, lab(v, ctx)); widths <- c(widths, length(z$models))
  }
  tab2 <- data.frame(a = c(rn, T_("個體固定效果"), T_("時間固定效果"), T_("觀察值數"), T_("<i>R</i>²"), T_("調整後 <i>R</i>²")),
                     do.call(cbind, cols), stringsAsFactors = FALSE)
  has_fe <- any(vapply(reg_cols, function(z) any(vapply(z$models, `[[`, TRUE, "fe")), TRUE))
  se_txt <- if (length(r$unit)) sprintf(T_("括號內為以%s為叢集的穩健標準誤。"), lab(r$unit, ctx)) else T_("括號內為 HC1 穩健標準誤。")
  out <- c(out, list(apa_table(T_("差異中之差異迴歸分析"), tab2,
    labels = c(T_("變項"), heads),
    top = if (multi) list(list(values = c(T_("變項"), tops), widths = c(1, widths))) else list(),
    hmerges = if (multi) list(list(i = 1:2, j = 1)) else list(),
    seps = c(length(rn), length(rn) + 2),
    notes = c(sprintf(T_("處理組：%s = 1、%s = 0；處理後：%s 之後（含）= 1。"), gl[2], gl[1], tlab[k0]),
              se_txt,
              if (has_fe) T_("雙向固定效果模型控制個體固定效果（組內轉換）與各期時間虛擬變項，處理組與處理後的主效果被固定效果吸收，其 <i>R</i>² 為組內 <i>R</i>²；兩期且每個個體在兩期都有觀察值時，DID 估計值與差分模型相同（黃紀，2018）。"),
              T_("DID 估計值成立的前提是平行趨勢假設：若沒有政策，實驗組與控制組的變化趨勢相同。"),
              weight_note(ctx), star_note(mg)),
    writeup = {
      wr <- vapply(names(reg_cols), function(v) {
        ms <- reg_cols[[v]]$models
        parts <- vapply(ms, function(m) if ("G:P" %in% names(m$ct$b)) sprintf(T_("%s的 DID 係數為 %s（<i>SE</i> = %s, %s）"), m$lab, fmt(m$ct$b[["G:P"]], d), fmt(m$ct$se[["G:P"]], d), wu_p(m$ct$p[["G:P"]])) else "", "")
        allsig <- all(vapply(ms, function(m) wu_sig(m$ct$p[["G:P"]]), TRUE)); nonsig <- !any(vapply(ms, function(m) wu_sig(m$ct$p[["G:P"]]), TRUE))
        sprintf(T_("以%s為結果變項時，%s%s"), wu_lab(v, ctx), paste(parts[nzchar(parts)], collapse = T_("；")),
                if (length(ms) > 1 && allsig) T_("；加入控制變項或固定效果後結果一致，政策效果具穩健性") else if (nonsig) T_("；政策效果皆未達顯著") else T_("；各模型的結果不盡一致，宜審慎解讀"))
      }, "")
      c(paste0(T_("差異中之差異迴歸分析如{TAB}所示。"), wu_end(wr[1])), if (length(wr) > 1) vapply(wr[-1], wu_end, ""))
    })))

  # ---- 表三與圖：事件研究 ----
  if (length(evs)) {
    allk <- sort(unique(unlist(lapply(evs, function(e) c(e$ks, e$ref)))))
    erows <- lapply(allk, function(k) {
      c(sprintf(T_("%s（%+d）"), tlab[k], k - k0),
        unlist(lapply(evs, function(e) {
          if (k == e$ref) return(c(T_("（參照期）"), ""))
          nm <- paste0("e", k)
          if (!nm %in% names(e$ce$b)) return(c("", ""))
          b <- e$ce$b[[nm]]; s <- e$ce$se[[nm]]; q <- stats::qt(.975, e$ce$df)
          c(paste0(fmt(b, d), stars(e$ce$p[[nm]], mg), "\n(", fmt(s, d), ")"), sprintf("[%s, %s]", fmt(b - q * s, d), fmt(b + q * s, d)))
        })))
    })
    edf <- as.data.frame(do.call(rbind, erows), stringsAsFactors = FALSE)
    ftxt <- vapply(names(evs), function(v) {
      f <- evs[[v]]$ftest; if (is.null(f)) return("")
      sprintf(T_("%s：政策前各期係數皆為 0 的聯合檢定 <i>F</i>(%d, %d) = %s，%s，%s"), lab(v, ctx), f[["df1"]], f[["df2"]], fmt(f[["F"]], 2), p_txt(f[["p"]]),
              if (isTRUE(f[["p"]] >= .05)) T_("支持平行趨勢假設") else T_("政策前兩組趨勢已有差異，平行趨勢假設可能不成立"))
    }, "")
    multi_e <- length(evs) > 1
    out <- c(out, list(apa_table(T_("事件研究：處理組 × 各期的效果"), edf,
      labels = c(T_("時期（相對政策開始）"), rep(c(T_("係數 (<i>SE</i>)"), "95% CI"), length(evs))),
      top = if (multi_e) list(list(values = c(T_("時期（相對政策開始）"), vapply(names(evs), lab, "", ctx = ctx)), widths = c(1, rep(2, length(evs))))) else list(),
      hmerges = if (multi_e) list(list(i = 1:2, j = 1)) else list(),
      seps = which(allk == k0 - 1),
      notes = c(sprintf(T_("以政策開始前一期（%s）為參照期，係數為實驗組與控制組在該期的差異相對於參照期差異的變化；括號內的數字為距離政策開始的期數。"), tlab[k0 - 1]),
                if (any(nzchar(ftxt))) paste0(paste(ftxt[nzchar(ftxt)], collapse = T_("；")), T_("。")),
                if (length(r$unit)) T_("模型包含個體與時間固定效果。") else T_("模型包含處理組虛擬變項與時間固定效果。"),
                se_txt, star_note(mg)),
      writeup = wu_par(sprintf(T_("為檢驗平行趨勢假設並觀察政策效果的動態變化，本研究進行事件研究分析（以%s為參照期），結果如{TAB}所示。"), tlab[k0 - 1]),
                       if (any(nzchar(ftxt))) wu_end(paste(ftxt[nzchar(ftxt)], collapse = T_("；"))) else "",
                       T_("政策開始後各期的係數則反映政策效果隨時間的變化。")))))
    for (v in names(evs)) {
      e <- evs[[v]]
      k_all <- sort(c(e$ks, e$ref)); q <- stats::qt(.975, e$ce$df)
      est <- vapply(k_all, function(k) if (k == e$ref) 0 else e$ce$b[[paste0("e", k)]] %||% NA, 0)
      se <- vapply(k_all, function(k) if (k == e$ref) 0 else e$ce$se[[paste0("e", k)]] %||% NA, 0)
      out <- c(out, list(apa_figure(sprintf(T_("%s的事件研究圖"), lab(v, ctx)), "event",
        list(x = tlab[k_all], est = est, lo = est - q * se, hi = est + q * se, cut = which(k_all == e$ref) + .5,
             ylab = T_("處理效果（相對參照期）"), xlab = lab(r$time, ctx)),
        notes = T_("圓點為各期係數，線段為 95% 信賴區間；虛線左側為政策前、右側為政策後。政策前的係數都接近 0 時，支持平行趨勢假設。"))))
      out <- c(out, list(apa_figure(sprintf(T_("%s的各組平均數趨勢"), lab(v, ctx)), "interact",
        list(x = tlab, groups = c(gl[1], gl[2]), m = e$gm, xlab = lab(r$time, ctx), ylab = lab(v, ctx)),
        notes = sprintf(T_("政策於%s開始。"), tlab[k0]))))
    }
  }
  out
}

# ---- 事件研究圖：各期係數與 95% 信賴區間 ----
draw_event <- function(dat) {
  k <- length(dat$est)
  op <- graphics::par(mar = c(4.2, 4.6, 1.2, 1), family = FIG_FONT, mgp = c(2.6, .6, 0), tcl = -.3)
  on.exit(graphics::par(op))
  yr <- range(c(dat$lo, dat$hi, 0), na.rm = TRUE); pad <- diff(yr) * .08 + 1e-8
  graphics::plot(NA, xlim = c(.5, k + .5), ylim = yr + c(-pad, pad), xaxt = "n", xlab = dat$xlab, ylab = wrap_chars(dat$ylab, 14), las = 1, bty = "l")
  graphics::axis(1, at = seq_len(k), labels = dat$x, cex.axis = if (k > 10) .7 else .9)
  graphics::abline(h = 0, lty = 1, col = "grey50")
  graphics::abline(v = dat$cut, lty = 2)
  graphics::segments(seq_len(k), dat$lo, seq_len(k), dat$hi, lwd = 1.4)
  graphics::points(seq_len(k), dat$est, pch = 16, cex = 1.1)
}
