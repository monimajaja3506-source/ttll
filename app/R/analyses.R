# 各種分析：每個函式回傳 apa_table 物件的 list
#
# ctx 內容：
#   dat    資料（含合併變項欄位）
#   meta   list(label = 變項標籤, vlab = 數值標籤)
#   comps  合併變項 list(名稱 = 題目變項向量)
#   w      權數向量或 NULL；nm_weight 權數變項名稱（避免與 w 部分比對）
#   vtype  每個變項的型態："cont" 或參照組數值
#   opts   d（小數位數）、marginal、show_b、show_beta、show_vif、show_or、sort_items

get_type <- function(v, ctx) {
  t <- ctx$vtype[[v]]
  if (!is.null(t)) return(t)
  x <- ctx$dat[[v]]
  if (default_is_cat(x, v, ctx$meta, ctx$comps)) var_levels(x, v, ctx$meta)$value[1] else "cont"
}

weight_note <- function(ctx) {
  if (is.null(ctx$w)) character() else sprintf(T_("本表採加權分析（權數變項：%s）。"), ctx$nm_weight)
}

lab <- function(v, ctx) var_label(v, ctx$meta)

design_of <- function(d) {
  if (".cl" %in% names(d)) survey::svydesign(ids = ~.cl, weights = ~.w, data = d)
  else survey::svydesign(ids = ~1, weights = ~.w, data = d)
}

# 穩健標準誤（未加權時使用）：HC1、HC3、叢集穩健（CR1）
robust_vcov <- function(fit, dd, family, type) {
  X <- stats::model.matrix(fit); n <- nrow(X); k <- ncol(X)
  if (family == "linear") {
    e <- stats::residuals(fit); bread <- solve(crossprod(X))
  } else {
    mu <- stats::fitted(fit); e <- dd$y - mu; bread <- solve(crossprod(X, X * (mu * (1 - mu))))
  }
  if (type == "cluster") {
    U <- rowsum(X * e, dd$.cl); G <- nrow(U)
    adj <- G / (G - 1) * (if (family == "linear") (n - 1) / (n - k) else 1)
    meat <- crossprod(U) * adj; df <- G - 1
  } else if (type == "HC3") {
    h <- stats::hatvalues(fit); meat <- crossprod(X * (e / (1 - h))); df <- n - k; G <- NA
  } else {
    meat <- crossprod(X * e) * n / (n - k); df <- n - k; G <- NA
  }
  list(V = bread %*% meat %*% bread, df = df, G = G)
}

# ======================================================================
# 樣本背景統計表（類別變項）
# ======================================================================
# 選項不超過 15 種的變項列人數與百分比；種類更多的（例如實際歲數）和合併變項算連續變項
bg_is_cont <- function(v, ctx) v %in% names(ctx$comps) || length(unique(stats::na.omit(ctx$dat[[v]]))) > 15

# cont：要以平均數、標準差呈現的變項（控制變項裡的實際歲數、合併變項等）
bg_table <- function(vars, ctx, cont = character()) {
  if (!length(vars)) return(list())
  rows <- list(); seps <- integer(); r <- 0; nv <- integer()
  for (v in vars) {
    x <- ctx$dat[[v]]; w <- w_or_1(ctx$w, length(x))
    if (v %in% cont) {
      x <- as.numeric(x); nv <- c(nv, sum(!is.na(x)))
      rows[[v]] <- data.frame(a = sprintf(T_("%s\n（<i>n</i> = %d）"), lab(v, ctx), sum(!is.na(x))), b = T_("平均數（標準差）"), c = as.character(sum(!is.na(x))),
                              d = sprintf(T_("%s（%s）"), fmt(wmean(x, ctx$w), ctx$opts$d), fmt(wsd(x, ctx$w), ctx$opts$d)), stringsAsFactors = FALSE)
      r <- r + 1; seps <- c(seps, r); next
    }
    lv <- var_levels(x, v, ctx$meta)
    ok <- !is.na(x); nv <- c(nv, sum(ok))
    n <- vapply(lv$value, function(val) sum(ok & as.character(x) == val), numeric(1))
    wn <- vapply(lv$value, function(val) sum(w[ok & as.character(x) == val], na.rm = TRUE), numeric(1))
    # 變項名稱下一行寫這題的有效樣本數（未加權）
    rows[[v]] <- data.frame(a = sprintf(T_("%s\n（<i>n</i> = %d）"), lab(v, ctx), sum(ok)), b = lv$label, c = as.character(n),
                            d = fmt(wn / sum(wn) * 100, 1), stringsAsFactors = FALSE)
    r <- r + nrow(lv); seps <- c(seps, r)
  }
  df <- do.call(rbind, rows)
  N <- nrow(ctx$dat)
  # 寫法範例：各背景變項人數最多的類別
  wu_parts <- vapply(vars, function(v) {
    if (v %in% cont) { x <- as.numeric(ctx$dat[[v]]); return(sprintf(T_("%s（%s）"), wu_lab(v, ctx), wu_msd(wmean(x, ctx$w), wsd(x, ctx$w), ctx$opts$d))) }
    x <- ctx$dat[[v]]; w <- w_or_1(ctx$w, length(x)); lv <- var_levels(x, v, ctx$meta); ok <- !is.na(x)
    wn <- vapply(lv$value, function(val) sum(w[ok & as.character(x) == val], na.rm = TRUE), 0)
    n <- vapply(lv$value, function(val) sum(ok & as.character(x) == val), 0)
    if (!length(wn) || sum(wn) == 0) return("")
    k <- which.max(wn)
    sprintf(T_("%s以%s最多（%d 人，占 %s%%）"), wu_lab(v, ctx), lv$label[k], as.integer(n[k]), fmt(wn[k] / sum(wn) * 100, 1))
  }, "")
  writeup <- wu_par(sprintf(T_("本研究有效樣本共 %d 人，樣本背景如{TAB}所示。"), N),
                    if (any(nzchar(wu_parts))) wu_end(paste(wu_parts[nzchar(wu_parts)], collapse = T_("；"))))
  # 說明 n：各題的有效樣本數；有題目有遺漏時，說明 n 為什麼不同
  n_note <- if (all(nv == N)) sprintf(T_("<i>N</i> = %d，各背景變項皆無遺漏值。"), N) else
    sprintf(T_("<i>N</i> = %d。各背景變項下方的 <i>n</i> 為該題的有效樣本數（排除未作答或設為遺漏值者），因各題遺漏情形不同，<i>n</i> 也不相同；有效百分比以該題的有效樣本數為分母計算。"), N)
  notes <- c(n_note, weight_note(ctx))
  if (!is.null(ctx$w)) notes <- c(notes, T_("人數為未加權樣本數，百分比為加權後結果。"))
  if (any(vars %in% cont)) notes <- c(notes, T_("連續變項列出平均數，括號內為標準差。"))
  list(apa_table(T_("樣本個人背景資料統計表"), df,
                 labels = c(T_("背景變項"), T_("類別"), T_("人數"), T_("有效百分比（%）")),
                 seps = seps, merge_v = 1, left = integer(), notes = notes, writeup = writeup))
}

# ======================================================================
# 各變項敘述統計表（連續變項）
# ======================================================================
desc_table <- function(vars, ctx) {
  if (!length(vars)) return(list())
  d <- ctx$opts$d
  df <- do.call(rbind, lapply(vars, function(v) {
    x <- as.numeric(ctx$dat[[v]])
    data.frame(a = lab(v, ctx), n = as.character(sum(!is.na(x))),
               m = fmt(wmean(x, ctx$w), d), s = fmt(wsd(x, ctx$w), d), stringsAsFactors = FALSE)
  }))
  list(apa_table(T_("各變項敘述統計分析"), df,
                 labels = c(T_("變項"), "<i>N</i>", "<i>M</i>", "<i>SD</i>"), notes = weight_note(ctx),
                 writeup = wu_desc(vars, ctx)))
}

# 自變項與依變項之描述性統計：合併變項列出每一題與構面平均；單題列平均數、標準差；類別變項（cats）列各類別的人數與百分比
ivdv_table <- function(vars, ctx, cats = character(), title = T_("自變項與依變項之描述性統計")) {
  if (!length(vars)) return(list())
  d <- ctx$opts$d; rows <- list(); seps <- integer(); merges <- list(); r <- 0
  one <- function(v, a, b) { x <- as.numeric(ctx$dat[[v]])
    data.frame(a = a, b = b, n = as.character(sum(!is.na(x))), m = fmt(wmean(x, ctx$w), d), s = fmt(wsd(x, ctx$w), d), stringsAsFactors = FALSE) }
  for (v in vars) {
    its <- intersect(ctx$comps[[v]], names(ctx$dat)); L <- lab(v, ctx)
    if (length(its)) {
      if (isTRUE(ctx$opts$sort_items)) its <- its[order(-vapply(its, function(i) wmean(as.numeric(ctx$dat[[i]]), ctx$w), 1))]
      blk <- rbind(do.call(rbind, lapply(its, function(i) one(i, L, lab(i, ctx)))), one(v, L, T_("構面平均")))
    } else if (v %in% cats) {
      x <- ctx$dat[[v]]; w <- w_or_1(ctx$w, length(x)); lv <- var_levels(x, v, ctx$meta); ok <- !is.na(x)
      wn <- vapply(lv$value, function(z) sum(w[ok & as.character(x) == z], na.rm = TRUE), 0)
      blk <- data.frame(a = L, b = lv$label, n = as.character(vapply(lv$value, function(z) sum(ok & as.character(x) == z), 0)),
                        m = paste0(fmt(wn / sum(wn) * 100, 1), "%"), s = "", stringsAsFactors = FALSE)
      for (k in seq_len(nrow(blk))) merges[[length(merges) + 1]] <- list(i = r + k, j = 4:5)
    } else {
      blk <- one(v, L, L); merges[[length(merges) + 1]] <- list(i = r + 1, j = 1:2)
    }
    rows[[v]] <- blk; r <- r + nrow(blk); seps <- c(seps, r)
  }
  cont <- setdiff(vars, cats); hc <- length(intersect(vars, cats)) > 0
  list(apa_table(title, do.call(rbind, rows),
                 labels = c(T_("變項"), if (hc) T_("題目／類別") else T_("題目"), "<i>N</i>", "<i>M</i>", "<i>SD</i>"),
                 seps = seps, merge_v = 1, merges = merges, left = 2,
                 notes = c(T_("<i>N</i> 為各題的有效樣本數（未加權）。"), if (hc) T_("類別變項列出各類別的人數與有效百分比。"), weight_note(ctx)),
                 writeup = if (length(cont)) wu_desc(cont, ctx) else NULL))
}

# 敘述統計的寫法範例：各變項平均數與標準差；三個以上時指出最高、最低；量尺看得出範圍時描述高低程度
wu_desc <- function(vars, ctx) {
  lab <- wu_lab  # 段落中的長題目加引號
  if (!length(vars)) return("")
  d <- ctx$opts$d
  st <- t(vapply(vars, function(v) {
    x <- as.numeric(ctx$dat[[v]]); its <- ctx$comps[[v]]
    # 量尺範圍：有選項標籤時用有效選項（排除不知道、拒答等特殊碼），否則用觀察到的範圍
    scale_rng <- function(i) {
      vl <- ctx$meta$vlab[[i]]
      if (length(vl)) {
        ok <- !grepl("不知道|拒答|無意見|不適用|跳答|遺漏|未回答|[Dd]on.t know|[Rr]efus|[Mm]issing|N/?A", names(vl)) & as.numeric(vl) < 90
        if (sum(ok) >= 2) return(range(as.numeric(vl)[ok]))
      }
      range(as.numeric(ctx$dat[[i]]), na.rm = TRUE)
    }
    rng <- if (length(its)) range(unlist(lapply(its, scale_rng))) else scale_rng(v)
    c(m = wmean(x, ctx$w), s = wsd(x, ctx$w), lo = rng[1], hi = rng[2])
  }, numeric(4)))
  parts <- vapply(seq_along(vars), function(i) {
    lv <- wu_level(st[i, "m"], st[i, "lo"], st[i, "hi"])
    sprintf(T_("%s（%s）%s"), lab(vars[i], ctx), wu_msd(st[i, "m"], st[i, "s"], d),
            if (nzchar(lv)) sprintf(T_("屬%s程度"), lv) else "")
  }, "")
  s1 <- sprintf(T_("各變項的敘述統計如{TAB}所示。平均而言，%s"), wu_end(paste(parts, collapse = T_("；"))))
  same_scale <- length(unique(st[, "lo"])) == 1 && length(unique(st[, "hi"])) == 1
  s2 <- if (length(vars) >= 3 && same_scale) {
    hi <- which.max(st[, "m"]); lo <- which.min(st[, "m"])
    sprintf(T_("其中以%s的平均數最高，%s最低。"), lab(vars[hi], ctx), lab(vars[lo], ctx))
  } else ""
  wu_par(s1, s2)
}

# ======================================================================
# 量表分析：題項描述統計、鑑別度、信度、效度
# ======================================================================
# items = FALSE：只要鑑別度與信效度表（題項描述統計已列在「自變項與依變項之描述性統計」）
scale_tables <- function(ctx, which = names(ctx$comps), items = TRUE) {
  comps <- ctx$comps[which]
  comps <- comps[vapply(comps, length, 1L) >= 2]
  if (!length(comps)) return(list())
  if (!items) return(list(scale_quality_table(ctx, comps)))
  d <- ctx$opts$d

  # ---- 題項描述統計 ----
  rows <- list(); seps <- integer(); bold <- integer(); r <- 0
  for (cn in names(comps)) {
    items <- comps[[cn]]
    st <- data.frame(item = items,
                     m = vapply(items, function(i) wmean(as.numeric(ctx$dat[[i]]), ctx$w), 1),
                     s = vapply(items, function(i) wsd(as.numeric(ctx$dat[[i]]), ctx$w), 1),
                     stringsAsFactors = FALSE)
    if (isTRUE(ctx$opts$sort_items)) st <- st[order(-st$m), ]
    cx <- ctx$dat[[cn]]
    rows[[cn]] <- rbind(
      data.frame(a = lab(cn, ctx), b = vapply(st$item, lab, "", ctx = ctx), m = fmt(st$m, d), s = fmt(st$s, d)),
      data.frame(a = lab(cn, ctx), b = T_("構面平均"), m = fmt(wmean(cx, ctx$w), d), s = fmt(wsd(cx, ctx$w), d)))
    r <- r + nrow(st) + 1; seps <- c(seps, r); bold <- c(bold, r)
  }
  t_desc <- apa_table(T_("各構面題項描述性統計"), do.call(rbind, rows),
                      labels = c(T_("構面"), T_("題目"), "<i>M</i>", "<i>SD</i>"),
                      seps = seps, merge_v = 1, left = 2, notes = weight_note(ctx))

  list(t_desc, scale_quality_table(ctx, comps))
}

# ---- 鑑別度、信度、效度合併成一張表 ----
# o（ctx$opts$sv）：extract、rotate、nf_mode（one / parallel / eigen / fixed）、nf
scale_quality_table <- function(ctx, comps) {
  d <- ctx$opts$d; mg <- ctx$opts$marginal
  o <- ctx$opts$sv %||% list(extract = "pc", rotate = "varimax", nf_mode = "one", nf = 2)
  res <- lapply(names(comps), function(cn) {
    items <- comps[[cn]]
    m <- as.matrix(ctx$dat[, items, drop = FALSE]); m <- m[stats::complete.cases(m), , drop = FALSE]
    storage.mode(m) <- "double"
    tot <- rowSums(m)
    lo <- tot <= stats::quantile(tot, .27); hi <- tot >= stats::quantile(tot, .73)
    disc <- t(vapply(seq_along(items), function(k) {
      x <- m[, k]
      tt <- tryCatch(stats::t.test(x[hi], x[lo], var.equal = TRUE), error = function(e) NULL)
      c(cr = if (is.null(tt)) NA else unname(tt$statistic), crp = if (is.null(tt)) NA else tt$p.value,
        ritc = suppressWarnings(stats::cor(x, tot - x)),
        aid = if (length(items) > 2) cronbach_alpha(m[, -k, drop = FALSE]) else NA)
    }, numeric(4)))
    e1 <- efa_one(m)
    # 只有兩題時無法萃取多個因素
    ef <- efa_fit(m, if (length(items) < 3) utils::modifyList(o, list(nf_mode = "one")) else o)
    list(cn = cn, items = items, disc = disc, alpha = cronbach_alpha(m), e1 = e1, ef = ef)
  })
  K <- max(vapply(res, function(z) if (is.null(z$ef$error)) as.numeric(z$ef$nf) else 1, 1))
  rows <- list(); seps <- integer(); merges <- list(); bold <- integer(); r <- 0
  multi <- character(); errs <- character()
  for (z in res) {
    ef <- z$ef; p <- length(z$items)
    if (!is.null(ef$error)) { errs <- c(errs, sprintf(T_("%s的因素分析無法估計（%s）。"), lab(z$cn, ctx), ef$error)); ef <- NULL }
    L <- matrix("", p, K); h2 <- rep("", p)
    if (!is.null(ef)) {
      prim <- apply(abs(ef$L), 1, which.max)
      for (j in seq_len(ef$nf)) {
        v <- fmt(ef$L[, j], d, FALSE)
        if (ef$nf > 1) v[prim == j] <- paste0("<b>", v[prim == j], "</b>")
        L[, j] <- v
      }
      h2 <- fmt(ef$h2, d, FALSE)
    }
    blk <- data.frame(a = lab(z$cn, ctx), b = vapply(z$items, lab, "", ctx = ctx),
                      cr = paste0(fmt(z$disc[, "cr"], d), stars(z$disc[, "crp"], mg)),
                      ri = fmt(z$disc[, "ritc"], d, FALSE), ad = fmt(z$disc[, "aid"], d, FALSE),
                      L, h = h2, stringsAsFactors = FALSE)
    vtxt <- if (is.null(ef)) "" else if (ef$nf == 1) sprintf(T_("解釋變異量 = %s%%"), fmt(ef$pv, d))
            else if (ef$oblique) sprintf(T_("各因素解釋變異量 = %s%%"), paste(fmt(ef$pv, d), collapse = T_("%、")))
            else sprintf(T_("累積解釋變異量 = %s%%"), fmt(sum(ef$pv), d))
    om <- if (isTRUE(ctx$opts$omega)) mcdonald_omega(as.matrix(ctx$dat[, z$items, drop = FALSE])) else NULL
    summ <- paste(c(sprintf("Cronbach's α = %s", fmt(z$alpha, d, FALSE)),
                    if (!is.null(om)) sprintf("McDonald's ω = %s", if (is.na(om)) "—" else fmt(om, d, FALSE)),
                    sprintf("KMO = %s", fmt(z$e1$kmo, d, FALSE)),
                    if (is.finite(z$e1$bart)) sprintf(T_("Bartlett 球形檢定 χ²(%d) = %s, %s"), as.integer(p * (p - 1) / 2), fmt(z$e1$bart, d), wu_p(z$e1$bart_p)),
                    if (nzchar(vtxt)) vtxt), collapse = T_("；"))
    srow <- as.data.frame(as.list(c(lab(z$cn, ctx), T_("構面整體"), summ, rep("", ncol(blk) - 3))), stringsAsFactors = FALSE)
    names(srow) <- names(blk)
    rows[[z$cn]] <- rbind(blk, srow)
    r <- r + p + 1
    merges[[length(merges) + 1]] <- list(i = r, j = 3:ncol(blk))
    seps <- c(seps, r)
    if (identical(o$nf_mode, "one") && z$e1$n_eigen1 > 1)
      multi <- c(multi, sprintf(T_("%s有 %d 個特徵值大於 1"), lab(z$cn, ctx), z$e1$n_eigen1))
  }
  df <- do.call(rbind, rows)
  fac <- if (K == 1) T_("因素負荷量") else paste0(T_("因素"), zh_num(seq_len(K)))
  labels <- c(T_("構面"), T_("題目"), T_("決斷值"), T_("修正後題目與總分相關"), T_("刪除該題後的 α"), fac, T_("共同性"))
  top <- list(); hm <- list()
  if (K > 1) {
    top <- list(list(values = c(labels[1:5], T_("因素負荷量"), T_("共同性")), widths = c(1, 1, 1, 1, 1, K, 1)))
    hm <- lapply(c(1:5, 6 + K), function(j) list(i = 1:2, j = j))
  }
  rot_txt <- if (K > 1) sprintf(T_("；轉軸方法：%s"), T_(ROTATE_LAB[o$rotate %||% "varimax"])) else ""
  nf_txt <- switch(o$nf_mode %||% "one", one = T_("各構面分別萃取一個因素"), parallel = T_("各構面的因素個數依平行分析決定"),
                   eigen = T_("各構面的因素個數依特徵值大於 1 決定"), fixed = sprintf(T_("各構面萃取 %s 個因素（題數不足時減少）"), o$nf %||% 2))
  notes <- c(T_("決斷值為總分前 27% 高分組與後 27% 低分組在各題的獨立樣本 <i>t</i> 值；一般以決斷值 ≥ 3.000、修正後題目與總分相關 ≥ .30 作為保留題目的參考標準。"),
             sprintf(T_("效度採探索性因素分析，萃取方法：%s%s；%s。"), T_(EXTRACT_LAB[o$extract %||% "pc"]), rot_txt, nf_txt),
             if (K > 1) paste0(T_("粗體為各題目負荷量最高的因素。"),
                               if ((o$rotate %||% "varimax") %in% OBLIQUE) T_("斜交轉軸下呈現樣式矩陣（pattern matrix），因素間有相關，故不加總解釋變異量。") else ""),
             T_("Bartlett 球形檢定達顯著（<i>p</i> < .05）表示題目之間的相關足以進行因素分析。"),
             if (length(multi)) sprintf(T_("%s，可能不只一個因素，可改用平行分析或特徵值大於 1 檢視。"), paste(multi, collapse = T_("；"))),
             errs,
             if (isTRUE(ctx$opts$omega)) T_("McDonald's ω 依單因素模型（最大概似法）的負荷量計算，ω = (Σλ)² / [(Σλ)² + Σθ]（McDonald, 1999），不要求各題負荷量相等；一般建議 ≥ .70。只有兩題時無法估計（以「—」表示）。"),
             if (!is.null(ctx$w)) T_("鑑別度、信度與因素分析未加權。"),
             star_note(mg))
  apa_table(T_("量表鑑別度與信效度分析"), df, labels = labels, top = top, hmerges = hm,
            seps = seps, merge_v = 1, merges = merges, left = 2, notes = notes, writeup = wu_scale(res, ctx))
}

# 量表信效度的寫法範例
wu_scale <- function(res, ctx) {
  lab <- wu_lab  # 段落中的長題目加引號
  d <- ctx$opts$d
  cr <- unlist(lapply(res, function(z) z$disc[, "cr"])); crp <- unlist(lapply(res, function(z) z$disc[, "crp"]))
  ri <- unlist(lapply(res, function(z) z$disc[, "ritc"]))
  itl <- unlist(lapply(res, function(z) vapply(z$items, lab, "", ctx = ctx)))
  al <- vapply(res, function(z) z$alpha, 0)
  om <- if (isTRUE(ctx$opts$omega)) vapply(res, function(z) mcdonald_omega(as.matrix(ctx$dat[, z$items, drop = FALSE])), 0) else NULL
  lo_cr <- itl[!((cr >= 3 & crp < .05) %in% TRUE)]; lo_ri <- itl[(ri < .30) %in% TRUE]
  s1 <- sprintf(T_("量表的鑑別度與信效度分析如{TAB}所示。在項目分析方面，各題決斷值%s%s；修正後題目與總分相關%s%s。"),
                wu_range(cr, 2, TRUE), if (length(lo_cr)) sprintf(T_("，其中%s未達 3.000 或未達顯著"), wu_some(lo_cr)) else T_("，皆達顯著"),
                wu_range(ri, d), if (length(lo_ri)) sprintf(T_("，其中%s低於 .30，可考慮刪除"), wu_some(lo_ri)) else T_("，皆高於 .30"))
  good <- all(al >= .70, na.rm = TRUE)
  s2 <- sprintf(T_("在信度方面，各構面的 Cronbach's α %s%s，%s。"), wu_range(al, d),
                if (!is.null(om) && any(is.finite(om))) sprintf(T_("，McDonald's ω %s"), wu_range(om, d)) else "",
                if (good) T_("皆高於 .70，顯示具有良好的內部一致性") else T_("部分構面低於 .70，內部一致性稍嫌不足"))
  ef_ok <- Filter(function(z) is.null(z$ef$error), res)
  s3 <- if (length(ef_ok)) {
    kmo <- vapply(ef_ok, function(z) z$e1$kmo, 0)
    L <- unlist(lapply(ef_ok, function(z) apply(abs(z$ef$L), 1, max)))
    pv <- vapply(ef_ok, function(z) sum(z$ef$pv), 0)
    bart_ok <- all(vapply(ef_ok, function(z) isTRUE(z$e1$bart_p < .05), TRUE))
    sprintf(T_("在效度方面，各構面的 KMO 值%s，%s；各題的因素負荷量%s，累積解釋變異量%s%%。"),
            wu_range(kmo, d), if (bart_ok) T_("Bartlett 球形檢定皆達顯著，適合進行因素分析") else T_("部分構面的 Bartlett 球形檢定未達顯著，因素分析結果宜審慎解讀"),
            wu_range(L, d), wu_range(pv, 2, TRUE))
  } else ""
  wu_par(s1, s2, s3)
}

# ======================================================================
# 獨立樣本 t 檢定（可多個分組變項並排）
# ======================================================================
ttest_table <- function(dvs, groups, pairs, ctx) {
  if (!length(dvs) || !length(groups)) return(list())
  d <- ctx$opts$d; welch_used <- FALSE
  cols <- list(a = vapply(dvs, lab, "", ctx = ctx))
  top1 <- list(values = T_("變項"), widths = 1); top2 <- list(values = T_("變項"), widths = 1)
  labels <- T_("變項")
  wu_stats <- list(); wu_txt <- character()
  for (g in groups) {
    gx <- as.character(ctx$dat[[g]])
    ab <- pairs[[g]]
    lv <- var_levels(ctx$dat[[g]], g, ctx$meta)
    if (is.null(ab) || length(ab) < 2) ab <- lv$value[1:2]
    if (any(is.na(ab))) next
    labA <- level_label(ab[1], g, ctx$dat[[g]], ctx$meta); labB <- level_label(ab[2], g, ctx$dat[[g]], ctx$meta)
    res <- lapply(dvs, function(v) {
      y <- as.numeric(ctx$dat[[v]])
      ok <- !is.na(y) & gx %in% ab & (if (is.null(ctx$w)) TRUE else !is.na(ctx$w))
      ya <- y[ok & gx == ab[1]]; yb <- y[ok & gx == ab[2]]
      wa <- if (is.null(ctx$w)) NULL else ctx$w[ok & gx == ab[1]]
      wb <- if (is.null(ctx$w)) NULL else ctx$w[ok & gx == ab[2]]
      tval <- NA; p <- NA; flag <- ""; dfv <- NA
      if (length(ya) > 1 && length(yb) > 1) {
        if (is.null(ctx$w)) {
          dd <- data.frame(y = c(ya, yb), g = factor(rep(1:2, c(length(ya), length(yb)))))
          med <- stats::ave(dd$y, dd$g, FUN = mean)  # Levene 檢定以組平均數為中心（同 SPSS）
          lev_p <- tryCatch(stats::anova(stats::lm(abs(dd$y - med) ~ dd$g))$`Pr(>F)`[1], error = function(e) 1)
          eq <- !(isTRUE(lev_p < .05))
          tt <- stats::t.test(ya, yb, var.equal = eq)
          tval <- unname(tt$statistic); p <- tt$p.value; dfv <- unname(tt$parameter)
          if (!eq) { flag <- "a"; welch_used <<- TRUE }
        } else {
          dd <- data.frame(y = y[ok], g = factor(gx[ok], levels = ab), .w = ctx$w[ok])
          tt <- survey::svyttest(y ~ g, design_of(dd))
          tval <- -unname(tt$statistic); p <- tt$p.value; dfv <- unname(tt$parameter)
        }
      }
      ma <- wmean(ya, wa); sa <- wsd(ya, wa); mb <- wmean(yb, wb); sb <- wsd(yb, wb)
      na <- length(ya); nb <- length(yb)
      cd <- (ma - mb) / sqrt(((na - 1) * sa^2 + (nb - 1) * sb^2) / max(1, na + nb - 2))
      wu_stats[[length(wu_stats) + 1]] <<- list(v = v, ma = ma, sa = sa, mb = mb, sb = sb, t = tval, df = dfv, p = p, d = cd)
      c(fmt(ma, d), fmt(sa, d), fmt(mb, d), fmt(sb, d),
        paste0(fmt(tval, d), stars(p, ctx$opts$marginal), flag))
    })
    wu_txt <- c(wu_txt, wu_ttest(wu_stats, lab(g, ctx), labA, labB, ctx)); wu_stats <- list()
    m <- do.call(rbind, res)
    for (k in 1:5) cols[[paste0(g, k)]] <- m[, k]
    top1$values <- c(top1$values, lab(g, ctx)); top1$widths <- c(top1$widths, 5)
    top2$values <- c(top2$values, labA, labB, "<i>t</i>"); top2$widths <- c(top2$widths, 2, 2, 1)
    labels <- c(labels, "<i>M</i>", "<i>SD</i>", "<i>M</i>", "<i>SD</i>", "<i>t</i>")
  }
  if (length(labels) == 1) return(list())
  df <- as.data.frame(cols, stringsAsFactors = FALSE)
  notes <- c(weight_note(ctx), star_note(ctx$opts$marginal))
  if (welch_used) notes <- c(notes, T_("a 表示兩組變異數不同質（Levene 檢定 <i>p</i> < .05），採 Welch 校正後的 <i>t</i> 值。"))
  list(apa_table(T_("各變項在不同背景變項的差異分析（獨立樣本 <i>t</i> 檢定）"), df,
                 labels = labels, top = list(top1, top2), notes = notes,
                 writeup = if (length(wu_txt)) c(paste0(T_("各變項在不同背景變項的差異分析如{TAB}所示。"), wu_txt[1]), wu_txt[-1])))
}

# t 檢定的寫法範例（一個分組變項一段）
wu_t_stat <- function(t, df, p, dd = NULL) {
  dft <- if (is.na(df)) "" else if (abs(df - round(df)) < 1e-6) sprintf("%d", as.integer(round(df))) else fmt(df, 2)
  paste0(sprintf("<i>t</i>(%s) = %s, %s", dft, fmt(abs(t), 2), wu_p(p)), if (!is.null(dd) && is.finite(dd)) sprintf(", <i>d</i> = %s", fmt(abs(dd), 2)) else "")
}
wu_ttest <- function(st, glab, labA, labB, ctx) {
  lab <- wu_lab  # 段落中的長題目加引號
  d <- ctx$opts$d
  sig <- Filter(function(s) wu_sig(s$p), st); ns <- Filter(function(s) !wu_sig(s$p) && !is.na(s$p), st)
  s1 <- vapply(sig, function(s) {
    hi <- s$ma > s$mb
    sprintf(T_("%s在%s上有顯著差異，%s（%s）顯著%s%s（%s），%s。"), lab(s$v, ctx), glab,
            if (hi) labA else labB, if (hi) wu_msd(s$ma, s$sa, d) else wu_msd(s$mb, s$sb, d), if (wu_en()) "higher" else "高於",
            if (hi) labB else labA, if (hi) wu_msd(s$mb, s$sb, d) else wu_msd(s$ma, s$sa, d), wu_t_stat(s$t, s$df, s$p, s$d))
  }, "")
  s2 <- if (length(ns)) sprintf(if (length(sig)) T_("其餘變項（%s）在%s上皆未達顯著差異。") else T_("%s在%s上皆未達顯著差異。"),
                                wu_some(vapply(ns, function(s) lab(s$v, ctx), "")), glab) else ""
  wu_par(paste(s1, collapse = ""), s2)
}

# ======================================================================
# 成對樣本 t 檢定
# ======================================================================
paired_table <- function(pre, post, ctx) {
  k <- min(length(pre), length(post))
  if (!k) return(list())
  d <- ctx$opts$d; wst <- list()
  df <- do.call(rbind, lapply(seq_len(k), function(i) {
    a <- as.numeric(ctx$dat[[pre[i]]]); b <- as.numeric(ctx$dat[[post[i]]])
    ok <- !is.na(a) & !is.na(b) & (if (is.null(ctx$w)) TRUE else !is.na(ctx$w))
    a <- a[ok]; b <- b[ok]; w <- if (is.null(ctx$w)) NULL else ctx$w[ok]
    df_ <- b - a
    if (is.null(w)) {
      tt <- tryCatch(stats::t.test(b, a, paired = TRUE), error = function(e) NULL)
      tval <- if (is.null(tt)) NA else unname(tt$statistic); p <- if (is.null(tt)) NA else tt$p.value
    } else {
      s <- survey::svymean(~df_, design_of(data.frame(df_ = df_, .w = w)))
      tval <- unname(coef(s) / survey::SE(s)); p <- 2 * stats::pt(-abs(tval), length(df_) - 1)
    }
    wst[[i]] <<- list(a = pre[i], b = post[i], ma = wmean(a, w), sa = wsd(a, w), mb = wmean(b, w), sb = wsd(b, w),
                      t = tval, df = length(df_) - 1, p = p, d = wmean(df_, w) / wsd(df_, w))
    data.frame(a = lab(pre[i], ctx),
               m1 = fmt(wmean(a, w), d), s1 = fmt(wsd(a, w), d),
               m2 = fmt(wmean(b, w), d), s2 = fmt(wsd(b, w), d),
               md = fmt(wmean(df_, w), d), sd = fmt(wsd(df_, w), d),
               t = paste0(fmt(tval, d), stars(p, ctx$opts$marginal)))
  }))
  top <- list(list(values = c(T_("變項"), T_("前測"), T_("後測"), T_("後測－前測"), T_("成對樣本 <i>t</i> 檢定")), widths = c(1, 2, 2, 2, 1)))
  list(apa_table(T_("前後測差異分析（成對樣本 <i>t</i> 檢定）"), df,
                 labels = c(T_("變項"), "<i>M</i>", "<i>SD</i>", "<i>M</i>", "<i>SD</i>", "<i>M</i>", "<i>SD</i>", T_("成對樣本 <i>t</i> 檢定")),
                 top = top, notes = c(weight_note(ctx), star_note(ctx$opts$marginal)),
                 writeup = wu_paired(wst, ctx)))
}

wu_paired <- function(st, ctx) {
  lab <- wu_lab  # 段落中的長題目加引號
  d <- ctx$opts$d
  sig <- Filter(function(s) wu_sig(s$p), st); ns <- Filter(function(s) !wu_sig(s$p) && !is.na(s$p), st)
  s1 <- vapply(sig, function(s) sprintf(T_("%s（%s）顯著%s%s（%s），%s。"), lab(s$b, ctx), wu_msd(s$mb, s$sb, d),
                                       if (s$mb > s$ma) (if (wu_en()) "higher" else "高於") else (if (wu_en()) "lower" else "低於"), lab(s$a, ctx), wu_msd(s$ma, s$sa, d), wu_t_stat(s$t, s$df, s$p, s$d)), "")
  s2 <- if (length(ns)) sprintf(if (length(sig)) T_("其餘變項（%s）的前後測差異皆未達顯著。") else T_("%s的前後測差異皆未達顯著。"),
                                wu_some(vapply(ns, function(s) lab(s$a, ctx), ""))) else ""
  wu_par(T_("成對樣本 <i>t</i> 檢定結果如{TAB}所示。"), paste(s1, collapse = ""), s2)
}

# ======================================================================
# 單因子變異數分析（含 Scheffé 事後比較）
# ======================================================================
anova_table <- function(dvs, g, ctx, ao = list()) {
  if (!length(dvs) || !length(g)) return(list())
  g <- g[1]; d <- ctx$opts$d
  post_m <- if (identical(ao$aov_post, "tukey")) "tukey" else "scheffe"; welch_on <- isTRUE(ao$aov_welch)
  m_name <- c(scheffe = "Scheffé", tukey = "Tukey HSD", gh = "Games–Howell")
  used_m <- character(); welch_used <- FALSE
  gx <- as.character(ctx$dat[[g]])
  lv <- var_levels(ctx$dat[[g]], g, ctx$meta)
  if (nrow(lv) < 2) return(list())
  glabs <- sprintf("(%d) %s", seq_len(nrow(lv)), lv$label)
  rows <- list(); merges <- list(); seps <- integer(); r <- 0; wst <- list()
  for (v in dvs) {
    y <- as.numeric(ctx$dat[[v]])
    ok <- !is.na(y) & !is.na(gx) & (if (is.null(ctx$w)) TRUE else !is.na(ctx$w))
    yy <- y[ok]; gg <- factor(gx[ok], levels = lv$value); ww <- if (is.null(ctx$w)) NULL else ctx$w[ok]
    st <- lapply(lv$value, function(val) {
      s <- gg == val
      c(n = sum(s), m = wmean(yy[s], if (is.null(ww)) NULL else ww[s]), sd = wsd(yy[s], if (is.null(ww)) NULL else ww[s]))
    })
    st <- do.call(rbind, st)
    Fv <- NA; p <- NA; post <- ""; df1 <- NA; df2 <- NA; eta <- NA; post_lab <- character(); flag <- ""; meth <- post_m
    if (is.null(ww)) {
      fit <- stats::aov(yy ~ gg); tab <- summary(fit)[[1]]
      Fv <- tab$`F value`[1]; p <- tab$`Pr(>F)`[1]
      df1 <- tab$Df[1]; df2 <- tab$Df[2]; eta <- tab$`Sum Sq`[1] / sum(tab$`Sum Sq`)
      # Levene 檢定（以組平均數為中心，同 SPSS）；不同質時改用 Welch F 與 Games–Howell
      gk <- droplevels(gg); med <- stats::ave(yy, gk, FUN = mean)
      lev_p <- if (nlevels(gk) > 1 && all(table(gk) > 1)) tryCatch(stats::anova(stats::lm(abs(yy - med) ~ gk))$`Pr(>F)`[1], error = function(e) 1) else 1
      if (welch_on && isTRUE(lev_p < .05)) {
        wt <- tryCatch(stats::oneway.test(yy ~ gk, var.equal = FALSE), error = function(e) NULL)
        if (!is.null(wt)) { Fv <- unname(wt$statistic); p <- wt$p.value; df1 <- unname(wt$parameter[1]); df2 <- unname(wt$parameter[2])
          flag <- "a"; welch_used <- TRUE; meth <- "gh" }
      }
      if (isTRUE(p < .05)) {
        mse <- tab$`Mean Sq`[2]; dfe <- tab$Df[2]; k <- nrow(lv); kk <- sum(st[, "n"] > 0)
        res <- character(); used_m <- union(used_m, meth)
        for (i in 1:(k - 1)) for (j in (i + 1):k) {
          if (st[i, "n"] < 2 || st[j, "n"] < 2) next
          ni <- st[i, "n"]; nj <- st[j, "n"]; dm <- st[i, "m"] - st[j, "m"]
          pp <- switch(meth,
            scheffe = stats::pf(dm^2 / (mse * (1 / ni + 1 / nj)) / (kk - 1), kk - 1, dfe, lower.tail = FALSE),
            tukey = stats::ptukey(abs(dm) / sqrt(mse / 2 * (1 / ni + 1 / nj)), kk, dfe, lower.tail = FALSE),
            gh = { a <- st[i, "sd"]^2 / ni; b <- st[j, "sd"]^2 / nj
                   dfw <- (a + b)^2 / (a^2 / (ni - 1) + b^2 / (nj - 1))
                   stats::ptukey(abs(dm) / sqrt(a + b) * sqrt(2), kk, dfw, lower.tail = FALSE) })
          if (isTRUE(pp < .05)) {
            hi <- if (st[i, "m"] > st[j, "m"]) i else j; lo <- if (hi == i) j else i
            res <- c(res, sprintf("%d > %d", hi, lo))
            post_lab <- c(post_lab, sprintf(T_("%s（<i>M</i> = %s）高於%s（<i>M</i> = %s）"), lv$label[hi], fmt(st[hi, "m"], d), lv$label[lo], fmt(st[lo, "m"], d)))
          }
        }
        post <- paste(res, collapse = T_("；"))
      }
    } else {
      dd <- data.frame(y = yy, g = gg, .w = ww)
      fit <- survey::svyglm(y ~ g, design_of(dd))
      rt <- survey::regTermTest(fit, ~g)
      Fv <- unname(rt$Ftest); p <- unname(rt$p); df1 <- unname(rt$df); df2 <- unname(rt$ddf)
    }
    wst[[v]] <- list(v = v, F = Fv, p = p, df1 = df1, df2 = df2, eta = eta, post = post_lab, method = m_name[[meth]], welch = flag == "a")
    blk <- data.frame(a = lab(v, ctx), b = glabs, n = as.character(st[, "n"]),
                      m = fmt(st[, "m"], d), s = fmt(st[, "sd"], d),
                      f = paste0(fmt(Fv, d), stars(p, ctx$opts$marginal), flag), post = post)
    i <- (r + 1):(r + nrow(blk))
    merges[[length(merges) + 1]] <- list(i = i, j = 6)
    merges[[length(merges) + 1]] <- list(i = i, j = 7)
    rows[[v]] <- blk; r <- r + nrow(blk); seps <- c(seps, r)
  }
  notes <- c(weight_note(ctx), star_note(ctx$opts$marginal))
  if (welch_used) notes <- c(notes, T_("a 表示各組變異數不同質（Levene 檢定 <i>p</i> < .05），採 Welch 校正後的 <i>F</i> 值，事後比較採 Games–Howell 法。"))
  any_hom <- any(vapply(wst, function(s) !s$welch, NA))
  notes <- c(notes, if (!is.null(ctx$w)) T_("加權分析的 <i>F</i> 值為 Wald 檢定結果，未進行事後比較。")
                    else if (!any_hom) T_("事後比較只在 <i>F</i> 值達顯著時進行；數字為組別編號。")
                    else sprintf(T_("事後比較採 %s 法，只在 <i>F</i> 值達顯著時進行；數字為組別編號。"), m_name[[post_m]]))
  list(apa_table(sprintf(T_("各變項在%s的差異分析（單因子變異數分析）"), lab(g, ctx)), do.call(rbind, rows),
                 labels = c(T_("變項"), T_("組別"), "<i>n</i>", "<i>M</i>", "<i>SD</i>", "<i>F</i>", T_("事後比較")),
                 seps = seps, merge_v = 1, merges = merges, left = 2, notes = notes,
                 writeup = wu_anova(wst, lab(g, ctx), ctx)))
}

wu_F <- function(F, df1, df2, p) {
  f2 <- if (is.na(df2)) "" else if (abs(df2 - round(df2)) < 1e-6) sprintf("%d", as.integer(round(df2))) else fmt(df2, 2)
  f1 <- if (is.na(df1)) "" else if (abs(df1 - round(df1)) < 1e-6) sprintf("%d", as.integer(round(df1))) else fmt(df1, 2)
  sprintf("<i>F</i>(%s, %s) = %s, %s", f1, f2, fmt(F, 2), wu_p(p))
}
wu_anova <- function(st, glab, ctx) {
  lab <- wu_lab  # 段落中的長題目加引號
  sig <- Filter(function(s) wu_sig(s$p), st); ns <- Filter(function(s) !wu_sig(s$p) && !is.na(s$p), st)
  s1 <- vapply(sig, function(s) {
    paste0(if (isTRUE(s$welch)) sprintf(T_("由於各組變異數不同質（Levene 檢定 <i>p</i> < .05），%s採 Welch 校正。"), lab(s$v, ctx)) else "",
           sprintf(T_("不同%s在%s上有顯著差異，%s%s。"), glab, lab(s$v, ctx),
                   if (isTRUE(s$welch)) sub("<i>F</i>", T_("Welch's <i>F</i>"), wu_F(s$F, s$df1, s$df2, s$p), fixed = TRUE) else wu_F(s$F, s$df1, s$df2, s$p),
                   if (is.finite(s$eta)) sprintf(", η² = %s", fmt(s$eta, 3, FALSE)) else ""),
           if (length(s$post)) sprintf(T_("%s 事後比較顯示，%s。"), s$method %||% "Scheffé", paste(s$post, collapse = T_("；")))
           else if (is.finite(s$eta)) sprintf(T_("%s 事後比較未發現任兩組之間有顯著差異。"), s$method %||% "Scheffé") else "")
  }, "")
  s2 <- if (length(ns)) sprintf(if (length(sig)) T_("其餘變項（%s）在不同%s之間皆未達顯著差異。") else T_("%s在不同%s之間皆未達顯著差異。"),
                                wu_some(vapply(ns, function(s) lab(s$v, ctx), "")), glab) else ""
  wu_par(sprintf(T_("單因子變異數分析結果如{TAB}所示。")), paste(s1, collapse = ""), s2)
}

# ======================================================================
# 卡方檢定（交叉表）
# ======================================================================
chisq_table <- function(rvars, cvar, ctx, o = list()) {
  if (!length(rvars) || !length(cvar)) return(list())
  cvar <- cvar[1]; d <- ctx$opts$d
  pdir <- o$chi_pct %||% "col"; show_res <- isTRUE(o$chi_resid); any_res <- FALSE
  cx <- as.character(ctx$dat[[cvar]])
  clv <- var_levels(ctx$dat[[cvar]], cvar, ctx$meta)
  rows <- list(); merges <- list(); seps <- integer(); r <- 0; low_exp <- character(); wst <- list()
  nc <- nrow(clv)
  for (v in rvars) {
    rx <- as.character(ctx$dat[[v]])
    rlv <- var_levels(ctx$dat[[v]], v, ctx$meta)
    ok <- !is.na(rx) & !is.na(cx) & (if (is.null(ctx$w)) TRUE else !is.na(ctx$w))
    w <- if (is.null(ctx$w)) rep(1, sum(ok)) else ctx$w[ok]
    rf <- factor(rx[ok], levels = rlv$value); cf <- factor(cx[ok], levels = clv$value)
    tab <- table(rf, cf)
    wtab <- stats::xtabs(w ~ rf + cf)
    pct <- switch(pdir, row = sweep(wtab, 1, rowSums(wtab), "/") * 100,
                  total = wtab / sum(wtab) * 100, sweep(wtab, 2, colSums(wtab), "/") * 100)
    rp <- if (pdir == "row") rep(100, nrow(wtab)) else rowSums(wtab) / sum(wtab) * 100
    # 調整後標準化殘差（加權時以加權比例乘上未加權樣本數計算）
    et <- wtab / sum(wtab) * sum(tab)
    ex_ <- outer(rowSums(et), colSums(et)) / sum(et)
    adj <- (et - ex_) / sqrt(ex_ * outer(1 - rowSums(et) / sum(et), 1 - colSums(et) / sum(et)))
    if (is.null(ctx$w)) {
      cs <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))
      chi <- unname(cs$statistic); p <- cs$p.value
      if (mean(cs$expected < 5) > .2) low_exp <- c(low_exp, lab(v, ctx))
    } else {
      dd <- data.frame(rf = rf, cf = cf, .w = w)
      cs <- survey::svychisq(~rf + cf, design_of(dd), statistic = "Chisq")
      chi <- unname(cs$statistic); p <- cs$p.value
    }
    V <- sqrt(chi / (sum(tab) * (min(dim(tab)) - 1)))
    # 寫法範例：顯著時指出調整後殘差顯著偏多的細格
    hi_cells <- character()
    if (isTRUE(p < .05)) for (i in seq_len(nrow(adj))) for (j in seq_len(ncol(adj)))
      if (is.finite(adj[i, j]) && adj[i, j] > 1.96) hi_cells <- c(hi_cells, sprintf(T_("%s中%s的比例（%s%%）"), clv$label[j], rlv$label[i], fmt(sweep(wtab, 2, colSums(wtab), "/")[i, j] * 100, 1)))
    wst[[v]] <- list(v = v, chi = chi, df = (nrow(tab) - 1) * (ncol(tab) - 1), n = sum(tab), p = p, V = V, hi = hi_cells)
    cells <- matrix(sprintf("%d (%s)", tab, fmt(pct, 1)), nrow = nrow(tab))
    if (show_res) {
      mk <- ifelse(!is.finite(adj), "", ifelse(adj > 1.96, "<b>+</b>", ifelse(adj < -1.96, "<b>−</b>", "")))
      if (p < .05) { cells <- matrix(paste0(cells, mk), nrow = nrow(tab)); any_res <- any_res || any(nzchar(mk)) }
      cells <- matrix(paste0(cells, " [", fmt(adj, 2), "]"), nrow = nrow(tab))
    }
    blk <- data.frame(a = lab(v, ctx), b = rlv$label, cells,
                      tot = sprintf("%d (%s)", rowSums(tab), fmt(rp, 1)),
                      chi = paste0(fmt(chi, d), stars(p, ctx$opts$marginal)), V = fmt(V, d, FALSE),
                      stringsAsFactors = FALSE)
    i <- (r + 1):(r + nrow(blk))
    merges[[length(merges) + 1]] <- list(i = i, j = nc + 4)
    merges[[length(merges) + 1]] <- list(i = i, j = nc + 5)
    rows[[v]] <- blk; r <- r + nrow(blk); seps <- c(seps, r)
  }
  df <- do.call(rbind, rows)
  top <- list(list(values = c(T_("變項"), T_("類別"), lab(cvar, ctx), T_("總計"), "χ²", "Cramér's <i>V</i>"),
                   widths = c(1, 1, nc, 1, 1, 1)))
  notes <- c(sprintf(T_("表中數值為人數（%s）%s。"), c(col = T_("直欄百分比"), row = T_("橫列百分比"), total = T_("總百分比"))[[pdir]],
                     if (show_res) T_("，中括號內為調整後標準化殘差") else ""),
             if (show_res) T_("整體卡方檢定達顯著時，調整後殘差大於 1.96 標示「+」（該細格人數顯著多於期望），小於 −1.96 標示「−」（顯著少於期望）。"),
             weight_note(ctx), star_note(ctx$opts$marginal))
  if (!is.null(ctx$w)) notes <- c(notes, T_("人數未加權，百分比為加權後結果；χ² 為 Rao-Scott 校正值。"))
  if (length(low_exp)) notes <- c(notes, sprintf(T_("%s有超過 20%% 的細格期望次數小於 5，卡方檢定結果宜審慎解讀。"), paste(low_exp, collapse = T_("、"))))
  list(apa_table(sprintf(T_("各變項與%s的交叉分析（卡方檢定）"), lab(cvar, ctx)), df,
                 labels = c(T_("變項"), T_("類別"), clv$label, T_("總計"), "χ²", "Cramér's <i>V</i>"),
                 top = top, seps = seps, merge_v = 1, merges = merges, left = 2, notes = notes,
                 writeup = wu_chisq(wst, lab(cvar, ctx), ctx)))
}

wu_chisq <- function(st, clab, ctx) {
  lab <- wu_lab  # 段落中的長題目加引號
  sig <- Filter(function(s) wu_sig(s$p), st); ns <- Filter(function(s) !wu_sig(s$p) && !is.na(s$p), st)
  s1 <- vapply(sig, function(s) paste0(
    sprintf(T_("%s與%s有顯著關聯，χ²(%d, <i>N</i> = %d) = %s, %s, Cramér's <i>V</i> = %s。"), lab(s$v, ctx), clab, as.integer(s$df), as.integer(s$n),
            fmt(s$chi, 2), wu_p(s$p), fmt(s$V, 2, FALSE)),
    if (length(s$hi)) sprintf(T_("由調整後標準化殘差來看，%s顯著高於期望。"), wu_some(s$hi, 4)) else ""), "")
  s2 <- if (length(ns)) sprintf(if (length(sig)) T_("其餘變項（%s）皆與%s無顯著關聯。") else T_("%s皆與%s無顯著關聯。"),
                                wu_some(vapply(ns, function(s) lab(s$v, ctx), "")), clab) else ""
  wu_par(T_("卡方檢定結果如{TAB}所示。"), paste(s1, collapse = ""), s2)
}

# ======================================================================
# 相關分析
# ======================================================================
# missing = "pairwise"（成對排除，SPSS 預設）：每個相關係數使用該兩變項皆有效的樣本，
#           平均數、標準差使用各變項自己的有效樣本；"listwise"：所有變項都有效的樣本
cor_table <- function(vars, ctx, missing = "pairwise") {
  if (length(vars) < 2) return(list())
  d <- ctx$opts$d
  m <- sapply(vars, function(v) as.numeric(ctx$dat[[v]]))
  w <- w_or_1(ctx$w, nrow(m))
  wnull <- is.null(ctx$w)
  k <- length(vars)
  if (missing == "listwise") {
    ok <- stats::complete.cases(m) & !is.na(w)
    m <- m[ok, , drop = FALSE]; w <- w[ok]; n <- nrow(m)
    R <- stats::cov.wt(m, wt = w / sum(w), cor = TRUE)$cor
    N <- matrix(n, k, k)
    M <- apply(m, 2, wmean, w = if (wnull) NULL else w); SD <- apply(m, 2, wsd, w = if (wnull) NULL else w)
  } else {
    R <- diag(k); N <- matrix(0, k, k)
    for (i in 1:k) for (j in 1:k) if (i > j) {
      ok <- !is.na(m[, i]) & !is.na(m[, j]) & !is.na(w)
      N[i, j] <- N[j, i] <- sum(ok)
      R[i, j] <- R[j, i] <- if (sum(ok) > 2) stats::cov.wt(m[ok, c(i, j)], wt = w[ok] / sum(w[ok]), cor = TRUE)$cor[1, 2] else NA
    }
    M <- vapply(1:k, function(i) { ok <- !is.na(m[, i]) & !is.na(w); wmean(m[ok, i], w = if (wnull) NULL else w[ok]) }, 0)
    SD <- vapply(1:k, function(i) { ok <- !is.na(m[, i]) & !is.na(w); wsd(m[ok, i], w = if (wnull) NULL else w[ok]) }, 0)
  }
  tv <- R * sqrt((N - 2) / pmax(1 - R^2, 1e-12)); P <- 2 * stats::pt(-abs(tv), pmax(N - 2, 1))
  cells <- matrix("", k, k)
  for (i in 1:k) for (j in 1:k) {
    if (i == j) cells[i, j] <- "—"
    if (i > j) cells[i, j] <- paste0(fmt(R[i, j], d, FALSE), stars(P[i, j], ctx$opts$marginal))
  }
  df <- data.frame(a = sprintf("%d. %s", 1:k, vapply(vars, lab, "", ctx = ctx)),
                   M = fmt(M, d), SD = fmt(SD, d), cells, stringsAsFactors = FALSE)
  nr <- range(N[lower.tri(N)])
  n_note <- if (missing == "listwise") sprintf(T_("<i>N</i> = %d（完全排除法：所有變項皆有效的樣本）。"), nr[1])
            else if (nr[1] == nr[2]) sprintf(T_("<i>N</i> = %d（成對排除法）。"), nr[1])
            else sprintf(T_("<i>N</i> = %d–%d（成對排除法：各相關係數使用該兩變項皆有效的樣本）。"), nr[1], nr[2])
  notes <- c(n_note, weight_note(ctx), star_note(ctx$opts$marginal))
  list(apa_table(T_("各變項之平均數、標準差與相關係數"), df,
                 labels = c(T_("變項"), "<i>M</i>", "<i>SD</i>", as.character(1:k)), notes = notes,
                 writeup = wu_cor(vars, R, P, ctx)))
}

wu_cor <- function(vars, R, P, ctx) {
  lab <- wu_lab  # 段落中的長題目加引號
  d <- ctx$opts$d; k <- length(vars)
  pr <- which(lower.tri(R), arr.ind = TRUE)
  sig <- pr[P[pr] < .05 & !is.na(P[pr]), , drop = FALSE]
  sig <- sig[order(-abs(R[sig])), , drop = FALSE]
  desc <- function(i) sprintf(T_("%s與%s呈顯著%s%s（<i>r</i> = %s, %s）"), lab(vars[sig[i, 1]], ctx), lab(vars[sig[i, 2]], ctx),
                              wu_r_size(R[sig[i, , drop = FALSE]]), if (R[sig[i, , drop = FALSE]] > 0) T_("正相關") else T_("負相關"),
                              fmt(R[sig[i, , drop = FALSE]], d, FALSE), wu_p(P[sig[i, , drop = FALSE]]))
  nsig <- nrow(pr) - nrow(sig)
  s1 <- if (nrow(sig)) sprintf(T_("相關分析結果如{TAB}所示。%s"), wu_end(paste(vapply(seq_len(min(8, nrow(sig))), desc, ""), collapse = T_("；"))))
        else T_("相關分析結果如{TAB}所示，各變項之間皆無顯著相關。")
  s2 <- if (nrow(sig) > 8) sprintf(T_("另有 %d 組相關亦達顯著。"), nrow(sig) - 8) else ""
  s3 <- if (nrow(sig) && nsig > 0) sprintf(T_("其餘 %d 組相關未達顯著。"), nsig) else ""
  wu_par(s1, s2, s3)
}

# ======================================================================
# 迴歸分析（線性、邏輯斯），可多個模型並排
# ======================================================================
# 階層迴歸：spec$steps（自變項各階的清單）→ 逐階加入的模型。第一階只有控制變項，之後每一階加入一組自變項
# 同一個依變項的模型為一組，使用相同樣本（same = TRUE）；staged = FALSE 時每個 spec 就是一個模型
reg_chain <- function(specs, staged = TRUE, same = TRUE) {
  specs <- Filter(function(s) length(s$dv) && length(c(s$ctrl, s$iv)), specs)
  if (!length(specs)) return(list())
  if (!staged) return(list(lapply(specs, function(s) { s$steps <- NULL; s })))
  dvs <- vapply(specs, function(s) s$dv[1], "")
  lapply(unique(dvs), function(y) {
    ms <- list()
    for (s in specs[dvs == y]) {
      st <- Filter(length, s$steps %||% list(s$iv)); one <- list()
      if (length(s$ctrl)) one <- list(list(dv = s$dv, ctrl = s$ctrl, iv = character()))
      for (k in seq_along(st)) one <- c(one, list(list(dv = s$dv, ctrl = s$ctrl, iv = unique(unlist(st[seq_len(k)])), method = s$method)))
      for (m in one) {
        id <- function(x) list(sort(x$ctrl), sort(x$iv))
        if (!any(vapply(ms, function(x) identical(id(x), id(m)), TRUE))) ms <- c(ms, list(m))
      }
    }
    if (same && length(ms) > 1) { sv <- unique(unlist(lapply(ms, function(m) c(m$dv, m$ctrl, m$iv)))); ms <- lapply(ms, function(m) c(m, list(sample_vars = sv))) }
    ms
  })
}

# VIF：和 JASP（car::vif）相同，類別變項整組算一個值（GVIF；Fox & Monette, 1992）
#   線性迴歸：模型有三類以上的類別變項時，所有變項都用 GVIF^(1/(2df))，否則為一般的 VIF；邏輯斯迴歸：GVIF
#   R：係數估計值（不含常數項）的相關矩陣；grp：每個係數屬於哪個變項
vif_terms <- function(R, grp, family) {
  tm <- unique(grp); df <- vapply(tm, function(t) sum(grp == t), 1)
  g <- if (length(tm) == 1) 1 else {
    dt <- tryCatch(det(R), error = function(e) NA_real_)
    vapply(tm, function(t) { i <- grp == t
      if (!is.finite(dt) || dt <= 0) NA_real_ else det(R[i, i, drop = FALSE]) * det(R[!i, !i, drop = FALSE]) / dt }, 1)
  }
  adj <- family == "linear" && any(df > 1)
  list(v = stats::setNames(if (adj) g^(1 / (2 * df)) else rep_len(g, length(tm)), tm), df = stats::setNames(df, tm), adj = adj)
}

# 成對排除的線性迴歸（同 SPSS REGRESSION /MISSING=PAIRWISE）：相關係數用成對的有效樣本，平均數、標準差用各變項的有效樣本，
# 自由度以最小的成對樣本數計算
fit_pairwise <- function(dd, safe) {
  v <- c("y", safe); m <- as.matrix(dd[, v]); ok <- !is.na(m)
  n <- min(crossprod(ok * 1)); k <- length(safe)
  if (n <= k + 2) return(list(error = T_("有效樣本數不足，無法估計模型。")))
  R <- suppressWarnings(stats::cor(m, use = "pairwise.complete.obs"))
  if (anyNA(R) || min(eigen(R, symmetric = TRUE, only.values = TRUE)$values) < 1e-8)
    return(list(error = T_("成對排除得到的相關矩陣無法計算（非正定），請改用完全排除法或多重插補法。")))
  M <- colMeans(m, na.rm = TRUE); S <- apply(m, 2, stats::sd, na.rm = TRUE)
  Ri <- solve(R[safe, safe, drop = FALSE]); be <- drop(Ri %*% R[safe, "y"]); r2 <- sum(be * R[safe, "y"]); dfr <- n - k - 1
  B <- be * S["y"] / S[safe]; s2 <- (1 - r2) * S[["y"]]^2 * (n - 1) / dfr
  V <- s2 / (n - 1) * Ri / outer(S[safe], S[safe])
  a <- M[["y"]] - sum(B * M[safe]); cv <- -drop(V %*% M[safe]); va <- s2 / n + drop(t(M[safe]) %*% V %*% M[safe])
  VV <- rbind(c(va, cv), cbind(cv, V)); nm <- c("(Intercept)", safe); dimnames(VV) <- list(nm, nm)
  est <- stats::setNames(c(a, B), nm); se <- sqrt(diag(VV)); tt <- est / se
  list(ct = cbind(est, se, tt, 2 * stats::pt(-abs(tt), dfr)), V = VV, N = n, df = dfr, R2 = r2, beta = be, R = stats::cov2cor(V))
}

fit_model <- function(spec, ctx, family = c("linear", "logistic")) {
  family <- match.arg(family)
  if (!length(spec$dv) || !length(c(spec$iv, spec$ctrl))) return(NULL)
  dv <- spec$dv[1]
  yraw <- ctx$dat[[dv]]
  dv_lab <- lab(dv, ctx)
  if (family == "logistic") {
    ty <- get_type(dv, ctx)
    if (identical(ty, "cont")) {
      vals <- sort(unique(stats::na.omit(as.numeric(yraw))))
      if (!all(vals %in% c(0, 1))) return(list(error = sprintf(T_("「%s」不是二分變項，無法做邏輯斯迴歸。"), dv_lab)))
      y <- as.numeric(yraw)
    } else {
      y <- ifelse(is.na(yraw), NA, as.numeric(as.character(yraw) != ty))
      dv_lab <- sprintf(T_("%s（%s=0）"), dv_lab, level_label(ty, dv, yraw, ctx$meta))
    }
  } else y <- as.numeric(yraw)

  preds <- c(spec$iv, spec$ctrl)
  ex <- lapply(preds, function(v) expand_var(ctx$dat[[v]], v, get_type(v, ctx), ctx$meta))
  X <- do.call(cbind, lapply(ex, `[[`, "X"))
  rows <- do.call(rbind, Map(function(e, v) cbind(e$rows, var = v, section = if (v %in% spec$iv) T_("自變項") else T_("控制變項")),
                             ex, preds))
  keys <- names(X)
  safe <- paste0("x", seq_along(keys)); names(X) <- safe
  w <- ctx$w
  dd <- data.frame(y = y, X)
  if (!is.null(w)) dd$.w <- w
  cl_var <- ctx$opts$cluster
  if (length(cl_var) && nzchar(cl_var[1])) dd$.cl <- as.character(ctx$dat[[cl_var[1]]])
  # 共同樣本：階層迴歸、中介分析的各模型使用同一批受訪者
  if (length(spec$sample_vars)) dd <- dd[stats::complete.cases(ctx$dat[, spec$sample_vars, drop = FALSE]), , drop = FALSE]
  pw <- family == "linear" && identical(ctx$opts$missing, "pairwise") && reg_pairwise_ok(ctx)
  if (!pw) dd <- dd[stats::complete.cases(dd), , drop = FALSE]
  # 拿掉沒有變異的欄位（例如某組完全沒有樣本）
  keep <- vapply(safe, function(s) isTRUE(stats::var(dd[[s]], na.rm = TRUE) > 0), logical(1))
  safe <- safe[keep]; keys <- keys[keep]
  grp <- rows$var[match(keys, rows$key)]
  if (pw && length(safe)) {
    f <- fit_pairwise(dd, safe); if (!is.null(f$error)) return(f)
    ct <- f$ct; k <- length(safe); crit <- stats::qt(.975, f$df)
    co <- data.frame(key = keys, B = ct[safe, 1], SE = ct[safe, 2], p = ct[safe, 4], beta = f$beta, stringsAsFactors = FALSE)
    co$OR <- exp(co$B); co$lo <- co$B - crit * co$SE; co$hi <- co$B + crit * co$SE
    vf <- if (isTRUE(spec$light)) NULL else vif_terms(f$R, grp, family)
    co$vif <- if (is.null(vf)) NA else unname(ifelse(duplicated(grp), NA, vf$v[grp]))
    Fv <- (f$R2 / k) / ((1 - f$R2) / f$df); nm <- c("(Intercept)", keys); V <- f$V; dimnames(V) <- list(nm, nm)
    return(list(co = co, const = list(B = ct[1, 1], SE = ct[1, 2], p = ct[1, 4]), rows = rows, vif = vf, dv_lab = dv_lab, family = family, vc = V,
                info = list(N = f$N, R2 = f$R2, adjR2 = 1 - (1 - f$R2) * (f$N - 1) / f$df, F = Fv, Fp = stats::pf(Fv, k, f$df, lower.tail = FALSE),
                            k = k, df = f$df, se_type = "classic", G = NA, pairwise = TRUE)))
  }
  n <- nrow(dd)
  if (n <= length(safe) + 2 || !length(safe)) return(list(error = T_("有效樣本數不足，無法估計模型。")))
  fml <- stats::as.formula(paste("y ~", paste(safe, collapse = " + ")))

  if (is.null(w)) {
    fit <- if (family == "linear") stats::lm(fml, data = dd) else stats::glm(fml, data = dd, family = stats::binomial())
  } else {
    des <- design_of(dd)
    fit <- if (family == "linear") survey::svyglm(fml, des) else
      suppressWarnings(survey::svyglm(fml, des, family = stats::quasibinomial()))
  }
  ct <- summary(fit)$coefficients
  se_type <- if (".cl" %in% names(dd)) "cluster" else (ctx$opts$se %||% "classic")
  rob <- NULL
  if (is.null(w) && se_type != "classic") {
    rob <- robust_vcov(fit, dd, family, se_type)
    se <- sqrt(diag(rob$V))[rownames(ct)]
    z <- ct[, 1] / se
    ct[, 2] <- se
    ct[, 4] <- if (family == "linear") 2 * stats::pt(-abs(z), rob$df) else 2 * stats::pnorm(-abs(z))
  }
  wv <- if (is.null(w)) NULL else dd$.w
  co <- data.frame(key = keys, B = ct[safe, 1], SE = ct[safe, 2], p = ct[safe, 4], stringsAsFactors = FALSE)
  co$beta <- if (family == "linear") co$B * vapply(safe, function(s) wsd(dd[[s]], wv), 1) / wsd(dd$y, wv) else NA
  co$OR <- exp(co$B)
  # 權數一併算入（JASP 以加權最小平方法的係數共變數矩陣計算），不受所選標準誤影響
  vf <- if (isTRUE(spec$light)) NULL else tryCatch({
    f0 <- if (is.null(w) && is.null(rob) && family == "linear") fit else {
      dd$.vw <- if (is.null(w)) 1 else dd$.w / mean(dd$.w); environment(fml) <- environment()
      if (family == "linear") stats::lm(fml, data = dd, weights = .vw) else suppressWarnings(stats::glm(fml, data = dd, weights = .vw, family = stats::binomial())) }
    vif_terms(stats::cov2cor(stats::vcov(f0)[safe, safe, drop = FALSE]), grp, family)
  }, error = function(e) NULL)
  co$vif <- if (is.null(vf)) NA else unname(ifelse(duplicated(grp), NA, vf$v[grp]))
  const <- list(B = ct[1, 1], SE = ct[1, 2], p = ct[1, 4])

  info <- list(N = n)
  if (family == "linear") {
    wt <- if (is.null(wv)) rep(1, n) else wv
    yh <- stats::fitted(fit); ym <- sum(wt * dd$y) / sum(wt)
    r2 <- 1 - sum(wt * (dd$y - yh)^2) / sum(wt * (dd$y - ym)^2)
    k <- length(safe)
    info$R2 <- r2; info$adjR2 <- 1 - (1 - r2) * (n - 1) / (n - k - 1)
    if (is.null(w)) { fs <- summary(fit)$fstatistic; info$F <- fs[1]; info$Fp <- stats::pf(fs[1], fs[2], fs[3], lower.tail = FALSE) }
    else { rt <- wald_test(fit, safe); info$F <- rt$F; info$Fp <- rt$p; if (is.na(rt$F)) info$no_overall <- TRUE }
  } else if (is.null(w)) {
    ll1 <- as.numeric(stats::logLik(fit))
    ll0 <- as.numeric(stats::logLik(stats::glm(y ~ 1, data = dd, family = stats::binomial())))
    info$m2ll <- -2 * ll1
    info$chi <- 2 * (ll1 - ll0); info$chip <- stats::pchisq(info$chi, length(safe), lower.tail = FALSE)
    cs <- 1 - exp(2 / n * (ll0 - ll1)); info$nk <- cs / (1 - exp(2 * ll0 / n))
  } else {
    rt <- wald_test(fit, safe)
    info$F <- rt$F; info$Fp <- rt$p; if (is.na(rt$F)) info$no_overall <- TRUE
  }
  # 使用穩健標準誤時，整體檢定改為穩健 Wald 檢定
  if (!is.null(rob)) {
    idx <- setdiff(rownames(ct), "(Intercept)")
    b <- ct[idx, 1]; q <- length(idx)
    # 叢集數不足時共變數矩陣不可逆，整體檢定無法計算（Stata 也會留空）
    W <- if (!is.na(rob$G) && q > rob$G - 1) NA_real_ else
      tryCatch(as.numeric(t(b) %*% solve(rob$V[idx, idx, drop = FALSE], b)), error = function(e) NA_real_)
    if (is.na(W)) info$no_overall <- TRUE
    if (family == "linear") { info$F <- W / q; info$Fp <- stats::pf(W / q, q, rob$df, lower.tail = FALSE) }
    else { info$chi <- W; info$chip <- stats::pchisq(W, q, lower.tail = FALSE); info$wald <- TRUE }
  }
  info$k <- length(safe)
  info$df <- if (!is.null(rob)) rob$df else stats::df.residual(fit)
  # B 的 95% 信賴區間：線性用 t 分配（同 SPSS、confint.lm），邏輯斯用 Wald（同 SPSS 的 Exp(B) 信賴區間）
  crit <- if (family == "linear" && is.finite(info$df) && info$df > 0) stats::qt(.975, info$df) else stats::qnorm(.975)
  co$lo <- co$B - crit * co$SE; co$hi <- co$B + crit * co$SE
  V <- if (!is.null(rob)) rob$V else stats::vcov(fit)
  nm <- c("(Intercept)" = "(Intercept)", stats::setNames(keys, safe))
  dimnames(V) <- list(nm[rownames(V)], nm[colnames(V)])
  info$se_type <- se_type
  info$G <- if (".cl" %in% names(dd)) length(unique(dd$.cl)) else NA
  # 加權＋叢集時，叢集數不足也無法做整體檢定
  if (!is.null(w) && !is.na(info$G) && length(safe) > info$G - 1) {
    info$F <- NA; info$Fp <- NA; info$no_overall <- TRUE
  }
  list(co = co, const = const, rows = rows, vif = vf, info = info, dv_lab = dv_lab, family = family, vc = V)
}

# ---- 逐步法（向前、向後、逐步）：控制變項一律保留，只篩選自變項；類別變項整組進出 ----
STEP_LAB <- c(forward = "向前選取法（Forward）", backward = "向後刪除法（Backward）", stepwise = "逐步迴歸法（Stepwise）")

step_keys <- function(f, v) f$co$key[f$co$key == v | startsWith(f$co$key, paste0(v, "::"))]

step_select <- function(spec, ctx, family, method, forced, cands, pin = .05, pout = .10) {
  if (pout < pin) pout <- pin
  fitv <- function(vars) {
    if (!length(vars)) return(NULL)
    s <- spec; s$ctrl <- intersect(spec$ctrl, vars); s$iv <- intersect(spec$iv, vars); s$light <- TRUE
    f <- fit_model(s, ctx, family)
    if (is.null(f) || !is.null(f$error)) NULL else f
  }
  # 未加權、一般標準誤的邏輯斯迴歸用概似比檢定，其餘用 Wald 檢定（線性 OLS 時等於 SPSS 的 F 檢定）
  use_lr <- family == "logistic" && is.null(ctx$w) && identical(ctx$opts$se %||% "classic", "classic") &&
    !(length(ctx$opts$cluster) && nzchar(ctx$opts$cluster[1]))
  pv <- function(big, small_vars, v) {
    if (is.null(big)) return(NA_real_)
    ks <- step_keys(big, v); q <- length(ks)
    if (!q) return(NA_real_)
    if (use_lr) {
      small <- fitv(small_vars)
      m0 <- if (is.null(small)) big$info$m2ll + big$info$chi else small$info$m2ll
      return(stats::pchisq(m0 - big$info$m2ll, q, lower.tail = FALSE))
    }
    b <- big$co$B[match(ks, big$co$key)]
    W <- tryCatch(as.numeric(t(b) %*% solve(big$vc[ks, ks, drop = FALSE], b)), error = function(e) NA_real_)
    if (family == "linear") stats::pf(W / q, q, big$info$df, lower.tail = FALSE) else stats::pchisq(W, q, lower.tail = FALSE)
  }
  sel <- if (method == "backward") cands else character()
  log <- character()
  cur <- fitv(c(forced, sel))
  for (it in seq_len(4 * length(cands) + 2)) {
    changed <- FALSE
    if (method %in% c("forward", "stepwise")) {
      rest <- setdiff(cands, sel)
      if (length(rest)) {
        ps <- vapply(rest, function(v) pv(fitv(c(forced, sel, v)), c(forced, sel), v), 0)
        if (any(ps < pin, na.rm = TRUE)) {
          v <- rest[which.min(ps)]; sel <- c(sel, v); cur <- fitv(c(forced, sel)); changed <- TRUE
          log <- c(log, paste0("+", v))
        }
      }
    }
    if (method %in% c("backward", "stepwise") && length(sel)) {
      ps <- vapply(sel, function(v) pv(cur, setdiff(c(forced, sel), v), v), 0)
      if (any(ps >= pout, na.rm = TRUE)) {
        v <- sel[which.max(ps)]; sel <- setdiff(sel, v); cur <- fitv(c(forced, sel)); changed <- TRUE
        log <- c(log, paste0("-", v))
      }
    }
    if (!changed) break
  }
  list(sel = intersect(cands, sel), log = log, lr = use_lr, pin = pin, pout = pout)
}

# 把各模型（區塊）的進入方法套用上去，回傳篩選後的模型與表註
# 成對排除只適用未加權、一般標準誤的線性迴歸（同 SPSS）
reg_pairwise_ok <- function(ctx) is.null(ctx$w) && identical(ctx$opts$se %||% "classic", "classic") &&
  !(length(ctx$opts$cluster) && nzchar(ctx$opts$cluster[1]))

# off：前面已有幾個模型（不同依變項並排時，表註的模型編號接續）
apply_steps <- function(ms, ctx, family, hier, pin = .05, pout = .10, off = 0) {
  notes <- character(); prev_vars <- NULL; prev_final <- NULL; any_step <- FALSE; lr <- FALSE
  pf <- function(x) sub("^0\\.", ".", format(x))
  out <- ms
  for (i in seq_along(ms)) {
    m <- ms[[i]]; meth <- m$method %||% "enter"
    vars <- c(m$ctrl, m$iv)
    if (hier && i > 1) {
      carried <- intersect(intersect(vars, prev_vars), prev_final)
      newv <- setdiff(vars, prev_vars)
    } else { carried <- character(); newv <- vars }
    forced <- union(carried, intersect(newv, m$ctrl))
    cands <- intersect(newv, m$iv)
    if (meth != "enter" && !length(cands)) {
      notes <- c(notes, sprintf(T_("模型%s設定為%s，但沒有新加入的自變項可以篩選，因此等同強迫進入。"), zh_num(off + i), T_(STEP_LAB[[meth]])))
      meth <- "enter"
    }
    if (meth == "enter") final <- union(forced, cands)
    else {
      if (!hier) m$sample_vars <- unique(c(m$dv, vars))
      st <- step_select(m, ctx, family, meth, forced, cands, pin, pout)
      final <- union(forced, st$sel); any_step <- TRUE; lr <- lr || st$lr
      nm <- function(v) if (length(v)) paste(vapply(v, lab, "", ctx = ctx), collapse = T_("、")) else T_("無")
      order_txt <- if (length(st$log)) paste(vapply(st$log, function(s)
        paste0(if (startsWith(s, "+")) T_("選入") else T_("移除"), T_("「"), lab(substring(s, 2), ctx), T_("」")), ""), collapse = " → ") else T_("沒有變項符合準則")
      notes <- c(notes, sprintf(T_("模型%s的自變項以%s篩選（進入 <i>p</i> < %s，移除 <i>p</i> ≥ %s），過程：%s；未保留：%s。"),
        zh_num(off + i), T_(STEP_LAB[[meth]]), pf(st$pin), pf(st$pout), order_txt, nm(setdiff(cands, st$sel))))
    }
    m$ctrl <- intersect(m$ctrl, final); m$iv <- intersect(m$iv, final)
    if (!length(c(m$ctrl, m$iv))) notes <- c(notes, sprintf(T_("模型%s沒有任何變項被選入，因此未列出。"), zh_num(off + i)))
    out[[i]] <- m
    prev_vars <- vars; prev_final <- final
  }
  if (any_step) notes <- c(notes,
    sprintf(T_("逐步篩選時%s；控制變項一律保留，類別變項的虛擬變項整組進出；篩選期間各步驟使用相同樣本。"),
            if (lr) T_("以概似比檢定判斷")
            else if (family == "linear" && is.null(ctx$w) && identical(ctx$opts$se %||% "classic", "classic") &&
                     !(length(ctx$opts$cluster) && nzchar(ctx$opts$cluster[1]))) T_("以 <i>F</i> 檢定判斷")
            else T_("以 Wald 檢定（依所選標準誤）判斷")),
    T_("逐步法由資料決定變項，係數與 <i>p</i> 值可能偏誤，宜視為探索性結果。"))
  list(ms = out, notes = notes)
}

wald_test <- function(fit, safe) {
  tryCatch({
    rt <- survey::regTermTest(fit, stats::as.formula(paste("~", paste(safe, collapse = "+"))))
    p <- as.numeric(rt$p)
    if (!is.finite(p)) list(F = NA_real_, p = NA_real_) else list(F = as.numeric(rt$Ftest), p = p)
  }, error = function(e) list(F = NA_real_, p = NA_real_))
}

# 階層迴歸：與前一個模型比較的 ΔR² 與 ΔF
delta_r2 <- function(fits, i) {
  f <- fits[[i]]$info
  if (i == 1) return(list(dr2 = f$R2, dF = f$F, p = f$Fp))
  g <- fits[[i - 1]]$info
  q <- f$k - g$k; dr2 <- f$R2 - g$R2
  if (q <= 0) return(list(dr2 = dr2, dF = NA, p = NA))
  df2 <- f$N - f$k - 1
  dF <- (dr2 / q) / ((1 - f$R2) / df2)
  list(dr2 = dr2, dF = dF, p = stats::pf(dF, q, df2, lower.tail = FALSE))
}

se_note <- function(fits, ctx) {
  st <- fits[[1]]$info$se_type
  G <- suppressWarnings(min(vapply(fits, function(f) as.numeric(f$info$G), 1), na.rm = TRUE))
  out <- character()
  if (st == "cluster") {
    out <- sprintf(T_("標準誤為以「%s」為叢集的叢集穩健標準誤%s。"), lab(ctx$opts$cluster[1], ctx),
                   if (is.null(ctx$w)) T_("（CR1）") else "")
    if (is.finite(G) && G < 30) out <- c(out, sprintf(T_("叢集數只有 %d 個，少於 30 個時叢集穩健標準誤可能低估，結果宜審慎解讀。"), G))
  } else if (st %in% c("HC1", "HC3")) {
    out <- if (is.null(ctx$w)) sprintf(T_("標準誤為穩健標準誤（%s）。"), st)
           else T_("加權分析的標準誤本身即為穩健標準誤，因此未再另外調整。")
  }
  if (st != "classic" && is.null(ctx$w)) out <- c(out, T_("模型整體檢定為以穩健標準誤計算的 Wald 檢定。"))
  if (any(vapply(fits, function(f) isTRUE(f$info$no_overall), TRUE)))
    out <- c(out, T_("叢集數少於模型中的自變項與控制變項數，無法計算模型整體檢定，故該欄留空。"))
  out
}

reg_table <- function(models, ctx, family = c("linear", "logistic"), title = NULL, extra_notes = NULL) {
  family <- match.arg(family)
  fits <- lapply(models, fit_model, ctx = ctx, family = family)
  errs <- unlist(lapply(fits, function(f) f$error))
  fits <- Filter(function(f) !is.null(f) && is.null(f$error), fits)
  if (!length(fits)) {
    if (length(errs)) return(list(apa_table(T_("迴歸分析"), data.frame(a = errs), labels = T_("訊息"))))
    return(list())
  }
  d <- ctx$opts$d; mg <- ctx$opts$marginal; o <- ctx$opts
  stats_cols <- c(if (isTRUE(o$show_b)) c("B", "SE"),
                  if (isTRUE(o$show_beta) && family == "linear") "beta",
                  if (isTRUE(o$show_or) && family == "logistic") "OR",
                  if (isTRUE(o$show_ci)) "ci",
                  if (isTRUE(o$show_vif)) "vif")
  if (!any(c("B", "beta", "OR") %in% stats_cols)) stats_cols <- c("B", "SE", setdiff(stats_cols, c("B", "SE")))
  star_on <- intersect(c("B", "beta", "OR"), stats_cols)[1]
  ns <- length(stats_cols); M <- length(fits)
  # 邏輯斯迴歸顯示 Exp(B) 時，信賴區間也是 Exp(B) 的（同 SPSS）
  ci_or <- family == "logistic" && "OR" %in% stats_cols
  stat_lab <- c(B = "<i>B</i>", SE = "<i>SE</i>", beta = "β", OR = "Exp(<i>B</i>)", vif = "VIF", ci = "95% CI")

  # 列：先自變項、再控制變項，依第一次出現的順序
  allrows <- do.call(rbind, lapply(fits, `[[`, "rows"))
  allrows <- allrows[!duplicated(allrows$key), ]
  allrows <- rbind(allrows[allrows$section == T_("控制變項"), ], allrows[allrows$section == T_("自變項"), ])

  hdv <- allrows$var[allrows$header]
  # VIF：一個變項一個值，類別變項列在變項名稱那一列
  vif_cell <- function(f, rr) if (!rr$var %in% names(f$vif$v) || (!rr$header && rr$var %in% hdv)) "" else fmt(f$vif$v[[rr$var]], d)
  cell <- function(f, key, s) {
    r <- f$co[f$co$key == key, ]
    if (!nrow(r)) return("")
    switch(s,
      B = paste0(fmt(r$B, d), if (star_on == "B") stars(r$p, mg) else ""),
      SE = fmt(r$SE, d),
      beta = paste0(fmt(r$beta, d, FALSE), if (star_on == "beta") stars(r$p, mg) else ""),
      OR = paste0(fmt(r$OR, d), if (star_on == "OR") stars(r$p, mg) else ""),
      ci = ci_txt(r$lo, r$hi, d, ci_or))
  }
  body <- lapply(seq_len(nrow(allrows)), function(i) {
    rr <- allrows[i, ]
    vals <- unlist(lapply(fits, function(f) vapply(stats_cols, function(s) if (s == "vif") vif_cell(f, rr) else if (rr$header) "" else cell(f, rr$key, s), "")))
    c(rr$section, rr$label, vals)
  })
  # 常數項放在「模型資訊」的第一列，不列標準誤
  const_row <- c(T_("模型資訊"), T_("常數項"), unlist(lapply(fits, function(f) vapply(stats_cols, function(s) switch(s,
    B = paste0(fmt(f$const$B, d), if (star_on == "B") stars(f$const$p, mg) else ""),
    OR = paste0(fmt(exp(f$const$B), d), if (star_on == "OR") stars(f$const$p, mg) else ""), ""), ""))))
  info_rows <- if (family == "linear") {
    list(c(T_("模型資訊"), "<i>N</i>", lapply(fits, function(f) as.character(f$info$N))),
         c(T_("模型資訊"), "<i>R</i>²", lapply(fits, function(f) fmt(f$info$R2, d, FALSE))),
         c(T_("模型資訊"), "Adj-<i>R</i>²", lapply(fits, function(f) fmt(f$info$adjR2, d, FALSE))),
         if (isTRUE(o$show_delta)) c(T_("模型資訊"), "Δ<i>R</i>²", lapply(seq_along(fits), function(i) fmt(delta_r2(fits, i)$dr2, d, FALSE))),
         if (isTRUE(o$show_delta)) c(T_("模型資訊"), "Δ<i>F</i>", lapply(seq_along(fits), function(i) { z <- delta_r2(fits, i); paste0(fmt(z$dF, d), stars(z$p, mg)) })),
         c(T_("模型資訊"), "<i>F</i>", lapply(fits, function(f) paste0(fmt(f$info$F, d), stars(f$info$Fp, mg)))))
  } else if (is.null(ctx$w)) {
    dchi <- function(i) {
      if (i == 1) return("")
      chi <- fits[[i - 1]]$info$m2ll - fits[[i]]$info$m2ll; q <- fits[[i]]$info$k - fits[[i - 1]]$info$k
      if (q <= 0) return("")
      paste0(fmt(chi, d), stars(stats::pchisq(chi, q, lower.tail = FALSE), mg), T_("（"), q, T_("）"))
    }
    list(c(T_("模型資訊"), "<i>N</i>", lapply(fits, function(f) as.character(f$info$N))),
         c(T_("模型資訊"), "−2LL", lapply(fits, function(f) fmt(f$info$m2ll, d))),
         if (isTRUE(o$show_delta)) c(T_("模型資訊"), T_("Δχ²（Δ<i>df</i>）"), lapply(seq_along(fits), dchi)),
         c(T_("模型資訊"), if (isTRUE(fits[[1]]$info$wald)) "Wald χ²" else T_("模型 χ²"), lapply(fits, function(f) paste0(fmt(f$info$chi, d), stars(f$info$chip, mg)))),
         c(T_("模型資訊"), "Nagelkerke <i>R</i>²", lapply(fits, function(f) fmt(f$info$nk, d, FALSE))),
         if (isTRUE(o$show_delta)) c(T_("模型資訊"), "Δ Nagelkerke <i>R</i>²", lapply(seq_along(fits), function(i)
           if (i == 1) "" else fmt(fits[[i]]$info$nk - fits[[i - 1]]$info$nk, d, FALSE))))
  } else {
    list(c(T_("模型資訊"), "<i>N</i>", lapply(fits, function(f) as.character(f$info$N))),
         c(T_("模型資訊"), "Wald <i>F</i>", lapply(fits, function(f) paste0(fmt(f$info$F, d), stars(f$info$Fp, mg)))))
  }
  info_rows <- Filter(Negate(is.null), info_rows)
  info_mat <- do.call(rbind, lapply(info_rows, function(r) c(r[[1]], r[[2]], unlist(lapply(r[-(1:2)], function(v) c(v, rep("", ns - 1)))))))
  mat <- rbind(do.call(rbind, body), const_row, info_mat)
  df <- as.data.frame(mat, stringsAsFactors = FALSE)

  nb <- nrow(allrows)
  merges <- list()
  for (k in seq_len(nrow(info_mat))) for (m in seq_len(M)) {
    if (ns > 1) merges[[length(merges) + 1]] <- list(i = nb + 1 + k, j = 2 + (m - 1) * ns + 1:ns)
  }
  seps <- c(sum(allrows$section == T_("控制變項")), nb)

  # 表頭：依變項 → 模型 → 統計量
  dvl <- vapply(fits, `[[`, "", "dv_lab")
  rl <- rle(dvl)
  top1 <- list(values = c(T_("變項"), paste0(T_("依變項："), rl$values)), widths = c(2, rl$lengths * ns))
  top2 <- list(values = c(T_("變項"), paste0(T_("模型"), if (identical(cur_lang(), "en")) " " else "", zh_num(seq_len(M)))), widths = c(2, rep(ns, M)))
  labels <- c(T_("變項"), T_("變項"), rep(stat_lab[stats_cols], M))
  hmerges <- list(list(i = 1:3, j = 1:2))

  what <- c(if ("B" %in% stats_cols) T_("未標準化迴歸係數（<i>B</i>）"), if ("SE" %in% stats_cols) T_("標準誤（<i>SE</i>）"),
            if ("beta" %in% stats_cols) T_("標準化迴歸係數（β）"), if ("OR" %in% stats_cols) T_("勝算比（Exp(<i>B</i>)）"),
            if ("ci" %in% stats_cols) (if (ci_or) T_("Exp(<i>B</i>) 的 95% 信賴區間（95% CI）") else T_("<i>B</i> 的 95% 信賴區間（95% CI）")),
            if ("vif" %in% stats_cols) T_("變異數膨脹因子（VIF）"))
  notes <- c(sprintf(T_("表中數值為%s。"), paste(what, collapse = T_("、"))), weight_note(ctx), se_note(fits, ctx), star_note(mg))
  if (length(errs)) notes <- c(notes, errs)
  if ("vif" %in% stats_cols) notes <- c(notes, vif_note(fits))
  if (family == "linear" && identical(o$missing, "pairwise")) notes <- c(notes,
    if (reg_pairwise_ok(ctx)) T_("遺漏值採成對排除法；<i>N</i> 為各對變項中最小的有效樣本數，自由度依此計算（同 SPSS）。")
    else T_("加權、穩健標準誤或叢集分析無法使用成對排除法，本表改以完全排除法估計。"))
  if (is.null(title)) title <- if (family == "linear") T_("迴歸分析模型") else T_("邏輯斯迴歸分析模型")
  if (isTRUE(o$show_delta)) notes <- c(notes,
    if (family == "linear") T_("Δ<i>R</i>² 與 Δ<i>F</i> 為與前一個模型相比的變化量（第一個模型為與只有常數項的模型比較）；各模型使用相同樣本。")
    else if (is.null(ctx$w)) T_("Δχ² 為與前一個模型比較的概似比檢定（−2LL 的差）；各模型使用相同樣本。")
    else T_("加權時無法計算概似比檢定，請比較各模型的 Wald <i>F</i>；各模型使用相同樣本。"))
  notes <- c(notes, extra_notes)
  list(apa_table(title, df, labels = labels, top = list(top1, top2), seps = seps,
                 merge_v = 1, merges = merges, left = 2, notes = notes, hmerges = hmerges,
                 writeup = wu_reg(fits, allrows, ctx, family)))
}

vif_note <- function(fits) {
  adj <- any(vapply(fits, function(f) isTRUE(f$vif$adj), TRUE)); multi <- any(vapply(fits, function(f) any(f$vif$df > 1), TRUE))
  if (adj) T_("VIF 的算法與 JASP 相同：類別變項整組只有一個值；含三類以上類別變項的模型，各變項皆為 GVIF^(1/(2<i>df</i>))（Fox & Monette, 1992），尺度相當於 VIF 的平方根，因此以小於 2.236（相當於 VIF 小於 5）為標準。")
  else if (multi) T_("VIF 的算法與 JASP 相同：類別變項整組只有一個值（GVIF；Fox & Monette, 1992）。")
}

# 迴歸的寫法範例：每個模型一段；模型整體檢定與解釋力 → 顯著的自變項（β 或 OR）→ 不顯著的合併 → 控制變項 → 共線性
wu_reg <- function(fits, allrows, ctx, family, intro = NULL) {
  lab <- wu_lab  # 段落中的長題目加引號
  d <- ctx$opts$d; M <- length(fits); hier <- isTRUE(ctx$opts$show_delta)
  rlab <- function(key) {
    r <- allrows[allrows$key == key, ][1, ]
    multi <- sum(allrows$var == r$var & !allrows$header) > 1 || any(allrows$var == r$var & allrows$header)
    if (multi) sprintf(T_("%s（%s）"), lab(r$var, ctx), sub("^[\u3000 ]+", "", r$label)) else lab(r$var, ctx)
  }
  # 勾選「顯示 95% 信賴區間」時，寫法也附上信賴區間（APA 第 7 版建議）
  show_ci <- isTRUE(ctx$opts$show_ci) && !is.null(fits[[1]]$co$lo)
  stat_of <- function(r) {
    if (show_ci) {
      if (family == "linear") return(paste0(if (is.finite(r$beta)) sprintf("β = %s, ", fmt(r$beta, 2, FALSE)) else "",
                                           sprintf("<i>B</i> = %s, 95%% CI %s, %s", fmt(r$B, d), ci_txt(r$lo, r$hi, d), wu_p(r$p))))
      return(sprintf("<i>OR</i> = %s, 95%% CI %s, %s", fmt(r$OR, 2), ci_txt(r$lo, r$hi, 2, TRUE), wu_p(r$p)))
    }
    if (family == "linear" && is.finite(r$beta)) sprintf("β = %s, %s", fmt(r$beta, 2, FALSE), wu_p(r$p))
    else if (family == "linear") sprintf("<i>B</i> = %s, %s", fmt(r$B, d), wu_p(r$p))
    else sprintf("<i>B</i> = %s, <i>OR</i> = %s, %s", fmt(r$B, d), fmt(r$OR, 2), wu_p(r$p))
  }
  pars <- vapply(seq_len(M), function(m) {
    f <- fits[[m]]; co <- f$co; inf <- f$info
    sec <- allrows$section[match(co$key, allrows$key)]
    intro0 <- intro %||% (if (family == "linear") T_("迴歸分析結果如{TAB}所示。") else T_("邏輯斯迴歸分析結果如{TAB}所示。"))
    head <- if (M > 1) paste0(if (m == 1) intro0 else "", sprintf(T_("在模型%s中，"), zh_num(m))) else intro0
    overall <- if (family == "linear") {
      if (isTRUE(inf$no_overall) || is.na(inf$F)) sprintf(T_("模型的調整後 <i>R</i>² 為 %s"), fmt(inf$adjR2, d, FALSE))
      else if (wu_sig(inf$Fp)) sprintf(T_("模型整體達顯著，%s，調整後 <i>R</i>² 為 %s，可解釋%s %s%% 的變異"),
                   wu_F(inf$F, inf$k, inf$df, inf$Fp), fmt(inf$adjR2, d, FALSE), wu_q(f$dv_lab), fmt(inf$R2 * 100, 1))
      else sprintf(T_("模型整體未達顯著，%s，調整後 <i>R</i>² 為 %s"), wu_F(inf$F, inf$k, inf$df, inf$Fp), fmt(inf$adjR2, d, FALSE))
    } else if (!is.null(inf$chi)) sprintf(T_("模型整體%s，χ²(%d) = %s, %s，Nagelkerke <i>R</i>² 為 %s"),
                   if (wu_sig(inf$chip)) T_("達顯著") else T_("未達顯著"), as.integer(inf$k), fmt(inf$chi, 2), wu_p(inf$chip), fmt(inf$nk, d, FALSE))
    else sprintf(T_("模型的 Wald 檢定 %s"), wu_F(inf$F, inf$k, inf$df, inf$Fp))
    delta <- if (hier && m > 1 && family == "linear") { z <- delta_r2(fits, m)
      sprintf(T_("；與前一個模型相比，Δ<i>R</i>² = %s，Δ<i>F</i> = %s, %s"), fmt(z$dr2, d, FALSE), fmt(z$dF, 2), wu_p(z$p)) } else ""
    s1 <- paste0(head, overall, delta, if (wu_en()) "." else "。")
    iv <- co[sec == T_("自變項") | is.na(sec), ]; cv <- co[sec %in% T_("控制變項"), ]
    sig_iv <- iv[iv$p < .05 & !is.na(iv$p), ]; ns_iv <- iv[!(iv$p < .05 & !is.na(iv$p)), ]
    s2 <- if (nrow(sig_iv)) wu_end(paste(vapply(seq_len(nrow(sig_iv)), function(i) { r <- sig_iv[i, ]
      wu_eff(rlab(r$key), wu_q(f$dv_lab), r$B, stat_of(r)) }, ""), collapse = T_("；")))
      else if (nrow(iv)) wu_eff_none(wu_some(vapply(ns_iv$key, rlab, "")), wu_q(f$dv_lab)) else ""
    s3 <- if (nrow(sig_iv) && nrow(ns_iv)) wu_eff_rest(wu_some(vapply(ns_iv$key, rlab, ""))) else ""
    sig_cv <- cv[cv$p < .05 & !is.na(cv$p), ]
    s4 <- if (nrow(cv)) {
      if (nrow(sig_cv)) sprintf(T_("控制變項中，%s達顯著（%s）。"), wu_and(vapply(sig_cv$key, rlab, "")),
                                paste(vapply(seq_len(nrow(sig_cv)), function(i) stat_of(sig_cv[i, ]), ""), collapse = T_("；")))
      else T_("控制變項皆未達顯著。")
    } else ""
    vf <- co$vif[is.finite(co$vif)]
    s5 <- if (length(vf) > 1 && m == M && isTRUE(f$vif$adj)) {
      if (max(vf) < sqrt(5)) sprintf(T_("各變項的共線性指標 GVIF^(1/(2<i>df</i>)) %s，皆小於 2.236（相當於 VIF 小於 5），沒有明顯的共線性問題。"), wu_range(vf, 2, TRUE))
      else sprintf(T_("部分變項的共線性指標 GVIF^(1/(2<i>df</i>)) 大於 2.236（相當於 VIF 大於 5；最大為 %s），可能有共線性問題。"), fmt(max(vf), 2))
    } else if (length(vf) > 1 && m == M && all(f$vif$v^(1 / f$vif$df) < 5, na.rm = TRUE) && max(vf) >= 5) {
      T_("依類別數調整後，各變項的 GVIF^(1/<i>df</i>) 皆小於 5，沒有明顯的共線性問題。")
    } else if (length(vf) > 1 && m == M) {
      if (max(vf) < 5) sprintf(T_("各變項的 VIF %s，皆小於 5，沒有明顯的共線性問題。"), wu_range(vf, 2, TRUE))
      else sprintf(T_("部分變項的 VIF 大於 5（最大為 %s），可能有共線性問題。"), fmt(max(vf), 2))
    } else ""
    wu_par(s1, s2, s3, s4, s5)
  }, "")
  pars
}
