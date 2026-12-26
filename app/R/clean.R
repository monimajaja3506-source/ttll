# 資料清理：原始資料不動，依序套用「清理步驟」得到清理後的資料
#
# 每個步驟是一個 list，共同欄位：id（編號）、type（種類）、on（是否啟用）
#   missing    vars, values                 把這些題目的這些數值設為遺漏
#   reverse    var, lo, hi                  反向計分：新值 = lo + hi - 原值（直接改原題）
#   recode     var, new, label, mode, ...   重新編碼成新變項（排在原題下面）
#                mode = "group"：from, to（新代碼，NA = 遺漏）, labels（新代碼的標籤）
#                mode = "cut"  ：breaks, labels（第 i 組 = 介於第 i-1 與第 i 個切點之間，含下限不含上限）
#                mode = "dummy"：ones（算 1 的數值）或 op + thr（例如 ≥ 65）, lab0, lab1
#   dummy_each var, values, news, labels, lab0, lab1   每一類各做一個 1／0 變項
#   filter     var, op, values, lo, hi       篩選樣本（op：in、notin、ge、le、between、notna）
#   listwise   vars                          完全排除法：這些題目任一題遺漏就排除

clean_apply <- function(dat, meta, steps) {
  n0 <- nrow(dat)
  log <- list(); reversed <- character(); derived <- list()
  for (s in steps) {
    key <- as.character(s$id)
    if (!isTRUE(s$on)) { log[[key]] <- list(ok = TRUE, off = TRUE, msg = "已停用", n = nrow(dat)); next }
    r <- tryCatch(clean_one(dat, meta, s, derived), error = function(e) list(err = conditionMessage(e)))
    if (!is.null(r$err)) { log[[key]] <- list(ok = FALSE, msg = r$err, n = nrow(dat)); next }
    dat <- r$dat; meta <- r$meta
    if (identical(s$type, "reverse")) reversed <- union(reversed, s$var)
    for (nv in r$new %||% character()) derived[[s$var]] <- c(derived[[s$var]], nv)
    log[[key]] <- list(ok = TRUE, msg = r$msg, n = nrow(dat))
  }
  rownames(dat) <- NULL
  list(dat = dat, meta = meta, n0 = n0, log = log, reversed = reversed,
       new_vars = unlist(derived, use.names = FALSE))
}

# 使用者在清理模式拖曳排好的變項順序：order 裡有的照 order 排；
# 不在 order 裡的（例如之後才重新編碼產生的新變項）接在原本排在它前面的變項後面
apply_order <- function(vars, order) {
  out <- intersect(order, vars)
  if (!length(out)) return(vars)
  for (i in seq_along(vars)) {
    v <- vars[i]; if (v %in% out) next
    prev <- rev(vars[seq_len(i - 1)]); prev <- prev[prev %in% out]
    pos <- if (length(prev)) match(prev[1], out) else 0
    out <- append(out, v, after = pos)
  }
  out
}

# 把新變項插在原題（以及原題先前衍生的新變項）後面
insert_after <- function(dat, src, cols, derived) {
  nm <- names(dat)
  anchor <- c(src, derived[[src]])
  pos <- max(match(anchor[anchor %in% nm], nm))
  left <- dat[, seq_len(pos), drop = FALSE]
  right <- if (pos < ncol(dat)) dat[, (pos + 1):ncol(dat), drop = FALSE] else NULL
  out <- cbind(left, cols, if (!is.null(right)) right)
  names(out) <- c(names(left), names(cols), if (!is.null(right)) names(right))
  out
}

need_var <- function(dat, v) if (!v %in% names(dat)) stop(sprintf("找不到變項「%s」", v))
need_new <- function(dat, nv) if (nv %in% names(dat)) stop(sprintf("變項名稱「%s」已經存在", nv))

clean_one <- function(dat, meta, s, derived) {
  switch(s$type,
    missing = {
      vs <- intersect(s$vars, names(dat)); tot <- 0
      for (v in vs) {
        x <- dat[[v]]; if (!is.numeric(x)) next
        hit <- !is.na(x) & x %in% s$values
        tot <- tot + sum(hit); x[hit] <- NA; dat[[v]] <- x
        vl <- meta$vlab[[v]]
        if (!is.null(vl)) meta$vlab[[v]] <- vl[!vl %in% s$values]
      }
      list(dat = dat, meta = meta, msg = sprintf("%d 個數值改為遺漏", tot))
    },
    reverse = {
      need_var(dat, s$var); x <- dat[[s$var]]
      if (!is.numeric(x)) stop("不是數字，無法反向計分")
      out <- !is.na(x) & (x < s$lo | x > s$hi)
      if (any(out)) stop(sprintf("有 %d 筆超出 %g–%g 的範圍，請先把這些數值設為遺漏", sum(out), s$lo, s$hi))
      dat[[s$var]] <- s$lo + s$hi - x
      vl <- meta$vlab[[s$var]]
      if (!is.null(vl)) { inr <- vl >= s$lo & vl <= s$hi; vl[inr] <- s$lo + s$hi - vl[inr]; meta$vlab[[s$var]] <- sort(vl) }
      lab <- var_label(s$var, meta)
      if (!endsWith(lab, "（反向）")) meta$label[[s$var]] <- paste0(lab, "（反向）")
      list(dat = dat, meta = meta, msg = sprintf("%d 筆重新計分", sum(!is.na(x))))
    },
    recode = {
      need_var(dat, s$var); x <- dat[[s$var]]
      y <- recode_values(x, s)
      if (isTRUE(s$overwrite)) {
        # 覆蓋原題：數值與數值標籤換成新的，變項名稱與題目標籤不變
        dat[[s$var]] <- y
        meta$vlab[[s$var]] <- recode_labels(s)
        return(list(dat = dat, meta = meta, msg = sprintf("已覆蓋原題（有效 %d 筆）", sum(!is.na(y)))))
      }
      need_new(dat, s$new)
      col <- stats::setNames(data.frame(y), s$new)
      dat <- insert_after(dat, s$var, col, derived)
      meta$label[[s$new]] <- s$label
      meta$vlab[[s$new]] <- recode_labels(s)
      list(dat = dat, meta = meta, new = s$new, msg = sprintf("新增「%s」（有效 %d 筆）", s$new, sum(!is.na(y))))
    },
    dummy_each = {
      need_var(dat, s$var); x <- dat[[s$var]]
      for (nv in s$news) need_new(dat, nv)
      cols <- as.data.frame(lapply(s$values, function(val) ifelse(is.na(x), NA_real_, as.numeric(as.character(x) == as.character(val)))))
      names(cols) <- s$news
      dat <- insert_after(dat, s$var, cols, derived)
      for (i in seq_along(s$news)) {
        meta$label[[s$news[i]]] <- s$labels[i]
        meta$vlab[[s$news[i]]] <- stats::setNames(c(0, 1), c(s$lab0 %||% "否", s$lab1 %||% "是"))
      }
      list(dat = dat, meta = meta, new = s$news, msg = sprintf("新增 %d 個 1／0 變項", length(s$news)))
    },
    filter = {
      need_var(dat, s$var)
      keep <- filter_keep(dat[[s$var]], s)
      n_before <- nrow(dat)
      dat <- dat[keep, , drop = FALSE]
      list(dat = dat, meta = meta, msg = sprintf("排除 %d 人", n_before - nrow(dat)))
    },
    listwise = {
      vs <- intersect(s$vars, names(dat))
      if (!length(vs)) stop("找不到指定的變項")
      keep <- stats::complete.cases(dat[, vs, drop = FALSE])
      n_before <- nrow(dat)
      dat <- dat[keep, , drop = FALSE]
      list(dat = dat, meta = meta, msg = sprintf("排除 %d 人", n_before - nrow(dat)))
    },
    stop("未知的清理步驟"))
}

recode_values <- function(x, s) {
  switch(s$mode,
    group = {
      m <- match(as.character(x), as.character(s$from))
      as.numeric(s$to)[m]
    },
    cut = {
      if (!is.numeric(x)) stop("不是數字，無法用切點分組")
      as.numeric(findInterval(x, s$breaks) + 1)
    },
    dummy = {
      hit <- if (!is.null(s$ones)) as.character(x) %in% as.character(s$ones)
             else switch(s$op, ge = x >= s$thr, le = x <= s$thr, gt = x > s$thr, lt = x < s$thr, eq = x == s$thr)
      ifelse(is.na(x), NA_real_, as.numeric(hit))
    })
}
recode_labels <- function(s) {
  switch(s$mode,
    group = s$labels,
    cut = stats::setNames(as.numeric(seq_along(s$labels)), s$labels),
    dummy = stats::setNames(c(0, 1), c(s$lab0 %||% "否", s$lab1 %||% "是")))
}

# 切點分組的組別名稱：整數資料寫成「30–39」，否則寫成「30 至未滿 40」
cut_labels <- function(breaks, x) {
  breaks <- sort(unique(breaks)); k <- length(breaks)
  int <- is.numeric(x) && all(x[!is.na(x)] == round(x[!is.na(x)]))
  # 整數資料：切點 36.75 與 37 分出的組別相同，標籤用 37
  if (int) breaks <- ceiling(breaks)
  f <- function(v) format(v, trim = TRUE, scientific = FALSE)
  labs <- c(paste0("未滿 ", f(breaks[1])),
            if (k > 1) vapply(seq_len(k - 1), function(i)
              if (int) paste0(f(breaks[i]), "–", f(breaks[i + 1] - 1)) else paste0(f(breaks[i]), " 至未滿 ", f(breaks[i + 1])), ""),
            paste0(f(breaks[k]), " 以上"))
  labs
}

filter_keep <- function(x, s) {
  k <- switch(s$op,
    `in` = as.character(x) %in% as.character(s$values),
    notin = !(as.character(x) %in% as.character(s$values)) & !is.na(x),
    ge = x >= s$lo,
    le = x <= s$hi,
    between = x >= s$lo & x <= s$hi,
    notna = !is.na(x))
  k & !is.na(k)
}

# ---------------- 文字說明（清理步驟清單與 Word「資料處理」一節共用） ----------------
val_text <- function(vals, v, meta) {
  vl <- meta$vlab[[v]]
  vapply(vals, function(val) {
    lb <- if (!is.null(vl)) names(vl)[match(as.character(val), as.character(vl))] else NA
    if (length(lb) && !is.na(lb)) sprintf("%s「%s」", format(val, trim = TRUE), lb) else format(val, trim = TRUE)
  }, "")
}
# 中英文之間才加空格：「98 設為」要空格，「「拒答」設為」不要
sp <- function(s) if (grepl("[[:alnum:]]$", s)) paste0(s, " ") else s
vname <- function(v, meta) {
  lb <- var_label(v, meta)
  if (identical(lb, v) || startsWith(lb, paste0(v, "（"))) lb else sprintf("%s（%s）", lb, v)
}

# meta：套用這個步驟「之前」的標籤，數值標籤才查得到原本的意思
step_desc <- function(s, meta) {
  switch(s$type,
    missing = {
      vs <- s$vars
      who <- if (length(vs) <= 3) paste(vapply(vs, vname, "", meta = meta), collapse = "、") else sprintf("%d 個題目", length(vs))
      lab <- if (length(vs) == 1) val_text(s$values, vs, meta) else format(s$values, trim = TRUE)
      sprintf("將%s的 %s設為遺漏值", who, sp(paste(lab, collapse = "、")))
    },
    reverse = sprintf("%s為反向題，已反向計分（%g–%g，新值 = %g − 原值）", vname(s$var, meta), s$lo, s$hi, s$lo + s$hi),
    recode = {
      # 新增變項寫「為「新名稱」」，覆蓋原題寫「（覆蓋原題）」
      tgt <- if (isTRUE(s$overwrite)) "（覆蓋原題）" else sprintf("為「%s」", s$label)
      switch(s$mode,
        group = {
          keep <- !is.na(s$to)
          grp <- split(val_text(s$from[keep], s$var, meta), s$to[keep])
          nm <- names(s$labels)[match(names(grp), as.character(s$labels))]
          nm <- ifelse(is.na(nm) | !nzchar(nm), names(grp), sprintf("%s「%s」", names(grp), nm))
          miss <- if (any(!keep)) sprintf("；%s＝遺漏", paste(val_text(s$from[!keep], s$var, meta), collapse = "、")) else ""
          sprintf("將%s重新編碼%s：%s%s", vname(s$var, meta), tgt,
                  paste(sprintf("%s → %s", vapply(grp, paste, "", collapse = "、"), nm), collapse = "；"), miss)
        },
        cut = sprintf("將%s依切點 %s 分組%s（%s）", vname(s$var, meta), paste(s$breaks, collapse = "、"), tgt,
                      paste(s$labels, collapse = "、")),
        dummy = {
          one <- if (!is.null(s$ones)) paste(val_text(s$ones, s$var, meta), collapse = "、")
                 else paste0(c(ge = "≥ ", le = "≤ ", gt = "> ", lt = "< ", eq = "= ")[[s$op]], s$thr)
          sprintf("將%s編碼為虛擬變項%s（%s為 1「%s」，其餘為 0「%s」）", vname(s$var, meta),
                  if (isTRUE(s$overwrite)) "（覆蓋原題）" else sprintf("「%s」", s$label), sp(one),
                  s$lab1 %||% "是", s$lab0 %||% "否")
        })
    },
    dummy_each = sprintf("將%s的每一類各編碼為 1／0 虛擬變項（%s）", vname(s$var, meta), paste(s$labels, collapse = "、")),
    filter = {
      cond <- switch(s$op,
        `in` = paste0("為 ", paste(val_text(s$values, s$var, meta), collapse = "、")),
        notin = paste0("不是 ", paste(val_text(s$values, s$var, meta), collapse = "、")),
        ge = paste0("≥ ", s$lo), le = paste0("≤ ", s$hi), between = sprintf("介於 %g 至 %g", s$lo, s$hi),
        notna = "沒有遺漏")
      sprintf("僅保留%s%s的受訪者", vname(s$var, meta), sp(cond))
    },
    listwise = {
      vs <- s$vars
      who <- if (length(vs) <= 4) paste(vapply(vs, vname, "", meta = meta), collapse = "、") else sprintf("%d 個變項", length(vs))
      sprintf("採完全排除法（listwise）：%s任一題有遺漏者不納入分析", who)
    },
    "（未知的步驟）")
}

# 每個步驟的說明：用套用到該步驟「之前」的標籤產生
steps_desc <- function(raw_dat, raw_meta, steps) {
  out <- character(); dat <- raw_dat; meta <- raw_meta; derived <- list()
  for (s in steps) {
    out[as.character(s$id)] <- tryCatch(step_desc(s, meta), error = function(e) "（無法說明這個步驟）")
    if (!isTRUE(s$on)) next
    r <- tryCatch(clean_one(dat, meta, s, derived), error = function(e) NULL)
    if (!is.null(r)) { dat <- r$dat; meta <- r$meta; for (nv in r$new %||% character()) derived[[s$var]] <- c(derived[[s$var]], nv) }
  }
  out
}

# Word 報告最前面的「資料處理」一節
clean_report_paras <- function(raw_dat, raw_meta, steps, res) {
  on <- Filter(function(s) isTRUE(s$on) && isTRUE(res$log[[as.character(s$id)]]$ok), steps)
  if (!length(on)) return(character())
  desc <- steps_desc(raw_dat, raw_meta, steps)[as.character(vapply(on, function(s) s$id, 0))]
  n_txt <- if (res$n0 != nrow(res$dat)) sprintf("原始樣本 %d 人，經上述處理後有效樣本 N = %d。", res$n0, nrow(res$dat))
           else sprintf("樣本數 N = %d。", nrow(res$dat))
  c(paste0("本研究資料分析前進行以下處理：", paste(sprintf("（%d）%s", seq_along(desc), desc), collapse = "；"), "。"), n_txt)
}

# ---------------- 清理模式用的小工具 ----------------
# 次數分配：數值、標籤、人數、百分比（含有標籤但沒有人選的數值）
freq_df <- function(x, v, meta) {
  vl <- meta$vlab[[v]]
  vals <- sort(unique(c(x[!is.na(x)], if (is.numeric(x) && !is.null(vl)) as.numeric(vl))))
  n <- vapply(vals, function(val) sum(x == val, na.rm = TRUE), 1)
  lab <- if (!is.null(vl)) names(vl)[match(as.character(vals), as.character(vl))] else rep(NA_character_, length(vals))
  data.frame(value = vals, label = ifelse(is.na(lab), "", lab), n = n, pct = n / length(x) * 100, stringsAsFactors = FALSE)
}

# 反向計分的預設範圍：數值標籤的範圍（排除疑似遺漏值代碼），沒有標籤就用資料的最小、最大值
reverse_range <- function(x, v, meta) {
  vl <- meta$vlab[[v]]
  if (!is.null(vl) && length(vl) >= 2) {
    core <- vl[!vl %in% SUSPECT_CODES]
    if (length(core) >= 2) return(range(core))
  }
  xs <- x[!is.na(x) & !x %in% SUSPECT_CODES]
  if (!length(xs)) xs <- x[!is.na(x)]
  range(xs)
}

# 疑似反向題：在合併變項裡，修正後題目與總分相關為負的題目
reverse_suspects <- function(dat, comps) {
  out <- list()
  for (cn in names(comps)) {
    items <- comps[[cn]]
    if (length(items) < 3) next
    m <- as.matrix(dat[, items, drop = FALSE])
    for (i in seq_along(items)) {
      r <- suppressWarnings(stats::cor(m[, i], rowMeans(m[, -i, drop = FALSE], na.rm = TRUE), use = "pairwise.complete.obs"))
      if (!is.na(r) && r < 0) out[[items[i]]] <- c(out[[items[i]]], sprintf("%s（r = %s）", cn, fmt(r, 2, FALSE)))
    }
  }
  out
}

# 匯出 .sav：保留變項標籤與數值標籤；變項名稱換成 SPSS 可接受的寫法
sav_name <- function(nm) {
  x <- gsub("[^[:alnum:]_.一-鿿]", "_", nm, perl = TRUE)
  x <- ifelse(grepl("^[[:alpha:]一-鿿]", x, perl = TRUE), x, paste0("v_", x))
  x <- sub("[._]+$", "", x)
  # SPSS 變項名稱最多 64 位元組（中文一字 3 位元組）
  x <- vapply(x, function(s) { while (nchar(s, "bytes") > 64) s <- substr(s, 1, nchar(s) - 1); s }, "")
  make.unique(unname(x), sep = "_")
}
write_clean_sav <- function(dat, meta, path) {
  cols <- lapply(names(dat), function(v) {
    x <- dat[[v]]
    vl <- meta$vlab[[v]]
    if (is.numeric(x) && !is.null(vl) && length(vl)) x <- haven::labelled(x, labels = vl[!duplicated(names(vl))])
    attr(x, "label") <- var_label(v, meta)
    x
  })
  names(cols) <- sav_name(names(dat))
  haven::write_sav(tibble::as_tibble(cols, .name_repair = "minimal"), path)
}
