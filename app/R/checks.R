# 資料清理檢查：只提醒，不改動資料

SUSPECT_CODES <- c(-9, -8, -7, -1, 9, 96, 97, 98, 99, 996, 997, 998, 999, 9996, 9997, 9998, 9999)

check_data <- function(dat, meta, comps = list(), skip = character()) {
  out <- list()
  add <- function(v, msg) out[[length(out) + 1]] <<- data.frame(var = v, msg = msg, stringsAsFactors = FALSE)
  n <- nrow(dat)
  vars <- setdiff(names(dat), c(names(comps), skip))

  # 受訪者編號重複
  idv <- vars[grepl("^(id|respid|resp_id|caseid|case_id|編號|受訪者編號|問卷編號|序號)$", vars, ignore.case = TRUE)]
  for (v in idv) {
    dup <- sum(duplicated(dat[[v]][!is.na(dat[[v]])]))
    if (dup > 0) add(v, sprintf("受訪者編號有 %d 筆重複", dup))
  }

  for (v in setdiff(vars, c(idv, "個體代號"))) {
    x <- dat[[v]]
    nn <- sum(!is.na(x))

    # 數字被存成文字
    if (is.character(x)) {
      xs <- trimws(x[!is.na(x) & nzchar(trimws(x))])
      if (length(xs) && mean(!is.na(suppressWarnings(as.numeric(xs)))) > .9)
        add(v, "數字被存成文字（大多數內容是數字），可能是輸入格式有問題")
      next
    }
    if (!is.numeric(x)) next

    # 遺漏比例不列為提醒，只在清理模式的變項頁面顯示有效與遺漏人數
    if (nn == 0) next
    # 沒有變異
    if (length(unique(x[!is.na(x)])) <= 1) { add(v, "所有人的答案都一樣，沒有變異"); next }

    vl <- meta$vlab[[v]]
    vals <- x[!is.na(x)]
    # 疑似遺漏值代碼
    sus <- intersect(unique(vals), SUSPECT_CODES)
    core <- vals[!vals %in% SUSPECT_CODES]
    flagged <- numeric()
    if (length(sus) && length(core)) {
      big <- sus[sus > 0 & sus > max(core) * 1.5 & sus > max(core) + 2]
      neg <- sus[sus < 0 & min(core) >= 0]
      sus <- c(big, neg)
      if (length(sus)) {
        flagged <- sus
        cnt <- vapply(sus, function(s) sum(vals == s), 1)
        lbl <- if (!is.null(vl)) names(vl)[match(sus, vl)] else rep(NA, length(sus))
        desc <- ifelse(is.na(lbl), sprintf("%g（%d 筆）", sus, cnt), sprintf("%g「%s」（%d 筆）", sus, lbl, cnt))
        add(v, sprintf("出現 %s，疑似遺漏值代碼，計算平均數時會被當成真實分數", paste(desc, collapse = "、")))
      }
    }
    # 超出數值標籤的範圍（例如量表 1–5 出現 6，或標籤 1–6 但資料是 0–5）
    if (!is.null(vl) && length(vl) >= 3) {
      rng <- range(vl[!vl %in% SUSPECT_CODES])
      bad <- sort(unique(vals[(vals < rng[1] | vals > rng[2]) & !vals %in% flagged]))
      if (length(bad) && length(bad) <= 5) {
        cnt <- vapply(bad, function(s) sum(vals == s), 1)
        add(v, sprintf("出現 %s，超出數值標籤的範圍（%g–%g），可能是未設定的遺漏值代碼，或數值標籤與資料不一致",
                       paste(sprintf("%g（%d 筆）", bad, cnt), collapse = "、"), rng[1], rng[2]))
      }
    }
  }

  # 合併變項的量尺不一致
  for (cn in names(comps)) {
    items <- comps[[cn]]
    mx <- vapply(items, function(i) {
      vl <- meta$vlab[[i]]
      if (!is.null(vl) && length(vl) >= 3) max(vl[!vl %in% SUSPECT_CODES]) else max(dat[[i]][!dat[[i]] %in% SUSPECT_CODES], na.rm = TRUE)
    }, 1)
    if (length(unique(mx)) > 1)
      add(cn, sprintf("合併的題目量尺不一致（最大值分別為 %s），直接平均可能不恰當", paste(unique(mx), collapse = "、")))
  }
  if (!length(out)) return(data.frame(var = character(), msg = character()))
  do.call(rbind, out)
}

# 放進分析的類別變項：組別人數過少
check_small_groups <- function(dat, vars, meta, threshold = 30) {
  out <- list()
  for (v in vars) {
    x <- dat[[v]]
    lv <- var_levels(x, v, meta)
    n <- vapply(lv$value, function(val) sum(as.character(x) == val, na.rm = TRUE), 1)
    small <- which(n < threshold)
    if (length(small))
      out[[length(out) + 1]] <- data.frame(var = v, msg = sprintf("「%s」只有 %s 人，當作參照組或分組時估計會不穩定",
        paste(lv$label[small], collapse = "」、「"), paste(n[small], collapse = "、")), stringsAsFactors = FALSE)
  }
  if (!length(out)) return(data.frame(var = character(), msg = character()))
  do.call(rbind, out)
}

# 放進模型後樣本流失
check_sample_loss <- function(dat, vars, w = NULL) {
  if (!length(vars)) return(data.frame(var = character(), msg = character()))
  ok <- stats::complete.cases(dat[, vars, drop = FALSE])
  if (!is.null(w)) ok <- ok & !is.na(w)
  loss <- 1 - sum(ok) / nrow(dat)
  if (loss > .20) return(data.frame(var = "（目前分析）", stringsAsFactors = FALSE,
    msg = sprintf("放進分析的變項同時有效的樣本只有 %d 人，比全體少了 %.1f%%", sum(ok), loss * 100)))
  data.frame(var = character(), msg = character())
}
