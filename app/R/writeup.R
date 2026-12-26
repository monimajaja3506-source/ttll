# 結果段落的寫法範例（每張表下方的「寫法範例」框；Word 報告可選擇一併輸出）
#
# 句型參考使用者提供的範例論文（李俊達等）：「模型結果顯示，管理支持對減訟的執行功效具有顯著的正向影響（β = .78, p < .001）」、
# 「平均而言……屬於中間偏高的同意程度（平均數 6.44、標準差 0.95）」；統計量依 APA 第 7 版：斜體、等號前後空格、p 值寫實際數值。
# 原則：顯著的結果逐一寫；不顯著的合併成一句帶過。{TAB} 在顯示時換成表號。

wu_en <- function() identical(cur_lang(), "en")

# 統計量：<i>p</i> = .012／<i>p</i> < .001
wu_p <- function(p) p_txt(p)
wu_sig <- function(p) isTRUE(!is.na(p) && p < .05)

# 列舉：A、B 與 C／A, B, and C
wu_and <- function(x) {
  x <- x[nzchar(x)]; n <- length(x)
  if (!n) return("")
  if (n == 1) return(x)
  if (wu_en()) { if (n == 2) paste(x, collapse = " and ") else paste0(paste(x[-n], collapse = ", "), ", and ", x[n]) }
  else paste0(paste(x[-n], collapse = "、"), "與", x[n])
}
# 太多時只列前幾個
wu_some <- function(x, k = 6) if (length(x) > k) paste0(wu_and(x[seq_len(k)]), T_("等")) else wu_and(x)

wu_dir <- function(b) if (isTRUE(b < 0)) T_("負向") else T_("正向")

# 迴歸類的用語：影響（因果語氣）／預測（預設）／關聯（橫斷面資料最保守）
# 由 compute_tables 依「表格選項」設定 options(tt.wu_verb)
wu_verb <- function() { v <- getOption("tt.wu_verb", "predict"); if (v %in% c("effect", "predict", "assoc")) v else "predict" }
# 顯著：X 對 Y 具有顯著的正向影響（stat）
wu_eff <- function(x, y, b, stat) switch(wu_verb(),
  effect = sprintf(T_("%s對%s具有顯著的%s影響（%s）"), x, y, wu_dir(b), stat),
  predict = sprintf(T_("%s對%s具有顯著的%s預測力（%s）"), x, y, wu_dir(b), stat),
  assoc = sprintf(T_("%s與%s具有顯著的%s關聯（%s）"), x, y, wu_dir(b), stat))
# 全部不顯著：X、Z 對 Y 的影響皆未達顯著。（y 為空字串時不提依變項）
wu_eff_none <- function(xs, y = "") {
  if (!nzchar(y)) return(switch(wu_verb(), effect = T_("各自變項的影響皆未達顯著。"), predict = T_("各自變項的預測力皆未達顯著。"),
                                assoc = T_("各自變項的關聯皆未達顯著。")))
  switch(wu_verb(),
    effect = sprintf(T_("%s對%s的影響皆未達顯著。"), xs, y),
    predict = sprintf(T_("%s對%s的預測力皆未達顯著。"), xs, y),
    assoc = sprintf(T_("%s與%s的關聯皆未達顯著。"), xs, y))
}
# 其餘不顯著：X、Z 的影響則未達顯著。
wu_eff_rest <- function(xs) switch(wu_verb(),
  effect = sprintf(T_("%s的影響則未達顯著。"), xs),
  predict = sprintf(T_("%s的預測力則未達顯著。"), xs),
  assoc = sprintf(T_("%s的關聯則未達顯著。"), xs))
wu_range <- function(x, d, lead0 = FALSE) {
  x <- x[is.finite(x)]
  if (!length(x)) return("")
  if (length(x) == 1 || diff(range(x)) < 10^-d / 2) return(sprintf(T_("為 %s"), fmt(x[1], d, lead0)))
  sprintf(T_("介於 %s 至 %s"), fmt(min(x), d, lead0), fmt(max(x), d, lead0))
}
# 李克特量表平均數的描述（以觀察到的最小、最大可能值判斷位置）
wu_level <- function(m, lo, hi) {
  if (!all(is.finite(c(m, lo, hi))) || hi - lo < 2 || hi - lo > 10) return("")
  pos <- (m - lo) / (hi - lo)
  if (pos >= .75) T_("偏高") else if (pos >= .55) T_("中間偏高") else if (pos > .45) T_("中等") else if (pos > .25) T_("中間偏低") else T_("偏低")
}
wu_r_size <- function(r) { a <- abs(r); if (a >= .7) T_("高度") else if (a >= .3) T_("中度") else T_("低度") }

# 段落中的變項名稱：較長或含標點的題目文字加上引號（「…」／"…"）
wu_q <- function(s) ifelse(nchar(s) > 6 | grepl("[，,：:；;。？?、 ]", s), if (wu_en()) sprintf("\"%s\"", s) else sprintf("「%s」", s), s)
wu_lab <- function(v, ctx) wu_q(var_label(v, ctx$meta))

# 信賴區間：[0.12, 0.45]；expo = TRUE 時轉成勝算比
ci_txt <- function(lo, hi, d, expo = FALSE) {
  if (expo) { lo <- exp(lo); hi <- exp(hi) }
  if (!length(lo) || !is.finite(lo) || !is.finite(hi)) "" else sprintf("[%s, %s]", fmt(lo, d), fmt(hi, d))
}
wu_msd <- function(m, s, d) sprintf("<i>M</i> = %s, <i>SD</i> = %s", fmt(m, d), fmt(s, d))
# 一句話結尾的句號
wu_end <- function(s) if (wu_en()) paste0(s, ".") else paste0(s, "。")
wu_par <- function(...) { s <- c(...); s <- s[nzchar(s)]; if (!length(s)) "" else paste(s, collapse = if (wu_en()) " " else "") }
