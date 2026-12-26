# 表格語言：中文（預設）或英文
# 表格裡的中文字串都包在 T_() 裡；計算表格時用 with_lang() 設定語言，英文時查 EN_DICT（在 i18n_en*.R）
# sprintf 的格式字串翻譯時保留相同的 %s／%d，所以動態句子也能翻譯；查不到的字串維持原文

.LANG <- new.env()
.LANG$cur <- "zh"
if (!exists("EN_DICT")) EN_DICT <- character()

T_ <- function(s) {
  if (!identical(.LANG$cur, "en") || !length(s)) return(s)
  v <- EN_DICT[s]
  out <- ifelse(is.na(v), s, v)
  names(out) <- names(s)
  out
}

with_lang <- function(lang, expr) {
  old <- .LANG$cur
  .LANG$cur <- if (identical(lang, "en")) "en" else "zh"
  on.exit(.LANG$cur <- old)
  expr
}

cur_lang <- function() .LANG$cur

# 英文表格裡殘留的中文（開發時檢查用）
cjk_left <- function(items) {
  s <- unlist(lapply(items, function(x) c(x$title, x$labels, unlist(x$df), x$notes)))
  unique(s[grepl("[一-鿿]", s)])
}

# 英文表格用的標籤：變項名稱用英文名稱（沒填時用變項代號），數值標籤用英文（沒填時用數值）；合併變項沒填時沿用原名
en_meta <- function(m, en, vars, comps) {
  lab <- list(); vl <- list()
  for (v in vars) {
    if (!is.null(en$label[[v]])) lab[[v]] <- en$label[[v]]
    else if (v %in% names(comps)) lab[[v]] <- m$label[[v]] %||% v
    o <- m$vlab[[v]]
    if (length(o)) {
      e <- en$vlab[[v]]; nm <- as.character(o)
      if (length(e)) { k <- match(as.numeric(o), as.numeric(e)); nm[!is.na(k)] <- names(e)[k[!is.na(k)]] }
      vl[[v]] <- stats::setNames(o, nm)
    }
  }
  m$label <- lab; m$vlab <- vl
  m
}