# 讀取 .sav / .csv，整理成「資料 + 標籤」

read_any <- function(path, name = basename(path), sheet = NULL) {
  ext <- tolower(tools::file_ext(name))
  if (ext == "sav") return(read_sav_labelled(path))
  if (ext %in% c("csv", "txt")) return(read_csv_any(path))
  if (ext %in% c("xls", "xlsx")) return(read_excel_any(path, sheet))
  stop("只支援 .sav、.csv、.xls、.xlsx 檔")
}

# Excel 的工作表名稱（多個工作表時讓使用者選）
excel_sheets <- function(path) readxl::excel_sheets(path)

# 讀 Excel：第一列是變項名稱、空白格是遺漏值；
# 文字欄位若大多是數字就轉成數字，若是少數幾種文字（例如「男」「女」）就轉成 1、2…並加上數值標籤
read_excel_any <- function(path, sheet = NULL) {
  raw <- readxl::read_excel(path, sheet = sheet %||% 1, guess_max = 100000, na = c("", "NA", "#N/A"), .name_repair = "minimal")
  nm <- trimws(names(raw)); nm[!nzchar(nm)] <- paste0("V", which(!nzchar(nm)))
  names(raw) <- make.unique(nm, sep = "_")
  vlab <- list(); n <- nrow(raw)
  dat <- lapply(names(raw), function(v) {
    x <- raw[[v]]
    if (inherits(x, c("POSIXct", "Date"))) return(as.character(x))
    if (is.logical(x)) return(as.numeric(x))
    if (is.numeric(x)) return(as.numeric(x))
    x <- trimws(as.character(x)); x[!nzchar(x)] <- NA
    xs <- x[!is.na(x)]
    if (!length(xs)) return(rep(NA_real_, n))
    num <- suppressWarnings(as.numeric(xs))
    if (mean(!is.na(num)) > .9) return(suppressWarnings(as.numeric(x)))
    u <- unique(xs)
    if (length(u) <= 20 && length(u) <= max(2, .5 * length(xs))) {
      codes <- seq_along(u)
      vlab[[v]] <<- stats::setNames(as.numeric(codes), u)
      return(as.numeric(match(x, u)))
    }
    x
  })
  names(dat) <- names(raw)
  list(dat = as.data.frame(dat, check.names = FALSE, stringsAsFactors = FALSE),
       meta = list(label = list(), vlab = vlab))
}

read_sav_labelled <- function(path) {
  raw <- haven::read_sav(path)   # 使用者自訂遺漏值會轉成 NA
  label <- list(); vlab <- list()
  dat <- lapply(names(raw), function(v) {
    x <- raw[[v]]
    lb <- attr(x, "label", exact = TRUE)
    # 少數檔案的說明文字有好幾段（存檔時出錯），無法使用，當作沒有說明
    if (length(lb) == 1 && !is.na(lb)) label[[v]] <<- clean_label(as.character(lb), v)
    vl <- attr(x, "labels", exact = TRUE)
    if (!is.null(vl) && is.numeric(vl)) vlab[[v]] <<- stats::setNames(as.numeric(vl), names(vl))
    if (is.numeric(x)) as.numeric(haven::zap_labels(x)) else as.character(haven::zap_labels(x))
  })
  names(dat) <- names(raw)
  list(dat = as.data.frame(dat, check.names = FALSE, stringsAsFactors = FALSE),
       meta = list(label = label, vlab = vlab))
}

# 去掉標籤開頭重複的變項名稱（例如「agegp 年齡分組」）與題號（例如「A1.性別」「C36c.」）
clean_label <- function(lb, v) {
  lb <- trimws(lb)
  if (startsWith(tolower(lb), paste0(tolower(v), " "))) lb <- trimws(substring(lb, nchar(v) + 2))
  out <- sub("^[A-Za-z]{1,3}[0-9]+[A-Za-z]?[0-9]*[.．、:：]\\s*", "", lb)
  if (nzchar(out)) out else lb
}

read_csv_any <- function(path) {
  bytes <- readBin(path, "raw", n = min(file.size(path), 200000))
  enc <- if (validUTF8(rawToChar(bytes[bytes != as.raw(0)]))) "UTF-8-BOM" else "CP950"
  dat <- utils::read.csv(path, fileEncoding = enc, check.names = FALSE, stringsAsFactors = FALSE,
                         na.strings = c("", "NA", "#N/A"))
  names(dat) <- sub("^﻿", "", names(dat))
  list(dat = dat, meta = list(label = list(), vlab = list()))
}
