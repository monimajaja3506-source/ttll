# 共用工具：數字格式、變項標籤、類別處理、加權統計

# ---- 數字格式 ----
# lead0 = FALSE：依 APA 省略小數點前的 0（用於不會超過 1 的數值）
fmt <- function(x, d = 3, lead0 = TRUE) {
  out <- ifelse(is.na(x) | !is.finite(x), "", formatC(round(x, d), format = "f", digits = d))
  out <- sub("^-(0\\.0*)$", "\\1", out)          # 避免出現 -0.000
  if (!lead0) out <- sub("^(-?)0\\.", "\\1.", out)
  out
}

stars <- function(p, marginal = FALSE) {
  marginal <- isTRUE(marginal)
  ifelse(is.na(p), "",
    ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*",
      ifelse(marginal & p < .1, "#", "")))))
}

star_note <- function(marginal = FALSE) {
  s <- "*<i>p</i> < .05. **<i>p</i> < .01. ***<i>p</i> < .001."
  if (isTRUE(marginal)) s <- paste("#<i>p</i> < .10.", s)
  s
}

zh_num <- function(i) {
  if (identical(cur_lang(), "en")) return(as.character(i))
  n <- c("一", "二", "三", "四", "五", "六", "七", "八", "九", "十",
         "十一", "十二", "十三", "十四", "十五", "十六", "十七", "十八", "十九", "二十")
  ifelse(i <= length(n), n[pmin(i, length(n))], as.character(i))
}

# ---- 變項標籤 ----
var_label <- function(v, meta) {
  lab <- meta$label[[v]]
  if (is.null(lab) || is.na(lab) || !nzchar(trimws(lab))) v else lab
}

# 清單上顯示的文字：「a1 性別」
var_display <- function(v, meta, n = NULL) {
  lab <- meta$label[[v]]
  if (is.null(lab) || is.na(lab) || !nzchar(trimws(lab)) || identical(lab, v)) return(v)
  # 沒有標籤的題目反向計分後，標籤是「A（反向）」：直接顯示，不要變成「A A（反向）」
  if (startsWith(lab, paste0(v, "（"))) return(lab)
  if (!is.null(n) && nchar(lab) > n) lab <- paste0(substr(lab, 1, n), "…")
  paste(v, lab)
}

# 類別變項的各組數值與標籤
var_levels <- function(x, v, meta) {
  vals <- sort(unique(x[!is.na(x)]))
  vl <- meta$vlab[[v]]
  labs <- as.character(vals)
  if (!is.null(vl) && length(vl)) {
    m <- match(as.character(vals), as.character(vl))
    labs[!is.na(m)] <- names(vl)[m[!is.na(m)]]
  }
  data.frame(value = as.character(vals), label = labs, stringsAsFactors = FALSE)
}

level_label <- function(value, v, x, meta) {
  lv <- var_levels(x, v, meta)
  lab <- lv$label[match(as.character(value), lv$value)]
  ifelse(is.na(lab), as.character(value), lab)
}

# 預設是否當作類別變項
default_is_cat <- function(x, v, meta, comps) {
  if (v %in% names(comps)) return(FALSE)
  if (is.character(x) || is.factor(x)) return(TRUE)
  nu <- length(unique(x[!is.na(x)]))
  if (nu <= 2) return(TRUE)
  has_vl <- !is.null(meta$vlab[[v]]) && length(meta$vlab[[v]]) > 0
  has_vl && nu <= 8 && length(meta$vlab[[v]]) <= 8 && !looks_likert(meta$vlab[[v]])
}

# 預設尺度："cont" 連續、"ord" 順序、"cat" 類別（名目）
# 類別：文字、二分、少數帶標籤且不像量表的選項；順序：李克特題或少數有序整數；其餘為連續
default_mlevel <- function(x, v, meta, comps) {
  if (v %in% names(comps)) return("cont")
  if (default_is_cat(x, v, meta, comps)) return("cat")
  if (!is.numeric(x)) return("cont")
  ux <- unique(x[!is.na(x)]); nu <- length(ux)
  has_vl <- !is.null(meta$vlab[[v]]) && length(meta$vlab[[v]]) > 0
  if (all(ux == round(ux)) && ((has_vl && nu <= 11) || nu <= 7)) "ord" else "cont"
}
MLEVEL_LAB <- c(cont = "連續", ord = "順序", cat = "類別")

# 合併變項盒子 → 可用的合併變項（名稱 = 題目）與每個盒子的狀態訊息
# 有名稱、名稱不重複、至少 2 題且都是數字，才會成為可分析的合併變項
boxes_eval <- function(boxes, dat) {
  comps <- list(); st <- list()
  for (b in boxes) {
    nm <- trimws(b$name %||% ""); items <- intersect(unique(unlist(b$items)), names(dat))
    msg <- if (!nzchar(nm)) "請先取名字"
      else if (nm %in% names(dat)) "名稱和資料裡的變項重複，請換一個"
      else if (nm %in% names(comps)) "名稱和其他合併變項重複，請換一個"
      else if (length(items) < 2) sprintf("至少要 2 題（目前 %d 題）", length(items))
      else if (!all(vapply(dat[items], is.numeric, logical(1)))) "裡面有不是數字的題目"
      else NULL
    if (is.null(msg)) comps[[nm]] <- items
    st[[as.character(b$id)]] <- list(ok = is.null(msg), msg = msg, n = length(items),
      alpha = if (is.null(msg)) cronbach_alpha(as.matrix(dat[, items])) else NA)
  }
  list(comps = comps, status = st)
}

# 看起來像李克特量表的數值標籤（同意、滿意等）
looks_likert <- function(vl) {
  # 4 個以上有順序的選項（同意、滿意、擔心、頻率等）通常當作連續變項
  # 3 個標籤時，要有程度用語（非常、很、有點…）才算，例如「非常不喜歡、不喜歡、喜歡」
  (length(vl) >= 4 || (length(vl) == 3 && any(grepl("非常|很|有點|有些|一些|完全|極|very|somewhat", names(vl), ignore.case = TRUE)))) &&
    any(grepl(paste0("同意|滿意|符合|信任|重要|頻繁|經常|從不|從未|從來|總是|很少|有時|不常|數次|",
    "好|擔心|放心|可靠|相信|幫助|困擾|興趣|增加|減少|應該|有利|不利|判別|喜歡|支持|反對|可能|信心|優勢|",
    "agree|satisf|often|never|always|likely|confiden"), names(vl), ignore.case = TRUE)) &&
    !any(grepl("受益|投給|泛藍|泛綠", names(vl)))
}

# ---- 加權統計 ----
w_or_1 <- function(w, n) if (is.null(w)) rep(1, n) else w

wmean <- function(x, w = NULL) {
  w <- w_or_1(w, length(x)); ok <- !is.na(x) & !is.na(w)
  sum(w[ok] * x[ok]) / sum(w[ok])
}

wsd <- function(x, w = NULL) {
  w <- w_or_1(w, length(x)); ok <- !is.na(x) & !is.na(w)
  x <- x[ok]; w <- w[ok]; n <- length(x)
  if (n < 2) return(NA_real_)
  m <- sum(w * x) / sum(w)
  sqrt(sum(w * (x - m)^2) / sum(w) * n / (n - 1))
}

# 依類別型態把變項轉成虛擬變項欄位
# type = "cont" 或參照組的數值（字串）
expand_var <- function(x, v, type, meta) {
  if (identical(type, "cont") || is.null(type)) {
    out <- data.frame(as.numeric(x)); names(out) <- v
    return(list(X = out, rows = data.frame(key = v, label = var_label(v, meta), header = FALSE, stringsAsFactors = FALSE)))
  }
  lv <- var_levels(x, v, meta)
  others <- lv[lv$value != type, , drop = FALSE]
  ref_lab <- lv$label[lv$value == type]
  if (!length(ref_lab)) ref_lab <- type
  cols <- lapply(others$value, function(val) ifelse(is.na(x), NA, as.numeric(as.character(x) == val)))
  X <- as.data.frame(cols); names(X) <- paste0(v, "::", others$value)
  if (nrow(others) == 1) {
    rows <- data.frame(key = names(X), label = sprintf(T_("%s（%s=0）"), var_label(v, meta), ref_lab),
                       header = FALSE, stringsAsFactors = FALSE)
  } else {
    rows <- rbind(
      data.frame(key = paste0(v, "::header"), label = sprintf(T_("%s（%s=0）"), var_label(v, meta), ref_lab),
                 header = TRUE, stringsAsFactors = FALSE),
      data.frame(key = names(X), label = paste0(T_("　"), others$label), header = FALSE, stringsAsFactors = FALSE))
  }
  list(X = X, rows = rows)
}

# ---- 信度、因素分析 ----
cronbach_alpha <- function(m) {
  m <- m[stats::complete.cases(m), , drop = FALSE]
  k <- ncol(m)
  if (k < 2 || nrow(m) < 3) return(NA_real_)
  k / (k - 1) * (1 - sum(apply(m, 2, stats::var)) / stats::var(rowSums(m)))
}

# McDonald's ω（總分 ω）：單因素模型（最大概似法）的未標準化負荷量
#   ω = (Σλ)² / [(Σλ)² + Σθ]（McDonald, 1999；與 JASP、jamovi 的單因素 ω 相同）
# 兩題時單因素模型無法識別，回傳 NA
mcdonald_omega <- function(m) {
  m <- m[stats::complete.cases(m), , drop = FALSE]
  storage.mode(m) <- "double"
  if (ncol(m) < 3 || nrow(m) <= ncol(m) + 1) return(NA_real_)
  S <- stats::cov(m)
  if (any(diag(S) <= 0)) return(NA_real_)
  fa <- tryCatch(stats::factanal(covmat = S, factors = 1, n.obs = nrow(m)), error = function(e) NULL)
  if (is.null(fa)) return(NA_real_)
  sdv <- sqrt(diag(S)); lam <- as.vector(fa$loadings) * sdv; th <- fa$uniquenesses * sdv^2
  sum(lam)^2 / (sum(lam)^2 + sum(th))
}

efa_one <- function(m) {
  m <- m[stats::complete.cases(m), , drop = FALSE]
  n <- nrow(m); p <- ncol(m)
  R <- stats::cor(m)
  e <- eigen(R, symmetric = TRUE)
  load <- e$vectors[, 1] * sqrt(e$values[1])
  if (sum(load) < 0) load <- -load
  Rinv <- tryCatch(solve(R), error = function(err) NULL)
  kmo <- NA; bart <- NA; bart_p <- NA
  if (!is.null(Rinv)) {
    pc <- -Rinv / sqrt(outer(diag(Rinv), diag(Rinv)))
    off <- row(R) != col(R)
    kmo <- sum(R[off]^2) / (sum(R[off]^2) + sum(pc[off]^2))
    bart <- -(n - 1 - (2 * p + 5) / 6) * log(det(R))
    bart_p <- stats::pchisq(bart, p * (p - 1) / 2, lower.tail = FALSE)
  }
  list(loadings = load, h2 = load^2, var_pct = e$values[1] / p * 100,
       n_eigen1 = sum(e$values > 1), kmo = kmo, bart = bart, bart_df = p * (p - 1) / 2,
       bart_p = bart_p, n = n)
}
