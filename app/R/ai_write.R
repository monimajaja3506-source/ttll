# 請 ChatGPT 寫分析段落：把表格轉成文字，送到 OpenAI（或相容的）Chat Completions API
# 只送出表格的標題、表頭、數字與註解，不送出原始資料。
# API 金鑰存在這台電腦的使用者設定資料夾（ai.json），沒有存的時候讀環境變數 OPENAI_API_KEY。

AI_DEFAULT <- list(key = "", model = "gpt-6.3-astra", base_url = "https://api.openai.com/v1")

ai_cfg_path <- function() file.path(tools::R_user_dir("ttll", "config"), "ai.json")

ai_cfg_load <- function() {
  cfg <- AI_DEFAULT
  f <- ai_cfg_path()
  if (file.exists(f)) {
    x <- tryCatch(jsonlite::fromJSON(f), error = function(e) list())
    for (k in names(cfg)) if (is.character(x[[k]]) && length(x[[k]]) == 1 && nzchar(x[[k]])) cfg[[k]] <- x[[k]]
  }
  cfg$src <- if (nzchar(cfg$key)) "file" else ""
  if (!nzchar(cfg$key) && nzchar(Sys.getenv("OPENAI_API_KEY"))) { cfg$key <- Sys.getenv("OPENAI_API_KEY"); cfg$src <- "env" }
  cfg
}

ai_cfg_save <- function(key, model, base_url) {
  old <- ai_cfg_load()
  cfg <- list(key = if (nzchar(trimws(key %||% ""))) trimws(key) else if (identical(old$src, "file")) old$key else "",
              model = if (nzchar(trimws(model %||% ""))) trimws(model) else AI_DEFAULT$model,
              base_url = sub("/+$", "", if (nzchar(trimws(base_url %||% ""))) trimws(base_url) else AI_DEFAULT$base_url))
  f <- ai_cfg_path(); dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  writeLines(jsonlite::toJSON(cfg, auto_unbox = TRUE, pretty = TRUE), f, useBytes = TRUE)
  ai_cfg_load()
}

ai_cfg_clear_key <- function() {
  cfg <- ai_cfg_load(); cfg$key <- ""; cfg$src <- NULL
  f <- ai_cfg_path(); dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  writeLines(jsonlite::toJSON(cfg, auto_unbox = TRUE, pretty = TRUE), f, useBytes = TRUE)
}

# 金鑰只顯示頭尾幾個字
ai_key_mask <- function(k) if (!nzchar(k)) "" else if (nchar(k) <= 10) "已設定" else paste0(substr(k, 1, 5), "…", substr(k, nchar(k) - 3, nchar(k)))

ai_strip <- function(s) {
  s <- gsub("<[^>]+>", "", s); s <- gsub("&nbsp;", " ", s, fixed = TRUE)
  s <- gsub("&lt;", "<", s, fixed = TRUE); s <- gsub("&gt;", ">", s, fixed = TRUE); s <- gsub("&amp;", "&", s, fixed = TRUE)
  gsub("[ \t]+", " ", s)
}

# 一張表 → 文字（以 | 分隔的欄位）
ai_table_text <- function(tb, no) {
  head <- paste0(trimws(item_word(tb)), " ", no, "　", ai_strip(tb$title))
  if (is_fig(tb)) return(paste0(head, "\n（這是圖，內容與前後表格相同，不必另外描述）"))
  rowtxt <- function(v) paste(ai_strip(trimws(v)), collapse = " | ")
  tops <- vapply(tb$top %||% list(), function(t) {
    v <- unlist(t$values); w <- unlist(t$widths) %||% rep(1, length(v))
    rowtxt(rep(v, times = w))
  }, "")
  body <- apply(as.matrix(tb$df), 1, rowtxt)
  paste(c(head, tops, rowtxt(tb$labels), body, ai_strip(tb$notes)), collapse = "\n")
}

ai_tables_text <- function(tabs) {
  no <- item_numbers(tabs)
  paste(vapply(seq_along(tabs), function(i) ai_table_text(tabs[[i]], no[i]), ""), collapse = "\n\n")
}

AI_VERB <- c(predict = "迴歸類結果使用「預測」的語氣（X 對 Y 具有顯著的正向預測力），不要使用「影響」等因果用語。",
             assoc = "迴歸類結果使用「關聯」的語氣（X 與 Y 具有顯著的正向關聯），不要使用「預測」「影響」等用語。",
             effect = "迴歸類結果可以使用「影響」的語氣（X 對 Y 具有顯著的正向影響）。")

ai_prompt <- function(tabs, hyp = "", verb = "predict", en = FALSE) {
  sys <- if (en) paste(
    "You help social-science researchers write the Results section of a thesis or journal article.",
    "Write results paragraphs in English based only on the statistical tables the user provides. Rules:",
    "1. Use only numbers that appear in the tables; never compute new numbers or invent any. Keep the decimals as shown.",
    "2. Report statistics in APA 7th edition style, e.g., t(98) = 2.31, p = .023.",
    "3. Write one paragraph per table: start by stating the purpose of the analysis and the table number (e.g., \"As shown in Table 3\"), then describe the main findings. Report non-significant results honestly.",
    "4. For regression-type results, use the language of prediction or association, not causal effects, unless the user's hypotheses say otherwise.",
    "5. Do not go beyond the tables: no theoretical implications, no recommendations, no bullet points, no headings, no Markdown.",
    "6. If the user gives hypotheses, state in the relevant paragraph whether each is supported.",
    sep = "\n")
  else paste(
    "你是協助社會科學研究者撰寫論文「研究結果」章節的助手。",
    "請只根據使用者提供的統計表格，用臺灣學術寫作習慣的繁體中文撰寫可以直接放進論文的結果段落。規則：",
    "1. 只能使用表格中出現的數字，不可以自行計算新的數字或編造任何數字；數字照表格中的小數位數呈現。",
    "2. 統計量依 APA 第 7 版格式報告，例如 t(98) = 2.31, p = .023。",
    "3. 每張表寫一段：先說明分析目的與對應的表號（例如「如表 3 所示」），再描述主要發現；不顯著的結果也要如實說明。",
    paste0("4. ", AI_VERB[[verb]] %||% AI_VERB[["predict"]]),
    "5. 不要做表格以外的推論，不要寫理論意涵或研究建議，不要條列、不要加標題、不要使用 Markdown 符號。",
    "6. 如果使用者提供研究假設，請在對應的段落說明假設是否獲得支持。",
    sep = "\n")
  hyp <- trimws(hyp %||% "")
  usr <- paste0(if (nzchar(hyp)) paste0(if (en) "Research questions / hypotheses:\n" else "研究問題或假設：\n", hyp, "\n\n") else "",
                if (en) "Tables:\n\n" else "統計表格：\n\n", ai_tables_text(tabs))
  list(system = sys, user = usr)
}

# 呼叫 Chat Completions；回傳文字，失敗時 stop() 並附上中文說明
ai_call <- function(cfg, prompt, timeout = 180) {
  if (!nzchar(cfg$key)) stop("還沒有設定 API 金鑰。請在「API 設定」貼上金鑰後按「儲存設定」。")
  if (!requireNamespace("curl", quietly = TRUE)) stop("缺少 curl 套件，無法連線。")
  body <- jsonlite::toJSON(list(model = cfg$model,
                                messages = list(list(role = "system", content = prompt$system),
                                                list(role = "user", content = prompt$user))),
                           auto_unbox = TRUE)
  h <- curl::new_handle()
  curl::handle_setheaders(h, "Content-Type" = "application/json", "Authorization" = paste("Bearer", cfg$key))
  curl::handle_setopt(h, post = TRUE, postfields = enc2utf8(as.character(body)), timeout = timeout, connecttimeout = 20)
  res <- tryCatch(curl::curl_fetch_memory(paste0(cfg$base_url, "/chat/completions"), handle = h),
                  error = function(e) stop("無法連線到 API（", conditionMessage(e), "）。請確認網路連線與 API 網址。"))
  txt <- rawToChar(res$content); Encoding(txt) <- "UTF-8"
  js <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) NULL)
  if (res$status_code != 200) {
    msg <- js$error$message %||% substr(txt, 1, 300)
    hint <- switch(as.character(res$status_code),
      "401" = "金鑰無效或已失效。", "403" = "這個金鑰沒有使用此模型的權限。", "404" = "找不到模型或 API 網址有誤。",
      "429" = "已達使用上限或帳戶額度不足。", "")
    stop(sprintf("API 回傳錯誤（%d）。%s%s", res$status_code, hint, msg))
  }
  out <- js$choices[[1]]$message$content
  if (!is.character(out) || !nzchar(trimws(out))) stop("API 沒有回傳內容，請再試一次。")
  trimws(out)
}
