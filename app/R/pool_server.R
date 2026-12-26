# 合併各年檔案的畫面：選檔案 → 填年度 → 比對題目（勾選、自己配對）→ 合併
# done(x, name)：合併完成後由 app.R 放進目前的資料

pool_key <- function(r) paste(ifelse(is.na(r$vars), "-", r$vars), collapse = "|")
pool_default_on <- function(r) identical(r$status, "ok") || isTRUE(r$manual) || isTRUE(r$auto)

pool_match_ui <- function(rows, years, on) {
  esc <- function(s) htmltools::htmlEscape(s %||% "")
  key <- vapply(rows, pool_key, ""); st <- vapply(rows, `[[`, "", "status")
  tb <- function(idx, full) {
    if (!length(idx)) return("<div class='hint'>沒有這一類的題目。</div>")
    tr <- vapply(idx, function(i) { r <- rows[[i]]
      cells <- vapply(seq_along(years), function(f) if (is.na(r$vars[f])) "<td class='pl-no'>—</td>" else
        sprintf("<td><b>%s</b>%s</td>", esc(r$vars[f]), if (full && nzchar(r$texts[f])) paste0("<br>", esc(r$texts[f])) else ""), "")
      nt <- c(if (isTRUE(r$manual)) "自己配對的題目", r$warn, r$info)
      sprintf("<tr data-t='%s'><td><input type='checkbox' class='pl-ck' value='%s'%s></td><td>%s</td>%s<td class='pl-w'>%s</td></tr>",
              esc(tolower(paste(c(r$label, r$vars, r$texts), collapse = " "))), esc(key[i]), if (key[i] %in% on) " checked" else "",
              esc(r$label), paste(cells, collapse = ""), paste(esc(nt), collapse = "；")) }, "")
    sprintf("<table class='pl-tab'><thead><tr><th><input type='checkbox' title='全選／全不選這一組' onclick=\"$(this).closest('table').find('tbody tr:visible .pl-ck').prop('checked', this.checked)\"></th><th>題目</th>%s<th>提醒</th></tr></thead><tbody>%s</tbody></table>",
            paste(sprintf("<th>%s</th>", pool_yl(years)), collapse = ""), paste(tr, collapse = ""))
  }
  sec <- function(s, title, hint, open, full) { idx <- which(st == s)
    # 自己配對的、已先勾選的權數與背景變項排在前面
    idx <- idx[order(!vapply(rows[idx], function(r) isTRUE(r$manual), NA), !vapply(rows[idx], function(r) isTRUE(r$auto), NA))]
    tags$details(class = "pl-sec", open = if (open) NA else NULL, tags$summary(sprintf("%s（%d 題）", title, length(idx))), div(class = "hint", hint), HTML(tb(idx, full))) }
  tagList(
    sec("check", "需要你確認", "題目文字、選項或題號在各年之間有出入。請看各年的題目和提醒，確認問的是同一件事再勾選。權數和背景變項若名稱與選項都相同、只有說明文字不同，已先勾選並排在最前面。", TRUE, TRUE),
    sec("ok", "各年相同，已自動勾選", "題目文字和選項在各年一致（代碼不同的已依選項文字統一）。不需要的可以取消。", FALSE, FALSE),
    sec("part", "只有部分年度有", "勾選後，沒有這一題的年度會是遺漏值，不能比較所有年度。", FALSE, TRUE))
}
# 送出目前勾選的題目
pool_js <- function(id) sprintf("Shiny.setInputValue('%s', {k: $('.pl-ck:checked').map(function(){return this.value;}).get(), t: Date.now()}, {priority:'event'})", id)

pool_server <- function(input, output, session, done) {
  st <- reactiveValues(files = NULL, names = NULL, use = NULL, ids = NULL, ck = NULL, rows = NULL, years = NULL, on = character(), map = NULL, yinit = NULL)
  same <- function() identical(input$pool_type, "same")
  warn <- function(s) showNotification(s, type = "warning", duration = 8)

  observeEvent(input$pool_open, {
    st$files <- NULL; st$use <- NULL; st$ids <- NULL; st$ck <- NULL; st$names <- NULL; st$rows <- NULL; st$yinit <- NULL
    showModal(modalDialog(title = tagList(icon("layer-group"), " 合併各年檔案"), size = "l", easyClose = FALSE,
      radioButtons("pool_type", "這些檔案是", c("每年訪問不同的人（比較各年的變化）" = "diff", "同一批人的各波追蹤（分析同一個人前後的變化）" = "same"), "diff", width = "100%"),
      div(class = "hint box", "程式會依題目文字找出各檔相同的題目，並把選項代碼統一，合併成一份有「年度」或「波次」欄的資料。", tags$br(),
          "追蹤資料會再用個體代號把同一個人的各波資料對起來，合併後切換到「追蹤資料總覽」。"),
      fileInput("pool_files", "加入各年的檔案（放在不同資料夾時，可以分次加入）", multiple = TRUE, accept = c(".sav", ".csv", ".xls", ".xlsx"),
                buttonLabel = "選擇檔案", placeholder = "例如 data113.sav、data114.sav", width = "100%"),
      uiOutput("pool_list"),
      footer = tagList(modalButton("取消"), actionButton("pool_scan", "比對題目", class = "btn-primary"))))
  })
  observeEvent(input$pool_files, {
    f <- input$pool_files; L <- list(); nm <- character()
    withProgress(message = "正在讀取檔案…", value = .1, for (i in seq_len(nrow(f))) {
      x <- tryCatch(read_any(f$datapath[i], f$name[i]), error = function(e) e)
      if (inherits(x, "error")) showNotification(sprintf("「%s」讀取失敗：%s", f$name[i], conditionMessage(x)), type = "error", duration = 10)
      else { L <- c(L, list(x)); nm <- c(nm, f$name[i]) }
      incProgress(.8 / nrow(f))
    })
    # 分次加入：保留已填的年度
    old <- lapply(seq_along(st$files), function(i) input[[paste0("pool_y", i)]] %||% NA)
    st$yinit <- c(as.numeric(unlist(old)), vapply(nm, pool_guess_year, 0, wave = same())); st$files <- c(st$files, L); st$names <- c(st$names, nm)
  })
  output$pool_list <- renderUI({
    req(length(st$files) > 0)
    ids <- if (same()) tryCatch(pool_guess_id(st$files), error = function(e) NULL)
    tagList(div(class = "sub-title", if (same()) "確認波次與個體代號" else "確認年度"),
      div(class = "hint", if (same()) "填年度（例如 2020）或第幾波（1、2、3）。各波間隔不相等時請填年度。同一波分成兩個檔案時，填相同的數字。個體代號由程式依重疊的人數判斷，請檢查。" else "年度由檔名判斷，請檢查。可用民國年或西元年，但要一致。"),
      lapply(seq_along(st$files), function(i) { y <- isolate(st$yinit)[i]
        div(class = "pl-file", div(class = "pl-fn", sprintf("%s：%s 人、%s 個變項", st$names[i], format(nrow(st$files[[i]]$dat), big.mark = ","), format(ncol(st$files[[i]]$dat), big.mark = ","))),
            numericInput(paste0("pool_y", i), NULL, if (is.na(y)) NULL else y, width = "110px"),
            if (same()) selectizeInput(paste0("pool_id", i), NULL, c("選擇個體代號" = "", names(st$files[[i]]$dat)), if (length(ids) >= i && !is.na(ids[i])) ids[i] else "", width = "170px"),
            tags$button(type = "button", class = "btn btn-xs", title = "移除這個檔案", onclick = sprintf("Shiny.setInputValue('pool_rm', %d, {priority:'event'})", i), "×")) }))
  })
  observeEvent(input$pool_rm, {
    i <- as.integer(input$pool_rm); req(i <= length(st$files))
    st$yinit <- vapply(seq_along(st$files), function(k) as.numeric(input[[paste0("pool_y", k)]] %||% NA), 0)[-i]
    st$files <- st$files[-i]; st$names <- st$names[-i]
  })
  observeEvent(input$pool_scan, {
    K <- length(st$files)
    if (K < 2) return(warn("請至少選擇兩個年度的檔案。"))
    y <- vapply(seq_len(K), function(i) as.numeric(input[[paste0("pool_y", i)]] %||% NA), 0)
    pn <- same(); st$ids <- NULL; st$ck <- NULL
    if (anyNA(y)) return(warn(if (pn) "請填寫每個檔案的年度或波次。" else "請填寫每個檔案的年度。"))
    if (!pn && anyDuplicated(y)) return(warn("有兩個檔案的年度相同，請修改。"))
    if (length(unique(y)) < 2) return(warn("至少需要兩個不同的年度或波次。"))
    if (any(y < 60) && any(y >= 60)) return(warn("年度和波次混用了，請統一。"))
    if (any(y >= 1900) && any(y < 1000)) return(warn("年度混用了民國年和西元年，請統一。"))
    o <- order(y); fl <- st$files[o]; yy <- y[o]
    if (pn) {
      ids <- vapply(seq_len(K), function(i) input[[paste0("pool_id", i)]] %||% "", "")[o]
      if (!all(nzchar(ids))) return(warn("請選擇每個檔案的個體代號。"))
      ck <- pool_check_id(fl, yy, ids)
      if (length(ck$dup)) return(warn(sprintf("%s的「個體代號」有重複的值，同一波每個人只能有一列。請換一個變項。", paste(pool_yl(ck$dup), collapse = "、"))))
      if (!any(ck$prev > 0) && ck$both == 0) return(warn("各檔的個體代號沒有任何相同的值，對不到同一個人。請確認選對變項；有些調查在不同波用不同的編碼方式，要先統一。"))
      for (k in rev(which(duplicated(yy)))) { fl[[k - 1]] <- pool_stack(fl[[k - 1]], fl[[k]], ids[k - 1], ids[k]); fl <- fl[-k]; ids <- ids[-k]; yy <- yy[-k] }
      st$ids <- ids; st$ck <- ck
    }
    st$use <- fl; st$years <- yy
    rows <- tryCatch(withProgress(message = "正在比對各年的題目…", value = .3, pool_scan(st$use, st$years)), error = function(e) e)
    if (inherits(rows, "error")) return(showNotification(paste("比對失敗：", conditionMessage(rows)), type = "error", duration = 10))
    if (!length(rows)) return(warn("找不到各年共同的題目。"))
    st$rows <- rows; st$on <- vapply(rows[vapply(rows, pool_default_on, NA)], pool_key, ""); show_match()
  })
  show_match <- function() {
    yrs <- st$years; K <- length(yrs)
    sel <- lapply(seq_len(K), function(f) { x <- st$use[[f]]; v <- names(x$dat)[vapply(x$dat, is.numeric, NA)]
      ch <- stats::setNames(v, vapply(v, function(z) paste(z, substr(x$meta$label[[z]] %||% "", 1, 40)), ""))
      column(floor(12 / min(K, 4)), selectizeInput(paste0("pool_m", f), pool_yl(yrs[f]), c("（沒有）" = "", ch), width = "100%")) })
    showModal(modalDialog(title = tagList(icon("layer-group"), " 確認各年的題目"), size = "l", easyClose = FALSE, class = "pl-modal",
      if (!is.null(st$ck)) div(class = "hint box", tags$b("個體代號："), sprintf("共 %s 個不同的人，%s%% 出現在兩波以上；與前一波相同的人數依序為 %s。", format(st$ck$n, big.mark = ","), fmt(st$ck$both * 100, 1), paste(format(st$ck$prev, big.mark = ",", trim = TRUE), collapse = "、")),
        " 只在其中一波問過的背景題（例如性別）在「只有部分年度有」，需要時請勾選。"),
      div(class = "hint box", "題目問法或選項改過，數字的變化就可能來自問卷而不是社會。", tags$b("需要你確認的題目大多不會先勾選"), "，請對照各年的文字後再決定。"),
      tags$input(type = "text", class = "form-control pl-find", placeholder = "搜尋題目或變項名稱",
                 oninput = "var q=this.value.toLowerCase(); $('.pl-tab tbody tr').each(function(){ $(this).toggle(this.getAttribute('data-t').indexOf(q)>=0); }); if(q) $('.pl-sec').prop('open', true);"),
      div(class = "pl-wrap", uiOutput("pool_tab")),
      tags$details(class = "pl-sec", tags$summary("自己配對（程式沒找到或配錯的題目）"),
        div(class = "hint", "在每一年選出對應的變項後按「加入配對」。原本用到這些變項的配對會被取代。"),
        do.call(fluidRow, sel), tags$button(type = "button", class = "btn btn-sm", onclick = pool_js("pool_add"), "加入配對")),
      footer = tagList(modalButton("取消"), tags$button(type = "button", class = "btn btn-primary", onclick = pool_js("pool_go"), "合併勾選的題目"))))
  }
  output$pool_tab <- renderUI({ req(st$rows); pool_match_ui(st$rows, st$years, isolate(st$on)) })
  observeEvent(input$pool_add, {
    K <- length(st$years); v <- vapply(seq_len(K), function(f) { z <- input[[paste0("pool_m", f)]] %||% ""; if (nzchar(z)) z else NA_character_ }, "")
    if (sum(!is.na(v)) < 2) return(warn("請至少在兩個年度選擇變項。"))
    hit <- vapply(st$rows, function(r) any(r$vars == v, na.rm = TRUE), NA)
    z <- list(vars = v, base = v[!is.na(v)][1], multi = any(vapply(st$rows[hit], function(r) isTRUE(r$multi), NA)), sim = 1, odd = FALSE, cls = "q")
    r <- tryCatch(pool_row(z, st$use, st$years), error = function(e) e)
    if (inherits(r, "error")) return(warn(paste("無法配對：", conditionMessage(r))))
    r$manual <- TRUE; if (r$n_years == K) r$status <- "check"
    st$on <- c(setdiff(unlist(input$pool_add$k), vapply(st$rows[hit], pool_key, "")), pool_key(r))
    st$rows <- c(list(r), st$rows[!hit])
    for (f in seq_len(K)) updateSelectizeInput(session, paste0("pool_m", f), selected = "")
    showNotification(sprintf("已加入「%s」。", r$label), duration = 4)
  })
  observeEvent(input$pool_go, {
    k <- unlist(input$pool_go$k)
    if (!length(k)) return(warn("還沒有勾選題目。"))
    rows <- st$rows[vapply(st$rows, pool_key, "") %in% k]
    x <- tryCatch(withProgress(message = "正在合併…", value = .5, pool_merge(st$use, st$years, rows, st$ids)), error = function(e) e)
    if (inherits(x, "error")) return(showNotification(paste("合併失敗：", conditionMessage(x)), type = "error", duration = 10))
    x$meta$pool <- x$map; yrs <- st$years
    n <- vapply(st$use, function(f) nrow(f$dat), 0L); pn <- !is.null(st$ids); x$panel <- pn
    done(x, sprintf(if (pn) "追蹤資料（%s）" else "合併資料（%s）", paste(gsub(" ", "", pool_yl(yrs)), collapse = "、")))
    showModal(modalDialog(title = tagList(icon("circle-check"), " 合併完成"), easyClose = TRUE,
      tags$p(sprintf(if (pn) "共 %s 筆觀察值（%s）、%d 題。" else "共 %s 人（%s）、%d 題。", format(sum(n), big.mark = ","), paste(sprintf("%s %s 人", pool_yl(yrs), format(n, big.mark = ",", trim = TRUE)), collapse = "、"), length(rows))),
      if (pn) tags$p(sprintf("不同的人共 %s 位，其中 %s 位參與了兩波以上。", format(st$ck$n, big.mark = ","), format(round(st$ck$n * st$ck$both), big.mark = ","))),
      div(class = "hint box", "「不知道、拒答、跳答」等代碼已設為遺漏值。複選題的每個選項是 0 = 無、1 = 有。", tags$br(),
          if (pn) "已切換到「追蹤資料總覽」，並放好個體代號與時間。把要觀察的變項拖進去，先看流失與各波變化，再選迴歸、交叉延宕或成長曲線。"
          else "已切換到「跨年度合併分析」，並放好年度與找得到的背景變項。把要比較的題目拖到「要比較的變項」就會出現結果。"),
      downloadButton("pool_map", "下載題目對應表（Excel 可開啟）", class = "btn-sm"),
      footer = modalButton("開始分析")))
    # 檔案裡有權數卻沒有合併進來：結果會是不加權，一定要讓使用者知道
    wr <- st$rows[vapply(st$rows, function(r) isTRUE(r$weight), NA)]
    if (length(wr) && !any(vapply(rows, function(r) isTRUE(r$weight), NA)))
      showNotification(sprintf("各年檔案有權數變項（%s），但沒有合併進來，目前的結果是不加權的。需要加權時，請重新合併並勾選權數。", paste(unique(unlist(lapply(wr, function(r) r$vars[!is.na(r$vars)]))), collapse = "、")), type = "warning", duration = NULL)
    ag <- if (pn) pool_sex_agree(x)
    if (!is.null(ag) && ag < .95) showNotification(sprintf("注意：同一個代號在不同波的性別只有 %s%% 一致。代號可能只是流水號，不是同一個人；請查核原始資料的說明後再分析。", fmt(ag * 100, 1)), type = "error", duration = NULL)
    st$files <- NULL; st$use <- NULL; st$rows <- NULL
  })
}
pool_map_csv <- function(map, file) {
  con <- file(file, "wb"); on.exit(close(con)); writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
  t <- textConnection("out", "w", local = TRUE, encoding = "UTF-8"); utils::write.csv(map, t, row.names = FALSE); close(t)
  writeBin(charToRaw(enc2utf8(paste0(paste(out, collapse = "\r\n"), "\r\n"))), con)
}
# 合併後先放好的角色：年度、出生年、背景變項
pool_roles <- function(meta, panel = FALSE) {
  if (panel) { t <- intersect(c("年度", "波次"), names(meta$label))[1]; return(unlist(lapply(c("pandesc", "panel", "plogit", "clpm", "growth", "dpanel"), function(a) stats::setNames(list("個體代號", t), paste0(a, c("_unit", "_time")))), recursive = FALSE)) }
  lb <- unlist(meta$label); f <- function(re) utils::head(names(lb)[grepl(re, lb)], 1)
  Filter(length, list(trend_year = "年度", trend_birth = f("出生年|哪一年出生|年出生"),
                      trend_bg = unique(c(f("^(受訪者)?性別$"), f("^年齡(層|組|分組)?$"), f("^(教育程度|學歷|最高學歷)$")))))
}
