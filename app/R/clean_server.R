# 清理模式的畫面與操作（由 app.R 的 server 呼叫）
# h：app.R 提供的共用函式 rebuild、meta_full、dat_full、base_checks、vt_tag、cur_mlevel

clean_server <- function(input, output, session, rv, h) {
  sel <- reactiveVal(NULL)
  observeEvent(input$cl_pick, sel(input$cl_pick))
  observeEvent(rv$fname, sel(NULL))

  # ---------- 共用 ----------
  add_step <- function(s) {
    rv$step_seq <- rv$step_seq + 1
    s$id <- rv$step_seq; s$on <- TRUE
    rv$steps <- c(rv$steps, list(s))
    h$rebuild()
    lg <- rv$clean$log[[as.character(s$id)]]
    if (!isTRUE(lg$ok)) {
      rv$steps <- rv$steps[-length(rv$steps)]; h$rebuild()
      showNotification(paste("無法加入這個步驟：", lg$msg), type = "error", duration = 8)
      return(FALSE)
    }
    rv$report_dirty <- TRUE
    showNotification(paste("已加入清理步驟：", lg$msg), duration = 4)
    TRUE
  }
  is_discrete <- function(x, v) is.numeric(x) && (length(unique(x[!is.na(x)])) <= 30 || !is.null(rv$meta$vlab[[v]]))
  disp <- function(v) var_display(v, h$meta_full(), n = 26)
  var_choices <- function() {
    vs <- names(rv$dat)
    stats::setNames(vs, vapply(vs, function(v) var_display(v, h$meta_full(), n = 24), ""))
  }
  parse_nums <- function(s) {
    s <- trimws(unlist(strsplit(s %||% "", "[,，、\\s]+")))
    s <- s[nzchar(s)]
    v <- suppressWarnings(as.numeric(s))
    v[!is.na(v)]
  }
  used_names <- function() unique(c(names(rv$raw_dat), names(rv$dat), names(rv$comps),
                                    vapply(rv$boxes, function(b) trimws(b$name %||% ""), "")))
  uniq_name <- function(base) { nm <- base; k <- 2; while (nm %in% used_names()) { nm <- paste0(base, k); k <- k + 1 }; nm }
  step_vars <- function(s) c(s$var, s$vars, s$new, s$news)

  # ---------- 頂列：人數 ----------
  output$n_info <- renderUI({
    req(rv$dat, rv$clean)
    n0 <- rv$clean$n0; n <- nrow(rv$dat); k <- sum(vapply(rv$steps, function(s) isTRUE(s$on), logical(1)))
    span(class = "n-info", icon("users"),
         if (n != n0) sprintf("原始 %d 人 → 清理後 %d 人", n0, n) else sprintf("%d 人", n),
         if (k) span(class = "n-steps", sprintf("清理步驟 %d 個", k)))
  })

  # ---------- 左欄：變項清單 ----------
  suspects <- reactive({ req(rv$dat); reverse_suspects(rv$dat, rv$comps) })
  output$cl_vars <- renderUI({
    req(rv$dat)
    m <- h$meta_full(); vs <- names(rv$dat)
    q <- trimws(input$cl_search %||% "")
    if (nzchar(q)) vs <- vs[grepl(q, vs, fixed = TRUE) | grepl(q, vapply(vs, var_label, "", meta = m), fixed = TRUE)]
    warn <- unique(h$base_checks()$var)
    done <- unique(unlist(lapply(Filter(function(s) isTRUE(s$on), rv$steps), step_vars)))
    # 選取的醒目標示由網頁端處理；這裡用 isolate，點選變項時才不會重畫整個清單（重畫會打斷雙擊改名）
    rev <- names(suspects()); newv <- rv$clean$new_vars; cur <- isolate(sel())
    rows <- lapply(vs, function(v) {
      div(class = paste("cl-var", if (identical(v, cur)) "on", if (v %in% newv) "derived"), `data-v` = v,
          span(class = "cl-grip", title = "拖曳可調整順序", "⋮⋮"),
          h$vt_tag(v), span(class = "cl-name", title = var_display(v, m), var_display(v, m, n = 24)),
          if (v %in% rev) span(class = "cl-flag rev", title = "在合併變項中與其他題負相關", "疑反"),
          if (v %in% done) span(class = "cl-flag done", title = "已有清理步驟", "✎"),
          if (v %in% warn) span(class = "cl-flag warn", title = "有資料清理提醒", "⚠"),
          tags$button(type = "button", class = "cl-del", `data-v` = v, title = "刪除這個變項（可還原）", icon("xmark")))
    })
    dropped <- intersect(rv$dropped, names(rv$clean$dat))
    tagList(
      # 搜尋時只顯示部分變項，不能拖曳排序
      if (nzchar(q)) div(class = "hint", "搜尋中無法拖曳排序。") else
        div(class = "hint", "拖曳變項可調整順序（分析畫面的清單與匯出的 .sav 都照這個順序）；雙擊變項可重新命名。",
            if (length(rv$var_order)) actionLink("cl_order_reset", "恢復原本順序")),
      div(id = if (!nzchar(q)) "cl_vars_list", rows),
      if (length(dropped)) tags$details(class = "cl-dropped",
        tags$summary(sprintf("已刪除（%d）", length(dropped))),
        div(class = "hint", "刪除的變項不會出現在分析與匯出的資料中；原始資料仍保留，可隨時還原。"),
        lapply(dropped, function(v) div(class = "cl-var gone", span(class = "cl-name", var_display(v, rv$clean$meta, n = 24)),
          tags$button(type = "button", class = "btn btn-xs cl-restore", `data-v` = v, icon("rotate-left"), "還原")))))
  })

  # ---------- 變項重新命名（改代號；左欄雙擊或中欄標題） ----------
  observeEvent(input$cl_rename, {
    old <- input$cl_rename$old; new <- trimws(input$cl_rename$new %||% "")
    req(old %in% names(rv$dat))
    if (identical(old, new)) return()
    ok <- h$rename_var(old, new)
    if (isTRUE(ok) && identical(sel(), old)) sel(new)
    # 改名失敗時把輸入框恢復成原本的名稱
    if (!isTRUE(ok)) session$sendCustomMessage("cl_rename_fail", list(old = old))
  })

  # ---------- 直接修改標籤（與雙擊題目的改名相同，存在 rv$rename／rv$relevel，不是清理步驟） ----------
  observeEvent(input$cl_varlab, {
    v <- input$cl_varlab$v; lab <- trimws(input$cl_varlab$lab %||% ""); req(v %in% names(rv$dat))
    orig <- var_label(v, rv$meta)
    rv$rename[[v]] <- if (!nzchar(lab) || identical(lab, orig)) NULL else lab
  })
  observeEvent(input$cl_vlab, {
    a <- input$cl_vlab; v <- a$v; req(v %in% names(rv$dat))
    val <- suppressWarnings(as.numeric(a$val)); req(!is.na(val))
    lab <- trimws(a$lab %||% "")
    vl <- h$meta_full()$vlab[[v]] %||% stats::setNames(numeric(), character())
    vl <- vl[vl != val]
    if (nzchar(lab)) vl <- c(vl, stats::setNames(val, lab))
    rv$relevel[[v]] <- vl[order(vl)]
  })

  # ---------- 變項順序與刪除（不是清理步驟，不寫進 Word 的資料處理說明） ----------
  observeEvent(input$cl_order, {
    o <- unlist(input$cl_order)
    if (!setequal(o, names(rv$dat))) return()
    rv$var_order <- o; h$rebuild()
  })
  observeEvent(input$cl_order_reset, { rv$var_order <- character(); h$rebuild() })
  observeEvent(input$cl_drop, {
    v <- input$cl_drop$v; req(v %in% names(rv$dat))
    if (identical(v, input$weight)) return(showNotification("這是目前的加權變項，請先在分析畫面把「加權」改成不加權，才能刪除。", type = "warning"))
    rv$dropped <- union(rv$dropped, v); h$rebuild()
    if (identical(sel(), v)) sel(NULL)
    inc <- names(Filter(function(it) v %in% it, rv$comps))
    showNotification(paste0(sprintf("已刪除「%s」，可在清單最下方的「已刪除」還原。", v),
                            if (length(inc)) sprintf("它是合併變項「%s」的題目，合併變項已不包含這題。", paste(inc, collapse = "、")) else ""),
                     type = if (length(inc)) "warning" else "message", duration = if (length(inc)) 8 else 4)
  })
  observeEvent(input$cl_restore, {
    rv$dropped <- setdiff(rv$dropped, input$cl_restore$v); h$rebuild()
  })

  # ---------- 中欄：選到的變項 ----------
  output$cl_detail <- renderUI({
    if (is.null(rv$dat)) return(div(class = "hint box", "先按「開啟」（或 Ctrl+O）讀取資料。"))
    v <- sel()
    if (is.null(v) || !v %in% names(rv$dat))
      return(tagList(div(class = "col-title", icon("magnifying-glass-chart"), "變項內容"),
                     div(class = "hint box", "從左邊點選一個變項，這裡會顯示它的次數分配，並可以設遺漏值、反向計分、重新編碼或用它篩選樣本。")))
    m <- h$meta_full(); x <- rv$dat[[v]]; n <- length(x); nmiss <- sum(is.na(x))
    ck <- h$base_checks(); ck <- ck$msg[ck$var == v]
    sus <- suspects()[[v]]
    head <- tagList(
      div(class = "col-title cl-title", icon("magnifying-glass-chart"),
          tags$input(type = "text", class = "cl-vcode", `data-v` = v, value = v, size = max(4, nchar(v, "width") + 1),
                     title = "直接修改變項名稱（代號），按 Enter 或點別處儲存"),
          tags$input(type = "text", class = "cl-varlab", `data-v` = v, value = var_label(v, m), placeholder = "表格中顯示的名稱",
                     title = "直接修改表格中顯示的名稱，按 Enter 或點別處儲存")),
      div(class = "cl-sub", sprintf("有效 %d 筆、遺漏 %d 筆（%.1f%%）", n - nmiss, nmiss, nmiss / max(n, 1) * 100),
          if (v %in% rv$clean$reversed) span(class = "cl-tag", "已反向計分"),
          if (v %in% rv$clean$new_vars) span(class = "cl-tag", "重新編碼產生的變項")),
      if (length(ck)) div(class = "cl-warn", lapply(ck, function(s) div(icon("triangle-exclamation"), s))),
      if (length(sus)) div(class = "cl-warn", icon("rotate"), sprintf("疑似反向題：在 %s 中與其他題負相關，可以考慮反向計分。", paste(sus, collapse = "、"))))
    if (!is.numeric(x)) {
      tb <- utils::head(sort(table(x), decreasing = TRUE), 30)
      return(tagList(head, div(class = "hint", "文字變項：只能用來篩選樣本。"),
        tags$table(class = "cl-freq", tags$thead(tags$tr(tags$th("內容"), tags$th("人數"))),
                   tags$tbody(lapply(names(tb), function(k) tags$tr(tags$td(k), tags$td(tb[[k]]))))),
        div(class = "cl-actions", act_btn("flt", v, "filter", "用這題篩選樣本"))))
    }
    if (is_discrete(x, v)) {
      fd <- freq_df(x, v, m)
      body <- tagList(
        tags$table(class = "cl-freq",
          tags$thead(tags$tr(tags$th("設為遺漏"), tags$th("數值"), tags$th("標籤"), tags$th("人數"), tags$th("%"))),
          tags$tbody(
            lapply(seq_len(nrow(fd)), function(i) {
              val <- fd$value[i]
              tags$tr(class = if (val %in% SUSPECT_CODES) "sus",
                tags$td(tags$input(type = "checkbox", class = "cl-mis", value = format(val, scientific = FALSE))),
                tags$td(format(val, scientific = FALSE)),
                tags$td(tags$input(type = "text", class = "cl-lab", `data-v` = v, `data-val` = format(val, scientific = FALSE),
                                   value = fd$label[i], placeholder = "（加上標籤）")),
                tags$td(fd$n[i]), tags$td(sprintf("%.1f", fd$pct[i])))
            }),
            tags$tr(class = "na", tags$td(), tags$td("遺漏"), tags$td(), tags$td(nmiss), tags$td(sprintf("%.1f", nmiss / n * 100))))))
    } else {
      xs <- x[!is.na(x)]
      br <- pretty(xs, 16); hcnt <- graphics::hist(xs, breaks = br, plot = FALSE)$counts
      susv <- sort(intersect(unique(xs), SUSPECT_CODES))
      body <- tagList(
        tags$table(class = "cl-stats", tags$tr(
          lapply(list(c("平均數", fmt(mean(xs), 2)), c("標準差", fmt(stats::sd(xs), 2)), c("最小值", format(min(xs))),
                      c("中位數", format(stats::median(xs))), c("最大值", format(max(xs)))),
                 function(p) tags$td(div(class = "k", p[1]), div(class = "v", p[2]))))),
        div(class = "cl-hist", lapply(seq_along(hcnt), function(i)
          div(class = "bar", style = sprintf("height:%.0f%%", hcnt[i] / max(hcnt) * 100),
              title = sprintf("%g 至 %g：%d 人", br[i], br[i + 1], hcnt[i])))),
        div(class = "cl-hist-axis", span(format(br[1])), span(format(br[length(br)]))),
        if (length(susv)) div(class = "cl-susv", "出現疑似遺漏值代碼：",
          lapply(susv, function(val) tags$label(tags$input(type = "checkbox", class = "cl-mis", value = format(val, scientific = FALSE)),
                                                sprintf("%g（%d 筆）", val, sum(xs == val))))))
    }
    tagList(head, body,
      div(class = "cl-mis-more", textInput("cl_mis_more", NULL, placeholder = "其他要設為遺漏的數值，例如 -1, 999")),
      div(class = "cl-actions",
        act_btn("mis", v, "eraser", "把勾選的數值設為遺漏", "btn-primary"),
        act_btn("rev", v, "rotate", "反向計分"),
        act_btn("rc", v, "shuffle", "重新編碼"),
        act_btn("flt", v, "filter", "用這題篩選樣本")))
  })
  act_btn <- function(act, v, ic, lab, cls = "") tags$button(type = "button", class = paste("btn btn-sm cl-act", cls),
                                                            `data-act` = act, `data-v` = v, icon(ic), lab)

  observeEvent(input$cl_act, {
    a <- input$cl_act; v <- a$v
    req(v %in% names(rv$dat))
    switch(a$act,
      mis = {
        vals <- unique(c(suppressWarnings(as.numeric(unlist(a$vals))), parse_nums(input$cl_mis_more)))
        vals <- vals[!is.na(vals)]
        if (!length(vals)) return(showNotification("請先勾選或輸入要設為遺漏的數值。", type = "warning"))
        if (add_step(list(type = "missing", vars = v, values = vals))) updateTextInput(session, "cl_mis_more", value = "")
      },
      rev = open_reverse(v),
      rc = open_recode(v),
      flt = open_filter(v))
  })

  # ---------- 右欄：清理步驟清單 ----------
  descs <- reactive({ req(rv$raw_dat); steps_desc(rv$raw_dat, rv$raw_meta, rv$steps) })
  output$cl_steps <- renderUI({
    req(rv$clean)
    st <- rv$steps
    if (!length(st)) return(div(class = "hint box", "還沒有清理步驟。從左邊點選變項開始，或使用上方的按鈕。"))
    d <- descs(); n0 <- rv$clean$n0
    tagList(lapply(seq_along(st), function(i) {
      s <- st[[i]]; key <- as.character(s$id); lg <- rv$clean$log[[key]]
      cls <- if (!isTRUE(s$on)) "off" else if (!isTRUE(lg$ok)) "bad" else ""
      btn <- function(act, ic, tip) tags$button(type = "button", class = "cl-sbtn", `data-id` = s$id, `data-act` = act, title = tip, icon(ic))
      div(class = paste("cl-step", cls),
        div(class = "cl-step-no", i),
        div(class = "cl-step-body",
          div(class = "cl-step-text", d[[key]] %||% ""),
          div(class = "cl-step-msg", if (!isTRUE(s$on)) "已停用" else if (!isTRUE(lg$ok)) paste("無法套用：", lg$msg) else lg$msg,
              if (isTRUE(s$on) && isTRUE(lg$ok) && s$type %in% c("filter", "listwise")) sprintf("，剩 %d 人", lg$n))),
        div(class = "cl-step-btns",
          btn("toggle", if (isTRUE(s$on)) "pause" else "play", if (isTRUE(s$on)) "暫時停用" else "重新啟用"),
          if (i > 1) btn("up", "arrow-up", "往前移"),
          if (i < length(st)) btn("down", "arrow-down", "往後移"),
          btn("del", "xmark", "刪除這個步驟")))
    }),
    div(class = "cl-total", sprintf("原始 %d 人 → 清理後 %d 人", n0, nrow(rv$dat))))
  })
  observeEvent(input$cl_step, {
    a <- input$cl_step; id <- as.numeric(a$id)
    i <- which(vapply(rv$steps, function(s) as.numeric(s$id), 0) == id); req(length(i) == 1)
    st <- rv$steps
    switch(a$act,
      toggle = st[[i]]$on <- !isTRUE(st[[i]]$on),
      up = if (i > 1) st[c(i - 1, i)] <- st[c(i, i - 1)],
      down = if (i < length(st)) st[c(i, i + 1)] <- st[c(i + 1, i)],
      del = st <- st[-i])
    rv$steps <- st; h$rebuild(); rv$report_dirty <- TRUE
  })

  # ---------- 反向計分 ----------
  rev_v <- reactiveVal(NULL)
  open_reverse <- function(v) {
    x <- rv$dat[[v]]
    if (!is.numeric(x)) return(showNotification("這題不是數字，無法反向計分。", type = "warning"))
    old <- Filter(function(s) identical(s$type, "reverse") && identical(s$var, v) && isTRUE(s$on), rv$steps)
    if (length(old)) {
      rev_v(v)
      return(showModal(modalDialog(title = "這題已經反向計分過了", easyClose = TRUE,
        tags$p(sprintf("「%s」已經有反向計分的步驟。再做一次會變回原本的方向。", disp(v))),
        footer = tagList(modalButton("取消"),
          actionButton("cl_rev_undo", "取消反向計分（刪除那個步驟）", class = "btn-primary")))))
    }
    rev_v(v); rr <- reverse_range(x, v, rv$meta)
    showModal(modalDialog(title = paste("反向計分：", disp(v)), easyClose = TRUE, size = "m",
      tags$p(class = "hint", "直接改原題，名稱後面會標「（反向）」；數值標籤跟著對調，讓標籤仍對應受訪者原本的答案。"),
      fluidRow(column(6, numericInput("cl_rev_lo", "量表最小值", rr[1])), column(6, numericInput("cl_rev_hi", "量表最大值", rr[2]))),
      uiOutput("cl_rev_prev"),
      footer = tagList(modalButton("取消"), actionButton("cl_rev_ok", "反向計分", class = "btn-primary"))))
  }
  output$cl_rev_prev <- renderUI({
    v <- rev_v(); req(v, v %in% names(rv$dat)); lo <- input$cl_rev_lo; hi <- input$cl_rev_hi; req(is.numeric(lo), is.numeric(hi))
    x <- rv$dat[[v]]; vl <- rv$meta$vlab[[v]]
    vals <- seq(lo, hi); if (length(vals) > 15) vals <- sort(unique(x[!is.na(x) & x >= lo & x <= hi]))
    lab <- function(val) { if (is.null(vl)) return(""); k <- names(vl)[match(val, vl)]; if (is.na(k)) "" else k }
    out <- sum(!is.na(x) & (x < lo | x > hi))
    tagList(
      tags$table(class = "cl-freq small", tags$thead(tags$tr(tags$th("原本"), tags$th("→"), tags$th("反向後"), tags$th("標籤"), tags$th("人數"))),
        tags$tbody(lapply(vals, function(val) tags$tr(tags$td(val), tags$td("→"), tags$td(lo + hi - val), tags$td(lab(val)),
                                                      tags$td(sum(x == val, na.rm = TRUE)))))),
      if (out) div(class = "err", sprintf("有 %d 筆超出 %g–%g（可能是遺漏值代碼），請先把它們設為遺漏，才能反向計分。", out, lo, hi)))
  })
  observeEvent(input$cl_rev_ok, {
    v <- rev_v(); req(v)
    if (add_step(list(type = "reverse", var = v, lo = input$cl_rev_lo, hi = input$cl_rev_hi))) removeModal()
  })
  observeEvent(input$cl_rev_undo, {
    v <- rev_v(); removeModal()
    rv$steps <- Filter(function(s) !(identical(s$type, "reverse") && identical(s$var, v) && isTRUE(s$on)), rv$steps)
    h$rebuild(); rv$report_dirty <- TRUE
  })

  # ---------- 重新編碼 ----------
  rc_v <- reactiveVal(NULL)
  # 合併組別的對照表：from 原數值、flab 原標籤、n 人數、to 新數值（NA = 遺漏）、tlab 新數值的標籤
  rc_map <- reactiveVal(NULL)
  val_lab <- function(val, lab) if (is.na(val)) "遺漏" else if (nzchar(lab %||% "")) sprintf("%s「%s」", format(val), lab) else format(val)
  open_recode <- function(v) {
    x <- rv$dat[[v]]
    if (!is.numeric(x)) return(showNotification("這題不是數字，無法重新編碼。", type = "warning"))
    rc_v(v); m <- h$meta_full(); disc <- is_discrete(x, v)
    fd <- if (disc) { f <- freq_df(x, v, m); f[f$n > 0, ] } else NULL
    if (disc) rc_map(data.frame(from = fd$value, flab = fd$label, n = fd$n, to = fd$value, tlab = fd$label, stringsAsFactors = FALSE))
    modes <- c(if (disc) c("合併組別" = "group"), "切點分組" = "cut", "編成 1／0" = "dummy", if (disc) c("每一類各做一個 1／0" = "each"))
    vlab_txt <- function(i) val_lab(fd$value[i], fd$label[i])
    showModal(modalDialog(title = paste("重新編碼：", disp(v)), easyClose = TRUE, size = "l",
      radioButtons("cl_rc_mode", "方式", modes, inline = TRUE),
      conditionalPanel("input.cl_rc_mode != 'each'",
        radioButtons("cl_rc_target", "結果", c("新增變項（排在原題下面，原題保留）" = "new", "覆蓋原題" = "over"), inline = TRUE)),
      conditionalPanel("input.cl_rc_mode != 'each' && input.cl_rc_target == 'new'",
        fluidRow(column(5, textInput("cl_rc_name", "新變項名稱", uniq_name(paste0(v, "_r")))),
                 column(7, textInput("cl_rc_label", "表格中顯示的名稱", paste0(var_label(v, m), "（重新編碼）"))))),
      conditionalPanel("input.cl_rc_mode != 'each' && input.cl_rc_target == 'over'",
        div(class = "cl-warn", icon("triangle-exclamation"), "會直接改掉這題的數值與數值標籤（原始資料仍保留，刪除這個步驟即可復原）。")),
      if (disc) conditionalPanel("input.cl_rc_mode == 'group'",
        div(class = "hint", "勾選要編成同一個數值的原數值，填入新數值與標籤，再按「把勾選的設為這個值」。例如勾選 1、3、5，新數值填 1，就會把它們都編為 1。沒有設定的數值維持原樣。"),
        uiOutput("cl_rc_grp"),
        div(class = "cl-rc-set",
          numericInput("cl_rc_to", "新數值", 1, width = "100px"),
          textInput("cl_rc_tolab", "新數值的標籤", placeholder = "例如：同意", width = "200px"),
          actionButton("cl_rc_set", "把勾選的設為這個值", icon = icon("arrow-right"), class = "btn-sm btn-primary"),
          actionButton("cl_rc_setna", "把勾選的設為遺漏", class = "btn-sm"),
          actionLink("cl_rc_reset", "全部恢復原值"))),
      conditionalPanel("input.cl_rc_mode == 'cut'",
        textInput("cl_cut", "切點（以逗號分隔，每個切點是下一組的起點）", placeholder = "例如：30, 40, 50, 65"),
        div(class = "cl-quick", "快速設定：", actionLink("cl_cut_med", "中位數（兩組）"), "　", actionLink("cl_cut_q", "四分位數（四組）"))),
      conditionalPanel("input.cl_rc_mode == 'dummy'",
        if (disc) checkboxGroupInput("cl_d_ones", "哪些數值算 1？（其餘為 0，遺漏仍是遺漏）",
                                     choiceNames = lapply(seq_len(nrow(fd)), vlab_txt), choiceValues = format(fd$value), inline = TRUE)
        else fluidRow(column(5, selectInput("cl_d_op", "算 1 的條件", c("≥（大於或等於）" = "ge", "≤（小於或等於）" = "le", "＞（大於）" = "gt", "＜（小於）" = "lt"))),
                      column(4, numericInput("cl_d_thr", "數值", stats::median(x, na.rm = TRUE))))),
      conditionalPanel("input.cl_rc_mode == 'dummy' || input.cl_rc_mode == 'each'",
        fluidRow(column(3, textInput("cl_lab1", "1 的標籤", "是")), column(3, textInput("cl_lab0", "0 的標籤", "否")))),
      div(class = "sub-title", "預覽"), uiOutput("cl_rc_prev"),
      footer = tagList(modalButton("取消"), actionButton("cl_rc_ok", "套用", class = "btn-primary"))))
  }
  # 合併組別：可勾選的原數值清單，旁邊顯示目前會編成什麼
  output$cl_rc_grp <- renderUI({
    mp <- rc_map(); req(mp)
    nms <- lapply(seq_len(nrow(mp)), function(i) span(class = "cl-map",
      span(class = "from", val_lab(mp$from[i], mp$flab[i])), span(class = "cnt", sprintf("%d 人", mp$n[i])), span(class = "arr", "→"),
      span(class = paste("to", if (is.na(mp$to[i])) "na" else if (!identical(mp$to[i], mp$from[i])) "chg"), val_lab(mp$to[i], mp$tlab[i]))))
    div(class = "cl-group-tab", checkboxGroupInput("cl_rc_chk", NULL, choiceNames = nms, choiceValues = format(mp$from)))
  })
  observeEvent(input$cl_rc_set, {
    mp <- rc_map(); req(mp)
    chk <- as.numeric(input$cl_rc_chk); to <- input$cl_rc_to; lb <- trimws(input$cl_rc_tolab %||% "")
    if (!length(chk)) return(showNotification("請先勾選原數值。", type = "warning"))
    if (!is.numeric(to) || is.na(to)) return(showNotification("請輸入新數值。", type = "warning"))
    hit <- mp$from %in% chk
    # 沒有填標籤時，沿用這個新數值原本的標籤
    if (!nzchar(lb)) { old <- mp$tlab[!is.na(mp$to) & mp$to == to & nzchar(mp$tlab)]; if (length(old)) lb <- old[1]
                       else { o <- mp$flab[mp$from == to]; if (length(o)) lb <- o[1] } }
    mp$to[hit] <- to
    same <- !is.na(mp$to) & mp$to == to
    mp$tlab[same] <- lb
    rc_map(mp)
    updateNumericInput(session, "cl_rc_to", value = to + 1)
    updateTextInput(session, "cl_rc_tolab", value = "")
  })
  observeEvent(input$cl_rc_setna, {
    mp <- rc_map(); req(mp); chk <- as.numeric(input$cl_rc_chk)
    if (!length(chk)) return(showNotification("請先勾選原數值。", type = "warning"))
    mp$to[mp$from %in% chk] <- NA; mp$tlab[mp$from %in% chk] <- ""; rc_map(mp)
  })
  observeEvent(input$cl_rc_reset, { mp <- rc_map(); req(mp); mp$to <- mp$from; mp$tlab <- mp$flab; rc_map(mp) })

  # 整數資料（例如年齡）的切點取整數，組別名稱才不會出現小數
  q_breaks <- function(x, p) {
    b <- stats::quantile(x, p, na.rm = TRUE, names = FALSE)
    xs <- x[!is.na(x)]
    if (all(xs == round(xs))) b <- ceiling(b)
    paste(unique(b), collapse = ", ")
  }
  observeEvent(input$cl_cut_med, updateTextInput(session, "cl_cut", value = q_breaks(rv$dat[[rc_v()]], .5)))
  observeEvent(input$cl_cut_q, updateTextInput(session, "cl_cut", value = q_breaks(rv$dat[[rc_v()]], c(.25, .5, .75))))

  # 依目前對話框的設定組出步驟；有問題時回傳 list(err = 訊息)
  rc_step <- reactive({
    v <- rc_v(); req(v, v %in% names(rv$dat)); mode <- input$cl_rc_mode; req(mode)
    x <- rv$dat[[v]]; m <- h$meta_full()
    over <- mode != "each" && identical(input$cl_rc_target, "over")
    nm <- trimws(input$cl_rc_name %||% ""); lb <- trimws(input$cl_rc_label %||% "")
    if (mode != "each" && !over) {
      if (!nzchar(nm)) return(list(err = "請輸入新變項名稱。"))
      if (nm %in% used_names()) return(list(err = sprintf("「%s」已經被使用了，請換一個名稱。", nm)))
      if (!nzchar(lb)) lb <- nm
    }
    base <- if (over) list(type = "recode", var = v, overwrite = TRUE) else list(type = "recode", var = v, new = nm, label = lb)
    lab0 <- trimws(input$cl_lab0 %||% "否"); lab1 <- trimws(input$cl_lab1 %||% "是")
    switch(mode,
      group = {
        mp <- rc_map(); req(mp)
        if (all(identical(mp$to, mp$from)) || isTRUE(all(mp$to == mp$from)))
          return(list(err = "還沒有設定任何新數值：請勾選原數值，再按「把勾選的設為這個值」。"))
        codes <- sort(unique(mp$to[!is.na(mp$to)]))
        if (!length(codes)) return(list(err = "所有數值都設為遺漏了。"))
        labs <- vapply(codes, function(cd) { l <- mp$tlab[!is.na(mp$to) & mp$to == cd & nzchar(mp$tlab)]; if (length(l)) l[1] else "" }, "")
        labs <- ifelse(nzchar(labs), labs, format(codes))
        c(base, list(mode = "group", from = mp$from, to = as.numeric(mp$to), labels = stats::setNames(as.numeric(codes), labs)))
      },
      cut = {
        br <- sort(unique(parse_nums(input$cl_cut)))
        if (!length(br)) return(list(err = "請輸入至少一個切點。"))
        c(base, list(mode = "cut", breaks = br, labels = cut_labels(br, x)))
      },
      dummy = {
        if (is_discrete(x, v)) {
          ones <- suppressWarnings(as.numeric(input$cl_d_ones))
          if (!length(ones)) return(list(err = "請勾選哪些數值算 1。"))
          c(base, list(mode = "dummy", ones = ones, lab0 = lab0, lab1 = lab1))
        } else {
          req(input$cl_d_op, is.numeric(input$cl_d_thr))
          c(base, list(mode = "dummy", op = input$cl_d_op, thr = input$cl_d_thr, lab0 = lab0, lab1 = lab1))
        }
      },
      each = {
        fd <- freq_df(x, v, m); fd <- fd[fd$n > 0, ]
        news <- character(); for (val in fd$value) { nn <- paste0(v, "_", format(val, scientific = FALSE)); k <- 2
          while (nn %in% c(used_names(), news)) { nn <- paste0(v, "_", format(val, scientific = FALSE), "_", k); k <- k + 1 }; news <- c(news, nn) }
        labs <- ifelse(nzchar(fd$label), fd$label, paste0(var_label(v, m), "＝", format(fd$value)))
        list(type = "dummy_each", var = v, values = fd$value, news = news, labels = labs, lab0 = lab0, lab1 = lab1)
      })
  })
  output$cl_rc_prev <- renderUI({
    s <- rc_step()
    if (!is.null(s$err)) return(div(class = "hint", s$err))
    x <- rv$dat[[s$var]]
    if (s$type == "dummy_each")
      return(tags$table(class = "cl-freq small", tags$thead(tags$tr(tags$th("新變項"), tags$th("名稱"), tags$th("1 的人數"))),
        tags$tbody(lapply(seq_along(s$news), function(i) tags$tr(tags$td(s$news[i]), tags$td(s$labels[i]),
                                                                tags$td(sum(as.character(x) == as.character(s$values[i]), na.rm = TRUE)))))))
    y <- recode_values(x, s); lv <- recode_labels(s)
    tags$table(class = "cl-freq small", tags$thead(tags$tr(tags$th("新數值"), tags$th("標籤"), tags$th("人數"))),
      tags$tbody(lapply(seq_along(lv), function(i) tags$tr(tags$td(lv[[i]]), tags$td(names(lv)[i]), tags$td(sum(y == lv[[i]], na.rm = TRUE)))),
                 tags$tr(class = "na", tags$td("遺漏"), tags$td(), tags$td(sum(is.na(y))))))
  })
  observeEvent(input$cl_rc_ok, {
    s <- rc_step()
    if (!is.null(s$err)) return(showNotification(s$err, type = "warning"))
    src_ml <- h$cur_mlevel(s$var)
    if (add_step(s)) {
      removeModal()
      news <- if (isTRUE(s$overwrite)) s$var else c(s$new, s$news)
      ml <- switch(s$type, dummy_each = "cat", switch(s$mode, group = if (identical(src_ml, "ord")) "ord" else "cat", cut = "ord", dummy = "cat"))
      for (nv in news) { rv$mlevel[[nv]] <- ml; rv$vtype[[nv]] <- NULL }
      # 覆蓋原題後，原本改過的數值標籤已不適用
      if (isTRUE(s$overwrite)) rv$relevel[[s$var]] <- NULL
      sel(news[1])
    }
  })

  # ---------- 篩選樣本 ----------
  open_filter <- function(v = NULL) {
    showModal(modalDialog(title = "篩選樣本", easyClose = TRUE, size = "m",
      tags$p(class = "hint", "整份資料一起篩選：不符合條件的受訪者，在所有分析中都不納入。"),
      selectizeInput("cl_f_var", "依哪個變項篩選", var_choices(), selected = v %||% "", options = list(placeholder = "選擇變項")),
      uiOutput("cl_f_ui"), uiOutput("cl_f_prev"),
      footer = tagList(modalButton("取消"), actionButton("cl_f_ok", "加入篩選", class = "btn-primary"))))
  }
  observeEvent(input$cl_filter, { req(rv$dat); open_filter(sel()) })
  output$cl_f_ui <- renderUI({
    v <- input$cl_f_var; req(v, v %in% names(rv$dat)); x <- rv$dat[[v]]; m <- h$meta_full()
    if (!is.numeric(x) || is_discrete(x, v)) {
      fd <- if (is.numeric(x)) { f <- freq_df(x, v, m); f[f$n > 0, ] } else data.frame(value = sort(unique(x[!is.na(x)])), label = "", n = 0)
      nm <- if (is.numeric(x)) ifelse(nzchar(fd$label), sprintf("%s「%s」（%d 人）", format(fd$value), fd$label, fd$n), sprintf("%s（%d 人）", format(fd$value), fd$n)) else fd$value
      tagList(radioButtons("cl_f_op", "條件", c("只保留勾選的" = "in", "排除勾選的" = "notin", "排除遺漏" = "notna"), inline = TRUE),
              conditionalPanel("input.cl_f_op != 'notna'",
                checkboxGroupInput("cl_f_vals", NULL, choiceNames = as.list(nm), choiceValues = as.character(fd$value))))
    } else {
      tagList(radioButtons("cl_f_op", "條件", c("≥（大於或等於）" = "ge", "≤（小於或等於）" = "le", "介於" = "between", "排除遺漏" = "notna"), inline = TRUE),
              fluidRow(column(6, conditionalPanel("input.cl_f_op == 'ge' || input.cl_f_op == 'between'", numericInput("cl_f_lo", "下限（含）", min(x, na.rm = TRUE)))),
                       column(6, conditionalPanel("input.cl_f_op == 'le' || input.cl_f_op == 'between'", numericInput("cl_f_hi", "上限（含）", max(x, na.rm = TRUE))))))
    }
  })
  f_step <- reactive({
    v <- input$cl_f_var; req(v, v %in% names(rv$dat), input$cl_f_op)
    x <- rv$dat[[v]]; op <- input$cl_f_op
    vals <- input$cl_f_vals
    if (op %in% c("in", "notin")) {
      if (!length(vals)) return(list(err = "請勾選數值。"))
      vals <- if (is.numeric(x)) as.numeric(vals) else vals
    }
    list(type = "filter", var = v, op = op, values = if (op %in% c("in", "notin")) vals,
         lo = if (op %in% c("ge", "between")) input$cl_f_lo, hi = if (op %in% c("le", "between")) input$cl_f_hi)
  })
  output$cl_f_prev <- renderUI({
    s <- f_step(); if (!is.null(s$err)) return(div(class = "hint", s$err))
    k <- sum(filter_keep(rv$dat[[s$var]], s))
    div(class = "cl-prev", sprintf("符合條件的有 %d 人（目前 %d 人，將排除 %d 人）", k, nrow(rv$dat), nrow(rv$dat) - k))
  })
  observeEvent(input$cl_f_ok, {
    s <- f_step(); if (!is.null(s$err)) return(showNotification(s$err, type = "warning"))
    if (add_step(s)) removeModal()
  })

  # ---------- 完全排除法 ----------
  observeEvent(input$cl_listwise, {
    req(rv$dat)
    showModal(modalDialog(title = "完全排除法（listwise）", easyClose = TRUE, size = "m",
      tags$p(class = "hint", "選擇論文會用到的變項：任何一題有遺漏的受訪者會整個排除，之後每張表的人數都相同。沒有使用完全排除法時，各分析只排除自己用到的變項有遺漏的人（成對排除）。"),
      selectizeInput("cl_lw_vars", "變項", var_choices(), multiple = TRUE, width = "100%", options = list(placeholder = "選擇變項")),
      actionLink("cl_lw_comp", "加入所有合併變項的題目"),
      uiOutput("cl_lw_prev"),
      footer = tagList(modalButton("取消"), actionButton("cl_lw_ok", "加入完全排除法", class = "btn-primary"))))
  })
  observeEvent(input$cl_lw_comp, {
    items <- intersect(unique(unlist(rv$comps)), names(rv$dat))
    updateSelectizeInput(session, "cl_lw_vars", selected = unique(c(input$cl_lw_vars, items)))
  })
  output$cl_lw_prev <- renderUI({
    vs <- intersect(input$cl_lw_vars, names(rv$dat)); if (!length(vs)) return(NULL)
    k <- sum(stats::complete.cases(rv$dat[, vs, drop = FALSE]))
    div(class = "cl-prev", sprintf("這些變項都有作答的有 %d 人（目前 %d 人，將排除 %d 人）", k, nrow(rv$dat), nrow(rv$dat) - k))
  })
  observeEvent(input$cl_lw_ok, {
    vs <- intersect(input$cl_lw_vars, names(rv$dat))
    if (!length(vs)) return(showNotification("請選擇變項。", type = "warning"))
    if (add_step(list(type = "listwise", vars = vs))) removeModal()
  })

  # ---------- 批次設遺漏值 ----------
  batch_vars <- function() {
    d <- rv$dat; skip <- c(input$weight)
    vs <- names(d)[vapply(d, is.numeric, logical(1))]
    vs[!vs %in% skip & !grepl("^(id|respid|resp_id|caseid|case_id|編號|受訪者編號|問卷編號|序號)$", vs, ignore.case = TRUE)]
  }
  observeEvent(input$cl_batch, {
    req(rv$dat)
    d <- rv$dat; vs <- batch_vars()
    found <- sort(unique(unlist(lapply(vs, function(v) intersect(unique(d[[v]][!is.na(d[[v]])]), SUSPECT_CODES)))))
    cnt <- vapply(found, function(code) sum(vapply(vs, function(v) sum(d[[v]] == code, na.rm = TRUE), 1)), 1)
    nv <- vapply(found, function(code) sum(vapply(vs, function(v) any(d[[v]] == code, na.rm = TRUE), logical(1))), 1)
    showModal(modalDialog(title = "批次設遺漏值", easyClose = TRUE, size = "l",
      tags$p(class = "hint", "一次處理所有題目。勾選要當作遺漏值的代碼後，下方會列出含有這些代碼的題目；落在題目正常範圍內的（可能是有效答案）預設不勾。"),
      if (length(found)) checkboxGroupInput("cl_b_codes", "資料中出現的疑似遺漏值代碼",
        choiceNames = sprintf("%g（%d 題、共 %d 筆）", found, nv, cnt), choiceValues = as.character(found), inline = TRUE)
      else div(class = "hint", "資料中沒有出現常見的遺漏值代碼（97、98、99、-9 等）。"),
      textInput("cl_b_more", "其他代碼（以逗號分隔）", placeholder = "例如：-1, 9999"),
      uiOutput("cl_b_vars_ui"),
      footer = tagList(modalButton("取消"), actionButton("cl_b_ok", "設為遺漏", class = "btn-primary"))))
  })
  output$cl_b_vars_ui <- renderUI({
    codes <- unique(c(suppressWarnings(as.numeric(input$cl_b_codes)), parse_nums(input$cl_b_more)))
    codes <- codes[!is.na(codes)]; if (!length(codes)) return(NULL)
    d <- rv$dat; m <- h$meta_full()
    rows <- Filter(Negate(is.null), lapply(batch_vars(), function(v) {
      x <- d[[v]]; hit <- codes[vapply(codes, function(cd) any(x == cd, na.rm = TRUE), logical(1))]
      if (!length(hit)) return(NULL)
      core <- x[!is.na(x) & !x %in% codes]
      outside <- if (length(core)) hit[hit > max(core) | hit < min(core)] else hit
      list(v = v, txt = sprintf("%s：%s", var_display(v, m, n = 20),
             paste(sprintf("%g（%d 筆）", hit, vapply(hit, function(cd) sum(x == cd, na.rm = TRUE), 1)), collapse = "、")),
           def = length(outside) == length(hit))
    }))
    if (!length(rows)) return(div(class = "hint", "沒有題目含有這些代碼。"))
    tagList(div(class = "sub-title", sprintf("含有這些代碼的題目（%d 題）", length(rows))),
      div(class = "cl-bvars", checkboxGroupInput("cl_b_vars", NULL, choiceNames = lapply(rows, `[[`, "txt"),
        choiceValues = vapply(rows, `[[`, "", "v"), selected = vapply(Filter(function(r) r$def, rows), `[[`, "", "v"))))
  })
  observeEvent(input$cl_b_ok, {
    codes <- unique(c(suppressWarnings(as.numeric(input$cl_b_codes)), parse_nums(input$cl_b_more))); codes <- codes[!is.na(codes)]
    vs <- input$cl_b_vars
    if (!length(codes) || !length(vs)) return(showNotification("請勾選代碼與題目。", type = "warning"))
    if (add_step(list(type = "missing", vars = vs, values = codes))) removeModal()
  })

  # ---------- 匯出清理後資料 ----------
  output$cl_export <- downloadHandler(
    filename = function() paste0(tools::file_path_sans_ext(sub("（.*）$", "", rv$fname %||% "資料")), "_清理後.sav"),
    content = function(file) { req(rv$dat); write_clean_sav(h$dat_full(), h$meta_full(), file) })
}
