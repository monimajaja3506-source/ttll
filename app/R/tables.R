# APA 表格：同一個表格物件同時用於畫面顯示與 Word 匯出
#
# apa_table() 的參數：
#   title     表名（不含「表 N」）
#   df        字串型 data.frame（表身）
#   labels    最下層表頭的欄名
#   top       上層表頭，list(list(values=..., widths=...), ...)，由上到下
#   seps      在這些列之後畫細線（分隔構面或變項群組）
#   merge_v   這些欄位相同的相鄰儲存格會上下合併
#   merges    明確合併：list(list(i=..., j=...))
#   left      靠左對齊的欄
#   notes     表格下方的註（可用 <i>…</i> 標示斜體）
#   bold_rows 粗體列

FONT_LATIN <- "Times New Roman"
FONT_CJK <- "新細明體"
FONT_SIZE <- 11

apa_table <- function(title, df, labels = names(df), top = list(), seps = integer(),
                      merge_v = integer(), merges = list(), left = 1, notes = character(),
                      bold_rows = integer(), hmerges = list(), writeup = character()) {
  df[] <- lapply(df, function(x) { x <- as.character(x); x[is.na(x)] <- ""; x })
  rownames(df) <- NULL
  # 舊的寫法：註裡以「寫法範例：」開頭的段落，移到寫法範例框
  ex <- grepl("^(寫法範例：|Example write-up: )", notes)
  if (any(ex)) { writeup <- c(writeup, sub("^(寫法範例：|Example write-up: )", "", notes[ex])); notes <- notes[!ex] }
  structure(list(title = title, df = df, labels = labels, top = top, seps = seps,
                 merge_v = merge_v, merges = merges, left = left, hmerges = hmerges,
                 notes = note_lines(notes), bold_rows = bold_rows, lang = cur_lang(),
                 writeup = writeup[nzchar(writeup)]),
            class = "apa_table")
}

# 結果段落的寫法範例：{TAB} 會在顯示時換成這張表的編號（表 3／Table 3）
wu_fill <- function(tb, no) {
  s <- gsub("{TAB}", paste0(trimws(item_word(tb)), " ", no, if (identical(tb$lang, "en")) "" else " "), tb$writeup, fixed = TRUE)
  s <- gsub("(表 [0-9]+) ([。，；、）])", "\\1\\2", s)   # 表號後面緊接標點時不留空格
  if (identical(tb$lang, "en")) {
    s <- gsub("\\.(?=[A-Z\"(])", ". ", s, perl = TRUE)            # 接起來的句子之間補空格
    s <- gsub(" +([,;]|\\.(?![0-9]))", "\\1", gsub("  +", " ", s), perl = TRUE)
    s <- gsub("(^|[.!?] )([a-z])(?=[a-z])", "\\1\\U\\2", trimws(s), perl = TRUE)  # 句首大寫
  }
  s
}

# 圖：與表格放在同一個清單裡，畫面與 Word 各自依序編號（圖 1、圖 2…）
# kind：圖的種類（目前有 "profile" 剖面圖）；data：畫圖需要的數字（存進專案檔，畫的時候才產生圖片）
apa_figure <- function(title, kind, data, notes = character()) {
  structure(list(title = title, kind = kind, data = data, notes = note_lines(notes), lang = cur_lang()),
            class = "apa_figure")
}
# 表格下方的註：中文「註：」＋資料來源；英文依 APA「Note.」，不加資料來源
note_lines <- function(notes) {
  notes <- notes[nzchar(notes)]
  if (identical(cur_lang(), "en")) {
    if (length(notes)) notes <- paste0("<i>Note.</i> ", paste(notes, collapse = " "))
    return(notes)
  }
  if (length(notes)) notes <- c(paste0("註：", notes[1]), if (length(notes) > 1) paste0("　　", notes[-1]))
  c(notes, "資料來源：作者自行整理。")
}
item_word <- function(x) if (identical(x$lang, "en")) (if (is_fig(x)) "Figure " else "Table ") else (if (is_fig(x)) "圖 " else "表 ")
is_fig <- function(x) inherits(x, "apa_figure")
FIG_FONT <- "PMingLiU"

# 中文長標籤每 n 個字換行
wrap_chars <- function(s, n) vapply(s, function(x) {
  ch <- strsplit(x, "")[[1]]
  if (length(ch) <= n) return(x)
  paste(vapply(split(ch, ceiling(seq_along(ch) / n)), paste, "", collapse = ""), collapse = "\n")
}, "", USE.NAMES = FALSE)

# 剖面圖：各群在每個變項的 z 分數平均數（黑白也分得出來：不同線型與點的形狀）
draw_profile <- function(dat, en = FALSE) {
  z <- as.matrix(dat$z); k <- nrow(z); p <- ncol(z)
  # 每個變項可用的寬度約 5.4 吋 ÷ 變項數，一個中文字約 0.13 吋
  per <- max(3L, floor(5.4 / p / .13) - 1L)
  labs <- wrap_chars(dat$vars, per)
  nl <- max(vapply(strsplit(labs, "\n"), length, 1L))
  rng <- range(c(z, 0), na.rm = TRUE); pad <- diff(rng) * .08 + .05
  # 預估圖例要幾列（一個字約 0.12 吋，加上線段約 0.6 吋），用來留上方的空間
  est_w <- max(nchar(dat$groups)) * .12 + .6
  nc_est <- max(1, min(k, 4, floor(6.3 / est_w)))
  op <- graphics::par(mar = c(1.05 * nl + 1, 4.6, 1.2 + 1.3 * ceiling(k / nc_est), 1), family = FIG_FONT,
                      mgp = c(3, .6, 0), tcl = -.3, cex = 1)
  on.exit(graphics::par(op))
  graphics::plot(NA, xlim = c(.6, p + .4), ylim = rng + c(-pad, pad), xaxt = "n", xlab = "",
                 ylab = if (en) "Standardized mean (z score)" else "標準化平均數（z 分數）", las = 1, bty = "l")
  graphics::abline(h = 0, col = "grey55", lty = 3)
  graphics::axis(1, at = seq_len(p), labels = FALSE)
  usr0 <- graphics::par("usr")
  graphics::text(seq_len(p), usr0[3] - graphics::strheight("M") * 1.1, labs, adj = c(.5, 1), xpd = NA, cex = .85)
  pchs <- c(16, 17, 15, 1, 2, 0, 18, 5)
  for (g in seq_len(k)) {
    graphics::lines(seq_len(p), z[g, ], lty = ((g - 1) %% 6) + 1, lwd = 1.7)
    graphics::points(seq_len(p), z[g, ], pch = pchs[((g - 1) %% 8) + 1], cex = 1.2)
  }
  graphics::par(xpd = NA)
  usr <- graphics::par("usr")
  # 圖例放在上方：一列放不下就分成多列（寬度不超過整張圖）
  full_w <- diff(graphics::grconvertX(c(0, 1), "ndc", "user"))
  leg <- function(nc, plot) graphics::legend(x = mean(usr[1:2]), y = usr[4], xjust = .5, yjust = 0, legend = dat$groups,
                   lty = ((seq_len(k) - 1) %% 6) + 1, pch = pchs[((seq_len(k) - 1) %% 8) + 1], lwd = 1.7,
                   ncol = nc, bty = "n", cex = .9, seg.len = 2.6, x.intersp = .6, plot = plot)
  nc <- min(k, 4)
  while (nc > 1 && leg(nc, FALSE)$rect$w > full_w * .98) nc <- nc - 1
  leg(nc, TRUE)
}

# ---- 路徑圖（研究架構圖、CB-SEM、PLS-SEM、GSEM 共用） ----
# data$nodes：id、label、shape（"ellipse" 潛在變項／構面，"rect" 觀察變項，"group" 控制變項方塊）、r2（顯示在節點下方的文字）
# data$edges：from、to、label（線上的文字）、dashed（虛線，例如共通潛在變數 L、控制變項）
#   to 寫成 "edge:k" 時，箭頭指向第 k 條路徑的中點（調節效果、跨層交互作用）
path_layout <- function(dat) {
  nd <- dat$nodes; ed <- dat$edges; ids <- nd$id
  to_edge <- startsWith(ed$to, "edge:")
  solid <- ed[!ed$dashed & !to_edge, , drop = FALSE]
  # 調節變項：只指向路徑、沒有其他箭頭進出的節點，畫在上方
  top <- if (!is.null(nd$top)) nd$id[nd$top %in% TRUE] else character()
  mods <- union(ids[vapply(ids, function(v) any(ed$from == v & to_edge) && !any(ed$from == v & !to_edge) && !any(ed$to == v), TRUE)], top)
  # 層級：最長路徑（外生變項在最左邊）
  lay <- stats::setNames(rep(0L, length(ids)), ids)
  solid <- solid[!solid$from %in% mods, , drop = FALSE]
  for (it in seq_along(ids)) for (k in seq_len(nrow(solid))) {
    a <- solid$from[k]; b <- solid$to[k]
    if (lay[[b]] < lay[[a]] + 1L) lay[[b]] <- lay[[a]] + 1L
  }
  dash_src <- setdiff(unique(ed$from[ed$dashed & !to_edge]), unique(c(solid$from, solid$to)))
  main <- setdiff(ids, c(dash_src, mods))
  # 同一層內的順序：依相連節點的平均位置調整幾次，減少交叉
  pos <- stats::setNames(numeric(length(ids)), ids)
  for (l in sort(unique(lay[main]))) { m <- main[lay[main] == l]; pos[m] <- seq_along(m) }
  for (pass in 1:6) for (l in sort(unique(lay[main]))) {
    m <- main[lay[main] == l]
    bc <- vapply(m, function(v) {
      nb <- c(solid$from[solid$to == v], solid$to[solid$from == v]); nb <- intersect(nb, main)
      if (length(nb)) mean(pos[nb] / vapply(nb, function(u) sum(lay[main] == lay[[u]]), 1)) else pos[[v]] / length(m)
    }, 0)
    pos[m[order(bc)]] <- seq_along(m)
  }
  list(lay = lay, pos = pos, main = main, dash_src = dash_src, mods = mods)
}

path_fig_height <- function(dat) {
  pl <- path_layout(dat)
  nmax <- max(table(pl$lay[pl$main]))
  min(8.5, max(2.6, .82 * nmax + .7 + (if (length(pl$dash_src)) .9 else 0) + (if (length(pl$mods)) .9 else 0)))
}

draw_path <- function(dat, W = 6.5, H = path_fig_height(dat)) {
  nd <- dat$nodes; ed <- dat$edges; pl <- path_layout(dat)
  op <- graphics::par(mai = c(0, 0, 0, 0), family = FIG_FONT, xpd = NA); on.exit(graphics::par(op))
  graphics::plot.new(); graphics::plot.window(xlim = c(0, W), ylim = c(0, H), xaxs = "i", yaxs = "i")
  nl <- max(pl$lay[pl$main]) + 1
  nmax <- max(table(pl$lay[pl$main]))
  cex <- if (nmax > 8 || nl > 5) .72 else if (nmax > 5) .8 else if (nl <= 3 && nmax <= 4) 1.05 else .88
  top_pad <- .25 + if (length(pl$mods)) .9 else 0
  bot <- if (length(pl$dash_src)) 1.0 else .3
  colw <- (W - .3) / nl
  # 節點大小：依文字寬度（控制變項方塊可以寬一點）
  per <- max(4L, floor((colw * .78) / (graphics::strwidth("國", units = "user", cex = cex))))
  shp <- stats::setNames(nd$shape, nd$id)
  labs <- stats::setNames(vapply(seq_len(nrow(nd)), function(i) wrap_chars(nd$label[i], if (nd$shape[i] == "group") round(per * 1.6) else per), ""), nd$id)
  bw <- stats::setNames(vapply(nd$id, function(v) graphics::strwidth(labs[[v]], units = "user", cex = cex), 0), nd$id)
  bh <- stats::setNames(vapply(nd$id, function(v) graphics::strheight(labs[[v]], units = "user", cex = cex), 0), nd$id)
  hw <- ifelse(shp == "ellipse", bw * .5 * 1.42 + .1, bw * .5 + .12)
  hh <- ifelse(shp == "ellipse", bh * .5 * 1.45 + .09, bh * .5 + .1)
  names(hw) <- names(hh) <- nd$id
  xy <- matrix(NA_real_, nrow(nd), 2, dimnames = list(nd$id, c("x", "y")))
  for (l in unique(pl$lay[pl$main])) {
    m <- pl$main[pl$lay[pl$main] == l]; m <- m[order(pl$pos[m])]; k <- length(m)
    ys <- if (k == 1) (H - top_pad + bot) / 2 else seq(H - top_pad - max(hh[m]), bot + max(hh[m]) + .12, length.out = k)
    xy[m, "x"] <- .15 + colw * (l + .5); xy[m, "y"] <- ys
  }
  # 虛線的來源（共通潛在變數 L、控制變項方塊）放在下方：控制變項靠左，其餘置中
  for (v in pl$dash_src) {
    # 控制變項方塊放在所指依變項的正下方，虛線直直往上，不穿過其他方塊
    tg <- ed$to[ed$from == v & !startsWith(ed$to, "edge:")]
    xy[v, "x"] <- if (shp[[v]] == "group" && length(tg)) min(max(mean(xy[tg, "x"]), hw[[v]] + .1), W - hw[[v]] - .1) else W / 2 + colw * .5
    xy[v, "y"] <- .15 + hh[[v]]
  }
  # 指定位置的節點（fx、fy 為整張圖寬、高的比例），例如序列中介的經典排法
  fixed <- character()
  if (!is.null(nd$fx)) for (i in which(!is.na(nd$fx))) {
    v <- nd$id[i]; fixed <- c(fixed, v)
    xy[v, "x"] <- min(max(nd$fx[i] * W, hw[[v]] + .1), W - hw[[v]] - .1); xy[v, "y"] <- nd$fy[i] * H
  }
  # 邊界交點
  edge_pt <- function(v, dx, dy) {
    if (shp[[v]] == "ellipse") { t <- 1 / sqrt((dx / hw[[v]])^2 + (dy / hh[[v]])^2) }
    else t <- min(if (dx != 0) hw[[v]] / abs(dx) else Inf, if (dy != 0) hh[[v]] / abs(dy) else Inf)
    c(xy[v, "x"] + dx * t, xy[v, "y"] + dy * t)
  }
  lab_boxes <- list()
  put_label <- function(txt, lx, ly) {
    if (!nzchar(txt)) return()
    tw <- graphics::strwidth(txt, units = "user", cex = cex * .92); th <- graphics::strheight("0", units = "user", cex = cex * .92)
    # 和已放的標籤重疊時往旁邊挪
    for (tries in 1:6) {
      hit <- any(vapply(lab_boxes, function(bx) abs(bx[1] - lx) < (bx[3] + tw) / 2 + .02 && abs(bx[2] - ly) < (bx[4] + th) / 2 + .03, TRUE))
      if (!hit) break
      ly <- ly + (th + .06) * (if (tries %% 2) 1 else -1) * ceiling(tries / 2)
    }
    graphics::rect(lx - tw / 2 - .03, ly - th / 2 - .03, lx + tw / 2 + .03, ly + th / 2 + .03, col = "white", border = NA)
    graphics::text(lx, ly, txt, cex = cex * .92)
    lab_boxes[[length(lab_boxes) + 1]] <<- c(lx, ly, tw, th)
  }
  to_edge <- startsWith(ed$to, "edge:")
  targeted <- as.integer(sub("^edge:", "", ed$to[to_edge]))
  mids <- matrix(NA_real_, nrow(ed), 2); labpt <- mids
  draw_edge <- function(k) {
    a <- ed$from[k]; b <- ed$to[k]
    dx <- xy[b, "x"] - xy[a, "x"]; dy <- xy[b, "y"] - xy[a, "y"]
    span <- if (ed$dashed[k] || a %in% pl$mods || a %in% fixed || b %in% fixed) 1 else pl$lay[[b]] - pl$lay[[a]]
    # 跨層的路徑：直線會穿過中間的節點時才畫成弧線
    if (span > 1) {
      inter <- pl$main[pl$lay[pl$main] > pl$lay[[a]] & pl$lay[pl$main] < pl$lay[[b]]]
      hit <- any(vapply(inter, function(v) {
        yl <- xy[a, "y"] + dy * (xy[v, "x"] - xy[a, "x"]) / dx
        abs(yl - xy[v, "y"]) < hh[[v]] + .12
      }, TRUE))
      if (!hit) span <- 1
    }
    tgt <- k %in% targeted   # 有調節箭頭指向的路徑：數字放在線的下方，避開從上方進來的箭頭
    lab_at <- .5
    if (span > 1) {
      bend <- (.35 * (span - 1) + if (length(pl$mods)) .3 else 0) * (if (xy[a, "y"] >= H / 2 && !length(pl$mods)) 1 else -1)
      cx <- (xy[a, "x"] + xy[b, "x"]) / 2; cy <- (xy[a, "y"] + xy[b, "y"]) / 2 + bend + sign(bend) * .25
      p0 <- edge_pt(a, cx - xy[a, "x"], cy - xy[a, "y"]); p2 <- edge_pt(b, cx - xy[b, "x"], cy - xy[b, "y"])
      tt <- seq(0, 1, length.out = 41)
      px <- (1 - tt)^2 * p0[1] + 2 * (1 - tt) * tt * cx + tt^2 * p2[1]
      py <- (1 - tt)^2 * p0[2] + 2 * (1 - tt) * tt * cy + tt^2 * p2[2]
      graphics::lines(px[-41], py[-41], lty = if (ed$dashed[k]) 2 else 1, lwd = 1)
      graphics::arrows(px[40], py[40], px[41], py[41], length = .07, lwd = 1, lty = 1)
      j <- round(lab_at * 40) + 1; mids[k, ] <<- c(px[21], py[21]); labpt[k, ] <<- c(px[j], py[j] - if (tgt) .18 else 0)
    } else {
      p0 <- edge_pt(a, dx, dy); p1 <- edge_pt(b, -dx, -dy)
      graphics::arrows(p0[1], p0[2], p1[1], p1[2], length = .07, lwd = 1, lty = if (ed$dashed[k]) 2 else 1)
      mids[k, ] <<- (p0 + p1) / 2; labpt[k, ] <<- p0 + (p1 - p0) * lab_at - c(0, if (tgt) .18 else 0)
    }
  }
  # 1. 一般節點之間的路徑
  for (k in which(!to_edge & !ed$from %in% pl$mods)) draw_edge(k)
  # 2. 上方的節點（調節變項、第二層變項）：放在所指路徑或依變項的上方
  for (v in pl$mods) {
    ks <- which(ed$from == v)
    xs <- vapply(ks, function(k) if (to_edge[k]) mids[as.integer(sub("^edge:", "", ed$to[k])), 1] else xy[ed$to[k], "x"] - colw * .5, 0)
    xy[v, "x"] <- min(max(mean(xs, na.rm = TRUE), hw[[v]] + .1), W - hw[[v]] - .1)
    xy[v, "y"] <- H - .25 - hh[[v]]
  }
  # 避免上方的節點互相重疊：依 x 排序後往右推開
  if (length(pl$mods) > 1) {
    mm <- pl$mods[order(xy[pl$mods, "x"])]
    for (i in 2:length(mm)) {
      gap <- hw[[mm[i - 1]]] + hw[[mm[i]]] + .15
      if (xy[mm[i], "x"] - xy[mm[i - 1], "x"] < gap) xy[mm[i], "x"] <- xy[mm[i - 1], "x"] + gap
    }
  }
  for (k in which(!to_edge & ed$from %in% pl$mods)) draw_edge(k)
  # 3. 指向路徑中點的箭頭（調節效果、跨層交互作用）
  for (k in which(to_edge)) {
    a <- ed$from[k]; tg <- as.integer(sub("^edge:", "", ed$to[k]))
    m <- mids[tg, ]; if (any(is.na(m))) next
    p0 <- edge_pt(a, m[1] - xy[a, "x"], m[2] - xy[a, "y"])
    graphics::arrows(p0[1], p0[2], m[1], m[2], length = .07, lwd = 1, lty = if (ed$dashed[k]) 2 else 1)
    mids[k, ] <- (p0 + m) / 2
    tw <- graphics::strwidth(ed$label[k], units = "user", cex = cex * .92)
    labpt[k, ] <- c(mids[k, 1] + tw / 2 + .08, mids[k, 2])
  }
  for (k in seq_len(nrow(ed))) if (!is.na(labpt[k, 1])) put_label(ed$label[k], labpt[k, 1], labpt[k, 2])
  for (v in nd$id) {
    x <- xy[v, "x"]; y <- xy[v, "y"]
    if (is.na(x)) next
    if (shp[[v]] == "ellipse") {
      a <- seq(0, 2 * pi, length.out = 120)
      graphics::polygon(x + hw[[v]] * cos(a), y + hh[[v]] * sin(a), col = "white", border = "black", lwd = 1)
    } else graphics::rect(x - hw[[v]], y - hh[[v]], x + hw[[v]], y + hh[[v]], col = "white", border = "black", lwd = 1)
    graphics::text(x, y, labs[[v]], cex = cex)
    r2 <- nd$r2[nd$id == v]
    # R² 放在方塊右下角，避開從下方進來的虛線
    if (length(r2) && nzchar(r2)) graphics::text(x + hw[[v]], y - hh[[v]] - .13, gsub("<i>|</i>", "", r2), cex = cex * .85, font = 3, adj = c(1, .5))
  }
}

fig_height <- function(fig) switch(fig$kind, path = path_fig_height(fig$data), 4)

fig_png <- function(fig, path, width = 6.5, height = fig_height(fig), res = 200) {
  ragg::agg_png(path, width = width, height = height, units = "in", res = res)
  on.exit(grDevices::dev.off())
  switch(fig$kind, profile = draw_profile(fig$data, en = identical(fig$lang, "en")), path = draw_path(fig$data, W = width, H = height),
         interact = draw_interact(fig$data), psdist = draw_psdist(fig$data), event = draw_event(fig$data),
         rdplot = draw_rdplot(fig$data), trend = draw_trend(fig$data), clpm = draw_clpm(fig$data))
  invisible(path)
}

figure_html <- function(fig, no) {
  f <- tempfile(fileext = ".png"); on.exit(unlink(f))
  ok <- tryCatch({ fig_png(fig, f); TRUE }, error = function(e) { message("[畫圖失敗] ", conditionMessage(e)); FALSE })
  htmltools::div(class = "apa-block apa-fig",
    htmltools::div(class = "apa-no", paste0(item_word(fig), no)),
    htmltools::div(class = "apa-title", md_html(fig$title)),
    if (ok) htmltools::tags$img(class = "apa-img", alt = fig$title,
                                src = paste0("data:image/png;base64,", base64enc::base64encode(f)))
    else htmltools::div(class = "err", "無法產生圖片。"),
    htmltools::div(class = "apa-note", lapply(fig$notes, function(n) htmltools::div(md_html(n)))))
}

# 表格與圖混在一起時，各自編號
item_numbers <- function(items) {
  f <- vapply(items, is_fig, logical(1))
  no <- integer(length(items)); no[!f] <- seq_len(sum(!f)); no[f] <- seq_len(sum(f))
  no
}
items_html <- function(items) {
  no <- item_numbers(items)
  htmltools::tagList(lapply(seq_along(items), function(i)
    if (is_fig(items[[i]])) figure_html(items[[i]], no[i]) else table_html(items[[i]], no[i])))
}
# 「3 張表格、1 張圖」
items_count <- function(items) {
  nf <- sum(vapply(items, is_fig, logical(1))); nt <- length(items) - nf
  paste0(sprintf("%d 張表格", nt), if (nf) sprintf("、%d 張圖", nf) else "")
}

# 把 "<i>B</i>" 這類標記拆成 flextable 的文字片段
md_chunks <- function(s) {
  parts <- regmatches(s, gregexpr("<i>.*?</i>|<b>.*?</b>|[^<]+|<", s, perl = TRUE))[[1]]
  lapply(parts, function(p) {
    if (grepl("^<i>", p)) flextable::as_i(sub("^<i>(.*)</i>$", "\\1", p, perl = TRUE))
    else if (grepl("^<b>", p)) flextable::as_b(sub("^<b>(.*)</b>$", "\\1", p, perl = TRUE))
    else flextable::as_chunk(p)
  })
}

md_ftext <- function(s, bold = FALSE) {
  parts <- regmatches(s, gregexpr("<i>.*?</i>|<b>.*?</b>|[^<]+|<", s, perl = TRUE))[[1]]
  lapply(parts, function(p) {
    it <- grepl("^<i>", p); bd <- grepl("^<b>", p)
    officer::ftext(if (it || bd) sub("^<[ib]>(.*)</[ib]>$", "\\1", p, perl = TRUE) else p,
                   officer::fp_text(font.family = FONT_LATIN, eastasia.family = FONT_CJK,
                                    font.size = FONT_SIZE, italic = it, bold = bold || bd))
  })
}

apply_markup <- function(ft, texts, part) {
  for (i in seq_len(nrow(texts))) for (j in seq_len(ncol(texts))) {
    s <- texts[i, j]
    if (!is.na(s) && grepl("<[ib]>", s)) {
      ft <- flextable::compose(ft, i = i, j = j, part = part,
                               value = flextable::as_paragraph(list_values = md_chunks(s)))
    }
  }
  ft
}

build_flextable <- function(tb) {
  df <- tb$df
  keys <- paste0("c", seq_len(ncol(df)))
  names(df) <- keys
  ft <- flextable::flextable(df, col_keys = keys)
  ft <- flextable::set_header_labels(ft, values = stats::setNames(as.list(tb$labels), keys))
  for (h in rev(tb$top)) {
    ft <- flextable::add_header_row(ft, values = h$values, colwidths = h$widths, top = TRUE)
  }
  # 表頭與表身的斜體標記
  hdr <- do.call(rbind, c(lapply(tb$top, function(h) rep(h$values, h$widths)), list(tb$labels)))
  ft <- apply_markup(ft, hdr, "header")
  ft <- apply_markup(ft, as.matrix(df), "body")

  thin <- officer::fp_border(width = 0.75, color = "black")
  thick <- officer::fp_border(width = 1.5, color = "black")
  ft <- flextable::border_remove(ft)
  if (length(tb$top)) {
    ft <- flextable::merge_v(ft, part = "header")
    # 跨欄表頭下方的細線
    for (r in seq_along(tb$top)) {
      h <- tb$top[[r]]; start <- 1
      for (k in seq_along(h$widths)) {
        cols <- start:(start + h$widths[k] - 1)
        if (h$widths[k] > 1 && nzchar(h$values[k])) ft <- flextable::hline(ft, i = r, j = cols, border = thin, part = "header")
        start <- start + h$widths[k]
      }
    }
  }
  for (m in tb$hmerges) ft <- flextable::merge_at(ft, i = m$i, j = m$j, part = "header")
  if (length(tb$merge_v)) ft <- flextable::merge_v(ft, j = tb$merge_v, part = "body")
  for (m in tb$merges) ft <- flextable::merge_at(ft, i = m$i, j = m$j, part = "body")
  ft <- flextable::hline_top(ft, border = thick, part = "header")
  ft <- flextable::hline_bottom(ft, border = thin, part = "header")
  ft <- flextable::hline_bottom(ft, border = thick, part = "body")
  seps <- tb$seps[tb$seps > 0 & tb$seps < nrow(df)]
  if (length(seps)) ft <- flextable::hline(ft, i = seps, border = thin, part = "body")
  if (length(tb$bold_rows)) ft <- flextable::bold(ft, i = tb$bold_rows, part = "body")

  ft <- flextable::font(ft, fontname = FONT_LATIN, eastasia.family = FONT_CJK, part = "all")
  ft <- flextable::fontsize(ft, size = FONT_SIZE, part = "all")
  ft <- flextable::align(ft, align = "center", part = "all")
  ft <- flextable::align(ft, j = tb$left, align = "left", part = "body")
  ft <- flextable::valign(ft, valign = "center", part = "all")
  ft <- flextable::padding(ft, padding.top = 2, padding.bottom = 2, padding.left = 4, padding.right = 4, part = "all")
  ft <- flextable::line_spacing(ft, space = 1, part = "all")
  flextable::set_table_properties(ft, layout = "autofit")
}

# ---- 畫面顯示 ----
esc_md <- function(s) {
  s <- gsub("&", "&amp;", s, fixed = TRUE)
  s <- gsub("<(?!/?[ib]>)", "&lt;", s, perl = TRUE)
  s <- gsub("(?<!<i|</i|<b|</b)>", "&gt;", s, perl = TRUE)
  # 儲存格內的換行（例如背景變項名稱下一行的 n）
  gsub("\n", "<br>", s, fixed = TRUE)
}
md_html <- function(s) htmltools::HTML(esc_md(s))

# 用儲存格編號矩陣處理合併：同一個編號的儲存格合併成一格
merge_ids <- function(ids, rows, cols) {
  ids[rows, cols] <- max(ids) + 1L
  ids
}
vmerge <- function(ids, txt, cols, rows = seq_len(nrow(txt))) {
  for (j in cols) for (r in rows[-1]) {
    if (!(r - 1) %in% rows) next
    a <- ids[r - 1, j]; b <- ids[r, j]
    if (a == b) next
    ca <- which(ids[r - 1, ] == a); cb <- which(ids[r, ] == b)
    if (identical(ca, cb) && identical(txt[r - 1, j], txt[r, j]) && nzchar(txt[r, j])) ids[ids == b] <- a
  }
  ids
}

render_grid <- function(txt, ids, cell_class, tag = "td") {
  seen <- integer()
  rows <- lapply(seq_len(nrow(txt)), function(r) {
    cells <- list()
    for (j in seq_len(ncol(txt))) {
      id <- ids[r, j]
      if (id %in% seen) next
      seen <<- c(seen, id)
      w <- which(ids == id, arr.ind = TRUE)
      rs <- length(unique(w[, 1])); cs <- length(unique(w[, 2]))
      cls <- unique(unlist(lapply(seq_len(nrow(w)), function(k) cell_class[[w[k, 1]]][[w[k, 2]]])))
      if (all(c("al", "ac") %in% cls)) cls <- setdiff(cls, if ("al" %in% cell_class[[r]][[j]]) "ac" else "al")
      cells[[length(cells) + 1]] <- htmltools::tag(tag, list(
        rowspan = if (rs > 1) rs, colspan = if (cs > 1) cs, class = paste(cls, collapse = " "),
        htmltools::HTML(esc_md(txt[r, j]))))
    }
    htmltools::tags$tr(cells)
  })
  rows
}

html_table <- function(tb) {
  nc <- ncol(tb$df)
  # 表頭
  hdr <- do.call(rbind, c(lapply(tb$top, function(h) rep(h$values, h$widths)), list(tb$labels)))
  H <- nrow(hdr)
  hid <- matrix(seq_len(H * nc), H, nc)
  hcls <- lapply(seq_len(H), function(r) lapply(seq_len(nc), function(j) character()))
  for (r in seq_along(tb$top)) {
    h <- tb$top[[r]]; start <- 1
    for (k in seq_along(h$widths)) {
      cols <- start:(start + h$widths[k] - 1)
      if (h$widths[k] > 1) {
        hid <- merge_ids(hid, r, cols)
        if (nzchar(h$values[k])) for (j in cols) hcls[[r]][[j]] <- c(hcls[[r]][[j]], "bb-thin")
      }
      start <- start + h$widths[k]
    }
  }
  if (H > 1) hid <- vmerge(hid, hdr, seq_len(nc))
  for (m in tb$hmerges) hid <- merge_ids(hid, m$i, m$j)
  for (j in seq_len(nc)) { hcls[[1]][[j]] <- c(hcls[[1]][[j]], "bt-thick"); hcls[[H]][[j]] <- c(hcls[[H]][[j]], "bb-hdr") }
  # 表身
  body <- as.matrix(tb$df); B <- nrow(body)
  bid <- matrix(seq_len(B * nc), B, nc)
  if (B > 0) {
    if (length(tb$merge_v)) bid <- vmerge(bid, body, tb$merge_v)
    for (m in tb$merges) bid <- merge_ids(bid, m$i, m$j)
    bcls <- lapply(seq_len(B), function(r) lapply(seq_len(nc), function(j) c(
      if (j %in% tb$left) "al" else "ac",
      if (r %in% tb$seps && r < B) "bb-thin",
      if (r == B) "bb-thick",
      if (r %in% tb$bold_rows) "bold")))
  }
  htmltools::tags$table(class = "apa",
    htmltools::tags$thead(render_grid(hdr, hid, hcls, "th")),
    if (B > 0) htmltools::tags$tbody(render_grid(body, bid, bcls)))
}

table_html <- function(tb, no) {
  htmltools::div(class = "apa-block",
    htmltools::div(class = "apa-no", paste0(item_word(tb), no)),
    htmltools::div(class = "apa-title", md_html(tb$title)),
    htmltools::div(class = "apa-ft", html_table(tb)),
    htmltools::div(class = "apa-note", lapply(tb$notes, function(n) htmltools::div(md_html(n)))),
    if (length(tb$writeup)) htmltools::div(class = "apa-wu",
      htmltools::div(class = "apa-wu-head",
        htmltools::span(if (identical(tb$lang, "en")) "Example write-up" else "寫法範例（可直接改寫進論文）"),
        htmltools::tags$button(type = "button", class = "btn btn-xs apa-wu-copy",
          onclick = paste0("var t=this.parentNode.nextSibling.innerText,b=this;",
            "var fb=function(){var a=document.createElement('textarea');a.value=t;document.body.appendChild(a);a.select();document.execCommand('copy');a.remove();};",
            "try{navigator.clipboard.writeText(t).catch(fb);}catch(e){fb();}",
            "b.textContent='✓';setTimeout(function(){b.textContent='", if (identical(tb$lang, "en")) "Copy" else "複製", "'},1200);"),
          if (identical(tb$lang, "en")) "Copy" else "複製")),
      htmltools::div(class = "apa-wu-body", lapply(wu_fill(tb, no), function(p) htmltools::p(md_html(p))))))
}

# ---- Word 匯出 ----
# preface：放在最前面的「資料處理」一節（清理步驟的文字說明），沒有清理步驟時不加
write_docx <- function(tables, path, preface = character(), writeup = TRUE) {
  doc <- officer::read_docx()
  doc <- officer::body_set_default_section(doc, officer::prop_section(
    page_margins = officer::page_mar(top = 1, bottom = 1, left = 1, right = 1)))
  para <- function(chunks, after = 0) {
    officer::fpar(values = chunks, fp_p = officer::fp_par(padding.bottom = after, line_spacing = 1.2))
  }
  if (length(preface)) {
    doc <- officer::body_add_fpar(doc, para(md_ftext("資料處理", bold = TRUE), after = 4))
    for (p in preface) doc <- officer::body_add_fpar(doc, officer::fpar(values = md_ftext(p),
      fp_p = officer::fp_par(padding.bottom = 6, line_spacing = 1.5, text.align = "justify")))
    doc <- officer::body_add_par(doc, "")
  }
  no <- item_numbers(tables)
  for (k in seq_along(tables)) {
    tb <- tables[[k]]
    doc <- officer::body_add_fpar(doc, para(md_ftext(paste0(item_word(tb), no[k]), bold = TRUE)))
    doc <- officer::body_add_fpar(doc, para(md_ftext(tb$title), after = 4))
    if (is_fig(tb)) {
      f <- tempfile(fileext = ".png"); fig_png(tb, f, res = 300)
      doc <- officer::body_add_img(doc, f, width = 6.3, height = 6.3 * fig_height(tb) / 6.5)
    } else doc <- flextable::body_add_flextable(doc, build_flextable(tb), align = "left")
    for (n in tb$notes) doc <- officer::body_add_fpar(doc, para(md_ftext(n)))
    # 寫法範例：灰色字，標明是範例，改寫後刪除
    if (isTRUE(writeup) && !is_fig(tb) && length(tb$writeup)) {
      grey <- function(ch) lapply(ch, function(x) { x$pr$color <- "#7F7F7F"; x })
      doc <- officer::body_add_fpar(doc, officer::fpar(values = grey(md_ftext(if (identical(tb$lang, "en")) "[Example write-up]" else "【寫法範例】", bold = TRUE)),
                                                      fp_p = officer::fp_par(padding.top = 6)))
      for (p in wu_fill(tb, no[k])) doc <- officer::body_add_fpar(doc, officer::fpar(values = grey(md_ftext(p)),
        fp_p = officer::fp_par(padding.bottom = 4, line_spacing = 1.5, text.align = "justify")))
    }
    doc <- officer::body_add_par(doc, "")
  }
  print(doc, target = path)
  invisible(path)
}
