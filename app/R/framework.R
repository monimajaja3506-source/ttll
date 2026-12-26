# 研究架構圖：依分析設定自動畫出變項之間的關係
# 概念圖（不含數字，可標假設編號 H1、H2…）放在結果最前面；結果圖（線上標係數）放在最後
# 適用：線性／邏輯斯／序位邏輯斯迴歸、中介、調節、被調節的中介、多層次模型、CB-SEM、PLS-SEM、GSEM
#
# 選項（ctx$opts）：fw_show（附研究架構圖）、fw_result（附結果圖）、fw_hyp（標假設編號）

FW_ANALYSES <- c("lm", "logit", "ologit", "med", "mod", "hlm", "hlogit", "sem", "pls", "gsem")

fw_nodes <- function(id, label, shape = "rect", top = FALSE) data.frame(id = id, label = label, shape = rep_len(shape, length(id)), r2 = rep_len("", length(id)),
                                                            top = rep_len(top, length(id)), stringsAsFactors = FALSE)
fw_edges <- function(from, to, dashed = FALSE, role = "path")
  data.frame(from = from, to = rep_len(to, length(from)), label = rep_len("", length(from)), dashed = rep_len(dashed, length(from)),
             role = rep_len(role, length(from)), stringsAsFactors = FALSE)

# 控制變項方塊：一個方塊列出全部控制變項，用虛線指向每個內生變項
fw_ctrl <- function(g, ctrl, endo, ctx) {
  ctrl <- unique(ctrl[nzchar(ctrl)])
  if (!length(ctrl)) return(g)
  cn <- fw_nodes(".ctrl", paste0(T_("控制變項："), paste(vapply(ctrl, lab, "", ctx = ctx), collapse = T_("、"))), "group")
  if (!is.null(g$nodes$fx)) { cn$fx <- NA_real_; cn$fy <- NA_real_ }
  g$nodes <- rbind(g$nodes, cn)
  # 有多個內生變項（中介）時只畫一條虛線指向最終依變項，避免虛線穿過其他方塊；註中說明控制變項納入每個模型
  if (length(endo) > 1) g$ctrl_all <- TRUE
  g$edges <- rbind(g$edges, fw_edges(".ctrl", endo[length(endo)], TRUE, "ctrl"))
  g
}
# 指向某條路徑（from → to）的箭頭
fw_to_edge <- function(g, src, from, to) {
  k <- which(g$edges$from == from & g$edges$to == to)[1]
  if (is.na(k)) return(g)
  g$edges <- rbind(g$edges, fw_edges(src, paste0("edge:", k), FALSE, "mod"))
  g
}

# 各分析的變項關係
fw_graph <- function(an, r, ms, ctx, o) {
  L <- function(v) lab(v, ctx)
  g <- list(nodes = fw_nodes(character(), character()), edges = fw_edges(character(), character()))
  add_n <- function(g, v, label = L(v), top = FALSE) {
    if (v %in% g$nodes$id) return(g)
    nn <- fw_nodes(v, label, top = top); if (!is.null(g$nodes$fx)) { nn$fx <- NA_real_; nn$fy <- NA_real_ }
    g$nodes <- rbind(g$nodes, nn); g
  }
  add_e <- function(g, a, b) { if (!any(g$edges$from == a & g$edges$to == b)) g$edges <- rbind(g$edges, fw_edges(a, b)); g }
  if (an %in% c("lm", "logit", "ologit")) {
    ms <- Filter(function(s) length(s$dv) && length(c(s$iv, s$ctrl)), ms)
    if (!length(ms)) return(NULL)
    ivs <- unique(unlist(lapply(ms, `[[`, "iv"))); dvs <- unique(vapply(ms, function(s) s$dv[1], ""))
    ctrl <- setdiff(unique(unlist(lapply(ms, `[[`, "ctrl"))), ivs)
    for (v in ivs) g <- add_n(g, v)
    for (v in dvs) g <- add_n(g, v)
    for (s in ms) for (v in s$iv) g <- add_e(g, v, s$dv[1])
    if (!length(ivs)) return(NULL)
    return(fw_ctrl(g, ctrl, dvs, ctx))
  }
  if (an == "med") {
    X <- r$iv; Ms <- r$med; Y <- r$dv; W <- r$mod
    if (!length(X) || !length(Ms) || !length(Y)) return(NULL)
    serial <- identical(o$med_struct, "serial") && length(Ms) >= 2
    for (v in c(X, Ms, Y)) g <- add_n(g, v)
    for (i in seq_along(Ms)) {
      g <- add_e(g, X, Ms[i])
      if (serial && i > 1) for (j in seq_len(i - 1)) g <- add_e(g, Ms[j], Ms[i])
    }
    for (m in Ms) g <- add_e(g, m, Y)
    g <- add_e(g, X, Y)
    # 序列中介：Hayes 的排法，中介變項在上排依序排開，自變項、依變項在下排兩側
    if (serial) {
      g$nodes$fx <- NA_real_; g$nodes$fy <- NA_real_
      g$nodes[g$nodes$id == X, c("fx", "fy")] <- c(.12, .28); g$nodes[g$nodes$id == Y, c("fx", "fy")] <- c(.88, .28)
      xs <- if (length(Ms) == 1) .5 else seq(.3, .7, length.out = length(Ms))
      for (i in seq_along(Ms)) g$nodes[g$nodes$id == Ms[i], c("fx", "fy")] <- c(xs[i], .78)
    }
    if (length(W) && !serial) {
      g <- add_n(g, W)
      wp <- o$med_wpaths %||% "a"
      if ("a" %in% wp) for (m in Ms) g <- fw_to_edge(g, W, X, m)
      if ("b" %in% wp) for (m in Ms) g <- fw_to_edge(g, W, m, Y)
      if ("c" %in% wp) g <- fw_to_edge(g, W, X, Y)
    }
    return(fw_ctrl(g, r$ctrl, c(Ms, Y), ctx))
  }
  if (an == "mod") {
    if (!length(r$iv) || !length(r$mod) || !length(r$dv)) return(NULL)
    for (v in c(r$iv, r$dv, r$mod)) g <- add_n(g, v)
    g <- add_e(g, r$iv, r$dv); g <- fw_to_edge(g, r$mod, r$iv, r$dv)
    return(fw_ctrl(g, r$ctrl, r$dv, ctx))
  }
  if (an %in% c("hlm", "hlogit")) {
    if (!length(r$dv) || !length(c(r$l1, r$l2))) return(NULL)
    g <- add_n(g, r$dv)
    for (v in r$l1) { g <- add_n(g, v); g <- add_e(g, v, r$dv) }
    for (v in r$l2) { g <- add_n(g, v, paste0(L(v), T_("（第二層）")), top = TRUE); g <- add_e(g, v, r$dv) }
    for (pr in o$hlm_cross %||% character()) {
      ab <- strsplit(pr, "|", fixed = TRUE)[[1]]
      if (length(ab) == 2 && ab[1] %in% r$l2 && ab[2] %in% r$l1) g <- fw_to_edge(g, ab[1], ab[2], r$dv)
    }
    return(g)
  }
  NULL
}

# 假設編號：研究變項之間的路徑與調節箭頭，依順序 H1、H2…（控制變項與虛線不編號）
fw_hyp_labels <- function(ed) {
  k <- which(ed$role %in% c("path", "mod") & !ed$dashed)
  lb <- rep("", nrow(ed)); lb[k] <- paste0("H", seq_along(k))
  lb
}

# ---- 結果圖的係數 ----
# 迴歸：每個依變項取最後一個模型；線性為 β，邏輯斯、序位邏輯斯為 B
fw_reg_labels <- function(g, an, ms, ctx) {
  d <- ctx$opts$d; mg <- ctx$opts$marginal
  ms <- Filter(function(s) length(s$dv) && length(c(s$iv, s$ctrl)), ms)
  lb <- rep("", nrow(g$edges)); r2 <- stats::setNames(rep("", nrow(g$nodes)), g$nodes$id)
  for (dv in unique(vapply(ms, function(s) s$dv[1], ""))) {
    s <- Filter(function(x) identical(x$dv[1], dv), ms); s <- s[[length(s)]]; s$light <- TRUE
    co <- NULL
    if (an == "ologit") {
      if (!is.null(ctx$w)) return(NULL)
      preds <- c(s$iv, s$ctrl)
      ex <- lapply(preds, function(v) expand_var(ctx$dat[[v]], v, get_type(v, ctx), ctx$meta))
      X <- do.call(cbind, lapply(ex, `[[`, "X")); keys <- names(X); names(X) <- paste0("x", seq_along(keys))
      dd <- data.frame(y = factor(ctx$dat[[dv]]), X); dd <- dd[stats::complete.cases(dd), , drop = FALSE]; dd$y <- droplevels(dd$y)
      fit <- tryCatch(MASS::polr(stats::as.formula(paste("y ~", paste(names(X), collapse = "+"))), data = dd, Hess = TRUE), error = function(e) NULL)
      if (is.null(fit)) next
      ct <- summary(fit)$coefficients[names(X), , drop = FALSE]
      co <- data.frame(key = keys, B = ct[, 1], p = 2 * stats::pnorm(-abs(ct[, 3])), beta = NA, stringsAsFactors = FALSE)
    } else {
      f <- fit_model(s, ctx, if (an == "lm") "linear" else "logistic")
      if (is.null(f) || !is.null(f$error)) next
      co <- f$co
      if (an == "lm") r2[[dv]] <- paste0("<i>R</i>² = ", fmt(f$info$R2, d, FALSE))
    }
    for (k in which(g$edges$to == dv & g$edges$role == "path")) {
      row <- co[co$key == g$edges$from[k], ]
      if (nrow(row) != 1) { lb[k] <- if (any(startsWith(co$key, paste0(g$edges$from[k], "::")))) T_("（見表）") else ""; next }
      lb[k] <- if (an == "lm") paste0(fmt(row$beta, d, FALSE), stars(row$p, mg)) else paste0(fmt(row$B, d), stars(row$p, mg))
    }
  }
  list(edge = lb, r2 = r2)
}

# 中介、調節：每個內生變項各一條迴歸（含交互作用項），線上為 B
fw_proc_labels <- function(g, an, r, ctx, o) {
  d <- ctx$opts$d; mg <- ctx$opts$marginal
  ed <- g$edges; endo <- unique(ed$to[ed$role == "path"])
  # 數值版的變項：連續變項（調節分析用 z 分數，被調節的中介用平均數中心化）；兩組的類別變項為 0／1
  num <- function(v, z) {
    x <- ctx$dat[[v]]; t <- get_type(v, ctx)
    if (!identical(t, "cont")) {
      lv <- var_levels(x, v, ctx$meta)$value
      if (length(lv) != 2) return(NULL)
      return(ifelse(is.na(x), NA, as.numeric(as.character(x) != t)))
    }
    x <- as.numeric(x); m <- wmean(x, ctx$w)
    if (z) (x - m) / wsd(x, ctx$w) else x - m
  }
  z <- an == "mod"
  modk <- which(startsWith(ed$to, "edge:"))
  cx <- ctx; lb <- rep("", nrow(ed)); r2 <- stats::setNames(rep("", nrow(g$nodes)), g$nodes$id)
  vars <- unique(c(ed$from[ed$role %in% c("path", "mod")], endo))
  if (length(modk)) for (v in vars) {
    nv <- num(v, z); if (is.null(nv)) return(list(edge = lb, r2 = r2, note = T_("調節變項或被調節的自變項為多組類別變項，結果圖未標示係數。")))
    cx$dat[[paste0(".n_", v)]] <- nv; cx$vtype[[paste0(".n_", v)]] <- "cont"
  }
  for (y in endo) {
    pk <- which(ed$to == y & ed$role == "path")
    preds <- ed$from[pk]
    use <- if (length(modk)) ifelse(paste0(".n_", preds) %in% names(cx$dat), paste0(".n_", preds), preds) else preds
    ints <- list()
    for (k in modk) {
      tg <- as.integer(sub("^edge:", "", ed$to[k]))
      if (ed$to[tg] != y) next
      w <- ed$from[k]; p <- ed$from[tg]; nm <- paste0(".int_", k)
      cx$dat[[nm]] <- cx$dat[[paste0(".n_", p)]] * cx$dat[[paste0(".n_", w)]]; cx$vtype[[nm]] <- "cont"
      if (!paste0(".n_", w) %in% use) use <- c(use, paste0(".n_", w))
      ints[[length(ints) + 1]] <- list(k = k, col = nm)
    }
    s <- list(dv = y, iv = c(use, vapply(ints, `[[`, "", "col")), ctrl = setdiff(r$ctrl, c(preds, y)), light = TRUE)
    f <- fit_model(s, cx, "linear")
    if (is.null(f) || !is.null(f$error)) next
    lab1 <- function(key) { row <- f$co[f$co$key == key, ]; if (nrow(row) == 1) paste0(fmt(row$B, d), stars(row$p, mg)) else T_("（見表）") }
    for (i in seq_along(pk)) lb[pk[i]] <- lab1(use[i])
    for (it in ints) lb[it$k] <- lab1(it$col)
    r2[[y]] <- paste0("<i>R</i>² = ", fmt(f$info$R2, d, FALSE))
  }
  list(edge = lb, r2 = r2)
}

# ---- 產生研究架構圖與結果圖 ----
# main：該分析已產生的表格與圖；SEM 系列的路徑圖本身就是結果圖
fw_figures <- function(an, r, ms, ctx, o, main) {
  op <- ctx$opts
  out <- list(pre = list(), post = list(), main = main)
  if (!an %in% FW_ANALYSES) return(out)
  show <- isTRUE(op$fw_show); res <- isTRUE(op$fw_result); hyp <- isTRUE(op$fw_hyp)
  mg <- op$marginal
  if (an %in% c("sem", "pls", "gsem")) {
    k <- which(vapply(main, function(x) is_fig(x) && identical(x$kind, "path"), TRUE))
    if (!length(k)) return(out)
    fig <- main[[k[1]]]
    if (show) {
      dat <- fig$data; dat$nodes$r2 <- ""
      dat$edges$role <- ifelse(dat$edges$dashed, "dashed", "path")
      dat$edges$label <- if (hyp) fw_hyp_labels(dat$edges) else ""
      out$pre <- list(apa_figure(T_("研究架構"), "path", dat,
        notes = c(if (any(dat$nodes$shape == "ellipse")) T_("橢圓為潛在變項（構面），長方形為觀察變項。"),
                  if (any(dat$edges$dashed)) T_("虛線為共通潛在變數 <i>L</i>。"),
                  if (hyp) T_("H1、H2…為研究假設，依路徑順序編號。"))))
    }
    if (!res) out$main <- main[-k[1]]
    return(out)
  }
  g <- fw_graph(an, r, ms, ctx, o)
  if (is.null(g) || !nrow(g$edges)) return(out)
  has_ctrl <- any(g$edges$role == "ctrl"); has_mod <- any(startsWith(g$edges$to, "edge:"))
  is_hlm <- an %in% c("hlm", "hlogit")
  base_notes <- c(if (has_ctrl) T_("虛線為控制變項。"), if (isTRUE(g$ctrl_all)) T_("控制變項同時納入每個中介變項與依變項的模型。"),
                  if (has_mod && !is_hlm) T_("指向路徑的箭頭表示調節效果。"),
                  if (is_hlm) T_("標示「第二層」者為第二層變項；指向路徑的箭頭表示跨層交互作用。"))
  if (show) {
    dat <- g; dat$edges$label <- if (hyp) fw_hyp_labels(g$edges) else ""
    out$pre <- list(apa_figure(T_("研究架構"), "path", dat,
      notes = c(base_notes, if (hyp) T_("H1、H2…為研究假設，依路徑順序編號。"))))
  }
  if (res && !is_hlm) {
    lbs <- tryCatch(if (an %in% c("lm", "logit", "ologit")) fw_reg_labels(g, an, ms, ctx) else fw_proc_labels(g, an, r, ctx, o),
                    error = function(e) NULL)
    if (!is.null(lbs)) {
      dat <- g; dat$edges$label <- lbs$edge; dat$nodes$r2 <- unname(lbs$r2[dat$nodes$id])
      what <- if (an == "lm") T_("線上數字為標準化迴歸係數（β），依據每個依變項的最後一個模型。")
              else if (an %in% c("logit", "ologit")) T_("線上數字為未標準化係數（<i>B</i>），依據每個依變項的最後一個模型。")
              else T_("線上數字為未標準化係數（<i>B</i>）；指向路徑的數字為交互作用項的係數。")
      out$post <- list(apa_figure(T_("研究結果"), "path", dat,
        notes = c(what, base_notes, lbs$note, if (an == "ologit") T_("序位邏輯斯迴歸的結果圖未加權。"), star_note(mg))))
    }
  }
  out
}
