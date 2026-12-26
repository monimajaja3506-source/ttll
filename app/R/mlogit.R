# 多元（多項式）邏輯斯迴歸：依變項為無序類別（3 類以上）
# 估計：nnet::multinom（加權時以正規化權數估計，標準誤採三明治穩健標準誤，與 Stata pweight 相同）
# 標準誤：一般（Hessian 反矩陣）／穩健 HC1（分數函數三明治）
# 每個變項的整體檢定：概似比檢定（移除該變項；加權或穩健標準誤時改用 Wald 檢定）

mlog_fit_core <- function(dd, safe, w) {
  fml <- stats::as.formula(paste("y ~", if (length(safe)) paste(safe, collapse = " + ") else "1"))
  utils::capture.output(fit <- tryCatch(nnet::multinom(fml, data = dd, weights = w, maxit = 1000, trace = FALSE, model = FALSE), error = function(e) e))
  fit
}

# 係數矩陣（列 = 非參照類別，欄 = 常數 + 預測變項）轉成向量，並計算 Hessian 與分數
mlog_mats <- function(fit, X, Y, w) {
  B <- stats::coef(fit); if (is.null(dim(B))) B <- matrix(B, nrow = 1)
  K <- nrow(B); P <- ncol(X)
  eta <- cbind(0, X %*% t(B)); eta <- eta - apply(eta, 1, max)
  pr <- exp(eta); pr <- pr / rowSums(pr); pj <- pr[, -1, drop = FALSE]
  # 分數：x_i (1{y=j} − p_ij) w_i，依「類別 j 內的參數」排列
  S <- do.call(cbind, lapply(seq_len(K), function(j) X * ((Y[, j] - pj[, j]) * w)))
  H <- matrix(0, K * P, K * P)
  for (j in seq_len(K)) for (l in j:K) {
    v <- if (j == l) pj[, j] * (1 - pj[, j]) else -pj[, j] * pj[, l]
    blk <- crossprod(X, X * (v * w)); ij <- (j - 1) * P + seq_len(P); il <- (l - 1) * P + seq_len(P)
    H[ij, il] <- blk; H[il, ij] <- t(blk)
  }
  list(b = as.vector(t(B)), H = H, S = S, K = K, P = P)
}

fit_mlogit <- function(r, ctx, ao = list()) {
  if (!length(r$dv) || !length(c(r$iv, r$ctrl))) return(NULL)
  dv <- r$dv[1]
  x <- ctx$dat[[dv]]; lv <- var_levels(x, dv, ctx$meta)
  if (nrow(lv) < 3) return(list(error = sprintf(T_("「%s」少於 3 個類別，請改用邏輯斯迴歸。"), lab(dv, ctx))))
  if (nrow(lv) > 10) return(list(error = sprintf(T_("「%s」有 %d 個不同的值，類別太多，不適合多元邏輯斯迴歸。"), lab(dv, ctx), nrow(lv))))
  base <- ao$ml_base %||% ""; if (!nzchar(base) || !base %in% lv$value) base <- lv$value[1]
  levs <- c(base, setdiff(lv$value, base))
  preds <- c(r$ctrl, r$iv)
  ex <- lapply(preds, function(v) expand_var(ctx$dat[[v]], v, get_type(v, ctx), ctx$meta))
  Xd <- do.call(cbind, lapply(ex, `[[`, "X"))
  rows <- do.call(rbind, Map(function(e, v) cbind(e$rows, var = v, section = if (v %in% r$iv) T_("自變項") else T_("控制變項")), ex, preds))
  keys <- names(Xd); safe <- paste0("x", seq_along(keys)); names(Xd) <- safe
  dd <- data.frame(y = factor(as.character(x), levels = levs), Xd)
  dd$.w <- if (is.null(ctx$w)) 1 else ctx$w
  dd <- dd[stats::complete.cases(dd), , drop = FALSE]
  dd$y <- droplevels(dd$y)
  keep <- vapply(safe, function(s) stats::var(dd[[s]]) > 0, logical(1)); safe <- safe[keep]; keys <- keys[keep]
  n <- nrow(dd); J <- nlevels(dd$y)
  if (J < 3) return(list(error = T_("有效樣本中依變項少於 3 個類別。")))
  if (!length(safe) || n <= (length(safe) + 1) * (J - 1)) return(list(error = T_("有效樣本數不足，無法估計模型。")))
  if (levels(dd$y)[1] != base) return(list(error = T_("參照組在有效樣本中沒有觀察值，請改選其他參照組。")))
  wtd <- !is.null(ctx$w); w <- if (wtd) dd$.w / mean(dd$.w) else rep(1, n)
  fit <- mlog_fit_core(dd, safe, w)
  if (inherits(fit, "error")) return(list(error = paste(T_("模型無法估計："), conditionMessage(fit))))
  X <- cbind(1, as.matrix(dd[, safe, drop = FALSE])); Y <- sapply(levels(dd$y)[-1], function(l) as.numeric(dd$y == l))
  m <- mlog_mats(fit, X, Y, w)
  Hi <- tryCatch(solve(m$H), error = function(e) NULL)
  if (is.null(Hi)) return(list(error = T_("模型無法估計：資訊矩陣不可逆（可能有完全分離或類別樣本太少）。")))
  se_type <- if (wtd) "robust" else if ((ctx$opts$se %||% "classic") %in% c("HC1", "HC3")) "HC1" else "classic"
  V <- if (se_type == "classic") Hi else { p <- ncol(m$S); Hi %*% (crossprod(m$S) * n / (n - p)) %*% Hi }
  se <- sqrt(diag(V)); P <- m$P; K <- m$K
  cats <- levels(dd$y)[-1]
  co <- do.call(rbind, lapply(seq_len(K), function(j) {
    ix <- (j - 1) * P + seq_len(P)
    data.frame(cat = cats[j], key = c("(const)", keys), B = m$b[ix], SE = se[ix], stringsAsFactors = FALSE)
  }))
  co$p <- 2 * stats::pnorm(-abs(co$B / co$SE)); co$OR <- exp(co$B)
  co$lo <- co$B - stats::qnorm(.975) * co$SE; co$hi <- co$B + stats::qnorm(.975) * co$SE
  # 模型與各變項的整體檢定
  ll1 <- -fit$deviance / 2
  f0 <- mlog_fit_core(dd, character(), w); ll0 <- -f0$deviance / 2
  info <- list(N = n, J = J, k = length(safe), m2ll = -2 * ll1, se_type = se_type, wtd = wtd)
  wald_of <- function(idx) { b <- m$b[idx]; s <- tryCatch(as.numeric(t(b) %*% solve(V[idx, idx], b)), error = function(e) NA)
    c(s, length(idx), stats::pchisq(s, length(idx), lower.tail = FALSE)) }
  use_wald <- se_type != "classic"
  if (!use_wald) { info$chi <- 2 * (ll1 - ll0); info$df <- length(safe) * K; info$chip <- stats::pchisq(info$chi, info$df, lower.tail = FALSE) }
  else { wt <- wald_of(unlist(lapply(seq_len(K), function(j) (j - 1) * P + 1 + seq_along(safe)))); info$chi <- wt[1]; info$df <- wt[2]; info$chip <- wt[3]; info$wald <- TRUE }
  cs <- 1 - exp(2 / n * (ll0 - ll1)); info$nk <- cs / (1 - exp(2 * ll0 / n)); info$mcf <- 1 - ll1 / ll0
  # 各變項（類別變項的所有虛擬變項一起）
  vt <- lapply(preds, function(v) {
    kv <- which(keys == v | startsWith(keys, paste0(v, "::")))
    if (!length(kv)) return(NULL)
    if (use_wald) { wt <- wald_of(unlist(lapply(seq_len(K), function(j) (j - 1) * P + 1 + kv))); return(data.frame(v = v, chi = wt[1], df = wt[2], p = wt[3])) }
    f1 <- mlog_fit_core(dd, safe[-kv], w)
    if (inherits(f1, "error")) return(NULL)
    chi <- f1$deviance - fit$deviance; dfv <- length(kv) * K
    data.frame(v = v, chi = chi, df = dfv, p = stats::pchisq(chi, dfv, lower.tail = FALSE), m2ll = f1$deviance)
  })
  vt <- do.call(rbind, Filter(Negate(is.null), vt))
  # 預測正確率
  pr <- stats::fitted(fit); if (is.null(dim(pr))) pr <- cbind(1 - pr, pr)
  info$hit <- sum(w * (max.col(pr, ties.method = "first") == as.integer(dd$y))) / sum(w)
  labs_all <- lv$label[match(levels(dd$y), lv$value)]
  list(co = co, rows = rows, info = info, vt = vt, dv_lab = lab(dv, ctx), dv = dv, base_lab = labs_all[1], cat_labs = labs_all[-1],
       cats = cats, keys = keys, n_by = table(dd$y))
}

mlogit_tables <- function(r, ctx, ao = list()) {
  f <- fit_mlogit(r, ctx, ao)
  if (is.null(f)) return(list())
  if (!is.null(f$error)) return(msg_table(T_("多元邏輯斯迴歸分析"), f$error))
  d <- ctx$opts$d; mg <- ctx$opts$marginal; o <- ctx$opts
  stats_cols <- c(if (!isFALSE(o$show_b)) c("B", "SE"), if (isTRUE(o$show_or)) "OR")
  if (!length(stats_cols)) stats_cols <- c("B", "SE")
  if (isTRUE(o$show_ci)) stats_cols <- c(stats_cols, "ci")
  ci_or <- "OR" %in% stats_cols; star_on <- intersect(c("B", "OR"), stats_cols)[1]
  ns <- length(stats_cols); K <- length(f$cats)
  stat_lab <- c(B = "<i>B</i>", SE = "<i>SE</i>", OR = "Exp(<i>B</i>)", ci = "95% CI")
  allrows <- f$rows[!duplicated(f$rows$key), ]
  allrows <- rbind(allrows[allrows$section == T_("控制變項"), ], allrows[allrows$section == T_("自變項"), ])
  cell <- function(cat, key, s) {
    rr <- f$co[f$co$cat == cat & f$co$key == key, ]
    if (!nrow(rr)) return("")
    switch(s, B = paste0(fmt(rr$B, d), if (star_on == "B") stars(rr$p, mg) else ""), SE = fmt(rr$SE, d),
           OR = paste0(fmt(rr$OR, d), if (star_on == "OR") stars(rr$p, mg) else ""), ci = ci_txt(rr$lo, rr$hi, d, ci_or))
  }
  body <- lapply(seq_len(nrow(allrows)), function(i) {
    rr <- allrows[i, ]
    c(rr$section, rr$label, unlist(lapply(f$cats, function(ct) if (rr$header) rep("", ns) else vapply(stats_cols, function(s) cell(ct, rr$key, s), ""))))
  })
  const <- c(T_("常數"), T_("常數"), unlist(lapply(f$cats, function(ct) vapply(stats_cols, function(s) if (s %in% c("B", "SE")) cell(ct, "(const)", s) else "", ""))))
  one <- function(v) c(v, rep("", ns * K - 1))
  inf <- f$info
  info_rows <- Filter(Negate(is.null), list(
    c(T_("模型資訊"), "<i>N</i>", one(as.character(inf$N))),
    if (!inf$wtd) c(T_("模型資訊"), "−2LL", one(fmt(inf$m2ll, d))),
    c(T_("模型資訊"), if (isTRUE(inf$wald)) sprintf("Wald χ²(%d)", inf$df) else sprintf(T_("模型 χ²(%d)"), inf$df), one(paste0(fmt(inf$chi, d), stars(inf$chip, mg)))),
    if (!inf$wtd) c(T_("模型資訊"), "Nagelkerke <i>R</i>²", one(fmt(inf$nk, d, FALSE))),
    if (!inf$wtd) c(T_("模型資訊"), "McFadden <i>R</i>²", one(fmt(inf$mcf, d, FALSE))),
    c(T_("模型資訊"), T_("預測正確率"), one(sprintf("%s%%", fmt(100 * inf$hit, 1))))))
  mat <- rbind(do.call(rbind, body), const, do.call(rbind, info_rows))
  df <- as.data.frame(mat, stringsAsFactors = FALSE)
  nb <- length(body)
  merges <- list(list(i = nb + 1, j = 1:2))
  if (ns * K > 1) for (k in seq_along(info_rows)) merges[[length(merges) + 1]] <- list(i = nb + 1 + k, j = 2 + seq_len(ns * K))
  top1 <- list(values = c(T_("變項"), paste0(T_("依變項："), f$dv_lab)), widths = c(2, ns * K))
  top2 <- list(values = c(T_("變項"), sprintf(T_("%s vs. %s"), f$cat_labs, f$base_lab)), widths = c(2, rep(ns, K)))
  se_note <- switch(inf$se_type, robust = T_("加權分析的標準誤為穩健標準誤（三明治估計），模型與各變項的整體檢定為 Wald 檢定；加權時無法計算 −2LL 與虛擬 <i>R</i>²。"),
                    HC1 = T_("標準誤為穩健標準誤（Huber–White，HC1）；模型整體檢定為穩健 Wald 檢定。"), NULL)
  notes <- c(sprintf(T_("參照組為「%s」；各欄為該類別相對於參照組的對數勝算係數，係數為正表示該變項愈高，愈可能屬於該類別而非參照組。"), f$base_lab),
             sprintf(T_("各類別人數：%s。"), paste(sprintf(T_("%s（<i>n</i> = %d）"), c(f$base_lab, f$cat_labs), as.integer(f$n_by)), collapse = T_("、"))),
             if ("ci" %in% stats_cols) (if (ci_or) T_("95% CI 為 Exp(<i>B</i>) 的 95% 信賴區間。") else T_("95% CI 為 <i>B</i> 的 95% 信賴區間。")),
             weight_note(ctx), se_note, star_note(mg))
  tab1 <- apa_table(T_("多元邏輯斯迴歸分析模型"), df, labels = c(T_("變項"), T_("變項"), rep(stat_lab[stats_cols], K)), top = list(top1, top2),
                    seps = c(sum(allrows$section == T_("控制變項")), nb, nb + 1), merge_v = 1, merges = merges, left = 2, notes = notes,
                    hmerges = list(list(i = 1:3, j = 1:2)),
                    writeup = wu_mlogit(f, ctx))
  out <- list(tab1)
  if (!is.null(f$vt) && nrow(f$vt)) {
    vt <- f$vt
    lr <- !isTRUE(inf$wald)
    d2 <- data.frame(a = vapply(vt$v, lab, "", ctx = ctx), chi = paste0(fmt(vt$chi, d), stars(vt$p, mg)), df = as.character(vt$df), p = fmt_p(vt$p), stringsAsFactors = FALSE)
    out <- c(out, list(apa_table(if (lr) T_("各變項的概似比檢定") else T_("各變項的 Wald 檢定"), d2, labels = c(T_("變項"), "χ²", "<i>df</i>", "<i>p</i>"),
      notes = c(if (lr) T_("χ² 為移除該變項後 −2LL 的增加量，檢定該變項對整體類別歸屬是否有顯著效果（同 SPSS「概似比檢定」）。")
                else T_("檢定該變項在所有類別的係數是否同時為 0。"), star_note(mg)))))
  }
  out
}

wu_mlogit <- function(f, ctx) {
  d <- ctx$opts$d; inf <- f$info
  head <- sprintf(T_("多元邏輯斯迴歸分析結果如{TAB}所示（參照組為「%s」）。"), f$base_lab)
  model <- if (wu_sig(inf$chip)) sprintf(T_("整體模型達顯著，%s(%d) = %s, %s%s。"), if (isTRUE(inf$wald)) "Wald χ²" else "χ²", inf$df, fmt(inf$chi, 2), wu_p(inf$chip),
                                         if (!inf$wtd) sprintf(", Nagelkerke <i>R</i>² = %s", fmt(inf$nk, 3, FALSE)) else "")
           else sprintf(T_("整體模型未達顯著，%s(%d) = %s, %s。"), if (isTRUE(inf$wald)) "Wald χ²" else "χ²", inf$df, fmt(inf$chi, 2), wu_p(inf$chip))
  rl <- f$rows; ivk <- rl$key[rl$section == T_("自變項") & !rl$header]
  if (!any(f$co$key %in% ivk & !is.na(f$co$p) & f$co$p < .05))
    return(wu_par(head, model, sprintf(T_("與「%s」相比，各自變項對屬於其他類別的勝算皆無顯著效果。"), f$base_lab)))
  per <- vapply(seq_along(f$cats), function(j) {
    co <- f$co[f$co$cat == f$cats[j] & f$co$key %in% ivk, ]
    sg <- co[!is.na(co$p) & co$p < .05, ]
    if (!nrow(sg)) return(sprintf(T_("與「%s」相比，各自變項對屬於「%s」的勝算皆無顯著效果。"), f$base_lab, f$cat_labs[j]))
    s <- vapply(seq_len(nrow(sg)), function(i) sprintf(T_("%s的係數為%s（<i>B</i> = %s, <i>OR</i> = %s, %s）"),
      wu_q(rl$label[rl$key == sg$key[i]][1]), wu_dir(sg$B[i]), fmt(sg$B[i], d), fmt(sg$OR[i], 2), wu_p(sg$p[i])), "")
    sprintf(T_("與「%s」相比，屬於「%s」的勝算方面，%s。"), f$base_lab, f$cat_labs[j], wu_and(s))
  }, "")
  wu_par(head, model, paste(per, collapse = if (wu_en()) " " else ""),
         T_("係數為正表示該變項愈高（或屬於該組），愈可能屬於該類別而非參照組；勝算比（<i>OR</i>）表示變項增加一單位時相對勝算變為幾倍。"))
}
