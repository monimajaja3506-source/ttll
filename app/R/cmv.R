# 共同方法變異（CMV）檢定
# 參考：Podsakoff et al. (2003)；彭台光、高月慈、林鉦棽（2006）；George & Pandey (2017)；
#       國內期刊實際做法（Harman 單因子、CFA 單因子模型比較、未測潛在方法因子、記號變數）
#
# 方法（o$cmv_methods）：harman、cfa、ulmc、marker
# vars：合併變項（以其題目檢定）或單題變項；marker：理論上無關的記號變數

CMV_METHODS <- c("harman", "cfa", "ulmc", "marker")

# 檢定用的題目：合併變項展開為題目，其他變項本身當一題
cmv_items <- function(ctx, vars) {
  its <- unique(unlist(lapply(vars, function(v) if (v %in% names(ctx$comps)) ctx$comps[[v]] else v)))
  its[vapply(its, function(v) is.numeric(ctx$dat[[v]]), TRUE)]
}

# ---- Harman 單因子檢定：所有題目做未轉軸的主成分分析 ----
cmv_harman <- function(ctx, vars, short = FALSE) {
  d <- ctx$opts$d
  its <- cmv_items(ctx, vars)
  if (length(its) < 3) return(msg_table(T_("Harman 單因子檢定"), T_("至少需要 3 個題目。")))
  X <- as.matrix(ctx$dat[, its, drop = FALSE]); X <- X[stats::complete.cases(X), , drop = FALSE]
  if (nrow(X) < length(its) + 2) return(msg_table(T_("Harman 單因子檢定"), T_("有效樣本數不足。")))
  sdv <- apply(X, 2, stats::sd); if (any(sdv == 0)) return(msg_table(T_("Harman 單因子檢定"), T_("有題目的變異數為 0。")))
  ev <- eigen(stats::cor(X), symmetric = TRUE, only.values = TRUE)$values
  p <- length(ev); first <- ev[1] / p * 100; k1 <- sum(ev > 1); cum <- sum(ev[ev > 1]) / p * 100
  share <- ev[1] / sum(ev[ev > 1]) * 100
  verdict <- if (first >= 50) T_("第一因子解釋變異量達 50% 以上，可能有共同方法變異") else T_("低於 50%，共同方法變異應不嚴重")
  df <- data.frame(a = c(T_("題目數"), T_("有效樣本數"), T_("特徵值大於 1 的因子數"), T_("第一因子特徵值"),
                         T_("第一因子解釋變異量（%）"), T_("特徵值大於 1 的因子累積解釋變異量（%）"), T_("第一因子占已萃取變異的比例（%）"), T_("判斷")),
                   b = c(as.character(p), as.character(nrow(X)), as.character(k1), fmt(ev[1], d), fmt(first, 2), fmt(cum, 2), fmt(share, 2), verdict),
                   stringsAsFactors = FALSE)
  ex <- sprintf(T_("寫法範例：本研究採 Harman 單因子檢定（Podsakoff et al., 2003），將 %d 個題項納入未轉軸之主成分分析，共萃取 %d 個特徵值大於 1 的因子，第一個因子解釋 %s%% 的總變異量，%s Podsakoff 等人（2003）建議的 50%%，%s。"),
                p, k1, fmt(first, 2), if (first < 50) T_("低於") else T_("高於"),
                if (first < 50) T_("顯示本研究共同方法變異的問題並不嚴重") else T_("顯示可能存在共同方法變異，需以其他方法進一步檢驗"))
  notes <- c(T_("將所有題目納入未轉軸的主成分分析；若只萃取出一個因子，或第一個因子解釋大部分變異（一般以 50% 為標準，Podsakoff et al., 2003），表示可能有共同方法變異。"),
             T_("Harman 單因子檢定只能偵測、無法排除共同方法變異，且受題數影響（彭台光等，2006）；Fuller 等人（2016）的模擬發現，共同方法變異需達約 70% 才會明顯膨脹相關，宜搭配其他方法並審慎說明（George & Pandey, 2017）。"),
             if (!is.null(ctx$w)) T_("本檢定未使用加權。"),
             if (!short) ex)
  list(apa_table(T_("Harman 單因子檢定"), df, labels = c(T_("項目"), T_("結果")), left = 1:2,
                 notes = c(notes, if (short) ex)))
}

# ---- CFA 模型比較：假設的多因子模型 vs 合併最相關兩構面的模型 vs 單因子模型 ----
cmv_lat <- function(ctx, vars) Filter(function(v) v %in% names(ctx$comps) && length(ctx$comps[[v]]) >= 2, vars)

cmv_cfa <- function(ctx, vars, o) {
  ttl <- T_("驗證性因素分析之模型比較（共同方法變異）")
  lat <- cmv_lat(ctx, vars)
  if (length(lat) < 2) return(msg_table(ttl, T_("至少需要 2 個題數 2 題以上的合併變項。")))
  b <- sem_build(ctx, lat)
  if (!is.null(b$error)) return(msg_table(ttl, b$error))
  fs <- names(b$meas); d <- ctx$opts$d
  syn_k <- sem_syntax(b, list())
  r1 <- sem_run(b, syn_k, o)
  if (!is.null(r1$error)) return(msg_table(ttl, r1$error))
  # 相關最高的兩個構面合併
  ss <- lavaan::standardizedSolution(r1$fit); cv <- ss[ss$op == "~~" & ss$lhs != ss$rhs & ss$lhs %in% fs & ss$rhs %in% fs, ]
  top <- cv[which.max(abs(cv$est.std)), ]
  merged <- c(top$lhs, top$rhs)
  rest <- setdiff(fs, merged)
  syn_m <- paste(c(paste("FM =~", paste(unlist(b$meas[merged]), collapse = " + ")),
                   vapply(rest, function(f) paste(f, "=~", paste(b$meas[[f]], collapse = " + ")), "")), collapse = "\n")
  syn_1 <- paste("G =~", paste(unlist(b$meas), collapse = " + "))
  models <- list(list(n = sprintf(T_("假設模型（%d 因子）"), length(fs)), syn = syn_k, r = r1))
  if (length(fs) >= 3) models[[2]] <- list(n = sprintf(T_("%d 因子模型（合併%s與%s）"), length(fs) - 1, b$lab_map[[top$lhs]], b$lab_map[[top$rhs]]), syn = syn_m)
  models[[length(models) + 1]] <- list(n = T_("單因子模型（所有題目負荷於同一因子）"), syn = syn_1)
  for (i in seq_along(models)) if (is.null(models[[i]]$r)) models[[i]]$r <- sem_run(b, models[[i]]$syn, o)
  base <- models[[1]]$r$fit; fv0 <- fit_values(base)
  rows <- lapply(models, function(m) {
    if (!is.null(m$r$error)) return(c(m$n, rep("", 9), T_("無法估計")))
    f <- fit_values(m$r$fit)
    lr <- if (identical(m$r$fit, base)) NULL else tryCatch(suppressWarnings(lavaan::lavTestLRT(base, m$r$fit)), error = function(e) NULL)
    c(m$n, fmt(f$chisq, d), as.character(round(f$df)), fmt(f$chisq / f$df, d), fmt(f$cfi, d, FALSE), fmt(f$tli, d, FALSE),
      fmt(f$rmsea, d, FALSE), fmt(f$srmr, d, FALSE),
      if (is.null(lr)) "—" else paste0(fmt(lr[2, "Chisq diff"], d), stars(lr[2, "Pr(>Chisq)"], ctx$opts$marginal)),
      if (is.null(lr)) "—" else as.character(lr[2, "Df diff"]), if (is.null(lr)) "—" else fmt(f$cfi - fv0$cfi, d, FALSE))
  })
  df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  one <- models[[length(models)]]$r
  better <- is.null(one$error) && fit_values(one$fit)$cfi < fv0$cfi
  ex <- if (is.null(one$error)) sprintf(T_("寫法範例：本研究以驗證性因素分析比較假設的 %d 因子模型與單因子模型，單因子模型的適配度（CFI = %s、RMSEA = %s）明顯較假設模型（CFI = %s、RMSEA = %s）差，%s，顯示各構念可以區分，共同方法變異應不致嚴重影響研究結果。"),
    length(fs), fmt(fit_values(one$fit)$cfi, d, FALSE), fmt(fit_values(one$fit)$rmsea, d, FALSE), fmt(fv0$cfi, d, FALSE), fmt(fv0$rmsea, d, FALSE),
    T_("卡方差異檢定達顯著")) else ""
  list(apa_table(ttl, df, labels = c(T_("模型"), "χ²", "<i>df</i>", T_("χ²／<i>df</i>"), "CFI", "TLI", "RMSEA", "SRMR", "Δχ²", "Δ<i>df</i>", "ΔCFI"),
    left = 1,
    notes = c(T_("各模型與假設模型比較；Δχ² 為卡方差異檢定（MLR 時為校正後的值）。若單因子模型的適配度明顯較差，表示各構念可以區分，共同方法變異不致主導資料（Podsakoff et al., 2003）。"),
              if (!better) T_("單因子模型的適配度沒有比假設模型差，可能有嚴重的共同方法變異，或構念區別效度不足。"),
              sprintf(T_("估計方法為%s。"), T_(SEM_EST_LAB[[o$sem_est %||% "MLR"]])), weight_note(ctx), ex, star_note(ctx$opts$marginal))))
}

# ---- 未測潛在方法因子（ULMC；Williams & Anderson, 1994; Podsakoff et al., 2003） ----
cmv_ulmc <- function(ctx, vars, o) {
  ttl <- T_("未測潛在方法因子檢定")
  lat <- cmv_lat(ctx, vars)
  if (length(lat) < 2) return(msg_table(ttl, T_("至少需要 2 個題數 2 題以上的合併變項。")))
  b <- sem_build(ctx, lat)
  if (!is.null(b$error)) return(msg_table(ttl, b$error))
  fs <- names(b$meas); its <- unlist(b$meas); d <- ctx$opts$d
  syn_k <- sem_syntax(b, list())
  syn_m <- paste(c(syn_k, paste("CMVF =~", paste(paste0("NA*", its[1]), paste(its[-1], collapse = " + "), sep = " + ")),
                   "CMVF ~~ 1*CMVF", paste0("CMVF ~~ 0*", fs)), collapse = "\n")
  r0 <- sem_run(b, syn_k, o); r1 <- sem_run(b, syn_m, o)
  if (!is.null(r0$error)) return(msg_table(ttl, r0$error))
  # 不合理解：方法因子變異數為負、殘差變異數為負，或標準化負荷量超過 1（Heywood case）
  bad <- function(r) {
    if (!is.null(r$error)) return(TRUE)
    pe <- lavaan::parameterEstimates(r$fit); ss <- lavaan::standardizedSolution(r$fit)
    mvar <- pe$est[pe$lhs == "CMVF" & pe$op == "~~" & pe$rhs == "CMVF"][1]
    lo <- ss$est.std[ss$op == "=~"]
    !is.finite(mvar) || mvar <= 0 || any(!is.finite(lo)) || any(abs(lo) > 1) ||
      !isTRUE(suppressWarnings(lavaan::lavInspect(r$fit, "post.check")))
  }
  # 方法因子負荷量自由估計常無法收斂或出現不合理解（構面少時尤其常見）：改為各題的方法因子負荷量相等
  equal <- FALSE
  if (bad(r1)) {
    # 負荷量全部固定為 1、方法因子變異數自由估計（等同各題負荷量相等）
    syn_e <- paste(c(syn_k, paste("CMVF =~", paste(paste0("1*", its), collapse = " + ")), "CMVF ~~ CMVF", paste0("CMVF ~~ 0*", fs)), collapse = "\n")
    r2 <- sem_run(b, syn_e, o)
    if (is.null(r2$error) && (!bad(r2) || !is.null(r1$error))) { r1 <- r2; equal <- TRUE }
  }
  if (!is.null(r1$error)) return(msg_table(ttl, paste(T_("加入方法因子的模型無法估計（未測潛在方法因子模型常有識別或收斂問題）："), r1$error)))
  improper <- bad(r1)
  f0 <- fit_values(r0$fit); f1 <- fit_values(r1$fit)
  ss0 <- lavaan::standardizedSolution(r0$fit); ss1 <- lavaan::standardizedSolution(r1$fit)
  ml <- ss1[ss1$lhs == "CMVF" & ss1$op == "=~", ]
  # 不合理解時標準化值無意義：不報方法變異
  if (improper) ml$est.std <- 0
  mv <- mean(ml$est.std^2) * 100; n50 <- sum(abs(ml$est.std) > .5)
  lr <- tryCatch(suppressWarnings(lavaan::lavTestLRT(r0$fit, r1$fit)), error = function(e) NULL)
  frow <- function(n, f) c(n, fmt(f$chisq, d), as.character(round(f$df)), fmt(f$chisq / f$df, d), fmt(f$cfi, d, FALSE), fmt(f$tli, d, FALSE), fmt(f$rmsea, d, FALSE), fmt(f$srmr, d, FALSE))
  df1 <- as.data.frame(rbind(frow(T_("理論模型"), f0), frow(T_("理論模型＋方法因子"), f1),
    c(T_("差異"), if (is.null(lr)) "" else paste0(fmt(lr[2, "Chisq diff"], d), stars(lr[2, "Pr(>Chisq)"], ctx$opts$marginal)),
      if (is.null(lr)) "" else as.character(lr[2, "Df diff"]), "", fmt(f1$cfi - f0$cfi, d, FALSE), fmt(f1$tli - f0$tli, d, FALSE),
      fmt(f1$rmsea - f0$rmsea, d, FALSE), fmt(f1$srmr - f0$srmr, d, FALSE))), stringsAsFactors = FALSE)
  severe <- isTRUE((f1$cfi - f0$cfi) > .05) || isTRUE(mv >= 25)
  ex <- sprintf(T_("寫法範例：本研究加入一個未測潛在方法因子（Podsakoff et al., 2003），讓所有題項同時負荷於所屬構念與方法因子。加入方法因子後，CFI 由 %s 變為 %s（ΔCFI = %s）、RMSEA 由 %s 變為 %s；方法因子平均解釋各題 %s%% 的變異，%d 個題項的方法因子負荷量大於 .50，%s。"),
                fmt(f0$cfi, d, FALSE), fmt(f1$cfi, d, FALSE), fmt(f1$cfi - f0$cfi, d, FALSE), fmt(f0$rmsea, d, FALSE), fmt(f1$rmsea, d, FALSE),
                fmt(mv, 2), n50, if (severe) T_("顯示可能存在共同方法變異") else T_("顯示共同方法變異並不嚴重"))
  t1 <- apa_table(ttl, df1, labels = c(T_("模型"), "χ²", "<i>df</i>", T_("χ²／<i>df</i>"), "CFI", "TLI", "RMSEA", "SRMR"), left = 1,
    notes = c(T_("方法因子沒有自己的題目，所有題目同時負荷於所屬構念與方法因子；方法因子與各構念的相關固定為 0（Williams & Anderson, 1994）。"),
              if (equal) T_("方法因子負荷量自由估計時模型無法收斂或出現不合理解，因此將各題的方法因子負荷量設為相等（未標準化）。"),
              if (length(fs) == 2) T_("只有 2 個構念時，方法因子與構念間的相關不易區分，結果宜保守解讀。"),
              if (improper) T_("加入方法因子的模型出現不合理解（如變異數為負值或標準化負荷量大於 1），無法據以估計方法變異；常見原因是構念太少，或題目中有未設定的遺漏值代碼（如 98、99）。建議改看其他檢定方法。")
              else sprintf(T_("方法因子平均解釋各題 %s%% 的變異（Williams 等人〔1989〕回顧的中位數約 25%%）；%d 個題目的方法因子標準化負荷量大於 .50。"), fmt(mv, 2), n50),
              T_("判斷：加入方法因子後適配度大幅改善（ΔCFI > .05）或方法變異達 25% 以上，表示可能有共同方法變異；宜再比較加入方法因子前後的結構路徑是否改變。"),
              sprintf(T_("估計方法為%s。"), T_(SEM_EST_LAB[[o$sem_est %||% "MLR"]])), weight_note(ctx), if (!improper) ex, star_note(ctx$opts$marginal)))
  # 各題的構念負荷量（加入方法因子前後）與方法因子負荷量
  rows <- list(); seps <- integer(); rr <- 0
  for (f in fs) {
    for (k in seq_along(b$meas[[f]])) {
      it <- b$meas[[f]][k]
      l0 <- ss0$est.std[ss0$lhs == f & ss0$op == "=~" & ss0$rhs == it][1]
      l1 <- ss1$est.std[ss1$lhs == f & ss1$op == "=~" & ss1$rhs == it][1]
      lm <- ml$est.std[ml$rhs == it][1]
      rows[[length(rows) + 1]] <- c(b$lab_map[[f]], b$lab_map[[it]], fmt(l0, d, FALSE),
        if (improper) "—" else fmt(l1, d, FALSE), if (improper) "—" else paste0(fmt(lm, d, FALSE), if (abs(lm) > .5) "a" else ""))
    }
    rr <- rr + length(b$meas[[f]]); seps <- c(seps, rr)
  }
  df2 <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  t2 <- apa_table(T_("加入方法因子前後的標準化負荷量"), df2,
    labels = c(T_("構面"), T_("題目"), T_("構念負荷量（無方法因子）"), T_("構念負荷量（有方法因子）"), T_("方法因子負荷量")),
    seps = utils::head(seps, -1), merge_v = 1, left = 1:2,
    notes = c(T_("a 方法因子負荷量大於 .50，該題可能受方法效果影響。"), T_("加入方法因子後構念負荷量明顯下降的題目，其變異有較大比例來自方法效果。")))
  list(t1, t2)
}

# ---- 記號變數法（Lindell & Whitney, 2001） ----
cmv_marker <- function(ctx, vars, marker) {
  ttl <- T_("記號變數法之相關係數校正")
  if (!length(marker)) return(list())
  mk <- marker[1]; d <- ctx$opts$d; mg <- ctx$opts$marginal
  vs <- setdiff(vars, mk)
  if (length(vs) < 2) return(msg_table(ttl, T_("至少需要 2 個研究變項。")))
  X <- as.data.frame(lapply(c(vs, mk), function(v) as.numeric(ctx$dat[[v]]))); names(X) <- c(vs, mk)
  X <- X[stats::complete.cases(X), , drop = FALSE]; n <- nrow(X)
  if (n < 10) return(msg_table(ttl, T_("有效樣本數不足。")))
  R <- if (is.null(ctx$w)) stats::cor(X) else { w <- ctx$w[stats::complete.cases(as.data.frame(lapply(c(vs, mk), function(v) ctx$dat[[v]])))]; stats::cov.wt(X, wt = w, cor = TRUE)$cor }
  rmk <- R[vs, mk]
  rM <- min(abs(rmk[rmk > 0]), na.rm = TRUE); if (!is.finite(rM)) rM <- 0
  pr <- function(r, n) 2 * stats::pt(-abs(r * sqrt((n - 2) / (1 - r^2))), n - 2)
  rows <- list(); changed <- 0
  for (i in 1:(length(vs) - 1)) for (j in (i + 1):length(vs)) {
    r <- R[vs[i], vs[j]]; ra <- (r - rM) / (1 - rM)
    p0 <- pr(r, n); p1 <- 2 * stats::pt(-abs(ra * sqrt((n - 3) / (1 - ra^2))), n - 3)
    if ((p0 < .05) != (p1 < .05)) changed <- changed + 1
    rows[[length(rows) + 1]] <- c(paste(lab(vs[i], ctx), "—", lab(vs[j], ctx)), paste0(fmt(r, d, FALSE), stars(p0, mg)), paste0(fmt(ra, d, FALSE), stars(p1, mg)))
  }
  df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  mrow <- paste(vapply(vs, function(v) sprintf("%s %s", lab(v, ctx), fmt(R[v, mk], d, FALSE)), ""), collapse = T_("、"))
  ex <- sprintf(T_("寫法範例：本研究以「%s」作為記號變數（Lindell & Whitney, 2001），其與各研究變項的最小正相關為 %s，以此校正研究變項間的相關係數後，%s，顯示共同方法變異未對研究結果造成實質影響。"),
                lab(mk, ctx), fmt(rM, d, FALSE), if (changed == 0) T_("各相關係數的顯著性均未改變") else sprintf(T_("有 %d 組相關係數的顯著性改變"), changed))
  list(apa_table(ttl, df, labels = c(T_("變項配對"), T_("原始相關 <i>r</i>"), T_("校正後相關 <i>r</i>A")), left = 1,
    notes = c(sprintf(T_("記號變數：%s（<i>N</i> = %d）。記號變數應與研究變項在理論上無關；其與研究變項的相關：%s。"), lab(mk, ctx), n, mrow),
              sprintf(T_("以記號變數與研究變項的最小正相關（<i>r</i>M = %s）作為共同方法變異的估計，校正後相關 <i>r</i>A = (<i>r</i> − <i>r</i>M)／(1 − <i>r</i>M)（Lindell & Whitney, 2001）。"), fmt(rM, d, FALSE)),
              if (changed) sprintf(T_("有 %d 組相關係數校正後顯著性改變，可能受共同方法變異影響。"), changed) else T_("校正後各相關係數的顯著性均未改變，共同方法變異應未造成實質影響。"),
              weight_note(ctx), ex, star_note(mg))))
}

# ---- 獨立分析：依勾選的方法產生表格 ----
cmv_tables <- function(r, ctx, o) {
  vars <- r$vars; marker <- r$marker
  if (!length(vars)) return(list())
  m <- o$cmv_methods %||% CMV_METHODS
  out <- list()
  if ("harman" %in% m) out <- c(out, cmv_harman(ctx, setdiff(vars, marker)))
  if ("cfa" %in% m) out <- c(out, cmv_cfa(ctx, setdiff(vars, marker), o))
  if ("ulmc" %in% m) out <- c(out, cmv_ulmc(ctx, setdiff(vars, marker), o))
  if ("marker" %in% m) {
    if (length(marker)) out <- c(out, cmv_marker(ctx, setdiff(vars, marker), marker))
    else out <- c(out, msg_table(T_("記號變數法之相關係數校正"), T_("請把一個理論上與研究變項無關的變項拖進「記號變數」格子。")))
  }
  ex <- T_("事前預防措施（如匿名填答、不揭露研究目的與構念名稱、題項隨機或交錯配置、加入反向題、自變項與依變項分兩階段或由不同來源蒐集）也宜在研究方法中說明（Podsakoff et al., 2003；彭台光等，2006）。")
  if (length(out)) {
    nt <- out[[length(out)]]$notes
    out[[length(out)]]$notes <- if (identical(cur_lang(), "en")) c(paste(nt[1], ex), nt[-1]) else c(utils::head(nt, -1), paste0("　　", ex), utils::tail(nt, 1))
  }
  out
}

# ---- PLS-SEM：完全共線性 VIF 檢定（Kock, 2015） ----
# Y：構面分數矩陣（欄名為構面名稱）
pls_full_vif <- function(Y, labs, ctx) {
  d <- ctx$opts$d
  vif <- vapply(seq_len(ncol(Y)), function(j) {
    r2 <- summary(stats::lm(Y[, j] ~ Y[, -j, drop = FALSE]))$r.squared; 1 / (1 - r2) }, 0)
  bad <- vif >= 3.3
  df <- data.frame(a = labs, b = fmt(vif, d), c = ifelse(bad, T_("可能有共同方法變異"), T_("通過")), stringsAsFactors = FALSE)
  ex <- sprintf(T_("寫法範例：本研究依 Kock（2015）的完全共線性檢定，以每個構面分數對其他所有構面分數迴歸，各構面的 VIF 介於 %s 至 %s，%s 3.3 的標準，%s。"),
                fmt(min(vif), d), fmt(max(vif), d), if (any(bad)) T_("有構面超過") else T_("皆低於"),
                if (any(bad)) T_("顯示可能存在共同方法變異") else T_("顯示模型沒有共同方法變異的問題"))
  list(apa_table(T_("完全共線性檢定（共同方法變異）"), df, labels = c(T_("構面"), "VIF", T_("判斷")), left = c(1, 3),
    notes = c(T_("每個構面分數對其他所有構面分數迴歸所得的 VIF；所有 VIF 小於 3.3 表示模型沒有共同方法變異的問題（Kock, 2015）。"), ex)))
}
