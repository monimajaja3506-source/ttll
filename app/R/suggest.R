# 分析建議：匯入資料後，依變項的性質與使用者回答的研究設計，建議可以做的分析
# 只依「研究設計與變項性質」建議，不看分析結果是否顯著（避免依結果挑選分析）。
#
# sug_scan()：掃描每個變項的性質，並找出題組（同一字首＋編號）、前後測配對、二分題組
# sug_build()：依掃描結果與回答（design、dv、ivs）產生建議清單
#   每個建議：list(an, title, why, roles = list(角色代號 = 變項), comps = list(名稱 = 題目), level)

SUG_DESIGNS <- c("一次性問卷調查（橫斷面）" = "cross", "前後測／實驗設計" = "prepost",
                 "同一批人或單位多次測量（追蹤資料）" = "panel", "每年訪問不同的人（重複橫斷面、跨年度合併）" = "repeat",
                 "巢套資料（人在學校、機關、縣市內）" = "nested",
                 "內容分析（多位編碼者）" = "content")

sug_scan <- function(d, meta, comps = list(), mlevel = NULL) {
  vars <- setdiff(names(d), names(comps))
  n <- nrow(d)
  ml <- function(v) (if (!is.null(mlevel)) mlevel(v)) %||% default_mlevel(d[[v]], v, meta, comps)
  info <- lapply(vars, function(v) {
    x <- d[[v]]; ux <- unique(x[!is.na(x)]); nu <- length(ux); lab <- var_label(v, meta)
    txt <- paste(v, lab)
    kind <- if (!nu) "empty"
      else if (grepl("^(w|wt|wr|wgt|weight|weights|權數|加權|加權權數)[0-9_]*$", v, ignore.case = TRUE)) "weight"
      else if (nu >= .95 * sum(!is.na(x)) && sum(!is.na(x)) > 30 && (grepl("id|編號|序號|代號|號碼|no$", txt, ignore.case = TRUE) || is.character(x) || nu == sum(!is.na(x)))) "id"
      else if (is.character(x) && nu > 30) "text"
      else if (is.numeric(x) && grepl("year|年度|年份|波次|wave|期別|^time$|時間點|period", txt, ignore.case = TRUE) && nu <= 40) "time"
      else if (nu == 2) "binary"
      else switch(ml(v), cat = "nominal", ord = "ordinal", cont = "cont")
    data.frame(var = v, label = lab, kind = kind, nu = nu, has_vl = length(meta$vlab[[v]]) > 0,
               named = !is.na(lab) && nzchar(lab) && lab != v, stringsAsFactors = FALSE)
  })
  info <- do.call(rbind, info)
  if (is.null(info)) info <- data.frame(var = character(), label = character(), kind = character(), nu = integer(), has_vl = logical(), named = logical())
  # 組別代號（巢套資料的第二層單位）：名稱像學校、機關、縣市，且有重複
  info$grp <- info$kind %in% c("nominal", "ordinal", "cont", "id") & info$nu >= 5 & info$nu <= n / 3 &
    grepl("學校|school|機關|單位|縣市|county|city|鄉鎮|村里|班級|class|group|組別|org|dept|部門|國家|country", paste(info$var, info$label), ignore.case = TRUE)
  # 題組：同一字首＋編號，3 題以上，順序或連續的數字題
  stem <- sub("^(.*?[A-Za-z一-鿿])[_.]?[0-9]+[a-z]?$", "\\1", info$var)
  has_num <- grepl("[0-9]+[a-z]?$", info$var) & stem != info$var
  likert <- has_num & info$kind %in% c("ordinal", "cont") & vapply(info$var, function(v) is.numeric(d[[v]]), TRUE)
  groups <- list()
  for (s in unique(stem[likert])) { its <- info$var[likert & stem == s]; if (length(its) >= 3) groups[[s]] <- its }
  bin_groups <- list()
  binv <- has_num & info$kind == "binary"
  for (s in unique(stem[binv])) { its <- info$var[binv & stem == s]; if (length(its) >= 3) bin_groups[[s]] <- its }
  # 前後測配對（pre/post、前測/後測、t1/t2）
  pairs <- list()
  for (v in info$var) {
    cands <- c(sub("pre", "post", v, ignore.case = TRUE), sub("前測", "後測", v), sub("(_?t)1$", "\\12", v, ignore.case = TRUE), sub("前$", "後", v))
    cands <- setdiff(intersect(cands, info$var), v)
    if (length(cands) && info$kind[info$var == v] %in% c("cont", "ordinal")) pairs[[length(pairs) + 1]] <- c(pre = v, post = cands[1])
  }
  # 單題的量表題（有數值標籤的順序題，排除人口變項與題組）：沒有編號題組時用來建議因素分析
  demo <- grepl(SUG_DEMO_RE, paste(info$var, info$label), ignore.case = TRUE)
  items <- info$var[info$kind %in% c("ordinal", "cont") & info$has_vl & !demo & !info$var %in% unlist(groups)]
  # 沒有題目文字也沒有數值標籤的數字變項：不知道是什麼，不自動放進分析
  unlabeled <- info$var[info$kind %in% c("ordinal", "cont", "nominal") & !info$named & !info$has_vl]
  list(info = info, groups = groups, bin_groups = bin_groups, pairs = pairs, n = n, comps = comps, items = items, unlabeled = unlabeled)
}
SUG_DEMO_RE <- "性別|sex|gender|年齡|age|教育|edu|收入|income|所得|婚姻|marital|職業|occup"

# 背景變項：類別、2～8 類（排除題組裡的題目）
sug_background <- function(sc, exclude = character()) {
  i <- sc$info
  in_grp <- unlist(c(sc$groups, sc$bin_groups))
  cand <- i$var[i$kind %in% c("binary", "nominal") & i$nu <= 8 & !i$var %in% c(in_grp, exclude) & !i$grp]
  # 常見人口變項優先
  pri <- grepl("性別|sex|gender|年齡|age|教育|edu|婚|收入|income|職業|地區|region|居住|族群|政黨|黨", paste(cand, i$label[match(cand, i$var)]), ignore.case = TRUE)
  utils::head(c(cand[pri], cand[!pri]), 6)
}

sug_build <- function(sc, design = "cross", dv = "", ivs = character()) {
  i <- sc$info; kind <- stats::setNames(i$kind, i$var)
  kind[names(sc$comps)] <- "cont"
  lab <- function(v) { l <- i$label[match(v, i$var)]; ifelse(is.na(l) | l == v, v, ifelse(startsWith(l, v), l, paste0(v, "（", l, "）"))) }
  out <- list()
  add <- function(an, title, why, roles = list(), comps = list(), level = "主要") out[[length(out) + 1]] <<- list(an = an, title = title, why = why, roles = roles, comps = comps, level = level)
  dv <- if (length(dv) && nzchar(dv[1]) && dv[1] %in% c(names(kind), names(sc$comps))) dv[1] else ""
  ivs <- setdiff(ivs, dv)
  bg <- sug_background(sc, c(dv, ivs))
  # 題組 → 建議的合併變項（名稱用字首，之後可改名）
  new_comps <- list()
  for (s in names(sc$groups)) {
    its <- sc$groups[[s]]
    if (any(vapply(sc$comps, function(cc) length(intersect(cc, its)) > 0, TRUE))) next
    nm <- paste0(s, "題組"); new_comps[[nm]] <- its
  }
  comp_all <- c(names(sc$comps), names(new_comps))
  kind[names(new_comps)] <- "cont"
  conts <- setdiff(c(comp_all, i$var[i$kind == "cont" & !i$var %in% c(unlist(sc$groups), sc$unlabeled %||% character())]), dv)

  # ---- 基本 ----
  if (length(bg)) add("bg", "樣本背景統計", sprintf("描述樣本組成。偵測到的背景變項：%s。", paste(lab(bg), collapse = "、")), list(vars = bg), level = "基本")
  if (length(sc$groups) && !length(new_comps)) {
    add("scale", "鑑別度與信效度分析", "題組都已建立合併變項；做鑑別度與信效度分析。", level = "基本")
  } else if (length(sc$groups)) {
    add("scale", "建立合併變項並做鑑別度與信效度分析",
        sprintf("偵測到 %d 組題目（%s），看起來是同一量表的不同題。按「套用」會把%s建成合併變項（可再改名、移出不適合的題目），並做信度與鑑別度分析。",
                length(sc$groups), paste(sprintf("%s：%s", names(sc$groups), vapply(sc$groups, function(g) paste(g, collapse = "、"), "")), collapse = "；"),
                if (length(new_comps) < length(sc$groups)) "還沒建立的題組" else "每組"),
        comps = new_comps, level = "基本")
    allits <- unlist(sc$groups, use.names = FALSE)
    if (length(allits) >= 5) add("efa", "探索性因素分析", "確認這些題目能不能分成預期的構面（還沒有理論架構時用）。", list(items = allits), level = "基本")
    if (length(sc$groups) >= 2) add("cfa", "驗證性因素分析（CFA）", "已有理論構面時，驗證題目是否符合預期的結構，並計算 CR、AVE 與區別效度。",
                                      list(latents = comp_all), comps = new_comps, level = "基本")
  }
  # 沒有編號題組、但有多題單題量表題：建議先做因素分析找出構面
  its1 <- setdiff(sc$items %||% character(), c(dv, unlist(sc$comps)))
  if (!length(sc$groups) && length(its1) >= 5)
    add("efa", "探索性因素分析（找出可合併的題目）",
        sprintf("沒有偵測到編號相同的題組，但有 %d 題有數值標籤的順序題。可先用因素分析看哪些題目屬於同一構面，再到中間建立合併變項（多題合併比單題可靠）。方向相反的題目（例如對不同政黨的好感）會出現負的負荷量，不要直接合併。", length(its1)),
        list(items = utils::head(its1, 20)), level = "基本")
  dvars <- unique(c(if (nzchar(dv)) dv, ivs, conts))
  if (!length(setdiff(dvars, dv))) dvars <- unique(c(dvars, its1))
  dvars <- dvars[kind[dvars] %in% c("cont", "ordinal")]
  if (length(dvars)) add("desc", "敘述統計", "報告主要變項的平均數與標準差。", list(vars = utils::head(dvars, 15)), comps = new_comps, level = "基本")

  # ---- 依研究設計 ----
  if (design == "prepost") {
    if (length(sc$pairs)) {
      pre <- vapply(sc$pairs, `[[`, "", "pre"); post <- vapply(sc$pairs, `[[`, "", "post")
      add("paired", "成對樣本 t 檢定（前後測比較）", sprintf("偵測到前後測配對：%s。", paste(sprintf("%s → %s", pre, post), collapse = "、")), list(pre = pre, post = post))
      grp <- c(ivs[kind[ivs] == "binary"], bg[kind[bg] == "binary"])[1]
      if (!is.na(grp)) add("ancova", "共變數分析（控制前測比較組別）", sprintf("以前測為共變項，比較「%s」各組的後測。準實驗設計的常用分析。", lab(grp)),
                           list(dvs = post[1], covs = pre[1], groups = grp))
    } else add("paired", "成對樣本 t 檢定", "沒有自動偵測到前後測的配對（名稱含 pre/post、前測/後測、t1/t2）；請自己把前測與後測依序放入。")
    add("rmanova", "重複量數變異數分析", "測量三次以上，或想同時比較實驗組與控制組的變化趨勢（混合設計）時使用。", level = "進階")
  }
  tv <- i$var[i$kind == "time"]; uv <- i$var[i$kind == "id" | i$grp]
  # 長格式的個體代號：名稱像代號，而且有重複（每個人不只一列）
  if (design == "panel") uv <- unique(c(i$var[i$nu >= 5 & i$nu < sc$n & !i$var %in% tv & grepl("個體代號|編號|代號|(^|_)[a-z]*id$", i$var, ignore.case = TRUE)], uv))
  if (design == "panel") {
    ut <- list(unit = utils::head(uv, 1), time = utils::head(tv, 1)); nw <- if (length(tv)) i$nu[match(tv[1], i$var)] else 0
    ivs <- setdiff(ivs, c(uv[1], tv[1])); bg <- setdiff(bg, c(uv[1], tv[1]))
    add("pandesc", "追蹤資料總覽", "先看各波人數與流失、各波的變化，以及變異來自人與人之間還是同一個人。", c(list(vars = c(if (nzchar(dv)) dv, ivs), base = utils::head(setdiff(bg, c(dv, ivs, uv, tv)), 5)), ut))
    if (nzchar(dv) && kind[dv] %in% c("binary", "ordinal", "nominal")) add("plogit", "追蹤資料迴歸（類別依變項）", "依變項是二分或有序類別，採條件邏輯斯（固定效果）與隨機效果模型。", c(list(dv = dv, iv = ivs), ut))
    if (nzchar(dv) && !kind[dv] %in% c("binary", "nominal")) {
      xc <- ivs[!kind[ivs] %in% c("binary", "nominal")]
      if (length(xc) && nw != 1) add("clpm", "交叉延宕分析", sprintf("檢驗「%s」與「%s」的先後預測方向（RI-CLPM 需要三波）。", lab(xc[1]), lab(dv)), c(list(x = xc[1], y = dv), ut))
      if (nw == 0 || nw >= 3) add("growth", "成長曲線分析", sprintf("描述「%s」隨時間的變化軌跡與個別差異。", lab(dv)), c(list(y = dv, covs = utils::head(setdiff(bg, c(dv, ivs, uv, tv)), 4)), ut))
      if (nw == 0 || nw >= 4) add("dpanel", "動態追蹤資料模型（GMM）", "依變項受自己前一期影響，而且個體多、期數少時使用。", c(list(dv = dv, iv = ivs), ut), level = "進階")
    }
    if (nzchar(dv)) add("panel", "追蹤資料迴歸（固定／隨機效果）", "同一批個體多期的資料，以固定效果控制不隨時間改變的個體特性。",
                        list(dv = dv, iv = ivs, unit = utils::head(uv, 1), time = utils::head(tv, 1)))
    trt <- c(ivs[kind[ivs] == "binary"], bg[kind[bg] == "binary"])[1]
    if (nzchar(dv) && length(tv) && !is.na(trt)) add("did", "差異中之差異（DID）", sprintf("政策只影響部分對象（「%s」）時，比較政策前後兩組的變化差異。", lab(trt)),
                                                     list(dvs = dv, treat = trt, time = tv[1], unit = utils::head(uv, 1)), level = "進階")
  }
  if (design == "repeat") {
    yr <- if ("年度" %in% i$var) "年度" else utils::head(tv, 1)
    add("trend", "跨年度合併分析", if (length(yr)) sprintf("比較「%s」各期的平均數、百分比與迴歸關係，並畫出趨勢圖。", lab(yr)) else "資料還分在各年的檔案時，先按上方的「合併各年」；已合併的資料請把年度變項放入「年度」。",
        list(dvs = if (nzchar(dv)) dv, year = yr, bg = utils::head(setdiff(bg, c(dv, yr, ivs)), 5), iv = setdiff(ivs, yr)))
  }
  if (design == "nested") {
    g <- i$var[i$grp]
    if (nzchar(dv)) add(if (kind[dv] == "binary") "hlogit" else "hlm", if (kind[dv] == "binary") "多層次邏輯斯迴歸" else "多層次線性模型（HLM）",
                        sprintf("資料有巢套結構%s，同組的人比較相似，一般迴歸會低估標準誤。先看零模型的 ICC。", if (length(g)) sprintf("（組別：%s）", lab(g[1])) else ""),
                        list(dv = dv, l1 = ivs, grp = utils::head(g, 1)))
  }
  if (design == "content") add("agree", "編碼者間信度", "內容分析需要先報告編碼者間信度（Krippendorff's α）。請把各編碼者對同一類目的編碼依序放入。", level = "基本")

  # ---- 依依變項 ----
  if (nzchar(dv)) {
    # 控制變項：常見人口變項（性別、年齡、教育、收入等）
    demo_re <- SUG_DEMO_RE
    is_demo <- function(v) grepl(demo_re, paste(v, i$label[match(v, i$var)]), ignore.case = TRUE)
    ctrl <- unique(c(bg[is_demo(bg)], i$var[i$kind %in% c("cont", "ordinal") & is_demo(i$var) & !i$var %in% unlist(sc$groups)]))
    ctrl <- setdiff(ctrl, c(dv, ivs))
    k <- kind[[dv]]; xs <- if (length(ivs)) ivs else setdiff(conts, c(dv, ctrl))
    ivnote <- if (!length(xs)) "沒有偵測到合併變項或有名稱的連續變項可當自變項，請在上方第 3 題選擇自變項。" else ""
    if (k %in% c("cont", "ordinal")) {
      add("lm", "線性迴歸", sprintf("依變項「%s」為連續（或量表）變項；以背景變項為控制變項，檢視自變項的預測力。會自動分階：先控制變項、再自變項。%s", lab(dv), ivnote),
          list(dv = dv, ctrl = ctrl, iv = xs), comps = new_comps)
      if (k == "ordinal" && !dv %in% comp_all) add("ologit", "序位邏輯斯迴歸", sprintf("「%s」是只有少數選項的單題，嚴格來說是順序變項；可用序位邏輯斯迴歸作為穩健性檢驗。", lab(dv)),
                                                   list(dv = dv, ctrl = ctrl, iv = xs), level = "進階")
      g2 <- c(ivs, bg)[kind[c(ivs, bg)] == "binary"]
      if (length(g2)) add("ttest", "獨立樣本 t 檢定", sprintf("比較兩組在「%s」的平均數（%s）。", lab(dv), paste(lab(utils::head(g2, 3)), collapse = "、")), list(dvs = dv, groups = utils::head(g2, 3)))
      g3 <- c(ivs, bg)[kind[c(ivs, bg)] == "nominal"]
      if (length(g3)) add("anova", "單因子變異數分析", sprintf("比較「%s」各組在「%s」的平均數。", lab(g3[1]), lab(dv)), list(dvs = dv, group = g3[1]))
      cv <- unique(c(dv, xs[kind[xs] %in% c("cont", "ordinal")]))
      if (length(cv) >= 2) add("cor", "相關分析", "迴歸前先看變項之間的相關。", list(vars = cv), comps = new_comps)
      cx <- xs[kind[xs] %in% c("cont", "ordinal")]
      if (length(cx) >= 2) add("med", "中介效果", sprintf("若理論上「%s」透過「%s」影響「%s」，可檢驗中介效果（Bootstrap 間接效果）。", lab(cx[1]), lab(cx[2]), lab(dv)),
                               list(dv = dv, iv = cx[1], med = cx[2], ctrl = ctrl), comps = new_comps, level = "進階")
      mv <- c(ivs, bg)[kind[c(ivs, bg)] == "binary"]
      if (length(cx) && length(mv)) add("mod", "調節效果", sprintf("若「%s」的效果可能因「%s」而不同，可檢驗調節（交互作用）效果。", lab(cx[1]), lab(mv[1])),
                                         list(dv = dv, iv = cx[1], mod = mv[1], ctrl = setdiff(ctrl, mv[1])), comps = new_comps, level = "進階")
      if (length(sc$groups) >= 2) add("sem", "結構方程模型（CB-SEM）", "變項都是多題量表時，可同時處理測量誤差與多條路徑。", level = "進階")
    } else if (k == "binary") {
      add("logit", "邏輯斯迴歸", sprintf("依變項「%s」只有兩類；結果以勝算比（OR）解釋。%s", lab(dv), ivnote), list(dv = dv, ctrl = ctrl, iv = xs), comps = new_comps)
      cc <- c(ivs, bg)[kind[c(ivs, bg)] %in% c("binary", "nominal")]
      if (length(cc)) add("chisq", "卡方檢定", sprintf("「%s」與類別變項（%s）的交叉分析。", lab(dv), paste(lab(utils::head(cc, 3)), collapse = "、")), list(rows = dv, col = cc[1]))
    } else if (k == "nominal") {
      add("mlogit", "多元邏輯斯迴歸", sprintf("依變項「%s」為 3 類以上、沒有順序的類別。%s", lab(dv), ivnote), list(dv = dv, ctrl = ctrl, iv = xs), comps = new_comps)
      cc <- c(ivs, bg)[kind[c(ivs, bg)] %in% c("binary", "nominal")]
      if (length(cc)) add("chisq", "卡方檢定", sprintf("「%s」與「%s」的交叉分析。", lab(dv), lab(cc[1])), list(rows = dv, col = cc[1]))
    }
  } else {
    if (length(conts) >= 2) add("cor", "相關分析", "還沒指定依變項：先看主要變項之間的相關。", list(vars = utils::head(conts, 8)), comps = new_comps)
    if (length(comp_all) >= 2) add("cluster", "集群分析", "想依多個量表分數把受訪者分成幾種類型時使用。", list(vars = comp_all), comps = new_comps, level = "進階")
  }
  if (length(sc$bin_groups)) {
    its <- sc$bin_groups[[1]]
    add("lca", "潛在類別分析（LCA）", sprintf("偵測到一組二分題（%s），可依作答組合找出受訪者的類型（例如參與類型）。", paste(its, collapse = "、")), list(items = its), level = "進階")
  }
  # 只保留建立的合併變項中有用到的
  # 追蹤資料的每個人有好幾列，把各列當成獨立樣本的分析會低估標準誤，不建議
  if (design == "panel") out <- Filter(function(s) !s$an %in% c("ttest", "anova", "anova2", "ancova", "chisq", "cor", "lm", "logit", "ologit", "mlogit", "med", "mod"), out)
  lapply(out, function(s) { used <- unlist(s$roles); if (s$an != "scale") s$comps <- new_comps[names(new_comps) %in% used]; s })
}
