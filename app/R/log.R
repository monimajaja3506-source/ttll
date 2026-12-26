# 分析紀錄（可重現性）：把每個分析的設定、使用的方法與套件版本整理成一份 Word 檔
# 投稿或口試被問「怎麼算的」時，可以拿這份紀錄說明；另附對應的 SPSS 語法（參考用）。

# 程式版本：以程式檔最後修改日期表示
app_build_date <- function() {
  fs <- c(list.files(file.path(getwd(), "R"), full.names = TRUE), file.path(getwd(), "app.R"))
  fs <- fs[file.exists(fs)]
  if (!length(fs)) return("")
  format(max(file.info(fs)$mtime), "%Y-%m-%d")
}

pkg_ver <- function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) NA_character_)

# 各分析使用的套件
LOG_PKGS <- list(
  scale = c("psych"), efa = c("psych", "GPArotation"), ttest = c("stats", "survey"), paired = c("stats", "survey"),
  anova = c("stats", "survey"), anova2 = c("stats", "car", "survey"), ancova = c("stats", "car", "survey"), rmanova = c("stats"),
  chisq = c("stats", "survey"), cor = c("stats", "survey"), lm = c("stats", "sandwich", "survey"), logit = c("stats", "sandwich", "survey"),
  ologit = c("MASS", "survey"), mlogit = c("nnet"), med = c("stats", "mediation"), mod = c("stats", "interactions"),
  cfa = c("lavaan", "semTools"), cmv = c("lavaan"), sem = c("lavaan", "semTools"), pls = c("seminr"), gsem = c("stats"),
  hlm = c("lme4", "lmerTest"), hlogit = c("lme4"), agree = c("irr"), psm = c("MatchIt", "cobalt"), did = c("stats", "sandwich"),
  panel = c("stats", "sandwich"), pandesc = c("stats"), plogit = c("stats", "sandwich", "ordinal"), clpm = c("lavaan"), growth = c("lavaan"), dpanel = c("stats"), rdd = c("rdrobust", "rddensity"), trend = c("survey", "lme4", "lmerTest"), cluster = c("stats", "cluster"), lca = c("stats"))

# 各分析的方法說明（估計方法、檢定、R 函式）
LOG_METHOD <- list(
  scale = "Cronbach's α（psych::alpha）、項目總分相關、刪題後 α；ω 係數（psych::omega）。鑑別度以高低分組（前後 27%）t 檢定。",
  efa = "探索性因素分析：psych::principal（主成分）或 psych::fa（其他萃取法）；KMO 與 Bartlett 球形檢定（psych::KMO、psych::cortest.bartlett）；因素個數依平行分析（psych::fa.parallel）或特徵值大於 1。",
  bg = "次數分配與百分比（加權時為加權百分比）。", desc = "平均數、標準差、最小值、最大值（加權時為加權平均數與標準差）。",
  ttest = "獨立樣本 t 檢定（stats::t.test）。先以 Levene 檢定（以組平均數為中心，同 SPSS）檢查變異數同質性，不同質（p < .05）時採 Welch 校正。效果量為 Cohen's d（合併標準差）。加權時採 survey::svyttest。",
  paired = "成對樣本 t 檢定（stats::t.test, paired = TRUE）；效果量 d = 差異平均數 ÷ 差異標準差。",
  anova = "單因子變異數分析（stats::aov）；效果量 η²。Levene 檢定（以組平均數為中心，同 SPSS）p < .05 時改用 Welch F（stats::oneway.test）與 Games–Howell 事後比較；變異數同質時依設定採 Scheffé 法或 Tukey HSD 法（stats::ptukey，各組人數不等時為 Tukey–Kramer）。事後比較只在 F 達顯著時進行。加權時以 survey::svyglm 的 Wald 檢定。",
  anova2 = "二因子變異數分析，型 III 平方和（效果編碼，同 SPSS 預設）；交互作用顯著時做單純主要效果分析。",
  ancova = "共變數分析，型 III 平方和；先檢定迴歸斜率同質性（組別 × 共變項交互作用）；調整後平均數（估計邊際平均數）。",
  rmanova = "重複量數變異數分析；Mauchly 球形檢定，違反時採 Greenhouse–Geisser 校正；混合設計時加入受試者間因子。",
  chisq = "Pearson 卡方檢定（stats::chisq.test, correct = FALSE）；效果量 Cramér's V；期望次數小於 5 的格數過多時另報 Fisher 精確檢定；調整後標準化殘差。加權時採 survey::svychisq（Rao–Scott 校正）。",
  cor = "Pearson 積差相關（stats::cor.test）；遺漏值處理依設定採成對刪除或完全排除。加權時為加權相關。",
  lm = "最小平方法線性迴歸（stats::lm）；β 為標準化迴歸係數；VIF 檢查共線性（同 JASP 的 car::vif：類別變項整組一個值，線性迴歸含三類以上類別變項時為 GVIF^(1/(2df))）。穩健標準誤：HC1／HC3（sandwich::vcovHC）、叢集穩健標準誤（sandwich::vcovCL）。95% 信賴區間以 t 分配計算（同 SPSS、confint.lm）。加權時採 survey::svyglm（設計基礎標準誤）。",
  logit = "二元邏輯斯迴歸（stats::glm, family = binomial）；模型 χ² 為概似比檢定；Nagelkerke R²；Exp(B) 為勝算比，95% 信賴區間為 Wald 區間（B ± 1.96 SE 取指數）。加權時採 survey::svyglm（quasibinomial）。",
  ologit = "序位邏輯斯迴歸（比例勝算模型，MASS::polr）；標準誤以期望資訊矩陣計算（同 SPSS PLUM）；平行線檢定為 Brant（1990）Wald 檢定，另列 SPSS 的概似比平行線檢定；預測機率以其他變項固定在平均數計算。加權時採 survey::svyolr。",
  mlogit = "多元（多項式）邏輯斯迴歸（nnet::multinom），以選定的類別為參照組；標準誤由 Hessian 反矩陣計算（同 SPSS NOMREG）；各變項的整體效果以概似比檢定（移除該變項後 −2LL 的增加量）。加權或選擇穩健標準誤時採三明治穩健標準誤與 Wald 檢定。",
  med = "中介效果：Baron & Kenny 迴歸步驟與 PROCESS 模型 4／6（含調節時為模型 7、14 等）；間接效果以百分位數 Bootstrap 信賴區間檢定；因果中介分析採 mediation::mediate（Imai et al., 2010），含敏感度分析。",
  mod = "調節效果：含交互作用項的迴歸（自變項與調節變項先平均數中心化）；簡單斜率分析（調節變項 ±1 SD）與 Johnson–Neyman 區間。",
  cfa = "驗證性因素分析（lavaan::cfa）；估計法依設定（MLR 為穩健最大概似）；組合信度（CR）、平均變異抽取量（AVE）、Fornell–Larcker 與 HTMT 區別效度。",
  cmv = "共同方法變異：Harman 單因子檢定、單一共同方法因子（ULMC）、標記變項法（lavaan）。",
  sem = "結構方程模型（lavaan::sem）；間接效果以 Monte Carlo 或 Bootstrap 信賴區間檢定。",
  pls = "PLS-SEM（seminr::estimate_pls）；路徑係數以 Bootstrap（seminr::bootstrap_model）檢定；PLSc 一致性校正（選用）；Q²、PLSpredict。",
  gsem = "廣義結構方程模型：各依變項依其尺度採線性、邏輯斯、序位或多項式模型，以最大概似法同時估計。",
  hlm = "多層次線性模型（lme4::lmer，REML）；自由度以 Satterthwaite 法（lmerTest）；ICC 由零模型計算；第一層變項依設定組平均或總平均中心化。",
  hlogit = "多層次邏輯斯迴歸（lme4::glmer, family = binomial，Laplace 近似）。",
  agree = "編碼者間信度：Krippendorff's α、Cohen's κ／Fleiss' κ、百分比一致性。",
  psm = "傾向分數配對（MatchIt::matchit，邏輯斯迴歸估計傾向分數）；配對前後的標準化平均數差異（cobalt）；處理效果以配對樣本估計。",
  did = "差異中之差異：含組別 × 時期交互作用的迴歸；多期時加做事件研究檢驗平行趨勢；標準誤以個體為叢集。",
  pandesc = "追蹤資料總覽：各波參與人數、留存率與參與組型；個體間與個體內標準差（同 Stata xtsum）；ICC 以單因子隨機效果變異數分析計算；相鄰兩波的轉換機率；流失分析以 Welch t 檢定與 Pearson 卡方檢定比較全程參與者與曾缺席者。",
  plogit = "類別依變項的追蹤資料迴歸：混合模型（stats::glm／ordinal::clm，叢集穩健標準誤）；固定效果為條件邏輯斯迴歸（Chamberlain, 1980；自行實作的條件最大概似法），有序依變項採 BUC 估計法（Baetschmann et al., 2015）；隨機效果以自行實作的自適應高斯求積（12 點）估計；Hausman 檢定比較固定與隨機效果（二分 logit）。",
  clpm = "交叉延宕模型（lavaan::lavaan，MLR）：傳統 CLPM 與隨機截距 RI-CLPM（Hamaker et al., 2015）；估計時先除以標準差、報告時換算回原尺度；以校正後的 Δχ² 檢定各期係數是否相同。",
  growth = "潛在成長曲線模型（lavaan::lavaan，MLR）：依序比較無成長、線性、二次模型；以線性與二次中 BIC 較小者為準（可自行指定）；背景變項直接預測成長因素。",
  dpanel = "動態追蹤資料模型：差分 GMM（Arellano & Bond, 1991）與系統 GMM（Blundell & Bond, 1998），自行實作；二階段標準誤採 Windmeijer（2005）校正；工具變項為內生變項落後兩期以上的水準值（系統 GMM 另用前一期差分），嚴格外生變項用自己的差分；報告 AR(1)、AR(2)、Hansen 與 Sargan 檢定。",
  panel = "追蹤資料迴歸：混合 OLS、固定效果（組內轉換）、隨機效果（Swamy–Arora）；F 檢定、Breusch–Pagan LM 檢定與 Hausman 檢定選擇模型；叢集穩健標準誤。",
  trend = "跨年度合併分析（重複橫斷面）：平均數以單因子變異數分析與 Scheffé 事後比較，百分比以 Pearson 卡方檢定與 Bonferroni 校正的兩兩比較；加權時採 survey 套件的 Wald F 與 Rao–Scott 卡方（survey::svychisq）。合併迴歸依序放入年度與控制變項、自變項、自變項 × 年度。跨分類隨機效果模型（選用）以 lme4::lmer（REML）或 glmer 估計，世代與時期為交叉的隨機效果。",
  rdd = "斷點迴歸（rdrobust::rdrobust，局部多項式，MSE 最適頻寬，穩健偏誤校正信賴區間）；密度檢定（rddensity）。",
  cluster = "兩階段集群分析：Ward 法（平方歐氏距離，stats::hclust）決定群數與起始重心，再以 K 平均法（stats::kmeans）分群；群數比較指標為 R²、Caliński–Harabasz 指標與平均輪廓係數（cluster::silhouette）。",
  lca = sprintf("潛在類別分析：自行實作的 EM 演算法（每個模型 %d 組隨機起始值，固定亂數種子），部分遺漏以完全訊息最大概似法處理；以 AIC、BIC、aBIC、熵值與最小類別比例比較模型；每位受訪者依最大後驗機率歸類。", 20))

# 選項的中文說明（只列出與該分析有關的）
LOG_OPTS <- list(
  efa = c(extract = "萃取方法", rotate = "轉軸方法", nf_mode = "因素個數判斷", nf = "自訂因素個數"),
  anova = c(aov_post = "事後比較（變異數同質時）", aov_welch = "變異數不同質時改用 Welch F 與 Games–Howell"),
  chisq = c(chi_pct = "百分比方向", chi_resid = "顯示調整後殘差"),
  cor = c(cor_missing = "遺漏值處理"),
  lm = c(staged = "分階（第一階只放控制變項）", reg_missing = "遺漏值處理", step_in = "逐步法進入 p", step_out = "逐步法移除 p"),
  logit = c(staged = "分階（第一階只放控制變項）"), ologit = c(staged = "分階（第一階只放控制變項）"), mlogit = c(ml_base = "參照組（值）"),
  med = c(med_struct = "中介結構", med_methods = "呈現的方法", boot = "Bootstrap 次數", causal_sims = "因果中介模擬次數", causal_int = "允許 X × M 交互作用"),
  mod = c(jn = "Johnson–Neyman 區間"),
  cfa = c(sem_est = "估計方法", sem_missing = "遺漏值處理"), sem = c(sem_est = "估計方法", sem_missing = "遺漏值處理", sem_ci = "間接效果信賴區間", sem_boot = "Bootstrap 次數"),
  cmv = c(cmv_methods = "檢定方法"),
  pls = c(pls_boot = "Bootstrap 次數", pls_missing = "遺漏值處理", pls_plsc = "PLSc 一致性校正", pls_q2bf = "Q²（blindfolding）", pls_q2pred = "PLSpredict"),
  hlm = c(hlm_c1 = "第一層中心化", hlm_c2 = "第二層中心化", hlm_gm = "加入組平均", hlm_slopes = "隨機斜率", hlm_cross = "跨層級交互作用"),
  hlogit = c(hlm_c1 = "第一層中心化", hlm_c2 = "第二層中心化", hlm_slopes = "隨機斜率"),
  rmanova = c(rm_k = "每個依變項的測量次數"), agree = c(agr_k = "編碼者人數", agr_level = "測量尺度"),
  psm = c(psm_method = "配對方法", psm_ratio = "配對比例", psm_caliper = "卡尺（SD）", psm_replace = "放回配對"),
  did = c(did_t0 = "政策開始時間"), panel = c(pan_k = "寬格式波數", pan_twoway = "雙向固定效果", pan_se = "標準誤"),
  pandesc = c(pan_k = "寬格式波數"), plogit = c(pan_k = "寬格式波數", pan_twoway = "時間固定效果", pan_se = "標準誤", pl_link = "連結函數"),
  clpm = c(pan_k = "寬格式波數", cl_model = "模型", cl_eq = "各期延宕係數相同", pn_miss = "遺漏值處理"), growth = c(pan_k = "寬格式波數", gr_shape = "成長型態", pn_miss = "遺漏值處理"),
  dpanel = c(pan_k = "寬格式波數", dp_model = "主要模型", dp_step = "估計階段", dp_ylag = "依變項落後期數", dp_lags = "工具變項最多期數（0 = 全部）", dp_collapse = "收合工具變項", pan_twoway = "時間固定效果"),
  trend = c(tr_int = "自變項 × 年度", tr_fig = "趨勢圖", tr_width = "世代寬度（年）", tr_ccrem = "跨分類隨機效果模型"),
  rdd = c(rdd_c = "斷點", rdd_kernel = "核函數", rdd_p = "多項式次數"),
  cluster = c(clus_k = "群數", clus_std = "轉成 z 分數", clus_outl = "排除多變量極端值"),
  lca = c(lca_k = "類別數（0 = 依 BIC）", lca_max = "比較的最大類別數"))

LOG_VAL_LAB <- c(tukey = "Tukey HSD", scheffe = "Scheffé", pc = "主成分分析法", minres = "最小殘差法", ml = "最大概似法", pa = "主軸因子法",
                 varimax = "Varimax", promax = "Promax", oblimin = "Oblimin", none = "不轉軸", parallel = "平行分析", eigen = "特徵值大於 1", fixed = "自訂個數",
                 col = "欄百分比", row = "列百分比", pairwise = "成對刪除", listwise = "完全排除", fiml = "FIML", MLR = "MLR（穩健最大概似）", ML = "ML",
                 mc = "Monte Carlo", boot = "Bootstrap", bk = "Baron & Kenny", causal = "因果中介分析", serial = "序列中介", group = "組平均中心化",
                 grand = "總平均中心化", nearest = "最近鄰配對", triangular = "三角核", cluster = "叢集穩健", harman = "Harman", cfa = "CFA 單因子",
                 ulmc = "ULMC", marker = "標記變項", nominal = "名目", ordinal = "順序", interval = "等距", classic = "一般標準誤",
                 both = "CLPM 與 RI-CLPM", ri = "RI-CLPM", clpm = "CLPM", auto = "自動", linear = "線性", quad = "二次", sys = "系統 GMM", diff = "差分 GMM")
log_val <- function(v) {
  if (is.null(v) || !length(v)) return("否／未設定")
  if (is.character(v)) v <- ifelse(v %in% names(LOG_VAL_LAB), LOG_VAL_LAB[v], v)
  if (is.logical(v)) return(if (isTRUE(v)) "是" else "否")
  if (is.list(v)) return(paste(vapply(names(v), function(n) sprintf("%s = %s", n, paste(unlist(v[[n]]), collapse = "、")), ""), collapse = "；"))
  paste(as.character(v), collapse = "、")
}

# ---- 對應的 SPSS 語法（參考用；加權、穩健標準誤等設定不一定能完全對應） ----
spss_syntax <- function(st, vtype_of) {
  r <- st$r; an <- st$an
  j <- function(x) paste(x, collapse = " ")
  cat_of <- function(vs) vs[vapply(vs, function(v) !identical(vtype_of(v), "cont"), TRUE)]
  reg_spec <- function() { s <- st$spec %||% list(); ms <- st$models[[an]] %||% list()
    if (length(s$dv) && !any(vapply(ms, function(m) identical(m, s), TRUE))) ms <- c(ms, list(s))
    if (an %in% c("lm", "logit", "ologit")) unlist(reg_chain(ms, !isFALSE(st$aopts$staged)), recursive = FALSE) else ms }
  out <- switch(an,
    ttest = unlist(lapply(r$groups, function(g) { ab <- st$gpairs[[g]] %||% c("1", "2")
      sprintf("T-TEST GROUPS=%s(%s %s)\n  /VARIABLES=%s\n  /CRITERIA=CI(.95).", g, ab[1], ab[2], j(r$dvs)) })),
    paired = sprintf("T-TEST PAIRS=%s WITH %s (PAIRED)\n  /CRITERIA=CI(.95).", j(r$pre), j(r$post)),
    anova = if (length(r$group)) sprintf("ONEWAY %s BY %s\n  /STATISTICS DESCRIPTIVES HOMOGENEITY WELCH\n  /POSTHOC=%s GH ALPHA(0.05).",
                                         j(r$dvs), r$group, if (identical(st$aopts$aov_post, "tukey")) "TUKEY" else "SCHEFFE"),
    anova2 = vapply(r$dvs, function(y) sprintf("UNIANOVA %s BY %s %s\n  /METHOD=SSTYPE(3)\n  /PRINT=ETASQ DESCRIPTIVE HOMOGENEITY\n  /DESIGN=%s %s %s*%s.", y, r$a, r$b, r$a, r$b, r$a, r$b), ""),
    chisq = sprintf("CROSSTABS /TABLES=%s BY %s\n  /STATISTICS=CHISQ PHI\n  /CELLS=COUNT COLUMN ASRESID.", j(r$rows), r$col),
    cor = sprintf("CORRELATIONS /VARIABLES=%s\n  /PRINT=TWOTAIL NOSIG\n  /MISSING=%s.", j(r$vars), if (identical(st$aopts$cor_missing, "listwise")) "LISTWISE" else "PAIRWISE"),
    desc = sprintf("DESCRIPTIVES VARIABLES=%s\n  /STATISTICS=MEAN STDDEV MIN MAX.", j(r$vars)),
    bg = sprintf("FREQUENCIES VARIABLES=%s.", j(r$vars)),
    lm = unlist(lapply(reg_spec(), function(m) sprintf("REGRESSION%s /STATISTICS COEFF OUTS CI(95) R ANOVA COLLIN TOL\n  /DEPENDENT %s\n  /METHOD=ENTER %s.", if (identical(st$aopts$reg_missing, "pairwise")) " /MISSING PAIRWISE" else "", m$dv, j(c(m$ctrl, m$iv))))),
    logit = unlist(lapply(reg_spec(), function(m) { cv <- cat_of(c(m$ctrl, m$iv))
      sprintf("LOGISTIC REGRESSION VARIABLES %s\n  /METHOD=ENTER %s%s\n  /PRINT=CI(95).", m$dv, j(c(m$ctrl, m$iv)), if (length(cv)) sprintf("\n  /CATEGORICAL=%s", j(cv)) else "") })),
    ologit = unlist(lapply(reg_spec(), function(m) { cv <- cat_of(c(m$ctrl, m$iv)); xv <- setdiff(c(m$ctrl, m$iv), cv)
      sprintf("PLUM %s%s%s\n  /LINK=LOGIT\n  /PRINT=FIT PARAMETER SUMMARY TPARALLEL.", m$dv, if (length(cv)) paste(" BY", j(cv)) else "", if (length(xv)) paste(" WITH", j(xv)) else "") })),
    mlogit = { pv <- c(r$ctrl, r$iv); cv <- cat_of(pv); xv <- setdiff(pv, cv)
      sprintf("NOMREG %s (BASE=%s ORDER=ASCENDING)%s%s\n  /PRINT=PARAMETER SUMMARY LRT CPS MFI.", r$dv, if (nzchar(st$aopts$ml_base %||% "")) st$aopts$ml_base else "FIRST",
              if (length(cv)) paste(" BY", j(cv)) else "", if (length(xv)) paste(" WITH", j(xv)) else "") },
    efa = sprintf("FACTOR /VARIABLES %s\n  /PRINT INITIAL KMO EXTRACTION ROTATION\n  /EXTRACTION %s\n  /ROTATION %s.", j(r$items),
                  if (identical(st$aopts$extract, "pc")) "PC" else if (identical(st$aopts$extract, "ml")) "ML" else "PAF", toupper(st$aopts$rotate %||% "VARIMAX")),
    cluster = sprintf("* 兩階段集群分析（先 Ward 法，再以各群重心為起點進行 K 平均法）。\nCLUSTER %s\n  /METHOD WARD\n  /MEASURE=SEUCLID\n  /PRINT SCHEDULE.\nQUICK CLUSTER %s\n  /CRITERIA=CLUSTER(%s)\n  /PRINT INITIAL ANOVA.",
                      j(r$vars), j(r$vars), if ((st$aopts$clus_k %||% 0) > 0) st$aopts$clus_k else "k"),
    NULL)
  if (is.null(out) || !length(out)) return(character())
  w <- st$weight %||% ""
  c(if (nzchar(w)) sprintf("WEIGHT BY %s.", w), out, if (nzchar(w)) "WEIGHT OFF.")
}

# items：list(list(st, label, roles = list(list(title, vars)), tables = 表格標題)）
# info：list(fname, n, p, weight, clean = 文字段落, comps, clusters, mi, meta)
write_log_docx <- function(path, info, items) {
  doc <- officer::read_docx()
  doc <- officer::body_set_default_section(doc, officer::prop_section(page_margins = officer::page_mar(top = 1, bottom = 1, left = 1, right = 1)))
  P <- function(x, bold = FALSE, size = 11, after = 3, color = "black", font = NULL) {
    pr <- officer::fp_text(bold = bold, font.size = size, color = color, font.family = font %||% "Calibri")
    officer::fpar(officer::ftext(x, pr), fp_p = officer::fp_par(padding.bottom = after, line_spacing = 1.15))
  }
  add <- function(...) doc <<- officer::body_add_fpar(doc, P(...))
  code <- function(x) for (ln in unlist(strsplit(x, "\n"))) add(ln, size = 9.5, after = 0, color = "#333333", font = "Consolas")
  lab_of <- function(v) { l <- var_label(v, info$meta); if (identical(l, v)) v else sprintf("%s（%s）", v, l) }

  add("分析紀錄", bold = TRUE, size = 16, after = 6)
  add(sprintf("匯出時間：%s", format(Sys.time(), "%Y-%m-%d %H:%M")))
  add(sprintf("程式：拖拖拉拉統計所（程式更新日期 %s）", app_build_date()))
  add(sprintf("統計環境：%s", R.version.string))

  add("一、資料", bold = TRUE, size = 13, after = 4)
  add(sprintf("資料檔：%s（%d 位受訪者、%d 個變項）", info$fname %||% "", info$n %||% 0L, info$p %||% 0L))
  add(sprintf("加權：%s", if (nzchar(info$weight %||% "")) sprintf("以「%s」為權數", lab_of(info$weight)) else "未加權"))
  if (length(info$clean)) { add("資料清理步驟：", bold = TRUE); for (p in info$clean) add(gsub("<[^>]+>", "", p)) }
  else add("資料清理步驟：無")
  if (length(info$comps)) {
    add("合併變項（題目平均，與 SPSS 的 MEAN() 相同：有作答的題目平均，全部遺漏才算遺漏）：", bold = TRUE)
    for (cn in names(info$comps)) add(sprintf("%s = MEAN(%s)", cn, paste(info$comps[[cn]], collapse = ", ")))
  }
  if (length(info$clusters)) {
    add("由分析產生的變項：", bold = TRUE)
    for (nm in names(info$clusters)) { def <- info$clusters[[nm]]
      add(sprintf("%s：%s（%s）", nm, switch(def$kind %||% "cluster", psm = "傾向分數配對樣本", lca = sprintf("潛在類別分析 %d 類，依最大後驗機率歸類", def$k),
                                           sprintf("兩階段集群分析 %d 群", def$k)), paste(def$vars, collapse = "、"))) }
  }
  if (isTRUE(info$mi$mi_on)) add(sprintf("多重插補：開啟（mice 套件，插補 %d 次，Rubin 法則合併%s）", as.integer(info$mi$mi_m %||% 20),
                                         if (length(info$mi$mi_aux)) sprintf("；輔助變項：%s", paste(info$mi$mi_aux, collapse = "、")) else ""))

  add("二、分析設定", bold = TRUE, size = 13, after = 4)
  if (!length(items)) add("（沒有分析）")
  used_pk <- character()
  for (i in seq_along(items)) {
    it <- items[[i]]; st <- it$st; ao <- st$aopts %||% list(); o <- st$opts %||% list()
    add(sprintf("分析 %d：%s", i, it$label), bold = TRUE, size = 12, after = 3)
    for (rl in it$roles) if (length(rl$vars)) add(sprintf("%s：%s", rl$title, paste(vapply(rl$vars, lab_of, ""), collapse = "、")))
    if (st$an %in% c("lm", "logit", "ologit", "sem", "pls", "gsem")) {
      ms <- st$models[[if (st$an == "pls") "sem" else st$an]] %||% list(); s <- st$spec
      if (length(s$dv) && !any(vapply(ms, function(m) identical(m, s), TRUE))) ms <- c(ms, list(s))
      if (st$an %in% c("lm", "logit", "ologit")) ms <- unlist(reg_chain(ms, !isFALSE(ao$staged)), recursive = FALSE)
      for (k in seq_along(ms)) { m <- ms[[k]]
        add(sprintf("模型 %d：依變項 %s；控制變項 %s；自變項 %s%s", k, paste(m$dv, collapse = "、"), if (length(m$ctrl)) paste(m$ctrl, collapse = "、") else "（無）",
                    if (length(m$iv)) paste(m$iv, collapse = "、") else "（無）", if (!(m$method %||% "enter") %in% "enter") sprintf("（%s）", m$method) else "")) }
    }
    # 變項的測量尺度（類別變項的參照組）
    vts <- st$vtype[intersect(names(st$vtype), unique(unlist(st$r)))]
    cats <- vts[vapply(vts, function(t) !identical(t, "cont"), TRUE)]
    if (length(cats)) add(sprintf("類別變項（參照組的值）：%s", paste(sprintf("%s（%s）", names(cats), unlist(cats)), collapse = "、")))
    keys <- LOG_OPTS[[st$an]]
    if (length(keys)) add(sprintf("分析選項：%s", paste(sprintf("%s = %s", keys, vapply(names(keys), function(k) log_val(ao[[k]]), "")), collapse = "；")))
    se <- if (st$an %in% c("lm", "logit", "ologit", "mlogit", "med", "mod")) switch(o$se %||% "classic", HC1 = "穩健標準誤 HC1", HC3 = "穩健標準誤 HC3", "一般標準誤") else NULL
    add(sprintf("表格設定：小數 %s 位；%s%s%s%s", o$d %||% 3, if (isTRUE(o$marginal)) "標示 p < .10；" else "", if (!is.null(se)) paste0(se, "；") else "",
                if (isTRUE(o$show_ci)) "顯示 95% 信賴區間；" else "", if (identical(o$lang, "en")) "英文表格" else "中文表格"))
    if (nzchar(st$weight %||% "")) add(sprintf("加權：%s", st$weight))
    add(sprintf("方法：%s", LOG_METHOD[[st$an]] %||% ""))
    pk <- LOG_PKGS[[st$an]] %||% "stats"; used_pk <- union(used_pk, pk)
    add(sprintf("使用套件：%s", paste(sprintf("%s %s", pk, vapply(pk, function(p) { v <- pkg_ver(p); if (is.na(v)) "（未安裝）" else v }, "")), collapse = "、")))
    if (length(it$tables)) add(sprintf("產生的表格：%s", paste(gsub("<[^>]+>", "", it$tables), collapse = "；")))
    sx <- tryCatch(spss_syntax(st, function(v) st$vtype[[v]] %||% "cont"), error = function(e) character())
    if (length(sx)) { add("對應的 SPSS 語法（參考用）：", after = 1); code(paste(sx, collapse = "\n")); add("", after = 2) }
  }

  add("三、套件版本", bold = TRUE, size = 13, after = 4)
  base_pk <- c("shiny", "officer", "flextable", "survey", "sandwich")
  pk <- unique(c(base_pk, setdiff(used_pk, "stats")))
  vers <- vapply(pk, pkg_ver, "")
  add(paste(sprintf("%s %s", pk[!is.na(vers)], vers[!is.na(vers)]), collapse = "；"))
  add("說明：本紀錄由程式自動產生。表格中的數值皆由上列方法與套件計算；SPSS 語法僅供對照，加權、穩健標準誤、Bootstrap 等設定可能無法完全對應。", size = 9.5, color = "#555555")
  print(doc, target = path)
  invisible(path)
}
