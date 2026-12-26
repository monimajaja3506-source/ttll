# 社會科學量化分析工具（第一階段）
library(shiny)
library(sortable)
options(shiny.maxRequestSize = 500 * 1024^2)

ANALYSES <- c(
  "鑑別度與信效度分析" = "scale",
  "探索性因素分析" = "efa",
  "樣本背景統計" = "bg",
  "敘述統計" = "desc",
  "獨立樣本 t 檢定" = "ttest",
  "成對樣本 t 檢定" = "paired",
  "單因子變異數分析" = "anova",
  "二因子變異數分析" = "anova2",
  "共變數分析（ANCOVA）" = "ancova",
  "重複量數變異數分析" = "rmanova",
  "卡方檢定" = "chisq",
  "相關分析" = "cor",
  "線性迴歸" = "lm",
  "邏輯斯迴歸" = "logit",
  "序位邏輯斯迴歸" = "ologit",
  "多元邏輯斯迴歸（無序類別）" = "mlogit",
  "中介效果" = "med",
  "調節效果" = "mod",
  "驗證性因素分析（CFA）" = "cfa",
  "共同方法變異檢定" = "cmv",
  "編碼者間信度" = "agree",
  "傾向分數配對（PSM）" = "psm",
  "差異中之差異（DID）" = "did",
  "追蹤資料總覽（流失、變化、ICC）" = "pandesc",
  "追蹤資料迴歸（固定／隨機效果）" = "panel",
  "追蹤資料迴歸（類別依變項）" = "plogit",
  "交叉延宕分析（CLPM、RI-CLPM）" = "clpm",
  "成長曲線分析（LGCM）" = "growth",
  "動態追蹤資料模型（GMM）" = "dpanel",
  "跨年度合併分析（重複橫斷面）" = "trend",
  "斷點迴歸（RDD）" = "rdd",
  "結構方程模型：CB-SEM" = "sem",
  "結構方程模型：PLS-SEM" = "pls",
  "廣義結構方程模型（GSEM）" = "gsem",
  "多層次線性模型（HLM）" = "hlm",
  "多層次邏輯斯迴歸" = "hlogit",
  "集群分析" = "cluster",
  "潛在類別分析（LCA）" = "lca")
HLM_ROLES <- list(list(id = "dv", title = "依變項", single = TRUE),
                  list(id = "l1", title = "第一層變項（個人層次）"),
                  list(id = "l2", title = "第二層變項（組層次）"),
                  list(id = "grp", title = "分組變項（第二層單位，例如縣市、學校）", single = TRUE))

REG_ROLES <- list(list(id = "dv", title = "依變項", single = TRUE),
                  list(id = "ctrl", title = "控制變項（第一階）"),
                  list(id = "iv", title = "自變項（第二階）"),
                  # 按「加一階」才會出現的格子（reg_steps 決定顯示到第幾組自變項）
                  list(id = "iv2", title = "自變項（第三階）", step = 2), list(id = "iv3", title = "自變項（第四階）", step = 3),
                  list(id = "iv4", title = "自變項（第五階）", step = 4), list(id = "iv5", title = "自變項（第六階）", step = 5),
                  list(id = "iv6", title = "自變項（第七階）", step = 6),
                  list(id = "cluster", title = "叢集變項（選填，例如縣市、學校）", single = TRUE))
ROLES <- list(
  scale = list(),
  bg = list(list(id = "vars", title = "背景變項（類別）")),
  desc = list(list(id = "vars", title = "變項")),
  ttest = list(list(id = "dvs", title = "檢定變項"), list(id = "groups", title = "分組變項（可放多個，會並排）")),
  paired = list(list(id = "pre", title = "前測（依順序配對）"), list(id = "post", title = "後測（依順序配對）")),
  anova = list(list(id = "dvs", title = "依變項"), list(id = "group", title = "分組變項", single = TRUE)),
  anova2 = list(list(id = "dvs", title = "依變項（可放多個）"), list(id = "a", title = "自變項 A（分組）", single = TRUE),
                list(id = "b", title = "自變項 B（分組）", single = TRUE)),
  ancova = list(list(id = "dvs", title = "依變項（例如後測，可放多個）"),
                list(id = "covs", title = "共變項（例如前測；個數與依變項相同時依順序配對，否則全部共用）"),
                list(id = "groups", title = "自變項（分組，可放 1～2 個）")),
  rmanova = list(list(id = "meas", title = "各次測量（依時間順序；多個依變項時依序放，例如聽力前、聽力後、閱讀前、閱讀後）"),
                 list(id = "group", title = "受試者間分組變項（選填，混合設計）", single = TRUE)),
  chisq = list(list(id = "rows", title = "列變項"), list(id = "col", title = "欄變項", single = TRUE)),
  cor = list(list(id = "vars", title = "變項")),
  lm = REG_ROLES,
  logit = REG_ROLES,
  ologit = REG_ROLES,
  mlogit = list(list(id = "dv", title = "依變項（無序類別，3 類以上）", single = TRUE), list(id = "ctrl", title = "控制變項"), list(id = "iv", title = "自變項")),
  efa = list(list(id = "items", title = "題目（至少 3 題）")),
  med = list(list(id = "dv", title = "依變項", single = TRUE),
             list(id = "iv", title = "自變項", single = TRUE),
             list(id = "med", title = "中介變項（可放多個；序列中介依放入順序）"),
             list(id = "mod", title = "調節變項 W（選填，被調節的中介）", single = TRUE),
             list(id = "ctrl", title = "控制變項")),
  mod = list(list(id = "dv", title = "依變項", single = TRUE),
             list(id = "iv", title = "自變項", single = TRUE),
             list(id = "mod", title = "調節變項", single = TRUE),
             list(id = "ctrl", title = "控制變項")),
  cfa = list(list(id = "latents", title = "潛在變項（拖入合併變項，每個合併變項為一個構面）"),
             list(id = "group", title = "分組變項（選填，測量恆等性）", single = TRUE)),
  cmv = list(list(id = "vars", title = "研究變項（合併變項以其題目檢定，也可放單題）"),
             list(id = "marker", title = "記號變數（選填：理論上與研究變項無關的變項）", single = TRUE)),
  sem = list(list(id = "dv", title = "依變項（本條路徑）", single = TRUE),
             list(id = "iv", title = "預測變項（本條路徑）"),
             list(id = "group", title = "分組變項（選填，多群組比較）", single = TRUE)),
  pls = list(list(id = "dv", title = "依變項（本條路徑）", single = TRUE),
             list(id = "iv", title = "預測變項（本條路徑）")),
  gsem = list(list(id = "dv", title = "依變項（本條式子）", single = TRUE),
              list(id = "iv", title = "預測變項（本條式子）")),
  agree = list(list(id = "codes", title = "各編碼者的編碼（每位編碼者一欄；多個類目依序放：類目一的編碼者 A、B，類目二的編碼者 A、B…）")),
  psm = list(list(id = "dvs", title = "結果變項（可放多個）"),
             list(id = "treat", title = "處理變項（兩類，例如 0 = 控制組、1 = 實驗組）", single = TRUE),
             list(id = "covs", title = "配對變項（影響是否接受處理的變項）")),
  did = list(list(id = "dvs", title = "結果變項（可放多個）"),
             list(id = "treat", title = "處理組變項（兩類，例如 0 = 控制組、1 = 實驗組）", single = TRUE),
             list(id = "time", title = "時間變項（年度、期別）", single = TRUE),
             list(id = "ctrl", title = "控制變項（選填）"),
             list(id = "unit", title = "個體代號（選填：追蹤資料，加做雙向固定效果與叢集標準誤）", single = TRUE)),
  panel = list(list(id = "dv", title = "依變項（寬格式時依序放各波）"),
               list(id = "iv", title = "自變項（寬格式時依序放：自變項一的各波、自變項二的各波…）"),
               list(id = "unit", title = "個體代號（長格式，例如受訪者編號、縣市）", single = TRUE),
               list(id = "time", title = "時間變項（長格式，選填）", single = TRUE)),
  rdd = list(list(id = "dvs", title = "結果變項（可放多個，會並排）"),
             list(id = "run", title = "分配變項（running variable，例如分數、年齡）", single = TRUE),
             list(id = "treat", title = "實際接受處理（選填：模糊斷點）", single = TRUE),
             list(id = "covs", title = "共變項（選填：檢定在斷點是否連續）")),
  hlm = HLM_ROLES,
  hlogit = HLM_ROLES,
  cluster = list(list(id = "vars", title = "集群變項（連續變項或合併變項，至少 2 個）")),
  lca = list(list(id = "items", title = "潛在類別指標（類別題目，例如是非題、有無參與，至少 3 題）")))
# 跨年度合併分析
ROLES$trend <- list(list(id = "dvs", title = "要比較的變項（可放多題；連續看平均數、類別看百分比）"),
                    list(id = "year", title = "年度", single = TRUE),
                    list(id = "bg", title = "背景變項（選填：各年度樣本背景表）"),
                    list(id = "iv", title = "自變項（選填：合併迴歸）"),
                    list(id = "ctrl", title = "控制變項（選填：合併迴歸）"),
                    list(id = "birth", title = "出生年（選填：世代表）", single = TRUE))
# 追蹤資料的五個分析：長格式放個體代號與時間；寬格式在選項設定波數
PAN_UT <- list(list(id = "unit", title = "個體代號（長格式，例如受訪者編號、公司）", single = TRUE), list(id = "time", title = "時間變項（長格式：年度、波次）", single = TRUE))
ROLES$pandesc <- c(list(list(id = "vars", title = "要觀察的變項（可放多個；寬格式時依序放變項一的各波、變項二的各波…）")), PAN_UT,
                   list(list(id = "base", title = "背景變項（選填：比較流失者與留下者）")))
ROLES$plogit <- c(list(list(id = "dv", title = "類別依變項（二分或有序；寬格式時依序放各波）"),
                       list(id = "iv", title = "自變項（寬格式時依序放：自變項一的各波、自變項二的各波…）")), PAN_UT)
ROLES$clpm <- c(list(list(id = "x", title = "X（一個變項；寬格式時依序放各波）"), list(id = "y", title = "Y（一個變項；寬格式時依序放各波）")), PAN_UT,
                list(list(id = "ctrl", title = "不隨時間改變的控制變項（選填，例如性別）")))
ROLES$growth <- c(list(list(id = "y", title = "依變項（一個變項；寬格式時依序放各波）")), PAN_UT,
                  list(list(id = "covs", title = "背景變項（選填：解釋起始值與成長率的差異）")))
ROLES$dpanel <- c(list(list(id = "dv", title = "依變項（前一期的值會自動放入模型）"), list(id = "iv", title = "嚴格外生的自變項（選填：不受依變項過去的影響）"),
                       list(id = "endo", title = "內生的自變項（選填：可能受依變項影響）")), PAN_UT)
REG_AN <- c("lm", "logit", "ologit"); REG_STEP_MAX <- 6
PAN_NEW <- c("pandesc", "plogit", "clpm", "growth", "dpanel")
REG_LIKE <- c("lm", "logit", "ologit", "mlogit", "med", "mod", "sem", "pls", "gsem", "hlm", "hlogit")
# CB-SEM 與 PLS-SEM 共用同一份路徑設定
model_key <- function(an) if (identical(an, "pls")) "sem" else an
AOPT_DEFAULT <- list(extract = "pc", rotate = "varimax", nf_mode = "parallel", nf = 2, hide_small = FALSE, boot = 5000,
                     med_methods = c("bk", "boot", "causal"), causal_sims = 1000, causal_int = FALSE, causal_sens = TRUE,
                     med_struct = "parallel", med_wpaths = "a", jn = TRUE,
                     sem_est = "MLR", sem_missing = "listwise", sem_ci = "mc", sem_boot = 1000,
                     hlm_c1 = "group", hlm_c2 = "grand", hlm_gm = FALSE, hlm_slopes = character(), hlm_cross = character(), chi_pct = "col", chi_resid = FALSE, staged = TRUE, reg_steps = 1, reg_missing = "listwise", cor_missing = "pairwise",
                     step_in = .05, step_out = .10,
                     sv_extract = "pc", sv_nf_mode = "one", sv_nf = 2, sv_rotate = "varimax",
                     clus_k = 0, clus_std = TRUE, clus_outl = FALSE, cmv_methods = c("harman", "cfa", "ulmc", "marker"), pls_cmv = FALSE,
                     pls_boot = 5000, pls_missing = "listwise", pls_plsc = FALSE, pls_q2bf = TRUE, pls_q2pred = TRUE, pls_modes = list(),
                     gsem_L = TRUE, gsem_fam = list(), gsem_base = list(), auto = list(), rm_k = 0,
                     agr_k = 0, agr_level = "nominal",
                     psm_method = "nearest", psm_ratio = 1, psm_caliper = .2, psm_replace = FALSE, psm_bw = .06,
                     did_t0 = NA, pan_k = 0, pan_twoway = TRUE, pan_se = "cluster",
                     pl_link = "logit", cl_model = "both", cl_eq = FALSE, pn_miss = "fiml", gr_shape = "auto",
                     dp_model = "sys", dp_step = "2", dp_lags = 0, dp_collapse = TRUE, dp_ylag = 1,
                     rdd_c = 0, rdd_kernel = "triangular", rdd_p = 1,
                     tr_int = TRUE, tr_fig = TRUE, tr_width = 5, tr_ccrem = FALSE,
                     mi_on = FALSE, mi_m = 20, mi_aux = character(), aov_post = "scheffe", aov_welch = FALSE, ml_base = "", lca_k = 0, lca_max = 6)

# 自動附加的相關分析與共同方法變異（Harman）：各分析各自記住是否附加，沒改過時用預設
# 相關矩陣：迴歸、中介、調節、多層次、SEM 系列預設附加；集群分析可勾選但預設不附加
# 共同方法變異：同源自陳資料的因果分析預設附加；調節效果（共同方法變異只會讓交互作用變弱，Siemsen et al., 2010）、
#   邏輯斯（依變項常為客觀行為）、集群分析、CFA 可勾選但預設不附加
AUTO_APPLY <- list(cor = c("lm", "logit", "ologit", "med", "mod", "hlm", "hlogit", "sem", "pls", "gsem", "cluster"),
                   cmv = c("lm", "logit", "ologit", "med", "mod", "hlm", "hlogit", "sem", "pls", "gsem", "cluster", "cfa"))
AUTO_DEF <- list(cor = c("lm", "logit", "ologit", "med", "mod", "hlm", "hlogit", "sem", "pls", "gsem"),
                 cmv = c("lm", "ologit", "med", "hlm", "sem", "pls", "gsem"))
auto_on <- function(ao, kind, an) {
  if (!an %in% AUTO_APPLY[[kind]]) return(FALSE)
  v <- ao$auto[[kind]][[an]]
  if (is.null(v)) an %in% AUTO_DEF[[kind]] else isTRUE(v)
}

code_id <- function(prefix, v) paste0(prefix, paste(utf8ToInt(v), collapse = "_"))

# 分析方法選單分組
ANALYSIS_GROUPS <- local({
  # 依論文第四章的順序；組內由常用到進階
  g <- list("一、樣本與描述" = c("bg", "desc"), "二、信效度" = c("scale", "efa", "cfa", "cmv"),
            "三、差異分析" = c("ttest", "paired", "chisq", "anova", "anova2", "ancova", "rmanova"),
            "四、相關與迴歸" = c("cor", "lm", "logit", "ologit", "mlogit"),
            "五、中介與調節" = c("med", "mod"), "六、分群（類型分析）" = c("cluster", "lca"),
            "七、結構方程模型" = c("sem", "pls", "gsem"), "八、多層次模型" = c("hlm", "hlogit"),
            "九、因果推論與追蹤資料" = c("psm", "did", "rdd", "pandesc", "panel", "plogit", "clpm", "growth", "dpanel", "trend"), "十、內容分析" = c("agree"))
  stopifnot(setequal(unlist(g), ANALYSES))
  lapply(g, function(ids) ANALYSES[match(ids, ANALYSES)])
})

ico_lab <- function(name, text) tagList(icon(name), text)

ui <- fluidPage(
  title = "拖拖拉拉統計所",
  tags$head(tags$link(rel = "stylesheet", href = paste0("style.css?v=", as.integer(Sys.time()))),
            tags$script(src = paste0("app.js?v=", as.integer(Sys.time()))),
            tags$link(rel = "icon", type = "image/png", href = "favicon.png")),
  div(class = "bg-blobs", div(class = "blob b1"), div(class = "blob b2"), div(class = "blob b3"), div(class = "blob b4")),
  div(class = "topbar glass",
    tags$img(class = "logo-img", src = "favicon.png", alt = ""),
    div(class = "brand", "拖拖拉拉統計所"),
    # 程式自己的視窗：用 Windows 的「開啟」視窗直接讀硬碟上的檔案；瀏覽器（開發測試用）才用上傳
    div(class = "web-only", fileInput("file", NULL, accept = c(".sav", ".csv", ".xls", ".xlsx"), buttonLabel = ico_lab("file-import", "讀取資料"), placeholder = "選擇 .sav、.csv 或 Excel 檔")),
    tags$button(type = "button", class = "btn btn-sm host-only host-btn host-open", `data-cmd` = "open",
                title = "開啟資料檔（.sav、.csv、Excel）或專案檔（Ctrl+O）", icon("folder-open"), "開啟"),
    tags$button(type = "button", class = "btn btn-sm host-only host-btn host-save", `data-cmd` = "save",
                title = "儲存專案（Ctrl+S）", icon("floppy-disk"), "儲存"),
    actionButton("pool_open", "合併各年", icon = icon("layer-group"), class = "btn-sm sug-btn", title = "把各年或各波的檔案合併成一份：每年訪問不同的人，或追蹤同一批人都可以"),
    uiOutput("undo_btns", inline = TRUE),
    div(class = "mode-switch",
      tags$button(type = "button", class = "mode-btn", `data-mode` = "clean", icon("broom"), "資料清理"),
      tags$button(type = "button", class = "mode-btn on", `data-mode` = "analysis", icon("chart-column"), "分析")),
    uiOutput("n_info", inline = TRUE),
    div(class = "top-field", selectInput("analysis", "分析方法", ANALYSIS_GROUPS, selected = "bg", width = "270px")),
    div(class = "top-field", selectInput("weight", "加權", c("不加權" = ""), width = "200px")),
    actionButton("sug_open", "分析建議", icon = icon("lightbulb"), class = "btn-sm sug-btn", title = "依資料的變項與研究設計，建議可以做的分析"),
    div(class = "top-spacer"),
    div(class = "proj-btns web-only",
      downloadButton("save_proj", "儲存專案", icon = icon("floppy-disk"), class = "btn-sm"),
      div(class = "proj-open", fileInput("open_proj", NULL, accept = ".qproj", buttonLabel = ico_lab("folder-open", "開啟專案"))))
  ),
  uiOutput("checks_box"),
  div(class = "cols",
    div(class = "col glass",
      div(class = "col-title", icon("list-ul"), "全部題目"),
      textInput("search", NULL, placeholder = "搜尋變項名稱或題目"),
      div(class = "legend", span(class = "vt vt-c", "連"), "連續", span(class = "vt vt-o", "順"), "順序",
          span(class = "vt vt-k", "類"), "類別", span(class = "vt vt-m", "合"), "合併"),
      div(class = "hint", "把題目拖到中間或右邊的格子；拖回這裡或在格子裡雙擊即可移除。點題目前面的小標籤可換尺度；雙擊題目可修改變項名稱與表格中的名稱。"),
      uiOutput("var_list")),
    div(class = "col glass",
      div(class = "col-title", icon("layer-group"), "合併變項（多題平均）"),
      div(class = "hint", "每個盒子是一個合併變項：把題目拖進去，隨時可以拖進拖出、在盒子之間搬移，改了立即生效。點名稱可以改名；拖名稱左邊的「合」標籤，可以把整個構面直接放進右邊的變項角色。"),
      uiOutput("comp_boxes"),
      actionButton("comp_new", "新增合併變項", icon = icon("plus"), class = "btn-primary btn-sm btn-block")),
    div(class = "col glass",
      div(class = "col-title", icon("table-cells-large"), "變項角色"),
      uiOutput("an_help"),
      uiOutput("roles"),
      uiOutput("miss_ui"),
      uiOutput("type_selectors"),
      uiOutput("analysis_opts"),
      uiOutput("model_panel")),
    div(class = "col col-result glass",
      div(class = "result-head",
        div(class = "col-title", icon("wave-square"), "即時結果"),
        div(class = "result-actions",
          actionButton("add_report", "加入報告", icon = icon("plus"), class = "btn-sm"),
          downloadButton("dl_current", "匯出目前表格", icon = icon("file-export"), class = "btn-sm"),
          downloadButton("dl_report", "匯出報告（Word）", icon = icon("file-word"), class = "btn-sm btn-primary"),
          actionButton("ai_open", "請 ChatGPT 幫我寫分析段落", icon = icon("robot"), class = "btn-sm", title = "把表格的統計數字送到 ChatGPT（需要自己的 API 金鑰），寫成論文的結果段落；不會送出原始資料"),
          downloadButton("dl_log", "匯出分析紀錄", icon = icon("clipboard-list"), class = "btn-sm", title = "每個分析的變項、選項、方法、套件版本與對應的 SPSS 語法；投稿或口試時說明「怎麼算的」"),
          actionButton("clear_report", "清空報告", icon = icon("trash-can"), class = "btn-sm btn-link"))),
      uiOutput("report_info"),
      div(class = "lang-switch", radioButtons("lang", NULL, c("中文表格" = "zh", "English tables" = "en"), "zh", inline = TRUE)),
      tags$details(class = "opts",
        tags$summary("表格選項"),
        div(class = "opts-grid",
          checkboxInput("inc_scale", "自動加入鑑別度與信效度表格", TRUE),
          checkboxInput("inc_desc", "自動加入描述統計表格", TRUE),
          conditionalPanel(sprintf("%s.indexOf(input.analysis) >= 0", jsonlite::toJSON(AUTO_APPLY$cor)),
            checkboxInput("inc_cor", "自動加入相關分析表格（本分析）", FALSE)),
          conditionalPanel(sprintf("%s.indexOf(input.analysis) >= 0", jsonlite::toJSON(AUTO_APPLY$cmv)),
            checkboxInput("inc_cmv", "自動加入 Harman 單因子檢定（本分析）", FALSE)),
          checkboxInput("show_b", "迴歸：顯示 B 與 SE", TRUE),
          checkboxInput("show_beta", "迴歸：顯示 β", FALSE),
          checkboxInput("show_or", "邏輯斯迴歸：顯示 Exp(B)", TRUE),
          checkboxInput("show_vif", "迴歸：顯示 VIF", FALSE),
          checkboxInput("show_ci", "迴歸：顯示 95% 信賴區間", FALSE),
          checkboxInput("marginal", "標示 # p < .10", FALSE),
          checkboxInput("sort_items", "題項依平均數排序", FALSE),
          checkboxInput("show_omega", "信度：加列 McDonald's ω", FALSE),
          checkboxInput("wu_docx", "Word 報告附寫法範例", TRUE),
          selectInput("wu_verb", "寫法範例：迴歸類的用語", c("預測（X 對 Y 具有顯著的正向預測力，建議）" = "predict",
            "關聯（X 與 Y 具有顯著的正向關聯，橫斷面資料最保守）" = "assoc", "影響（X 對 Y 具有顯著的正向影響，因果語氣）" = "effect"),
            "predict", width = "100%"),
          checkboxInput("fw_show", "附研究架構圖", TRUE),
          checkboxInput("fw_result", "附研究結果圖（線上標係數）", FALSE),
          checkboxInput("fw_hyp", "架構圖標示假設編號（H1、H2…）", FALSE),
          numericInput("digits", "小數位數", 3, min = 0, max = 6, width = "110px")),
        uiOutput("sv_opts")),
      div(class = "paper", uiOutput("results")))
  ),
  # ---------------- 清理模式 ----------------
  div(class = "clean-view",
    div(class = "col glass cl-left",
      div(class = "col-title", icon("list-ul"), "變項"),
      textInput("cl_search", NULL, placeholder = "搜尋變項名稱或題目"),
      div(class = "hint cl-legend", span(span(class = "cl-flag warn", "⚠"), "提醒"), span(span(class = "cl-flag done", "✎"), "已清理"),
          span(span(class = "cl-flag rev", "疑反"), "疑似反向題")),
      uiOutput("cl_vars")),
    div(class = "col glass cl-mid", uiOutput("cl_detail")),
    div(class = "col glass cl-right",
      div(class = "col-title", icon("list-check"), "清理步驟"),
      div(class = "hint", "原始資料不會被改動；步驟依序套用，分析與報告都使用清理後的資料。"),
      div(class = "cl-add",
        actionButton("cl_batch", "批次設遺漏值", icon = icon("eraser"), class = "btn-sm"),
        actionButton("cl_filter", "篩選樣本", icon = icon("filter"), class = "btn-sm"),
        actionButton("cl_listwise", "完全排除法", icon = icon("user-slash"), class = "btn-sm"),
        actionButton("cl_mi", "多重插補", icon = icon("wand-magic-sparkles"), class = "btn-sm")),
      uiOutput("cl_mi_info"),
      uiOutput("cl_steps"),
      div(class = "cl-export", downloadButton("cl_export", "匯出清理後資料（.sav）", class = "btn-sm btn-primary btn-block"))))
)

# 由啟動程式（exe）開啟時：視窗關閉、5 秒內沒有新的連線（例如只是重新整理），就結束 R
STANDALONE <- new.env(); STANDALONE$n <- 0L

server <- function(input, output, session) {
  # APP_STANDALONE = "window"：程式自己的視窗，R 由啟動程式在視窗關閉時結束，這裡不自動停止
  # APP_STANDALONE = "1"：Edge／瀏覽器，沒有連線 5 秒後自動停止
  if (identical(Sys.getenv("APP_STANDALONE"), "1")) {
    STANDALONE$n <- STANDALONE$n + 1L
    session$onSessionEnded(function() {
      STANDALONE$n <- STANDALONE$n - 1L
      later::later(function() if (STANDALONE$n <= 0L) stopApp(), 5)
    })
  }
  rv <- reactiveValues(dat = NULL, meta = NULL, fname = NULL, comps = list(), vtype = list(), mlevel = list(),
                       rename = list(), relevel = list(), role_init = list(), se = "classic", aopts = AOPT_DEFAULT,
                       gpairs = list(), models = list(lm = list(), logit = list()),
                       report = list(), ver = 0, boxes = list(), box_seq = 0, box_struct = 0,
                       raw_dat = NULL, raw_meta = NULL, steps = list(), step_seq = 0, clean = NULL, report_dirty = FALSE,
                       rep_items = list(), var_order = character(), dropped = character(),
                       clusters = list(), clus_sizes = list(), en = list(label = list(), vlab = list()))

  # ---------------- 讀取資料 ----------------
  # rv$raw_dat / rv$raw_meta：原始資料（永遠不改）；rv$dat / rv$meta：套用清理步驟後的資料，所有分析都用這份
  rebuild <- function() {
    if (is.null(rv$raw_dat)) return()
    res <- clean_apply(rv$raw_dat, rv$raw_meta, rv$steps)
    # 清理模式裡刪除的變項不納入、拖曳排好的順序套用到所有清單與匯出
    vars <- apply_order(setdiff(names(res$dat), rv$dropped), rv$var_order)
    rv$clean <- res; rv$dat <- res$dat[, vars, drop = FALSE]; rv$meta <- res$meta
  }
  set_data <- function(x, fname, steps = list(), view = list()) {
    rv$raw_dat <- x$dat; rv$raw_meta <- x$meta; rv$fname <- fname
    rv$var_order <- view$var_order %||% character(); rv$dropped <- view$dropped %||% character()
    rv$steps <- steps; rv$step_seq <- max(c(0, vapply(steps, function(s) as.numeric(s$id), 0)))
    rebuild()
    rv$comps <- list(); rv$vtype <- list(); rv$mlevel <- list(); rv$gpairs <- list(); rv$rename <- list(); rv$relevel <- list()
    rv$boxes <- list(); rv$box_struct <- rv$box_struct + 1; rv$clusters <- list(); rv$clus_sizes <- list(); rv$en <- list(label = list(), vlab = list())
    rv$models <- list(lm = list(), logit = list()); rv$role_init <- list(); rv$ver <- rv$ver + 1
    nums <- names(x$dat)[vapply(x$dat, is.numeric, logical(1))]
    auto <- nums[grepl("^(w|wt|wr|wgt|weight|weights|權數|加權|加權權數)[0-9_]*$", nums, ignore.case = TRUE)]
    updateSelectInput(session, "weight", choices = c("不加權" = "", stats::setNames(nums, vapply(nums, var_display, "", meta = x$meta, n = 12))),
                      selected = if (length(auto)) auto[1] else "")
    # 剛讀取／開啟的狀態視為「已儲存」（等畫面上的選單都更新完再記下來）
    mark_clean()
  }
  load_file <- function(path, name, sheet = NULL) {
    x <- tryCatch(read_any(path, name, sheet), error = function(e) e)
    if (inherits(x, "error")) return(showNotification(paste("讀取失敗：", conditionMessage(x)), type = "error"))
    fname <- if (!is.null(sheet)) sprintf("%s（%s）", name, sheet) else name
    set_data(x, fname)
    show_suggest()
  }
  # 資料檔：path 是實際讀取的位置（上傳時是暫存檔），name 是顯示的檔名
  pending_xl <- NULL
  open_data <- function(path, name) {
    if (tolower(tools::file_ext(name)) %in% c("xls", "xlsx")) {
      sh <- tryCatch(excel_sheets(path), error = function(e) NULL)
      if (length(sh) > 1) {
        pending_xl <<- list(path = path, name = name)
        showModal(modalDialog(title = "選擇工作表", easyClose = TRUE,
          tags$p(sprintf("「%s」有 %d 個工作表，要讀取哪一個？", name, length(sh))),
          radioButtons("xl_sheet", NULL, sh, sh[1]),
          div(class = "hint", "第一列會當作變項名稱，空白格當作遺漏值；文字選項（例如「男」「女」）會轉成 1、2… 並加上數值標籤。"),
          footer = tagList(modalButton("取消"), actionButton("xl_ok", "讀取", class = "btn-primary"))))
        return()
      }
    }
    load_file(path, name)
  }
  pool_server(input, output, session, function(x, name) {
    set_data(x[c("dat", "meta")], name); proj_path(NULL)
    pn <- isTRUE(x$panel); rv$role_init <- pool_roles(x$meta, pn); rv$aopts$tr_ccrem <- FALSE; if (pn) rv$aopts$pan_k <- 0; rv$ver <- rv$ver + 1
    updateSelectInput(session, "analysis", selected = if (pn) "pandesc" else "trend")
  })
  output$pool_map <- output$pool_map2 <- downloadHandler(function() "各年題目對應表.csv", function(file) pool_map_csv(rv$raw_meta$pool, file))
  observeEvent(input$file, open_data(input$file$datapath, input$file$name))
  observeEvent(input$xl_ok, { removeModal(); req(pending_xl); load_file(pending_xl$path, pending_xl$name, input$xl_sheet) })
  observeEvent(input$load_demo, {
    p <- Sys.getenv("SURVEY_DEMO_PATH", "../範例資料/範例問卷.sav")
    set_data(read_any(p), basename(p)); proj_path(NULL)
    show_suggest()
  })

  # ---------------- 分析建議（R/suggest.R） ----------------
  # 只依研究設計與變項性質建議，不依結果是否顯著
  show_suggest <- function() {
    req(rv$dat)
    vs <- isolate(all_vars()); m <- isolate(meta_full())
    ch <- stats::setNames(vs, vapply(vs, var_display, "", meta = m, n = 24))
    showModal(modalDialog(title = tagList(icon("lightbulb"), " 分析建議"), size = "l", easyClose = TRUE,
      div(class = "hint", "依資料裡的變項性質和你的研究設計，列出可以做的分析。按「套用」會切換到該分析並放好變項（需要時自動建立合併變項），之後可以再調整。",
          "建議只依研究設計與變項性質，不依結果是否顯著：分析應在看結果之前依研究問題決定。"),
      div(class = "sug-q",
        radioButtons("sug_design", "1. 研究設計", SUG_DESIGNS, "cross"),
        selectInput("sug_dv", "2. 主要依變項（想解釋或預測的結果；選填）", c("還沒決定" = "", ch), width = "100%"),
        selectizeInput("sug_ivs", "3. 主要自變項（選填，可多選；不選時用偵測到的量表與連續變項）", ch, multiple = TRUE, width = "100%")),
      uiOutput("sug_list"),
      footer = modalButton("關閉")))
  }
  observeEvent(input$sug_open, { if (is.null(rv$dat)) showNotification("請先讀取資料。", type = "warning") else show_suggest() })
  sug_cur <- reactive({
    req(rv$dat)
    sc <- sug_scan(dat_full(), meta_full(), rv$comps, cur_mlevel)
    list(sc = sc, list = sug_build(sc, input$sug_design %||% "cross", input$sug_dv %||% "", as.character(input$sug_ivs %||% character())))
  })
  output$sug_list <- renderUI({
    x <- tryCatch(sug_cur(), error = function(e) e)
    if (inherits(x, "error")) return(div(class = "err", "無法產生建議：", conditionMessage(x)))
    L <- x$list; m <- meta_full()
    lab_v <- function(v) vapply(v, function(z) var_label(z, m), "")
    role_txt <- function(s) {
      rl <- ROLES[[s$an]] %||% list()
      parts <- unlist(lapply(rl, function(r) { v <- s$roles[[r$id]]; if (length(v)) sprintf("%s：%s", sub("（.*$", "", r$title), paste(lab_v(v), collapse = "、")) }))
      c(parts, if (length(s$comps)) sprintf("建立合併變項：%s", paste(sprintf("%s（%s）", names(s$comps), vapply(s$comps, paste, "", collapse = "、")), collapse = "；")))
    }
    w <- input$weight %||% ""
    wv <- x$sc$info$var[x$sc$info$kind == "weight"]
    unl <- x$sc$unlabeled
    tagList(
      if (length(unl)) div(class = "hint box", icon("circle-question"),
        sprintf(" 這些變項沒有題目文字也沒有數值標籤，程式不知道它們是什麼，所以不會自動放進建議：%s。可在左邊清單雙擊變項補上名稱，或到「資料清理」確認。",
                paste(utils::head(unl, 10), collapse = "、"))),
      if (length(wv)) div(class = "hint box", icon("scale-balanced"), sprintf(" 偵測到權數變項「%s」%s。", paste(wv, collapse = "、"),
                                                                           if (nzchar(w)) sprintf("，目前已設定以「%s」加權", w) else "，可在上方「加權」選擇")),
      lapply(c("基本", "主要", "進階"), function(lv) {
        idx <- which(vapply(L, `[[`, "", "level") == lv)
        if (!length(idx)) return(NULL)
        tagList(div(class = "sug-level", switch(lv, 基本 = "基本分析（多數論文都會有）", 主要 = "回答研究問題的主要分析", 進階 = "進階分析（理論上有需要時再做）")),
          lapply(idx, function(i) { s <- L[[i]]
            div(class = "sug-card",
              div(class = "sug-head", tags$b(s$title),
                  tags$button(type = "button", class = "btn btn-xs btn-primary", onclick = sprintf("Shiny.setInputValue('sug_apply', %d, {priority:'event'})", i), "套用")),
              div(class = "sug-why", s$why),
              if (length(rt <- role_txt(s))) div(class = "sug-roles", lapply(rt, div)))
          }))
      }))
  })
  observeEvent(input$sug_apply, {
    L <- sug_cur()$list; i <- as.integer(input$sug_apply); req(i >= 1, i <= length(L))
    s <- L[[i]]
    # 需要的合併變項：還沒有同名的才建立
    if (length(s$comps)) {
      have <- vapply(rv$boxes, function(b) trimws(b$name %||% ""), "")
      for (nm in names(s$comps)) if (!nm %in% have) {
        rv$box_seq <- rv$box_seq + 1
        rv$boxes[[length(rv$boxes) + 1]] <- list(id = rv$box_seq, name = nm, items = s$comps[[nm]])
      }
      rv$box_struct <- rv$box_struct + 1
      rv$comps <- boxes_eval(rv$boxes, rv$dat)$comps
    }
    ri <- current_roles()
    ri <- ri[!startsWith(names(ri) %||% character(), paste0(s$an, "_"))]
    for (id in names(s$roles)) if (length(s$roles[[id]])) ri[[paste0(s$an, "_", id)]] <- s$roles[[id]]
    rv$role_init <- ri; rv$ver <- rv$ver + 1
    if (s$an %in% REG_AN) rv$aopts$reg_steps <- 1
    updateSelectInput(session, "analysis", selected = s$an)
    removeModal()
    showNotification(sprintf("已切換到「%s」並放好變項%s；可以再調整。", s$title, if (length(s$comps)) "，也建立了合併變項（可改名）" else ""), duration = 6)
  })

  observeEvent(input$se_type, rv$se <- input$se_type)

  # ---------------- 儲存／開啟專案 ----------------
  # 專案檔（.qproj）包含資料本身與所有設定：合併變項、改名、參照組、變項角色、模型、表格選項
  OPT_KEYS <- c("inc_scale", "inc_desc", "show_b", "show_beta", "show_or", "show_vif", "show_ci", "marginal", "sort_items", "show_omega", "wu_docx", "fw_show", "fw_result", "fw_hyp")
  # 自動附加相關分析／Harman：勾選框顯示目前分析的設定；換分析、復原、開專案時同步
  observe({
    an <- input$analysis %||% ""; ao <- rv$aopts
    isolate(for (k in c("cor", "cmv")) {
      id <- paste0("inc_", k); want <- auto_on(ao, k, an)
      if (!identical(isTRUE(input[[id]]), want)) updateCheckboxInput(session, id, value = want)
    })
  })
  for (k in c("cor", "cmv")) local({
    kind <- k
    observeEvent(input[[paste0("inc_", kind)]], {
      an <- input$analysis %||% ""; v <- isTRUE(input[[paste0("inc_", kind)]])
      if (an %in% AUTO_APPLY[[kind]] && !identical(auto_on(rv$aopts, kind, an), v)) {
        a <- rv$aopts$auto %||% list(); a[[kind]][[an]] <- v; rv$aopts$auto <- a
      }
    }, ignoreInit = TRUE)
  })
  current_roles <- function() {
    roles <- list()
    for (an in names(ROLES)) for (r in ROLES[[an]]) {
      key <- paste0(an, "_", r$id)
      v <- input[[rid(an, r$id)]] %||% rv$role_init[[key]]
      if (length(v)) roles[[key]] <- unlist(v)
    }
    roles
  }
  # ---------------- 復原／重做（分析畫面的操作；清理步驟另有刪除功能，不納入） ----------------
  # 每次分析設定改變並停住 0.7 秒後記下前一個狀態；最多 30 步
  UNDO_MAX <- 30
  undo_env <- new.env(); undo_env$last <- NULL; undo_env$stack <- list(); undo_env$redo <- list()
  undo_n <- reactiveVal(c(0, 0))
  undo_reset <- function() { undo_env$last <- NULL; undo_env$stack <- list(); undo_env$redo <- list(); undo_n(c(0, 0)) }
  ana_snap <- function() {
    roles <- lapply(current_roles(), function(v) as.character(unlist(v)))
    list(raw_dat = rv$raw_dat, raw_meta = rv$raw_meta, steps = rv$steps, var_order = rv$var_order, dropped = rv$dropped,
         boxes = lapply(rv$boxes, function(b) list(name = b$name %||% "", items = as.character(unlist(b$items)))),
         rename = rv$rename, relevel = rv$relevel, vtype = rv$vtype, mlevel = rv$mlevel, gpairs = rv$gpairs,
         models = rv$models, roles = Filter(length, roles), aopts = rv$aopts, rep_items = rv$rep_items,
         clusters = rv$clusters, clus_sizes = rv$clus_sizes, analysis = input$analysis, weight = input$weight %||% "", se = rv$se, en = rv$en)
  }
  # 比較用：清理步驟本身的改變不算一步
  undo_sig <- function(s) c(s[setdiff(names(s), c("raw_dat", "raw_meta", "steps", "var_order", "dropped", "rep_items"))],
                            list(vars = names(s$raw_dat), labels = s$raw_meta$label, nrep = length(s$rep_items)))
  undo_state <- debounce(reactive({ req(rv$raw_dat); ana_snap() }), 700)
  observe({
    s <- undo_state()
    isolate({
      last <- undo_env$last
      if (!is.null(last) && !identical(undo_sig(last), undo_sig(s))) {
        undo_env$stack <- utils::tail(c(undo_env$stack, list(last)), UNDO_MAX)
        undo_env$redo <- list()
        undo_n(c(length(undo_env$stack), 0))
      }
      undo_env$last <- s
    })
  })
  undo_restore <- function(s) {
    cur <- isolate(ana_snap())
    renamed <- !identical(names(s$raw_dat), names(cur$raw_dat))
    if (renamed) { rv$raw_dat <- s$raw_dat; rv$steps <- s$steps; rv$var_order <- s$var_order; rv$dropped <- s$dropped }
    rv$raw_meta <- s$raw_meta
    seq0 <- rv$box_seq
    rv$boxes <- lapply(seq_along(s$boxes), function(i) list(id = seq0 + i, name = s$boxes[[i]]$name, items = s$boxes[[i]]$items))
    rv$box_seq <- seq0 + length(s$boxes); rv$box_struct <- rv$box_struct + 1
    rv$rename <- s$rename; rv$relevel <- s$relevel; rv$vtype <- s$vtype; rv$mlevel <- s$mlevel; rv$gpairs <- s$gpairs
    rv$models <- s$models; rv$aopts <- s$aopts; rv$rep_items <- s$rep_items; sync_report()
    rv$clusters <- s$clusters; rv$clus_sizes <- s$clus_sizes; rv$se <- s$se; rv$en <- s$en %||% list(label = list(), vlab = list())
    rv$role_init <- s$roles; rv$ver <- rv$ver + 1
    rebuild()
    if (!identical(s$analysis, input$analysis)) updateSelectInput(session, "analysis", selected = s$analysis)
    if (!identical(s$weight, input$weight %||% "")) updateSelectInput(session, "weight", selected = s$weight)
    undo_env$last <- s
  }
  do_undo <- function() {
    if (!length(undo_env$stack)) return(showNotification("沒有可以復原的操作。", duration = 2))
    s <- undo_env$stack[[length(undo_env$stack)]]
    undo_env$stack <- undo_env$stack[-length(undo_env$stack)]
    undo_env$redo <- c(undo_env$redo, list(isolate(ana_snap())))
    undo_restore(s); undo_n(c(length(undo_env$stack), length(undo_env$redo)))
  }
  do_redo <- function() {
    if (!length(undo_env$redo)) return(showNotification("沒有可以重做的操作。", duration = 2))
    s <- undo_env$redo[[length(undo_env$redo)]]
    undo_env$redo <- undo_env$redo[-length(undo_env$redo)]
    undo_env$stack <- c(undo_env$stack, list(isolate(ana_snap())))
    undo_restore(s); undo_n(c(length(undo_env$stack), length(undo_env$redo)))
  }
  observeEvent(input$undo, do_undo())
  observeEvent(input$redo, do_redo())
  output$undo_btns <- renderUI({
    n <- undo_n()
    tagList(
      tags$button(type = "button", class = "btn btn-sm undo-btn", disabled = if (n[1] == 0) NA,
                  onclick = "Shiny.setInputValue('undo', Date.now(), {priority:'event'})", title = "復原（Ctrl+Z）", icon("rotate-left"), "復原"),
      tags$button(type = "button", class = "btn btn-sm undo-btn", disabled = if (n[2] == 0) NA,
                  onclick = "Shiny.setInputValue('redo', Date.now(), {priority:'event'})", title = "重做（Ctrl+Y）", icon("rotate-right"), "重做"))
  })

  collect_project <- function() {
    roles <- current_roles()
    # app 欄位是專案檔的識別碼，改名後仍維持原字串，舊專案檔才開得起來
    list(app = "量化分析工具", version = 1, saved = Sys.time(), fname = rv$fname,
         dat = rv$raw_dat, meta = rv$raw_meta, steps = rv$steps, var_order = rv$var_order, dropped = rv$dropped, comps = rv$comps,
         boxes = lapply(rv$boxes, function(b) list(name = b$name, items = b$items)), rename = rv$rename, relevel = rv$relevel,
         vtype = rv$vtype, mlevel = rv$mlevel, gpairs = rv$gpairs, models = rv$models, roles = roles,
         analysis = input$analysis, weight = input$weight, se = rv$se, digits = input$digits, wu_verb = input$wu_verb %||% "predict", aopts = rv$aopts,
         opts = sapply(OPT_KEYS, function(k) isTRUE(input[[k]]), simplify = FALSE),
         rep_items = rv$rep_items, clusters = rv$clusters, clus_sizes = rv$clus_sizes, en = rv$en, lang = input$lang %||% "zh")
  }
  output$save_proj <- downloadHandler(
    filename = function() paste0(tools::file_path_sans_ext(rv$fname %||% "分析"), "_專案.qproj"),
    content = function(file) { req(rv$dat); saveRDS(collect_project(), file) })

  apply_project <- function(p, use_saved_data) {
    # 專案檔存的是原始資料＋清理步驟（舊專案檔沒有清理步驟）
    view <- list(var_order = p$var_order, dropped = p$dropped)
    if (use_saved_data) set_data(list(dat = p$dat, meta = p$meta), p$fname, p$steps %||% list(), view)
    else set_data(list(dat = rv$raw_dat, meta = rv$raw_meta), rv$fname, p$steps %||% list(), view)
    vars <- names(rv$dat)
    # 舊專案檔只有 comps；新專案檔另存 boxes（含尚未完成的盒子）
    bx <- p$boxes %||% lapply(names(p$comps), function(cn) list(name = cn, items = p$comps[[cn]]))
    rv$boxes <- lapply(bx, function(b) { rv$box_seq <- rv$box_seq + 1
      list(id = rv$box_seq, name = b$name %||% "", items = intersect(unlist(b$items), vars)) })
    rv$box_struct <- rv$box_struct + 1
    comps <- boxes_eval(rv$boxes, rv$dat)$comps
    allv <- c(vars, names(comps))
    keep <- function(l) l[names(l) %in% allv]
    rv$comps <- comps
    # 存成變項的集群（舊專案檔沒有）：集群變項都還在才保留；人數用來比對分群結果是否改變
    rv$clusters <- Filter(function(cl) all(cl$vars %in% allv), p$clusters %||% list())
    rv$clus_sizes <- (p$clus_sizes %||% list())[intersect(names(p$clus_sizes %||% list()), names(rv$clusters))]
    allv <- c(allv, names(rv$clusters))
    rv$rename <- keep(p$rename); rv$relevel <- keep(p$relevel)
    rv$vtype <- keep(p$vtype); rv$mlevel <- keep(p$mlevel %||% list()); rv$gpairs <- keep(p$gpairs)
    rv$models <- lapply(p$models, function(ms) Filter(function(s) all(c(s$dv, s$ctrl, s$iv) %in% allv), ms))
    rv$role_init <- lapply(p$roles, function(v) v[v %in% allv])
    rv$se <- p$se %||% "classic"
    en <- p$en %||% list(); rv$en <- list(label = keep(en$label %||% list()), vlab = keep(en$vlab %||% list()))
    updateRadioButtons(session, "lang", selected = p$lang %||% "zh")
    rv$aopts <- utils::modifyList(AOPT_DEFAULT, p$aopts %||% list())
    for (k in intersect(names(p$opts), OPT_KEYS)) updateCheckboxInput(session, k, value = p$opts[[k]])
    updateNumericInput(session, "digits", value = p$digits %||% 3)
    updateSelectInput(session, "wu_verb", selected = p$wu_verb %||% "predict")
    updateSelectInput(session, "analysis", selected = p$analysis)
    if (!is.null(p$weight) && (!nzchar(p$weight) || p$weight %in% vars)) updateSelectInput(session, "weight", selected = p$weight)
    # 報告裡的表格（舊專案檔沒有）；套用到目前的資料時重新計算
    rv$rep_items <- p$rep_items %||% list(); sync_report()
    rv$report_dirty <- !use_saved_data && length(rv$rep_items) > 0
    lost <- setdiff(unique(c(unlist(p$comps), names(p$rename), unlist(p$roles))), allv)
    msg <- sprintf("已開啟專案：%d 個合併變項、%d 個改名%s%s。", length(comps), length(rv$rename),
                   if (length(rv$clusters)) sprintf("、%d 個集群變項", length(rv$clusters)) else "",
                   if (length(rv$report)) sprintf("、報告中 %s", items_count(rv$report)) else "")
    if (length(lost)) msg <- paste0(msg, "目前資料裡找不到這些變項，相關設定已略過：", paste(utils::head(lost, 10), collapse = "、"))
    showNotification(msg, duration = if (length(lost)) 12 else 5, type = if (length(lost)) "warning" else "message")
  }
  # path：專案檔在硬碟上的位置（程式視窗開啟時）；上傳的暫存檔則為 NULL，之後儲存要另存新檔
  pending_proj <- NULL; pending_path <- NULL
  open_project <- function(file, path = NULL) {
    p <- tryCatch(readRDS(file), error = function(e) NULL)
    if (!is.list(p) || !identical(p$app, "量化分析工具")) {
      showNotification("這不是本工具的專案檔。", type = "error"); return()
    }
    if (is.null(rv$dat)) { apply_project(p, TRUE); proj_path(path); return() }
    pending_proj <<- p; pending_path <<- path
    showModal(modalDialog(title = "開啟專案", easyClose = TRUE,
      tags$p(sprintf("專案裡存有資料「%s」（%d 位受訪者）。目前已讀取「%s」。", p$fname, nrow(p$dat), rv$fname)),
      tags$p(class = "hint", "如果你已經在 SPSS 修正過資料，可以選「套用到目前的資料」，只沿用專案裡的設定。"),
      footer = tagList(modalButton("取消"),
        actionButton("proj_apply_cur", "套用到目前的資料"),
        actionButton("proj_use_saved", "使用專案裡的資料", class = "btn-primary"))))
  }
  observeEvent(input$open_proj, open_project(input$open_proj$datapath))
  observeEvent(input$proj_use_saved, { removeModal(); apply_project(pending_proj, TRUE); proj_path(pending_path) })
  # 套用到目前的資料＝新的專案，儲存時另存新檔，不覆蓋原本的專案檔
  observeEvent(input$proj_apply_cur, { removeModal(); apply_project(pending_proj, FALSE); proj_path(NULL) })

  # ---------------- 程式視窗：檔案選單、儲存、未存檔提醒 ----------------
  # 啟動程式（exe）的「檔案」選單、快速鍵與上方按鈕，經由網頁傳到 input$host_cmd；結果用 "host" 訊息傳回去
  to_host <- function(...) session$sendCustomMessage("host", list(...))
  proj_path <- reactiveVal(NULL)
  host_open <- function(path) {
    if (!length(path) || !file.exists(path)) return(showNotification(sprintf("找不到檔案：%s", path), type = "error"))
    if (tolower(tools::file_ext(path)) == "qproj") return(open_project(path, path))
    open_data(path, basename(path)); proj_path(NULL)
  }
  host_save <- function(path, close = FALSE) {
    if (is.null(rv$dat)) {
      showNotification("還沒有讀取資料，沒有東西可以儲存。", type = "warning")
      return(to_host(type = "save_failed"))
    }
    # 先寫到暫存檔，成功才取代原檔：儲存中途出錯不會弄壞原本的專案檔
    tmp <- paste0(path, ".儲存中")
    ok <- tryCatch({
      saveRDS(collect_project(), tmp)
      if (!file.copy(tmp, path, overwrite = TRUE)) stop("無法寫入，檔案可能正在被其他程式使用。")
      TRUE
    }, error = function(e) { showNotification(paste("儲存失敗：", conditionMessage(e)), type = "error", duration = 10); FALSE },
       finally = unlink(tmp))
    if (!ok) return(to_host(type = "save_failed"))
    proj_path(path); mark_clean(0)
    to_host(type = "saved", path = path, close = isTRUE(close))
    if (!isTRUE(close)) showNotification(sprintf("已儲存「%s」。", basename(path)), duration = 3)
  }
  observeEvent(input$host_cmd, {
    a <- input$host_cmd
    switch(a$cmd %||% "",
      open = host_open(a$path),
      save = host_save(a$path, isTRUE(a$close)),
      # 開新專案：重新載入畫面，不詢問是否恢復
      new = { STANDALONE$skip_restore <- TRUE; session$reload() },
      NULL)
  })

  # 未存檔的變更：目前的專案內容（不含資料本身）和上次儲存／開啟時不同
  base <- reactiveValues(sig = NULL, due = NULL)
  mark_clean <- function(delay = 1.2) base$due <- Sys.time() + delay
  proj_sig <- reactive({
    req(rv$dat)
    p <- collect_project(); p$saved <- NULL; p$dat <- NULL; p$meta <- NULL
    p
  })
  observe({
    d <- base$due
    if (is.null(d)) return()
    if (Sys.time() < d) { invalidateLater(300); return() }
    base$sig <- tryCatch(isolate(proj_sig()), error = function(e) NULL)
    base$due <- NULL
  })
  is_dirty <- reactive({
    if (is.null(rv$dat) || !is.null(base$due)) return(FALSE)
    !identical(tryCatch(proj_sig(), error = function(e) NULL), base$sig)
  })
  observe({
    pp <- proj_path()
    to_host(type = "state", dirty = is_dirty(), hasdata = !is.null(rv$dat),
            name = if (!is.null(pp)) basename(pp) else (rv$fname %||% ""), path = pp %||% "",
            suggest = paste0(tools::file_path_sans_ext(rv$fname %||% "分析"), "_專案.qproj"))
  })

  # ---------------- 連線中斷後恢復 ----------------
  # 連線結束（包含程式出錯中斷）時，把目前的工作暫存在 R 的記憶體；重新載入後詢問是否恢復
  session$onSessionEnded(function() {
    # 「開新專案」是使用者自己要清空，不暫存
    if (isTRUE(STANDALONE$skip_restore)) { STANDALONE$skip_restore <- FALSE; STANDALONE$last <- NULL; return() }
    p <- tryCatch(isolate(if (!is.null(rv$dat)) collect_project()), error = function(e) {
      message("[暫存工作失敗] ", conditionMessage(e)); NULL })
    if (!is.null(p)) { STANDALONE$last <- p; STANDALONE$last_time <- Sys.time(); STANDALONE$last_path <- isolate(proj_path()) }
  })
  if (!is.null(STANDALONE$last)) {
    showModal(modalDialog(title = "恢復剛才的工作？", easyClose = FALSE,
      tags$p(sprintf("剛才分析引擎中斷了（%s）。要恢復當時的資料與設定嗎？", format(STANDALONE$last_time, "%H:%M"))),
      tags$p(class = "hint", sprintf("資料：%s；合併變項 %d 個。", STANDALONE$last$fname %||% "", length(STANDALONE$last$boxes %||% STANDALONE$last$comps))),
      footer = tagList(actionButton("restore_no", "不用，重新開始"),
                       actionButton("restore_yes", "恢復", class = "btn-primary"))))
  }
  observeEvent(input$restore_yes, {
    removeModal(); p <- STANDALONE$last; STANDALONE$last <- NULL
    if (!is.null(p)) {
      apply_project(p, TRUE); proj_path(STANDALONE$last_path)
      # 恢復的工作還沒存檔：關閉時要提醒
      base$due <- NULL; base$sig <- list(restored = TRUE)
    }
  })
  observeEvent(input$restore_no, { removeModal(); STANDALONE$last <- NULL })

  # 資料＋合併變項
  dat_comp <- reactive({
    req(rv$dat)
    d <- rv$dat
    # 與 SPSS 的 MEAN() 相同：用有作答的題目平均，全部遺漏才算遺漏
    for (cn in names(rv$comps)) {
      # 只用目前資料裡有的題目（改名、刪除變項的瞬間，合併變項的題目清單可能還沒更新）
      its <- intersect(rv$comps[[cn]], names(d)); if (!length(its)) next
      mm <- rowMeans(as.matrix(d[, its, drop = FALSE]), na.rm = TRUE)
      mm[is.nan(mm)] <- NA
      d[[cn]] <- mm
    }
    d
  })
  # 存成變項的集群：用目前（清理後）的資料重新分群
  clus_res <- reactive({
    d <- dat_comp()
    lapply(rv$clusters, function(def) tryCatch(clus_assign(d, def)[c("x", "sizes")], error = function(e) list(error = conditionMessage(e))))
  })
  # 資料＋合併變項＋集群變項
  dat_full <- reactive({
    d <- dat_comp()
    cr <- clus_res()
    for (nm in names(cr)) if (is.null(cr[[nm]]$error) && !nm %in% names(d)) d[[nm]] <- cr[[nm]]$x
    d
  })
  # 清理步驟改變（或套用到別的資料）後，分群結果和存檔時不同就提醒
  observe({
    cr <- clus_res(); old <- isolate(rv$clus_sizes); new <- old
    for (nm in names(cr)) {
      s <- cr[[nm]]$sizes; if (is.null(s)) next
      o <- old[[nm]]
      if (!is.null(o) && !identical(as.integer(o), as.integer(s)))
        showNotification(if (identical(rv$clusters[[nm]]$kind, "psm"))
          sprintf("資料變動後，配對樣本變項「%s」已重新配對，兩組人數由 %s 變為 %s。", nm, paste(o, collapse = "／"), paste(s, collapse = "／"))
          else sprintf("資料變動後，集群變項「%s」已重新分群，各群人數由 %s 變為 %s。分群結果改變了，請重新檢查各群的特徵與名稱是否仍然合適。",
                                 nm, paste(o, collapse = "／"), paste(s, collapse = "／")), type = "warning", duration = 15)
      new[[nm]] <- as.integer(s)
    }
    if (!identical(new, old)) rv$clus_sizes <- new
  })
  meta_full <- reactive({
    m <- rv$meta
    for (cn in names(rv$comps)) m$label[[cn]] <- cn
    for (def in rv$clusters) {
      m$label[[def$name]] <- def$name
      m$vlab[[def$name]] <- stats::setNames(as.numeric(seq_len(def$k)), clus_def_labels(def))
    }
    for (v in names(rv$rename)) m$label[[v]] <- rv$rename[[v]]
    for (v in names(rv$relevel)) m$vlab[[v]] <- rv$relevel[[v]]
    # 反向計分的題目：改過名稱也保留「（反向）」
    for (v in rv$clean$reversed) if (!is.null(m$label[[v]]) && !endsWith(m$label[[v]], "（反向）")) m$label[[v]] <- paste0(m$label[[v]], "（反向）")
    m
  })
  all_vars <- reactive(names(dat_full()))
  wvec <- reactive(if (!is.null(rv$dat) && nzchar(input$weight %||% "") && input$weight %in% names(rv$dat)) rv$dat[[input$weight]] else NULL)

  # ---------------- 目前的變項角色 ----------------
  # 格子的編號帶有版本號：讀入新資料或開啟專案時換新格子，才不會留下舊的內容
  rid <- function(an, id) paste0("role_", an, "_", id, "_", rv$ver)
  # 迴歸目前有幾組自變項（reactiveVal：數字真的改變才重畫格子）
  reg_n <- reactiveVal(1L)
  observe(reg_n(max(1L, min(REG_STEP_MAX, as.integer(rv$aopts$reg_steps %||% 1)))), priority = 50)
  role_defs <- function(an, n = reg_n()) Filter(function(r) is.null(r$step) || r$step <= n, ROLES[[an]])
  roles_cur <- reactive({
    an <- input$analysis; defs <- if (an %in% REG_AN) role_defs(an) else ROLES[[an]]
    out <- lapply(defs, function(r) {
      v <- unique(input[[rid(an, r$id)]] %||% rv$role_init[[paste0(an, "_", r$id)]] %||% character())
      v <- v[v %in% all_vars()]
      if (isTRUE(r$single)) utils::head(v, 1) else v
    })
    names(out) <- vapply(defs, `[[`, "", "id")
    # iv 是各階自變項的總和，iv_steps 保留每一階放了哪些（同一個變項只算最早出現的那一階）
    if (an %in% REG_AN) {
      k <- grep("^iv[0-9]*$", names(out)); st <- unname(out[k]); seen <- character()
      for (i in seq_along(st)) { st[[i]] <- setdiff(st[[i]], seen); seen <- c(seen, st[[i]]) }
      out <- out[!grepl("^iv[0-9]+$", names(out))]; out$iv <- seen; out$iv_steps <- st
    }
    out
  })

  # ---------------- 資料清理提醒 ----------------
  base_checks <- reactive({
    req(rv$dat)
    check_data(dat_full(), meta_full(), rv$comps, skip = input$weight)
  })
  live_checks <- reactive({
    req(rv$dat)
    r <- roles_cur(); an <- input$analysis
    cat_vars <- switch(an,
      ttest = r$groups, anova = r$group, chisq = c(r$rows, r$col), bg = r$vars,
      anova2 = c(r$a, r$b), ancova = r$groups, rmanova = r$group,
      lm = , logit = , ologit = , mlogit = Filter(function(v) !identical(cur_type(v), "cont"), c(r$ctrl, r$iv, if (an %in% c("logit", "mlogit")) r$dv)),
      med = , mod = Filter(function(v) !identical(cur_type(v), "cont"), c(r$ctrl, r$mod)),
      cfa = , sem = c(r$group, if (an == "sem") Filter(function(v) !(v %in% names(rv$comps)) && !identical(cur_type(v), "cont"), r$iv)),
      pls = Filter(function(v) !(v %in% names(rv$comps)) && !identical(cur_type(v), "cont"), r$iv),
      gsem = Filter(function(v) !(v %in% names(rv$comps)) && (!identical(cur_type(v), "cont") || v %in% r$dv && !identical(cur_mlevel(v), "cont")), c(r$dv, r$iv)),
      hlm = , hlogit = Filter(function(v) !identical(cur_type(v), "cont"), c(r$l1, r$l2)),
      psm = , did = r$treat,
      character())
    used <- unique(unlist(r))
    rbind(check_small_groups(dat_full(), cat_vars, meta_full()),
          check_sample_loss(dat_full(), used, wvec()))
  })
  all_checks <- reactive(rbind(base_checks(), live_checks()))

  output$checks_box <- renderUI({
    if (is.null(rv$dat)) return(div(class = "welcome",
      "先按「開啟」（或 Ctrl+O）選擇 .sav、.csv 或 Excel（.xls、.xlsx）資料檔，或之前存的專案檔（.qproj）。"))
    ck <- all_checks()
    info <- sprintf("%s：%d 位受訪者、%d 個變項", rv$fname, nrow(rv$dat), ncol(rv$dat))
    if (!nrow(ck)) return(div(class = "checks ok", icon("circle-check"), info, "　沒有發現需要清理的地方。"))
    tags$details(class = "checks",
      tags$summary(icon("triangle-exclamation"), "資料清理提醒", span(class = "pill", nrow(ck)), span(class = "checks-info", info),
                   span(class = "checks-more", "展開／收合")),
      tags$ul(lapply(seq_len(nrow(ck)), function(i)
        tags$li(tags$b(title = var_display(ck$var[i], meta_full()), var_display(ck$var[i], meta_full(), n = 16)), "：", ck$msg[i]))),
      div(class = "hint", "這裡只會提醒，不會改動你的資料。"))
  })

  # ---------------- 左欄：全部題目 ----------------
  vt_tag <- function(v) {
    if (v %in% names(rv$comps)) return(span(class = "vt vt-m", title = "合併變項（連續）", "合"))
    if (v %in% names(rv$clusters)) return(span(class = "vt vt-k", title = "集群變項（類別）：在「集群分析」的設定裡可以改名或刪除", "類"))
    ml <- cur_mlevel(v)
    span(class = paste0("vt vt-click vt-", c(cont = "c", ord = "o", cat = "k")[[ml]]), `data-v` = v,
         title = paste0(MLEVEL_LAB[[ml]], "：點一下可換尺度"), substr(MLEVEL_LAB[[ml]], 1, 1))
  }
  # 尺度（連續／順序／類別）：使用者設定優先，否則依資料判斷
  cur_mlevel <- function(v) {
    if (v %in% names(rv$clusters)) return("cat")
    m <- rv$mlevel[[v]]
    if (!is.null(m)) return(m)
    default_mlevel(dat_full()[[v]], v, meta_full(), rv$comps)
  }
  set_mlevel <- function(v, ml) {
    if (!ml %in% names(MLEVEL_LAB) || v %in% names(rv$comps) || !v %in% names(rv$dat)) return()
    if (identical(isolate(cur_mlevel(v)), ml)) return()
    rv$mlevel[[v]] <- ml
    # 迴歸類分析的處理方式跟著尺度：類別 → 虛擬變項（沿用原本的參照組），連續／順序 → 當作連續
    old <- isolate(rv$vtype[[v]])
    new <- if (ml == "cat") { if (!is.null(old) && !identical(old, "cont")) old else var_levels(rv$dat[[v]], v, isolate(meta_full()))$value[1] } else "cont"
    rv$vtype[[v]] <- new
    if (v %in% isolate(type_vars())) updateSelectInput(session, code_id("vt_", v), selected = new)
  }
  observeEvent(input$set_mlevel, { x <- input$set_mlevel; set_mlevel(x$v, x$ml) })
  item_label <- function(v, flagged = character()) {
    tagList(vt_tag(v), span(title = var_display(v, meta_full()), var_display(v, meta_full(), n = 22)),
            if (v %in% flagged) span(class = "tag-warn", title = "有資料清理提醒", "!"))
  }
  output$var_list <- renderUI({
    req(rv$dat)
    # 合併變項排在最上面（越新建立的越前面），其次是原始題目
    cn <- c(rev(names(rv$comps)), intersect(rev(names(rv$clusters)), all_vars()))
    vars <- c(cn, setdiff(all_vars(), cn))
    q <- trimws(input$search %||% "")
    if (nzchar(q)) vars <- vars[grepl(q, vars, fixed = TRUE) | grepl(q, vapply(vars, var_label, "", meta = meta_full()), fixed = TRUE)]
    flagged <- unique(base_checks()$var)
    labels <- stats::setNames(lapply(vars, item_label, flagged = flagged), vars)
    rank_list(text = NULL, labels = labels, input_id = paste0("src_", rv$ver), class = "default-sortable src-list",
              options = sortable_options(group = list(name = "vars", pull = "clone", put = TRUE), sort = FALSE,
                                         onAdd = htmlwidgets::JS("function(evt){ evt.item.remove(); }")))
  })

  # ---------------- 修改表格中的名稱 ----------------
  rn <- reactiveValues(v = NULL, lv = NULL)
  observeEvent(input$rename_req, {
    v <- input$rename_req
    if (v %in% names(rv$clusters)) return(clus_edit_modal(v))
    en_lab <- rv$en$label[[v]] %||% ""
    # 合併變項：只能設定英文名稱（中文名稱在中欄盒子上方修改）
    if (v %in% names(rv$comps)) {
      rn$v <- v; rn$lv <- NULL; rn$comp <- TRUE
      return(showModal(modalDialog(title = paste("合併變項：", v), easyClose = TRUE,
        textInput("rn_en", "英文名稱（英文表格用）", value = en_lab, width = "100%"),
        div(class = "hint", "中文名稱請在中欄合併變項盒子上方修改。英文表格沒有英文名稱時會沿用中文名稱。"),
        footer = tagList(modalButton("取消"), actionButton("rn_save", "儲存", class = "btn-primary")))))
    }
    req(v %in% names(rv$dat))
    x <- rv$dat[[v]]
    lv <- if (is.numeric(x) && length(unique(stats::na.omit(x))) <= 12) var_levels(x, v, meta_full()) else NULL
    rn$v <- v; rn$lv <- lv; rn$comp <- FALSE
    orig <- rv$meta$label[[v]] %||% v
    env <- rv$en$vlab[[v]]
    showModal(modalDialog(
      title = paste("修改名稱：", v), easyClose = TRUE,
      textInput("rn_name", "變項名稱（代號，例如 edu、b1）", value = v, width = "100%"),
      div(class = "hint", "原本的標籤：", orig),
      textInput("rn_label", "表格中顯示的名稱", value = var_label(v, meta_full()), width = "100%"),
      textInput("rn_en", "英文名稱（英文表格用，選填；沒填時用變項代號）", value = en_lab, width = "100%"),
      radioButtons("rn_mlevel", "尺度", stats::setNames(names(MLEVEL_LAB), MLEVEL_LAB), selected = cur_mlevel(v), inline = TRUE),
      if (!is.null(lv)) tagList(
        div(class = "sub-title", "各數值的標籤（例如參照組、組別名稱）；右欄為英文（選填）"),
        lapply(seq_len(nrow(lv)), function(i) {
          ev <- if (length(env)) names(env)[match(as.numeric(lv$value[i]), as.numeric(env))] else NA
          div(class = "lv-row lv-row2", span(class = "lv-val", lv$value[i]),
              textInput(paste0("rn_lv_", i), NULL, value = lv$label[i], width = "100%"),
              textInput(paste0("rn_lve_", i), NULL, value = if (is.na(ev %||% NA)) "" else ev, placeholder = "English", width = "100%"))
        })),
      footer = tagList(actionButton("rn_reset", "恢復原本名稱", class = "btn-link"),
                       modalButton("取消"), actionButton("rn_save", "儲存", class = "btn-primary"))))
  })
  observeEvent(input$rn_save, {
    v <- rn$v; req(v)
    en_new <- trimws(input$rn_en %||% "")
    if (nzchar(en_new)) rv$en$label[[v]] <- en_new else rv$en$label[[v]] <- NULL
    if (isTRUE(rn$comp)) return(removeModal())
    if (!is.null(rn$lv)) {
      ens <- vapply(seq_len(nrow(rn$lv)), function(i) trimws(input[[paste0("rn_lve_", i)]] %||% ""), "")
      rv$en$vlab[[v]] <- if (any(nzchar(ens))) stats::setNames(as.numeric(rn$lv$value[nzchar(ens)]), ens[nzchar(ens)]) else NULL
    }
    lab_new <- trimws(input$rn_label %||% "")
    if (nzchar(lab_new)) rv$rename[[v]] <- lab_new
    if (!is.null(input$rn_mlevel)) set_mlevel(v, input$rn_mlevel)
    if (!is.null(rn$lv)) {
      labs <- vapply(seq_len(nrow(rn$lv)), function(i) { s <- trimws(input[[paste0("rn_lv_", i)]] %||% ""); if (nzchar(s)) s else rn$lv$label[i] }, "")
      if (!identical(labs, rn$lv$label)) rv$relevel[[v]] <- stats::setNames(as.numeric(rn$lv$value), labs)
    }
    nm_new <- trimws(input$rn_name %||% "")
    if (nzchar(nm_new) && !identical(nm_new, v)) { if (!rename_var(v, nm_new)) return() }
    removeModal()
  })

  # ---------------- 變項重新命名（改變項代號） ----------------
  # 所有用到這個變項的地方一起改：原始資料欄名、清理步驟、順序與刪除、合併變項、改名與標籤、尺度、
  # 參照組、變項角色、並排模型、報告裡存的分析設定
  rename_check <- function(old, new) {
    if (!nzchar(new)) return("請輸入變項名稱。")
    if (identical(new, old)) return(NULL)
    taken <- unique(c(names(rv$raw_dat), names(rv$dat), unlist(lapply(rv$steps, function(s) c(s$new, s$news))),
                      names(rv$comps), vapply(rv$boxes, function(b) trimws(b$name %||% ""), ""), names(rv$clusters)))
    if (new %in% taken) return(sprintf("「%s」已經被使用了，請換一個名稱。", new))
    NULL
  }
  rename_var <- function(old, new) {
    new <- trimws(new)
    err <- rename_check(old, new)
    if (!is.null(err)) { showNotification(err, type = "warning"); return(FALSE) }
    if (identical(new, old)) return(TRUE)
    # 先把所有新的內容算好，全部成功才一次寫回（出錯時什麼都不改，也不會讓連線中斷）
    res <- tryCatch({
      sw <- function(s) { s[!is.na(s) & s == old] <- new; s }
      swap <- function(x) if (is.null(x)) x else if (is.character(x)) sw(x)
                          else if (is.list(x)) rapply(x, sw, classes = "character", how = "replace") else x
      renm <- function(l) { if (length(l) && old %in% names(l)) names(l)[names(l) == old] <- new; l }
      d <- rv$raw_dat; if (old %in% names(d)) names(d)[names(d) == old] <- new
      m <- rv$raw_meta; m$label <- renm(m$label); m$vlab <- renm(m$vlab)
      seq0 <- rv$box_seq
      bx <- lapply(seq_along(rv$boxes), function(i) { b <- rv$boxes[[i]]; b$id <- seq0 + i; b$items <- swap(b$items); b })
      reps <- lapply(rv$rep_items, function(it) {
        s <- it$state; s$r <- swap(s$r); s$models <- swap(s$models); s$spec <- swap(s$spec)
        s$comps <- swap(s$comps); s$vtype <- renm(s$vtype); s$gpairs <- renm(s$gpairs); s$weight <- swap(s$weight)
        s$clusters <- lapply(s$clusters, function(cl) { cl$vars <- swap(cl$vars); cl })
        it$state <- s; it })
      clus <- lapply(rv$clusters, function(cl) { cl$vars <- swap(cl$vars); cl })
      list(d = d, m = m, steps = swap(rv$steps), order = swap(rv$var_order), dropped = swap(rv$dropped),
           boxes = bx, box_seq = seq0 + length(bx), rename = renm(rv$rename), relevel = renm(rv$relevel),
           vtype = renm(rv$vtype), mlevel = renm(rv$mlevel), gpairs = renm(rv$gpairs),
           roles = swap(current_roles()), models = swap(rv$models), reps = reps, clus = clus)
    }, error = function(e) e)
    if (inherits(res, "error")) {
      message("[改名失敗] ", conditionMessage(res))
      showNotification(paste("改名時發生問題，沒有做任何更動：", conditionMessage(res)), type = "error", duration = 8)
      return(FALSE)
    }
    rv$raw_dat <- res$d; rv$raw_meta <- res$m; rv$steps <- res$steps
    rv$var_order <- res$order; rv$dropped <- res$dropped
    # 合併變項盒子換新編號，避免拖拉清單殘留舊名稱
    rv$boxes <- res$boxes; rv$box_seq <- res$box_seq; rv$box_struct <- rv$box_struct + 1
    rv$rename <- res$rename; rv$relevel <- res$relevel
    rv$vtype <- res$vtype; rv$mlevel <- res$mlevel; rv$gpairs <- res$gpairs
    for (k in c("label", "vlab")) { l <- rv$en[[k]]; if (old %in% names(l)) { names(l)[names(l) == old] <- new; rv$en[[k]] <- l } }
    rv$role_init <- res$roles; rv$models <- res$models; rv$rep_items <- res$reps; rv$clusters <- res$clus
    for (k in c("gsem_fam", "gsem_base")) { l <- rv$aopts[[k]]; if (old %in% names(l)) { names(l)[names(l) == old] <- new; rv$aopts[[k]] <- l } }
    # 加權變項的選單
    w <- input$weight
    nums <- names(rv$raw_dat)[vapply(rv$raw_dat, is.numeric, logical(1))]
    updateSelectInput(session, "weight", choices = c("不加權" = "", stats::setNames(nums, vapply(nums, var_display, "", meta = rv$raw_meta, n = 12))),
                      selected = if (identical(w, old)) new else w)
    rv$ver <- rv$ver + 1
    rebuild()
    showNotification(sprintf("已把變項「%s」改名為「%s」。", old, new), duration = 4)
    TRUE
  }
  observeEvent(input$rn_reset, {
    v <- rn$v; req(v)
    rv$rename[[v]] <- NULL; rv$relevel[[v]] <- NULL
    removeModal()
  })

  # ---------------- 中欄：合併變項（可自由拖拉的盒子，類似 JASP 的 CFA） ----------------
  # rv$boxes：每個盒子 list(id, name, items)，包含尚未完成的；rv$comps：其中可分析的（名稱 = 題目）
  output$comp_boxes <- renderUI({
    req(rv$dat); rv$box_struct
    bx <- isolate(rv$boxes)
    if (!length(bx)) return(div(class = "hint", "按下方「新增合併變項」開始。完成的合併變項會出現在左邊清單，也會自動算出信度與效度。"))
    lapply(bx, function(b) {
      id <- b$id
      labels <- stats::setNames(lapply(b$items, function(v) isolate(item_label(v))), b$items)
      div(class = "comp-card", `data-box` = id,
        div(class = "comp-head",
          # 拖這個標籤，就能把整個構面直接放進右邊的變項角色
          div(class = "comp-grab", title = "拖到右邊的「變項角色」",
            rank_list(text = NULL, input_id = paste0("cgrab_", id), class = "default-sortable cgrab-list",
                      labels = stats::setNames(list(tagList(icon("grip-vertical"), span(class = "vt vt-m", "合"), span(class = "cg-name", b$name))), if (nzchar(b$name)) b$name else "·"),
                      options = sortable_options(group = list(name = "vars", pull = "clone", put = FALSE), sort = FALSE))),
          tags$input(type = "text", class = "comp-name", value = b$name, placeholder = "請輸入名稱", `data-box` = id,
                     title = "點一下即可改名"),
          tags$a(href = "#", class = "del", title = "刪除這個合併變項",
                 onclick = sprintf("Shiny.setInputValue('del_box', %d, {priority:'event'}); return false;", as.integer(id)), "×")),
        div(class = "comp-box",
          rank_list(text = NULL, labels = labels, input_id = paste0("cbox_", id), class = "default-sortable cbox-list",
                    options = sortable_options(group = list(name = "vars", pull = TRUE, put = TRUE),
                                               onAdd = htmlwidgets::JS("function(evt){ compOnAdd(evt); }")))),
        div(class = "comp-stat", id = paste0("cstat_", id)))
    })
  })
  # 盒子內容（拖進拖出、盒子之間搬移）→ rv$boxes
  observe({
    bx <- rv$boxes; changed <- FALSE
    for (i in seq_along(bx)) {
      v <- input[[paste0("cbox_", bx[[i]]$id)]]
      if (is.null(v)) next
      v <- unique(as.character(unlist(v)))
      if (!identical(v, as.character(bx[[i]]$items))) { bx[[i]]$items <- v; changed <- TRUE }
    }
    if (changed) rv$boxes <- bx
  })
  # 盒子 → 可分析的合併變項，並更新每個盒子底下的題數、α 或提醒
  observe({
    req(rv$dat)
    ev <- boxes_eval(rv$boxes, rv$dat)
    if (!identical(ev$comps, isolate(rv$comps))) rv$comps <- ev$comps
    session$sendCustomMessage("comp_status", unname(lapply(names(ev$status), function(id) {
      s <- ev$status[[id]]
      html <- if (s$ok) span(class = if (isTRUE(s$alpha >= .7)) "alpha good" else "alpha low",
                             sprintf("%d 題・α = %s", s$n, fmt(s$alpha, 3, FALSE)))
              else span(class = "comp-warn", icon("circle-exclamation"), s$msg, "（暫不納入分析）")
      list(id = id, ok = s$ok, html = as.character(html))
    })))
  })
  observeEvent(input$comp_new, {
    req(rv$dat)
    used <- c(vapply(rv$boxes, function(b) trimws(b$name %||% ""), ""), names(rv$dat))
    k <- 1; while (paste0("構面", k) %in% used) k <- k + 1
    rv$box_seq <- rv$box_seq + 1
    rv$boxes[[length(rv$boxes) + 1]] <- list(id = rv$box_seq, name = paste0("構面", k), items = character())
    rv$box_struct <- rv$box_struct + 1
  })
  observeEvent(input$del_box, {
    id <- input$del_box
    rv$boxes <- Filter(function(b) b$id != id, rv$boxes)
    rv$box_struct <- rv$box_struct + 1
  })
  # 改名：已在使用的合併變項改名時，變項角色與模型裡的名稱也一起改
  observeEvent(input$box_name, {
    x <- input$box_name; id <- as.integer(x$id); nm <- trimws(x$name %||% "")
    i <- which(vapply(rv$boxes, function(b) as.integer(b$id), 0L) == id)
    req(length(i) == 1)
    old <- trimws(rv$boxes[[i]]$name %||% "")
    if (identical(old, nm)) return()
    was_ok <- isTRUE(boxes_eval(rv$boxes, rv$dat)$status[[as.character(id)]]$ok)
    rv$boxes[[i]]$name <- nm
    if (was_ok && nzchar(nm) && !nm %in% names(rv$dat)) {
      swap <- function(x) rapply(x, function(s) { s[s == old] <- nm; s }, classes = "character", how = "replace")
      rv$role_init <- swap(current_roles())
      rv$models <- swap(rv$models)
      rv$clusters <- lapply(rv$clusters, function(cl) { cl$vars <- swap(cl$vars); cl })
      for (k in c("pls_modes", "gsem_fam", "gsem_base")) { l <- rv$aopts[[k]]; if (old %in% names(l)) { names(l)[names(l) == old] <- nm; rv$aopts[[k]] <- l } }
      l <- rv$en$label; if (old %in% names(l)) { names(l)[names(l) == old] <- nm; rv$en$label <- l }
      rv$ver <- rv$ver + 1
    }
  })

  # ---------------- 右欄：變項角色 ----------------
  output$an_help <- renderUI(help_ui(input$analysis %||% ""))
  output$roles <- renderUI({
    req(rv$dat)
    an <- input$analysis; rv$ver; rv$mlevel   # 換尺度時更新格子裡的標籤
    if (an == "scale") return(div(class = "hint box", "鑑別度與信效度分析會用中間建立的所有合併變項，自動產生題項描述統計，以及鑑別度與信效度表格。效度分析的萃取方法、因素個數、轉軸方法可在右邊「表格選項」設定。"))
    defs <- if (an %in% REG_AN) role_defs(an) else ROLES[[an]]
    boxes <- lapply(defs, function(r) {
      id <- rid(an, r$id)
      cur <- isolate(input[[id]] %||% rv$role_init[[paste0(an, "_", r$id)]]) %||% character()
      cur <- cur[cur %in% isolate(all_vars())]
      labels <- stats::setNames(lapply(cur, function(v) isolate(item_label(v))), cur)
      put <- if (isTRUE(r$single)) htmlwidgets::JS("function(to){ return to.el.children.length < 1; }") else TRUE
      div(class = "role-box",
          rank_list(text = r$title, labels = labels, input_id = id,
                    options = sortable_options(group = list(name = "vars", pull = TRUE, put = put))))
    })
    if (!an %in% REG_AN) return(boxes)
    n <- reg_n(); at <- length(defs) - 1   # 最後一格是叢集變項，按鈕放在自變項的下面
    tagList(boxes[seq_len(at)],
      div(class = "step-btns",
        if (n < REG_STEP_MAX) actionButton("step_add", "加一階", icon = icon("plus"), class = "btn-sm", title = "再加一組自變項，表格會多一個模型"),
        if (n > 1) actionButton("step_del", "拿掉最後一階", class = "btn-sm btn-link")),
      boxes[length(defs)])
  })
  observeEvent(input$step_add, { rv$aopts$reg_steps <- min(REG_STEP_MAX, reg_n() + 1L) })
  observeEvent(input$step_del, {
    n <- reg_n(); if (n < 2) return()
    ri <- current_roles(); ri[paste0(REG_AN, "_iv", n)] <- NULL
    rv$role_init <- ri; rv$aopts$reg_steps <- n - 1L; rv$ver <- rv$ver + 1
  })

  cur_type <- function(v) {
    t <- rv$vtype[[v]]
    if (!is.null(t)) return(t)
    if (identical(cur_mlevel(v), "cat")) var_levels(dat_full()[[v]], v, meta_full())$value[1] else "cont"
  }

  type_vars <- reactive({
    an <- input$analysis; r <- roles_cur()
    if (!an %in% c(REG_LIKE, "trend", PAN_NEW)) return(character())
    # 寬格式：同一個變項的各波只看第一波
    kw <- rv$aopts$pan_k %||% 0; w1 <- function(v) if (kw >= 2 && length(v)) v[seq(1, length(v), by = kw)] else v
    vs <- switch(an,
      trend = unique(c(r$dvs, r$bg, r$iv, r$ctrl)),
      pandesc = unique(c(w1(r$vars), r$base)), plogit = unique(c(if (kw < 2) c(r$dv, r$iv))), clpm = r$ctrl, growth = r$covs, dpanel = unique(c(w1(r$iv), w1(r$endo))),
      lm = , logit = , ologit = , mlogit = unique(c(if (an == "logit") r$dv, r$ctrl, r$iv)),
      med = unique(c(r$mod, r$ctrl)),
      mod = unique(c(r$mod, r$ctrl)),
      sem = , pls = unique(c(r$iv, unlist(lapply(rv$models$sem, `[[`, "iv")))),
      gsem = unique(c(r$iv, unlist(lapply(rv$models$gsem, `[[`, "iv")))),
      hlm = unique(c(r$l1, r$l2)),
      hlogit = unique(c(r$dv, r$l1, r$l2)),
      psm = r$covs, did = r$ctrl, panel = if ((rv$aopts$pan_k %||% 0) >= 2) character() else r$iv)
    d <- dat_full()
    vs[vapply(vs, function(v) !(v %in% names(rv$comps)) && length(unique(stats::na.omit(d[[v]]))) <= 15, logical(1))]
  })
  pair_vars <- reactive({
    if (input$analysis != "ttest") return(character())
    g <- roles_cur()$groups
    d <- dat_full()
    g[vapply(g, function(v) nrow(var_levels(d[[v]], v, meta_full())) > 2, logical(1))]
  })

  output$type_selectors <- renderUI({
    tv <- type_vars(); pv <- pair_vars()
    if (!length(tv) && !length(pv)) return(NULL)
    d <- isolate(dat_full()); m <- isolate(meta_full())
    div(class = "type-box",
      if (length(tv)) tagList(div(class = "sub-title", "類別變項與參照組"),
        lapply(tv, function(v) {
          lv <- var_levels(d[[v]], v, m)
          ch <- c(stats::setNames("cont", "當作連續變項"), stats::setNames(lv$value, paste0("類別，參照組：", lv$label)))
          sel <- isolate(cur_type(v))
          selectInput(code_id("vt_", v), var_display(v, m, n = 18), ch, selected = sel, width = "100%")
        })),
      if (length(pv)) tagList(div(class = "sub-title", "要比較的兩組"),
        lapply(pv, function(v) {
          lv <- var_levels(d[[v]], v, m)
          ch <- stats::setNames(lv$value, lv$label)
          cur <- isolate(rv$gpairs[[v]]) %||% lv$value[1:2]
          fluidRow(class = "pair-row",
            column(12, div(class = "pair-name", var_display(v, m, n = 18))),
            column(6, selectInput(code_id("ga_", v), NULL, ch, cur[1])),
            column(6, selectInput(code_id("gb_", v), NULL, ch, cur[2])))
        })))
  })
  observe({
    for (v in type_vars()) { val <- input[[code_id("vt_", v)]]; if (!is.null(val)) isolate(rv$vtype[[v]] <- val) }
  })
  observe({
    for (v in pair_vars()) {
      a <- input[[code_id("ga_", v)]]; b <- input[[code_id("gb_", v)]]
      if (!is.null(a) && !is.null(b)) isolate(rv$gpairs[[v]] <- c(a, b))
    }
  })

  # ---------------- 第二階段的分析選項 ----------------
  # 量表效度（合併變項的因素分析）設定：放在「表格選項」，所有會產生量表表格的分析共用
  output$sv_opts <- renderUI({
    rv$ver; ao <- isolate(rv$aopts)
    div(class = "sv-opts",
      div(class = "sub-title", "量表效度（因素分析）"),
      div(class = "opts-grid",
        selectInput("ao_sv_extract", "萃取方法", stats::setNames(names(EXTRACT_LAB), EXTRACT_LAB), ao$sv_extract %||% "pc", width = "100%"),
        selectInput("ao_sv_nf_mode", "因素個數", c("每個構面一個因素（建議）" = "one", "平行分析" = "parallel",
                                                  "特徵值大於 1" = "eigen", "自訂個數" = "fixed"), ao$sv_nf_mode %||% "one", width = "100%"),
        conditionalPanel("input.ao_sv_nf_mode == 'fixed'",
          numericInput("ao_sv_nf", "每個構面的因素個數", ao$sv_nf %||% 2, min = 1, max = 10, width = "100%")),
        conditionalPanel("input.ao_sv_nf_mode != 'one'",
          selectInput("ao_sv_rotate", "轉軸方法（多個因素時）", list(
            "正交轉軸" = stats::setNames(names(ROTATE_ORTH), ROTATE_ORTH),
            "斜交轉軸" = stats::setNames(names(ROTATE_OBL), ROTATE_OBL),
            "其他" = c("不轉軸" = "none")), ao$sv_rotate %||% "varimax", width = "100%"))),
      div(class = "hint", "每個合併變項代表一個構面，一般「每個構面一個因素」、主成分分析法即可。想檢查構面是否其實包含多個因素，再改用平行分析或特徵值大於 1。"))
  })

  # ---------------- 遺漏值處理：完全排除、成對排除、多重插補 ----------------
  miss_of <- function(an, ao) if (isTRUE(ao$mi_on)) "mi" else if (an == "lm") ao$reg_missing %||% "listwise" else if (an == "cor") ao$cor_missing %||% "pairwise" else "listwise"
  miss_st <- reactiveVal(NULL)
  observe({ ao <- rv$aopts; an <- input$analysis %||% ""; miss_st(list(an = an, mode = miss_of(an, ao), m = ao$mi_m %||% 20)) }, priority = 40)
  output$miss_ui <- renderUI({
    st <- miss_st(); rv$ver; req(rv$dat, st)
    if (!st$an %in% MI_ANALYSES) return(NULL)
    lw <- c("完全排除法（任一變項有遺漏就不納入）" = "listwise"); pw <- c("成對排除法（每對變項各用有效樣本）" = "pairwise"); mi <- c("多重插補法（用 mice 補值再合併）" = "mi")
    ch <- switch(st$an, lm = c(lw, pw, mi), cor = c(pw, lw, mi), logit = , ologit = , med = , mod = c(lw, mi), c("不插補（只用有效樣本）" = "listwise", mi))
    no_pw <- st$an == "lm" && st$mode == "pairwise" && (nzchar(input$weight %||% "") || !identical(rv$se, "classic") || length(roles_cur()$cluster))
    div(class = "model-box",
      selectInput("miss_mode", "遺漏值處理", ch, st$mode, width = "100%"),
      if (no_pw) div(class = "hint box", "成對排除法不能和加權、穩健標準誤或叢集變項一起使用，目前仍以完全排除法估計。要保留加權，請改用多重插補法或完全排除法。"),
      if (st$mode == "mi") tagList(
        selectInput("miss_m", "插補次數", c("5 次（較快）" = 5, "10 次" = 10, "20 次（建議）" = 20, "50 次（遺漏很多時）" = 50), st$m, width = "100%"),
        actionButton("miss_set", "輔助變項與說明", class = "btn-sm btn-link"),
        div(class = "hint", "按右邊的「開始估計」後，會在完全資料的結果後面加上插補合併的結果。")))
  })
  observeEvent(input$miss_mode, ignoreInit = TRUE, {
    v <- input$miss_mode; an <- input$analysis; ao <- rv$aopts; ao$mi_on <- identical(v, "mi")
    if (an == "lm" && v %in% c("listwise", "pairwise")) ao$reg_missing <- v
    if (an == "cor" && v %in% c("listwise", "pairwise")) ao$cor_missing <- v
    if (!identical(ao, rv$aopts)) rv$aopts <- ao
  })
  observeEvent(input$miss_m, ignoreInit = TRUE, { v <- as.numeric(input$miss_m); if (!identical(v, as.numeric(rv$aopts$mi_m))) rv$aopts$mi_m <- v })
  observeEvent(input$miss_set, mi_modal())

  output$analysis_opts <- renderUI({
    an <- input$analysis; rv$ver
    ao <- isolate(rv$aopts)
    se_sel <- selectInput("se_type", "標準誤", c("一般標準誤" = "classic", "穩健標準誤 HC1（Stata robust）" = "HC1",
                                               "穩健標準誤 HC3（小樣本較保守）" = "HC3"), selected = isolate(rv$se), width = "100%")
    switch(an,
      efa = div(class = "model-box",
        selectInput("ao_extract", "萃取方法", stats::setNames(names(EXTRACT_LAB), EXTRACT_LAB), ao$extract, width = "100%"),
        selectInput("ao_rotate", "轉軸方法", list(
          "正交轉軸" = stats::setNames(names(ROTATE_ORTH), ROTATE_ORTH),
          "斜交轉軸" = stats::setNames(names(ROTATE_OBL), ROTATE_OBL),
          "其他" = c("不轉軸" = "none")), ao$rotate, width = "100%"),
        radioButtons("ao_nf_mode", "因素個數", c("平行分析（主成分）" = "parallel", "特徵值大於 1" = "eigen", "自訂個數" = "fixed"), ao$nf_mode),
        conditionalPanel("input.ao_nf_mode == 'fixed'", numericInput("ao_nf", NULL, ao$nf, min = 1, max = 20, width = "100px")),
        checkboxInput("ao_hide_small", "隱藏絕對值小於 .30 的負荷量", ao$hide_small)),
      med = div(class = "model-box",
        radioButtons("ao_med_struct", "中介結構（多個中介變項時）", c("平行中介（Model 4）" = "parallel",
          "序列中介（Model 6，依放入順序 M1 → M2 …）" = "serial"), ao$med_struct %||% "parallel"),
        checkboxGroupInput("ao_med_wpaths", "調節變項 W 影響的路徑（放入 W 時才有作用）", c("X → M（前半段）" = "a",
          "M → Y（後半段）" = "b", "X → Y（直接效果）" = "c"), ao$med_wpaths %||% "a"),
        div(class = "hint", textOutput("med_model_hint", inline = TRUE)),
        checkboxGroupInput("ao_med_methods", "要呈現的方法", c("迴歸係數表（Baron & Kenny／PROCESS 模型）" = "bk",
          "Bootstrap 間接效果（PROCESS）" = "boot", "因果中介分析（Imai et al., 2010；只適用平行中介且無 W）" = "causal"), ao$med_methods),
        conditionalPanel("input.ao_med_methods && input.ao_med_methods.indexOf('boot') > -1",
          selectInput("ao_boot", "Bootstrap 重抽次數", c("1,000 次（較快）" = 1000, "5,000 次（建議）" = 5000), ao$boot, width = "100%")),
        conditionalPanel("input.ao_med_methods && input.ao_med_methods.indexOf('causal') > -1",
          selectInput("ao_causal_sims", "因果中介模擬次數", c("1,000 次（建議）" = 1000, "5,000 次" = 5000), ao$causal_sims, width = "100%"),
          checkboxInput("ao_causal_int", "允許自變項 × 中介變項交互作用（同 PROCESS 4.2）", ao$causal_int),
          checkboxInput("ao_causal_sens", "敏感度分析（遺漏干擾因素的影響）", ao$causal_sens)),
        se_sel,
        div(class = "hint", "依變項與中介變項需為連續變項。Bootstrap 與因果中介分析第一次計算需要幾秒。")),
      cfa = , sem = div(class = "model-box",
        selectInput("ao_sem_est", "估計方法", c("穩健最大概似法 MLR（建議）" = "MLR", "最大概似法 ML（同 AMOS）" = "ML",
          "WLSMV（題目當順序類別）" = "WLSMV"), ao$sem_est %||% "MLR", width = "100%"),
        selectInput("ao_sem_missing", "遺漏值", c("完全資料（刪除有遺漏的受訪者）" = "listwise",
          "完整訊息最大概似法 FIML（WLSMV 不適用）" = "fiml"), ao$sem_missing %||% "listwise", width = "100%"),
        if (an == "sem") tagList(
          selectInput("ao_sem_ci", "間接效果信賴區間", c("蒙地卡羅法（快）" = "mc", "Bootstrap（較慢，未加權且單一群組時）" = "boot"),
                      ao$sem_ci %||% "mc", width = "100%"),
          conditionalPanel("input.ao_sem_ci == 'boot'",
            selectInput("ao_sem_boot", "Bootstrap 次數", c("1,000 次" = 1000, "2,000 次" = 2000, "5,000 次（很慢）" = 5000), ao$sem_boot %||% 1000, width = "100%"))),
        div(class = "hint", if (an == "cfa") "先在中間欄把題目建立成合併變項，再把合併變項拖進格子；每個合併變項是一個構面。放入分組變項會加做測量恆等性檢定。"
          else "合併變項會自動成為潛在變項，其他變項為觀察變項。每次設定一條迴歸式（依變項＋預測變項）後按「加入路徑」；有中介路徑時會自動計算間接效果。")),
      cmv = div(class = "model-box",
        checkboxGroupInput("ao_cmv_methods", "檢定方法（可複選）", c(
          "Harman 單因子檢定" = "harman",
          "CFA 模型比較（單因子 vs. 假設模型）" = "cfa",
          "未測潛在方法因子（ULMC）" = "ulmc",
          "記號變數法（Lindell & Whitney, 2001）" = "marker"), ao$cmv_methods %||% c("harman", "cfa", "ulmc", "marker")),
        selectInput("ao_sem_est", "CFA 估計方法", c("穩健最大概似法 MLR（建議）" = "MLR", "最大概似法 ML（同 AMOS）" = "ML"),
                    ao$sem_est %||% "MLR", width = "100%"),
        div(class = "hint", "把研究的合併變項拖進「研究變項」，合併變項會以其題目檢定。CFA 與方法因子需要至少兩個題數兩題以上的合併變項。",
            "記號變數要選理論上和研究變項都無關的變項（例如與主題無關的態度題）。",
            "其他分析也可以在「表格選項」勾選「自動加入 Harman 單因子檢定」。")),
      pls = div(class = "model-box",
        selectInput("ao_pls_boot", "Bootstrap 次數", c("1,000 次（快速檢視）" = 1000, "5,000 次（建議）" = 5000, "10,000 次（定稿用）" = 10000),
                    ao$pls_boot %||% 5000, width = "100%"),
        selectInput("ao_pls_missing", "遺漏值", c("完全資料（刪除有遺漏的受訪者，建議）" = "listwise",
          "平均數插補（同 SmartPLS 預設）" = "mean"), ao$pls_missing %||% "listwise", width = "100%"),
        checkboxInput("ao_pls_plsc", "一致性 PLS（PLSc，校正反映性構面的測量誤差；穩健性檢驗用）", isTRUE(ao$pls_plsc)),
        div(class = "sub-title", "預測力（Q²）"),
        checkboxInput("ao_pls_q2bf", "Blindfolding Q²（Stone–Geisser）", !isFALSE(ao$pls_q2bf)),
        checkboxInput("ao_pls_q2pred", "PLSpredict（Q²predict，Hair 等人新版建議）", !isFALSE(ao$pls_q2pred)),
        checkboxInput("ao_pls_cmv", "共同方法變異：完全共線性 VIF 檢定（Kock, 2015）", isTRUE(ao$pls_cmv)),
        uiOutput("pls_dyn"),
        div(class = "hint", "和 CB-SEM 共用同一份路徑設定。合併變項是構面，其他變項是單題構面。第一次計算 Bootstrap 需要十幾秒。")),
      gsem = div(class = "model-box",
        checkboxInput("ao_gsem_L", "加入共通潛在變數 L（處理未觀測因素造成的內生性）", !isFALSE(ao$gsem_L)),
        uiOutput("gsem_dyn"),
        div(class = "hint", "每條式子設定一個依變項與它的預測變項後按「加入式子」。合併變項以平均分數放入。",
            "只放進中介變項式子、不放進最終依變項式子的變項，會被當作工具變項（排除限制），有助於識別 L。",
            "加入 L 時以數值積分估計，模型大時需要幾十秒。")),
      hlm = , hlogit = div(class = "model-box",
        selectInput("ao_hlm_c1", "第一層連續變項", c("組平均中心化（建議）" = "group", "總平均中心化" = "grand", "不中心化" = "none"),
                    ao$hlm_c1 %||% "group", width = "100%"),
        conditionalPanel("input.ao_hlm_c1 == 'group'",
          checkboxInput("ao_hlm_gm", "把各組平均數加入第二層（脈絡效果）", isTRUE(ao$hlm_gm))),
        selectInput("ao_hlm_c2", "第二層連續變項", c("總平均中心化" = "grand", "不中心化" = "none"), ao$hlm_c2 %||% "grand", width = "100%"),
        uiOutput("hlm_dyn"),
        div(class = "hint", "依序估計零模型（ICC）→ 加入第一層 → 加入第二層 → 隨機斜率與跨層交互作用。")),
      anova2 = div(class = "model-box",
        div(class = "hint", "會產生細格平均數表與二因子變異數分析摘要表（型 III 平方和、ηp²）；交互作用顯著時自動加上單純主要效果分析與交互作用圖。")),
      ancova = div(class = "model-box",
        div(class = "hint", "前後測設計：依變項放後測、共變項放前測，會產生共變數分析結果表（含調整後平均數）與摘要表，並檢定組內迴歸係數同質性。",
            "多個依變項各有前測時，依同樣順序放入共變項即可配對。")),
      mlogit = div(class = "model-box",
        uiOutput("ml_base_ui"),
        div(class = "hint", "依變項為沒有高低順序的類別（例如投票對象、職業類別、參與方式）時使用；有順序的類別請用序位邏輯斯迴歸。",
            "表格中每一欄是「該類別相對於參照組」的比較，常用人數最多或最有意義的一類當參照組。"),
        se_sel),
      anova = div(class = "model-box",
        radioButtons("ao_aov_post", "事後比較方法（變異數同質時）", c("Scheffé 法（最保守，國內期刊常用）" = "scheffe",
          "Tukey HSD 法（兩兩比較檢定力較高）" = "tukey"), ao$aov_post %||% "scheffe"),
        checkboxInput("ao_aov_welch", "變異數不同質時（Levene 檢定 p < .05）改用 Welch F 與 Games–Howell 事後比較", ao$aov_welch %||% FALSE)),
      rmanova = div(class = "model-box",
        numericInput("ao_rm_k", "每個依變項的測量次數（0 = 放入的變項都是同一個依變項）", ao$rm_k %||% 0, min = 0, max = 20, step = 1, width = "100%"),
        div(class = "hint", "例如聽力、閱讀各有前後測：測量次數填 2，依序放入聽力前、聽力後、閱讀前、閱讀後。",
            "放入分組變項即為混合設計（組別 × 測量階段）；交互作用顯著時自動加上單純主要效果分析與交互作用圖。",
            "三次以上測量會檢定球形假設，違反時採 Greenhouse–Geisser 校正。")),
      chisq = div(class = "model-box",
        radioButtons("ao_chi_pct", "百分比", c("直欄百分比" = "col", "橫列百分比" = "row", "總百分比" = "total"), ao$chi_pct %||% "col", inline = TRUE),
        checkboxInput("ao_chi_resid", "事後比較：調整後標準化殘差", isTRUE(ao$chi_resid))),
      mod = div(class = "model-box", se_sel,
        checkboxInput("ao_jn", "Johnson–Neyman 顯著區間（連續調節變項）", !isFALSE(ao$jn)),
        div(class = "hint","自變項與調節變項會轉成 Z 分數再相乘（兩組的類別調節變項則用 0/1）。會產生階層迴歸與簡單斜率表。")),
      agree = div(class = "model-box",
        numericInput("ao_agr_k", "每個類目的編碼者人數（0 = 放入的變項都是同一個類目）", ao$agr_k %||% 0, min = 0, max = 20, step = 1, width = "100%"),
        selectInput("ao_agr_level", "類目的測量尺度（Krippendorff's α、加權 κ）", c("名目（類別，最常見）" = "nominal",
          "順序（例如 1～5 分的評分）" = "ordinal", "等距" = "interval"), ao$agr_level %||% "nominal", width = "100%"),
        div(class = "hint", "資料格式：每則新聞（分析單位）一列、每位編碼者一欄，同一個類目的編碼值要一致（例如 1 = 正面、2 = 中立、3 = 負面）。",
            "多個類目時，例如兩位編碼者、三個類目：人數填 2，依序放入類目一 A、類目一 B、類目二 A、類目二 B……",
            "兩位編碼者計算 Cohen's κ，三位以上計算 Fleiss' κ；Krippendorff's α 可容許部分單位只有部分編碼者編碼。")),
      psm = div(class = "model-box",
        selectInput("ao_psm_method", "配對方法", c("最近鄰配對（建議）" = "nearest", "核配對（Kernel）" = "kernel"), ao$psm_method %||% "nearest", width = "100%"),
        conditionalPanel("input.ao_psm_method == 'nearest'",
          selectInput("ao_psm_ratio", "每位實驗組配對幾位控制組", c("1 對 1" = 1, "1 對 2" = 2, "1 對 3" = 3, "1 對 5" = 5), ao$psm_ratio %||% 1, width = "100%"),
          selectInput("ao_psm_caliper", "Caliper（傾向分數 logit 的標準差倍數）", c("0.2（建議，Austin, 2011）" = .2, "0.1" = .1, "0.05" = .05, "不設" = 0),
                      ao$psm_caliper %||% .2, width = "100%"),
          checkboxInput("ao_psm_replace", "控制組可以重複使用（放回）", isTRUE(ao$psm_replace))),
        conditionalPanel("input.ao_psm_method == 'kernel'",
          selectInput("ao_psm_bw", "頻寬", c(".06（psmatch2 預設）" = .06, ".01" = .01, ".05" = .05, ".10" = .1), ao$psm_bw %||% .06, width = "100%")),
        div(class = "hint", "處理變項編碼較大的類別（例如 1）為實驗組。會產生傾向分數模型、配對前後平衡表、ATT、敏感度分析與傾向分數分布圖。"),
        uiOutput("psm_save_ui")),
      did = div(class = "model-box",
        textInput("ao_did_t0", "政策開始的時間（時間變項的值，例如 2013；空白 = 最後一期）", if (is.null(ao$did_t0) || is.na(ao$did_t0)) "" else as.character(ao$did_t0), width = "100%"),
        div(class = "hint", "兩期資料：時間變項放前後測（例如 0、1），政策開始時間空白即可。",
            "多期資料會加做事件研究（以政策前一期為參照），檢驗平行趨勢假設。放入個體代號時，加做雙向固定效果，標準誤以個體為叢集。")),
      panel = div(class = "model-box",
        numericInput("ao_pan_k", "寬格式的波數（0 = 長格式：每列是一個個體的一個時間點）", ao$pan_k %||% 0, min = 0, max = 30, step = 1, width = "100%"),
        checkboxInput("ao_pan_twoway", "加入時間固定效果（雙向固定效果）", !isFALSE(ao$pan_twoway)),
        selectInput("ao_pan_se", "標準誤", c("以個體為叢集的穩健標準誤（建議）" = "cluster", "一般標準誤" = "classic"), ao$pan_se %||% "cluster", width = "100%"),
        div(class = "hint", "長格式：放入依變項、自變項、個體代號（與時間）。寬格式（例如 TEPS 每波一欄）：填入波數，依變項依序放各波，自變項依序放自變項一的各波、自變項二的各波……",
            "會並排呈現混合 OLS、固定效果、隨機效果，並附 F 檢定、Breusch–Pagan LM 檢定與 Hausman 檢定。")),
      pandesc = , plogit = , clpm = , growth = , dpanel = {
        kn <- numericInput("ao_pan_k", "寬格式的波數（0 = 長格式：每列是一個人的一個時間點）", ao$pan_k %||% 0, min = 0, max = 30, step = 1, width = "100%")
        ms <- selectInput("ao_pn_miss", "遺漏值", c("完全訊息最大概似法 FIML（建議：保留部分波次缺席者）" = "fiml", "完全排除（只用各波皆完整者）" = "listwise"), ao$pn_miss %||% "fiml", width = "100%")
        tw <- checkboxInput("ao_pan_twoway", "加入時間固定效果", !isFALSE(ao$pan_twoway))
        div(class = "model-box", kn, switch(input$analysis,
          pandesc = div(class = "hint", "做追蹤分析前先看這裡：各波人數與流失、參與組型、各波平均數與趨勢圖、個體間與個體內的變異（ICC）、類別變項的轉換機率，以及流失者與留下者的差異。",
                        "上方「類別變項與參照組」可以決定每一題看平均數（連續）或百分比（類別）。"),
          plogit = tagList(tw, selectInput("ao_pan_se", "混合與固定效果模型的標準誤", c("以個體為叢集的穩健標準誤（建議）" = "cluster", "一般標準誤" = "classic"), ao$pan_se %||% "cluster", width = "100%"),
            selectInput("ao_pl_link", "連結函數", c("logit（可報告勝算比）" = "logit", "probit" = "probit"), ao$pl_link %||% "logit", width = "100%"),
            div(class = "hint", "依變項有兩類時做二分，三到七類時視為有序。並排呈現混合模型、固定效果（二分為條件邏輯斯，有序為 BUC）與隨機效果。二分時附 Hausman 檢定。",
                "固定效果只用到答案曾經改變的人。")),
          clpm = tagList(selectInput("ao_cl_model", "模型", c("CLPM 與 RI-CLPM 並排（建議）" = "both", "只做 RI-CLPM（隨機截距）" = "ri", "只做 CLPM（傳統）" = "clpm"), ao$cl_model %||% "both", width = "100%"),
            checkboxInput("ao_cl_eq", "限制各期的延宕係數相同（各波間隔相等時適用）", isTRUE(ao$cl_eq)), ms,
            div(class = "hint", "看「前一波的 X 是否預測後一波的 Y」，以及反方向。RI-CLPM 會分開人與人之間的穩定差異，至少需要三波；只有兩波時做 CLPM。")),
          growth = tagList(selectInput("ao_gr_shape", "成長型態", c("自動（線性與二次中 BIC 較小者）" = "auto", "線性" = "linear", "二次（至少四波）" = "quad"), ao$gr_shape %||% "auto", width = "100%"), ms,
            div(class = "hint", "看整體的變化軌跡，以及每個人的起始值與變化速度是否不同；放入背景變項時，檢驗誰的起始值較高、誰變化較快。至少需要三波，間隔可以不相等。")),
          dpanel = tagList(selectInput("ao_dp_model", "寫法範例採用的模型（兩種都會列出）", c("系統 GMM（Blundell–Bond）" = "sys", "差分 GMM（Arellano–Bond）" = "diff"), ao$dp_model %||% "sys", width = "100%"),
            selectInput("ao_dp_step", "估計方式", c("二階段（Windmeijer 校正標準誤，建議）" = "2", "一階段（穩健標準誤）" = "1"), as.character(ao$dp_step %||% "2"), width = "100%"),
            selectInput("ao_dp_ylag", "依變項的落後期數", c("1 期" = 1, "2 期" = 2), ao$dp_ylag %||% 1, width = "100%"),
            selectInput("ao_dp_lags", "工具變項最多往前幾期", c("全部可用的期數" = 0, "1 期（落後第 2 期）" = 1, "2 期（落後第 2–3 期）" = 2, "3 期（落後第 2–4 期）" = 3), ao$dp_lags %||% 0, width = "100%"),
            checkboxInput("ao_dp_collapse", "收合工具變項（避免數目過多，建議）", !isFALSE(ao$dp_collapse)), tw,
            div(class = "hint", "適合個體多、期數少，而且依變項受自己前一期影響的資料（例如公司年資料）。結果要通過 AR(2) 與 Hansen 檢定才能採用。",
                "檢定方式請在看結果前決定，不要為了讓係數顯著而調整工具變項。"))))
      },
      rdd = div(class = "model-box",
        numericInput("ao_rdd_c", "斷點（分配變項的門檻值）", ao$rdd_c %||% 0, width = "100%"),
        selectInput("ao_rdd_kernel", "核函數", c("三角核（建議）" = "triangular", "Epanechnikov" = "epanechnikov", "均勻核" = "uniform"), ao$rdd_kernel %||% "triangular", width = "100%"),
        selectInput("ao_rdd_p", "局部多項式次數", c("1 次（局部線性，建議）" = 1, "2 次" = 2), ao$rdd_p %||% 1, width = "100%"),
        div(class = "hint", "分配變項 ≥ 斷點者為處理組。放入「實際接受處理」變項時為模糊斷點（例如達錄取分數但不一定就讀）。",
            "會產生不同頻寬的估計、共變項連續性檢定、分配變項密度檢定與斷點圖。")),
      trend = div(class = "model-box",
        checkboxInput("ao_tr_fig", "畫出趨勢圖", !isFALSE(ao$tr_fig)),
        checkboxInput("ao_tr_int", "檢定自變項的效果是否隨年度改變（自變項 × 年度）", !isFALSE(ao$tr_int)),
        div(class = "hint", "每年訪問不同的人時使用。產生各年度樣本背景、平均數與百分比、年度差異檢定與趨勢圖；放入自變項或控制變項時加做合併迴歸（線性或邏輯斯，依變項的尺度決定）。",
            "上方「類別變項與參照組」可以決定每一題要看平均數（連續）還是百分比（類別）。"),
        selectInput("ao_tr_width", "幾年為一個出生世代", c("1 年" = 1, "3 年" = 3, "5 年（周玉慧、朱瑞玲，2008）" = 5, "10 年" = 10), ao$tr_width %||% 5, width = "100%"),
        checkboxInput("ao_tr_ccrem", "加做跨分類隨機效果模型（CCREM：世代與時期效應）", isTRUE(ao$tr_ccrem)),
        div(class = "hint", "CCREM 需要放入出生年。調查次數少、年份又接近時（例如連續三年），無法可靠地區分年齡、時期與世代，結果只能參考，程式會在表註提醒。勾選後要按「開始估計」，每個變項約需十幾秒。"),
        if (!is.null(isolate(rv$raw_meta)$pool)) downloadButton("pool_map2", "下載題目對應表", class = "btn-sm")),
      cluster = div(class = "model-box",
        selectInput("ao_clus_k", "群數", c("先看比較表再決定" = 0, stats::setNames(2:8, paste(2:8, "群"))),
                    ao$clus_k %||% 0, width = "100%"),
        checkboxInput("ao_clus_std", "分群前轉成 z 分數（建議）", !isFALSE(ao$clus_std)),
        checkboxInput("ao_clus_outl", "排除多變量極端值（Mahalanobis 距離 p < .001）", isTRUE(ao$clus_outl)),
        div(class = "hint", "採兩階段法：先用 Ward 法決定群數並算出各群重心，再以重心為起點進行 K 平均法，每次結果都一樣。",
            "先看「群數比較表」與「凝聚係數表」選定群數，就會產生各群的平均數表與剖面圖。",
            "題目量尺都相同（例如都是 1～5）時，可以不轉 z 分數。"),
        uiOutput("clus_save_ui")),
      lca = div(class = "model-box",
        selectInput("ao_lca_k", "類別數", c("依 BIC 最小者" = 0, stats::setNames(2:8, paste(2:8, "類"))), ao$lca_k %||% 0, width = "100%"),
        selectInput("ao_lca_max", "比較的最大類別數", stats::setNames(4:8, paste(4:8, "類")), ao$lca_max %||% 6, width = "100%"),
        div(class = "hint", "把受訪者依類別題目的作答組合分成幾種「類型」（例如參與類型、媒體使用類型）；連續變項請改用集群分析。",
            "先看模型比較表：BIC 越小越好、熵值 .80 以上分類較明確、最小類別不宜低於 5%；類別數也要能合理命名。",
            "每個模型以 20 組隨機起始值估計，結果固定不變；題數多或樣本大時估計需要十幾秒。"),
        uiOutput("lca_save_ui")),
      NULL)
  })
  output$med_model_hint <- renderText({
    r <- roles_cur(); ao <- rv$aopts
    serial <- identical(ao$med_struct, "serial") && length(r$med) >= 2
    if (length(r$mod)) {
      if (serial) return("序列中介不能同時放入調節變項。")
      mn <- modmed_model(ao$med_wpaths)
      if (is.na(mn)) "請至少勾選一條路徑。" else sprintf("目前為 PROCESS Model %d（被調節的中介）。", mn)
    } else if (serial) "目前為 PROCESS Model 6（序列中介）。" else "目前為 PROCESS Model 4（平行中介）。"
  })
  output$hlm_dyn <- renderUI({
    r <- roles_cur(); ao <- isolate(rv$aopts)
    if (!length(r$l1)) return(NULL)
    m <- isolate(meta_full())
    nm <- function(v) var_display(v, m, n = 10)
    pairs <- if (length(r$l2)) unlist(lapply(r$l2, function(a) stats::setNames(paste0(a, "|", r$l1), paste(nm(a), "×", vapply(r$l1, nm, ""))))) else character()
    tagList(
      checkboxGroupInput("ao_hlm_slopes", "隨機斜率（第一層變項的效果在各組不同）", stats::setNames(r$l1, vapply(r$l1, nm, "")),
                         intersect(ao$hlm_slopes, r$l1)),
      if (length(pairs)) checkboxGroupInput("ao_hlm_cross", "跨層交互作用（第二層 × 第一層）", pairs, intersect(ao$hlm_cross, pairs)))
  })
  # ---------------- PLS-SEM：每個構面是反映性或形成性 ----------------
  pls_comps <- reactive({
    r <- roles_cur(); ms <- rv$models$sem
    intersect(unique(c(unlist(lapply(ms, function(s) c(s$dv, s$iv))), r$dv, r$iv)), names(rv$comps))
  })
  output$pls_dyn <- renderUI({
    cs <- pls_comps(); if (!length(cs)) return(NULL)
    md <- isolate(rv$aopts$pls_modes) %||% list(); m <- isolate(meta_full())
    tagList(div(class = "sub-title", "構面的測量方式"),
      lapply(cs, function(cn) selectInput(code_id("plsm_", cn), cn,
        c("反映性（Mode A）" = "A", "形成性（Mode B）" = "B"), md[[cn]] %||% "A", width = "100%")),
      div(class = "hint", "反映性：構面造成題目，題目可互換、彼此高度相關。形成性：題目組成構面，題目不能互換（Jarvis et al., 2003）。"))
  })
  observe({
    for (cn in pls_comps()) {
      v <- input[[code_id("plsm_", cn)]]
      if (!is.null(v) && !identical(isolate(rv$aopts$pls_modes[[cn]]), v)) isolate(rv$aopts$pls_modes[[cn]] <- v)
    }
  })
  # ---------------- GSEM：每個依變項的模型與參照類別 ----------------
  gsem_dvs <- reactive({
    r <- roles_cur()
    unique(c(vapply(rv$models$gsem, function(s) s$dv[1] %||% "", ""), if (identical(input$analysis, "gsem")) r$dv))
  })
  gsem_default_fam <- function(v) {
    if (v %in% names(rv$comps)) return("linear")
    ml <- cur_mlevel(v)
    if (identical(ml, "cont")) "linear" else if (identical(ml, "ord")) "ologit"
    else if (nrow(var_levels(dat_full()[[v]], v, meta_full())) == 2) "logit" else "mlogit"
  }
  gsem_fams <- reactive({
    fs <- rv$aopts$gsem_fam %||% list()
    dv <- Filter(nzchar, gsem_dvs())
    stats::setNames(lapply(dv, function(v) fs[[v]] %||% gsem_default_fam(v)), dv)
  })
  output$gsem_dyn <- renderUI({
    dv <- Filter(nzchar, gsem_dvs()); if (!length(dv)) return(NULL)
    fs <- isolate(gsem_fams()); bs <- isolate(rv$aopts$gsem_base) %||% list(); m <- isolate(meta_full()); d <- isolate(dat_full())
    tagList(div(class = "sub-title", "各依變項的模型"),
      lapply(dv, function(v) {
        fam <- fs[[v]]
        lv <- if (!v %in% names(rv$comps)) var_levels(d[[v]], v, m)
        div(class = "gsem-dv",
          selectInput(code_id("gfam_", v), var_display(v, m, n = 18),
            c("線性迴歸（連續）" = "linear", "二元邏輯斯（兩類）" = "logit", "順序邏輯斯（有序類別）" = "ologit",
              "多項邏輯斯（無序類別）" = "mlogit", "Poisson（計數）" = "poisson", "負二項（計數，過度離散）" = "nbreg"),
            fam, width = "100%"),
          if (!is.null(lv) && nrow(lv) >= 2 && nrow(lv) <= 20)
            conditionalPanel(sprintf("input['%s'] == 'mlogit' || input['%s'] == 'logit'", code_id("gfam_", v), code_id("gfam_", v)),
              selectInput(code_id("gbase_", v), "參照類別", stats::setNames(lv$value, lv$label), bs[[v]] %||% lv$value[1], width = "100%")))
      }))
  })
  observe({
    for (v in Filter(nzchar, gsem_dvs())) {
      fv <- input[[code_id("gfam_", v)]]; bv <- input[[code_id("gbase_", v)]]
      if (!is.null(fv) && !identical(isolate(rv$aopts$gsem_fam[[v]]), fv)) isolate(rv$aopts$gsem_fam[[v]] <- fv)
      if (!is.null(bv) && !identical(isolate(rv$aopts$gsem_base[[v]]), bv)) isolate(rv$aopts$gsem_base[[v]] <- bv)
    }
  })
  observeEvent(input$gsem_copy, {
    ms <- rv$models$sem
    if (!length(ms)) return(showNotification("CB-SEM／PLS-SEM 還沒有設定路徑。", type = "warning"))
    rv$models$gsem <- lapply(ms, function(s) list(dv = s$dv, ctrl = NULL, iv = s$iv))
    showNotification(sprintf("已複製 %d 條路徑。", length(ms)), duration = 3)
  })

  # ---------------- 集群分析：把分群結果存成變項 ----------------
  # rv$clusters：名稱 = list(name, vars, k, std, outl, labels, centers)；清理步驟改變時自動重新分群（clus_res）
  clus_spec <- reactive({
    r <- roles_cur(); ao <- rv$aopts
    list(vars = unique(as.character(r$vars)), k = as.integer(ao$clus_k %||% 0),
         std = !isFALSE(ao$clus_std), outl = isTRUE(ao$clus_outl))
  })
  same_spec <- function(def, s) identical(as.character(def$vars), s$vars) && identical(as.integer(def$k), s$k) &&
    identical(!isFALSE(def$std), s$std) && identical(isTRUE(def$outl), s$outl)
  # 已存成變項的分群結果（集群、潛在類別、配對樣本）清單
  saved_list_ui <- function() {
    cl <- rv$clusters; m <- meta_full(); cr <- clus_res()
    if (!length(cl)) return(NULL)
    js <- function(id, nm) sprintf("Shiny.setInputValue('%s', %s, {priority:'event'}); return false;", id,
                                   jsonlite::toJSON(nm, auto_unbox = TRUE))
    tags$ul(class = "model-list", lapply(names(cl), function(nm) {
      def <- cl[[nm]]; err <- cr[[nm]]$error
      vl <- paste(vapply(def$vars, var_label, "", meta = m), collapse = "、")
      tags$li(if (identical(def$kind, "psm")) sprintf("%s：傾向分數配對樣本（處理變項：%s）", nm, var_label(def$vars[1], m))
              else if (identical(def$kind, "lca")) sprintf("%s：%d 個潛在類別（%s）", nm, def$k, vl)
              else sprintf("%s：%d 群（%s）", nm, def$k, vl), " ",
        tags$a(href = "#", onclick = js("clus_edit", nm), "改名"),
        tags$a(href = "#", class = "del", title = "刪除這個變項", onclick = js("clus_del", nm), "×"),
        if (!is.null(err)) div(class = "comp-warn", icon("circle-exclamation"), "目前無法分群：", err))
    }))
  }
  output$clus_save_ui <- renderUI({
    s <- clus_spec(); cl <- rv$clusters
    saved <- Filter(function(d) !identical(d$kind, "lca") && same_spec(d, s), cl)
    tagList(
      div(class = "sub-title", "存成變項"),
      if (s$k >= 2 && length(s$vars) >= 2) {
        if (length(saved)) div(class = "hint", sprintf("這組分群已存成變項「%s」，各群名稱會顯示在表格與圖上。", names(saved)[1]))
        else actionButton("clus_save", "把分群結果存成變項", icon = icon("floppy-disk"), class = "btn-sm")
      } else div(class = "hint", "選定群數後，可以把分群結果存成類別變項，再拿來做卡方檢定、變異數分析或迴歸。"),
      saved_list_ui())
  })
  lca_spec <- reactive(list(vars = unique(as.character(roles_cur()$items)), k = as.integer(rv$aopts$lca_k %||% 0)))
  output$lca_save_ui <- renderUI({
    s <- lca_spec()
    saved <- Filter(function(d) identical(d$kind, "lca") && identical(as.character(d$vars), s$vars) && identical(as.integer(d$k), s$k), rv$clusters)
    tagList(
      div(class = "sub-title", "存成變項"),
      if (s$k >= 2 && length(s$vars) >= 3) {
        if (length(saved)) div(class = "hint", sprintf("這個模型已存成變項「%s」，各類別名稱會顯示在表格上。", names(saved)[1]))
        else actionButton("lca_save", "把各受訪者最可能的類別存成變項", icon = icon("floppy-disk"), class = "btn-sm")
      } else div(class = "hint", "在「類別數」選定類別數後，可以把每位受訪者最可能的類別存成類別變項，再拿來做卡方檢定、變異數分析或迴歸。"),
      saved_list_ui())
  })
  observeEvent(input$lca_save, {
    s <- lca_spec(); req(s$k >= 2, length(s$vars) >= 3)
    def <- list(kind = "lca", vars = s$vars, k = s$k)
    a <- withProgress(message = "估計潛在類別模型…", value = .5, tryCatch(clus_assign(dat_comp(), def), error = function(e) e))
    if (inherits(a, "error")) return(showNotification(paste("無法估計：", conditionMessage(a)), type = "error"))
    def$centers <- a$centers
    used <- clus_used(); i <- 1; while (paste0("潛在類別", i) %in% used) i <- i + 1
    clus_pending <<- list(old = NULL, def = def, sizes = a$sizes)
    clus_modal("把潛在類別存成變項", paste0("潛在類別", i), sprintf("第%d類", seq_len(s$k)), a$sizes, lca = TRUE)
  })
  clus_used <- function(except = NULL) setdiff(unique(c(names(rv$raw_dat), names(rv$dat), names(rv$comps), names(rv$clusters),
                                                       vapply(rv$boxes, function(b) trimws(b$name %||% ""), ""))), except)
  clus_modal <- function(title, name, labels, sizes, psm = FALSE, lca = FALSE) {
    showModal(modalDialog(title = title, easyClose = TRUE,
      textInput("clus_name", "變項名稱", name, width = "100%"),
      div(class = "sub-title", if (psm) "兩組的名稱" else if (lca) "各類別名稱（可依條件機率表的特徵命名，例如「全面參與型」）" else "各群名稱（可依各群平均數表與剖面圖的特徵命名，例如「高信任型」）"),
      lapply(seq_along(labels), function(i)
        div(class = "lv-row", span(class = "lv-val", sprintf("%d（n = %s）", i, sizes[i] %||% "?")),
            textInput(paste0("clus_lab_", i), NULL, labels[i], width = "100%"))),
      div(class = "hint", if (psm) "存成類別變項：1 = 配對成功的實驗組、2 = 被配對到的控制組，沒有配對到的人為遺漏值。把這個變項放進 t 檢定的分組變項或迴歸的自變項，就會只用配對後的樣本分析。清理步驟改變時會自動重新配對。"
          else if (lca) "每位受訪者歸入後驗機率最高的類別；所有指標都遺漏的人為遺漏值。存成變項後，清理步驟改變時會用新的資料自動重新估計，類別依條件機率對應，名稱跟著同一類走。"
          else "存成變項後，清理步驟改變時會用新的資料自動重新分群；分群結果（各群人數）改變時會跳出提醒。沒有參與分群的受訪者（集群變項有遺漏值或被排除的極端值）為遺漏值。"),
      footer = tagList(modalButton("取消"), actionButton("clus_ok", "儲存", class = "btn-primary"))))
  }
  clus_pending <- NULL
  observeEvent(input$clus_save, {
    s <- clus_spec(); req(s$k >= 2, length(s$vars) >= 2)
    def <- list(vars = s$vars, k = s$k, std = s$std, outl = s$outl)
    a <- tryCatch(clus_assign(dat_comp(), def), error = function(e) e)
    if (inherits(a, "error")) return(showNotification(paste("無法分群：", conditionMessage(a)), type = "error"))
    def$centers <- a$centers
    used <- clus_used(); i <- 1; while (paste0("集群", i) %in% used) i <- i + 1
    clus_pending <<- list(old = NULL, def = def, sizes = a$sizes)
    clus_modal("把分群結果存成變項", paste0("集群", i), sprintf("第%d群", seq_len(s$k)), a$sizes)
  })
  open_clus_edit <- function(nm) {
    def <- rv$clusters[[nm]]; req(def)
    clus_pending <<- list(old = nm, def = def, sizes = rv$clus_sizes[[nm]])
    clus_modal(sprintf("變項「%s」", nm), nm, clus_def_labels(def), rv$clus_sizes[[nm]], psm = identical(def$kind, "psm"), lca = identical(def$kind, "lca"))
  }
  # 多重插補：清理模式的設定（存在分析選項裡，跟著專案檔與復原）
  output$cl_mi_info <- renderUI({
    ao <- rv$aopts
    if (!isTRUE(ao$mi_on)) return(NULL)
    m <- meta_full()
    div(class = "hint box", icon("wand-magic-sparkles"),
        sprintf("多重插補已開啟（插補 %d 次%s）：敘述統計、樣本背景、t 檢定、成對樣本 t 檢定、單因子與二因子變異數分析、共變數分析、卡方檢定、相關、線性／邏輯斯／序位邏輯斯迴歸、調節、中介會加上插補後的合併結果。",
                as.integer(ao$mi_m %||% 20),
                if (length(ao$mi_aux)) sprintf("；輔助變項：%s", paste(vapply(ao$mi_aux, var_label, "", meta = m), collapse = "、")) else ""))
  })
  observeEvent(input$cl_mi, mi_modal())
  mi_modal <- function() {
    req(rv$dat); ao <- rv$aopts; m <- meta_full(); vs <- all_vars()
    showModal(modalDialog(title = "多重插補（multiple imputation）", easyClose = TRUE, size = "m",
      tags$p(class = "hint", "原始資料不會被改動。開啟後，分析時會用 mice 套件把遺漏值插補多次，各次分析的結果再以 Rubin 法則合併，並和完全資料分析（刪除有遺漏的人）並列呈現。"),
      checkboxInput("mi_on_in", "開啟多重插補", isTRUE(ao$mi_on)),
      selectInput("mi_m_in", "插補次數", c("5 次（較快）" = 5, "10 次" = 10, "20 次（建議）" = 20, "50 次（遺漏很多時）" = 50), ao$mi_m %||% 20, width = "100%"),
      selectizeInput("mi_aux_in", "輔助變項（選填：和遺漏有關、但不放進分析的變項）", stats::setNames(vs, vapply(vs, var_display, "", meta = m, n = 20)),
                     selected = intersect(ao$mi_aux %||% character(), vs), multiple = TRUE, width = "100%"),
      div(class = "hint", "多重插補假設資料為隨機遺漏（MAR）：遺漏與否可以由已觀察到的變項解釋。加入與遺漏原因或缺失變項相關的輔助變項（例如人口變項、相關態度題），可以讓插補更準確。",
          "適用的分析：敘述統計、樣本背景、獨立與成對樣本 t 檢定、單因子與二因子變異數分析、共變數分析、卡方檢定、相關、線性／邏輯斯／序位邏輯斯迴歸、調節效果、中介效果（Baron & Kenny）。",
          "不適用：重複量數（需要多變量插補模型）、多層次模型（插補要考慮巢套結構）、SEM／CFA（請改用 FIML）、量表與因素分析、集群分析、因果推論類分析。"),
      footer = tagList(modalButton("取消"), actionButton("mi_ok", "確定", class = "btn-primary"))))
  }
  observeEvent(input$mi_ok, {
    rv$aopts$mi_on <- isTRUE(input$mi_on_in)
    rv$aopts$mi_m <- as.numeric(input$mi_m_in %||% 20)
    rv$aopts$mi_aux <- as.character(input$mi_aux_in %||% character())
    removeModal()
    showNotification(if (rv$aopts$mi_on) "已開啟多重插補；適用的分析按「開始估計」後會加上插補結果。" else "已關閉多重插補。", duration = 5)
  })
  # 傾向分數配對：把配對後的樣本存成變項（1 對 1、不放回的最近鄰配對，配對權數都是 1）
  output$psm_save_ui <- renderUI({
    r <- roles_cur(); ao <- rv$aopts
    if (!length(r$treat) || !length(r$covs)) return(NULL)
    if (!identical(ao$psm_method %||% "nearest", "nearest") || (ao$psm_ratio %||% 1) != 1 || isTRUE(ao$psm_replace))
      return(div(class = "hint", "1 對 1、不放回的最近鄰配對才能把配對樣本存成變項（其他方法的控制組有不同的權數）。"))
    tagList(div(class = "sub-title", "存成變項"),
            actionButton("psm_save", "把配對後的樣本存成變項", icon = icon("floppy-disk"), class = "btn-sm"),
            div(class = "hint", "存成類別變項後，可以拿來做配對後的 t 檢定、迴歸等分析。"))
  })
  observeEvent(input$psm_save, {
    r <- roles_cur(); ao <- rv$aopts; req(length(r$treat), length(r$covs))
    vs <- c(r$treat, r$covs); vt <- stats::setNames(lapply(vs, cur_type), vs)
    def <- list(kind = "psm", vars = vs, k = 2, vtype = vt,
                o = list(psm_method = "nearest", psm_ratio = 1, psm_caliper = ao$psm_caliper %||% .2, psm_replace = FALSE))
    a <- tryCatch(clus_assign(dat_comp(), def), error = function(e) e)
    if (inherits(a, "error")) return(showNotification(paste("無法配對：", conditionMessage(a)), type = "error"))
    gl <- var_levels(dat_comp()[[r$treat]], r$treat, meta_full())$label
    used <- clus_used(); i <- 1; while (paste0("配對樣本", i) %in% used) i <- i + 1
    clus_pending <<- list(old = NULL, def = def, sizes = a$sizes)
    clus_modal("把配對後的樣本存成變項", paste0("配對樣本", i), c(gl[2], gl[1]), a$sizes, psm = TRUE)
  })
  clus_edit_modal <- function(nm) open_clus_edit(nm)
  observeEvent(input$clus_edit, open_clus_edit(input$clus_edit))
  observeEvent(input$clus_ok, {
    pd <- clus_pending; req(pd)
    nm <- trimws(input$clus_name %||% "")
    if (!nzchar(nm)) return(showNotification("請輸入變項名稱。", type = "warning"))
    if (nm %in% clus_used(pd$old)) return(showNotification(sprintf("「%s」已經被使用了，請換一個名稱。", nm), type = "warning"))
    def <- pd$def; def$name <- nm
    def$labels <- vapply(seq_len(def$k), function(i) {
      s <- trimws(input[[paste0("clus_lab_", i)]] %||% ""); if (nzchar(s)) s else sprintf(if (identical(def$kind, "lca")) "第%d類" else "第%d群", i) }, "")
    cl <- rv$clusters; sz <- rv$clus_sizes
    if (!is.null(pd$old)) {
      pos <- match(pd$old, names(cl)); cl[[pos]] <- def; names(cl)[pos] <- nm
      if (!identical(pd$old, nm)) {
        # 改名：變項角色、模型、報告設定裡的名稱一起改
        sz[[nm]] <- sz[[pd$old]]; sz[[pd$old]] <- NULL
        swap <- function(x) rapply(x, function(s) { s[!is.na(s) & s == pd$old] <- nm; s }, classes = "character", how = "replace")
        rv$role_init <- swap(current_roles()); rv$models <- swap(rv$models)
        rv$vtype <- { v <- rv$vtype; if (pd$old %in% names(v)) names(v)[names(v) == pd$old] <- nm; v }
        rv$ver <- rv$ver + 1
      }
    } else {
      cl[[nm]] <- def; sz[[nm]] <- as.integer(pd$sizes)
    }
    rv$clus_sizes <- sz; rv$clusters <- cl
    clus_pending <<- NULL; removeModal()
    if (is.null(pd$old)) showNotification(sprintf(if (identical(def$kind, "psm")) "已存成配對樣本變項「%s」，可以在左邊清單找到它。" else if (identical(def$kind, "lca")) "已存成潛在類別變項「%s」，可以在左邊清單找到它。" else "已存成集群變項「%s」，可以在左邊清單找到它。", nm), duration = 5)
  })
  observeEvent(input$clus_del, {
    nm <- input$clus_del; req(nm %in% names(rv$clusters))
    rv$clusters[[nm]] <- NULL; rv$clus_sizes[[nm]] <- NULL
  })

  for (k in c("extract", "rotate", "nf_mode", "nf", "hide_small", "boot", "med_methods", "causal_sims", "causal_int", "causal_sens",
              "med_struct", "med_wpaths", "jn", "sem_est", "sem_missing", "sem_ci", "sem_boot", "hlm_c1", "hlm_c2", "hlm_gm",
              "hlm_slopes", "hlm_cross", "chi_pct", "chi_resid", "staged", "step_in", "step_out", "cor_missing",
              "sv_extract", "sv_nf_mode", "sv_nf", "sv_rotate", "clus_k", "clus_std", "clus_outl",
              "pls_boot", "pls_missing", "pls_plsc", "pls_q2bf", "pls_q2pred", "gsem_L", "cmv_methods", "pls_cmv", "rm_k",
              "agr_k", "agr_level", "psm_method", "psm_ratio", "psm_caliper", "psm_replace", "psm_bw", "did_t0",
              "pan_k", "pan_twoway", "pan_se", "rdd_c", "rdd_kernel", "rdd_p", "aov_post", "aov_welch", "ml_base", "lca_k", "lca_max",
              "tr_int", "tr_fig", "tr_width", "tr_ccrem",
              "pl_link", "cl_model", "cl_eq", "pn_miss", "gr_shape", "dp_model", "dp_step", "dp_lags", "dp_collapse", "dp_ylag")) local({
    kk <- k
    multi <- kk %in% c("med_methods", "med_wpaths", "hlm_slopes", "hlm_cross", "cmv_methods")
    observeEvent(input[[paste0("ao_", kk)]], ignoreNULL = !multi, ignoreInit = TRUE, {
      v <- input[[paste0("ao_", kk)]]
      if (multi && is.null(v)) v <- character()
      if (kk %in% c("nf", "boot", "causal_sims", "sem_boot", "step_in", "step_out", "sv_nf", "clus_k", "pls_boot", "rm_k",
                    "agr_k", "psm_ratio", "psm_caliper", "psm_bw", "pan_k", "rdd_c", "rdd_p", "lca_k", "lca_max", "tr_width", "dp_lags", "dp_ylag")) v <- as.numeric(v)
      if (kk %in% c("rm_k", "agr_k", "pan_k") && (is.na(v) || v < 0)) return()
      if (kk == "rdd_c" && is.na(v)) return()
      if (kk == "did_t0") v <- if (nzchar(trimws(v %||% ""))) trimws(v) else NA
      if (kk == "sv_nf" && (is.na(v) || v < 1)) return()
      if (kk %in% c("step_in", "step_out") && (is.na(v) || v <= 0 || v >= 1)) return()
      rv$aopts[[kk]] <- v
    })
  })

  # ---------------- 迴歸模型清單 ----------------
  cur_spec <- reactive({
    r <- roles_cur(); s <- list(dv = r$dv, ctrl = r$ctrl, iv = r$iv)
    if (input$analysis %in% REG_AN) s$steps <- r$iv_steps
    if (input$analysis %in% c("lm", "logit")) s$method <- input$step_method %||% "enter"
    s
  })
  spec_vars <- function(s) c(s$dv, s$ctrl, s$iv)
  STEP_SHORT <- c(enter = "強迫進入", forward = "向前", backward = "向後", stepwise = "逐步")
  spec_empty <- function(s) !length(s$dv) || !length(c(s$ctrl, s$iv))
  output$model_panel <- renderUI({
    an <- input$analysis
    if (an %in% c("sem", "pls", "gsem")) {
      ms <- rv$models[[model_key(an)]]; m <- meta_full()
      g <- an == "gsem"
      return(div(class = "model-box",
        div(class = "sub-title", if (g) "GSEM 的式子" else "結構模型的路徑"),
        if (!g) div(class = "hint", "CB-SEM 與 PLS-SEM 共用這份路徑設定，切換方法時路徑會保留。"),
        actionButton("model_add", if (g) "加入式子" else "加入路徑", class = "btn-sm"),
        actionButton("model_clear", if (g) "清除全部式子" else "清除全部路徑", class = "btn-sm btn-link"),
        if (g && length(rv$models$sem)) actionButton("gsem_copy", "從 CB／PLS 複製路徑", class = "btn-sm btn-link"),
        if (length(ms)) tags$ol(class = "model-list", lapply(seq_along(ms), function(i) {
          s <- ms[[i]]
          tags$li(sprintf("%s ← %s", var_label(s$dv, m), paste(vapply(s$iv, var_label, "", meta = m), collapse = "、")),
            tags$a(href = "#", class = "del", onclick = sprintf("Shiny.setInputValue('del_model', %d, {priority:'event'}); return false;", i), "×"))
        }))))
    }
    if (!an %in% c("lm", "logit", "ologit")) return(NULL)
    ms <- rv$models[[an]]
    div(class = "model-box",
      div(class = "sub-title", "標準誤"),
      if (length(roles_cur()$cluster))
        div(class = "hint", sprintf("已放入叢集變項，會使用以「%s」為叢集的叢集穩健標準誤。", var_label(roles_cur()$cluster, meta_full())))
      else selectInput("se_type", NULL, c("一般標準誤" = "classic", "穩健標準誤 HC1（Stata robust）" = "HC1",
                                          "穩健標準誤 HC3（小樣本較保守）" = "HC3"),
                       selected = isolate(rv$se), width = "100%"),
      if (an %in% c("lm", "logit")) tagList(
        selectInput("step_method", "自變項的進入方法",
                    c("強迫進入（Enter，建議）" = "enter", "向前選取（Forward）" = "forward",
                      "向後刪除（Backward）" = "backward", "逐步迴歸（Stepwise）" = "stepwise"),
                    selected = isolate(input$step_method) %||% "enter", width = "100%"),
        conditionalPanel("input.step_method != 'enter'",
          div(class = "step-p",
            numericInput("ao_step_in", "進入 p <", isolate(rv$aopts$step_in) %||% .05, min = .001, max = .5, step = .01, width = "48%"),
            numericInput("ao_step_out", "移除 p ≥", isolate(rv$aopts$step_out) %||% .10, min = .001, max = .5, step = .01, width = "48%")),
          div(class = "hint", "由程式依 p 值挑選自變項，控制變項一律保留；分階時，每一階只篩選該階新加入的自變項。逐步法由資料決定變項，較適合探索性分析。"))),
      tags$details(class = "model-more", open = if (length(ms) || isTRUE(isolate(input$mm_open))) NA,
        ontoggle = "Shiny.setInputValue('mm_open', this.open)",
        tags$summary("比較不同依變項（模型並排）"),
        checkboxInput("ao_staged", "分階：第一階只放控制變項，之後每一階加入一組自變項", !isFALSE(isolate(rv$aopts$staged))),
        div(class = "hint", "想把不同依變項放在同一張表：設定好一組後按「加入模型」，再換依變項設定下一組。"),
        actionButton("model_add", "加入模型", icon = icon("plus"), class = "btn-sm"),
        actionButton("model_clear", "清除全部模型", class = "btn-sm btn-link"),
        if (length(ms)) tags$ol(class = "model-list", lapply(seq_along(ms), function(i) {
          s <- ms[[i]]
          tags$li(sprintf("依變項：%s；控制 %d 個；自變項 %d 個%s", var_label(s$dv, meta_full()), length(s$ctrl), length(s$iv),
                          if (!(s$method %||% "enter") %in% "enter") paste0("；", STEP_SHORT[[s$method]]) else ""),
            tags$a(href = "#", class = "del", onclick = sprintf("Shiny.setInputValue('del_model', %d, {priority:'event'}); return false;", i), "×"))
      }))))
  })
  output$ml_base_ui <- renderUI({
    dv <- roles_cur()$dv
    if (!length(dv)) return(div(class = "hint", "放入依變項後，可在這裡選擇參照組。"))
    lv <- var_levels(dat_full()[[dv[1]]], dv[1], meta_full())
    cur <- isolate(rv$aopts$ml_base) %||% ""; if (!cur %in% lv$value) cur <- lv$value[1]
    selectInput("ao_ml_base", "參照組（比較的基準類別）", stats::setNames(lv$value, lv$label), cur, width = "100%")
  })
  observeEvent(input$model_add, {
    s <- cur_spec(); an <- model_key(input$analysis)
    if (spec_empty(s)) { showNotification("請先放入依變項，以及至少一個自變項或控制變項。", type = "warning"); return() }
    ms <- rv$models[[an]]
    if (length(ms) && identical(ms[[length(ms)]], s)) return()
    if (an == "gsem" && any(vapply(ms, function(x) identical(x$dv, s$dv), TRUE)))
      return(showNotification("這個依變項已經有一條式子了；每個依變項只能有一條式子（可先刪除舊的）。", type = "warning"))
    rv$models[[an]] <- c(ms, list(s))
  })
  observeEvent(input$model_clear, rv$models[[model_key(input$analysis)]] <- list())
  observeEvent(input$del_model, { an <- model_key(input$analysis); rv$models[[an]] <- rv$models[[an]][-input$del_model] })

  # ---------------- 結果 ----------------
  # 目前畫面上的分析設定。「加入報告」時一起存下來，清理步驟改變後才能用新的資料重新計算
  snap_state <- reactive({
    an <- input$analysis; r <- roles_cur()
    vt <- rv$vtype
    for (v in unique(unlist(r))) if (is.null(vt[[v]])) vt[[v]] <- cur_type(v)
    ao <- rv$aopts
    if (an == "gsem") ao$gsem_fam <- gsem_fams()
    list(an = an, r = r, models = rv$models, spec = if (an %in% c("lm", "logit", "ologit", "sem", "pls", "gsem")) cur_spec(),
         aopts = ao, vtype = vt, gpairs = rv$gpairs, comps = rv$comps, clusters = rv$clusters, weight = input$weight, en = rv$en,
         inc_scale = isTRUE(input$inc_scale), inc_desc = isTRUE(input$inc_desc), inc_cmv = auto_on(ao, "cmv", an), inc_cor = auto_on(ao, "cor", an),
         opts = list(d = max(0, min(6, input$digits %||% 3)), marginal = input$marginal, show_b = input$show_b,
                     show_beta = input$show_beta, show_vif = input$show_vif, show_or = input$show_or, show_ci = isTRUE(input$show_ci),
                     wu_verb = input$wu_verb %||% "predict",
                     sort_items = input$sort_items, omega = isTRUE(input$show_omega), se = rv$se, lang = input$lang %||% "zh",
                     fw_show = isTRUE(input$fw_show), fw_result = isTRUE(input$fw_result), fw_hyp = isTRUE(input$fw_hyp), inc_cmv = auto_on(ao, "cmv", an),
                     sv = list(extract = rv$aopts$sv_extract %||% "pc", nf_mode = rv$aopts$sv_nf_mode %||% "one",
                               nf = rv$aopts$sv_nf %||% 2, rotate = rv$aopts$sv_rotate %||% "varimax"),
                     cluster = if (an %in% c("lm", "logit", "ologit")) r$cluster else character()))
  })
  # 用設定 st 與「目前的」清理後資料組出分析需要的內容
  build_ctx <- function(st) {
    d <- rv$dat
    for (cn in names(st$comps)) {
      its <- intersect(st$comps[[cn]], names(d)); if (!length(its)) next
      mm <- rowMeans(as.matrix(d[, its, drop = FALSE]), na.rm = TRUE); mm[is.nan(mm)] <- NA
      d[[cn]] <- mm
    }
    m <- meta_full(); for (cn in names(st$comps)) m$label[[cn]] <- cn
    # 集群變項：和目前畫面相同的設定就直接用已算好的結果，否則（報告裡較早的設定）重新分群
    cls <- st$clusters %||% list()
    if (length(cls)) {
      if (identical(cls, rv$clusters) && identical(st$comps, rv$comps)) {
        cr <- clus_res()
        for (nm in names(cr)) if (is.null(cr[[nm]]$error) && !nm %in% names(d)) d[[nm]] <- cr[[nm]]$x
        for (def in cls) { m$label[[def$name]] <- def$name
          m$vlab[[def$name]] <- stats::setNames(as.numeric(seq_len(def$k)), clus_def_labels(def)) }
      } else {
        ca <- clus_add(d, m, cls); d <- ca$dat; m <- ca$meta
      }
    }
    w <- if (nzchar(st$weight %||% "") && st$weight %in% names(d)) d[[st$weight]] else NULL
    vt <- st$vtype
    if (identical(st$opts$lang, "en")) {
      # 尺度判斷沿用原本（中文）的標籤，換成英文標籤後才不會改變類別／連續的判斷
      for (v in names(d)) if (is.null(vt[[v]])) vt[[v]] <- if (default_is_cat(d[[v]], v, m, st$comps)) var_levels(d[[v]], v, m)$value[1] else "cont"
      m <- en_meta(m, st$en %||% list(), names(d), st$comps)
    }
    list(dat = d, meta = m, comps = st$comps, clusters = cls, w = w, nm_weight = st$weight, vtype = vt, opts = st$opts)
  }
  compute_tables <- function(st) {
    # 寫法範例的用語（舊的報告設定沒有這個欄位時用「預測」）
    op <- options(tt.wu_verb = st$opts$wu_verb %||% "predict"); on.exit(options(op), add = TRUE)
    with_lang(st$opts$lang %||% "zh", compute_tables0(st))
  }
  # 迴歸的模型：並排存下的模型＋目前的設定，依「分階」展開；成對排除時各模型不需要共同樣本
  reg_chains <- function(st) {
    ms <- st$models[[st$an]]; s <- st$spec
    if (!spec_empty(s) && !any(vapply(ms, identical, TRUE, s))) ms <- c(ms, list(s))
    reg_chain(ms, !isFALSE(st$aopts$staged), same = !(st$an == "lm" && identical(st$aopts$reg_missing, "pairwise") && !nzchar(st$weight %||% "") &&
                                                       identical(st$opts$se, "classic") && !length(st$opts$cluster)))
  }
  compute_tables0 <- function(st) {
    cx <- build_ctx(st); an <- st$an; r <- st$r; ao <- st$aopts
    main <- switch(an,
      scale = scale_tables(cx),
      bg = bg_table(r$vars, cx),
      desc = desc_table(r$vars, cx),
      ttest = ttest_table(r$dvs, r$groups, st$gpairs, cx),
      paired = paired_table(r$pre, r$post, cx),
      anova = anova_table(r$dvs, r$group, cx, ao),
      anova2 = anova2_tables(r, cx),
      ancova = ancova_tables(r, cx),
      rmanova = rm_tables(r, cx, ao),
      chisq = chisq_table(r$rows, r$col, cx, ao),
      cor = cor_table(r$vars, cx, missing = ao$cor_missing %||% "pairwise"),
      lm = , logit = {
        ch <- reg_chains(st); fam <- if (an == "lm") "linear" else "logistic"
        if (an == "lm") cx$opts$missing <- ao$reg_missing %||% "listwise"
        ms <- list(); nt <- character()
        for (g in ch) {
          stp <- apply_steps(g, cx, fam, !isFALSE(ao$staged) && length(g) > 1, ao$step_in %||% .05, ao$step_out %||% .10, off = length(ms))
          ms <- c(ms, stp$ms); nt <- c(nt, stp$notes)
        }
        hier <- any(vapply(ms, function(m) length(m$sample_vars) > 0, TRUE)) && !isFALSE(ao$staged) && any(lengths(ch) > 1)
        reg_table(ms, cx, fam, extra_notes = c(if (hier) T_("階層迴歸各模型使用相同樣本。"), unique(nt)),
                  title = if (!isFALSE(ao$staged) && any(lengths(ch) > 1)) (if (an == "lm") T_("階層迴歸分析") else T_("階層邏輯斯迴歸分析")))
      },
      efa = efa_tables(r$items, cx, ao),
      med = c(med_tables(r, cx, B = ao$boot %||% 5000, show = ao$med_methods, o = ao),
              if ("causal" %in% ao$med_methods && !length(r$mod) &&
                  !(identical(ao$med_struct, "serial") && length(r$med) >= 2)) causal_tables(r, cx, ao)),
      mod = mod_tables(r, cx, ao),
      ologit = {
        ch <- reg_chains(st); hier <- !isFALSE(ao$staged) && any(lengths(ch) > 1)
        ologit_table(unlist(ch, recursive = FALSE), cx, title = if (hier) T_("階層序位邏輯斯迴歸分析"))
      },
      mlogit = mlogit_tables(r, cx, ao),
      trend = trend_tables(r, cx, ao),
      cfa = cfa_tables(r, cx, ao),
      cmv = cmv_tables(r, cx, ao),
      sem = {
        ms <- st$models$sem; s <- st$spec
        if (length(s$dv) && length(s$iv) && !(length(ms) && identical(ms[[length(ms)]], s))) ms <- c(ms, list(s))
        sem_tables(ms, r, cx, ao)
      },
      pls = , gsem = {
        ms <- st$models[[model_key(an)]]; s <- st$spec
        dup <- if (an == "gsem") any(vapply(ms, function(x) identical(x$dv, s$dv), TRUE)) else any(vapply(ms, function(x) identical(x, s), TRUE))
        if (length(s$dv) && length(s$iv) && !(length(ms) && dup)) ms <- c(ms, list(s))
        if (an == "pls") pls_tables(ms, r, cx, ao) else gsem_tables(ms, r, cx, ao)
      },
      hlm = hlm_tables(r, cx, ao, "linear"),
      hlogit = hlm_tables(r, cx, ao, "logistic"),
      agree = agree_tables(r, cx, ao),
      psm = psm_tables(r, cx, ao),
      did = did_tables(r, cx, ao),
      panel = panel_tables(r, cx, ao),
      pandesc = pdesc_tables(r, cx, ao),
      plogit = plogit_tables(r, cx, ao),
      clpm = clpm_tables(r, cx, ao),
      growth = growth_tables(r, cx, ao),
      dpanel = dpanel_tables(r, cx, ao),
      rdd = rdd_tables(r, cx, ao),
      cluster = clus_tables(r$vars, cx, ao),
      lca = lca_tables(r$items, cx, ao))
    # 多重插補（清理模式開啟時）：附在完全資料分析之後
    if (isTRUE(ao$mi_on) && an %in% MI_ANALYSES) {
      mms <- list()
      if (an %in% REG_AN) {
        mms <- unlist(reg_chains(st), recursive = FALSE)
      }
      main <- c(main, tryCatch(mi_tables(an, r, mms, cx, ao), error = function(e) msg_table("多重插補", conditionMessage(e))))
    }
    if (an %in% c("agree", "psm", "did", "panel", "trend", "rdd", "lca", PAN_NEW)) return(main)
    # 自動加入 Harman 單因子檢定（共同方法變異）：用分析中的合併變項題目
    if (an == "cfa" && isTRUE(st$inc_cmv) && length(intersect(r$latents, names(st$comps)))) main <- c(main, cmv_harman(cx, intersect(r$latents, names(st$comps)), short = TRUE))
    if (an %in% c("scale", "bg", "desc", "efa", "cfa", "cmv")) return(main)
    # 研究架構圖（最前面）與結果圖（最後面）
    fms <- st$models[[model_key(an)]] %||% list(); s <- st$spec
    if (an %in% c("lm", "logit", "ologit") && length(s$dv) && length(c(s$ctrl, s$iv)) && !(length(fms) && identical(fms[[length(fms)]], s))) fms <- c(fms, list(s))
    fw <- tryCatch(fw_figures(an, r, fms, cx, ao, main), error = function(e) { message("[研究架構圖] ", conditionMessage(e)); NULL })
    if (!is.null(fw)) main <- fw$main
    used <- unique(unlist(r[setdiff(names(r), c("cluster", "grp", "iv_steps"))]))
    if (an %in% c("lm", "logit", "ologit", "sem", "pls", "gsem")) used <- unique(c(used, unlist(lapply(st$models[[model_key(an)]], spec_vars))))
    extra <- list()
    if (isTRUE(st$inc_scale)) {
      cu <- intersect(used, names(st$comps))
      if (length(cu)) extra <- c(extra, scale_tables(cx, cu, items = FALSE))
    }
    if (isTRUE(st$inc_cmv)) {
      cu <- intersect(used, names(st$comps))
      if (length(cu)) extra <- c(extra, cmv_harman(cx, cu, short = TRUE))
    }
    catv <- switch(an, ttest = r$groups, anova = r$group, chisq = c(r$rows, r$col),
                   anova2 = c(r$a, r$b), ancova = r$groups, rmanova = r$group,
                   lm = , logit = , ologit = , mlogit = , med = , mod = , sem = , pls = , gsem = , hlm = , hlogit = Filter(function(v) !identical(cx$vtype[[v]], "cont"), used), character())
    d1 <- list(); d2 <- list()
    if (an %in% REG_LIKE) {
      # 控制變項只放在樣本背景表；自變項、中介、調節與依變項放在描述性統計表與相關矩陣
      sp <- c(if (an %in% REG_AN) st$models[[an]], list(r))
      act <- unique(unlist(lapply(sp, function(x) c(x$dv, x$iv, x$med, x$mod))))
      ctrlv <- c(setdiff(intersect(used, unlist(lapply(sp, `[[`, "ctrl"))), act), setdiff(intersect(used, r$group), act))
      dvv <- unique(unlist(lapply(sp, `[[`, "dv"))); vv <- setdiff(used, ctrlv); vv <- c(setdiff(vv, dvv), intersect(vv, dvv))
      # 分析時以數值處理的變項一律列平均數、標準差
      catv <- setdiff(catv, switch(an, lm = , hlm = , sem = , pls = dvv, med = c(dvv, r$iv, r$med), mod = c(dvv, r$iv), character()))
      contv <- setdiff(vv, catv)
      if (isTRUE(st$inc_desc)) { d1 <- ivdv_table(vv, cx, cats = intersect(vv, catv)); d2 <- bg_table(ctrlv, cx, cont = Filter(function(v) bg_is_cont(v, cx), ctrlv)) }
    } else {
      contv <- if (an == "chisq") character() else setdiff(used, catv)
      if (isTRUE(st$inc_desc)) { d1 <- ivdv_table(contv, cx, title = T_("各變項敘述統計分析")); d2 <- bg_table(catv, cx) }
    }
    # 相關矩陣：連續變項至少 2 個時附加（不含控制變項）
    cor_tab <- if (isTRUE(st$inc_cor) && length(contv) >= 2) cor_table(contv, cx, missing = st$aopts$cor_missing %||% "pairwise") else list()
    extra <- c(d1, extra, d2, cor_tab)
    c(fw$pre, extra, main, fw$post)
  }
  # 計算較久的分析：按「開始估計」才計算，不會每拖一個變項就重算
  is_slow <- function(st) st$an %in% c("sem", "pls", "gsem", "hlm", "hlogit", "psm", "lca", "plogit", "clpm", "growth", "dpanel") ||
    (st$an == "trend" && isTRUE(st$aopts$tr_ccrem)) ||
    (isTRUE(st$aopts$mi_on) && st$an %in% MI_ANALYSES) ||
    (st$an == "med" && any(c("boot", "causal") %in% st$aopts$med_methods)) ||
    (st$an == "cmv" && any(c("cfa", "ulmc") %in% (st$aopts$cmv_methods %||% CMV_METHODS)))
  est <- reactiveValues(state = NULL, dat = NULL, tabs = NULL)
  est_fresh <- function(st) !is.null(est$state) && identical(est$state, st) && identical(est$dat, rv$dat)
  run_estimate <- function(st) {
    msg <- switch(st$an, pls = "正在估計 PLS-SEM（Bootstrap 需要十幾秒）…", gsem = "正在估計 GSEM（模型大時需要一分鐘以上）…",
                  sem = "正在估計 CB-SEM…", med = "正在計算 Bootstrap／因果中介分析…", cmv = "正在進行共同方法變異檢定（驗證性因素分析）…",
                  psm = "正在進行傾向分數配對與敏感度分析（需要十幾秒）…", trend = "正在估計跨分類隨機效果模型…", plogit = "正在估計類別依變項的追蹤資料迴歸（人數多時需要十幾秒）…", clpm = "正在估計交叉延宕模型…", growth = "正在估計成長曲線模型…", dpanel = "正在估計動態追蹤資料模型…", hlm = , hlogit = "正在估計多層次模型…", lca = "正在估計潛在類別模型（每個類別數 20 組起始值，需要十幾秒）…",
                  "正在進行多重插補（第一次需要十幾秒）…")
    tabs <- withProgress(message = msg, detail = "請稍候，完成後表格會自動出現。", value = .15,
                         tryCatch(compute_tables(st), error = function(e) e))
    est$state <- st; est$dat <- rv$dat; est$tabs <- tabs
    tabs
  }
  observeEvent(input$run_est, { req(rv$dat); run_estimate(snap_state()) })
  current_tables <- reactive({
    req(rv$dat); st <- snap_state()
    if (!is_slow(st)) return(compute_tables(st))
    if (est_fresh(st)) { if (inherits(est$tabs, "error")) stop(conditionMessage(est$tabs)); est$tabs } else list()
  })

  # 英文表格：還沒有英文名稱的變項（暫用代號）
  en_missing <- function(st) {
    used <- unique(c(unlist(st$r), unlist(lapply(st$models[[model_key(st$an)]], spec_vars))))
    used <- unique(c(used, unlist(st$comps[intersect(used, names(st$comps))])))
    if (st$an == "scale") used <- unique(c(names(st$comps), unlist(st$comps)))
    setdiff(used[nzchar(used)], names(rv$en$label))
  }
  observeEvent(input$lang, ignoreInit = TRUE, {
    # 報告裡的表格也改用新的語言（下載報告或回到分析模式時重新計算）
    if (length(rv$rep_items)) {
      rv$rep_items <- lapply(rv$rep_items, function(it) { it$state$opts$lang <- input$lang; it })
      rv$report_dirty <- TRUE
    }
  })
  output$results <- renderUI({
    if (is.null(rv$dat)) return(NULL)
    st <- snap_state()
    if (identical(st$opts$lang, "en")) {
      miss <- en_missing(st)
      hint <- if (length(miss)) div(class = "hint en-hint", icon("language"),
        sprintf("英文表格：%d 個變項還沒有英文名稱，暫用變項代號（%s%s）。雙擊左邊清單的變項即可填寫英文名稱與選項的英文。",
                length(miss), paste(utils::head(miss, 8), collapse = "、"), if (length(miss) > 8) "…" else ""))
      return(tagList(hint, results_body(st)))
    }
    results_body(st)
  })
  results_body <- function(st) {
    if (is_slow(st)) {
      fresh <- est_fresh(st)
      old <- !fresh && !is.null(est$state) && identical(est$state$an, st$an) && length(est$tabs) && !inherits(est$tabs, "error")
      bar <- div(class = paste("est-bar", if (fresh) "done" else "todo"),
        actionButton("run_est", if (fresh) "重新估計" else "開始估計", icon = icon("play"), class = if (fresh) "btn-sm" else "btn-sm btn-primary"),
        span(class = "est-msg", if (fresh) "已依目前的設定估計完成。"
             else if (old) "設定已變更，下方是上次估計的結果；按「開始估計」更新。"
             else "這個分析計算較久，設定好變項與路徑後按「開始估計」。"))
      if (fresh && inherits(est$tabs, "error")) return(tagList(bar, div(class = "err", "分析時發生問題：", conditionMessage(est$tabs))))
      tabs <- if (fresh || old) est$tabs else list()
      return(tagList(bar, if (length(tabs)) div(class = if (old) "est-stale", items_html(tabs))))
    }
    tabs <- tryCatch(current_tables(), error = function(e) e)
    if (inherits(tabs, "error")) return(div(class = "err", "分析時發生問題：", conditionMessage(tabs)))
    if (!length(tabs)) return(div(class = "hint box", if (input$analysis == "scale") "先在中間欄建立合併變項，鑑別度與信效度表格就會出現在這裡。" else "把變項拖進「變項角色」的格子，表格就會出現在這裡。"))
    items_html(tabs)
  }

  # ---------------- 報告與下載 ----------------
  # rv$rep_items：每次「加入報告」存一組 list(state = 分析設定, tabs = 表格)；rv$report：全部表格依序排好
  sync_report <- function() rv$report <- unlist(lapply(rv$rep_items, `[[`, "tabs"), recursive = FALSE)
  observeEvent(input$add_report, {
    st <- snap_state()
    tabs <- if (is_slow(st)) { if (est_fresh(st)) est$tabs else run_estimate(st) }
            else tryCatch(compute_tables(st), error = function(e) list())
    if (inherits(tabs, "error")) tabs <- list()
    if (!length(tabs)) { showNotification("目前沒有表格可以加入。", type = "warning"); return() }
    rv$rep_items <- c(rv$rep_items, list(list(state = st, tabs = tabs))); sync_report()
    showNotification(sprintf("已加入 %s，報告共 %s。", items_count(tabs), items_count(rv$report)))
  })
  observeEvent(input$clear_report, { rv$rep_items <- list(); rv$report <- list() })
  # 清理步驟改變後，報告裡的表格用清理後的資料重新計算（回到分析模式或下載報告時）
  recompute_report <- function() {
    if (!isTRUE(rv$report_dirty)) return()
    rv$report_dirty <- FALSE
    items <- rv$rep_items
    if (!length(items)) return()
    bad <- 0
    withProgress(message = "清理步驟已變更，正在重新計算報告中的表格…", value = 0, {
      for (i in seq_along(items)) {
        t2 <- tryCatch(compute_tables(items[[i]]$state), error = function(e) NULL)
        if (length(t2)) items[[i]]$tabs <- t2 else bad <- bad + 1
        incProgress(1 / length(items))
      }
    })
    rv$rep_items <- items; sync_report()
    showNotification(paste0(sprintf("報告中的 %s 已依清理後的資料重新計算。", items_count(rv$report)),
                            if (bad) sprintf("有 %d 組無法重新計算，保留原本的表格。", bad) else ""),
                     type = if (bad) "warning" else "message", duration = 6)
  }
  observeEvent(input$mode, if (identical(input$mode, "analysis")) recompute_report())
  output$report_info <- renderUI({
    n <- length(rv$report)
    div(class = "hint", if (n) sprintf("報告目前有 %s，匯出時會依加入順序重新編號；儲存專案時報告也會一起存。", items_count(rv$report))
                        else "「加入報告」可以把多次分析的表格集合成一份 Word 檔。")
  })
  # Word 最前面的「資料處理」一節
  clean_paras <- function() {
    if (is.null(rv$clean) || !length(rv$steps)) return(character())
    tryCatch(clean_report_paras(rv$raw_dat, rv$raw_meta, rv$steps, rv$clean), error = function(e) character())
  }
  output$dl_current <- downloadHandler(
    filename = function() sprintf("分析結果_%s.docx", format(Sys.time(), "%Y%m%d_%H%M")),
    content = function(file) {
      st <- snap_state()
      tabs <- if (is_slow(st) && !est_fresh(st)) run_estimate(st) else current_tables()
      write_docx(if (inherits(tabs, "error")) list() else tabs, file, preface = if (identical(input$lang, "en")) character() else clean_paras(), writeup = !isFALSE(input$wu_docx))
    })
  output$dl_report <- downloadHandler(
    filename = function() sprintf("分析報告_%s.docx", format(Sys.time(), "%Y%m%d_%H%M")),
    content = function(file) {
      recompute_report()
      write_docx(if (length(rv$report)) rv$report else current_tables(), file, preface = if (identical(input$lang, "en")) character() else clean_paras(), writeup = !isFALSE(input$wu_docx))
    })

  # ---------------- 請 ChatGPT 寫分析段落（R/ai_write.R） ----------------
  ai <- reactiveValues(text = NULL, err = NULL, cfg = NULL)
  ai_settings_ui <- function(cfg) {
    tags$details(class = "ai-set", open = if (!nzchar(cfg$key)) NA,
      tags$summary(icon("key"), " API 設定", if (nzchar(cfg$key)) span(class = "hint", sprintf("（金鑰已設定：%s%s；模型：%s）", ai_key_mask(cfg$key),
                                                                     if (identical(cfg$src, "env")) "，來自環境變數 OPENAI_API_KEY" else "", cfg$model))),
      div(class = "hint", "到 OpenAI 網站（platform.openai.com）的 API keys 建立金鑰後貼在這裡。金鑰只存在這台電腦，使用費用由 OpenAI 依您的帳戶計算。"),
      passwordInput("ai_key", "API 金鑰", "", width = "100%", placeholder = if (nzchar(cfg$key)) "已設定；要換新的金鑰才需要再貼" else "sk-…"),
      div(class = "ai-row",
        textInput("ai_model", "模型", cfg$model, width = "200px"),
        textInput("ai_base", "API 網址（一般不用改）", cfg$base_url, width = "100%")),
      actionButton("ai_save", "儲存設定", icon = icon("floppy-disk"), class = "btn-sm"),
      if (identical(cfg$src, "file")) actionButton("ai_forget", "刪除已存的金鑰", class = "btn-sm btn-link"))
  }
  observeEvent(input$ai_open, {
    req(rv$dat)
    ai$text <- NULL; ai$err <- NULL; ai$cfg <- ai_cfg_load()
    nrep <- length(rv$report)
    showModal(modalDialog(title = tagList(icon("robot"), " 請 ChatGPT 幫我寫分析段落"), size = "l", easyClose = TRUE,
      div(class = "hint box", icon("shield-halved"), " 只會送出表格的標題、表頭、統計數字與註解，不會送出原始資料。",
          "ChatGPT 寫的段落可能有錯誤或過度推論，請逐句對照表格確認後再使用。"),
      if (nrep) radioButtons("ai_scope", "要寫哪些表格", c(setNames("current", "目前的表格"),
                                                         setNames("report", sprintf("報告中的全部表格（%s）", items_count(rv$report)))), "current", inline = TRUE),
      textAreaInput("ai_hyp", "研究問題或假設（選填）", "", width = "100%", rows = 3,
                    placeholder = "例如：H1 政府信任對工作滿意有正向預測力。填了會說明假設是否獲得支持。"),
      div(class = "hint", "寫作語氣依「表格選項」裡的「寫法範例：迴歸類的用語」；英文表格會寫成英文段落。"),
      uiOutput("ai_settings"),
      uiOutput("ai_result"),
      footer = tagList(modalButton("關閉"),
                       actionButton("ai_go", "開始撰寫", icon = icon("pen-nib"), class = "btn-primary"))))
  })
  output$ai_settings <- renderUI({ req(ai$cfg); ai_settings_ui(ai$cfg) })
  observeEvent(input$ai_save, {
    ai$cfg <- tryCatch(ai_cfg_save(input$ai_key, input$ai_model, input$ai_base), error = function(e) {
      showNotification(paste("設定無法儲存：", conditionMessage(e)), type = "error"); ai$cfg })
    showNotification("API 設定已儲存。")
  })
  observeEvent(input$ai_forget, { ai_cfg_clear_key(); ai$cfg <- ai_cfg_load(); showNotification("已刪除這台電腦上存的金鑰。") })
  observeEvent(input$ai_go, {
    # 還沒按「儲存設定」就直接撰寫時，用畫面上填的設定（金鑰有填才存）
    cfg <- ai$cfg %||% ai_cfg_load()
    if (nzchar(trimws(input$ai_key %||% ""))) cfg <- ai$cfg <- ai_cfg_save(input$ai_key, input$ai_model, input$ai_base)
    else { if (nzchar(trimws(input$ai_model %||% ""))) cfg$model <- trimws(input$ai_model)
           if (nzchar(trimws(input$ai_base %||% ""))) cfg$base_url <- sub("/+$", "", trimws(input$ai_base)) }
    tabs <- if (identical(input$ai_scope, "report") && length(rv$report)) { recompute_report(); rv$report } else {
      st <- snap_state()
      t0 <- if (is_slow(st)) { if (est_fresh(st)) est$tabs else list() } else tryCatch(current_tables(), error = function(e) list())
      if (inherits(t0, "error")) list() else t0
    }
    tabs <- Filter(Negate(is_fig), tabs)
    if (!length(tabs)) { ai$text <- NULL; ai$err <- "目前沒有表格可以寫。請先完成分析（需要按「開始估計」的分析要先估計）。"; return() }
    en <- identical(tabs[[1]]$lang, "en")
    pr <- ai_prompt(tabs, input$ai_hyp, input$wu_verb %||% "predict", en)
    ai$err <- NULL; ai$text <- NULL
    withProgress(message = "ChatGPT 撰寫中，通常需要 10–60 秒…", value = 0.3, {
      r <- tryCatch(ai_call(cfg, pr), error = function(e) e)
    })
    if (inherits(r, "error")) ai$err <- conditionMessage(r) else ai$text <- r
  })
  output$ai_result <- renderUI({
    if (!is.null(ai$err)) return(div(class = "err", icon("triangle-exclamation"), " ", ai$err))
    if (is.null(ai$text)) return(NULL)
    paras <- strsplit(ai$text, "\n\\s*\n|\n")[[1]]; paras <- paras[nzchar(trimws(paras))]
    div(class = "ai-out",
      div(class = "ai-out-head", strong("ChatGPT 寫的段落（請對照表格確認）"),
        tags$button(type = "button", class = "btn btn-sm btn-default",
          onclick = paste0("var t=document.getElementById('ai_out_body').innerText,b=this;",
            "var fb=function(){var a=document.createElement('textarea');a.value=t;document.body.appendChild(a);a.select();document.execCommand('copy');a.remove();};",
            "try{navigator.clipboard.writeText(t).catch(fb);}catch(e){fb();}",
            "b.textContent='✓ 已複製';setTimeout(function(){b.textContent='複製全部'},1200);"), "複製全部")),
      div(id = "ai_out_body", class = "ai-out-body", lapply(paras, function(p) tags$p(p))))
  })

  # 分析紀錄：報告裡的每個分析（報告是空的時候用目前的分析）
  output$dl_log <- downloadHandler(
    filename = function() sprintf("分析紀錄_%s.docx", format(Sys.time(), "%Y%m%d_%H%M")),
    content = function(file) {
      its <- if (length(rv$rep_items)) rv$rep_items else {
        st <- snap_state(); tb <- tryCatch(isolate(current_tables()), error = function(e) list())
        list(list(state = st, tabs = tb)) }
      items <- lapply(its, function(it) {
        st <- it$state
        list(st = st, label = names(ANALYSES)[match(st$an, ANALYSES)] %||% st$an,
             roles = lapply(ROLES[[st$an]] %||% list(), function(rl) list(title = rl$title, vars = if (st$an %in% REG_AN && grepl("^iv", rl$id) && length(st$r$iv_steps)) {
               k <- rl$step %||% 1; if (k <= length(st$r$iv_steps)) st$r$iv_steps[[k]] } else st$r[[rl$id]])),
             tables = vapply(it$tabs %||% list(), function(x) x$title %||% "", ""))
      })
      d <- rv$raw_dat
      write_log_docx(file, list(fname = rv$fname, n = if (is.null(d)) 0L else nrow(d), p = if (is.null(d)) 0L else ncol(d), weight = input$weight %||% "",
                                clean = clean_paras(), comps = rv$comps, clusters = rv$clusters, mi = rv$aopts, meta = meta_full()), items)
    })

  # ---------------- 清理模式 ----------------
  clean_server(input, output, session, rv, list(rebuild = rebuild, meta_full = meta_full, dat_full = dat_full,
                                                base_checks = base_checks, vt_tag = vt_tag, cur_mlevel = cur_mlevel,
                                                rename_var = rename_var))
}

shinyApp(ui, server)
