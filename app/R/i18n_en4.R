# 英文對照（四）：共同方法變異檢定
EN_DICT <- c(get0("EN_DICT", ifnotfound = character()),
  "Harman 單因子檢定" = "Harman's Single-Factor Test",
  "至少需要 3 個題目。" = "At least 3 items are required.",
  "有題目的變異數為 0。" = "Some items have zero variance.",
  "第一因子解釋變異量達 50% 以上，可能有共同方法變異" = "First factor explains 50% or more; common method variance may be present",
  "低於 50%，共同方法變異應不嚴重" = "Below 50%; common method variance is unlikely to be serious",
  "題目數" = "Number of items",
  "有效樣本數" = "Valid sample size",
  "特徵值大於 1 的因子數" = "Factors with eigenvalues greater than 1",
  "第一因子特徵值" = "Eigenvalue of the first factor",
  "第一因子解釋變異量（%）" = "Variance explained by the first factor (%)",
  "特徵值大於 1 的因子累積解釋變異量（%）" = "Cumulative variance explained by factors with eigenvalues > 1 (%)",
  "第一因子占已萃取變異的比例（%）" = "First factor's share of the extracted variance (%)",
  "寫法範例：本研究採 Harman 單因子檢定（Podsakoff et al., 2003），將 %d 個題項納入未轉軸之主成分分析，共萃取 %d 個特徵值大於 1 的因子，第一個因子解釋 %s%% 的總變異量，%s Podsakoff 等人（2003）建議的 50%%，%s。" =
    "Example write-up: Harman's single-factor test (Podsakoff et al., 2003) was conducted by entering all %d items into an unrotated principal component analysis. %d factors with eigenvalues greater than 1 emerged, and the first factor accounted for %s%% of the total variance, %s the 50%% threshold suggested by Podsakoff et al. (2003), %s.",
  "低於" = "below",
  "高於" = "above",
  "顯示本研究共同方法變異的問題並不嚴重" = "suggesting that common method variance is not a serious concern in this study",
  "顯示可能存在共同方法變異，需以其他方法進一步檢驗" = "suggesting possible common method variance that should be examined with other methods",
  "將所有題目納入未轉軸的主成分分析；若只萃取出一個因子，或第一個因子解釋大部分變異（一般以 50% 為標準，Podsakoff et al., 2003），表示可能有共同方法變異。" =
    "All items were entered into an unrotated principal component analysis; common method variance may be present if a single factor emerges or the first factor accounts for most of the variance (commonly 50%; Podsakoff et al., 2003).",
  "Harman 單因子檢定只能偵測、無法排除共同方法變異，且受題數影響（彭台光等，2006）；Fuller 等人（2016）的模擬發現，共同方法變異需達約 70% 才會明顯膨脹相關，宜搭配其他方法並審慎說明（George & Pandey, 2017）。" =
    "Harman's test can only detect, not rule out, common method variance and is sensitive to the number of items (Peng et al., 2006); simulations by Fuller et al. (2016) showed that common method variance must reach about 70% before correlations are noticeably inflated, so the test should be combined with other methods and reported with caution (George & Pandey, 2017).",
  "本檢定未使用加權。" = "This test is unweighted.",
  "項目" = "Item",
  "驗證性因素分析之模型比較（共同方法變異）" = "Confirmatory Factor Analysis Model Comparison (Common Method Variance)",
  "至少需要 2 個題數 2 題以上的合併變項。" = "At least 2 composite variables with 2 or more items each are required.",
  "假設模型（%d 因子）" = "Hypothesized model (%d factors)",
  "%d 因子模型（合併%s與%s）" = "%d-factor model (%s and %s combined)",
  "單因子模型（所有題目負荷於同一因子）" = "Single-factor model (all items load on one factor)",
  "無法估計" = "Could not be estimated",
  "寫法範例：本研究以驗證性因素分析比較假設的 %d 因子模型與單因子模型，單因子模型的適配度（CFI = %s、RMSEA = %s）明顯較假設模型（CFI = %s、RMSEA = %s）差，%s，顯示各構念可以區分，共同方法變異應不致嚴重影響研究結果。" =
    "Example write-up: Confirmatory factor analysis was used to compare the hypothesized %d-factor model with a single-factor model. The single-factor model fit markedly worse (CFI = %s, RMSEA = %s) than the hypothesized model (CFI = %s, RMSEA = %s), and %s, indicating that the constructs are distinct and that common method variance is unlikely to seriously affect the results.",
  "卡方差異檢定達顯著" = "the chi-square difference test was significant",
  "各模型與假設模型比較；Δχ² 為卡方差異檢定（MLR 時為校正後的值）。若單因子模型的適配度明顯較差，表示各構念可以區分，共同方法變異不致主導資料（Podsakoff et al., 2003）。" =
    "Each model is compared with the hypothesized model; Δχ² is the chi-square difference test (scaled under MLR). A markedly worse fit for the single-factor model indicates that the constructs are distinct and that common method variance does not dominate the data (Podsakoff et al., 2003).",
  "單因子模型的適配度沒有比假設模型差，可能有嚴重的共同方法變異，或構念區別效度不足。" =
    "The single-factor model did not fit worse than the hypothesized model, which suggests serious common method variance or insufficient discriminant validity.",
  "估計方法為%s。" = "Estimation method: %s.",
  "未測潛在方法因子檢定" = "Unmeasured Latent Method Construct Test",
  "加入方法因子的模型無法估計（未測潛在方法因子模型常有識別或收斂問題）：" =
    "The model with a method factor could not be estimated (unmeasured latent method factor models often have identification or convergence problems):",
  "理論模型" = "Theoretical model",
  "理論模型＋方法因子" = "Theoretical model + method factor",
  "寫法範例：本研究加入一個未測潛在方法因子（Podsakoff et al., 2003），讓所有題項同時負荷於所屬構念與方法因子。加入方法因子後，CFI 由 %s 變為 %s（ΔCFI = %s）、RMSEA 由 %s 變為 %s；方法因子平均解釋各題 %s%% 的變異，%d 個題項的方法因子負荷量大於 .50，%s。" =
    "Example write-up: An unmeasured latent method factor was added (Podsakoff et al., 2003), with every item loading on both its construct and the method factor. After adding the method factor, CFI changed from %s to %s (ΔCFI = %s) and RMSEA from %s to %s; the method factor explained on average %s%% of the item variance, and %d items had method-factor loadings above .50, %s.",
  "顯示可能存在共同方法變異" = "suggesting possible common method variance",
  "顯示共同方法變異並不嚴重" = "suggesting that common method variance is not serious",
  "方法因子沒有自己的題目，所有題目同時負荷於所屬構念與方法因子；方法因子與各構念的相關固定為 0（Williams & Anderson, 1994）。" =
    "The method factor has no indicators of its own; every item loads on both its construct and the method factor, and the correlations between the method factor and the constructs are fixed at 0 (Williams & Anderson, 1994).",
  "方法因子負荷量自由估計時模型無法收斂或出現不合理解，因此將各題的方法因子負荷量設為相等（未標準化）。" =
    "Because the model with freely estimated method-factor loadings did not converge or yielded an improper solution, the (unstandardized) method-factor loadings were constrained to be equal.",
  "只有 2 個構念時，方法因子與構念間的相關不易區分，結果宜保守解讀。" =
    "With only 2 constructs, the method factor is hard to separate from the correlation between the constructs, so the results should be interpreted cautiously.",
  "加入方法因子的模型出現不合理解（如變異數為負值或標準化負荷量大於 1），無法據以估計方法變異；常見原因是構念太少，或題目中有未設定的遺漏值代碼（如 98、99）。建議改看其他檢定方法。" =
    "The model with the method factor yielded an improper solution (e.g., negative variances or standardized loadings above 1), so method variance could not be estimated; common causes are too few constructs or undeclared missing-value codes (e.g., 98, 99) in the items. Rely on the other tests instead.",
  "方法因子平均解釋各題 %s%% 的變異（Williams 等人〔1989〕回顧的中位數約 25%%）；%d 個題目的方法因子標準化負荷量大於 .50。" =
    "The method factor explained on average %s%% of the item variance (the median in the review by Williams et al. [1989] was about 25%%); %d items had standardized method-factor loadings above .50.",
  "判斷：加入方法因子後適配度大幅改善（ΔCFI > .05）或方法變異達 25% 以上，表示可能有共同方法變異；宜再比較加入方法因子前後的結構路徑是否改變。" =
    "Criteria: a substantial improvement in fit after adding the method factor (ΔCFI > .05) or method variance of 25% or more suggests common method variance; structural paths with and without the method factor should also be compared.",
  "加入方法因子前後的標準化負荷量" = "Standardized Loadings With and Without the Method Factor",
  "構念負荷量（無方法因子）" = "Construct loading (no method factor)",
  "構念負荷量（有方法因子）" = "Construct loading (with method factor)",
  "方法因子負荷量" = "Method-factor loading",
  "a 方法因子負荷量大於 .50，該題可能受方法效果影響。" = "a Method-factor loading above .50; the item may be affected by method effects.",
  "加入方法因子後構念負荷量明顯下降的題目，其變異有較大比例來自方法效果。" =
    "Items whose construct loadings drop markedly after adding the method factor derive a larger share of their variance from method effects.",
  "記號變數法之相關係數校正" = "Marker-Variable Adjustment of Correlations",
  "至少需要 2 個研究變項。" = "At least 2 study variables are required.",
  "寫法範例：本研究以「%s」作為記號變數（Lindell & Whitney, 2001），其與各研究變項的最小正相關為 %s，以此校正研究變項間的相關係數後，%s，顯示共同方法變異未對研究結果造成實質影響。" =
    "Example write-up: “%s” was used as the marker variable (Lindell & Whitney, 2001). Its smallest positive correlation with the study variables was %s. After adjusting the correlations among the study variables accordingly, %s, indicating that common method variance did not substantively affect the results.",
  "各相關係數的顯著性均未改變" = "the significance of all correlations remained unchanged",
  "有 %d 組相關係數的顯著性改變" = "the significance of %d correlations changed",
  "變項配對" = "Variable pair",
  "原始相關 <i>r</i>" = "Original <i>r</i>",
  "校正後相關 <i>r</i>A" = "Adjusted <i>r</i>A",
  "記號變數：%s（<i>N</i> = %d）。記號變數應與研究變項在理論上無關；其與研究變項的相關：%s。" =
    "Marker variable: %s (<i>N</i> = %d). The marker should be theoretically unrelated to the study variables; its correlations with them: %s.",
  "以記號變數與研究變項的最小正相關（<i>r</i>M = %s）作為共同方法變異的估計，校正後相關 <i>r</i>A = (<i>r</i> − <i>r</i>M)／(1 − <i>r</i>M)（Lindell & Whitney, 2001）。" =
    "The smallest positive correlation between the marker and the study variables (<i>r</i>M = %s) was used as the estimate of common method variance; adjusted correlation <i>r</i>A = (<i>r</i> − <i>r</i>M) / (1 − <i>r</i>M) (Lindell & Whitney, 2001).",
  "有 %d 組相關係數校正後顯著性改變，可能受共同方法變異影響。" =
    "The significance of %d correlations changed after adjustment, which may reflect common method variance.",
  "校正後各相關係數的顯著性均未改變，共同方法變異應未造成實質影響。" =
    "The significance of all correlations was unchanged after adjustment; common method variance is unlikely to have had a substantive effect.",
  "請把一個理論上與研究變項無關的變項拖進「記號變數」格子。" =
    "Drag a variable that is theoretically unrelated to the study variables into the “marker variable” box.",
  "事前預防措施（如匿名填答、不揭露研究目的與構念名稱、題項隨機或交錯配置、加入反向題、自變項與依變項分兩階段或由不同來源蒐集）也宜在研究方法中說明（Podsakoff et al., 2003；彭台光等，2006）。" =
    "Procedural remedies (e.g., anonymous responses, not revealing the study purpose or construct names, randomizing or interleaving items, including reverse-worded items, and collecting predictors and outcomes at different times or from different sources) should also be described in the methods section (Podsakoff et al., 2003; Peng et al., 2006).",
  "可能有共同方法變異" = "Possible common method variance",
  "通過" = "Passed",
  "寫法範例：本研究依 Kock（2015）的完全共線性檢定，以每個構面分數對其他所有構面分數迴歸，各構面的 VIF 介於 %s 至 %s，%s 3.3 的標準，%s。" =
    "Example write-up: Following Kock's (2015) full collinearity test, each construct score was regressed on all other construct scores. The VIFs ranged from %s to %s, %s the 3.3 threshold, %s.",
  "有構面超過" = "with some exceeding",
  "皆低於" = "all below",
  "顯示模型沒有共同方法變異的問題" = "indicating that the model is free of common method bias",
  "完全共線性檢定（共同方法變異）" = "Full Collinearity Test (Common Method Variance)",
  "每個構面分數對其他所有構面分數迴歸所得的 VIF；所有 VIF 小於 3.3 表示模型沒有共同方法變異的問題（Kock, 2015）。" =
    "VIFs obtained by regressing each construct score on all other construct scores; all VIFs below 3.3 indicate that the model is free of common method bias (Kock, 2015)."
)
