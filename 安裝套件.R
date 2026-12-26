# 第一次使用前執行一次：安裝分析工具需要的 R 套件
pkgs <- c("shiny", "bslib", "sortable", "haven", "survey", "officer", "flextable", "psych", "GPArotation", "mediation", "Rcsdp", "htmltools", "lavaan", "lme4", "lmerTest", "WeMix", "readxl", "ragg", "sandwich", "MatchIt", "rdrobust", "rddensity", "mice")
lib <- Sys.getenv("R_LIBS_USER")
if (!dir.exists(lib)) dir.create(lib, recursive = TRUE)
need <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(need)) {
  install.packages(need, lib = lib, repos = "https://cloud.r-project.org", type = "binary")
}
cat("套件安裝完成：", paste(pkgs, collapse = ", "), "\n")
