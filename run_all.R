# ==============================================================================
# run_all.R —— 跨平台一键复现全部 R 分析流水线（R/00 -> R/08）
#
# 用法：在项目根目录执行
#   Rscript run_all.R
# ==============================================================================

req_pkgs <- c(
  "data.table", "dplyr", "tidyr", "splines", "jsonlite",
  "ggplot2", "ggrepel", "scales", "stringi"
)
missing_pkgs <- req_pkgs[!vapply(req_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0L) {
  stop(
    "缺少以下 R 包，请先安装后再运行：\n  install.packages(c(",
    paste(sprintf('"%s"', missing_pkgs), collapse = ", "),
    "))"
  )
}

if (!dir.exists("data") || !dir.exists("data/understat_shots")) {
  stop("未检测到 data/ 数据目录，请先运行 `python scripts/download_datasets.py --tier all` 拉取公开数据集。")
}

scripts_order <- c(
  "R/00_prepare_cache.R",
  "R/01_diagnose_xg_and_conversion.R",
  "R/01b_myxg_vs_commercial_compare.R",
  "R/02_xshot_and_goal_decomposition.R",
  "R/03_micro_statsbomb_and_wyscout.R",
  "R/04_validation_and_reliability.R",
  "R/05_skillcorner_boundary_check.R",
  "R/06_player_case_comparison.R",
  "R/07_compare_previous_commercial_plots.R",
  "R/08_inside_vs_outside_box_analysis.R"
)

rscript_bin <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
if (!file.exists(rscript_bin)) rscript_bin <- "Rscript"

t_all <- proc.time()[3]
for (i in seq_along(scripts_order)) {
  sc <- scripts_order[i]
  cat(sprintf("\n[%d/%d] 正在执行 %s ...\n", i, length(scripts_order), sc))
  status <- system2(rscript_bin, args = shQuote(sc))
  if (!identical(status, 0L)) {
    stop(sprintf("脚本 %s 运行失败，退出码: %s", sc, as.character(status)))
  }
}

cat(sprintf("\n=== 全部 10 个脚本执行完成！总耗时 %.1f 秒 ===\n", proc.time()[3] - t_all))
