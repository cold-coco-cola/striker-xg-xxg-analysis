# ==============================================================================
# R/04_validation_and_reliability.R
# 第 4 步：核心结构检验 —— 宏/微观精确方差贡献拆解 & 防“资源倾斜”全局相关性审计
#
# 说明：按研究聚焦调整，已精简移除跨季信度、转会自然实验与下赛季预测模块。
# 输出表格：output/tables/04_validation_summary.csv
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
})

source("R/helpers.R")
ensure_project_dirs()

# ---------------- 用户可调参数 ----------------
MIN_MINUTES_VAL <- 900  # 宏观质检最低出场分钟门槛

cat("=== [Step 4] 开始精确方差贡献拆解与防资源倾斜全局审计 ===\n")

macro_dt <- readRDS("cache/unified_11yr_decomp_panel.rds")[Min_Playing >= MIN_MINUTES_VAL]
micro_dt <- readRDS("cache/sb1516_micro_decomp.rds")

# ------------------------------------------------------------------------------
# 4A. 精确协方差方差贡献分解（总和严格等于 1.000）
# ------------------------------------------------------------------------------
calc_var_contrib <- function(df, y_col, comp_cols, comp_labels, scope_label) {
  y  <- df[[y_col]]
  vy <- var(y, na.rm = TRUE)
  shares <- vapply(comp_cols, function(cc) cov(df[[cc]], y, use = "complete.obs") / vy, numeric(1))
  sds    <- vapply(comp_cols, function(cc) sd(df[[cc]], na.rm = TRUE), numeric(1))
  stopifnot(abs(sum(shares) - 1.0) < 1e-8)

  data.table(
    section = scope_label,
    item    = comp_labels,
    n       = nrow(df),
    stat_a  = unname(shares),
    stat_b  = unname(sds),
    p_value = NA_real_
  )
}

var_macro <- calc_var_contrib(
  macro_dt, "net_goal_contrib_90",
  c("off_total_90", "on_total_90", "eff_total_90"),
  c("I. 无球产量 (xG_off - xxG_off)/90", "II. 有球产量 (xG_on - xxG_on)/90", "III. 射门效率 (G - xG)/90"),
  "4A_精确方差贡献_主分析11季My_xG"
)

var_micro <- calc_var_contrib(
  micro_dt, "net_goal_contrib_100",
  c("off_total_100", "on_total_100", "eff_total_100"),
  c("I. 无球产量 (xG_off - xxG_off)/100回合", "II. 有球产量 (xG_on - xxG_on)/100回合", "III. 射门效率 (G - xG)/100回合"),
  "4A_精确方差贡献_补充B_StatsBomb回合"
)

# ------------------------------------------------------------------------------
# 4B. 全局“防资源倾斜 / 机会挤出”检验：个人 (S - xShots) vs 队友 (S - xShots)
# ------------------------------------------------------------------------------
audit_usage_conc <- function(df, x_col, y_col, scope_label) {
  sub <- df[!is.na(get(x_col)) & !is.na(get(y_col))]
  xv <- sub[[x_col]]
  yv <- sub[[y_col]]
  ct <- cor.test(xv, yv)
  fit <- lm(yv ~ xv)
  pos_x <- sub[xv > 0]
  data.table(
    section = scope_label,
    item = c(
      "Pearson r (个人超额射门 vs 队友超额射门)",
      "OLS 斜率 (个人每 +1 超额射门对应队友变化)",
      "个人超额>0 样本中：队友同时>=0（协同做大蛋糕占比）",
      "个人超额>0 样本中：队友<0（开火权倾斜信号占比）"
    ),
    n = c(nrow(sub), nrow(sub), nrow(pos_x), nrow(pos_x)),
    stat_a = c(
      unname(ct$estimate),
      unname(coef(fit)[2]),
      mean(pos_x[[y_col]] >= 0),
      mean(pos_x[[y_col]] < 0)
    ),
    stat_b = c(ct$conf.int[1], summary(fit)$r.squared, NA_real_, NA_real_),
    p_value = c(ct$p.value, summary(fit)$coefficients[2, 4], NA_real_, NA_real_)
  )
}

conc_macro_att <- audit_usage_conc(
  macro_dt, "S_excess_90", "teammates_att_S_excess_90",
  "4B_防资源倾斜_宏观其余攻击手对比"
)
conc_macro_all <- audit_usage_conc(
  macro_dt, "S_excess_90", "teammates_all_S_excess_90",
  "4B_防资源倾斜_宏观全队其余球员对比"
)
conc_micro <- audit_usage_conc(
  micro_dt, "S_excess_100", "teammates_onpitch_S_excess_100",
  "4B_防资源倾斜_微观同场在场回合队友对比"
)

out_tbl <- rbindlist(list(var_macro, var_micro, conc_macro_att, conc_macro_all, conc_micro))
fwrite(out_tbl, "output/tables/04_validation_summary.csv", bom = TRUE)
cat("=== [Step 4] 完成！已输出 04_validation_summary.csv ===\n")
