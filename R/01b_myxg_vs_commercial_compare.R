# ==============================================================================
# R/01b_myxg_vs_commercial_compare.R
# 第 1b 步：自建透明 My_xG (M5 11 折留一赛季样本外) vs 商业 Understat xG 专项对比
#
# 输出表格：
#   output/tables/01g_myxg_vs_commercial_metrics.csv
#   output/tables/01h_myxg_vs_commercial_players.csv
# 输出图表（220 dpi）：
#   output/figures/fig03b_myxg_vs_commercial_xg.png
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(ggrepel)
})

source("R/helpers.R")
ensure_project_dirs()

MIN_CAREER_SHOTS_US <- 150L
AUTO_EXTREME_TOP_K  <- 2L

US_STAR_ID_MAP <- c(
  "8260"  = "Erling Haaland",
  "3423"  = "Kylian Mbappé",
  "2097"  = "Lionel Messi",
  "2371"  = "Cristiano Ronaldo",
  "227"   = "Robert Lewandowski",
  "647"   = "Harry Kane",
  "2370"  = "Karim Benzema",
  "2098"  = "Luis Suárez",
  "2099"  = "Neymar",
  "3294"  = "Edinson Cavani",
  "5322"  = "Victor Osimhen",
  "10720" = "Darwin Núñez",
  "65"    = "Timo Werner"
)

cat("=== [Step 1b] 开始自建 My_xG vs 商业 Understat xG 专项对比 ===\n")
stopifnot(file.exists("cache/understat_shots_with_myxg.rds"))

us_np <- readRDS("cache/understat_shots_with_myxg.rds")
us_cmp <- us_np[!is.na(my_xg) & !is.na(xG)]
stopifnot(nrow(us_cmp) > 0L)

# ------------------------------------------------------------------------------
# 1. 逐射门层面拟合优度与一致性指标对比
# ------------------------------------------------------------------------------
shot_r_pearson  <- cor(us_cmp$my_xg, us_cmp$xG, method = "pearson")
shot_r_spearman <- cor(us_cmp$my_xg, us_cmp$xG, method = "spearman")
shot_mae        <- mean(abs(us_cmp$my_xg - us_cmp$xG))
shot_rmse       <- sqrt(mean((us_cmp$my_xg - us_cmp$xG)^2))

metrics_tbl <- data.table(
  model = c("自建透明 My_xG (M5, 11折LOSO-CV)", "商业 Understat 原生 xG"),
  n_shots = nrow(us_cmp),
  total_goals = sum(us_cmp$y_goal),
  total_pred_xg = c(sum(us_cmp$my_xg), sum(us_cmp$xG)),
  calib_ratio = c(sum(us_cmp$my_xg) / sum(us_cmp$y_goal), sum(us_cmp$xG) / sum(us_cmp$y_goal)),
  logloss = c(safe_logloss(us_cmp$y_goal, us_cmp$my_xg), safe_logloss(us_cmp$y_goal, us_cmp$xG)),
  brier = c(mean((us_cmp$y_goal - us_cmp$my_xg)^2), mean((us_cmp$y_goal - us_cmp$xG)^2)),
  roc_auc = c(calc_auc_roc(us_cmp$y_goal, us_cmp$my_xg), calc_auc_roc(us_cmp$y_goal, us_cmp$xG)),
  shot_pearson_r_vs_comm = c(shot_r_pearson, 1.0),
  shot_spearman_rho_vs_comm = c(shot_r_spearman, 1.0),
  shot_mae_vs_comm = c(shot_mae, 0.0),
  shot_rmse_vs_comm = c(shot_rmse, 0.0)
)
fwrite(metrics_tbl, "output/tables/01g_myxg_vs_commercial_metrics.csv", bom = TRUE)

# ------------------------------------------------------------------------------
# 2. 球员 11 季累计层面汇总（n >= 150 脚非点球非任意球射门）
# ------------------------------------------------------------------------------
ply_all <- us_cmp[, .(
  shots         = .N,
  goals_np      = sum(y_goal),
  commercial_xg = sum(xG),
  my_xg         = sum(my_xg),
  player_raw    = names(sort(table(player), decreasing = TRUE))[1]
), by = player_id]

ply_all[, display_name := ifelse(
  as.character(player_id) %in% names(US_STAR_ID_MAP),
  US_STAR_ID_MAP[as.character(player_id)],
  ifelse(player_raw == "Luis Suárez", "Luis Suárez (8978)", player_raw)
)]
ply_all[, `:=`(
  diff_my_minus_comm = my_xg - commercial_xg,
  pct_diff_vs_comm   = (my_xg - commercial_xg) / pmax(commercial_xg, 1e-6),
  g_minus_comm       = goals_np - commercial_xg,
  g_minus_myxg       = goals_np - my_xg
)]

ply_bg <- ply_all[shots >= MIN_CAREER_SHOTS_US][order(-commercial_xg)]
fwrite(ply_bg, "output/tables/01h_myxg_vs_commercial_players.csv", bom = TRUE)

# 校验 9 大核心球星均已准确匹配
stopifnot(all(DEFAULT_STARS_FBREF_9 %in% ply_all$display_name))

ply_r <- cor(ply_bg$my_xg, ply_bg$commercial_xg)
ply_mae <- mean(abs(ply_bg$my_xg - ply_bg$commercial_xg))

# ------------------------------------------------------------------------------
# 3. 绘制双联对比图 fig03b_myxg_vs_commercial_xg.png
# ------------------------------------------------------------------------------
ply_tag <- tag_focus_and_extremes(
  ply_bg, x_col = "commercial_xg", y_col = "my_xg",
  focus_vec = unname(US_STAR_ID_MAP), name_col = "display_name",
  top_k = AUTO_EXTREME_TOP_K, mode = "both_pos"
)

ann_txt <- sprintf(
  paste0(
    "逐脚射门层面 (n = %s)\n",
    "• 相关性: r = %.4f (Spearman ρ = %.4f)\n",
    "• 逐脚平均绝对差 MAE = %.4f\n",
    "• 自建 My_xG (LOSO-CV): LogLoss = %.5f | AUC = %.4f\n",
    "• 商业 Understat xG:    LogLoss = %.5f | AUC = %.4f\n",
    "• 球员累计 (>=%d 射, n=%d): r = %.4f | MAE = %.2f 球"
  ),
  format(nrow(us_cmp), big.mark = ","),
  shot_r_pearson, shot_r_spearman, shot_mae,
  metrics_tbl$logloss[1], metrics_tbl$roc_auc[1],
  metrics_tbl$logloss[2], metrics_tbl$roc_auc[2],
  MIN_CAREER_SHOTS_US, nrow(ply_bg), ply_r, ply_mae
)

p_left <- ggplot() +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#475569", linewidth = 0.65)
p_left <- add_highlight_layers(p_left, ply_tag, x_col = "commercial_xg", y_col = "my_xg", nudge_box = 0.48) +
  annotate(
    "label", x = 5, y = max(ply_tag$my_xg, ply_tag$commercial_xg) * 0.99,
    hjust = 0, vjust = 1, family = CN_FONT_FAMILY, size = 2.85,
    fill = "#FFFFFFF2", color = "#1E293B", label.padding = grid::unit(0.4, "lines"),
    label = ann_txt
  ) +
  labs(
    title = sprintf("球员 11 季累计对比：商业 Understat xG vs 自建 My_xG (r = %.4f)", ply_r),
    x = "商业 Understat 原生累计非点球 xG",
    y = "自建透明 My_xG（M5 11折样本外累计）"
  ) +
  theme_book() +
  theme(legend.position = "bottom")

# 右图：9 大核心球星实际非点球进球 vs 商业 Understat xG vs 自建 My_xG 分组条形对比
bar9 <- ply_all[display_name %in% DEFAULT_STARS_FBREF_9]
setorder(bar9, goals_np)
bar9[, star_fac := factor(display_name, levels = display_name)]

m_lvls <- c("自建透明 My_xG (M5)", "商业 Understat xG", "实际非点球进球 (G_np)")
bar_long <- rbindlist(list(
  bar9[, .(star_fac, metric = m_lvls[1], val = my_xg)],
  bar9[, .(star_fac, metric = m_lvls[2], val = commercial_xg)],
  bar9[, .(star_fac, metric = m_lvls[3], val = goals_np)]
))
bar_long[, metric := factor(metric, levels = m_lvls)]

p_right <- ggplot(bar_long, aes(x = star_fac, y = val, fill = metric)) +
  geom_col(position = position_dodge(width = 0.76), width = 0.68, alpha = 0.93) +
  geom_text(
    aes(label = sprintf("%.1f", val)),
    position = position_dodge(width = 0.76), hjust = -0.14,
    size = 2.75, color = "#1E293B", family = CN_FONT_FAMILY
  ) +
  coord_flip() +
  scale_fill_manual(
    name = NULL,
    values = c(
      "实际非点球进球 (G_np)" = "#1E293B",
      "商业 Understat xG"      = PAL_EFF,
      "自建透明 My_xG (M5)"    = PAL_OFF
    ),
    breaks = rev(m_lvls)
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.16))) +
  labs(
    title = "9 位核心球星 11 季总量对照：实际进球 vs 商业 xG vs 自建 My_xG",
    x = NULL,
    y = "2014/15–2024/25 五大联赛非点球非直接任意球累计（球）"
  ) +
  theme_book() +
  theme(
    legend.position    = "bottom",
    panel.grid.major.y = element_blank(),
    axis.text.y        = element_text(face = "bold", size = 9.8, color = "#0F172A")
  )

save_cn_png_pair(
  p_left, p_right, "output/figures/fig03b_myxg_vs_commercial_xg.png",
  width = 15.8, height = 6.9, widths = c(1.02, 1.05),
  main_title = "透明自建 My_xG 与商业 Understat xG 的硬碰硬检验（2014/15–2024/25 全 11 季）",
  main_subtitle = "在完全相同的 470,044 脚五大联赛非点球非直接任意球射门上，比较样本外拟合精度与球员累计估值差异"
)

cat("=== [Step 1b] 完成！已保存 fig03b_myxg_vs_commercial_xg.png 及 01g / 01h 表 ===\n")
