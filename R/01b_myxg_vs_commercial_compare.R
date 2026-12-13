# ==============================================================================
# R/01b_myxg_vs_commercial_compare.R
# 第 1b 步：参考自建 My_xG (M5 10 折留一赛季样本外) vs 主口径 Understat 原生 xG 专项对比
#
# 输出表格：
#   output/tables/01g_myxg_vs_commercial_metrics.csv
#   output/tables/01h_myxg_vs_commercial_players.csv
# 输出图表（220 dpi）：
#   output/figures/fig03b_myxg_vs_commercial_xg.png
#   output/figures/fig03c_myxg_vs_understat_mechanism.png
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
  "2097"  = "Lionel Messi",
  "2371"  = "Cristiano Ronaldo",
  "227"   = "Robert Lewandowski",
  "647"   = "Harry Kane",
  "2370"  = "Karim Benzema",
  "2098"  = "Luis Suárez",
  "2099"  = "Neymar",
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
  model = c("参考自建 My_xG (M5, 10折LOSO-CV)", "Understat 原生 xG (主口径)"),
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
# 2. 球员 10 季累计层面汇总（n >= 150 脚非点球非任意球射门）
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

# 校验 8 位核心球星均已准确匹配
stopifnot(all(DEFAULT_STARS_FBREF_8 %in% ply_all$display_name))

ply_r <- cor(ply_bg$my_xg, ply_bg$commercial_xg)
ply_mae <- mean(abs(ply_bg$my_xg - ply_bg$commercial_xg))

# ------------------------------------------------------------------------------
# 3. 绘制双联对比图 fig03b_myxg_vs_commercial_xg.png
# ------------------------------------------------------------------------------
ply_ligue1_ids <- ligue1_majority_ids(us_cmp, "player_id", "league_clean")
ply_tag <- tag_focus_and_extremes(
  ply_bg, x_col = "commercial_xg", y_col = "my_xg",
  focus_vec = DEFAULT_STARS_FBREF_8, name_col = "display_name",
  top_k = AUTO_EXTREME_TOP_K, mode = "both_pos",
  exclude_ext_vec = ply_bg[player_id %in% ply_ligue1_ids, display_name]
)

ann_txt <- sprintf(
  "逐脚相关 r = %.4f（MAE = %.4f）\n球员累计 r = %.4f（MAE = %.2f 球）",
  shot_r_pearson, shot_mae, ply_r, ply_mae
)

p_left <- ggplot() +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#475569", linewidth = 0.7)
p_left <- add_highlight_layers(p_left, ply_tag, x_col = "commercial_xg", y_col = "my_xg", nudge_box = 0.50) +
  annotate(
    "label", x = 5, y = max(ply_tag$my_xg, ply_tag$commercial_xg) * 0.99,
    hjust = 0, vjust = 1, family = CN_FONT_FAMILY, size = 3.9,
    fill = "#FFFFFFF2", color = "#1E293B", label.padding = grid::unit(0.42, "lines"),
    label = ann_txt
  ) +
  labs(
    title = "Understat xG vs 参考 My_xG",
    subtitle = sprintf("球员 10 季累计非点球 xG · %s", PERIOD_MAIN),
    caption = "数据来源：understat.com",
    x = "Understat 原生累计 xG",
    y = "参考自建 My_xG（10 折样本外）"
  ) +
  theme_book()

# 8 位核心球星实际非点球进球 vs Understat xG vs 参考 My_xG（圆形头像 + 中文简称）
bar8 <- copy(ply_all[display_name %in% DEFAULT_STARS_FBREF_8])
setorder(bar8, goals_np)
bar8[, row := seq_len(.N)]

bar_long <- rbindlist(list(
  bar8[, .(row = row + 0.24, metric = "实际进球",      val = goals_np)],
  bar8[, .(row = row,        metric = "Understat xG", val = commercial_xg)],
  bar8[, .(row = row - 0.24, metric = "参考 My_xG",    val = my_xg)]
))
bar_long[, metric := factor(metric, levels = c("实际进球", "Understat xG", "参考 My_xG"))]
vmax_3d <- max(bar_long$val)

p_right <- ggplot(bar_long, aes(x = val, y = row, fill = metric)) +
  geom_col(orientation = "y", width = 0.22) +
  geom_text(
    aes(x = val + vmax_3d * 0.015, label = sprintf("%.1f", val)),
    hjust = 0, size = 3.6, color = "#1E293B", family = CN_FONT_FAMILY
  ) +
  scale_fill_manual(
    name = NULL,
    values = c("实际进球" = "#1E293B", "Understat xG" = PAL_EFF, "参考 My_xG" = PAL_OFF)
  ) +
  scale_x_continuous(breaks = pretty(c(0, vmax_3d), n = 5)) +
  labs(
    title = "8 位球星：两套 xG 总量对照",
    subtitle = sprintf("实际非点球进球 vs Understat xG / My_xG · %s", PERIOD_MAIN),
    caption = "数据来源：understat.com",
    x = "10 季累计（球）"
  ) +
  theme_book() +
  star_rows(bar8$display_name, x_limits = c(0, vmax_3d * 1.18))

if (file.exists("output/figures/fig03b_myxg_vs_commercial_xg.png")) {
  unlink("output/figures/fig03b_myxg_vs_commercial_xg.png")
}
save_cn_png(p_left,  "output/figures/fig03c_myxg_vs_understat_players.png")
save_cn_png(p_right, "output/figures/fig03d_myxg_vs_understat_stars.png")

# ------------------------------------------------------------------------------
# 4. 同一逐射样本的距离与原生 xG 概率分组诊断（拆成两张独立单图）
# ------------------------------------------------------------------------------
us_cmp[, dist_bin := cut(dist_m, breaks = c(0, 5.5, 11, 16.5, 22, 30, 120),
                     labels = c("0–5.5m", "5.5–11m", "11–16.5m", "16.5–22m", "22–30m", ">30m"),
                     include.lowest = TRUE)]
db_sum <- us_cmp[, .(
  actual_rate = mean(y_goal),
  comm_xg     = mean(xG),
  my_xg       = mean(my_xg)
), by = dist_bin][order(dist_bin)]

db_long <- melt(db_sum, id.vars = "dist_bin", variable.name = "series", value.name = "prob")
db_long[, series := factor(series, levels = c("actual_rate", "comm_xg", "my_xg"),
                           labels = c("真实进球率", "Understat xG", "参考 My_xG"))]

pd_left <- ggplot(db_long, aes(x = dist_bin, y = prob, fill = series)) +
  geom_col(position = position_dodge(width = 0.74), width = 0.66, alpha = 0.93) +
  geom_text(aes(label = sprintf("%.1f%%", prob * 100)),
            position = position_dodge(width = 0.74), vjust = -0.35, size = 3.5,
            fontface = "bold", family = CN_FONT_FAMILY, color = "#1E293B") +
  scale_fill_manual(name = NULL, values = c(
    "真实进球率"   = "#1E293B",
    "Understat xG" = PAL_EFF,
    "参考 My_xG"   = PAL_OFF
  )) +
  scale_y_continuous(labels = function(x) sprintf("%.0f%%", x * 100), expand = expansion(mult = c(0, 0.16))) +
  labs(
    title = "按射门距离校准对照",
    subtitle = sprintf("真实进球率 vs Understat xG / My_xG · %s", PERIOD_MAIN),
    caption = "数据来源：understat.com",
    x = "射门距离（米）", y = "平均单脚概率 / 进球率"
  ) +
  theme_book() + theme(panel.grid.major.x = element_blank())

us_cmp[, comm_bin := cut(xG, breaks = c(0, 0.03, 0.07, 0.15, 0.30, 0.50, 1.01),
                     labels = c("0–0.03", "0.03–0.07", "0.07–0.15", "0.15–0.30", "0.30–0.50", "0.50–1.0"),
                     include.lowest = TRUE)]
cb_sum <- us_cmp[, .(
  actual_rate = mean(y_goal),
  comm_xg     = mean(xG),
  my_xg       = mean(my_xg)
), by = comm_bin][order(comm_bin)]

cb_long <- melt(cb_sum, id.vars = "comm_bin", variable.name = "series", value.name = "prob")
cb_long[, series := factor(series, levels = c("actual_rate", "comm_xg", "my_xg"),
                           labels = c("真实进球率", "Understat xG", "参考 My_xG"))]

pd_right <- ggplot(cb_long, aes(x = comm_bin, y = prob, fill = series)) +
  geom_col(position = position_dodge(width = 0.74), width = 0.66, alpha = 0.93) +
  geom_text(aes(label = sprintf("%.1f%%", prob * 100)),
            position = position_dodge(width = 0.74), vjust = -0.35, size = 3.5,
            fontface = "bold", family = CN_FONT_FAMILY, color = "#1E293B") +
  scale_fill_manual(name = NULL, values = c(
    "真实进球率"   = "#1E293B",
    "Understat xG" = PAL_EFF,
    "参考 My_xG"   = PAL_OFF
  )) +
  scale_y_continuous(labels = function(x) sprintf("%.0f%%", x * 100), expand = expansion(mult = c(0, 0.16))) +
  labs(
    title = "按原生 xG 区间校准对照",
    subtitle = sprintf("真实进球率 vs Understat xG / My_xG · %s", PERIOD_MAIN),
    caption = "数据来源：understat.com",
    x = "Understat 原生 xG 区间", y = "平均单脚概率 / 进球率"
  ) +
  theme_book() + theme(panel.grid.major.x = element_blank())

if (file.exists("output/figures/fig03c_myxg_vs_understat_mechanism.png")) {
  unlink("output/figures/fig03c_myxg_vs_understat_mechanism.png")
}
save_cn_png(pd_left,  "output/figures/fig03e_myxg_vs_understat_by_dist.png")
save_cn_png(pd_right, "output/figures/fig03f_myxg_vs_understat_by_prob.png")

cat("=== [Step 1b] 完成！已保存 fig03c–fig03f 及 01g / 01h 表 ===\n")
