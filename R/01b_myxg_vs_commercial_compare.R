suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
})

source("R/helpers.R", encoding = "UTF-8")
ensure_project_dirs()

MIN_CAREER_SHOTS_US <- 150L
AUTO_EXTREME_TOP_K  <- 2L

us_np <- readRDS("cache/understat_shots_with_myxg.rds")
us_cmp <- us_np[!is.na(my_xg) & !is.na(xG)]

shot_r_pearson  <- cor(us_cmp$my_xg, us_cmp$xG, method = "pearson")
shot_r_spearman <- cor(us_cmp$my_xg, us_cmp$xG, method = "spearman")
shot_mae        <- mean(abs(us_cmp$my_xg - us_cmp$xG))
shot_rmse       <- sqrt(mean((us_cmp$my_xg - us_cmp$xG)^2))

metrics <- function(p, label, pearson, spearman, mae, rmse) {
  y <- us_cmp$y_goal
  data.table(model = label, n_shots = length(y), total_goals = sum(y), total_pred_xg = sum(p),
    calib_ratio = sum(p) / sum(y), logloss = safe_logloss(y, p), brier = mean((y - p)^2),
    roc_auc = calc_auc_roc(y, p), shot_pearson_r_vs_comm = pearson, shot_spearman_rho_vs_comm = spearman,
    shot_mae_vs_comm = mae, shot_rmse_vs_comm = rmse)
}
metrics_tbl <- rbind(metrics(us_cmp$my_xg, "参考自建 My_xG (M5, 10折LOSO-CV)", shot_r_pearson,
                             shot_r_spearman, shot_mae, shot_rmse),
                     metrics(us_cmp$xG, "Understat 原生 xG (主口径)", 1, 1, 0, 0))
fwrite(metrics_tbl, "output/tables/01g_myxg_vs_commercial_metrics.csv", bom = TRUE)

ply_all <- us_cmp[, .(
  shots = .N, goals_np = sum(y_goal), commercial_xg = sum(xG), my_xg = sum(my_xg),
  player_raw = names(sort(table(player), decreasing = TRUE))[1]
), by = player_id]

ply_all[, display_name := understat_name(player_id, player_raw)]
ply_all[, `:=`(
  diff_my_minus_comm = my_xg - commercial_xg,
  pct_diff_vs_comm = (my_xg - commercial_xg) / pmax(commercial_xg, 1e-6),
  g_minus_comm = goals_np - commercial_xg, g_minus_myxg = goals_np - my_xg)]

ply_bg <- ply_all[shots >= MIN_CAREER_SHOTS_US][order(-commercial_xg)]
fwrite(ply_bg, "output/tables/01h_myxg_vs_commercial_players.csv", bom = TRUE)

ply_r <- cor(ply_bg$my_xg, ply_bg$commercial_xg)
ply_mae <- mean(abs(ply_bg$my_xg - ply_bg$commercial_xg))

ply_ligue1_ids <- ligue1_majority_ids(us_cmp, "player_id", "league_clean")
ply_tag <- tag_focus_and_extremes(
  ply_bg, x_col = "commercial_xg", y_col = "my_xg",
  focus_vec = DEFAULT_STARS_FBREF_8, name_col = "display_name",
  top_k = AUTO_EXTREME_TOP_K, mode = "both_pos",
  exclude_ext_vec = ply_bg[player_id %in% ply_ligue1_ids, display_name])

bar8 <- copy(ply_all[display_name %in% DEFAULT_STARS_FBREF_8])
setorder(bar8, goals_np)
bar8[, row := seq_len(.N)]

bar_long <- rbindlist(list(
  bar8[, .(row = row + 0.24, metric = "实际进球",      val = goals_np)],
  bar8[, .(row = row,        metric = "Understat xG", val = commercial_xg)],
  bar8[, .(row = row - 0.24, metric = "参考 My_xG",    val = my_xg)]))
bar_long[, metric := factor(metric, levels = c("实际进球", "Understat xG", "参考 My_xG"))]
vmax_3d <- max(bar_long$val)

for (lang in c("zh", "en")) {
  tr <- figure_text(lang)
  ann_txt <- sprintf(
    tr("逐脚相关 r = %.4f（MAE = %.4f）\n球员累计 r = %.4f（MAE = %.2f 球）", "Shot-level r = %.4f (MAE = %.4f)\nPlayer totals r = %.4f (MAE = %.2f goals)"),
    shot_r_pearson, shot_mae, ply_r, ply_mae)
  p_left <- ggplot() +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#475569", linewidth = 0.7)
  p_left <- add_highlight_layers(p_left, ply_tag, x_col = "commercial_xg", y_col = "my_xg", nudge_box = 0.50, lang = lang) +
    annotate("label", x = 5, y = max(ply_tag$my_xg, ply_tag$commercial_xg) * 0.99,
      hjust = 0, vjust = 1, family = CN_FONT_FAMILY, size = 3.9,
      fill = "#FFFFFFF2", color = "#1E293B", label.padding = grid::unit(0.42, "lines"),
      label = ann_txt) +
    labs(title = tr("Understat xG vs 参考 My_xG", "Understat xG vs My_xG"),
      subtitle = sprintf(tr("球员 10 季累计非点球 xG · %s", "Player totals · Non-penalty xG · %s"), PERIOD_MAIN),
      caption = tr("数据来源：understat.com", "Source: understat.com"),
      x = tr("Understat 原生累计 xG", "Cumulative Understat xG"),
      y = tr("参考自建 My_xG（10 折样本外）", "Cumulative My_xG (Out of Sample)")) +
    theme_book()
  p_right <- ggplot(bar_long, aes(x = val, y = row, fill = metric)) +
    geom_col(orientation = "y", width = 0.22) +
    geom_text(aes(x = val + vmax_3d * 0.015, label = sprintf("%.1f", val)),
      hjust = 0, size = 3.6, color = "#1E293B", family = CN_FONT_FAMILY
    ) +
    scale_fill_manual(name = NULL, labels = tr(waiver(), c("Goals", "Understat xG", "My_xG")),
      values = c("实际进球" = "#1E293B", "Understat xG" = PAL_EFF, "参考 My_xG" = PAL_OFF)
    ) +
    scale_x_continuous(breaks = pretty(c(0, vmax_3d), n = 5)) +
    labs(title = tr("8 位球星：两套 xG 总量对照", "Goals and xG for Eight Stars"),
      subtitle = sprintf(tr("实际非点球进球 vs Understat xG / My_xG · %s", "Non-penalty goals vs Understat xG and My_xG · %s"), PERIOD_MAIN),
      caption = tr("数据来源：understat.com", "Source: understat.com"),
      x = tr("10 季累计（球）", "10-Season Total (Goals)")) +
    theme_book() +
    star_rows(bar8$display_name, x_limits = c(0, vmax_3d * 1.18), lang = lang)
  save_fig(p_left, "fig03c_myxg_vs_understat_players.png", lang)
  save_fig(p_right, "fig03d_myxg_vs_understat_stars.png", lang)
}
us_cmp[, dist_bin := cut(dist_m, breaks = c(0, 5.5, 11, 16.5, 22, 30, 120),
                     labels = c("0–5.5m", "5.5–11m", "11–16.5m", "16.5–22m", "22–30m", ">30m"),
                     include.lowest = TRUE)]
us_cmp[, comm_bin := cut(xG, breaks = c(0, 0.03, 0.07, 0.15, 0.30, 0.50, 1.01),
                     labels = c("0–0.03", "0.03–0.07", "0.07–0.15", "0.15–0.30", "0.30–0.50", "0.50–1.0"),
                     include.lowest = TRUE)]
calibration_bins <- function(bin) {
  rates <- us_cmp[, .(observed = mean(y_goal), understat = mean(xG), myxg = mean(my_xg)), by = c(bin)]
  setnames(rates, bin, "bin")
  melt(rates, id.vars = "bin", variable.name = "series", value.name = "prob")
}
distance_rates <- calibration_bins("dist_bin")
probability_rates <- calibration_bins("comm_bin")

for (lang in c("zh", "en")) {
  tr <- figure_text(lang)
  by_bin <- function(rates, title, axis) {
    ggplot(rates, aes(bin, prob, fill = series)) +
      geom_col(position = position_dodge(0.74), width = 0.66, alpha = 0.93) +
      geom_text(aes(label = sprintf("%.1f%%", prob * 100)), position = position_dodge(0.74),
                vjust = -0.35, size = 3.5, fontface = "bold", family = CN_FONT_FAMILY, color = "#1E293B") +
      scale_fill_manual(NULL, values = c(observed = "#1E293B", understat = PAL_EFF, myxg = PAL_OFF),
        labels = tr(c("真实进球率", "Understat xG", "参考 My_xG"), c("Observed", "Understat xG", "My_xG"))) +
      scale_y_continuous(labels = scales::label_percent(accuracy = 1), expand = expansion(mult = c(0, 0.16))) +
      labs(title = title, subtitle = paste(tr("真实进球率 vs Understat xG / My_xG", "Observed rate vs Understat xG and My_xG"), "·", PERIOD_MAIN),
           x = axis, y = tr("平均单脚概率 / 进球率", "Mean Probability / Goal Rate"),
           caption = tr("数据来源：understat.com", "Source: understat.com")) +
      theme_book() + theme(panel.grid.major.x = element_blank())
  }
  save_fig(by_bin(distance_rates, tr("按射门距离校准对照", "Calibration by Shot Distance"),
                  tr("射门距离（米）", "Shot Distance (m)")), "fig03e_myxg_vs_understat_by_dist.png", lang)
  save_fig(by_bin(probability_rates, tr("按原生 xG 区间校准对照", "Calibration by Understat xG"),
                  tr("Understat 原生 xG 区间", "Understat xG Band")), "fig03f_myxg_vs_understat_by_prob.png", lang)
}
