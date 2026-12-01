# ==============================================================================
# R/07_compare_previous_commercial_plots.R
# 第 7 步：重绘旧版（商业 Opta xG, FBref 2018–2025 8 季）分析图集供前后对比，
#         并绘制“自建 My_xG vs 商业 Understat xG 偏低原因”分桶诊断图
#
# 输出目录：output/figures/compare_previous_commercial/
#   1) prev_fig04_fbref8yr_volume_vs_efficiency.png
#   2) prev_fig05_fbref8yr_offball_vs_onball.png
#   3) prev_fig06_fbref8yr_qty_vs_quality.png
#   4) prev_fig07_fbref8yr_usage_concentration.png
#   5) prev_fig08_fbref8yr_9stars_decomp_bar.png
#   6) prev_fig09_side_by_side_old_vs_new_9stars.png  (左右直接并列对比旧8季商业 vs 新11季自建)
#   7) prev_fig10_myxg_vs_comm_mechanism.png          (按射门距离 & 商业xG分档拆解偏差来源)
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(ggrepel)
})

source("R/helpers.R")
ensure_project_dirs()

out_dir <- "output/figures/compare_previous_commercial"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

MIN_CAREER_MINS90_PREV <- 25
MIN_CAREER_MINS90_NEW  <- 30
AUTO_EXTREME_TOP_K     <- 2L
STARS_13 <- DEFAULT_STARS_FBREF_13
STARS_9  <- DEFAULT_STARS_FBREF_9

cat("=== [Step 7] 开始重绘旧版商业 xG 8 季对比图集与偏差机理诊断图 ===\n")

stopifnot(
  file.exists("cache/fbref_decomp_panel.rds"),
  file.exists("cache/unified_11yr_decomp_panel.rds"),
  file.exists("cache/understat_shots_with_myxg.rds")
)

safe_wmean <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  if (!any(ok)) return(NA_real_)
  sum(x[ok] * w[ok]) / sum(w[ok])
}

agg_career <- function(dt_in) {
  cm <- dt_in[, .(
    Seasons                   = uniqueN(Season_End_Year),
    Total_Mins_90             = sum(Mins_90),
    Actual_G_np               = sum(G_np_shot),
    Actual_Shots              = sum(S_total),
    Actual_xG                 = sum(xG_total),
    xShots_total              = sum(xShots_total),
    xxG_total                 = sum(xxG_total),
    S_excess                  = sum(S_excess),
    off_qty                   = sum(off_qty),
    off_qual                  = sum(off_qual),
    off_total                 = sum(off_total),
    on_qty                    = sum(on_qty),
    on_qual                   = sum(on_qual),
    on_total                  = sum(on_total),
    qty_total                 = sum(qty_total),
    qual_total                = sum(qual_total),
    vol_total                 = sum(vol_total),
    eff_total                 = sum(eff_total),
    net_goal_contrib          = sum(net_goal_contrib),
    Teammates_Att_S_Excess_90 = safe_wmean(teammates_att_S_excess_90, Mins_90)
  ), by = .(player_fbid, Player)]

  cm[, `:=`(
    Actual_G_np_90      = Actual_G_np / Total_Mins_90,
    Actual_Shots_90     = Actual_Shots / Total_Mins_90,
    Actual_Conv_Rate    = ifelse(Actual_Shots > 0, Actual_G_np / Actual_Shots, NA_real_),
    S_excess_90         = S_excess / Total_Mins_90,
    off_total_90        = off_total / Total_Mins_90,
    on_total_90         = on_total / Total_Mins_90,
    qty_total_90        = qty_total / Total_Mins_90,
    qual_total_90       = qual_total / Total_Mins_90,
    vol_total_90        = vol_total / Total_Mins_90,
    eff_total_90        = eff_total / Total_Mins_90,
    net_goal_contrib_90 = net_goal_contrib / Total_Mins_90
  )]
  cm
}

build_decomp_bar_plot <- function(df_bar, y_col, off_col, on_col, eff_col, net_col, annot_col,
                                  title_str, subtitle_str, x_str, right_pad_mult = 1.45, annot_size = 2.95) {
  d <- copy(df_bar)
  setorderv(d, net_col, order = 1L)
  d[, .y_fac := factor(get(y_col), levels = get(y_col))]

  comp_levels <- c("I. 无球产量超额", "II. 有球自创超额", "III. 射门把握效率")
  long_dt <- rbindlist(list(
    d[, .(.y_fac, Component = comp_levels[1], val = get(off_col))],
    d[, .(.y_fac, Component = comp_levels[2], val = get(on_col))],
    d[, .(.y_fac, Component = comp_levels[3], val = get(eff_col))]
  ))
  long_dt[, Component := factor(Component, levels = comp_levels)]

  pos_ext <- pmax(d[[off_col]], 0) + pmax(d[[on_col]], 0) + pmax(d[[eff_col]], 0)
  neg_ext <- pmin(d[[off_col]], 0) + pmin(d[[on_col]], 0) + pmin(d[[eff_col]], 0)
  max_bx  <- max(c(pos_ext, d[[net_col]], 0), na.rm = TRUE)
  min_bx  <- min(c(neg_ext, d[[net_col]], 0), na.rm = TRUE)
  span    <- max(max_bx - min_bx, 1e-4)
  ax_x    <- max_bx + span * 0.05
  x_brks  <- pretty(c(min_bx, max_bx), n = 5)

  d[, .net_x := get(net_col)]
  d[, .ann   := get(annot_col)]

  ggplot() +
    geom_col(data = long_dt, aes(x = val, y = .y_fac, fill = Component),
             position = "stack", width = 0.62, alpha = 0.92) +
    geom_vline(xintercept = 0, color = "#334155", linewidth = 0.55) +
    geom_point(data = d, aes(x = .net_x, y = .y_fac, shape = "净贡献代数之和"),
               color = "#0F172A", fill = "#0F172A", size = 3.1) +
    geom_text(data = d, aes(x = ax_x, y = .y_fac, label = .ann),
              family = CN_FONT_FAMILY, hjust = 0, size = annot_size, color = "#1E293B") +
    scale_fill_manual(name = "分解构成",
                      values = c("I. 无球产量超额" = PAL_OFF, "II. 有球自创超额" = PAL_ON, "III. 射门把握效率" = PAL_EFF)) +
    scale_shape_manual(name = NULL, values = c("净贡献代数之和" = 18)) +
    scale_x_continuous(breaks = x_brks, limits = c(min_bx - span * 0.05, ax_x + span * right_pad_mult)) +
    labs(title = title_str, subtitle = subtitle_str, x = x_str, y = NULL) +
    theme_book() +
    theme(legend.position = "bottom", legend.box = "horizontal",
          panel.grid.major.y = element_blank(),
          axis.text.y = element_text(face = "bold", size = 9.8, color = "#0F172A"))
}

# ------------------------------------------------------------------------------
# 1. 重绘旧版 FBref 2018-2025（商业 Opta xG，8 季）fig04–fig08
# ------------------------------------------------------------------------------
dt_old <- readRDS("cache/fbref_decomp_panel.rds")
career_old <- agg_career(dt_old)
bg_old <- career_old[Total_Mins_90 >= MIN_CAREER_MINS90_PREV]

# prev_fig04
df_p4 <- tag_focus_and_extremes(bg_old, "vol_total_90", "eff_total_90", STARS_13, "Player",
                                top_k = AUTO_EXTREME_TOP_K, mode = "both_pos")
p4 <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_abline(intercept = c(0, 0.2, 0.4), slope = -1, linetype = "dotted", color = "#94A3B8", linewidth = 0.5)
p4 <- add_highlight_layers(p4, df_p4, "vol_total_90", "eff_total_90", nudge_box = 0.50) +
  labs(
    title = "[旧版·商业xG 8季] 机会产量超额 (Opta xG - xxG)/90 vs 射门效率 (G - Opta xG)/90",
    subtitle = sprintf("FBref 2018–2025 上游供球 WLS 基准（>= %d 个90分钟，n=%d）；梅罗仅含 2018–2023 中末期",
                       MIN_CAREER_MINS90_PREV, nrow(df_p4)),
    x = "每 90 分钟射门机会产量超额 (Opta xG - xxG)/90",
    y = "每 90 分钟射门把握效率超额 (G - Opta xG)/90"
  ) + theme_book() + theme(legend.position = "bottom")
save_cn_png(p4, file.path(out_dir, "prev_fig04_fbref8yr_volume_vs_efficiency.png"), width = 11.2, height = 6.7)

# prev_fig05
df_p5 <- tag_focus_and_extremes(bg_old, "off_total_90", "on_total_90", STARS_13, "Player",
                                top_k = AUTO_EXTREME_TOP_K, mode = "both_pos")
p5 <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_abline(intercept = 0, slope = 1, linetype = "dotted", color = "#94A3B8", linewidth = 0.45)
p5 <- add_highlight_layers(p5, df_p5, "off_total_90", "on_total_90", nudge_box = 0.50) +
  labs(
    title = "[旧版·商业xG 8季] 机会来源双轴解构：无球跑动/抢点 vs 有球摆脱自创",
    subtitle = sprintf("FBref 2018–2025 商业 Opta xG（>= %d 个90分钟，n=%d）", MIN_CAREER_MINS90_PREV, nrow(df_p5)),
    x = "每 90 分钟无球创造贡献 (xG_off - xxG_off)/90",
    y = "每 90 分钟有球自创贡献 (xG_on - xxG_on)/90"
  ) + theme_book() + theme(legend.position = "bottom")
save_cn_png(p5, file.path(out_dir, "prev_fig05_fbref8yr_offball_vs_onball.png"), width = 11.2, height = 6.7)

# prev_fig06
df_p6 <- tag_focus_and_extremes(bg_old, "qty_total_90", "qual_total_90", STARS_13, "Player",
                                top_k = AUTO_EXTREME_TOP_K, mode = "both_pos")
p6 <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_abline(intercept = c(0, 0.2, 0.4), slope = -1, linetype = "dotted", color = "#94A3B8", linewidth = 0.5)
p6 <- add_highlight_layers(p6, df_p6, "qty_total_90", "qual_total_90", nudge_box = 0.50) +
  labs(
    title = "[旧版·商业xG 8季] 挤掉远射水分：造机会数量超额 vs 位置质量超额",
    subtitle = sprintf("FBref 2018–2025 商业 Opta xG（n=%d）", nrow(df_p6)),
    x = "数量超额贡献 (S - xShots)·q0 / 90",
    y = "位置质量超额贡献 S·(q - q0) / 90"
  ) + theme_book() + theme(legend.position = "bottom")
save_cn_png(p6, file.path(out_dir, "prev_fig06_fbref8yr_qty_vs_quality.png"), width = 11.2, height = 6.7)

# prev_fig07
bg_old_c <- bg_old[!is.na(Teammates_Att_S_Excess_90)]
df_p7 <- tag_focus_and_extremes(bg_old_c, "S_excess_90", "Teammates_Att_S_Excess_90", STARS_13, "Player",
                                top_k = AUTO_EXTREME_TOP_K, mode = "both_pos")
cor_old_c <- cor.test(bg_old_c$S_excess_90, bg_old_c$Teammates_Att_S_Excess_90)
p7 <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_smooth(data = bg_old_c, aes(x = S_excess_90, y = Teammates_Att_S_Excess_90),
              method = "lm", se = TRUE, color = "#334155", fill = "#CBD5E1", linewidth = 0.75, alpha = 0.35)
p7 <- add_highlight_layers(p7, df_p7, "S_excess_90", "Teammates_Att_S_Excess_90", nudge_box = 0.50) +
  labs(
    title = sprintf("[旧版·商业xG 8季] 防“资源倾斜”检验：个人 vs 其余锋线人均超额射门 (r = %.3f)", unname(cor_old_c$estimate)),
    subtitle = sprintf("FBref 2018–2025（n=%d）", nrow(df_p7)),
    x = "球员本人每 90 分钟超额射门 (S - xShots)/90",
    y = "同队其余前锋/边锋 (FW/FW_MF) 人均超额射门/90"
  ) + theme_book() + theme(legend.position = "bottom")
save_cn_png(p7, file.path(out_dir, "prev_fig07_fbref8yr_usage_concentration.png"), width = 11.2, height = 6.7)

# prev_fig08
bar9_old <- career_old[Player %in% STARS_9]
bar9_old[, raw_annot := sprintf(
  "实进/90: %.2f | 实射/90: %.2f | 转化: %.1f%% | 队友超额射: %+.2f | 净贡献: %+.2f",
  Actual_G_np_90, Actual_Shots_90, Actual_Conv_Rate * 100, Teammates_Att_S_Excess_90, net_goal_contrib_90
)]
p8_old <- build_decomp_bar_plot(
  bar9_old, "Player", "off_total_90", "on_total_90", "eff_total_90", "net_goal_contrib_90", "raw_annot",
  title_str = "[旧版·商业xG 8季] 9 位核心对照球星：三分解贡献结构 vs 右侧实际原始表现",
  subtitle_str = "FBref 2018–2025（8 季，商业 Opta xG + 含进攻三区进入次数 WLS）",
  x_str = "每 90 分钟对团队超额进球贡献",
  right_pad_mult = 1.45, annot_size = 2.95
)
save_cn_png(p8_old, file.path(out_dir, "prev_fig08_fbref8yr_9stars_decomp_bar.png"), width = 13.0, height = 6.2)

# ------------------------------------------------------------------------------
# 2. 左右直接并列对照图 prev_fig09：旧版 8 季商业 xG vs 新版 11 季自建 My_xG
# ------------------------------------------------------------------------------
dt_new <- readRDS("cache/unified_11yr_decomp_panel.rds")
career_new <- agg_career(dt_new)
bar9_new <- career_new[Player %in% STARS_9]

bar9_old_c <- copy(bar9_old)[, annot_cmp := sprintf("实进: %.2f | 净: %+.2f", Actual_G_np_90, net_goal_contrib_90)]
bar9_new_c <- copy(bar9_new)[, annot_cmp := sprintf("实进: %.2f | 净: %+.2f", Actual_G_np_90, net_goal_contrib_90)]

p_cmp_left <- build_decomp_bar_plot(
  bar9_old_c, "Player", "off_total_90", "on_total_90", "eff_total_90", "net_goal_contrib_90", "annot_cmp",
  title_str = "旧方法：FBref 2018–2025（8 季 · 商业 Opta xG）",
  subtitle_str = "梅罗仅覆盖 30–37 岁末期；无球占比受商业 SCA 口径约束",
  x_str = "每 90 分钟净贡献", right_pad_mult = 0.85, annot_size = 2.8
)
p_cmp_right <- build_decomp_bar_plot(
  bar9_new_c, "Player", "off_total_90", "on_total_90", "eff_total_90", "net_goal_contrib_90", "annot_cmp",
  title_str = "新方法：2014/15–2024/25（11 季 · 全自建 My_xG）",
  subtitle_str = "梅罗覆盖 27–37 岁含 MSN/皇马欧冠三连巅峰；全透明无黑盒",
  x_str = "每 90 分钟净贡献", right_pad_mult = 0.85, annot_size = 2.8
)

save_cn_png_pair(
  p_cmp_left, p_cmp_right,
  file.path(out_dir, "prev_fig09_side_by_side_old_vs_new_9stars.png"),
  width = 16.4, height = 6.8, widths = c(1, 1),
  main_title = "方法迭代直接对照：旧版 8 季商业 Opta xG vs 新版 11 季统一自建 My_xG（9 大球星）",
  main_subtitle = "每侧各自按净贡献由高到低排序；可直观看出时间跨度拉长与自建透明 xG 对无球/有球/效率三分解的影响"
)

# ------------------------------------------------------------------------------
# 3. 诊断机理图 prev_fig10：为什么自建 My_xG 数值看起来比商业 Understat xG 普遍低？
# ------------------------------------------------------------------------------
us <- readRDS("cache/understat_shots_with_myxg.rds")[!is.na(my_xg) & !is.na(xG)]

# 3A: 按射门距离分档（全局基准校准检验）
us[, dist_bin := cut(dist_m, breaks = c(0, 5.5, 11, 16.5, 22, 30, 120),
                     labels = c("0–5.5m\n(小禁区)", "5.5–11m\n(近门点)", "11–16.5m\n(大禁区)",
                                "16.5–22m\n(弧顶区)", "22–30m\n(远射)", ">30m"),
                     include.lowest = TRUE)]
db_sum <- us[, .(
  actual_rate = mean(y_goal),
  comm_xg     = mean(xG),
  my_xg       = mean(my_xg)
), by = dist_bin][order(dist_bin)]

db_long <- melt(db_sum, id.vars = "dist_bin", variable.name = "series", value.name = "prob")
db_long[, series := factor(series, levels = c("actual_rate", "my_xg", "comm_xg"),
                           labels = c("真实进球率", "自建透明 My_xG (M5)", "商业 Understat xG"))]

pd_left <- ggplot(db_long, aes(x = dist_bin, y = prob, fill = series)) +
  geom_col(position = position_dodge(width = 0.74), width = 0.68, alpha = 0.92) +
  geom_text(aes(label = sprintf("%.1f%%", prob * 100)),
            position = position_dodge(width = 0.74), vjust = -0.35, size = 2.45,
            family = CN_FONT_FAMILY, color = "#1E293B") +
  scale_fill_manual(name = NULL, values = c(
    "真实进球率"          = "#1E293B",
    "自建透明 My_xG (M5)" = PAL_OFF,
    "商业 Understat xG"   = PAL_EFF
  )) +
  scale_y_continuous(labels = function(x) sprintf("%.0f%%", x * 100), expand = expansion(mult = c(0, 0.14))) +
  labs(
    title = "原因一·全局基准线差异：按射门距离分桶",
    x = "射门距离球门中心区间", y = "平均单脚概率 / 实际进球率"
  ) +
  theme_book() + theme(legend.position = "bottom", panel.grid.major.x = element_blank())

# 3B: 按商业 Understat xG 概率分桶（缺失防守坐标/单刀标签导致的衰减效应）
us[, comm_bin := cut(xG, breaks = c(0, 0.03, 0.07, 0.15, 0.30, 0.50, 1.01),
                     labels = c("0–0.03", "0.03–0.07", "0.07–0.15", "0.15–0.30", "0.30–0.50", "0.50–1.0"),
                     include.lowest = TRUE)]
cb_sum <- us[, .(
  actual_rate = mean(y_goal),
  comm_xg     = mean(xG),
  my_xg       = mean(my_xg)
), by = comm_bin][order(comm_bin)]

cb_long <- melt(cb_sum, id.vars = "comm_bin", variable.name = "series", value.name = "prob")
cb_long[, series := factor(series, levels = c("actual_rate", "my_xg", "comm_xg"),
                           labels = c("真实进球率", "自建透明 My_xG (M5)", "商业 Understat xG"))]

pd_right <- ggplot(cb_long, aes(x = comm_bin, y = prob, fill = series)) +
  geom_col(position = position_dodge(width = 0.74), width = 0.68, alpha = 0.92) +
  geom_text(aes(label = sprintf("%.1f%%", prob * 100)),
            position = position_dodge(width = 0.74), vjust = -0.35, size = 2.45,
            family = CN_FONT_FAMILY, color = "#1E293B") +
  scale_fill_manual(name = NULL, values = c(
    "真实进球率"          = "#1E293B",
    "自建透明 My_xG (M5)" = PAL_OFF,
    "商业 Understat xG"   = PAL_EFF
  )) +
  scale_y_continuous(labels = function(x) sprintf("%.0f%%", x * 100), expand = expansion(mult = c(0, 0.14))) +
  labs(
    title = "原因二·缺失防守帧/单刀衰减：按商业 xG 档位分桶",
    x = "商业 Understat xG 概率分档（右侧多为空门/单刀良机）", y = "平均单脚概率 / 实际进球率"
  ) +
  theme_book() + theme(legend.position = "bottom", panel.grid.major.x = element_blank())

save_cn_png_pair(
  pd_left, pd_right,
  file.path(out_dir, "prev_fig10_myxg_vs_comm_mechanism.png"),
  width = 15.8, height = 6.7, widths = c(1, 1),
  main_title = "为什么顶级前锋的自建 My_xG 看起来比商业 Understat xG 普遍偏低？",
  main_subtitle = "在 470,044 脚同样射门上拆解：(左) 商业模型在 11 米内整体高估实际进球率；(右) 缺防守坐标使“单刀/无人盯防”机会向同位置平均密度回缩"
)

cat("=== [Step 7] 完成！全部对比图已保存至 output/figures/compare_previous_commercial/ ===\n")
