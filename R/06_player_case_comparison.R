# ==============================================================================
# R/06_player_case_comparison.R
# 第 6 步：11 季完全统一主分析成套图集 (fig04–fig09) + 补充模块 B 微观附图 + 原始核对表
#
# 主分析图集（全流程自建 My_xG，2014/15–2024/25 完整 11 季）：
#   fig04_main11yr_volume_vs_efficiency.png   (产量 vs 效率)
#   fig05_main11yr_offball_vs_onball.png      (无球 vs 有球)
#   fig06_main11yr_qty_vs_quality.png         (数量超额 vs 位置质量超额)
#   fig07_main11yr_usage_concentration.png    (防资源倾斜：个人 vs 其余锋线队友)
#   fig08_main11yr_stars_decomp_bar.png       (9 核心球星三分解 + 原始数值与队友对照)
#   fig09_main11yr_stars_trajectory.png       (9 核心球星 11 季年度生涯轨迹 3×3 分面图)
# 补充模块 B 附图（StatsBomb 15/16 微观回合级）：
#   fig_supp03_micro_scatter_and_stars.png    (左=微观产量vs效率，右=6核心球星条形)
#   fig_supp04_micro_teammate_and_poaching.png(左=同场队友挤出检验，右=抢点硬度画像)
# 输出表格：
#   output/tables/06a_main11yr_stars_career_compare.csv
#   output/tables/06b_main11yr_stars_by_season.csv
#   output/tables/06c_suppB_sb1516_stars_compare.csv
#   output/tables/06d_suppB_sb1516_poaching_profile.csv
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(ggrepel)
})

source("R/helpers.R")
ensure_project_dirs()

# ---------------- 用户可自由调整的球星名单与门槛参数 ----------------
MIN_CAREER_MINS90  <- 30   # 11 季主分析散点背景总体样本最低合计出场 (90 分钟场次)
AUTO_EXTREME_TOP_K <- 2L   # 每张散点图自动标出“非球星正向极值点”个数（X/Y 轴各取 Top k 并去重）

STARS_FBREF_13 <- DEFAULT_STARS_FBREF_13
STARS_FBREF_9  <- DEFAULT_STARS_FBREF_9
STARS_SB_11    <- DEFAULT_STARS_SB_11
STARS_SB_6     <- DEFAULT_STARS_SB_6

cat("=== [Step 6] 开始生成 11 季统一主分析图集与补充模块 B 微观附图 ===\n")

stopifnot(
  file.exists("cache/unified_11yr_decomp_panel.rds"),
  file.exists("cache/sb1516_micro_decomp.rds"),
  file.exists("output/tables/03a_sb1516_micro_profile.csv")
)

# 清理旧版命名图片与表格
obsolete_files <- c(
  "output/figures/fig04_macro_volume_vs_efficiency.png",
  "output/figures/fig05_macro_offball_vs_onball.png",
  "output/figures/fig06_macro_qty_vs_quality.png",
  "output/figures/fig07_macro_usage_concentration.png",
  "output/figures/fig08_macro_9stars_decomp_compare.png",
  "output/figures/fig10_micro_decomp_scatter_pair.png",
  "output/figures/fig11_micro_usage_and_6stars_bar.png",
  "output/figures/fig12_micro_poaching_difficulty.png",
  "output/tables/06a_macro_stars_career_compare.csv",
  "output/tables/06b_macro_stars_by_season.csv",
  "output/tables/06c_micro_sb1516_stars_compare.csv",
  "output/tables/06d_sb1516_stars_poaching_profile.csv"
)
for (f in obsolete_files) {
  if (file.exists(f)) unlink(f)
}

check_player_matches <- function(dt, target_names, id_col, name_col, tag) {
  sub <- dt[get(name_col) %in% target_names]
  miss <- setdiff(target_names, unique(sub[[name_col]]))
  if (length(miss) > 0) warning(sprintf("[%s] 未匹配球员: %s", tag, paste(miss, collapse = ", ")))
  dups <- unique(sub[, c(id_col, name_col), with = FALSE])[, .N, by = name_col][N > 1]
  if (nrow(dups) > 0) warning(sprintf("[%s] 重名风险: %s", tag, paste(dups[[name_col]], collapse = ", ")))
}

round_numeric_cols <- function(dt, cols_keep_int = character(0), digits = 4) {
  out <- copy(dt)
  for (col in names(out)) {
    if (is.numeric(out[[col]]) && !(col %in% cols_keep_int)) out[, (col) := round(get(col), digits)]
  }
  out
}

safe_wmean <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  if (!any(ok)) return(NA_real_)
  sum(x[ok] * w[ok]) / sum(w[ok])
}

# 复用的横向三分解发散堆叠条形图绘制函数
build_decomp_bar_plot <- function(df_bar, y_col, off_col, on_col, eff_col, net_col, annot_col,
                                  title_str, subtitle_str, x_str, right_pad_mult = 1.25, annot_size = 2.95) {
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
    geom_col(
      data = long_dt,
      aes(x = val, y = .y_fac, fill = Component),
      position = "stack", width = 0.62, alpha = 0.92
    ) +
    geom_vline(xintercept = 0, color = "#334155", linewidth = 0.55) +
    geom_point(
      data = d,
      aes(x = .net_x, y = .y_fac, shape = "净贡献代数之和"),
      color = "#0F172A", fill = "#0F172A", size = 3.1
    ) +
    geom_text(
      data = d,
      aes(x = ax_x, y = .y_fac, label = .ann),
      family = CN_FONT_FAMILY, hjust = 0, size = annot_size, color = "#1E293B"
    ) +
    scale_fill_manual(
      name = "分解构成",
      values = c("I. 无球产量超额" = PAL_OFF, "II. 有球自创超额" = PAL_ON, "III. 射门把握效率" = PAL_EFF)
    ) +
    scale_shape_manual(name = NULL, values = c("净贡献代数之和" = 18)) +
    scale_x_continuous(
      breaks = x_brks,
      limits = c(min_bx - span * 0.05, ax_x + span * right_pad_mult)
    ) +
    labs(title = title_str, subtitle = subtitle_str, x = x_str, y = NULL) +
    theme_book() +
    theme(
      legend.position    = "bottom",
      legend.box         = "horizontal",
      panel.grid.major.y = element_blank(),
      axis.text.y        = element_text(face = "bold", size = 10, color = "#0F172A")
    )
}

# ------------------------------------------------------------------------------
# 1. 主分析层：读取 11 季统一面板（2014/15–2024/25，全流程自建 My_xG）
# ------------------------------------------------------------------------------
dt_main <- readRDS("cache/unified_11yr_decomp_panel.rds")
check_player_matches(dt_main, STARS_FBREF_13, "player_fbid", "Player", "STARS_13_11YR")
check_player_matches(dt_main, STARS_FBREF_9,  "player_fbid", "Player", "STARS_9_11YR")

pos_by_mins <- dt_main[, .(m = sum(Mins_90)), by = .(player_fbid, Player, pos_group)]
pos_primary <- pos_by_mins[order(player_fbid, -m)][, .(Primary_Pos = as.character(pos_group[1])),
                                                   by = .(player_fbid, Player)]

career_m <- dt_main[, .(
  Seasons                   = uniqueN(Season_End_Year),
  Season_Span               = sprintf("%d-%d", min(Season_End_Year), max(Season_End_Year)),
  Age_Span                  = sprintf("%.0f-%.0f", floor(min(age_num, na.rm = TRUE)), floor(max(age_num, na.rm = TRUE))),
  Squads                    = paste(unique(Squad_clean), collapse = " / "),
  Total_Mins_90             = sum(Mins_90),
  Actual_G_np               = sum(G_np_shot),
  Actual_Shots              = sum(S_total),
  Actual_S_off              = sum(S_off),
  Actual_S_on               = sum(S_on),
  Actual_My_xG              = sum(xG_total),
  Actual_My_xG_off          = sum(xG_off),
  Actual_My_xG_on           = sum(xG_on),
  Actual_PKwon              = sum(PKwon),
  xShots_total              = sum(xShots_total),
  xShots_off                = sum(xShots_off),
  xShots_on                 = sum(xShots_on),
  xxG_total                 = sum(xxG_total),
  xxG_off                   = sum(xxG_off),
  xxG_on                    = sum(xxG_on),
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
  Teammates_Att_S_Excess_90 = safe_wmean(teammates_att_S_excess_90, Mins_90),
  Teammates_All_S_Excess_90 = safe_wmean(teammates_all_S_excess_90, Mins_90)
), by = .(player_fbid, Player)]

career_m <- merge(pos_primary, career_m, by = c("player_fbid", "Player"))
career_m[, `:=`(
  Actual_G_np_90      = Actual_G_np / Total_Mins_90,
  Actual_Shots_90     = Actual_Shots / Total_Mins_90,
  Actual_My_xG_90     = Actual_My_xG / Total_Mins_90,
  Actual_Conv_Rate    = ifelse(Actual_Shots > 0, Actual_G_np / Actual_Shots, NA_real_),
  Actual_xG_per_Shot  = ifelse(Actual_Shots > 0, Actual_My_xG / Actual_Shots, NA_real_),
  S_excess_90         = S_excess / Total_Mins_90,
  off_qty_90          = off_qty / Total_Mins_90,
  off_qual_90         = off_qual / Total_Mins_90,
  off_total_90        = off_total / Total_Mins_90,
  on_qty_90           = on_qty / Total_Mins_90,
  on_qual_90          = on_qual / Total_Mins_90,
  on_total_90         = on_total / Total_Mins_90,
  qty_total_90        = qty_total / Total_Mins_90,
  qual_total_90       = qual_total / Total_Mins_90,
  vol_total_90        = vol_total / Total_Mins_90,
  eff_total_90        = eff_total / Total_Mins_90,
  net_goal_contrib_90 = net_goal_contrib / Total_Mins_90
)]

stopifnot(
  max(abs((career_m$qty_total_90 + career_m$qual_total_90) - career_m$vol_total_90)) < 1e-8,
  max(abs((career_m$off_total_90 + career_m$on_total_90 + career_m$eff_total_90) -
            career_m$net_goal_contrib_90)) < 1e-8
)

career_bg    <- career_m[Total_Mins_90 >= MIN_CAREER_MINS90]
career_stars <- career_m[Player %in% STARS_FBREF_13][order(-net_goal_contrib_90)]

cols_06a <- c(
  "Player", "player_fbid", "Primary_Pos", "Seasons", "Season_Span", "Age_Span", "Squads", "Total_Mins_90",
  "Actual_G_np", "Actual_Shots", "Actual_S_off", "Actual_S_on",
  "Actual_My_xG", "Actual_PKwon",
  "Actual_Conv_Rate", "Actual_xG_per_Shot", "Actual_G_np_90", "Actual_Shots_90", "Actual_My_xG_90",
  "xShots_total", "S_excess", "S_excess_90", "xxG_total",
  "off_qty_90", "off_qual_90", "off_total_90",
  "on_qty_90", "on_qual_90", "on_total_90",
  "qty_total_90", "qual_total_90", "vol_total_90", "eff_total_90",
  "net_goal_contrib_90", "Teammates_Att_S_Excess_90", "Teammates_All_S_Excess_90"
)
fwrite(
  round_numeric_cols(career_stars[, ..cols_06a],
                     c("Seasons", "Actual_G_np", "Actual_Shots", "Actual_S_off", "Actual_S_on", "Actual_PKwon")),
  "output/tables/06a_main11yr_stars_career_compare.csv", bom = TRUE
)

season_stars <- dt_main[Player %in% STARS_FBREF_13][order(Player, Season_End_Year)]
season_stars[, Conv_Rate := ifelse(S_total > 0, G_np_shot / S_total, NA_real_)]
cols_06b <- c(
  "Player", "player_fbid", "Season_End_Year", "age_num", "Squad_clean", "Comp", "pos_group",
  "Min_Playing", "Mins_90", "G_np_shot", "S_total", "S_off", "S_on",
  "xG_total", "Conv_Rate", "PKwon", "xShots_total", "S_excess", "xxG_total",
  "off_total_90", "on_total_90", "qty_total_90", "qual_total_90", "vol_total_90",
  "eff_total_90", "net_goal_contrib_90", "teammates_att_S_excess_90"
)
fwrite(
  round_numeric_cols(season_stars[, ..cols_06b],
                     c("Season_End_Year", "Min_Playing", "G_np_shot", "S_total", "S_off", "S_on", "PKwon")),
  "output/tables/06b_main11yr_stars_by_season.csv", bom = TRUE
)

# ------------------------------------------------------------------------------
# 2. 绘制主分析图集 fig04–fig09（全 11 季统一口径：2014/15–2024/25）
# ------------------------------------------------------------------------------
# 图 4：产量超额 vs 效率超额
df_f4 <- tag_focus_and_extremes(career_bg, "vol_total_90", "eff_total_90",
                                STARS_FBREF_13, "Player", top_k = AUTO_EXTREME_TOP_K, mode = "both_pos")
fig4 <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_abline(intercept = c(0, 0.2, 0.4), slope = -1, linetype = "dotted", color = "#94A3B8", linewidth = 0.5)
fig4 <- add_highlight_layers(fig4, df_f4, "vol_total_90", "eff_total_90", nudge_box = 0.50) +
  labs(
    title = "11 季统一总览：机会产量超额 (My_xG - xxG)/90 vs 射门把握效率 (G - My_xG)/90",
    subtitle = sprintf("2014/15–2024/25 上游供球 WLS 基准（合计 >= %d 个90分钟，n=%d）；斜虚线为等净贡献线 (0 / +0.2 / +0.4 球/90)",
                       MIN_CAREER_MINS90, nrow(df_f4)),
    x = "每 90 分钟射门机会产量超额 (My_xG - xxG)/90",
    y = "每 90 分钟射门把握效率超额 (G - My_xG)/90"
  ) +
  theme_book() +
  theme(legend.position = "bottom")
save_cn_png(fig4, "output/figures/fig04_main11yr_volume_vs_efficiency.png", width = 11.2, height = 6.7)

# 图 5：无球创造 vs 有球自创
df_f5 <- tag_focus_and_extremes(career_bg, "off_total_90", "on_total_90",
                                STARS_FBREF_13, "Player", top_k = AUTO_EXTREME_TOP_K, mode = "both_pos")
fig5 <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_abline(intercept = 0, slope = 1, linetype = "dotted", color = "#94A3B8", linewidth = 0.45)
fig5 <- add_highlight_layers(fig5, df_f5, "off_total_90", "on_total_90", nudge_box = 0.50) +
  labs(
    title = "11 季机会来源双轴解构：无球跑动/抢点产量 vs 有球摆脱自创产量",
    subtitle = sprintf("2014/15–2024/25 全周期自建 My_xG 加权均值（合计 >= %d 个90分钟，n=%d）；斜虚线为无球=有球等分线",
                       MIN_CAREER_MINS90, nrow(df_f5)),
    x = "每 90 分钟无球创造贡献 (My_xG_off - xxG_off)/90",
    y = "每 90 分钟有球自创贡献 (My_xG_on - xxG_on)/90"
  ) +
  theme_book() +
  theme(legend.position = "bottom")
save_cn_png(fig5, "output/figures/fig05_main11yr_offball_vs_onball.png", width = 11.2, height = 6.7)

# 图 6：数量超额 vs 位置质量超额
df_f6 <- tag_focus_and_extremes(career_bg, "qty_total_90", "qual_total_90",
                                STARS_FBREF_13, "Player", top_k = AUTO_EXTREME_TOP_K, mode = "both_pos")
fig6 <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_abline(intercept = c(0, 0.2, 0.4), slope = -1, linetype = "dotted", color = "#94A3B8", linewidth = 0.5)
fig6 <- add_highlight_layers(fig6, df_f6, "qty_total_90", "qual_total_90", nudge_box = 0.50) +
  labs(
    title = "11 季挤掉“远射浪射”水分：造机会数量超额 vs 射门位置质量超额",
    subtitle = sprintf("精确分解 (My_xG - xxG)/90 = 数量贡献 + 位置质量贡献（n=%d）；X>0 但 Y<0 说明高射门量以低质远射为代价",
                       nrow(df_f6)),
    x = "数量超额贡献 (S - xShots)·q0 / 90（同位置均价折算）",
    y = "位置质量超额贡献 S·(q - q0) / 90（单脚选位溢价/惩罚）"
  ) +
  theme_book() +
  theme(legend.position = "bottom")
save_cn_png(fig6, "output/figures/fig06_main11yr_qty_vs_quality.png", width = 11.2, height = 6.7)

# 图 7：防“资源倾斜”检验
bg_conc <- career_bg[!is.na(Teammates_Att_S_Excess_90)]
df_f7 <- tag_focus_and_extremes(bg_conc, "S_excess_90", "Teammates_Att_S_Excess_90",
                                STARS_FBREF_13, "Player", top_k = AUTO_EXTREME_TOP_K, mode = "both_pos")
cor_m_conc <- cor.test(bg_conc$S_excess_90, bg_conc$Teammates_Att_S_Excess_90)
fig7 <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_smooth(data = bg_conc, aes(x = S_excess_90, y = Teammates_Att_S_Excess_90),
              method = "lm", se = TRUE, color = "#334155", fill = "#CBD5E1", linewidth = 0.75, alpha = 0.35)
fig7 <- add_highlight_layers(fig7, df_f7, "S_excess_90", "Teammates_Att_S_Excess_90", nudge_box = 0.50) +
  labs(
    title = sprintf("11 季防“资源倾斜”检验：个人超额射门 vs 同队其余锋线人均超额射门 (r = %.3f)",
                    unname(cor_m_conc$estimate)),
    subtitle = sprintf("右上象限：个人与锋线搭档共同多获机会（协同做大蛋糕）；右下象限：个人高产伴随队友出手被压低（n=%d）",
                       nrow(df_f7)),
    x = "球员本人每 90 分钟超额射门 (S - xShots)/90",
    y = "同队其余前锋/边锋 (FW/FW_MF) 人均超额射门/90"
  ) +
  theme_book() +
  theme(legend.position = "bottom")
save_cn_png(fig7, "output/figures/fig07_main11yr_usage_concentration.png", width = 11.2, height = 6.7)

# 图 8：9 位核心对照球星横向三分解对照 + 实际数值与队友挤出对照
bar9_df <- career_m[Player %in% STARS_FBREF_9]
bar9_df[, raw_annot := sprintf(
  "实进/90: %.2f | 实射/90: %.2f | 转化: %.1f%% | 队友超额射: %+.2f | 净贡献: %+.2f",
  Actual_G_np_90, Actual_Shots_90, Actual_Conv_Rate * 100, Teammates_Att_S_Excess_90, net_goal_contrib_90
)]
fig8 <- build_decomp_bar_plot(
  bar9_df, y_col = "Player",
  off_col = "off_total_90", on_col = "on_total_90", eff_col = "eff_total_90",
  net_col = "net_goal_contrib_90", annot_col = "raw_annot",
  title_str = "9 位核心球星 11 季全周期：三分解贡献结构 vs 右侧实际原始表现与队友参照",
  subtitle_str = "2014/15–2024/25 统一自建 My_xG + 上游 WLS 基准（非点球非直接任意球），完整涵盖梅罗中后期至哈姆新生代",
  x_str = "每 90 分钟对团队超额进球贡献",
  right_pad_mult = 1.45, annot_size = 2.95
)
save_cn_png(fig8, "output/figures/fig08_main11yr_stars_decomp_bar.png", width = 13.0, height = 6.2)

# 图 9（新增）：9 位核心球星 2014/15–2024/25 年度生涯轨迹（3×3 分面图）
traj_raw <- dt_main[Player %in% STARS_FBREF_9, .(
  Mins_90             = sum(Mins_90),
  off_total_90        = sum(off_total) / sum(Mins_90),
  on_total_90         = sum(on_total) / sum(Mins_90),
  eff_total_90        = sum(eff_total) / sum(Mins_90),
  net_goal_contrib_90 = sum(net_goal_contrib) / sum(Mins_90)
), by = .(Player, Season_End_Year)]

star_order <- career_m[Player %in% STARS_FBREF_9][order(-net_goal_contrib_90)]$Player
traj_raw[, Player := factor(Player, levels = star_order)]

traj_long <- rbindlist(list(
  traj_raw[, .(Player, Season_End_Year, comp = "I. 无球创造贡献", val = off_total_90)],
  traj_raw[, .(Player, Season_End_Year, comp = "II. 有球自创贡献", val = on_total_90)],
  traj_raw[, .(Player, Season_End_Year, comp = "III. 射门把握效率", val = eff_total_90)],
  traj_raw[, .(Player, Season_End_Year, comp = "净贡献总和 (G - xxG)/90", val = net_goal_contrib_90)]
))
traj_long[, comp := factor(comp, levels = c(
  "净贡献总和 (G - xxG)/90", "I. 无球创造贡献", "II. 有球自创贡献", "III. 射门把握效率"
))]

fig9 <- ggplot(traj_long, aes(x = Season_End_Year, y = val, color = comp, linetype = comp)) +
  geom_hline(yintercept = 0, color = "#64748B", linewidth = 0.45, linetype = "dotted") +
  geom_line(linewidth = 0.90) +
  geom_point(size = 1.85) +
  facet_wrap(~Player, ncol = 3) +
  scale_color_manual(
    name = "指标维度",
    values = c(
      "净贡献总和 (G - xxG)/90" = "#0F172A",
      "I. 无球创造贡献"          = PAL_OFF,
      "II. 有球自创贡献"         = PAL_ON,
      "III. 射门把握效率"        = PAL_EFF
    )
  ) +
  scale_linetype_manual(
    name = "指标维度",
    values = c(
      "净贡献总和 (G - xxG)/90" = "solid",
      "I. 无球创造贡献"          = "solid",
      "II. 有球自创贡献"         = "solid",
      "III. 射门把握效率"        = "dashed"
    )
  ) +
  scale_x_continuous(breaks = c(2015, 2017, 2019, 2021, 2023, 2025)) +
  labs(
    title = "9 位核心球星 11 季逐年能力演化轨迹（2014/15–2024/25，统一 My_xG 口径）",
    subtitle = "横轴为赛季结束年份（2015 即 2014/15 赛季；仅包含单季出场 >= 900 分钟）；黑线为总超额贡献，彩线为三项拆解",
    x = "赛季结束年份",
    y = "每 90 分钟超额贡献（进球数）"
  ) +
  theme_book() +
  theme(legend.position = "bottom")

save_cn_png(fig9, "output/figures/fig09_main11yr_stars_trajectory.png", width = 14.2, height = 9.2)
cat("    [主分析图] 已保存 fig04 ~ fig09 与 06a / 06b 对比表\n")

# ------------------------------------------------------------------------------
# 3. 补充模块 B（StatsBomb 15/16 微观回合级）：导出 06c / 06d 与补充附图 supp03–supp04
# ------------------------------------------------------------------------------
sb_micro <- readRDS("cache/sb1516_micro_decomp.rds")
check_player_matches(sb_micro, names(STARS_SB_11), "player_id", "player_name", "STARS_SB_11")
sb_micro[, short_label := ifelse(
  player_name %in% names(STARS_SB_11), unname(STARS_SB_11[player_name]), player_name
)]

sb_stars <- sb_micro[player_name %in% names(STARS_SB_11)][order(-net_goal_contrib)]
sb_stars[, `:=`(
  Conv_Rate  = ifelse(S_total > 0, G_np_shot / S_total, NA_real_),
  G_minus_xG = eff_total
)]
cols_06c <- c(
  "short_label", "player_name", "player_id", "team_name", "league", "n_poss_total",
  "S_total", "S_off", "S_on", "G_np_shot", "xG_total", "Conv_Rate",
  "xShots_total", "S_excess", "xxG_total", "off_total", "on_total", "vol_total",
  "eff_total", "net_goal_contrib", "teammates_onpitch_S_excess",
  "S_excess_100", "off_total_100", "on_total_100", "vol_total_100", "eff_total_100",
  "net_goal_contrib_100", "teammates_onpitch_S_excess_100"
)
fwrite(
  round_numeric_cols(sb_stars[, ..cols_06c],
                     c("player_id", "n_poss_total", "S_total", "S_off", "S_on", "G_np_shot")),
  "output/tables/06c_suppB_sb1516_stars_compare.csv", bom = TRUE
)

# 补充图 3：左 = 微观产量 vs 效率散点；右 = 6 位 15/16 代表球星条形对照
df_s3a <- tag_focus_and_extremes(sb_micro, "vol_total_100", "eff_total_100",
                                 names(STARS_SB_11), "player_name", label_map = STARS_SB_11,
                                 top_k = AUTO_EXTREME_TOP_K, mode = "both_pos")
ps3_left <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_abline(intercept = c(0, 0.3), slope = -1, linetype = "dotted", color = "#94A3B8", linewidth = 0.45)
ps3_left <- add_highlight_layers(ps3_left, df_s3a, "vol_total_100", "eff_total_100", nudge_box = 0.45) +
  labs(
    title = "回合级产量超额 vs 射门把握效率",
    x = "每百个在场本队回合：机会产量超额 (xG - xxG)/100回合",
    y = "每百回合：射门效率超额 (G - xG)/100回合"
  ) +
  theme_book() +
  theme(legend.position = "bottom")

bar6_df <- sb_stars[short_label %in% STARS_SB_6]
bar6_df[, raw_annot := sprintf(
  "实进/百回: %.2f | 实射/百回: %.2f | 队友超额: %+.2f | 净贡献: %+.2f",
  G_np_shot_100, S_total_100, teammates_onpitch_S_excess_100, net_goal_contrib_100
)]
ps3_right <- build_decomp_bar_plot(
  bar6_df, y_col = "short_label",
  off_col = "off_total_100", on_col = "on_total_100", eff_col = "eff_total_100",
  net_col = "net_goal_contrib_100", annot_col = "raw_annot",
  title_str = "6 位 15/16 核心球星：回合级三分解 vs 实际原始产出",
  subtitle_str = NULL,
  x_str = "每百个本队在场进攻回合的超额净贡献",
  right_pad_mult = 1.38, annot_size = 2.75
)

save_cn_png_pair(
  ps3_left, ps3_right, "output/figures/fig_supp03_micro_scatter_and_stars.png",
  width = 15.6, height = 6.6, widths = c(1.0, 1.12),
  main_title = "补充模块 B（微观回合对照）：控住单回合阵型、反击、比分与防线后的复核结果",
  main_subtitle = sprintf("StatsBomb 2015/16 英/西/意/法 1,517 场合格进攻/中场球员（>= %d 射且 >= %d 回合，n=%d）",
                          min(sb_micro$S_total), min(sb_micro$n_poss_total), nrow(sb_micro))
)

# 补充图 4：左 = 同场 Stint 队友资源倾斜检验；右 = 抢点硬度微观画像
df_s4a <- tag_focus_and_extremes(sb_micro, "S_excess_100", "teammates_onpitch_S_excess_100",
                                 names(STARS_SB_11), "player_name", label_map = STARS_SB_11,
                                 top_k = AUTO_EXTREME_TOP_K, mode = "both_pos")
cor_micro_conc <- cor.test(sb_micro$S_excess_100, sb_micro$teammates_onpitch_S_excess_100)

ps4_left <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_smooth(data = sb_micro, aes(x = S_excess_100, y = teammates_onpitch_S_excess_100),
              method = "lm", se = TRUE, color = "#334155", fill = "#CBD5E1", linewidth = 0.75, alpha = 0.35)
ps4_left <- add_highlight_layers(ps4_left, df_s4a, "S_excess_100", "teammates_onpitch_S_excess_100", nudge_box = 0.45) +
  labs(
    title = sprintf("同场在场回合队友资源倾斜检验 (r = %.3f)", unname(cor_micro_conc$estimate)),
    x = "球员本人每百回合超额射门 (S - xShots)/100回合",
    y = "同时在场其余进攻/中场队友合计超额射门/100回合"
  ) +
  theme_book() +
  theme(legend.position = "bottom")

sb_prof <- fread("output/tables/03a_sb1516_micro_profile.csv")
check_player_matches(sb_prof, names(STARS_SB_11), "player_id", "player_name", "STARS_SB_11_POACH")
sb_prof_stars <- sb_prof[player_name %in% names(STARS_SB_11)][order(-npxg_off)]
sb_prof_stars[, short_label := unname(STARS_SB_11[player_name])]
fwrite(round_numeric_cols(sb_prof_stars, c("player_id", "S_total", "S_off", "S_on", "goals_np")),
       "output/tables/06d_suppB_sb1516_poaching_profile.csv", bom = TRUE)

df_s4b <- tag_focus_and_extremes(sb_prof, "off_first_time_rate", "off_under_pressure_rate",
                                 names(STARS_SB_11), "player_name", label_map = STARS_SB_11,
                                 top_k = AUTO_EXTREME_TOP_K, mode = "both_pos")
ps4_right <- ggplot() +
  geom_point(
    data = df_s4b[point_tier == "背景总体"],
    aes(x = off_first_time_rate, y = off_under_pressure_rate, size = npxg_off, color = point_tier, shape = point_tier),
    alpha = 0.42
  ) +
  geom_point(
    data = df_s4b[point_tier == "正向极值（自动标出）"],
    aes(x = off_first_time_rate, y = off_under_pressure_rate, size = npxg_off),
    shape = 18, color = "#0F172A", stroke = 1.0, show.legend = FALSE
  ) +
  geom_point(
    data = df_s4b[point_tier == "正向极值（自动标出）"],
    aes(x = off_first_time_rate, y = off_under_pressure_rate, size = npxg_off, color = point_tier, shape = point_tier),
    alpha = 0.95
  ) +
  geom_point(
    data = df_s4b[point_tier == "指定球星"],
    aes(x = off_first_time_rate, y = off_under_pressure_rate, size = npxg_off),
    shape = 19, color = "#0F172A", stroke = 1.0, show.legend = FALSE
  ) +
  geom_point(
    data = df_s4b[point_tier == "指定球星"],
    aes(x = off_first_time_rate, y = off_under_pressure_rate, size = npxg_off, color = point_tier, shape = point_tier),
    alpha = 0.95
  ) +
  geom_label_repel(
    data = df_s4b[!is.na(plot_label)],
    aes(x = off_first_time_rate, y = off_under_pressure_rate, label = plot_label, color = point_tier),
    family = CN_FONT_FAMILY, size = 2.8, fontface = "bold",
    fill = "#FFFFFFDC", label.size = NA, label.padding = grid::unit(0.10, "lines"),
    box.padding = 0.48, point.padding = 0.35, min.segment.length = 0,
    segment.color = "#475569", segment.size = 0.42, force = 5.5, max.iter = 20000,
    max.overlaps = Inf, seed = 42, show.legend = FALSE
  ) +
  scale_color_manual(
    name = "样本层级",
    values = c("背景总体" = PAL_BG, "正向极值（自动标出）" = PAL_EXTREME, "指定球星" = PAL_STAR),
    drop = FALSE
  ) +
  scale_shape_manual(
    name = "样本层级",
    values = c("背景总体" = 16, "正向极值（自动标出）" = 18, "指定球星" = 19),
    drop = FALSE
  ) +
  scale_size_continuous(name = "无球累计 npxG", range = c(1.6, 7.0)) +
  scale_x_continuous(labels = function(x) sprintf("%.0f%%", x * 100)) +
  scale_y_continuous(labels = function(x) sprintf("%.0f%%", x * 100)) +
  labs(
    title = "无球抢点硬度：一脚抢射占比 vs 受压迫起脚占比",
    x = "无球射门中“一脚不停球直接抢射 (first_time)”占比",
    y = "无球射门中“受防守贴身压迫起脚 (under_pressure)”占比"
  ) +
  theme_book() +
  theme(legend.position = "bottom", legend.box = "horizontal")

save_cn_png_pair(
  ps4_left, ps4_right, "output/figures/fig_supp04_micro_teammate_and_poaching.png",
  width = 15.4, height = 6.6, widths = c(0.95, 1.08),
  main_title = "补充模块 B（深度结构核验）：同场在场队友资源倾斜对比 & 15/16 无球抢点难度画像",
  main_subtitle = "左：同 Stint 同时在场其余进攻队友精确加总对照；右：合格球员无球抢点（总射 >=25 且无球射 >=15）难度分布"
)

cat("=== [Step 6] 完成！已输出 06a–06d 表与主分析 fig04–09 / 补充 fig_supp03–04 ===\n")
