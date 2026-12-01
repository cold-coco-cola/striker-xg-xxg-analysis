# ==============================================================================
# R/08_inside_vs_outside_box_analysis.R
# 第 8 步：禁区内 vs 禁区外球员射门、产出与终结表现专题对比（11 季统一 My_xG 口径）
#
# 空间界定（基于 105m × 68m 标定坐标，球门中心位于 (105, 34)）：
#   - 禁区内 (Inside Box)：x_m >= 88.49 & abs(y_m - 34.0) <= 20.17（FIFA 16.5m × 40.32m 大禁区）
#   - 小禁区 (6-Yard Box)：x_m >= 99.49 & abs(y_m - 34.0) <= 9.17 （FIFA 5.5m × 18.32m 小禁区）
#   - 禁区外 (Outside Box)：大禁区之外所有非点球、非直接任意球、非乌龙射门
#
# 输出表格：
#   output/tables/08a_box_split_all_players.csv  (S_total >= 150 且 Total_Mins_90 >= 30 全部球员)
#   output/tables/08b_box_split_stars_13.csv     (13 位关注球星详细禁区内外拆解表)
#   output/tables/08c_three_zone_stars_9.csv     (9 位核心球星三分区：小禁区 / 大禁区其余 / 禁区外)
# 输出图表（220 dpi）：
#   output/figures/fig11_box_split_scatter_pair.png
#   output/figures/fig12_box_split_9stars_compare.png
#   output/figures/fig13_box_split_myxg_vs_comm_by_zone.png
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(ggrepel)
})

source("R/helpers.R")
ensure_project_dirs()

MIN_CAREER_SHOTS_BOX <- 150L
MIN_CAREER_MINS90    <- 30
AUTO_EXTREME_TOP_K   <- 2L

STARS_13 <- DEFAULT_STARS_FBREF_13
STARS_9  <- DEFAULT_STARS_FBREF_9

cat("=== [Step 8] 开始 11 季统一禁区内 vs 禁区外球员表现拆解 ===\n")

stopifnot(
  file.exists("cache/understat_shots_with_myxg.rds"),
  file.exists("cache/unified_11yr_panel.rds"),
  file.exists("cache/us_fbref_player_map.rds")
)

us_np   <- readRDS("cache/understat_shots_with_myxg.rds")[!is.na(my_xg) & !is.na(xG)]
panel11 <- readRDS("cache/unified_11yr_panel.rds")[!is.na(Min_Playing) & Min_Playing > 0]
us_map  <- unique(readRDS("cache/us_fbref_player_map.rds"),
                  by = c("player_id", "Squad_clean", "Season_End_Year", "Comp"))

# 精确空间分区：避免边界浮点误差
us_np[, `:=`(
  in_box     = (x_m >= 88.49 & abs(y_m - 34.0) <= 20.17),
  in_sixyard = (x_m >= 99.49 & abs(y_m - 34.0) <= 9.17)
)]
us_np[, zone_3 := factor(
  ifelse(in_sixyard, "1. 小禁区 (0–5.5m)",
         ifelse(in_box, "2. 大禁区其余 (5.5–16.5m)", "3. 禁区外 (>16.5m)")),
  levels = c("1. 小禁区 (0–5.5m)", "2. 大禁区其余 (5.5–16.5m)", "3. 禁区外 (>16.5m)")
)]

# 将射门与 11 季统一出场分钟严格锁定在同一批 (player_fbid, Squad_clean, Season_End_Year, Comp) 上
us_fb <- merge(
  us_np, us_map,
  by = c("player_id", "Squad_clean", "Season_End_Year", "Comp"),
  all.x = FALSE
)
valid_cells <- unique(panel11[, .(player_fbid, Squad_clean, Season_End_Year, Comp)])
us_fb <- merge(us_fb, valid_cells, by = c("player_fbid", "Squad_clean", "Season_End_Year", "Comp"), all.x = FALSE)

# 球员主名称与总出场 90 分钟数（同一 player_fbid 跨 11 季汇总）
ply_meta <- panel11[order(-Min_Playing), .(
  Player        = Player[1],
  Primary_Pos   = as.character(pos_group[1]),
  Total_Mins_90 = sum(Min_Playing / 90),
  Seasons       = uniqueN(Season_End_Year)
), by = player_fbid]

# ------------------------------------------------------------------------------
# 1. 按球员汇总禁区内 (in) vs 禁区外 (out) 全维度指标
# ------------------------------------------------------------------------------
box_ply <- us_fb[, .(
  S_total           = .N,
  S_in              = sum(in_box),
  S_out             = sum(!in_box),
  G_total           = sum(y_goal),
  G_in              = sum(y_goal[in_box]),
  G_out             = sum(y_goal[!in_box]),
  My_xG_in          = sum(my_xg[in_box]),
  My_xG_out         = sum(my_xg[!in_box]),
  Comm_xG_in        = sum(xG[in_box]),
  Comm_xG_out       = sum(xG[!in_box]),
  Offball_shots_in  = sum(in_box & shot_mode_us == "offball"),
  Offball_shots_out = sum(!in_box & shot_mode_us == "offball")
), by = player_fbid]

box_ply <- merge(ply_meta, box_ply, by = "player_fbid", all.x = FALSE)

box_ply[, `:=`(
  share_in_shots    = S_in / S_total,
  share_in_goals    = ifelse(G_total > 0, G_in / G_total, NA_real_),
  Offball_share_in  = ifelse(S_in  > 0, Offball_shots_in  / S_in,  NA_real_),
  Offball_share_out = ifelse(S_out > 0, Offball_shots_out / S_out, NA_real_),
  Conv_in           = ifelse(S_in  > 0, G_in  / S_in,  NA_real_),
  Conv_out          = ifelse(S_out > 0, G_out / S_out, NA_real_),
  q_in              = ifelse(S_in  > 0, My_xG_in  / S_in,  NA_real_),
  q_out             = ifelse(S_out > 0, My_xG_out / S_out, NA_real_),
  Eff_my_in         = G_in  - My_xG_in,
  Eff_my_out        = G_out - My_xG_out,
  Eff_comm_in       = G_in  - Comm_xG_in,
  Eff_comm_out      = G_out - Comm_xG_out,
  S_in_90           = S_in / Total_Mins_90,
  S_out_90          = S_out / Total_Mins_90,
  G_in_90           = G_in / Total_Mins_90,
  G_out_90          = G_out / Total_Mins_90,
  My_xG_in_90       = My_xG_in / Total_Mins_90,
  My_xG_out_90      = My_xG_out / Total_Mins_90,
  Eff_my_in_90      = (G_in  - My_xG_in)  / Total_Mins_90,
  Eff_my_out_90     = (G_out - My_xG_out) / Total_Mins_90
)]

round_dt <- function(d, keep_int = character(0), dig = 4L) {
  out <- copy(d)
  for (cc in names(out)) if (is.numeric(out[[cc]]) && !(cc %in% keep_int)) out[, (cc) := round(get(cc), dig)]
  out
}

box_bg <- box_ply[S_total >= MIN_CAREER_SHOTS_BOX & Total_Mins_90 >= MIN_CAREER_MINS90][order(-G_total)]
stopifnot(all(STARS_13 %in% box_bg$Player), all(STARS_9 %in% box_bg$Player))

int_cols <- c("Seasons", "S_total", "S_in", "S_out", "G_total", "G_in", "G_out",
              "Offball_shots_in", "Offball_shots_out")
fwrite(round_dt(box_bg, int_cols), "output/tables/08a_box_split_all_players.csv", bom = TRUE)
fwrite(round_dt(box_bg[Player %in% STARS_13][order(-G_total)], int_cols),
       "output/tables/08b_box_split_stars_13.csv", bom = TRUE)

# 9 位核心球星三分区明细表（小禁区 / 大禁区其余 / 禁区外）
z3_stars <- us_fb[player_fbid %in% box_bg[Player %in% STARS_9]$player_fbid, .(
  shots     = .N,
  goals     = sum(y_goal),
  my_xg     = sum(my_xg),
  comm_xg   = sum(xG),
  conv_rate = mean(y_goal),
  mean_myxg = mean(my_xg),
  g_minus_myxg   = sum(y_goal) - sum(my_xg),
  g_minus_commxg = sum(y_goal) - sum(xG),
  offball_share  = mean(shot_mode_us == "offball")
), by = .(player_fbid, zone_3)]
z3_stars <- merge(ply_meta[, .(player_fbid, Player)], z3_stars, by = "player_fbid")[order(Player, zone_3)]
fwrite(round_dt(z3_stars, c("shots", "goals")), "output/tables/08c_three_zone_stars_9.csv", bom = TRUE)

# ------------------------------------------------------------------------------
# 2. fig11：全样本散点双联图 —— 禁区内 vs 禁区外（左：射门频率；右：超额终结效率）
# ------------------------------------------------------------------------------
df_11a <- tag_focus_and_extremes(box_bg, "S_in_90", "S_out_90", STARS_13, "Player",
                                 top_k = AUTO_EXTREME_TOP_K, mode = "both_pos")
p11_left <- ggplot() +
  geom_vline(xintercept = median(box_bg$S_in_90), linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_hline(yintercept = median(box_bg$S_out_90), linetype = "dashed", color = "#64748B", linewidth = 0.45)
p11_left <- add_highlight_layers(p11_left, df_11a, "S_in_90", "S_out_90", nudge_box = 0.48) +
  labs(
    title = "禁区选位偏好：每 90 分钟禁区内射门 vs 禁区外射门",
    x = "每 90 分钟禁区内射门次数 (S_in / 90)",
    y = "每 90 分钟禁区外射门次数 (S_out / 90)"
  ) +
  theme_book() + theme(legend.position = "bottom")

df_11b <- tag_focus_and_extremes(box_bg, "Eff_my_in_90", "Eff_my_out_90", STARS_13, "Player",
                                 top_k = AUTO_EXTREME_TOP_K, mode = "both_pos")
p11_right <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_abline(intercept = 0, slope = -1, linetype = "dotted", color = "#94A3B8", linewidth = 0.45)
p11_right <- add_highlight_layers(p11_right, df_11b, "Eff_my_in_90", "Eff_my_out_90", nudge_box = 0.48) +
  labs(
    title = "终结手感分区：禁区内 (G - My_xG)/90 vs 禁区外 (G - My_xG)/90",
    x = "每 90 分钟禁区内超额终结 (G_in - My_xG_in)/90",
    y = "每 90 分钟禁区外超额终结 (G_out - My_xG_out)/90"
  ) +
  theme_book() + theme(legend.position = "bottom")

save_cn_png_pair(
  p11_left, p11_right, "output/figures/fig11_box_split_scatter_pair.png",
  width = 15.6, height = 6.7, widths = c(1, 1),
  main_title = "空间视角解构射手类型：禁区内 vs 禁区外射门频率与超额终结（2014/15–2024/25，11 季）",
  main_subtitle = sprintf("统一自建 My_xG 口径（非点球非直接任意球，累计 >=%d 射且 >=%d 个90分钟，n=%d）；红点为 13 球星，绿菱形为正向极值",
                          MIN_CAREER_SHOTS_BOX, MIN_CAREER_MINS90, nrow(box_bg))
)

# ------------------------------------------------------------------------------
# 3. fig12：9 位核心球星禁区内 vs 禁区外（左：射门结构比例；右：终结超额对比）
# ------------------------------------------------------------------------------
b9 <- copy(box_bg[Player %in% STARS_9])
setorder(b9, share_in_shots)
b9[, p_fac := factor(Player, levels = Player)]

b9_share <- rbind(
  b9[, .(p_fac, zone = "禁区内射门", share = share_in_shots)],
  b9[, .(p_fac, zone = "禁区外远射", share = 1 - share_in_shots)]
)
b9_share[, zone := factor(zone, levels = c("禁区外远射", "禁区内射门"))]
b9[, share_lbl := sprintf("内: %d射/%d球 (%.1f%%) | 外: %d射/%d球 (%.1f%%)",
                          S_in, G_in, Conv_in * 100, S_out, G_out, Conv_out * 100)]

p12_left <- ggplot() +
  geom_col(data = b9_share, aes(x = p_fac, y = share, fill = zone), width = 0.64, alpha = 0.92) +
  geom_text(
    data = b9,
    aes(x = p_fac, y = 0.03, label = sprintf("%.1f%%", share_in_shots * 100)),
    hjust = 0, size = 2.95, fontface = "bold", color = "#FFFFFF", family = CN_FONT_FAMILY
  ) +
  geom_text(
    data = b9,
    aes(x = p_fac, y = 1.03, label = share_lbl),
    hjust = 0, size = 2.75, color = "#1E293B", family = CN_FONT_FAMILY
  ) +
  coord_flip() +
  scale_fill_manual(name = NULL, values = c("禁区内射门" = PAL_OFF, "禁区外远射" = PAL_ON),
                    breaks = c("禁区内射门", "禁区外远射")) +
  scale_y_continuous(breaks = c(0, 0.25, 0.5, 0.75, 1.0),
                     labels = c("0%", "25%", "50%", "75%", "100%"),
                     limits = c(0, 2.02)) +
  labs(
    title = "射门区域分布（按禁区内射门占比排序）与原始转化率",
    x = NULL, y = "禁区内 vs 禁区外射门占总射门比例"
  ) +
  theme_book() +
  theme(legend.position = "bottom", panel.grid.major.y = element_blank(),
        axis.text.y = element_text(face = "bold", size = 9.8, color = "#0F172A"))

b9_eff <- rbind(
  b9[, .(p_fac, zone = "禁区内超额终结 (G_in - My_xG_in)",  val = Eff_my_in)],
  b9[, .(p_fac, zone = "禁区外超额终结 (G_out - My_xG_out)", val = Eff_my_out)]
)
b9_eff[, zone := factor(zone, levels = c("禁区外超额终结 (G_out - My_xG_out)",
                                         "禁区内超额终结 (G_in - My_xG_in)"))]

p12_right <- ggplot(b9_eff, aes(x = p_fac, y = val, fill = zone)) +
  geom_hline(yintercept = 0, color = "#334155", linewidth = 0.55) +
  geom_col(position = position_dodge(width = 0.72), width = 0.64, alpha = 0.92) +
  geom_text(
    aes(label = sprintf("%+.1f", val), hjust = ifelse(val >= 0, -0.15, 1.15)),
    position = position_dodge(width = 0.72), size = 2.8,
    color = "#1E293B", family = CN_FONT_FAMILY
  ) +
  coord_flip() +
  scale_fill_manual(name = NULL, values = c(
    "禁区内超额终结 (G_in - My_xG_in)"   = PAL_OFF,
    "禁区外超额终结 (G_out - My_xG_out)" = PAL_EFF
  ), breaks = c("禁区内超额终结 (G_in - My_xG_in)", "禁区外超额终结 (G_out - My_xG_out)")) +
  scale_y_continuous(expand = expansion(mult = c(0.16, 0.18))) +
  labs(
    title = "11 季累计终结超额：禁区内 vs 禁区外 (G - My_xG)",
    x = NULL, y = "实际进球减去自建 My_xG 累计净贡献（球）"
  ) +
  theme_book() +
  theme(legend.position = "bottom", panel.grid.major.y = element_blank(),
        axis.text.y = element_text(face = "bold", size = 9.8, color = "#0F172A"))

save_cn_png_pair(
  p12_left, p12_right, "output/figures/fig12_box_split_9stars_compare.png",
  width = 16.0, height = 6.8, widths = c(1.12, 0.98),
  main_title = "9 位核心球星禁区内 vs 禁区外专项剖析（2014/15–2024/25 全 11 季统一口径）",
  main_subtitle = "左：纯禁区猎手 vs 大量禁区外发炮手的结构分界；右：禁区内把握良机与禁区外“世界波”超额收益拆解"
)

# ------------------------------------------------------------------------------
# 4. fig13：禁区内 & 禁区外各自检验 实际进球 vs 商业 Understat xG vs 自建 My_xG
# ------------------------------------------------------------------------------
setorder(b9, G_in)
b9_in_ord <- levels(factor(b9$Player, levels = b9$Player))
m_lvls <- c("自建透明 My_xG", "商业 Understat xG", "实际非点球进球")

in_long <- rbindlist(list(
  b9[, .(Player = factor(Player, levels = b9_in_ord), metric = m_lvls[1], val = My_xG_in)],
  b9[, .(Player = factor(Player, levels = b9_in_ord), metric = m_lvls[2], val = Comm_xG_in)],
  b9[, .(Player = factor(Player, levels = b9_in_ord), metric = m_lvls[3], val = G_in)]
))
in_long[, metric := factor(metric, levels = m_lvls)]

p13_left <- ggplot(in_long, aes(x = Player, y = val, fill = metric)) +
  geom_col(position = position_dodge(width = 0.76), width = 0.68, alpha = 0.93) +
  geom_text(aes(label = sprintf("%.1f", val)),
            position = position_dodge(width = 0.76), hjust = -0.14,
            size = 2.7, color = "#1E293B", family = CN_FONT_FAMILY) +
  coord_flip() +
  scale_fill_manual(name = NULL, values = c(
    "实际非点球进球"   = "#1E293B",
    "商业 Understat xG" = PAL_EFF,
    "自建透明 My_xG"    = PAL_OFF
  ), breaks = rev(m_lvls)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.16))) +
  labs(title = "禁区内 (Inside Box)：实际进球 vs 商业 xG vs 自建 My_xG",
       x = NULL, y = "11 季禁区内累计（球）") +
  theme_book() +
  theme(legend.position = "bottom", panel.grid.major.y = element_blank(),
        axis.text.y = element_text(face = "bold", size = 9.8, color = "#0F172A"))

setorder(b9, G_out)
b9_out_ord <- levels(factor(b9$Player, levels = b9$Player))
out_long <- rbindlist(list(
  b9[, .(Player = factor(Player, levels = b9_out_ord), metric = m_lvls[1], val = My_xG_out)],
  b9[, .(Player = factor(Player, levels = b9_out_ord), metric = m_lvls[2], val = Comm_xG_out)],
  b9[, .(Player = factor(Player, levels = b9_out_ord), metric = m_lvls[3], val = G_out)]
))
out_long[, metric := factor(metric, levels = m_lvls)]

p13_right <- ggplot(out_long, aes(x = Player, y = val, fill = metric)) +
  geom_col(position = position_dodge(width = 0.76), width = 0.68, alpha = 0.93) +
  geom_text(aes(label = sprintf("%.1f", val)),
            position = position_dodge(width = 0.76), hjust = -0.14,
            size = 2.7, color = "#1E293B", family = CN_FONT_FAMILY) +
  coord_flip() +
  scale_fill_manual(name = NULL, values = c(
    "实际非点球进球"   = "#1E293B",
    "商业 Understat xG" = PAL_EFF,
    "自建透明 My_xG"    = PAL_OFF
  ), breaks = rev(m_lvls)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(title = "禁区外 (Outside Box)：实际进球 vs 商业 xG vs 自建 My_xG",
       x = NULL, y = "11 季禁区外累计（球，不含直接任意球）") +
  theme_book() +
  theme(legend.position = "bottom", panel.grid.major.y = element_blank(),
        axis.text.y = element_text(face = "bold", size = 9.8, color = "#0F172A"))

save_cn_png_pair(
  p13_left, p13_right, "output/figures/fig13_box_split_myxg_vs_comm_by_zone.png",
  width = 16.0, height = 6.9, widths = c(1, 1),
  main_title = "分区域对照：禁区内 vs 禁区外的实际进球、商业 Understat xG 与自建 My_xG",
  main_subtitle = "左右各自按该区域实际非点球进球排序；可直观看出两类 xG 差异主要集中在禁区内还是禁区外"
)

cat("=== [Step 8] 完成！已输出 08a–08c 表与 fig11–fig13 ===\n")
