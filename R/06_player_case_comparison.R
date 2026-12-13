# ==============================================================================
# R/06_player_case_comparison.R
# 第 6 步：10 季完整统一主分析成套图集 (fig04–fig09) + 补充模块 B 微观附图 + 原始核对表
#
# 主分析图集（Understat 原生 xG + 比赛级 PPML 基准，2014/15–2023/24 完整 10 季）：
#   fig04_main10yr_volume_vs_efficiency.png   (产量 vs 效率)
#   fig05_main10yr_offball_vs_onball.png      (无球 vs 有球)
#   fig06_main10yr_qty_vs_quality.png         (数量超额 vs 位置质量超额)
#   fig07_main10yr_usage_concentration.png    (防资源倾斜：个人 vs 其余锋线队友)
#   fig08_main10yr_stars_decomp_bar.png       (8 核心球星三分解 + 原始数值与队友对照)
#   fig08b_main10yr_stars_offball_bar.png     (8 核心球星无球创造)
#   fig08c_main10yr_stars_onball_bar.png      (8 核心球星有球自创)
#   fig08d_main10yr_stars_finishing_bar.png   (8 核心球星射门把握效率)
#   fig08e_main10yr_messi_ronaldo_zscores.png (梅西与 C 罗的锋线同侪标准分)
#   fig08f–08i_main10yr_dist_*.png            (梅西与 C 罗在 266 名长期前场主力中的分布定位)
#   fig09_main10yr_stars_trajectory.png       (8 核心球星 10 季年度生涯轨迹 2×4 分面图)
# 补充模块 B 附图（StatsBomb 15/16 微观回合级）：
#   fig_supp03a_micro_volume_vs_efficiency.png(微观产量 vs 效率)
#   fig_supp03b_micro_stars_decomp_bar.png    (6 位核心球星回合级三分解条形图)
#   fig_supp04_micro_teammate_tilt.png        (同场在场回合队友资源倾斜检验)
# 输出表格：
#   output/tables/06a_main10yr_stars_career_compare.csv
#   output/tables/06b_main10yr_stars_by_season.csv
#   output/tables/06c_suppB_sb1516_stars_compare.csv
#   output/tables/06e_main10yr_messi_ronaldo_zscores.csv
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(ggrepel)
})

source("R/helpers.R")
ensure_project_dirs()

# ---------------- 用户可自由调整的球星名单与门槛参数 ----------------
MIN_CAREER_MINS90  <- 30   # 10 季主分析散点背景总体样本最低合计出场 (90 分钟场次)
MIN_PEER_RANK_MINS90 <- 100 # 球员标准分与同侪排名的主参照最低合计出场 (90 分钟场次)
AUTO_EXTREME_TOP_K <- 2L   # 正向极值排名时每轴取前 k 名，再按白名单保留标签

STARS_FBREF_8  <- DEFAULT_STARS_FBREF_8
# 06a、06b 保留原有案例名单。
REPORT_PLAYERS <- c(STARS_FBREF_8, "Victor Osimhen", "Darwin Núñez", "Timo Werner")
STARS_SB_9     <- DEFAULT_STARS_SB_9
STARS_SB_6     <- DEFAULT_STARS_SB_6

cat("=== [Step 6] 开始生成 10 季统一主分析图集与补充模块 B 微观附图 ===\n")

stopifnot(
  file.exists("cache/unified_10yr_decomp_panel.rds"),
  file.exists("cache/match_10yr_panel.rds"),
  file.exists("cache/sb1516_micro_decomp.rds")
)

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

# Values to the right of the bars share fixed column centres and headers.
build_decomp_bar_plot <- function(d, players, metrics, stats, title, subtitle, x_title, source) {
  ord <- order(d[[metrics[4]]])
  d <- d[ord]
  components <- c("无球创造", "有球自创", "射门把握效率")
  parts <- rbindlist(lapply(seq_along(components), function(i) {
    data.table(row = seq_len(nrow(d)), component = components[i], value = d[[metrics[i]]])
  }))
  parts[, component := factor(component, levels = components)]
  extents <- parts[, .(lo = sum(pmin(value, 0)), hi = sum(pmax(value, 0))), by = row]
  bar_range <- range(extents$lo, extents$hi)
  span <- diff(bar_range)
  # Allocate the right half to an aligned table. Keep axis ticks under the bars.
  table_x <- bar_range[2] + span * seq(0.20, 1.12, length.out = ncol(stats))
  limits <- c(bar_range[1] - span * 0.04, max(table_x) + span * 0.14)
  ticks <- pretty(bar_range, n = 4)
  ann <- rbindlist(lapply(seq_along(table_x), function(j) {
    data.table(x = table_x[j], row = seq_len(nrow(d)), label = stats[[j]][ord])
  }))
  ggplot(parts, aes(value, row)) +
    geom_col(aes(fill = component), orientation = "y", width = 0.56) +
    geom_vline(xintercept = 0, linewidth = 0.45, color = "#64748B") +
    geom_point(data = d, aes(x = .data[[metrics[4]]], y = seq_len(nrow(d)), shape = "净贡献"),
               size = 3.8, color = "#0F172A") +
    geom_text(data = ann, aes(x, row, label = label), family = CN_FONT_FAMILY,
              size = 4, color = "#334155") +
    annotate("text", x = table_x, y = nrow(d) + 0.77, label = names(stats),
             size = 3.9, family = CN_FONT_FAMILY, fontface = "bold", color = "#475569") +
    scale_fill_manual(NULL, values = setNames(c(PAL_OFF, PAL_ON, PAL_EFF), components)) +
    scale_shape_manual(NULL, values = c("净贡献" = 18)) +
    scale_x_continuous(breaks = ticks[ticks >= limits[1] & ticks <= bar_range[2]]) +
    labs(title = title, subtitle = subtitle, caption = source, x = x_title) +
    theme_book() + star_rows(d[[players]], limits, headers = TRUE)
}

# ------------------------------------------------------------------------------
# 1. 主分析层：读取 10 季完整统一面板（2014/15–2023/24，Understat 原生 xG + PPML）
# ------------------------------------------------------------------------------
dt_main <- readRDS("cache/unified_10yr_decomp_panel.rds")
check_player_matches(dt_main, REPORT_PLAYERS, "player_fbid", "Player", "STARS_11_10YR")
check_player_matches(dt_main, STARS_FBREF_8,  "player_fbid", "Player", "STARS_8_10YR")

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
  Actual_xG                 = sum(xG_total),
  Actual_xG_off             = sum(xG_off),
  Actual_xG_on              = sum(xG_on),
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
  Actual_xG_90        = Actual_xG / Total_Mins_90,
  Actual_Conv_Rate    = ifelse(Actual_Shots > 0, Actual_G_np / Actual_Shots, NA_real_),
  Actual_xG_per_Shot  = ifelse(Actual_Shots > 0, Actual_xG / Actual_Shots, NA_real_),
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
career_stars <- career_m[Player %in% REPORT_PLAYERS][order(-net_goal_contrib_90)]
main_ligue1_ids <- union(
  ligue1_majority_ids(dt_main, "player_fbid", "Comp", "Mins_90"),
  ligue1_majority_ids(dt_main, "player_fbid", "Comp", "S_total")
)
main_ligue1_names <- career_bg[player_fbid %in% main_ligue1_ids, Player]

cols_06a <- c(
  "Player", "player_fbid", "Primary_Pos", "Seasons", "Season_Span", "Age_Span", "Squads", "Total_Mins_90",
  "Actual_G_np", "Actual_Shots", "Actual_S_off", "Actual_S_on",
  "Actual_xG", "Actual_PKwon",
  "Actual_Conv_Rate", "Actual_xG_per_Shot", "Actual_G_np_90", "Actual_Shots_90", "Actual_xG_90",
  "xShots_total", "S_excess", "S_excess_90", "xxG_total",
  "off_qty_90", "off_qual_90", "off_total_90",
  "on_qty_90", "on_qual_90", "on_total_90",
  "qty_total_90", "qual_total_90", "vol_total_90", "eff_total_90",
  "net_goal_contrib_90", "Teammates_Att_S_Excess_90", "Teammates_All_S_Excess_90"
)
fwrite(
  round_numeric_cols(career_stars[, ..cols_06a],
                     c("Seasons", "Actual_G_np", "Actual_Shots", "Actual_S_off", "Actual_S_on", "Actual_PKwon")),
  "output/tables/06a_main10yr_stars_career_compare.csv", bom = TRUE
)

season_stars <- dt_main[Player %in% REPORT_PLAYERS][order(Player, Season_End_Year)]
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
  "output/tables/06b_main10yr_stars_by_season.csv", bom = TRUE
)

# ------------------------------------------------------------------------------
# 2. 绘制主分析图集 fig04–fig09（全 10 季完整口径：2014/15–2023/24）
# ------------------------------------------------------------------------------
# 图 4：产量超额 vs 效率超额
df_f4 <- tag_focus_and_extremes(career_bg, "vol_total_90", "eff_total_90",
                                STARS_FBREF_8, "Player", top_k = AUTO_EXTREME_TOP_K, mode = "both_pos",
                                exclude_ext_vec = main_ligue1_names)
fig4 <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_abline(intercept = c(0, 0.2, 0.4), slope = -1, linetype = "dotted", color = "#94A3B8", linewidth = 0.5)
fig4 <- add_highlight_layers(fig4, df_f4, "vol_total_90", "eff_total_90", nudge_box = 0.50) +
  labs(title = "产量 vs 效率", subtitle = PERIOD_MAIN, caption = SOURCE_MAIN,
       x = "机会产量  (xG − xxG) / 90", y = "射门把握  (G − xG) / 90") +
  theme_book() +
  theme(legend.position = "bottom")
save_cn_png(fig4, "output/figures/fig04_main10yr_volume_vs_efficiency.png")

# 图 5：无球创造 vs 有球自创
df_f5 <- tag_focus_and_extremes(career_bg, "off_total_90", "on_total_90",
                                STARS_FBREF_8, "Player", top_k = AUTO_EXTREME_TOP_K, mode = "both_pos",
                                exclude_ext_vec = main_ligue1_names)
fig5 <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_abline(intercept = 0, slope = 1, linetype = "dotted", color = "#94A3B8", linewidth = 0.45)
fig5 <- add_highlight_layers(fig5, df_f5, "off_total_90", "on_total_90", nudge_box = 0.50) +
  labs(title = "无球 vs 有球", subtitle = PERIOD_MAIN, caption = SOURCE_MAIN,
       x = "无球创造  (xG_off − xxG_off) / 90", y = "有球自创  (xG_on − xxG_on) / 90") +
  theme_book() +
  theme(legend.position = "bottom")
save_cn_png(fig5, "output/figures/fig05_main10yr_offball_vs_onball.png")

# 图 6：数量超额 vs 位置质量超额
df_f6 <- tag_focus_and_extremes(career_bg, "qty_total_90", "qual_total_90",
                                STARS_FBREF_8, "Player", top_k = AUTO_EXTREME_TOP_K, mode = "both_pos",
                                exclude_ext_vec = main_ligue1_names)
fig6 <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_abline(intercept = c(0, 0.2, 0.4), slope = -1, linetype = "dotted", color = "#94A3B8", linewidth = 0.5)
fig6 <- add_highlight_layers(fig6, df_f6, "qty_total_90", "qual_total_90", nudge_box = 0.50) +
  labs(title = "数量 vs 质量", subtitle = PERIOD_MAIN, caption = SOURCE_MAIN,
       x = "数量贡献  (S − xShots) × q0 / 90", y = "位置质量贡献  S × (q − q0) / 90") +
  theme_book() +
  theme(legend.position = "bottom")
save_cn_png(fig6, "output/figures/fig06_main10yr_qty_vs_quality.png")

# 图 7：防“资源倾斜”检验
bg_conc <- career_bg[!is.na(Teammates_Att_S_Excess_90)]
df_f7 <- tag_focus_and_extremes(bg_conc, "S_excess_90", "Teammates_Att_S_Excess_90",
                                STARS_FBREF_8, "Player", top_k = AUTO_EXTREME_TOP_K, mode = "both_pos",
                                exclude_ext_vec = bg_conc[player_fbid %in% main_ligue1_ids, Player])
cor_m_conc <- cor.test(bg_conc$S_excess_90, bg_conc$Teammates_Att_S_Excess_90)
fig7 <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_smooth(data = bg_conc, aes(x = S_excess_90, y = Teammates_Att_S_Excess_90),
              method = "lm", formula = y ~ x, se = TRUE, color = "#334155", fill = "#CBD5E1", linewidth = 0.75, alpha = 0.35)
fig7 <- add_highlight_layers(fig7, df_f7, "S_excess_90", "Teammates_Att_S_Excess_90", nudge_box = 0.50) +
  labs(title = "个人 vs 锋线队友", subtitle = PERIOD_MAIN, caption = SOURCE_MAIN,
       x = "个人超额射门 / 90", y = "其余锋线队友人均超额射门 / 90") +
  theme_book() +
  theme(legend.position = "bottom")
save_cn_png(fig7, "output/figures/fig07_main10yr_usage_concentration.png")

# 图 8：8 位核心对照球星横向三分解对照 + 实际数值与队友挤出对照
bar8_df <- career_m[Player %in% STARS_FBREF_8]
stats8 <- bar8_df[, .(进球 = sprintf("%.2f", Actual_G_np_90), 射门 = sprintf("%.2f", Actual_Shots_90),
                      转化率 = sprintf("%.1f%%", Actual_Conv_Rate * 100),
                      队友超额射门 = sprintf("%+.2f", Teammates_Att_S_Excess_90))]
fig8 <- build_decomp_bar_plot(
  bar8_df, "Player", c("off_total_90", "on_total_90", "eff_total_90", "net_goal_contrib_90"),
  stats8, "球星进球贡献", paste("(G − xxG) / 90 ·", PERIOD_MAIN), "每 90 分钟超额贡献", SOURCE_MAIN
)
save_cn_png(fig8, "output/figures/fig08_main10yr_stars_decomp_bar.png")

# 图 8b–8e、表 06e：先按逐场分钟确定锋线角色，再按球员生涯每 90 分钟值比较。
front3_roles <- readRDS("cache/match_10yr_panel.rds")[, {
  w_cf <- pmax(0, 1 - (w_wf + w_wam + w_am + w_wm + w_cm_dm + w_def))
  .(front3_share = safe_wmean(w_cf + w_wf + w_wam, minutes_played))
}, by = player_fbid]

all_30 <- career_m[Total_Mins_90 >= 30]
all_100 <- career_m[Total_Mins_90 >= MIN_PEER_RANK_MINS90]
front3_career <- career_m[front3_roles[front3_share >= 0.50], on = "player_fbid", nomatch = NULL]
front3_30 <- front3_career[Total_Mins_90 >= 30]
front3_100 <- front3_career[Total_Mins_90 >= MIN_PEER_RANK_MINS90]
metric_labels <- c(
  net_goal_contrib_90 = "净进球贡献", off_total_90 = "无球创造",
  on_total_90 = "有球自创", eff_total_90 = "射门把握效率"
)
pair_names <- c("Cristiano Ronaldo", "Lionel Messi")
pair_stars <- bar8_df[match(pair_names, Player)]

score_against_pool <- function(pool, id, label, weighting) {
  weighted <- weighting == "mins_weighted"
  w <- if (weighted) pool$Total_Mins_90 else rep(1, nrow(pool))
  rbindlist(lapply(names(metric_labels), function(metric_id) {
    x <- pool[[metric_id]]
    values <- pair_stars[[metric_id]]
    stopifnot(length(x) >= 2L, all(is.finite(x)), all(is.finite(values)))
    mu <- if (weighted) weighted.mean(x, w) else mean(x)
    centered <- x - mu
    # 加权样本标准差采用可靠性权重修正，等权时分母为 n - 1。
    sigma <- if (weighted) sqrt(sum(w * centered^2) / (sum(w) - sum(w^2) / sum(w))) else sd(x)
    stopifnot(is.finite(sigma), sigma > 0)
    data.table(
      pool_id = id, pool_label = label, weighting = weighting, n_pool = length(x),
      Player = pair_stars$Player, metric = metric_id, metric_label = unname(metric_labels[metric_id]),
      player_val = values, pool_mean = mu, pool_sd = sigma, z_score = (values - mu) / sigma,
      rank_in_pool = vapply(values, function(value) 1L + sum(x > value), integer(1)),
      percentile = vapply(values, function(value) 100 * sum(w[x <= value]) / sum(w), numeric(1)),
      pool_skewness = weighted.mean(centered^3, w) / weighted.mean(centered^2, w)^1.5
    )
  }))
}

primary_label <- sprintf("11footy 长出场锋线同侪（累计至少 %d×90 分钟）", MIN_PEER_RANK_MINS90)
primary_z <- score_against_pool(front3_100, "front3_100", primary_label, "unweighted")
zscores <- rbindlist(list(
  primary_z,
  score_against_pool(front3_100, "front3_100", primary_label, "mins_weighted"),
  score_against_pool(front3_30, "front3_30", "11footy 锋线同侪（累计至少 30×90 分钟）", "unweighted"),
  score_against_pool(all_100, "all_100",
                     sprintf("全位置背景球员（累计至少 %d×90 分钟）", MIN_PEER_RANK_MINS90), "unweighted"),
  score_against_pool(all_30, "all_30", "全位置背景球员（累计至少 30×90 分钟）", "unweighted")
))
fwrite(zscores, "output/tables/06e_main10yr_messi_ronaldo_zscores.csv", bom = TRUE)
primary_stats <- unique(primary_z[, .(metric, metric_label, pool_mean, pool_sd)])
primary_n <- nrow(front3_100)

metric_formulas <- c(
  net_goal_contrib_90 = "(G − xxG) / 90",
  off_total_90        = "(xG_off − xxG_off) / 90",
  on_total_90         = "(xG_on − xxG_on) / 90",
  eff_total_90        = "(G − xG) / 90"
)

# 图 8b / 8c / 8d：8 位核心球星三项独立柱状图（左侧圆形头像 + 大号中文简称）
build_star_metric_bar <- function(metric_id, positive_fill) {
  stat <- primary_stats[metric == metric_id]
  bars <- bar8_df[, .(Player, value = get(metric_id))]
  setorder(bars, value, Player)
  bars[, row := seq_len(.N)]
  value_range <- range(0, bars$value, stat$pool_mean)
  span <- diff(value_range)
  bars[, `:=`(
    z = (value - stat$pool_mean) / stat$pool_sd,
    label = sprintf("%+.3f  (%+.2f SD)", value, (value - stat$pool_mean) / stat$pool_sd),
    label_x = value + ifelse(value < 0, -0.025, 0.025) * span,
    label_hjust = as.numeric(value < 0)
  )]
  x_limits <- value_range + c(if (any(bars$value < 0)) -0.44 else -0.04, 0.42) * span
  mean_label <- sprintf("前场主力均值 %+.4f", stat$pool_mean)

  ggplot(bars, aes(x = value, y = row)) +
    geom_col(aes(fill = value < 0), orientation = "y", width = 0.56) +
    geom_vline(xintercept = 0, color = "#334155", linewidth = 0.55) +
    geom_vline(data = stat, aes(xintercept = pool_mean, linetype = mean_label),
               color = "#475569", linewidth = 0.75, show.legend = TRUE) +
    geom_text(aes(x = label_x, label = label, hjust = label_hjust),
              family = CN_FONT_FAMILY, size = 4.2, fontface = "bold", color = "#1E293B") +
    scale_fill_manual(values = c("FALSE" = positive_fill, "TRUE" = "#64748B"), guide = "none") +
    scale_linetype_manual(name = NULL, values = "dashed") +
    scale_x_continuous(breaks = pretty(value_range, n = 5), labels = scales::label_number(accuracy = 0.01)) +
    labs(
      title = stat$metric_label,
      subtitle = sprintf("%s · %s", unname(metric_formulas[metric_id]), PERIOD_MAIN),
      caption = SOURCE_MAIN,
      x = "每 90 分钟超额贡献（进球）"
    ) +
    theme_book() +
    star_rows(bars$Player, x_limits)
}

save_cn_png(build_star_metric_bar("off_total_90", PAL_OFF),
            "output/figures/fig08b_main10yr_stars_offball_bar.png")
save_cn_png(build_star_metric_bar("on_total_90", PAL_ON),
            "output/figures/fig08c_main10yr_stars_onball_bar.png")
save_cn_png(build_star_metric_bar("eff_total_90", PAL_EFF),
            "output/figures/fig08d_main10yr_stars_finishing_bar.png")

# 图 8e：梅西 vs C罗 四维标准分独立对比图（带双球星圆形头像徽章）
pair_colors <- c("C罗" = PAL_SPECIAL, "梅西" = PAL_ON)
pair_bars <- copy(primary_z)
pair_bars[, `:=`(
  star = unname(STAR_CN_SHORT_MAP[Player]),
  row = match(metric, rev(names(metric_labels))) + ifelse(Player == pair_names[1], 0.18, -0.18),
  label = sprintf("%+.2f SD · 第 %d/%d", z_score, rank_in_pool, n_pool)
)]
z_max <- max(pair_bars$z_score)
z_limits <- c(0, z_max * 1.42)
pair_bars[, `:=`(
  label_x = z_score + 0.09,
  label_hjust = 0
)]

badge_x <- z_limits[2] * 0.85
fig8e <- ggplot(pair_bars, aes(x = z_score, y = row, fill = star)) +
  geom_col(orientation = "y", width = 0.31) +
  geom_vline(xintercept = 0, color = "#334155", linewidth = 0.6) +
  geom_text(aes(x = label_x, label = label, hjust = label_hjust),
            family = CN_FONT_FAMILY, size = 4.3, fontface = "bold", color = "#0F172A") +
  avatar_at("Cristiano Ronaldo", badge_x - 0.58, 1.38, size_in = 0.72) +
  annotate("text", x = badge_x - 0.58, y = 0.76, label = "C罗",
           family = CN_FONT_FAMILY, fontface = "bold", size = 4.6, color = PAL_SPECIAL) +
  avatar_at("Lionel Messi", badge_x + 0.34, 1.38, size_in = 0.72) +
  annotate("text", x = badge_x + 0.34, y = 0.76, label = "梅西",
           family = CN_FONT_FAMILY, fontface = "bold", size = 4.6, color = PAL_ON) +
  scale_fill_manual(name = NULL, values = pair_colors) +
  scale_x_continuous(breaks = seq(0, 5, by = 1), limits = z_limits, expand = expansion(mult = c(0.01, 0.02))) +
  scale_y_continuous(breaks = seq_along(metric_labels), labels = rev(unname(metric_labels)),
                     limits = c(0.45, 4.55)) +
  coord_cartesian(clip = "off") +
  labs(
    title = "梅西 vs C罗：四维标准分",
    subtitle = sprintf("相对 %d 名长期前场主力（≥ %d×90 分钟） · %s", primary_n, MIN_PEER_RANK_MINS90, PERIOD_MAIN),
    caption = SOURCE_MAIN,
    x = "超过前场主力均值（标准差倍数 SD）", y = NULL
  ) +
  theme_book() +
  theme(
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(face = "bold", size = 14, color = "#0F172A")
  )
save_cn_png(fig8e, "output/figures/fig08e_main10yr_messi_ronaldo_zscores.png")

# 图 8f / 8g / 8h / 8i：四张独立单图 —— 梅西与 C罗在 266 名长期前场主力分布中的圆形头像定位
build_dist_avatar_plot <- function(metric_id, out_path) {
  x_vec <- front3_100[[metric_id]]
  stat <- primary_stats[metric == metric_id]
  cr_row <- primary_z[metric == metric_id & Player == "Cristiano Ronaldo"]
  lm_row <- primary_z[metric == metric_id & Player == "Lionel Messi"]

  dens <- stats::density(x_vec, adjust = 1.15, n = 512)
  dens_df <- data.table(x = dens$x, y = dens$y)
  peak_y <- max(dens_df$y)

  x_lo <- min(min(x_vec), min(dens_df$x))
  x_hi <- max(max(x_vec), cr_row$player_val, lm_row$player_val)
  x_span <- x_hi - x_lo
  x_lim <- c(x_lo - 0.06 * x_span, x_hi + 0.16 * x_span)

  # 计算各自位置的曲线高度，确保头像浮在曲线上方且绝不重叠
  y_cr_curve <- stats::approx(dens_df$x, dens_df$y, xout = cr_row$player_val, rule = 2)$y
  y_lm_curve <- stats::approx(dens_df$x, dens_df$y, xout = lm_row$player_val, rule = 2)$y

  y_cr <- max(y_cr_curve + 0.34 * peak_y, 0.78 * peak_y)
  y_lm <- max(y_lm_curve + 0.34 * peak_y, 0.78 * peak_y)

  # 若横向距离较近，错开垂直高度（靠左侧在峰顶上方的那位更高）
  if (abs(cr_row$player_val - lm_row$player_val) / x_span < 0.28) {
    if (y_cr_curve >= y_lm_curve) {
      y_cr <- max(y_cr, 1.32 * peak_y)
      y_lm <- max(y_lm_curve + 0.32 * peak_y, 0.80 * peak_y)
    } else {
      y_lm <- max(y_lm, 1.32 * peak_y)
      y_cr <- max(y_cr_curve + 0.32 * peak_y, 0.80 * peak_y)
    }
  } else {
    # 距离充足时，让靠右的更高一点形成层次感
    if (cr_row$player_val >= lm_row$player_val) {
      y_cr <- max(y_cr, 0.96 * peak_y)
      y_lm <- max(y_lm, 1.24 * peak_y)
    } else {
      y_lm <- max(y_lm, 0.96 * peak_y)
      y_cr <- max(y_cr, 1.24 * peak_y)
    }
  }

  y_top <- max(y_cr, y_lm, peak_y) + 0.38 * peak_y

  # 标签放在头像正上方；若距右边界太近则略微左偏对齐
  lbl_x <- function(xv) xv
  lbl_hj <- function(xv) if ((x_lim[2] - xv) / diff(x_lim) < 0.16) 0.75 else 0.50

  cr_lbl <- sprintf("C罗  %+.2f SD\n第 %d/%d 名", cr_row$z_score, cr_row$rank_in_pool, primary_n)
  lm_lbl <- sprintf("梅西  %+.2f SD\n第 %d/%d 名", lm_row$z_score, lm_row$rank_in_pool, primary_n)

  p <- ggplot() +
    geom_histogram(
      data = data.table(x = x_vec), aes(x = x, y = after_stat(density)),
      bins = 24, fill = "#CBD5E1", color = "#FFFFFF", alpha = 0.55, linewidth = 0.35
    ) +
    geom_area(data = dens_df, aes(x = x, y = y), fill = "#94A3B8", alpha = 0.22) +
    geom_line(data = dens_df, aes(x = x, y = y), color = "#475569", linewidth = 0.9) +
    annotate("segment", x = stat$pool_mean, xend = stat$pool_mean, y = 0, yend = peak_y * 1.08,
             linetype = "dashed", color = "#64748B", linewidth = 0.75) +
    annotate("label", x = stat$pool_mean - 0.015 * x_span, y = peak_y * 1.07,
             label = sprintf("均值 %+.3f", stat$pool_mean),
             hjust = 1, vjust = 0.5, fill = "#FFFFFFE8",
             label.padding = grid::unit(0.14, "lines"),
             family = CN_FONT_FAMILY, size = 3.9, fontface = "bold", color = "#475569") +
    # C罗立柱、底点、圆形头像与标签
    annotate("segment", x = cr_row$player_val, xend = cr_row$player_val, y = 0, yend = y_cr - 0.12 * peak_y,
             color = PAL_SPECIAL, linewidth = 1.25) +
    annotate("point", x = cr_row$player_val, y = 0, color = PAL_SPECIAL, size = 3.6) +
    avatar_at("Cristiano Ronaldo", cr_row$player_val, y_cr, size_in = 0.80) +
    annotate("text", x = lbl_x(cr_row$player_val), y = y_cr + 0.24 * peak_y, label = cr_lbl,
             hjust = lbl_hj(cr_row$player_val), vjust = 0, lineheight = 1.08,
             family = CN_FONT_FAMILY, size = 4.2, fontface = "bold", color = PAL_SPECIAL) +
    # 梅西立柱、底点、圆形头像与标签
    annotate("segment", x = lm_row$player_val, xend = lm_row$player_val, y = 0, yend = y_lm - 0.12 * peak_y,
             color = PAL_ON, linewidth = 1.25) +
    annotate("point", x = lm_row$player_val, y = 0, color = PAL_ON, size = 3.6) +
    avatar_at("Lionel Messi", lm_row$player_val, y_lm, size_in = 0.80) +
    annotate("text", x = lbl_x(lm_row$player_val), y = y_lm + 0.24 * peak_y, label = lm_lbl,
             hjust = lbl_hj(lm_row$player_val), vjust = 0, lineheight = 1.08,
             family = CN_FONT_FAMILY, size = 4.2, fontface = "bold", color = PAL_ON) +
    scale_x_continuous(breaks = pretty(c(x_lo, x_hi), n = 6)) +
    scale_y_continuous(breaks = NULL, expand = expansion(mult = c(0.02, 0))) +
    coord_cartesian(xlim = x_lim, ylim = c(0, y_top), clip = "off") +
    labs(
      title = sprintf("%s：梅罗所处位置", stat$metric_label),
      subtitle = sprintf("%s · %d 名长期前场主力 · %s", unname(metric_formulas[metric_id]), primary_n, PERIOD_MAIN),
      caption = SOURCE_MAIN,
      x = "每 90 分钟超额贡献（进球）", y = NULL
    ) +
    theme_book() +
    theme(panel.grid.major.y = element_blank())

  save_cn_png(p, out_path)
}

build_dist_avatar_plot("net_goal_contrib_90", "output/figures/fig08f_main10yr_dist_net.png")
build_dist_avatar_plot("off_total_90",        "output/figures/fig08g_main10yr_dist_offball.png")
build_dist_avatar_plot("on_total_90",         "output/figures/fig08h_main10yr_dist_onball.png")
build_dist_avatar_plot("eff_total_90",        "output/figures/fig08i_main10yr_dist_finishing.png")

# 图 9：8 位核心球星 2014/15–2023/24 年度生涯轨迹（2×4 分面图，中文简称）
traj_raw <- dt_main[Player %in% STARS_FBREF_8, .(
  Mins_90             = sum(Mins_90),
  off_total_90        = sum(off_total) / sum(Mins_90),
  on_total_90         = sum(on_total) / sum(Mins_90),
  eff_total_90        = sum(eff_total) / sum(Mins_90),
  net_goal_contrib_90 = sum(net_goal_contrib) / sum(Mins_90)
), by = .(Player, Season_End_Year)]

star_order_cn <- unname(STAR_CN_SHORT_MAP[career_m[Player %in% STARS_FBREF_8][order(-net_goal_contrib_90)]$Player])
traj_raw[, Player_cn := factor(unname(STAR_CN_SHORT_MAP[Player]), levels = star_order_cn)]

traj_long <- rbindlist(list(
  traj_raw[, .(Player_cn, Season_End_Year, comp = "无球创造", val = off_total_90)],
  traj_raw[, .(Player_cn, Season_End_Year, comp = "有球自创", val = on_total_90)],
  traj_raw[, .(Player_cn, Season_End_Year, comp = "射门把握", val = eff_total_90)],
  traj_raw[, .(Player_cn, Season_End_Year, comp = "净贡献",   val = net_goal_contrib_90)]
))
traj_long[, comp := factor(comp, levels = c("净贡献", "无球创造", "有球自创", "射门把握"))]

fig9 <- ggplot(traj_long, aes(x = Season_End_Year, y = val, color = comp, linetype = comp)) +
  geom_hline(yintercept = 0, color = "#64748B", linewidth = 0.5, linetype = "dotted") +
  geom_line(linewidth = 1.05) +
  geom_point(size = 2.1) +
  facet_wrap(~Player_cn, ncol = 4) +
  scale_color_manual(
    name = NULL,
    values = c("净贡献" = "#0F172A", "无球创造" = PAL_OFF, "有球自创" = PAL_ON, "射门把握" = PAL_EFF)
  ) +
  scale_linetype_manual(
    name = NULL,
    values = c("净贡献" = "solid", "无球创造" = "solid", "有球自创" = "solid", "射门把握" = "dashed")
  ) +
  scale_x_continuous(breaks = c(2015, 2018, 2021, 2024)) +
  labs(
    title = "8 位核心球星年度轨迹",
    subtitle = sprintf("(G − xxG) / 90 三分解 · %s", PERIOD_MAIN),
    caption = SOURCE_MAIN,
    x = "赛季结束年份", y = "每 90 分钟超额贡献"
  ) +
  theme_book() +
  theme(panel.spacing = grid::unit(1.1, "lines"))

save_cn_png(fig9, "output/figures/fig09_main10yr_stars_trajectory.png", width = 14.5, height = 7.6)
cat(sprintf(paste0(
  "    [主分析图] 已保存 fig04–09（含 fig08b–08i）与 06a、06b、06e 表；同侪样本数：",
  "front3_100 = %d，front3_30 = %d，all_100 = %d，all_30 = %d。\n"
), primary_n, nrow(front3_30), nrow(all_100), nrow(all_30)))

# ------------------------------------------------------------------------------
# 3. 补充模块 B（StatsBomb 15/16 微观回合级）：导出 06c 与 3 张独立补充附图
# ------------------------------------------------------------------------------
sb_micro <- readRDS("cache/sb1516_micro_decomp.rds")
check_player_matches(sb_micro, names(STARS_SB_9), "player_id", "player_name", "STARS_SB_9")
sb_micro[, short_label := ifelse(
  player_name %in% names(STARS_SB_9), unname(STARS_SB_9[player_name]), player_name
)]
sb_ligue1_ids <- ligue1_majority_ids(sb_micro, "player_id", "league", "S_total")
sb_ligue1_names <- sb_micro[player_id %in% sb_ligue1_ids, player_name]

sb_stars <- sb_micro[player_name %in% names(STARS_SB_9)][order(-net_goal_contrib)]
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

# 补充图 3a：微观产量 vs 效率散点（英文名）
df_s3a <- tag_focus_and_extremes(sb_micro, "vol_total_100", "eff_total_100",
                                 names(STARS_SB_9), "player_name", label_map = STARS_SB_9,
                                 top_k = AUTO_EXTREME_TOP_K, mode = "both_pos",
                                 exclude_ext_vec = sb_ligue1_names)
fig_s3a <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_abline(intercept = c(0, 0.3), slope = -1, linetype = "dotted", color = "#94A3B8", linewidth = 0.45)
fig_s3a <- add_highlight_layers(fig_s3a, df_s3a, "vol_total_100", "eff_total_100", nudge_box = 0.48) +
  labs(
    title = "回合级：产量 vs 效率",
    subtitle = "2015/16 四大联赛（每百进攻回合）",
    caption = SOURCE_SB,
    x = "机会产量  (xG − xxG) / 100回合",
    y = "射门把握  (G − xG) / 100回合"
  ) +
  theme_book()
save_cn_png(fig_s3a, "output/figures/fig_supp03a_micro_volume_vs_efficiency.png")

# 补充图 3b：6 位核心球星回合级三分解条形图（圆形头像 + 中文简称）
bar6_df <- sb_stars[short_label %in% STARS_SB_6]
stats6 <- bar6_df[, .(
  进球 = sprintf("%.2f", G_np_shot_100),
  射门 = sprintf("%.2f", S_total_100),
  队友超额 = sprintf("%+.2f", teammates_onpitch_S_excess_100),
  净贡献 = sprintf("%+.2f", net_goal_contrib_100)
)]
fig_s3b <- build_decomp_bar_plot(
  bar6_df, "short_label", c("off_total_100", "on_total_100", "eff_total_100", "net_goal_contrib_100"),
  stats6, "回合级球星进球贡献", "(G − xxG) / 100回合 · 2015/16", "每百进攻回合超额贡献", SOURCE_SB
)
save_cn_png(fig_s3b, "output/figures/fig_supp03b_micro_stars_decomp_bar.png")

# 补充图 4：同场在场回合队友资源倾斜检验（英文名）
df_s4 <- tag_focus_and_extremes(sb_micro, "S_excess_100", "teammates_onpitch_S_excess_100",
                                names(STARS_SB_9), "player_name", label_map = STARS_SB_9,
                                top_k = AUTO_EXTREME_TOP_K, mode = "both_pos",
                                exclude_ext_vec = sb_ligue1_names)
cor_micro_conc <- cor.test(sb_micro$S_excess_100, sb_micro$teammates_onpitch_S_excess_100)

fig_s4 <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_smooth(data = sb_micro, aes(x = S_excess_100, y = teammates_onpitch_S_excess_100),
              method = "lm", formula = y ~ x, se = TRUE, color = "#334155", fill = "#CBD5E1", linewidth = 0.85, alpha = 0.35)
fig_s4 <- add_highlight_layers(fig_s4, df_s4, "S_excess_100", "teammates_onpitch_S_excess_100", nudge_box = 0.48) +
  labs(
    title = "回合级：个人 vs 同场队友",
    subtitle = sprintf("r = %.3f · 2015/16", unname(cor_micro_conc$estimate)),
    caption = SOURCE_SB,
    x = "个人超额射门 / 100回合",
    y = "同场其余进攻队友超额射门 / 100回合"
  ) +
  theme_book()
save_cn_png(fig_s4, "output/figures/fig_supp04_micro_teammate_tilt.png")

for (old_f in c("output/figures/fig_supp03_micro_scatter_and_stars.png",
                "output/figures/fig_supp04_micro_teammate_and_poaching.png",
                "output/figures/fig_supp04a_micro_teammate_tilt.png",
                "output/figures/fig_supp04b_micro_poaching_profile.png",
                "output/tables/06d_suppB_sb1516_poaching_profile.csv")) {
  if (file.exists(old_f)) unlink(old_f)
}

cat("=== [Step 6] 完成！已输出 06a–06c、06e 表、主分析 fig04–09（含 08b–08i）与 3 张独立补充附图 ===\n")
