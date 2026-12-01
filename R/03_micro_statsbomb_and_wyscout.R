# ==============================================================================
# R/03_micro_statsbomb_and_wyscout.R
# 第 3 步（补充模块 B）：StatsBomb 15/16 微观回合级 xShot / 全期望 xxG 建模、
#                       Carry 3/5/8 码敏感性与 Understat 15/16 无球口径校准
#
# 输出表格：
#   output/tables/03a_sb1516_micro_profile.csv        (StatsBomb 15/16 抢点难度画像)
#   output/tables/03b_threshold_sensitivity.csv       (3/5/8 码 Carry 敏感性与 15/16 跨源校准)
#   output/tables/03d_sb1516_possession_decomp.csv    (微观回合级全分解主表)
#   output/tables/03e_sb1516_xshot_model_coefs.csv    (单回合逻辑回归 xShot 系数与 OR)
# 输出图表（220 dpi）：
#   output/figures/fig_supp02_micro_xshot_mechanism.png
# 输出缓存：
#   cache/sb1516_micro_decomp.rds
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
  library(ggplot2)
})

source("R/helpers.R")
ensure_project_dirs()

# ---------------- 用户可调参数 ----------------
CARRY_THRESHOLDS <- c(3, 5, 8)  # Carry 距离阈值敏感性范围（码）
MAIN_CARRY_YARDS <- 5           # 主口径带球阈值（码）
MIN_SB_SHOTS     <- 25L         # 进入 StatsBomb 球员汇总/对比的最低非点球射门数
MIN_SB_POSS      <- 400L        # 进入 StatsBomb 回合级样本的最低经历本队回合数
MIN_WY_SHOTS     <- 25L         # Wyscout 17/18 外部复验最低射门数

cat("=== [Step 3] 开始微观回合级 xShot/xxG 建模与跨源验证 ===\n")

# ------------------------------------------------------------------------------
# 3A. 微观回合级模型：逻辑回归预测单回合射门概率 xShot + 全期望公式算 xxG
# ------------------------------------------------------------------------------
st_raw <- readRDS("cache/sb1516_possessions_stints.rds")
att <- st_raw[role_group %in% c("CF", "Winger", "CAM", "CM_DM")]

att[, cf_str2 := ifelse(cf_structure == "2plus_CF", "2plus_CF", "Single_CF")]
att[, role_cf := paste(role_group, cf_str2, sep = " | ")]
role_cf_levels <- c(
  "CF | Single_CF", "CF | 2plus_CF",
  "Winger | Single_CF", "Winger | 2plus_CF",
  "CAM | Single_CF", "CAM | 2plus_CF",
  "CM_DM | Single_CF", "CM_DM | 2plus_CF"
)
att[, `:=`(
  role_cf       = factor(role_cf, levels = role_cf_levels),
  start_zone    = factor(start_zone, levels = c("Mid_3rd", "Own_3rd", "Att_3rd")),
  pattern_group = factor(pattern_group, levels = c("Regular", "Counter", "Corner", "SetPiece_Throw", "Other")),
  score_state   = factor(score_state, levels = c("Tied", "Leading", "Trailing")),
  league        = factor(league)
)]

# 将协变量相同的数据折叠以成倍加速留一俱乐部二项回归（对 MLE 数学完全等价）
att_train_collapsed <- att[, .(
  n_poss     = sum(n_poss),
  k_poss_off = sum(k_poss_off),
  k_poss_on  = sum(k_poss_on)
), by = .(team_id, role_cf, start_zone, pattern_group, score_state, is_home, league, opp_def_npxga_90)]

fml_p_off <- cbind(k_poss_off, n_poss - k_poss_off) ~
  role_cf + start_zone + pattern_group + score_state + is_home + league + opp_def_npxga_90
fml_p_on  <- cbind(k_poss_on,  n_poss - k_poss_on)  ~
  role_cf + start_zone + pattern_group + score_state + is_home + league + opp_def_npxga_90

fml_cond_shots_off <- I(S_off / k_poss_off) ~ role_cf + start_zone + pattern_group + score_state + league + opp_def_npxga_90
fml_cond_xg_off    <- I(xG_off / k_poss_off) ~ role_cf + start_zone + pattern_group + score_state + league + opp_def_npxga_90
fml_cond_shots_on  <- I(S_on / k_poss_on)   ~ role_cf + start_zone + pattern_group + score_state + league + opp_def_npxga_90
fml_cond_xg_on     <- I(xG_on / k_poss_on)  ~ role_cf + start_zone + pattern_group + score_state + league + opp_def_npxga_90

clubs <- unique(att$team_id)
p_off_oof <- numeric(nrow(att))
p_on_oof  <- numeric(nrow(att))
m_off_oof <- numeric(nrow(att))
g_off_oof <- numeric(nrow(att))
m_on_oof  <- numeric(nrow(att))
g_on_oof  <- numeric(nrow(att))

cat(sprintf("    正在用留一俱乐部交叉验证 (%d 队) 拟合回合级逻辑回归 xShot 与全期望 xxG...\n", length(clubs)))
for (clb in clubs) {
  tr_c  <- att_train_collapsed[team_id != clb]
  te_ix <- which(att$team_id == clb)
  te_df <- att[te_ix]

  mp_off <- glm(fml_p_off, data = tr_c, family = binomial())
  mp_on  <- glm(fml_p_on,  data = tr_c, family = binomial())
  p_off_oof[te_ix] <- as.numeric(predict(mp_off, newdata = te_df, type = "response"))
  p_on_oof[te_ix]  <- as.numeric(predict(mp_on,  newdata = te_df, type = "response"))

  tr_off_shot <- att[team_id != clb & k_poss_off > 0L]
  mm_off <- lm(fml_cond_shots_off, data = tr_off_shot, weights = tr_off_shot$k_poss_off)
  mg_off <- lm(fml_cond_xg_off,    data = tr_off_shot, weights = tr_off_shot$k_poss_off)
  m_off_oof[te_ix] <- pmax(as.numeric(predict(mm_off, newdata = te_df)), 1.0)
  g_off_oof[te_ix] <- pmax(as.numeric(predict(mg_off, newdata = te_df)), 0.01)

  tr_on_shot <- att[team_id != clb & k_poss_on > 0L]
  mm_on <- lm(fml_cond_shots_on, data = tr_on_shot, weights = tr_on_shot$k_poss_on)
  mg_on <- lm(fml_cond_xg_on,    data = tr_on_shot, weights = tr_on_shot$k_poss_on)
  m_on_oof[te_ix] <- pmax(as.numeric(predict(mm_on, newdata = te_df)), 1.0)
  g_on_oof[te_ix] <- pmax(as.numeric(predict(mg_on, newdata = te_df)), 0.01)
}

att[, `:=`(
  xShots_off = n_poss * p_off_oof * m_off_oof,
  xxG_off    = n_poss * p_off_oof * g_off_oof,
  xShots_on  = n_poss * p_on_oof  * m_on_oof,
  xxG_on     = n_poss * p_on_oof  * g_on_oof
)]

# 在全样本拟合一次逻辑回归用于导出系数与绘制机制解释图（图 9）
mp_off_full <- glm(fml_p_off, data = att_train_collapsed, family = binomial())
mp_on_full  <- glm(fml_p_on,  data = att_train_collapsed, family = binomial())

extract_logit_tbl <- function(mod, label) {
  cf <- as.data.table(summary(mod)$coefficients, keep.rownames = "term")
  setnames(cf, c("term", "estimate", "std_error", "z_value", "p_value"))
  cf[, `:=`(
    model = label,
    odds_ratio = exp(estimate),
    or_ci_low  = exp(estimate - 1.96 * std_error),
    or_ci_high = exp(estimate + 1.96 * std_error)
  )]
  cf
}
sb_coef_tbl <- rbind(
  extract_logit_tbl(mp_off_full, "无球回合射门模型 (xShot_off)"),
  extract_logit_tbl(mp_on_full,  "有球回合射门模型 (xShot_on)")
)
fwrite(sb_coef_tbl, "output/tables/03e_sb1516_xshot_model_coefs.csv", bom = TRUE)

# 图 9 左图：在基准情景下不同“场上角色 × 锋线阵型结构”的单回合预测射门概率
mean_opp <- mean(att_train_collapsed$opp_def_npxga_90)
grid_role <- data.table(
  role_cf        = factor(role_cf_levels, levels = role_cf_levels),
  start_zone     = factor("Mid_3rd", levels = levels(att$start_zone)),
  pattern_group  = factor("Regular", levels = levels(att$pattern_group)),
  score_state    = factor("Tied", levels = levels(att$score_state)),
  is_home        = 1L,
  league         = factor("Premier League", levels = levels(att$league)),
  opp_def_npxga_90 = mean_opp
)
grid_role[, p_off := as.numeric(predict(mp_off_full, newdata = grid_role, type = "response"))]
grid_role[, p_on  := as.numeric(predict(mp_on_full,  newdata = grid_role, type = "response"))]
grid_role[, role_disp := sub(" \\| .*", "", as.character(role_cf))]
grid_role[, cf_disp   := ifelse(grepl("2plus_CF", role_cf), "双前锋及以上阵型", "单前锋/无正印阵型")]
role_cn <- c("CF" = "中锋 (CF)", "Winger" = "边锋/边前卫", "CAM" = "前腰 (CAM)", "CM_DM" = "中前卫/后腰")
grid_role[, role_cn := factor(unname(role_cn[role_disp]), levels = rev(unname(role_cn)))]

role_long <- rbind(
  grid_role[, .(role_cn, cf_disp, mode = "无球射门期望 (xShot_off)", prob = p_off * 100)],
  grid_role[, .(role_cn, cf_disp, mode = "有球射门期望 (xShot_on)",  prob = p_on  * 100)]
)
role_long[, mode := factor(mode, levels = c("无球射门期望 (xShot_off)", "有球射门期望 (xShot_on)"))]

p9_left <- ggplot(role_long, aes(x = role_cn, y = prob, fill = mode)) +
  geom_col(position = "stack", width = 0.62, alpha = 0.92) +
  coord_flip() +
  facet_wrap(~cf_disp, ncol = 1) +
  scale_fill_manual(values = c("无球射门期望 (xShot_off)" = PAL_OFF, "有球射门期望 (xShot_on)" = PAL_ON)) +
  labs(
    title = "场上角色 × 锋线阵型结构对单回合射门期望的影响",
    x = NULL, y = "每百个本队进攻回合的预测射门次数 (次 / 100 回合)", fill = NULL
  ) +
  theme_book() +
  theme(legend.position = "bottom", panel.grid.major.y = element_blank())

# 图 9 右图：战术环境与对手防守对单回合射门概率的优势比（OR）
ctx_map <- c(
  "start_zoneAtt_3rd"           = "起点位置: 进攻三区 (vs 中场)",
  "start_zoneOwn_3rd"           = "起点位置: 本方三区 (vs 中场)",
  "pattern_groupCounter"        = "进攻形态: 反击 (vs 阵地)",
  "pattern_groupCorner"         = "进攻形态: 角球 (vs 阵地)",
  "pattern_groupSetPiece_Throw" = "进攻形态: 任意球/界外球",
  "score_stateLeading"          = "实时比分: 本方领先 (vs 平局)",
  "score_stateTrailing"         = "实时比分: 本方落后 (vs 平局)",
  "is_home"                     = "主场作战 (vs 客场)",
  "opp_def_npxga_90"            = "对手外生场均失 npxG (+1 球)"
)
ctx_df <- sb_coef_tbl[term %in% names(ctx_map)]
ctx_df[, term_cn := factor(unname(ctx_map[term]), levels = rev(unname(ctx_map)))]

p9_right <- ggplot(ctx_df, aes(x = odds_ratio, y = term_cn, color = model)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "#475569", linewidth = 0.55) +
  geom_errorbar(aes(xmin = or_ci_low, xmax = or_ci_high),
                orientation = "y", position = position_dodge(width = 0.52),
                width = 0.25, linewidth = 0.8) +
  geom_point(position = position_dodge(width = 0.52), size = 2.8) +
  scale_x_log10() +
  scale_color_manual(values = c("无球回合射门模型 (xShot_off)" = PAL_OFF,
                                "有球回合射门模型 (xShot_on)"  = PAL_ON)) +
  labs(
    title = "回合起始区、战术形态、比分与对手防线的条件优势比 (OR)",
    x = "单回合射门优势比 exp(γ) 与 95% CI（对数刻度）", y = NULL, color = NULL
  ) +
  theme_book() +
  theme(legend.position = "bottom", panel.grid.major.y = element_blank())

if (file.exists("output/figures/fig09_micro_xshot_mechanism.png")) {
  unlink("output/figures/fig09_micro_xshot_mechanism.png")
}
if (file.exists("output/tables/03c_wyscout1718_decomposition.csv")) {
  unlink("output/tables/03c_wyscout1718_decomposition.csv")
}

save_cn_png_pair(
  p9_left, p9_right, "output/figures/fig_supp02_micro_xshot_mechanism.png",
  width = 14.8, height = 6.6, widths = c(0.95, 1.15),
  main_title = "补充模块 B：微观回合级 xShot 逻辑回归机制解析（StatsBomb 2015/16 英/西/意/法 1,517 场）",
  main_subtitle = "基准设定：中场三区发起 + 阵地战 + 平局 + 主场 + 英超 + 对手平均防守强度；完全不引入队友射门或禁区传球"
)

# 计算在场同回合“其余进攻/中场队友”的防资源倾斜指标
stint_ply <- att[, .(
  n_poss     = sum(n_poss),
  S_off      = sum(S_off),
  S_on       = sum(S_on),
  xShots_off = sum(xShots_off),
  xShots_on  = sum(xShots_on),
  xG_off     = sum(xG_off),
  xxG_off    = sum(xxG_off),
  xG_on      = sum(xG_on),
  xxG_on     = sum(xxG_on),
  G_off      = sum(G_off),
  G_on       = sum(G_on)
), by = .(match_id, team_id, team_name, league, stint_id, player_id, player_name)]

stint_ply[, S_ex_stint := (S_off + S_on) - (xShots_off + xShots_on)]
stint_ply[, team_stint_S_ex := sum(S_ex_stint), by = .(match_id, team_id, stint_id)]
stint_ply[, mates_S_ex_stint := team_stint_S_ex - S_ex_stint]

micro_decomp <- stint_ply[, .(
  team_name                   = paste(unique(team_name), collapse = " / "),
  n_poss_total                = sum(n_poss),
  S_off                       = sum(S_off),
  S_on                        = sum(S_on),
  xShots_off                  = sum(xShots_off),
  xShots_on                   = sum(xShots_on),
  xG_off                      = sum(xG_off),
  xxG_off                     = sum(xxG_off),
  xG_on                       = sum(xG_on),
  xxG_on                      = sum(xxG_on),
  G_off                       = sum(G_off),
  G_on                        = sum(G_on),
  teammates_onpitch_S_excess  = sum(mates_S_ex_stint)
), by = .(player_id, player_name, league)]

micro_decomp[, `:=`(
  S_total      = S_off + S_on,
  xShots_total = xShots_off + xShots_on,
  xG_total     = xG_off + xG_on,
  xxG_total    = xxG_off + xxG_on,
  G_np_shot    = G_off + G_on
)][, `:=`(
  q0_off = xxG_off / xShots_off,
  q0_on  = xxG_on  / xShots_on,
  q_off  = ifelse(S_off > 0, xG_off / S_off, xxG_off / xShots_off),
  q_on   = ifelse(S_on  > 0, xG_on  / S_on,  xxG_on  / xShots_on)
)][, `:=`(
  off_qty          = (S_off - xShots_off) * q0_off,
  off_qual         = S_off * (q_off - q0_off),
  off_total        = xG_off - xxG_off,
  on_qty           = (S_on - xShots_on) * q0_on,
  on_qual          = S_on * (q_on - q0_on),
  on_total         = xG_on - xxG_on,
  eff_total        = G_np_shot - xG_total,
  S_excess         = S_total - xShots_total
)][, `:=`(
  qty_total        = off_qty + on_qty,
  qual_total       = off_qual + on_qual,
  vol_total        = off_total + on_total,
  net_goal_contrib = G_np_shot - xxG_total,
  poss_100         = n_poss_total / 100
)]

stopifnot(
  max(abs((micro_decomp$off_qty + micro_decomp$off_qual) - micro_decomp$off_total)) < 1e-8,
  max(abs((micro_decomp$on_qty  + micro_decomp$on_qual)  - micro_decomp$on_total))  < 1e-8,
  max(abs((micro_decomp$off_total + micro_decomp$on_total + micro_decomp$eff_total) -
            micro_decomp$net_goal_contrib)) < 1e-8
)

rate_cols_100 <- c(
  "S_total", "xShots_total", "S_excess", "off_qty", "off_qual", "off_total",
  "on_qty", "on_qual", "on_total", "vol_total", "eff_total", "net_goal_contrib",
  "G_np_shot", "teammates_onpitch_S_excess"
)
for (col in rate_cols_100) {
  micro_decomp[, (paste0(col, "_100")) := get(col) / poss_100]
}

micro_qualified <- micro_decomp[S_total >= MIN_SB_SHOTS & n_poss_total >= MIN_SB_POSS][order(-net_goal_contrib)]
fwrite(micro_qualified, "output/tables/03d_sb1516_possession_decomp.csv", bom = TRUE)
saveRDS(micro_qualified, "cache/sb1516_micro_decomp.rds")
cat(sprintf("    [3A] 已保存 03d / 03e 表、sb1516_micro_decomp.rds (n=%d) 与 fig09\n", nrow(micro_qualified)))

# ------------------------------------------------------------------------------
# 3B. StatsBomb 15/16 Carry 3/5/8 码敏感性校准与抢点难度微观画像
# ------------------------------------------------------------------------------
sb <- readRDS("cache/sb1516_shots_enriched.rds")[!is_pen & !is_dfk & !is.na(statsbomb_xg)]

sens_list <- lapply(CARRY_THRESHOLDS, function(th) {
  sb[, is_off_tmp := !had_dribble_before & (first_time | is_rebound_5s | carry_dist <= th)]
  dt_tmp <- sb[, .(
    S_total    = .N,
    S_off      = sum(is_off_tmp),
    npxg_total = sum(statsbomb_xg),
    npxg_off   = sum(statsbomb_xg[is_off_tmp]),
    npxg_on    = sum(statsbomb_xg[!is_off_tmp]),
    goals_total = sum(is_goal)
  ), by = .(player_id, player_name, team_name, league)][S_total >= MIN_SB_SHOTS]
  dt_tmp[, offball_xg_share := npxg_off / npxg_total]
  dt_tmp[, thresh_yards := th]
  dt_tmp
})
sb[, is_off_tmp := NULL]

names(sens_list) <- paste0("th_", CARRY_THRESHOLDS)
base_keys <- c("player_id", "player_name", "team_name", "league")
m35 <- merge(sens_list[["th_3"]], sens_list[["th_5"]], by = base_keys, suffixes = c("_3y", "_5y"))
m58 <- merge(sens_list[["th_5"]], sens_list[["th_8"]], by = base_keys, suffixes = c("_5y", "_8y"))

us15 <- readRDS("cache/understat_shots_with_myxg.rds")[season == 2015 & league_clean != "Bundesliga"]
us15_agg <- us15[, .(
  us_S        = .N,
  us_npxg     = sum(my_xg, na.rm = TRUE),
  us_npxg_off = sum(my_xg[shot_mode_us == "offball"], na.rm = TRUE)
), by = .(player_key = norm_player_ascii(player), league = league_clean)][us_S >= MIN_SB_SHOTS]
us15_agg[, us_offball_share := us_npxg_off / us_npxg]

sb5 <- copy(sens_list[["th_5"]])
sb5[, player_key := norm_player_ascii(player_name)]
cal_us <- merge(sb5, us15_agg, by = c("player_key", "league"))

cor_35 <- cor.test(m35$offball_xg_share_3y, m35$offball_xg_share_5y)
cor_58 <- cor.test(m58$offball_xg_share_5y, m58$offball_xg_share_8y)
cor_us <- cor.test(cal_us$offball_xg_share, cal_us$us_offball_share)

sens_tbl <- rbind(
  data.table(comparison = "StatsBomb 无球占比：3码 vs 5码阈值", n = nrow(m35),
             pearson_r = unname(cor_35$estimate), p_value = cor_35$p.value,
             mean_diff = mean(m35$offball_xg_share_5y - m35$offball_xg_share_3y)),
  data.table(comparison = "StatsBomb 无球占比：5码 vs 8码阈值", n = nrow(m58),
             pearson_r = unname(cor_58$estimate), p_value = cor_58$p.value,
             mean_diff = mean(m58$offball_xg_share_8y - m58$offball_xg_share_5y)),
  data.table(comparison = "2015/16 精细口径(SB 5码) vs 主分析口径(Understat 统一规则)", n = nrow(cal_us),
             pearson_r = unname(cor_us$estimate), p_value = cor_us$p.value,
             mean_diff = mean(cal_us$offball_xg_share - cal_us$us_offball_share))
)

sb[, is_off_main := !had_dribble_before & (first_time | is_rebound_5s | carry_dist <= MAIN_CARRY_YARDS)]
micro_all <- sb[, .(
  S_total  = .N,
  S_off    = sum(is_off_main),
  S_on     = sum(!is_off_main),
  npxg_off = sum(statsbomb_xg[is_off_main]),
  npxg_on  = sum(statsbomb_xg[!is_off_main]),
  goals_np = sum(is_goal),
  off_under_pressure_rate = mean(under_pressure[is_off_main], na.rm = TRUE),
  off_mean_d_nearest_def  = mean(d_nearest_def[is_off_main], na.rm = TRUE),
  off_mean_n_def_5y       = mean(n_def_5y[is_off_main], na.rm = TRUE),
  off_first_time_rate     = mean(first_time[is_off_main], na.rm = TRUE),
  off_rebound_5s_rate     = mean(is_rebound_5s[is_off_main], na.rm = TRUE),
  off_header_rate         = mean(body_part[is_off_main] == "Head", na.rm = TRUE),
  off_high_pass_rate      = mean(prev_pass_height[is_off_main] == "High Pass", na.rm = TRUE),
  off_cross_rate          = mean(prev_pass_cross[is_off_main], na.rm = TRUE)
), by = .(player_id, player_name, team_name, league)][S_total >= MIN_SB_SHOTS & S_off >= 15L]

micro_all[, offball_share := npxg_off / (npxg_off + npxg_on)]
fwrite(micro_all[order(-npxg_off)], "output/tables/03a_sb1516_micro_profile.csv", bom = TRUE)
fwrite(sens_tbl, "output/tables/03b_threshold_sensitivity.csv", bom = TRUE)
cat("=== [Step 3 - 补充模块 B] 完成！ ===\n")
