suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
})

source("R/helpers.R", encoding = "UTF-8")
ensure_project_dirs()

CARRY_THRESHOLDS <- c(3, 5, 8)  # Carry 距离阈值敏感性范围（码）
MIN_SB_SHOTS     <- 25L         # 进入 StatsBomb 球员汇总/对比的最低非点球射门数
MIN_SB_POSS      <- 400L        # 进入 StatsBomb 回合级样本的最低经历本队回合数

st_raw <- readRDS("cache/sb1516_possessions_stints.rds")
att <- st_raw[role_group %in% c("CF", "Winger", "CAM", "CM_DM")]

att[, cf_str2 := ifelse(cf_structure == "2plus_CF", "2plus_CF", "Single_CF")]
att[, role_cf := paste(role_group, cf_str2, sep = " | ")]
role_cf_levels <- c(
  "CF | Single_CF", "CF | 2plus_CF", "Winger | Single_CF", "Winger | 2plus_CF",
  "CAM | Single_CF", "CAM | 2plus_CF", "CM_DM | Single_CF", "CM_DM | 2plus_CF")
att[, `:=`(
  role_cf = factor(role_cf, levels = role_cf_levels),
  start_zone = factor(start_zone, levels = c("Mid_3rd", "Own_3rd", "Att_3rd")),
  pattern_group = factor(pattern_group, levels = c("Regular", "Counter", "Corner", "SetPiece_Throw", "Other")),
  score_state = factor(score_state, levels = c("Tied", "Leading", "Trailing")),
  league = factor(league))]

# 将协变量相同的数据折叠以成倍加速留一俱乐部二项回归（对 MLE 数学完全等价）
att_train_collapsed <- att[, .(
  n_poss = sum(n_poss), k_poss_off = sum(k_poss_off), k_poss_on = sum(k_poss_on)
), by = .(team_id, role_cf, start_zone, pattern_group, score_state, is_home, league, opp_def_npxga_90)]

fml_p_off <- cbind(k_poss_off, n_poss - k_poss_off) ~
  role_cf + start_zone + pattern_group + score_state + is_home + league + opp_def_npxga_90
fml_p_on <- update(fml_p_off, cbind(k_poss_on, n_poss - k_poss_on) ~ .)
conditional_rhs <- ~ role_cf + start_zone + pattern_group + score_state + league + opp_def_npxga_90

clubs <- unique(att$team_id)
for (side in c("off", "on")) {
  count <- paste0("k_poss_", side)
  shots <- paste0("S_", side)
  xg <- paste0("xG_", side)
  probability <- if (side == "off") fml_p_off else fml_p_on
  conditional <- function(outcome) update(conditional_rhs, paste0("I(", outcome, " / ", count, ") ~ ."))
  predicted_shots <- predicted_xg <- numeric(nrow(att))
  for (club in clubs) {
    test <- which(att$team_id == club)
    training <- att[team_id != club & get(count) > 0]
    weights <- training[[count]]
    p <- glm(probability, data = att_train_collapsed[team_id != club], family = binomial())
    shot_fit <- lm(conditional(shots), data = training, weights = weights)
    xg_fit <- lm(conditional(xg), data = training, weights = weights)
    held <- att[test]
    exposed <- held$n_poss * predict(p, held, type = "response")
    predicted_shots[test] <- exposed * pmax(predict(shot_fit, held), 1)
    predicted_xg[test] <- exposed * pmax(predict(xg_fit, held), 0.01)
  }
  att[, (paste0("xShots_", side)) := predicted_shots]
  att[, (paste0("xxG_", side)) := predicted_xg]
}

mp_off_full <- glm(fml_p_off, data = att_train_collapsed, family = binomial())
mp_on_full  <- glm(fml_p_on,  data = att_train_collapsed, family = binomial())

extract_logit_tbl <- function(mod, label) {
  cf <- as.data.table(summary(mod)$coefficients, keep.rownames = "term")
  setnames(cf, c("term", "estimate", "std_error", "z_value", "p_value"))
  cf[, `:=`(
    model = label, odds_ratio = exp(estimate), or_ci_low = exp(estimate - 1.96 * std_error),
    or_ci_high = exp(estimate + 1.96 * std_error))]
  cf
}
sb_coef_tbl <- rbind(
  extract_logit_tbl(mp_off_full, "无球回合射门模型 (xShot_off)"),
  extract_logit_tbl(mp_on_full,  "有球回合射门模型 (xShot_on)"))
fwrite(sb_coef_tbl, "output/tables/03e_sb1516_xshot_model_coefs.csv", bom = TRUE)

mean_opp <- mean(att_train_collapsed$opp_def_npxga_90)
grid_role <- data.table(
  role_cf = factor(role_cf_levels, levels = role_cf_levels),
  start_zone = factor("Mid_3rd", levels = levels(att$start_zone)),
  pattern_group = factor("Regular", levels = levels(att$pattern_group)),
  score_state = factor("Tied", levels = levels(att$score_state)), is_home = 1L,
  league = factor("Premier League", levels = levels(att$league)), opp_def_npxga_90 = mean_opp)
grid_role[, p_off := as.numeric(predict(mp_off_full, newdata = grid_role, type = "response"))]
grid_role[, p_on  := as.numeric(predict(mp_on_full,  newdata = grid_role, type = "response"))]
grid_role[, role_disp := sub(" \\| .*", "", as.character(role_cf))]
grid_role[, cf_disp   := ifelse(grepl("2plus_CF", role_cf), "双前锋及以上阵型", "单前锋/无正印阵型")]
role_cn <- c("CF" = "中锋 (CF)", "Winger" = "边锋/边前卫", "CAM" = "前腰 (CAM)", "CM_DM" = "中前卫/后腰")
grid_role[, role_cn := factor(unname(role_cn[role_disp]), levels = rev(unname(role_cn)))]

role_long <- rbind(
  grid_role[, .(role_cn, cf_disp, mode = "无球期望 xShot_off", prob = p_off * 100)],
  grid_role[, .(role_cn, cf_disp, mode = "有球期望 xShot_on",  prob = p_on  * 100)])
role_long[, mode := factor(mode, levels = c("无球期望 xShot_off", "有球期望 xShot_on"))]

p9_left <- ggplot(role_long, aes(x = role_cn, y = prob, fill = mode)) +
  geom_col(position = "stack", width = 0.60, alpha = 0.92) +
  coord_flip() +
  facet_wrap(~cf_disp, ncol = 1) +
  scale_fill_manual(values = c("无球期望 xShot_off" = PAL_OFF, "有球期望 xShot_on" = PAL_ON)) +
  labs(title = "角色 × 阵型：单回合射门期望",
    subtitle = "每百进攻回合预测射门 · 2015/16",
    caption = SOURCE_SB,
    x = NULL, y = "预测射门次数 / 100 回合", fill = NULL) +
  theme_book() +
  theme(panel.grid.major.y = element_blank())

ctx_map <- c(
  "start_zoneAtt_3rd"           = "起点：进攻三区", "start_zoneOwn_3rd"           = "起点：本方三区",
  "pattern_groupCounter"        = "进攻形态：反击", "pattern_groupCorner"         = "进攻形态：角球",
  "pattern_groupSetPiece_Throw" = "进攻形态：任意球/界外球", "score_stateLeading"          = "比分：领先",
  "score_stateTrailing"         = "比分：落后", "is_home"                     = "主场作战",
  "opp_def_npxga_90"            = "对手场均失 xG (+1)")
ctx_df <- sb_coef_tbl[term %in% names(ctx_map)]
ctx_df[, term_cn := factor(unname(ctx_map[term]), levels = rev(unname(ctx_map)))]
ctx_df[, mod_short := ifelse(grepl("无球", model), "无球 xShot_off", "有球 xShot_on")]

p9_right <- ggplot(ctx_df, aes(x = odds_ratio, y = term_cn, color = mod_short)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "#475569", linewidth = 0.6) +
  geom_errorbar(aes(xmin = or_ci_low, xmax = or_ci_high),
                orientation = "y", position = position_dodge(width = 0.54),
                width = 0.25, linewidth = 0.95) +
  geom_point(position = position_dodge(width = 0.54), size = 3.4) +
  scale_x_log10() +
  scale_color_manual(values = c("无球 xShot_off" = PAL_OFF, "有球 xShot_on" = PAL_ON)) +
  labs(title = "战术环境条件优势比",
    subtitle = "exp(γ) 与 95% CI · 2015/16",
    caption = SOURCE_SB,
    x = "单回合射门优势比（对数刻度）", y = NULL, color = NULL) +
  theme_book() +
  theme(panel.grid.major.y = element_blank())

save_fig(p9_left, "fig_supp02a_micro_xshot_by_role.png")
save_fig(p9_right, "fig_supp02b_micro_xshot_context_or.png")

# 计算在场同回合“其余进攻/中场队友”的防资源倾斜指标
counts <- c("n_poss", "S_off", "S_on", "xShots_off", "xShots_on", "xG_off", "xxG_off",
            "xG_on", "xxG_on", "G_off", "G_on")
stint_ply <- att[, lapply(.SD, sum), .SDcols = counts,
                 by = .(match_id, team_id, team_name, league, stint_id, player_id, player_name)]
stint_ply[, S_ex_stint := (S_off + S_on) - (xShots_off + xShots_on)]
stint_ply[, team_stint_S_ex := sum(S_ex_stint), by = .(match_id, team_id, stint_id)]
stint_ply[, mates_S_ex_stint := team_stint_S_ex - S_ex_stint]

micro_decomp <- stint_ply[, c(list(team_name = paste(unique(team_name), collapse = " / ")),
  lapply(.SD, sum), list(teammates_onpitch_S_excess = sum(mates_S_ex_stint))),
  by = .(player_id, player_name, league), .SDcols = counts]
setnames(micro_decomp, "n_poss", "n_poss_total")
micro_decomp[, ":="(S_total = S_off + S_on, xShots_total = xShots_off + xShots_on,
                    xG_total = xG_off + xG_on, xxG_total = xxG_off + xxG_on, G_np_shot = G_off + G_on)]
decompose_shots(micro_decomp)
micro_decomp[, poss_100 := n_poss_total / 100]

rate_cols_100 <- c(
  "S_total", "xShots_total", "S_excess", "off_qty", "off_qual", "off_total",
  "on_qty", "on_qual", "on_total", "vol_total", "eff_total", "net_goal_contrib",
  "G_np_shot", "teammates_onpitch_S_excess")
for (col in rate_cols_100) {
  micro_decomp[, (paste0(col, "_100")) := get(col) / poss_100]
}

micro_qualified <- micro_decomp[S_total >= MIN_SB_SHOTS & n_poss_total >= MIN_SB_POSS][order(-net_goal_contrib)]
fwrite(micro_qualified, "output/tables/03d_sb1516_possession_decomp.csv", bom = TRUE)
saveRDS(micro_qualified, "cache/sb1516_micro_decomp.rds")

sb <- readRDS("cache/sb1516_shots_enriched.rds")[!is_pen & !is_dfk & !is.na(statsbomb_xg)]

sens_list <- lapply(CARRY_THRESHOLDS, function(th) {
  sb[, is_off_tmp := !had_dribble_before & (first_time | is_rebound_5s | carry_dist <= th)]
  dt_tmp <- sb[, .(
    S_total = .N, S_off = sum(is_off_tmp), npxg_total = sum(statsbomb_xg),
    npxg_off = sum(statsbomb_xg[is_off_tmp]), npxg_on = sum(statsbomb_xg[!is_off_tmp]),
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
  us_S = .N, us_npxg = sum(my_xg, na.rm = TRUE),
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
             mean_diff = mean(cal_us$offball_xg_share - cal_us$us_offball_share)))

fwrite(sens_tbl, "output/tables/03b_threshold_sensitivity.csv", bom = TRUE)
