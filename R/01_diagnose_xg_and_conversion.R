# ==============================================================================
# R/01_diagnose_xg_and_conversion.R
# 第 1 步：10 季参考自建 My_xG 建模（阶梯回归选型 + 10 折留一赛季交叉验证）
#         与传统评价指标体检（基于 Understat 原生 xG 的伯努利波动漏斗、PSxG 拆门将、结构盲区审计）
#         + 补充实验 A：StatsBomb 15/16 防守人员空间坐标 (freeze_frame) 消融对比
#
# 输出表格：
#   output/tables/01a_bernoulli_z_audit.csv
#   output/tables/01b_psxg_decomposition.csv
#   output/tables/01c_myxg_model_selection.csv
#   output/tables/01d_myxg_coefficients_main.csv
#   output/tables/01e_suppA_sb_freezeframe_ablation.csv
#   output/tables/01f_xg_blindspots.csv
# 输出图表（220 dpi）：
#   output/figures/fig01_conversion_funnel_understat.png
#   output/figures/fig02_psxg_decomposition.png
#   output/figures/fig03_myxg_model_and_curves.png
#   output/figures/fig_supp01_freezeframe_ablation.png
# 输出缓存：
#   cache/understat_shots_with_myxg.rds (统一 2014/15–2023/24 完整 10 季)
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
  library(tidyr)
  library(splines)
  library(ggplot2)
  library(ggrepel)
})

source("R/helpers.R")
ensure_project_dirs()

# ---------------- 用户可调参数 ----------------
MIN_SHOTS_DIAG      <- 30L   # 单赛季进入 PSxG 与伯努利诊断的最低非点球射门数
MIN_CAREER_SHOTS_US <- 150L  # 图1 生涯累计漏斗图的最低非点球射门数 (Understat 2014–2024)
MIN_CAREER_SHOTS_FB <- 120L  # 图2 生涯累计 PSxG 散点图的最低非点球射门数 (FBref 2018–2025)
AUTO_EXTREME_TOP_K  <- 2L    # 正向极值每轴取前 k 名，再按白名单保留标签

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
SB_STARS_9 <- DEFAULT_STARS_SB_9

cat("=== [Step 1] 开始 10 季完整参考 My_xG 选型、Understat xG 体检与补充消融实验 ===\n")

# ------------------------------------------------------------------------------
# 1A. 原理参考尺子：Understat 2014/15–2023/24 完整 10 季参考自建 My_xG（阶梯选型 + LOSO-CV）
# ------------------------------------------------------------------------------
us <- readRDS("cache/understat_shots_clean.rds")
us_np <- copy(us[season %in% 2014:2023 & !is_pen & !is_dfk & !is_own_goal])
us_np[, `:=`(
  y_goal         = as.integer(is_goal),
  int_head_dist  = as.integer(is_head) * (log1p(dist_m_cap) - log1p(9.5)),
  int_head_angle = as.integer(is_head) * (angle_cap - 0.65)
)]

cat(sprintf("[1A] Understat 完整 10 季 (2014–2023) 非点球非任意球非乌龙样本: n = %d 脚射门 (进球 = %d)\n",
            nrow(us_np), sum(us_np$y_goal)))

cand_specs <- list(
  list(
    id   = "M1_Linear_Geom",
    desc = "仅直线几何 (距离 + 张角)",
    fml  = y_goal ~ dist_m_cap + angle_cap
  ),
  list(
    id   = "M2_Linear_Context",
    desc = "线性几何 + 射门部位 + 进攻方式",
    fml  = y_goal ~ dist_m_cap + angle_cap + is_head + is_other_body + situation_clean
  ),
  list(
    id   = "M3_Spline_NoInt",
    desc = "自然三次样条(距离7+角度6) + 部位 + 方式",
    fml  = y_goal ~ ns(dist_m_cap, df = 7, Boundary.knots = c(0.5, 45.0)) +
      ns(angle_cap, df = 6, Boundary.knots = c(0.02, 2.80)) +
      is_head + is_other_body + situation_clean
  ),
  list(
    id   = "M4a_Int_HeadDist",
    desc = "M3 + 头球×中心化对数距离交互",
    fml  = y_goal ~ ns(dist_m_cap, df = 7, Boundary.knots = c(0.5, 45.0)) +
      ns(angle_cap, df = 6, Boundary.knots = c(0.02, 2.80)) +
      is_head + is_other_body + situation_clean + int_head_dist
  ),
  list(
    id   = "M4b_Int_HeadGeom",
    desc = "M4a + 头球×中心化张角交互",
    fml  = y_goal ~ ns(dist_m_cap, df = 7, Boundary.knots = c(0.5, 45.0)) +
      ns(angle_cap, df = 6, Boundary.knots = c(0.02, 2.80)) +
      is_head + is_other_body + situation_clean + int_head_dist + int_head_angle
  ),
  list(
    id   = "M5_Main_WithAction",
    desc = "M4b + 前置传接/补射/过人动作(lastAction_group) [主模型]",
    fml  = y_goal ~ ns(dist_m_cap, df = 7, Boundary.knots = c(0.5, 45.0)) +
      ns(angle_cap, df = 6, Boundary.knots = c(0.02, 2.80)) +
      is_head + is_other_body + situation_clean +
      int_head_dist + int_head_angle +
      lastAction_group
  )
)

seasons_10 <- sort(unique(us_np$season))
n_specs <- length(cand_specs)
oof_mat <- matrix(NA_real_, nrow = nrow(us_np), ncol = n_specs)
colnames(oof_mat) <- vapply(cand_specs, `[[`, character(1), "id")

us_cv_df <- us_np[, .(season, y_goal, dist_m_cap, angle_cap, is_head, is_other_body,
                      situation_clean, int_head_dist, int_head_angle, lastAction_group)]

cat("    正在运行 6 阶候选模型的 10 折留一赛季交叉验证 (LOSO-CV)...\n")
for (k in seq_len(n_specs)) {
  fml_k <- cand_specs[[k]]$fml
  oof_k <- numeric(nrow(us_np))
  for (s_yr in seasons_10) {
    tr_idx <- which(us_cv_df$season != s_yr)
    te_idx <- which(us_cv_df$season == s_yr)
    fit_k <- glm(fml_k, data = us_cv_df[tr_idx], family = binomial())
    oof_k[te_idx] <- as.numeric(predict(fit_k, newdata = us_cv_df[te_idx], type = "response"))
  }
  oof_mat[, k] <- oof_k
  cat(sprintf("      [%d/%d] %s OOF LogLoss = %.5f\n",
              k, n_specs, cand_specs[[k]]$id, safe_logloss(us_np$y_goal, oof_k)))
}

# 全样本拟合评估 AIC/BIC/LRT 与主模型系数
full_mods <- lapply(cand_specs, function(sp) glm(sp$fml, data = us_cv_df, family = binomial()))
sel_rows <- vector("list", n_specs)
for (k in seq_len(n_specs)) {
  pred_k <- oof_mat[, k]
  mod_k  <- full_mods[[k]]
  lrt_p  <- if (k == 1L) NA_real_ else {
    av <- anova(full_mods[[k - 1L]], mod_k, test = "Chisq")
    av[["Pr(>Chi)"]][2]
  }
  sel_rows[[k]] <- data.table(
    model_id         = cand_specs[[k]]$id,
    specification    = cand_specs[[k]]$desc,
    n_shots          = nrow(us_np),
    n_params         = length(stats::coef(mod_k)),
    oof_logloss      = safe_logloss(us_np$y_goal, pred_k),
    oof_brier        = mean((us_np$y_goal - pred_k)^2),
    oof_auc          = calc_auc_roc(us_np$y_goal, pred_k),
    oof_calib_ratio  = sum(pred_k) / sum(us_np$y_goal),
    full_aic         = stats::AIC(mod_k),
    full_bic         = stats::BIC(mod_k),
    lrt_p_vs_prev    = lrt_p
  )
}
sel_tbl <- rbindlist(sel_rows)
fwrite(sel_tbl, "output/tables/01c_myxg_model_selection.csv", bom = TRUE)

# 保存主模型系数表（M5）与带严格 LOSO-CV my_xg 的完整射门缓存
main_idx <- which(sel_tbl$model_id == "M5_Main_WithAction")
main_mod <- full_mods[[main_idx]]
main_coef <- as.data.table(summary(main_mod)$coefficients, keep.rownames = "term")
setnames(main_coef, c("term", "estimate", "std_error", "z_value", "p_value"))
main_coef[, `:=`(
  odds_ratio = exp(estimate),
  or_ci_low  = exp(estimate - 1.96 * std_error),
  or_ci_high = exp(estimate + 1.96 * std_error)
)]
fwrite(main_coef, "output/tables/01d_myxg_coefficients_main.csv", bom = TRUE)

us_np[, `:=`(
  my_xg        = oof_mat[, main_idx],
  my_xg_linear = oof_mat[, 2],
  my_xg_m4a    = oof_mat[, 4]
)]
stopifnot(sum(is.na(us_np$my_xg)) == 0L, min(us_np$my_xg) > 0, max(us_np$my_xg) < 1)
saveRDS(us_np, "cache/understat_shots_with_myxg.rds")
cat("    已保存 cache/understat_shots_with_myxg.rds (完整 10 季样本外 my_xg + 原生 xG)\n")

# 绘制图 3：左 = 样条+交互物理响应曲线；右 = 分箱校准曲线 + 阶梯模型误差对比
d_grid <- seq(2, 32, length.out = 180)
ang_center <- 2 * atan(3.66 / d_grid)
make_curve_df <- function(is_h, sit_val, act_val, lbl) {
  d_c <- pmin(pmax(d_grid, 0.5), 45.0)
  a_c <- pmin(pmax(ang_center, 0.02), 2.80)
  nd <- data.table(
    dist_m_cap       = d_c,
    angle_cap        = a_c,
    is_head          = is_h,
    is_other_body    = FALSE,
    situation_clean  = factor(sit_val, levels = levels(us_np$situation_clean)),
    int_head_dist    = as.integer(is_h) * (log1p(d_c) - log1p(9.5)),
    int_head_angle   = as.integer(is_h) * (a_c - 0.65),
    lastAction_group = factor(act_val, levels = levels(us_np$lastAction_group))
  )
  data.table(
    dist_m = d_grid,
    curve_type = lbl,
    p_main   = as.numeric(predict(main_mod, newdata = nd, type = "response")),
    p_linear = as.numeric(predict(full_mods[[2]], newdata = nd, type = "response"))
  )
}
curve_dt <- rbind(
  make_curve_df(FALSE, "OpenPlay", "Pass",  "脚射 (运动战·接传球)"),
  make_curve_df(TRUE,  "OpenPlay", "Cross", "头球 (运动战·接传中)")
)
curve_long <- rbind(
  curve_dt[, .(dist_m, curve_type, spec = "主模型 M5 (样条 + 物理交互)", prob = p_main)],
  curve_dt[, .(dist_m, curve_type, spec = "基准 M2 (简单线性几何)",   prob = p_linear)]
)

p3_left <- ggplot(curve_long, aes(x = dist_m, y = prob, color = curve_type, linetype = spec)) +
  geom_line(linewidth = 1.2) +
  scale_color_manual(values = c("脚射 (运动战·接传球)" = PAL_ON, "头球 (运动战·接传中)" = PAL_STAR)) +
  scale_linetype_manual(values = c("主模型 M5 (样条 + 物理交互)" = "solid", "基准 M2 (简单线性几何)" = "dashed")) +
  scale_y_continuous(labels = function(x) sprintf("%.0f%%", x * 100)) +
  coord_cartesian(ylim = c(0, 0.85)) +
  guides(color = guide_legend(nrow = 1), linetype = guide_legend(nrow = 1)) +
  labs(
    title = "射门距离衰减曲线",
    subtitle = sprintf("参考 My_xG（M5 vs 线性 M2） · %s", PERIOD_MAIN),
    caption = "数据来源：understat.com",
    x = "正对球门距离（米）", y = "单脚进球概率 My_xG",
    color = NULL, linetype = NULL
  ) +
  theme_book() +
  theme(legend.box = "vertical")

# 图 3b：20 分位校准图（附 10 季样本外检验指标）
us_np[, cal_bin := dplyr::ntile(my_xg, 20)]
cal_df <- us_np[, .(
  n = .N,
  mean_pred = mean(my_xg),
  obs_rate  = mean(y_goal),
  se_obs    = sqrt(mean(y_goal) * (1 - mean(y_goal)) / .N)
), by = cal_bin][order(mean_pred)]

m5_row <- sel_tbl[model_id == "M5_Main_WithAction"]
p3_right <- ggplot(cal_df, aes(x = mean_pred, y = obs_rate)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.7) +
  geom_errorbar(aes(ymin = pmax(0, obs_rate - 1.96 * se_obs), ymax = obs_rate + 1.96 * se_obs),
                width = 0.008, color = "#475569", linewidth = 0.65) +
  geom_line(color = PAL_OFF, linewidth = 1.0, alpha = 0.75) +
  geom_point(color = PAL_OFF, size = 3.2) +
  annotate(
    "label", x = 0.03, y = max(cal_df$obs_rate) * 0.94, hjust = 0, vjust = 1,
    family = CN_FONT_FAMILY, size = 4.0, fill = "#FFFFFFEE", color = "#1E293B",
    label.padding = grid::unit(0.45, "lines"),
    label = sprintf("10 季样本外（n = %s）\nLogLoss = %.5f · AUC = %.4f\n预测总和 / 实际进球 = %.3f",
                    format(nrow(us_np), big.mark = ","),
                    m5_row$oof_logloss, m5_row$oof_auc, m5_row$oof_calib_ratio)
  ) +
  scale_x_continuous(labels = function(x) sprintf("%.0f%%", x * 100)) +
  scale_y_continuous(labels = function(x) sprintf("%.0f%%", x * 100)) +
  labs(
    title = "参考 My_xG 样本外校准",
    subtitle = sprintf("20 等频分箱 · LOSO-CV · %s", PERIOD_MAIN),
    caption = "数据来源：understat.com",
    x = "预测概率均值 My_xG", y = "实际进球率（含 95% CI）"
  ) +
  theme_book()

if (file.exists("output/figures/fig03_myxg_model_and_curves.png")) {
  unlink("output/figures/fig03_myxg_model_and_curves.png")
}
save_cn_png(p3_left,  "output/figures/fig03a_myxg_distance_curves.png")
save_cn_png(p3_right, "output/figures/fig03b_myxg_oof_calibration.png")
cat("    [1A] 已保存 01c / 01d 表与 fig03a / fig03b\n")

# ------------------------------------------------------------------------------
# 1B. 10 季伯努利抽样波动检验 & 漏斗图（直接采用 Understat 原生 xG 主口径）
# ------------------------------------------------------------------------------
us_ps <- us_np[, .(
  shots    = .N,
  goals    = sum(y_goal),
  npxg     = sum(xG),
  var_bern = sum(xG * (1 - xG))
), by = .(player_id, player, season)][shots >= MIN_SHOTS_DIAG & var_bern > 0]
us_ps[, z_score := (goals - npxg) / sqrt(var_bern)]

us_career <- us_np[, .(
  shots    = .N,
  goals    = sum(y_goal),
  npxg     = sum(xG),
  var_bern = sum(xG * (1 - xG)),
  player   = names(sort(table(player), decreasing = TRUE))[1]
), by = player_id][shots >= MIN_CAREER_SHOTS_US & var_bern > 0]
us_career[, `:=`(
  g_minus_npxg = goals - npxg,
  z_score      = (goals - npxg) / sqrt(var_bern)
)]

us_career[, display_name := ifelse(
  as.character(player_id) %in% names(US_STAR_ID_MAP),
  US_STAR_ID_MAP[as.character(player_id)],
  ifelse(player == "Luis Suárez", "Luis Suárez (8978)", player)
)]
us_ligue1_ids <- ligue1_majority_ids(us_np, "player_id", "league_clean")
us_career_tag <- tag_focus_and_extremes(
  us_career, x_col = "npxg", y_col = "g_minus_npxg",
  focus_vec = DEFAULT_STARS_FBREF_8, name_col = "display_name",
  top_k = AUTO_EXTREME_TOP_K, mode = "y_pos",
  exclude_ext_vec = us_career[player_id %in% us_ligue1_ids, display_name]
)

z_audit <- rbind(
  data.table(
    scope = sprintf("单球员-单赛季 (shots >= %d, Understat 原生 xG)", MIN_SHOTS_DIAG),
    n_obs = nrow(us_ps),
    share_abs_z_gt_196 = mean(abs(us_ps$z_score) > 1.96),
    share_abs_z_gt_258 = mean(abs(us_ps$z_score) > 2.58),
    mean_z = mean(us_ps$z_score),
    sd_z   = sd(us_ps$z_score)
  ),
  data.table(
    scope = sprintf("10 季累计生涯汇总 (shots >= %d, Understat 原生 xG)", MIN_CAREER_SHOTS_US),
    n_obs = nrow(us_career),
    share_abs_z_gt_196 = mean(abs(us_career$z_score) > 1.96),
    share_abs_z_gt_258 = mean(abs(us_career$z_score) > 2.58),
    mean_z = mean(us_career$z_score),
    sd_z   = sd(us_career$z_score)
  )
)
fwrite(z_audit, "output/tables/01a_bernoulli_z_audit.csv", bom = TRUE)

qbar_us <- mean(us_np$xG, na.rm = TRUE)
x_grid <- seq(max(5, min(us_career_tag$npxg)), max(us_career_tag$npxg) * 1.03, length.out = 250)
env_df <- data.table(
  npxg_grid = x_grid,
  upper95   = +1.96 * sqrt(x_grid * (1 - qbar_us)),
  lower95   = -1.96 * sqrt(x_grid * (1 - qbar_us))
)

fig1 <- ggplot() +
  geom_ribbon(data = env_df, aes(x = npxg_grid, ymin = lower95, ymax = upper95),
              fill = "#E2E8F0", alpha = 0.55) +
  geom_line(data = env_df, aes(x = npxg_grid, y = upper95),
            linetype = "dashed", color = "#64748B", linewidth = 0.6) +
  geom_line(data = env_df, aes(x = npxg_grid, y = lower95),
            linetype = "dashed", color = "#64748B", linewidth = 0.6) +
  geom_hline(yintercept = 0, color = "#334155", linewidth = 0.5)
fig1 <- add_highlight_layers(fig1, us_career_tag, x_col = "npxg", y_col = "g_minus_npxg", nudge_box = 0.52) +
  labs(
    title = "超额终结的随机边界",
    subtitle = sprintf("(G − xG) vs 累计 xG · 95%% 随机带 · %s", PERIOD_MAIN),
    x = "10 季累计非点球 xG",
    y = "累计超额终结  (G − xG)",
    caption = "数据来源：understat.com"
  ) +
  theme_book()
save_cn_png(fig1, "output/figures/fig01_conversion_funnel_understat.png")
cat("    [1B] 已保存 01a_bernoulli_z_audit.csv 与 fig01\n")

# ------------------------------------------------------------------------------
# 1C. PSxG 脚法 vs 门将/运气拆解诊断（FBref 2018-2024 对齐截止年 + FotMob 欧战专题诊断）
# ------------------------------------------------------------------------------
fb <- readRDS("cache/fbref_shots_clean.rds")[Season_End_Year %in% 2018:2024 & !is_pen & !is_dfk & !is.na(xG)]
fb_ps <- fb[, .(
  shots = .N,
  goals = sum(is_goal),
  xg    = sum(xG),
  psxg  = sum(PSxG0)
), by = .(player_fbid, player_clean, Season_End_Year, Comp)][shots >= MIN_SHOTS_DIAG]
fb_ps[, `:=`(psxg_minus_xg = psxg - xg, g_minus_psxg = goals - psxg, g_minus_xg = goals - xg)]

fb_ps_car <- fb[, .(
  shots  = .N,
  goals  = sum(is_goal),
  xg     = sum(xG),
  psxg   = sum(PSxG0),
  Player = names(sort(table(player_clean), decreasing = TRUE))[1]
), by = player_fbid][shots >= MIN_CAREER_SHOTS_FB]
fb_ps_car[, `:=`(psxg_minus_xg = psxg - xg, g_minus_psxg = goals - psxg, g_minus_xg = goals - xg)]
fb_ligue1_ids <- ligue1_majority_ids(fb, "player_fbid", "Comp")
fb_ps_tag <- tag_focus_and_extremes(
  fb_ps_car, x_col = "psxg_minus_xg", y_col = "g_minus_psxg",
  focus_vec = DEFAULT_STARS_FBREF_8, name_col = "Player",
  top_k = AUTO_EXTREME_TOP_K, mode = "both_pos",
  exclude_ext_vec = fb_ps_car[player_fbid %in% fb_ligue1_ids, Player]
)

fm_ucl <- as.data.table(readRDS("data/fotmob_match_details/42_match_details.rds"))
fm_uel <- as.data.table(readRDS("data/fotmob_match_details/73_match_details.rds"))
fm_cup <- rbindlist(list(
  fm_ucl[, comp := "UEFA Champions League"],
  fm_uel[, comp := "UEFA Europa League"]
), use.names = TRUE)
fm_cup <- fm_cup[parent_league_season != "2024/2025" & !is_own_goal & situation != "Penalty" & !is.na(expected_goals)]
fm_cup[, psxg0 := ifelse(is.na(expected_goals_on_target), 0, expected_goals_on_target)]
fm_ps <- fm_cup[, .(
  shots = .N, goals = sum(event_type == "Goal"), xg = sum(expected_goals), psxg = sum(psxg0)
), by = .(player_id, player_name, parent_league_season, comp)][shots >= 15L]
fm_ps[, `:=`(g_minus_xg = goals - xg, psxg_minus_xg = psxg - xg, g_minus_psxg = goals - psxg)]

psxg_tbl <- rbind(
  fb_ps[, .(
    dataset = sprintf("FBref 五大联赛 (2018-2024, 单季>=%d射门)", MIN_SHOTS_DIAG),
    n_obs = .N,
    var_g_minus_xg    = var(g_minus_xg),
    var_psxg_minus_xg = var(psxg_minus_xg),
    var_g_minus_psxg  = var(g_minus_psxg),
    share_skill       = cov(psxg_minus_xg, g_minus_xg) / var(g_minus_xg),
    share_gk_luck     = cov(g_minus_psxg, g_minus_xg) / var(g_minus_xg)
  )],
  fm_ps[, .(
    dataset = "FotMob 欧冠与欧联 (完整赛季, >=15射门)",
    n_obs = .N,
    var_g_minus_xg    = var(g_minus_xg),
    var_psxg_minus_xg = var(psxg_minus_xg),
    var_g_minus_psxg  = var(g_minus_psxg),
    share_skill       = cov(psxg_minus_xg, g_minus_xg) / var(g_minus_xg),
    share_gk_luck     = cov(g_minus_psxg, g_minus_xg) / var(g_minus_xg)
  )]
)
fwrite(psxg_tbl, "output/tables/01b_psxg_decomposition.csv", bom = TRUE)

p2_hist_df <- rbind(
  fb_ps[, .(component = "脚法增值  (PSxG − xG)", value = psxg_minus_xg)],
  fb_ps[, .(component = "门将 / 运气  (G − PSxG)", value = g_minus_psxg)]
)
p2_left <- ggplot(p2_hist_df, aes(x = value, fill = component)) +
  geom_histogram(bins = 42, alpha = 0.72, position = "identity") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#334155", linewidth = 0.6) +
  scale_fill_manual(values = c("脚法增值  (PSxG − xG)" = PAL_ON,
                               "门将 / 运气  (G − PSxG)" = PAL_EFF)) +
  labs(
    title = "单季终结拆解分布",
    subtitle = "G − xG = (PSxG − xG) + (G − PSxG) · 2018–2024",
    caption = "数据来源：fbref.com",
    x = "单赛季差值（球）", y = "球员-赛季频数", fill = NULL
  ) +
  theme_book()

p2_right <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.5) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.5) +
  geom_abline(intercept = 0, slope = -1, linetype = "dotted", color = "#94A3B8", linewidth = 0.55)
p2_right <- add_highlight_layers(p2_right, fb_ps_tag, x_col = "psxg_minus_xg", y_col = "g_minus_psxg", nudge_box = 0.50) +
  labs(
    title = "脚法增值 vs 门将/运气",
    subtitle = "累计非点球射门 · 2018–2024",
    caption = "数据来源：fbref.com",
    x = "累计脚法增值  (PSxG − xG)", y = "累计门将与运气  (G − PSxG)"
  ) +
  theme_book()

if (file.exists("output/figures/fig02_psxg_decomposition.png")) {
  unlink("output/figures/fig02_psxg_decomposition.png")
}
save_cn_png(p2_left,  "output/figures/fig02a_psxg_season_dist.png")
save_cn_png(p2_right, "output/figures/fig02b_psxg_career_scatter.png")
cat("    [1C] 已保存 01b_psxg_decomposition.csv 与 fig02a / fig02b\n")

# ------------------------------------------------------------------------------
# 1D. 补充实验 A：StatsBomb 15/16 防守人员坐标 (freeze_frame) 缺失代价定量消融
# ------------------------------------------------------------------------------
cat("[1D] 补充实验 A：在 StatsBomb 15/16 上定量对比“缺防守空间坐标”vs“满配防守帧”...\n")
sb <- readRDS("cache/sb1516_shots_enriched.rds")[!is_pen & !is_dfk & !is.na(statsbomb_xg)]
sb[, `:=`(x_m = x * (105 / 120), y_m = y * (68 / 80))]
geom_sb <- calc_shot_geom(sb$x_m, sb$y_m, goal_x = 105, goal_y = 34, post_half_width = 3.66)
sb[, `:=`(
  y_goal         = as.integer(is_goal),
  dist_m_cap     = pmin(pmax(geom_sb$dist, 0.5), 45.0),
  angle_cap      = pmin(pmax(geom_sb$angle, 0.02), 2.80),
  is_head        = (body_part == "Head"),
  is_other_body  = (body_part == "Other"),
  sb_sit         = factor(
    ifelse(shot_type_sb == "Corner", "Corner",
           ifelse(play_pattern == "From Counter", "Counter", "Regular")),
    levels = c("Regular", "Counter", "Corner")
  ),
  d_near_imp     = ifelse(is.na(d_nearest_def), median(d_nearest_def, na.rm = TRUE), d_nearest_def),
  gk_dist_imp    = ifelse(is.na(gk_dist_goal),  median(gk_dist_goal, na.rm = TRUE),  gk_dist_goal)
)]
sb[, `:=`(
  int_head_dist  = as.integer(is_head) * (log1p(dist_m_cap) - log1p(9.5)),
  int_head_angle = as.integer(is_head) * (angle_cap - 0.65)
)]

set.seed(2026)
sb_mids <- unique(sb$match_id)
sb_fmap <- data.table(match_id = sb_mids, fold = sample(rep(1:5, length.out = length(sb_mids))))
sb <- merge(sb, sb_fmap, by = "match_id")

fml_sb_nodef <- y_goal ~
  ns(dist_m_cap, df = 7, Boundary.knots = c(0.5, 45.0)) +
  ns(angle_cap,  df = 6, Boundary.knots = c(0.02, 2.80)) +
  is_head + is_other_body + sb_sit +
  int_head_dist + int_head_angle +
  prev_pass_cross + prev_pass_through + is_rebound_5s + had_dribble_before

fml_sb_full <- update(
  fml_sb_nodef,
  . ~ . + first_time + under_pressure + n_def_in_cone + n_def_2y + log1p(d_near_imp) + gk_dist_imp
)

oof_sb_nodef <- numeric(nrow(sb))
oof_sb_full  <- numeric(nrow(sb))
for (fid in 1:5) {
  tr <- sb[fold != fid]; te_ix <- which(sb$fold == fid)
  m_nd <- glm(fml_sb_nodef, data = tr, family = binomial())
  m_fl <- glm(fml_sb_full,  data = tr, family = binomial())
  oof_sb_nodef[te_ix] <- as.numeric(predict(m_nd, newdata = sb[te_ix], type = "response"))
  oof_sb_full[te_ix]  <- as.numeric(predict(m_fl, newdata = sb[te_ix], type = "response"))
}

sb[, `:=`(oof_sb_nodef = oof_sb_nodef, oof_sb_full = oof_sb_full)]
mod_sb_nd_full <- glm(fml_sb_nodef, data = sb, family = binomial())
mod_sb_fl_full <- glm(fml_sb_full,  data = sb, family = binomial())
lrt_ff <- anova(mod_sb_nd_full, mod_sb_fl_full, test = "Chisq")

ablation_tbl <- data.table(
  model_id = c("SB_MainLike_NoDefCoords", "SB_Full_WithFreezeFrame", "Commercial_statsbomb_xg"),
  description = c(
    "无防守坐标版 (对齐 Understat 主模型信息维度)",
    "满配空间帧版 (+ 扇面封堵人数/最近防守人/门将位置/一脚/逼抢)",
    "商业官方 statsbomb_xg 原生基准"
  ),
  n_shots      = nrow(sb),
  oof_logloss  = c(safe_logloss(sb$y_goal, oof_sb_nodef),
                   safe_logloss(sb$y_goal, oof_sb_full),
                   safe_logloss(sb$y_goal, sb$statsbomb_xg)),
  oof_brier    = c(mean((sb$y_goal - oof_sb_nodef)^2),
                   mean((sb$y_goal - oof_sb_full)^2),
                   mean((sb$y_goal - sb$statsbomb_xg)^2)),
  oof_auc      = c(calc_auc_roc(sb$y_goal, oof_sb_nodef),
                   calc_auc_roc(sb$y_goal, oof_sb_full),
                   calc_auc_roc(sb$y_goal, sb$statsbomb_xg)),
  cor_with_sb_official = c(cor(oof_sb_nodef, sb$statsbomb_xg),
                           cor(oof_sb_full,  sb$statsbomb_xg),
                           1.0),
  lrt_p_vs_nodef = c(NA_real_, lrt_ff[["Pr(>Chi)"]][2], NA_real_)
)
fwrite(ablation_tbl, "output/tables/01e_suppA_sb_freezeframe_ablation.csv", bom = TRUE)

# 绘制补充图 1：左 = 防守空间坐标项的 OR；右 = 球员级累计 xG 散点对照 (9 位关注球星与知名极值)
fl_coef <- as.data.table(summary(mod_sb_fl_full)$coefficients, keep.rownames = "term")
setnames(fl_coef, c("term", "estimate", "std_error", "z_value", "p_value"))
fl_coef[, `:=`(or = exp(estimate), lo = exp(estimate - 1.96 * std_error), hi = exp(estimate + 1.96 * std_error))]

ff_labels <- c(
  "first_timeTRUE"     = "一脚直接抢射",
  "under_pressureTRUE" = "受防守压迫",
  "n_def_in_cone"      = "射门扇面封堵人数 (+1)",
  "n_def_2y"           = "2 码内紧逼人数 (+1)",
  "log1p(d_near_imp)"  = "最近防守人距离 ln(1+d)",
  "gk_dist_imp"        = "门将离门线距离 (+1 码)"
)
ff_df <- fl_coef[term %in% names(ff_labels)]
ff_df[, term_cn := factor(unname(ff_labels[term]), levels = rev(unname(ff_labels)))]
ff_df[, dir := ifelse(or >= 1, "提升进球概率 (OR > 1)", "降低进球概率 (OR < 1)")]

ps1_left <- ggplot(ff_df, aes(x = or, y = term_cn, color = dir)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "#475569", linewidth = 0.6) +
  geom_errorbar(aes(xmin = lo, xmax = hi), orientation = "y", width = 0.25, linewidth = 1.0) +
  geom_point(size = 3.8) +
  scale_x_log10() +
  scale_color_manual(values = c("提升进球概率 (OR > 1)" = PAL_OFF, "降低进球概率 (OR < 1)" = PAL_STAR)) +
  labs(
    title = "防守空间特征的进球效应",
    subtitle = "优势比 exp(β) 与 95% CI · 2015/16",
    caption = SOURCE_SB,
    x = "优势比 exp(β)（对数刻度）", y = NULL, color = NULL
  ) +
  theme_book() +
  theme(panel.grid.major.y = element_blank())

sb_ply_ab <- sb[, .(
  shots     = .N,
  xg_nodef  = sum(oof_sb_nodef),
  xg_full   = sum(oof_sb_full)
), by = .(player_id, player_name)][shots >= 25L]
sb_ligue1_ids <- ligue1_majority_ids(sb, "player_id", "league")
sb_ply_ab_tag <- tag_focus_and_extremes(
  sb_ply_ab, x_col = "xg_nodef", y_col = "xg_full",
  focus_vec = names(SB_STARS_9), name_col = "player_name", label_map = SB_STARS_9,
  top_k = AUTO_EXTREME_TOP_K, mode = "both_pos",
  exclude_ext_vec = sb_ply_ab[player_id %in% sb_ligue1_ids, player_name]
)
ps1_right <- ggplot() +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#475569", linewidth = 0.65)
ps1_right <- add_highlight_layers(ps1_right, sb_ply_ab_tag, x_col = "xg_nodef", y_col = "xg_full", nudge_box = 0.48) +
  labs(
    title = "防守空间信息对累计 xG 的影响",
    subtitle = sprintf("无防守帧 vs 满配防守帧 · r = %.4f · 2015/16", cor(sb_ply_ab$xg_nodef, sb_ply_ab$xg_full)),
    caption = SOURCE_SB,
    x = "无防守坐标版累计 My_xG", y = "满配防守帧版累计 My_xG"
  ) +
  theme_book()

if (file.exists("output/figures/fig_supp01_freezeframe_ablation.png")) {
  unlink("output/figures/fig_supp01_freezeframe_ablation.png")
}
save_cn_png(ps1_left,  "output/figures/fig_supp01a_freezeframe_odds_ratio.png")
save_cn_png(ps1_right, "output/figures/fig_supp01b_freezeframe_player_xg.png")
cat("    [1D] 已保存 01e_suppA_sb_freezeframe_ablation.csv 与 fig_supp01a / fig_supp01b\n")

# ------------------------------------------------------------------------------
# 1E. xG 结构盲区审计表（连击概率补集修正 & 11季造点球漏记核查）
# ------------------------------------------------------------------------------
sb_all <- readRDS("cache/sb1516_shots_enriched.rds")[!is_pen & !is_dfk & !is.na(statsbomb_xg)]
poss_audit <- sb_all[, .(
  n_shots       = .N,
  xg_naive_sum  = sum(statsbomb_xg),
  xg_prob_union = 1 - prod(1 - statsbomb_xg)
), by = .(match_id, team_id, possession)]
multi_poss <- poss_audit[n_shots >= 2L]

p11 <- readRDS("cache/unified_11yr_panel.rds")[Season_End_Year %in% 2015:2024]
us_map <- readRDS("cache/us_fbref_player_map.rds")[Season_End_Year %in% 2015:2024]
us_fb <- merge(
  us_np[Season_End_Year %in% 2015:2024, .(player_id, Squad_clean, Season_End_Year, Comp, xG)],
  us_map,
  by = c("player_id", "Squad_clean", "Season_End_Year", "Comp")
)
us_by_fb <- us_fb[, .(tot_us_xg = sum(xG, na.rm = TRUE)), by = .(player_fbid, Squad_clean, Season_End_Year, Comp)]
pk_10 <- merge(p11[!is.na(PKwon)], us_by_fb, by = c("player_fbid", "Squad_clean", "Season_End_Year", "Comp"))

blind_tbl <- rbind(
  data.table(
    audit_item    = "StatsBomb 15/16 单回合连续射门(>=2脚)直接相加 vs 概率补集差值",
    n_obs         = nrow(multi_poss),
    metric_a      = sum(multi_poss$xg_naive_sum),
    metric_b      = sum(multi_poss$xg_prob_union),
    diff_or_ratio = sum(multi_poss$xg_naive_sum - multi_poss$xg_prob_union) / sum(multi_poss$xg_prob_union)
  ),
  data.table(
    audit_item    = "StatsBomb 15/16 连续射门回合中 naive_sum > 1.0 的回合数",
    n_obs         = nrow(multi_poss),
    metric_a      = sum(multi_poss$xg_naive_sum > 1.0),
    metric_b      = mean(multi_poss$xg_naive_sum > 1.0),
    diff_or_ratio = max(multi_poss$xg_naive_sum)
  ),
  data.table(
    audit_item    = "Understat 10 季原生 xG 中：无球型 vs 有球型占比",
    n_obs         = nrow(us_np),
    metric_a      = sum(us_np[shot_mode_us == "offball", xG], na.rm = TRUE),
    metric_b      = sum(us_np[shot_mode_us == "onball", xG], na.rm = TRUE),
    diff_or_ratio = sum(us_np[shot_mode_us == "offball", xG], na.rm = TRUE) / sum(us_np$xG, na.rm = TRUE)
  ),
  data.table(
    audit_item    = "2015–2024 完整 10 季面板造点折算(0.76*PKwon) 占 Understat xG 总和比例",
    n_obs         = nrow(pk_10),
    metric_a      = sum(pk_10$PKwon) * 0.76,
    metric_b      = sum(pk_10$tot_us_xg),
    diff_or_ratio = (sum(pk_10$PKwon) * 0.76) / sum(pk_10$tot_us_xg)
  )
)
fwrite(blind_tbl, "output/tables/01f_xg_blindspots.csv", bom = TRUE)
cat("=== [Step 1] 全部完成！ ===\n")
