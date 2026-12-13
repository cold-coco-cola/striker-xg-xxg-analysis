# ==============================================================================
# R/09_model_diagnostics.R
# 第 9 步：主流程模型假设检验与校准诊断
#
# 内容涵盖：
#   1. 比赛级对数联结准泊松主模型 PPML_Interaction (M2b_Pure) 全面诊断：
#      - 160 家俱乐部留一法样本外误差（逐场与赛季汇总）、总和校准比、角色×控球分组偏差、
#        过离散度 phi、共线性 GVIF、最大杠杆值与 Cook 距离；
#      - 在同一 M2b_Pure 上替换射门 xG 来源（Understat xG vs 参考 My_xG）的生涯排序一致性；
#   2. Understat 原生 xG 与参考自建 My_xG (R/01) 跨季稳定性、亚群校准与样条自由度敏感性；
#   3. 补充实验 B (StatsBomb 15/16 微观两部模型) 二项过离散度与条件线性假设检验；
#   4. 比赛级 PPML 主模型经典四联诊断图 (diag05: 残差/Q-Q/尺度-位置/杠杆-Cook)。
#
# 输出表格：
#   output/tables/09a_ppml_oof_diagnostics.csv
#   output/tables/09b_ppml_xg_source_corr.csv
#   output/tables/09e_myxg_subgroup_calibration.csv
#   output/tables/09f_micro_sb_diagnostics.csv
# 输出图表（240 dpi）：
#   output/figures/diagnostics/diag03_myxg_subgroup_calibration.png
#   output/figures/diagnostics/diag05_benchmark_classic_4panel.png
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(splines)
  library(ggplot2)
  library(ggrepel)
  library(scales)
})

source("R/helpers.R", encoding = "UTF-8")
ensure_project_dirs()

diag_dir <- "output/figures/diagnostics"
dir.create(diag_dir, recursive = TRUE, showWarnings = FALSE)

cat("=== [Step 9] 开始比赛级 PPML、xG 亚群校准与微观两部模型假设诊断 ===\n")

stopifnot(
  file.exists("cache/unified_10yr_decomp_panel.rds"),
  file.exists("cache/match_10yr_panel.rds"),
  file.exists("cache/understat_shots_with_myxg.rds"),
  file.exists("cache/sb1516_possessions_stints.rds")
)

calc_skew_kurt <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  m <- mean(x)
  s <- sd(x)
  z <- (x - m) / s
  skew <- mean(z^3)
  ekurt <- mean(z^4) - 3
  jb <- (n / 6) * (skew^2 + 0.25 * ekurt^2)
  jb_p <- stats::pchisq(jb, df = 2, lower.tail = FALSE)
  list(skew = skew, excess_kurt = ekurt, jb_stat = jb, jb_p = jb_p)
}

koenker_bp_test <- function(mod, w = NULL) {
  e <- stats::residuals(mod)
  X <- stats::model.matrix(mod)
  if (!is.null(w)) {
    sw <- sqrt(w)
    e <- e * sw
    X <- X * sw
  }
  u <- e^2
  if (ncol(X) <= 1L) return(list(stat = NA_real_, df = 0L, p_val = NA_real_))
  fit_aux <- stats::lm.fit(x = X, y = u)
  rss <- sum(fit_aux$residuals^2)
  tss <- sum((u - mean(u))^2)
  r2 <- max(0, 1 - rss / tss)
  stat <- length(u) * r2
  df_k <- ncol(X) - 1L
  list(stat = stat, df = df_k, p_val = stats::pchisq(stat, df = df_k, lower.tail = FALSE))
}

check_full_rank <- function(fit, n_coef = length(stats::coef(fit))) {
  stopifnot(fit$rank == n_coef, all(is.finite(stats::coef(fit))))
}

# ------------------------------------------------------------------------------
# 1. 比赛级 PPML 主模型 (M2b_Pure) 留一俱乐部诊断与双 xG 源生涯一致性
# ------------------------------------------------------------------------------
season <- readRDS("cache/unified_10yr_decomp_panel.rds")
dt <- readRDS("cache/match_10yr_panel.rds")
stopifnot(
  nrow(dt) == 264002L, nrow(season) == 9625L, sum(season$is_match_ppml) == 9538L,
  all(season$is_match_ppml[dt$panel_row]),
  all(season$player_fbid[dt$panel_row] == dt$player_fbid),
  all(season$Squad_clean[dt$panel_row] == dt$Squad_clean)
)
clubs <- unique(dt$Squad_clean)
stopifnot(length(clubs) == 160L)

targets <- MATCH_PPML_TARGETS
w <- dt$exposure
observed <- as.matrix(dt[, ..targets]) / w
labels <- c(
  S_off  = "xShots_off_90 (无球射门/90)",
  S_on   = "xShots_on_90 (有球射门/90)",
  xG_off = "xxG_off_90 (无球预期/90)",
  xG_on  = "xxG_on_90 (有球预期/90)"
)
rhs_interaction <- match_model_rhs()

cat("[1/4] 诊断比赛级 PPML 主模型 (M2b_Pure)，并在同模型上对照参考 My_xG...\n")
reference_targets <- c("My_xG_off", "My_xG_on")
reference_ppml <- fit_match_ppml_oof(rhs_interaction, dt, reference_targets)

# 复用 R/02 已校验的生产折预测；全样本拟合用于离散度、GVIF 与影响点诊断。
rate_cols <- paste0("oof_", MATCH_BENCHMARK_TOTALS, "_rate")
production_rate <- as.matrix(dt[, ..rate_cols])
colnames(production_rate) <- targets
production_error <- attr(dt, "ppml_fold1_error")
stopifnot(
  identical(names(production_error), targets),
  all(production_error < 1e-8),
  all(is.finite(production_rate)),
  all(production_rate > 0)
)

production_design <- reference_ppml$design
p_ppml <- ncol(production_design$x)
production_blocks <- prepare_match_blocks(production_design, dt, targets)
production_full <- setNames(
  lapply(targets, function(target) fit_match_ppml(production_blocks, target)),
  targets
)
rm(production_blocks)

full_rate <- function(fits, design, target) {
  predict_match_ppml(fits[[target]], design, seq_len(nrow(dt)))
}

poss_breaks <- quantile(dt$own_Poss, probs = seq(0, 1, by = .2), names = FALSE)
dt[, poss_q := cut(own_Poss, breaks = poss_breaks, labels = paste0("Q", 1:5), include.lowest = TRUE)]
stopifnot(!anyNA(dt$poss_q))

season_totals_prod <- sum_match_predictions(dt, production_rate)
matched <- as.integer(rownames(season_totals_prod))
stopifnot(identical(matched, which(season$is_match_ppml)))
season_mins <- season$Mins_90[matched]

full_diag_cache <- list()
ppml_tbl <- rbindlist(lapply(targets, function(target) {
  rate <- production_rate[, target]
  obs <- observed[, target]
  mm <- weighted_rate_metrics(obs, rate, w)
  sm <- weighted_rate_metrics(
    season[[target]][matched] / season_mins,
    season_totals_prod[, target] / season_mins,
    season_mins
  )
  residual <- obs - rate
  starter <- dt[started == 1L, .(starter_role, poss_q, exposure, residual = residual[.I])]
  bias <- starter[, .(mean_resid = weighted.mean(residual, exposure)), by = .(starter_role, poss_q)]

  fr <- full_rate(production_full, production_design, target)
  y_t <- dt[[target]]
  mu_t <- fr * w
  phi_t <- sum((y_t - mu_t)^2 / mu_t) / (nrow(dt) - p_ppml)
  wx_t <- production_design$x * sqrt(mu_t)
  bread_t <- chol2inv(chol(crossprod(wx_t)))
  h_t <- rowSums((wx_t %*% bread_t) * wx_t)
  r_prs_t <- (y_t - mu_t) / sqrt(mu_t * phi_t * (1 - h_t))
  cd_t <- r_prs_t^2 * h_t / (p_ppml * (1 - h_t))
  gvif_t <- match_term_gvif(bread_t, production_design$labels)

  if (target == "xG_off") {
    full_diag_cache <<- list(
      fr = fr, y = y_t, mu = mu_t, phi = phi_t, h = h_t, r_prs = r_prs_t, cd = cd_t
    )
  }

  data.table(
    model_id = "PPML_Interaction",
    target = labels[[target]],
    n_match = nrow(dt),
    n_player_season = length(matched),
    match_w_oof_rmse = mm[["rmse"]],
    match_w_oof_r2 = mm[["r2"]],
    match_w_oof_mae = weighted.mean(abs(residual), w),
    season_w_oof_rmse = sm[["rmse"]],
    season_w_oof_r2 = sm[["r2"]],
    sum_pred_over_obs = sum(rate * w) / sum(dt[[target]]),
    max_abs_cell_bias = max(abs(bias$mean_resid)),
    dispersion_phi = phi_t,
    max_gvif_adj = max(gvif_t$gvif_adj),
    max_gvif_adj_term = gvif_t$term_group[which.max(gvif_t$gvif_adj)],
    max_hat = max(h_t),
    max_cooks_d = max(cd_t),
    fold1_max_rate_diff = production_error[[target]]
  )
}))
fwrite(ppml_tbl, "output/tables/09a_ppml_oof_diagnostics.csv", bom = TRUE)

build_career <- function(totals, model_id, xg = c("xG_off", "xG_on")) {
  d <- season[matched, .(player_fbid, Player, Mins_90, G_np_shot)]
  d[, `:=`(
    off = season[[xg[1L]]][matched] - totals[, xg[1L]],
    on  = season[[xg[2L]]][matched] - totals[, xg[2L]],
    net = G_np_shot - rowSums(totals[, xg, drop = FALSE])
  )]
  d[, .(
    Player = Player[which.max(Mins_90)],
    Total_Mins_90 = sum(Mins_90),
    off_total_90 = sum(off) / sum(Mins_90),
    on_total_90 = sum(on) / sum(Mins_90),
    vol_total_90 = sum(off + on) / sum(Mins_90),
    net_contrib_90 = sum(net) / sum(Mins_90)
  ), by = player_fbid][Total_Mins_90 >= 30][, model_id := model_id]
}

car_prod <- build_career(season_totals_prod, "PPML_Understat_xG")
car_my <- build_career(sum_match_predictions(dt, reference_ppml$rate), "PPML_Ref_My_xG", reference_targets)

pairs_xg <- merge(car_prod, car_my, by = "player_fbid", suffixes = c("_base", "_alt"))
xg_corr_tbl <- rbindlist(lapply(c("off_total_90", "on_total_90", "vol_total_90", "net_contrib_90"), function(metric) {
  x <- pairs_xg[[paste0(metric, "_base")]]
  y <- pairs_xg[[paste0(metric, "_alt")]]
  data.table(
    comparison = "PPML_Understat_xG vs PPML_Ref_My_xG",
    metric = metric,
    n_players = length(x),
    pearson_r = cor(x, y),
    spearman_rho = cor(x, y, method = "spearman"),
    mad_diff = mean(abs(x - y)),
    max_abs_diff = max(abs(x - y))
  )
}))
fwrite(xg_corr_tbl, "output/tables/09b_ppml_xg_source_corr.csv", bom = TRUE)

# ------------------------------------------------------------------------------
# 2. Understat 原生 xG（主口径）与参考自建 My_xG (R/01) 亚群校准检验 & 样条敏感性
# ------------------------------------------------------------------------------
cat("[2/4] 检验 Understat xG 与参考 My_xG 亚群校准稳定性与样条自由度敏感性...\n")
us_np <- readRDS("cache/understat_shots_with_myxg.rds")
if (!("int_head_dist" %in% names(us_np))) {
  us_np[, `:=`(
    int_head_dist  = as.integer(is_head) * (log1p(dist_m_cap) - log1p(9.5)),
    int_head_angle = as.integer(is_head) * (angle_cap - 0.65)
  )]
}
us_np[, in_box := (x_m >= 88.49 & abs(y_m - 34.0) <= 20.17)]
eps <- 1e-10
us_np[, `:=`(
  logit_p    = qlogis(pmin(pmax(my_xg, eps), 1 - eps)),
  logit_p_us = qlogis(pmin(pmax(xG,    eps), 1 - eps))
)]

calc_calib <- function(d, grp_type, grp_val, p_col = "my_xg", logit_col = "logit_p") {
  p_vec <- d[[p_col]]
  l_vec <- d[[logit_col]]
  y_vec <- d$y_goal
  m_citl <- suppressWarnings(glm(y_vec ~ 1 + offset(l_vec), family = binomial()))
  m_slp  <- suppressWarnings(glm(y_vec ~ l_vec, family = binomial()))
  check_full_rank(m_citl)
  check_full_rank(m_slp)
  sm_c <- summary(m_citl)$coefficients
  sm_s <- summary(m_slp)$coefficients
  n <- nrow(d); g <- sum(y_vec); mp <- sum(p_vec)
  sd_g <- sqrt(sum(p_vec * (1 - p_vec)))
  data.table(
    group_type    = grp_type,
    group_value   = as.character(grp_val),
    n_shots       = n,
    n_goals       = g,
    pred_goals    = mp,
    sum_ratio     = mp / max(g, 1),
    ratio_lo95    = mp / max(g + 1.96 * sd_g, 1),
    ratio_hi95    = mp / max(g - 1.96 * sd_g, 1),
    citl          = sm_c[1, 1],
    citl_se       = sm_c[1, 2],
    cal_slope     = sm_s[2, 1],
    slope_se      = sm_s[2, 2],
    slope_lo95    = sm_s[2, 1] - 1.96 * sm_s[2, 2],
    slope_hi95    = sm_s[2, 1] + 1.96 * sm_s[2, 2],
    oof_logloss   = safe_logloss(y_vec, p_vec),
    oof_brier     = mean((y_vec - p_vec)^2),
    oof_auc       = calc_auc_roc(y_vec, p_vec)
  )
}

sub_rows <- list()
for (yr in sort(unique(us_np$season))) {
  sub_rows[[length(sub_rows) + 1L]] <- calc_calib(us_np[season == yr], "Season",    yr, "my_xg", "logit_p")
  sub_rows[[length(sub_rows) + 1L]] <- calc_calib(us_np[season == yr], "US_Season", yr, "xG",    "logit_p_us")
}
for (lg in sort(unique(us_np$league_clean))) {
  sub_rows[[length(sub_rows) + 1L]] <- calc_calib(us_np[league_clean == lg], "League",    lg, "my_xg", "logit_p")
  sub_rows[[length(sub_rows) + 1L]] <- calc_calib(us_np[league_clean == lg], "US_League", lg, "xG",    "logit_p_us")
}
sub_rows[[length(sub_rows) + 1L]] <- calc_calib(us_np[is_head == FALSE], "BodyPart",    "Foot_or_Other", "my_xg", "logit_p")
sub_rows[[length(sub_rows) + 1L]] <- calc_calib(us_np[is_head == TRUE],  "BodyPart",    "Head",          "my_xg", "logit_p")
sub_rows[[length(sub_rows) + 1L]] <- calc_calib(us_np[is_head == FALSE], "US_BodyPart", "Foot_or_Other", "xG",    "logit_p_us")
sub_rows[[length(sub_rows) + 1L]] <- calc_calib(us_np[is_head == TRUE],  "US_BodyPart", "Head",          "xG",    "logit_p_us")
sub_rows[[length(sub_rows) + 1L]] <- calc_calib(us_np[in_box == TRUE],   "Zone",        "Inside_Box",    "my_xg", "logit_p")
sub_rows[[length(sub_rows) + 1L]] <- calc_calib(us_np[in_box == FALSE],  "Zone",        "Outside_Box",   "my_xg", "logit_p")
sub_rows[[length(sub_rows) + 1L]] <- calc_calib(us_np[in_box == TRUE],   "US_Zone",     "Inside_Box",    "xG",    "logit_p_us")
sub_rows[[length(sub_rows) + 1L]] <- calc_calib(us_np[in_box == FALSE],  "US_Zone",     "Outside_Box",   "xG",    "logit_p_us")

df_specs <- list(
  list(lbl = "df=(5,4)", d = 5L, a = 4L),
  list(lbl = "df=(7,6)_Main", d = 7L, a = 6L),
  list(lbl = "df=(9,8)", d = 9L, a = 8L)
)
seasons_10 <- sort(unique(us_np$season))
us_min <- us_np[, .(season, y_goal, dist_m_cap, angle_cap, is_head, is_other_body,
                    situation_clean, int_head_dist, int_head_angle, lastAction_group)]
for (ds in df_specs) {
  if (ds$lbl == "df=(7,6)_Main") {
    oof_d <- us_np$my_xg
  } else {
    fml_ds <- as.formula(sprintf(
      "y_goal ~ ns(dist_m_cap, df=%d, Boundary.knots=c(0.5,45.0)) + ns(angle_cap, df=%d, Boundary.knots=c(0.02,2.80)) + is_head + is_other_body + situation_clean + int_head_dist + int_head_angle + lastAction_group",
      ds$d, ds$a
    ))
    full_ds <- glm(fml_ds, data = us_min, family = binomial())
    check_full_rank(full_ds)
    start_ds <- stats::coef(full_ds)
    oof_d <- numeric(nrow(us_min))
    for (s_yr in seasons_10) {
      tr_ix <- which(us_min$season != s_yr); te_ix <- which(us_min$season == s_yr)
      fit_d <- glm(fml_ds, data = us_min[tr_ix], family = binomial(), start = start_ds)
      check_full_rank(fit_d, length(start_ds))
      oof_d[te_ix] <- as.numeric(predict(fit_d, newdata = us_min[te_ix], type = "response"))
    }
  }
  sub_rows[[length(sub_rows) + 1L]] <- data.table(
    group_type  = "Spline_DF_LOSO",
    group_value = ds$lbl,
    n_shots     = nrow(us_np),
    n_goals     = sum(us_np$y_goal),
    pred_goals  = sum(oof_d),
    sum_ratio   = sum(oof_d) / sum(us_np$y_goal),
    ratio_lo95  = NA_real_, ratio_hi95 = NA_real_,
    citl        = NA_real_, citl_se = NA_real_,
    cal_slope   = NA_real_, slope_se = NA_real_, slope_lo95 = NA_real_, slope_hi95 = NA_real_,
    oof_logloss = safe_logloss(us_np$y_goal, oof_d),
    oof_brier   = mean((us_np$y_goal - oof_d)^2),
    oof_auc     = calc_auc_roc(us_np$y_goal, oof_d)
  )
}
sub_tbl <- rbindlist(sub_rows)
fwrite(sub_tbl, "output/tables/09e_myxg_subgroup_calibration.csv", bom = TRUE)

yr_my <- sub_tbl[group_type == "Season"][, `:=`(season_yr = as.integer(group_value), model_lbl = "参考自建 My_xG (M5)")]
yr_us <- sub_tbl[group_type == "US_Season"][, `:=`(season_yr = as.integer(group_value), model_lbl = "主口径 Understat xG")]
yr_df <- rbind(yr_my, yr_us)
yr_df[, `:=`(
  obs_over_pred = n_goals / pred_goals,
  ci_lo = 1 - 1.96 * sqrt(pred_goals * (1 - n_goals / n_shots)) / pred_goals,
  ci_hi = 1 + 1.96 * sqrt(pred_goals * (1 - n_goals / n_shots)) / pred_goals,
  model_lbl = factor(model_lbl, levels = c("主口径 Understat xG", "参考自建 My_xG (M5)"))
)]

p_d3_left <- ggplot() +
  geom_ribbon(data = yr_df[model_lbl == "参考自建 My_xG (M5)"],
              aes(x = season_yr, ymin = ci_lo, ymax = ci_hi), fill = "#E2E8F0", alpha = 0.65) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "#475569", linewidth = 0.65) +
  geom_line(data = yr_df, aes(x = season_yr, y = obs_over_pred, color = model_lbl, linetype = model_lbl), linewidth = 1.1) +
  geom_point(data = yr_df, aes(x = season_yr, y = obs_over_pred, color = model_lbl), size = 2.8) +
  scale_color_manual(name = NULL, values = c("主口径 Understat xG" = PAL_EFF, "参考自建 My_xG (M5)" = PAL_ON),
                     labels = c("主口径 Understat xG" = "Understat xG", "参考自建 My_xG (M5)" = "参考 My_xG")) +
  scale_linetype_manual(name = NULL, values = c("主口径 Understat xG" = "dashed", "参考自建 My_xG (M5)" = "solid"),
                        labels = c("主口径 Understat xG" = "Understat xG", "参考自建 My_xG (M5)" = "参考 My_xG")) +
  scale_x_continuous(breaks = seq(2014, 2023, by = 2)) +
  coord_cartesian(ylim = c(0.84, 1.12)) +
  labs(
    title = "逐年校准比（实际 / 预测）",
    x = "赛季起始年份", y = "实际进球 / 预测 xG"
  ) +
  theme_book(base_size = 12.5)

grp_sub <- sub_tbl[group_type %in% c("League", "BodyPart", "Zone")]
grp_labels <- c(
  "Premier League" = "英超",
  "La Liga"        = "西甲",
  "Serie A"        = "意甲",
  "Bundesliga"     = "德甲",
  "Ligue 1"        = "法甲",
  "Foot_or_Other"  = "脚射 / 其他",
  "Head"           = "头球",
  "Inside_Box"     = "禁区内",
  "Outside_Box"    = "禁区外"
)
grp_sub[, lbl := factor(unname(grp_labels[group_value]), levels = rev(unname(grp_labels)))]

p_d3_right <- ggplot(grp_sub, aes(x = cal_slope, y = lbl)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "#475569", linewidth = 0.65) +
  geom_errorbar(aes(xmin = slope_lo95, xmax = slope_hi95), orientation = "y",
                width = 0.25, linewidth = 0.95, color = PAL_OFF) +
  geom_point(size = 3.2, color = PAL_OFF) +
  geom_text(aes(label = sprintf("%.3f", cal_slope)), vjust = -0.65, size = 3.3,
            fontface = "bold", family = CN_FONT_FAMILY, color = "#1E293B") +
  labs(
    title = "亚群校准斜率（理想值 = 1.0）",
    x = "校准斜率 β_cal（95% CI）", y = NULL
  ) +
  theme_book(base_size = 12.5) +
  theme(panel.grid.major.y = element_blank())

save_cn_png_pair(
  p_d3_left, p_d3_right, file.path(diag_dir, "diag03_myxg_subgroup_calibration.png"),
  width = 15.4, height = 6.8, widths = c(1.02, 1.0),
  main_title = "xG 跨季稳定性与亚群校准",
  main_subtitle = sprintf("Understat 原生 xG vs 参考 My_xG · %s", PERIOD_MAIN),
  main_caption = "数据来源：understat.com"
)

# ------------------------------------------------------------------------------
# 3. 补充实验 B：StatsBomb 15/16 微观两部模型假设检验
# ------------------------------------------------------------------------------
cat("[3/4] 检验补充实验 B (StatsBomb 15/16 回合级两部模型) 过离散与残差假设...\n")
st_raw <- readRDS("cache/sb1516_possessions_stints.rds")
att <- st_raw[role_group %in% c("CF", "Winger", "CAM", "CM_DM")]
att[, cf_str2 := ifelse(cf_structure == "2plus_CF", "2plus_CF", "Single_CF")]
att[, role_cf := factor(paste(role_group, cf_str2, sep = " | "))]
att[, `:=`(
  start_zone    = factor(start_zone, levels = c("Mid_3rd", "Own_3rd", "Att_3rd")),
  pattern_group = factor(pattern_group, levels = c("Regular", "Counter", "Corner", "SetPiece_Throw", "Other")),
  score_state   = factor(score_state, levels = c("Tied", "Leading", "Trailing")),
  league        = factor(league)
)]

att_c <- att[, .(
  n_poss     = sum(n_poss),
  k_poss_off = sum(k_poss_off),
  k_poss_on  = sum(k_poss_on)
), by = .(team_id, role_cf, start_zone, pattern_group, score_state, is_home, league, opp_def_npxga_90)]

mp_off <- glm(cbind(k_poss_off, n_poss - k_poss_off) ~ role_cf + start_zone + pattern_group + score_state + is_home + league + opp_def_npxga_90,
              data = att_c, family = binomial())
mp_on  <- glm(cbind(k_poss_on,  n_poss - k_poss_on)  ~ role_cf + start_zone + pattern_group + score_state + is_home + league + opp_def_npxga_90,
              data = att_c, family = binomial())
check_full_rank(mp_off)
check_full_rank(mp_on)

cond_list <- list(
  list(name = "Cond_Shots_Off", sub = att[k_poss_off > 0L], fml = I(S_off / k_poss_off) ~ role_cf + start_zone + pattern_group + score_state + league + opp_def_npxga_90, wt = "k_poss_off", fl = 1.0),
  list(name = "Cond_xG_Off",    sub = att[k_poss_off > 0L], fml = I(xG_off / k_poss_off) ~ role_cf + start_zone + pattern_group + score_state + league + opp_def_npxga_90, wt = "k_poss_off", fl = 0.01),
  list(name = "Cond_Shots_On",  sub = att[k_poss_on > 0L],  fml = I(S_on / k_poss_on)   ~ role_cf + start_zone + pattern_group + score_state + league + opp_def_npxga_90, wt = "k_poss_on",  fl = 1.0),
  list(name = "Cond_xG_On",     sub = att[k_poss_on > 0L],  fml = I(xG_on / k_poss_on)  ~ role_cf + start_zone + pattern_group + score_state + league + opp_def_npxga_90, wt = "k_poss_on",  fl = 0.01)
)

sb_diag_rows <- list(
  data.table(
    stage = "Part1_Binomial_xShot_Off",
    n_obs = nrow(att_c),
    pearson_chi2_over_df = sum(residuals(mp_off, type = "pearson")^2) / df.residual(mp_off),
    deviance_over_df     = deviance(mp_off) / df.residual(mp_off),
    bp_stat = NA_real_, bp_p = NA_real_, resid_skew = NA_real_, clamped_pct = NA_real_
  ),
  data.table(
    stage = "Part1_Binomial_xShot_On",
    n_obs = nrow(att_c),
    pearson_chi2_over_df = sum(residuals(mp_on, type = "pearson")^2) / df.residual(mp_on),
    deviance_over_df     = deviance(mp_on) / df.residual(mp_on),
    bp_stat = NA_real_, bp_p = NA_real_, resid_skew = NA_real_, clamped_pct = NA_real_
  )
)

for (cd in cond_list) {
  dsub <- cd$sub; w_c <- dsub[[cd$wt]]
  mc <- lm(cd$fml, data = dsub, weights = w_c)
  check_full_rank(mc)
  bp_c <- koenker_bp_test(mc, w = w_c)
  sk_c <- calc_skew_kurt(sqrt(w_c) * residuals(mc))
  pr_c <- as.numeric(predict(mc))
  sb_diag_rows[[length(sb_diag_rows) + 1L]] <- data.table(
    stage = paste0("Part2_", cd$name),
    n_obs = nrow(dsub),
    pearson_chi2_over_df = NA_real_,
    deviance_over_df     = NA_real_,
    bp_stat    = bp_c$stat,
    bp_p       = bp_c$p_val,
    resid_skew = sk_c$skew,
    clamped_pct = 100 * mean(pr_c < cd$fl)
  )
}
fwrite(rbindlist(sb_diag_rows), "output/tables/09f_micro_sb_diagnostics.csv", bom = TRUE)

# ------------------------------------------------------------------------------
# 4. 比赛级 PPML 主模型经典 4 合 1 诊断图 (diag05)
# ------------------------------------------------------------------------------
cat("[4/4] 绘制比赛级 PPML 主模型四联诊断图 (diag05_benchmark_classic_4panel.png)...\n")

set.seed(2026)
scatter_rows <- sample.int(nrow(dt), 5000L)

y <- full_diag_cache$y
mu <- full_diag_cache$mu
ppml_full_rate <- full_diag_cache$fr
phi_ppml <- full_diag_cache$phi
h_ppml <- full_diag_cache$h
r_ppml_prs <- full_diag_cache$r_prs
cd_ppml <- full_diag_cache$cd

ppml_unit_deviance <- poisson()$dev.resids(y, mu, rep(1, length(y)))
r_ppml_dev <- sign(y - mu) * sqrt(pmax(0, ppml_unit_deviance)) /
  sqrt(phi_ppml * (1 - h_ppml))

d5_df <- data.table(
  Player = season$Player[dt$panel_row],
  Season_End_Year = dt$Season_End_Year,
  date = dt$local_date,
  Opp_Squad_clean = dt$Opp_Squad_clean,
  fit_ppml_90 = ppml_full_rate,
  res_90 = y / w - ppml_full_rate,
  weight = w,
  pct_ppml = frank(ppml_full_rate, ties.method = "average") / nrow(dt),
  r_ppml_dev = r_ppml_dev,
  r_ppml_prs = r_ppml_prs,
  hat_ppml = h_ppml,
  cook_ppml = cd_ppml
)
d5_samp <- d5_df[scatter_rows]

# Panel 1: Residuals vs Fitted (PPML scatter + 10-decile weighted mean residual)
d5_df[, decile := ceiling(frank(fit_ppml_90, ties.method = "average") / .N * 10)]
res_bins <- d5_df[, .(
  fit_ppml_90 = weighted.mean(fit_ppml_90, weight),
  res_90 = weighted.mean(res_90, weight)
), by = decile][order(decile)]

p5_1 <- ggplot(d5_samp, aes(x = fit_ppml_90, y = res_90)) +
  geom_point(alpha = 0.20, size = 1.0, color = "#64748B") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#334155", linewidth = 0.6) +
  geom_line(data = res_bins, color = PAL_ON, linewidth = 1.25) +
  geom_point(data = res_bins, color = PAL_ON, size = 2.5) +
  coord_cartesian(ylim = c(-0.9, 2.2)) +
  labs(
    title = "1. Residuals vs Fitted",
    x = "PPML 拟合无球基准 xG / 90", y = "实际 − 拟合（/90）"
  ) +
  theme_book(base_size = 12.5)

# Panel 2: Normal Q-Q Plot (PPML deviance residuals)
probs_qq <- stats::ppoints(600L)
qq_dt <- data.table(
  theo = stats::qnorm(probs_qq),
  samp = as.numeric(stats::quantile(r_ppml_dev, probs = probs_qq, names = FALSE))
)

p5_2 <- ggplot(qq_dt, aes(x = theo, y = samp)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#334155", linewidth = 0.6) +
  geom_line(color = PAL_ON, linewidth = 1.25, alpha = 0.94) +
  labs(
    title = "2. Normal Q-Q Plot",
    x = "正态理论分位数 N(0,1)", y = "标准化偏差残差分位数"
  ) +
  theme_book(base_size = 12.5)

# Panel 3: Scale-Location (PPML standardized Pearson residuals)
p5_3 <- ggplot(d5_samp, aes(x = pct_ppml, y = sqrt(abs(r_ppml_prs)))) +
  geom_point(alpha = 0.20, size = 1.0, color = "#64748B") +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = PAL_ON, linewidth = 1.25) +
  scale_x_continuous(labels = function(x) sprintf("%.0f%%", x * 100)) +
  labs(
    title = "3. Scale-Location",
    x = "拟合基准百分位", y = "√|标准化皮尔逊残差|"
  ) +
  theme_book(base_size = 12.5)

# Panel 4: Residuals vs Leverage (PPML + Top 3 Cook's D + Contours)
top_cd_idx <- order(-d5_df$cook_ppml)[1:3]
top_cd_dt  <- copy(d5_df[top_cd_idx])
top_cd_dt[, lbl := sprintf("%s · %s\nD = %.4f", Player, date, cook_ppml)]

h_grid <- seq(max(min(d5_df$hat_ppml), 1e-6), max(d5_df$hat_ppml) * 1.02, length.out = 200L)
y_lim4 <- range(c(d5_samp$r_ppml_prs, top_cd_dt$r_ppml_prs))
contour_dt <- rbindlist(lapply(signif(max(cd_ppml) * c(.40, .85), 2L), function(d_val) {
  rp_bnd <- sqrt(d_val * p_ppml * (1 - h_grid) / h_grid)
  rbind(
    data.table(h = h_grid, rp =  rp_bnd, d_lbl = sprintf("Cook D=%.4f", d_val), sgn = "pos"),
    data.table(h = h_grid, rp = -rp_bnd, d_lbl = sprintf("Cook D=%.4f", d_val), sgn = "neg")
  )
}))
contour_dt <- contour_dt[rp >= y_lim4[1] * 1.15 & rp <= y_lim4[2] * 1.15]

p5_4 <- ggplot(d5_samp, aes(x = hat_ppml, y = r_ppml_prs)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.5) +
  geom_point(alpha = 0.24, size = 1.1, color = "#64748B") +
  {if (nrow(contour_dt) > 0L) geom_line(data = contour_dt, aes(x = h, y = rp, group = interaction(d_lbl, sgn)),
                                        linetype = "dotted", color = PAL_STAR, linewidth = 0.65)} +
  geom_point(data = top_cd_dt, aes(x = hat_ppml, y = r_ppml_prs), color = PAL_STAR, size = 3.2) +
  ggrepel::geom_label_repel(
    data = top_cd_dt, aes(x = hat_ppml, y = r_ppml_prs, label = lbl),
    family = CN_FONT_FAMILY, size = 3.1, fontface = "bold", color = PAL_STAR,
    fill = "#FFFFFFEA", box.padding = 0.45, min.segment.length = 0, max.overlaps = Inf
  ) +
  annotate(
    "label", x = max(d5_df$hat_ppml) * 0.98, y = 0.45, hjust = 1, vjust = 0,
    family = CN_FONT_FAMILY, size = 3.1, fill = "#FFFFFFEE", color = "#1E293B",
    label = sprintf("max h_ii = %.4f\nmax Cook D = %.4f", max(d5_df$hat_ppml), max(d5_df$cook_ppml))
  ) +
  coord_cartesian(ylim = y_lim4 * 1.08) +
  labs(
    title = "4. Residuals vs Leverage",
    x = "杠杆值 h_ii", y = "标准化皮尔逊残差"
  ) +
  theme_book(base_size = 12.5)

save_cn_png_2x2(
  p5_1, p5_2, p5_3, p5_4,
  path = file.path(diag_dir, "diag05_benchmark_classic_4panel.png"),
  width = 16.0, height = 11.0,
  main_title = "比赛级 PPML 基准四联诊断",
  main_subtitle = sprintf("xxG_off_90 · 264,002 次出场 · %s", PERIOD_MAIN),
  main_caption = SOURCE_MAIN
)

for (old_f in c(
  "output/tables/09a_wls_assumption_tests.csv",
  "output/tables/09b_wls_vs_ppml_oof_metrics.csv",
  "output/tables/09c_wls_vs_ppml_player_corr.csv",
  "output/tables/09d_model_sensitivity_stars.csv",
  file.path(diag_dir, "diag01_wls_residual_and_bias.png"),
  file.path(diag_dir, "diag02_benchmark_models_compare.png")
)) {
  if (file.exists(old_f)) unlink(old_f)
}

cat("=== [Step 9] 全部模型假设诊断完成！已输出 09a / 09b / 09e / 09f 表与 diag03 / diag05 图 ===\n")
