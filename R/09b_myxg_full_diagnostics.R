# ==============================================================================
# R/09b_myxg_full_diagnostics.R
# 第 9b 步：自建 My_xG (M5) 与补充实验 A (StatsBomb 15/16) 逻辑回归全套假设检验
#
# 检验模块：
#   1. Pregibon (1980) Link Test：对比纯线性几何上下文模型 M2 与主模型 M5 样本外设定偏差；
#   2. 联结函数稳健性（11 折 LOSO-CV）：Logit vs Probit vs Cloglog；
#   3. Gelman-Hill (2007) 40 等频分箱残差检验（按预测概率、射门距离、射门张角）；
#   4. Hosmer-Lemeshow 十分位拟合优度 + 进攻方式 / 前置动作 / 距离带亚群校准；
#   5. 独立性与聚类稳健标准误（比赛 match_id / 球员 player_id CR1 三明治方差膨胀比）、
#      广义方差膨胀因子 (GVIF^(1/(2*Df)))、完全/准完全分离、离散度与杠杆/Cook 距离诊断；
#   6. 补充实验 A (StatsBomb 15/16 无防守坐标版 vs 满配防守帧版) 逻辑回归核心体检。
#
# 输出表格：
#   output/tables/09g_myxg_full_assumptions.csv
#   output/tables/09h_myxg_decile_and_action_calib.csv
#   output/tables/09i_myxg_cluster_se_and_gvif.csv
# 输出图表（220 dpi）：
#   output/figures/diagnostics/diag04_myxg_binned_residuals_and_link.png
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
  library(splines)
  library(ggplot2)
  library(scales)
})

source("R/helpers.R")
ensure_project_dirs()

diag_dir <- "output/figures/diagnostics"
dir.create(diag_dir, recursive = TRUE, showWarnings = FALSE)

cat("=== [Step 9b] 开始自建 My_xG 与 StatsBomb 逻辑回归全套假设检验 ===\n")

stopifnot(
  file.exists("cache/understat_shots_with_myxg.rds"),
  file.exists("cache/sb1516_shots_enriched.rds")
)

# ------------------------------------------------------------------------------
# 纯基础 R 逻辑回归诊断工具函数
# ------------------------------------------------------------------------------
calc_binned_resid <- function(y, p, order_var, n_bins = 40L) {
  ok <- is.finite(y) & is.finite(p) & is.finite(order_var)
  dt_b <- data.table(y = y[ok], p = p[ok], x = order_var[ok])
  dt_b[, bin := dplyr::ntile(x, n_bins)]
  res <- dt_b[, .(
    n          = .N,
    x_mean     = mean(x),
    p_mean     = mean(p),
    obs_rate   = mean(y),
    mean_resid = mean(y - p),
    se_bin     = sqrt(mean(p * (1 - p)) / .N)
  ), by = bin][order(bin)]
  res[, `:=`(
    z_bin      = mean_resid / pmax(se_bin, 1e-12),
    within_2se = abs(mean_resid) <= 2 * se_bin
  )]
  res
}

calc_decile_hl <- function(y, p) {
  dt_d <- data.table(y = y, p = p)[, decile := dplyr::ntile(p, 10L)]
  dtab <- dt_d[, .(
    group_type = "Decile",
    group_value = sprintf("D%02d", unique(decile)),
    n_shots    = .N,
    obs_goals  = sum(y),
    pred_goals = sum(p),
    obs_rate   = mean(y),
    pred_rate  = mean(p)
  ), by = decile][order(decile)]
  dtab[, `:=`(
    diff_pp    = 100 * (obs_rate - pred_rate),
    sum_ratio  = pred_goals / pmax(obs_goals, 1),
    hl_contrib = (obs_goals - pred_goals)^2 / pmax(pred_goals * (1 - pred_rate), 1e-12)
  )]
  N <- nrow(dt_d)
  ece <- sum((dtab$n_shots / N) * abs(dtab$obs_rate - dtab$pred_rate))
  mce <- max(abs(dtab$obs_rate - dtab$pred_rate))
  hl_chi2 <- sum(dtab$hl_contrib)
  hl_p <- stats::pchisq(hl_chi2, df = max(nrow(dtab) - 2L, 1L), lower.tail = FALSE)
  list(table = dtab[, -"decile"], ece = ece, mce = mce, hl_chi2 = hl_chi2, hl_p = hl_p)
}

calc_glm_cr1 <- function(X, resid_vec, H_inv, cluster_vec) {
  S_g <- rowsum(X * resid_vec, group = as.character(cluster_vec), reorder = FALSE)
  G <- nrow(S_g)
  meat <- crossprod(S_g)
  vcov_cl <- (G / max(G - 1L, 1L)) * (H_inv %*% meat %*% H_inv)
  sqrt(pmax(diag(vcov_cl), 0))
}

calc_weighted_gvif <- function(X, w, term_labels) {
  X_sub <- X[, -1L, drop = FALSE]
  asgn <- attr(X, "assign")[-1L]
  R <- stats::cov.wt(X_sub, wt = w, cor = TRUE)$cor
  col_vif <- diag(solve(R))
  log_det_R <- as.numeric(determinant(R, logarithm = TRUE)$modulus)

  term_ids <- sort(unique(asgn))
  gvif_by_group <- numeric(length(term_ids))
  df_by_group   <- integer(length(term_ids))
  names(gvif_by_group) <- term_labels[term_ids]
  names(df_by_group)   <- term_labels[term_ids]

  for (k in seq_along(term_ids)) {
    g <- term_ids[k]
    idx <- which(asgn == g)
    df_g <- length(idx)
    df_by_group[k] <- df_g
    if (length(idx) == ncol(R)) {
      gvif_by_group[k] <- 1.0
    } else {
      ld1 <- as.numeric(determinant(R[idx, idx, drop = FALSE], logarithm = TRUE)$modulus)
      ld2 <- as.numeric(determinant(R[-idx, -idx, drop = FALSE], logarithm = TRUE)$modulus)
      gvif_g <- exp(ld1 + ld2 - log_det_R)
      gvif_by_group[k] <- gvif_g^(1 / (2 * df_g))
    }
  }

  data.table(
    term      = colnames(X_sub),
    term_group = term_labels[asgn],
    term_df   = df_by_group[as.character(term_labels[asgn])],
    col_vif   = as.numeric(col_vif),
    gvif_adj  = as.numeric(gvif_by_group[as.character(term_labels[asgn])])
  )
}

run_pregibon <- function(y, p) {
  eps <- 1e-10
  p_c <- pmin(pmax(p, eps), 1 - eps)
  eta <- stats::qlogis(p_c)
  m_link <- suppressWarnings(stats::glm(y ~ eta + I(eta^2), family = binomial()))
  m_slp  <- suppressWarnings(stats::glm(y ~ eta, family = binomial()))
  sm_l <- summary(m_link)$coefficients
  sm_s <- summary(m_slp)$coefficients
  list(
    gamma0 = sm_l[1, 1], gamma1 = sm_l[2, 1],
    gamma2 = sm_l[3, 1], gamma2_se = sm_l[3, 2], gamma2_p = sm_l[3, 4],
    cal_slope = sm_s[2, 1], cal_slope_se = sm_s[2, 2],
    logloss = safe_logloss(y, p_c),
    brier   = mean((y - p_c)^2),
    auc     = calc_auc_roc(y, p_c)
  )
}

# ------------------------------------------------------------------------------
# 1. 加载 Understat 11 季主模型缓存与公式设定
# ------------------------------------------------------------------------------
cat("[1/6] 加载 Understat 10 季非点球射门缓存并校验 M5 设计矩阵...\n")
us_np <- readRDS("cache/understat_shots_with_myxg.rds")
if (!("int_head_dist" %in% names(us_np))) {
  us_np[, `:=`(
    int_head_dist  = as.integer(is_head) * (log1p(dist_m_cap) - log1p(9.5)),
    int_head_angle = as.integer(is_head) * (angle_cap - 0.65)
  )]
}
fml_m5 <- y_goal ~ ns(dist_m_cap, df = 7, Boundary.knots = c(0.5, 45.0)) +
  ns(angle_cap, df = 6, Boundary.knots = c(0.02, 2.80)) +
  is_head + is_other_body + situation_clean +
  int_head_dist + int_head_angle +
  lastAction_group

m5_full <- stats::glm(fml_m5, data = us_np, family = binomial())
X_m5 <- stats::model.matrix(m5_full)
y_m5 <- us_np$y_goal
term_labels_m5 <- attr(stats::terms(m5_full), "term.labels")

assump_rows <- list()
add_metric <- function(mod_id, blk, m_name, val, note = "") {
  assump_rows[[length(assump_rows) + 1L]] <<- data.table(
    model_scope = mod_id,
    check_block = blk,
    metric_name = m_name,
    metric_value = as.numeric(val),
    note = note
  )
}

# ------------------------------------------------------------------------------
# 2. Pregibon Link Test (M2_Linear vs M5_Main) + Link Function LOSO-CV
# ------------------------------------------------------------------------------
cat("[2/6] 运行 Pregibon (1980) 联结设定检验与 Logit/Probit/Cloglog LOSO-CV 对比...\n")
pg_m2 <- run_pregibon(y_m5, us_np$my_xg_linear)
pg_m5 <- run_pregibon(y_m5, us_np$my_xg)
pg_us <- run_pregibon(y_m5, us_np$xG)

for (nm in c("gamma1", "gamma2", "gamma2_se", "gamma2_p", "cal_slope", "logloss", "brier", "auc")) {
  add_metric("My_xG_M2_Linear", "Pregibon_Link_Test", nm, pg_m2[[nm]], "Strict 10-fold LOSO-CV OOF")
  add_metric("My_xG_M5_Main",   "Pregibon_Link_Test", nm, pg_m5[[nm]], "Strict 10-fold LOSO-CV OOF")
  add_metric("Understat_xG_Main", "Pregibon_Link_Test", nm, pg_us[[nm]], "Native Understat xG (10yr)")
}

hl_us <- calc_decile_hl(y_m5, us_np$xG)
add_metric("Understat_xG_Main", "Hosmer_Lemeshow", "hl_chi2_df8",  hl_us$hl_chi2)
add_metric("Understat_xG_Main", "Hosmer_Lemeshow", "hl_p_value",   hl_us$hl_p)
add_metric("Understat_xG_Main", "Hosmer_Lemeshow", "ece_10decile", hl_us$ece)
add_metric("Understat_xG_Main", "Hosmer_Lemeshow", "mce_10decile", hl_us$mce)
add_metric("Understat_xG_Main", "Hosmer_Lemeshow", "sum_ratio",    sum(us_np$xG) / sum(y_m5))

seasons_11 <- sort(unique(us_np$season))
season_idx <- lapply(seasons_11, function(s) which(us_np$season == s))

hl_logit <- calc_decile_hl(y_m5, us_np$my_xg)
add_metric("My_xG_M5_Logit", "Link_LOSO_CV", "oof_logloss", safe_logloss(y_m5, us_np$my_xg))
add_metric("My_xG_M5_Logit", "Link_LOSO_CV", "oof_brier",   mean((y_m5 - us_np$my_xg)^2))
add_metric("My_xG_M5_Logit", "Link_LOSO_CV", "oof_auc",     calc_auc_roc(y_m5, us_np$my_xg))
add_metric("My_xG_M5_Logit", "Link_LOSO_CV", "sum_ratio",   sum(us_np$my_xg) / sum(y_m5))
add_metric("My_xG_M5_Logit", "Link_LOSO_CV", "ece_10decile", hl_logit$ece)
add_metric("My_xG_M5_Logit", "Link_LOSO_CV", "mce_10decile", hl_logit$mce)

for (lk in c("probit", "cloglog")) {
  fam_lk <- stats::binomial(link = lk)
  fit_start <- suppressWarnings(stats::glm.fit(x = X_m5, y = y_m5, family = fam_lk))
  start_cf <- fit_start$coefficients
  start_cf[is.na(start_cf)] <- 0
  oof_lk <- numeric(length(y_m5))
  for (te_ix in season_idx) {
    tr_ix <- seq_len(length(y_m5))[-te_ix]
    fit_f <- suppressWarnings(stats::glm.fit(
      x = X_m5[tr_ix, , drop = FALSE], y = y_m5[tr_ix],
      family = fam_lk, start = start_cf
    ))
    cf_f <- fit_f$coefficients
    cf_f[is.na(cf_f)] <- 0
    eta_te <- as.numeric(X_m5[te_ix, , drop = FALSE] %*% cf_f)
    oof_lk[te_ix] <- pmin(pmax(fam_lk$linkinv(eta_te), 1e-12), 1 - 1e-12)
  }
  stopifnot(all(is.finite(oof_lk)))
  hl_lk <- calc_decile_hl(y_m5, oof_lk)
  m_lbl <- paste0("My_xG_M5_", toupper(substr(lk, 1, 1)), substr(lk, 2, nchar(lk)))
  add_metric(m_lbl, "Link_LOSO_CV", "oof_logloss",  safe_logloss(y_m5, oof_lk))
  add_metric(m_lbl, "Link_LOSO_CV", "oof_brier",    mean((y_m5 - oof_lk)^2))
  add_metric(m_lbl, "Link_LOSO_CV", "oof_auc",      calc_auc_roc(y_m5, oof_lk))
  add_metric(m_lbl, "Link_LOSO_CV", "sum_ratio",    sum(oof_lk) / sum(y_m5))
  add_metric(m_lbl, "Link_LOSO_CV", "ece_10decile", hl_lk$ece)
  add_metric(m_lbl, "Link_LOSO_CV", "mce_10decile", hl_lk$mce)
}

# ------------------------------------------------------------------------------
# 3. Gelman-Hill 分箱残差检验（40 等频箱：预测概率 / 射门距离 / 射门张角）
# ------------------------------------------------------------------------------
cat("[3/6] 计算 Gelman-Hill (2007) 40 分箱残差诊断...\n")
bin_m5_p   <- calc_binned_resid(y_m5, us_np$my_xg, us_np$my_xg, 40L)
bin_m2_p   <- calc_binned_resid(y_m5, us_np$my_xg_linear, us_np$my_xg_linear, 40L)
ok_dist35  <- us_np$dist_m <= 35
bin_m5_d   <- calc_binned_resid(y_m5[ok_dist35], us_np$my_xg[ok_dist35], us_np$dist_m[ok_dist35], 40L)
bin_m2_d   <- calc_binned_resid(y_m5[ok_dist35], us_np$my_xg_linear[ok_dist35], us_np$dist_m[ok_dist35], 40L)
bin_m5_a   <- calc_binned_resid(y_m5, us_np$my_xg, us_np$angle_rad, 40L)
bin_m2_a   <- calc_binned_resid(y_m5, us_np$my_xg_linear, us_np$angle_rad, 40L)

add_bin_summary <- function(mod_id, axis_lbl, bdf) {
  add_metric(mod_id, paste0("Gelman_Hill_", axis_lbl), "share_within_2se", mean(bdf$within_2se))
  add_metric(mod_id, paste0("Gelman_Hill_", axis_lbl), "max_abs_bin_z",    max(abs(bdf$z_bin)))
  add_metric(mod_id, paste0("Gelman_Hill_", axis_lbl), "max_abs_bin_resid", max(abs(bdf$mean_resid)))
}
add_bin_summary("My_xG_M5_Main",   "PredProb", bin_m5_p)
add_bin_summary("My_xG_M2_Linear", "PredProb", bin_m2_p)
add_bin_summary("My_xG_M5_Main",   "Dist_le35m", bin_m5_d)
add_bin_summary("My_xG_M2_Linear", "Dist_le35m", bin_m2_d)
add_bin_summary("My_xG_M5_Main",   "Angle", bin_m5_a)
add_bin_summary("My_xG_M2_Linear", "Angle", bin_m2_a)

# ------------------------------------------------------------------------------
# 4. Hosmer-Lemeshow 十分位 + Situation / LastAction / Distance 亚群校准表
# ------------------------------------------------------------------------------
cat("[4/6] 生成十分位 HL 与进攻方式 / 前置动作 / 距离带校准表 (09h)...\n")
add_metric("My_xG_M5_Main", "Hosmer_Lemeshow", "hl_chi2_df8", hl_logit$hl_chi2)
add_metric("My_xG_M5_Main", "Hosmer_Lemeshow", "hl_p_value",  hl_logit$hl_p)
add_metric("My_xG_M5_Main", "Hosmer_Lemeshow", "ece_10decile", hl_logit$ece)
add_metric("My_xG_M5_Main", "Hosmer_Lemeshow", "mce_10decile", hl_logit$mce)

us_np[, dist_bucket := factor(
  fifelse(dist_m < 6, "<6m",
  fifelse(dist_m < 11, "6-11m",
  fifelse(dist_m < 16.5, "11-16.5m",
  fifelse(dist_m < 22, "16.5-22m",
  fifelse(dist_m < 30, "22-30m", ">30m"))))),
  levels = c("<6m", "6-11m", "11-16.5m", "16.5-22m", "22-30m", ">30m")
)]

summarise_grp <- function(dt_in, col_nm, type_lbl) {
  dt_in[, .(
    group_type  = type_lbl,
    group_value = as.character(get(col_nm)[1]),
    n_shots     = .N,
    obs_goals   = sum(y_goal),
    pred_goals  = sum(my_xg),
    obs_rate    = mean(y_goal),
    pred_rate   = mean(my_xg)
  ), by = col_nm][, `:=`(
    diff_pp    = 100 * (obs_rate - pred_rate),
    sum_ratio  = pred_goals / pmax(obs_goals, 1),
    hl_contrib = (obs_goals - pred_goals)^2 / pmax(pred_goals * (1 - pred_rate), 1e-12)
  )][, -1, with = FALSE]
}

calib_09h <- rbindlist(list(
  hl_logit$table,
  summarise_grp(us_np, "situation_clean",  "Situation"),
  summarise_grp(us_np, "lastAction_group", "LastAction"),
  summarise_grp(us_np, "dist_bucket",      "Dist_Bucket")
), use.names = TRUE)
fwrite(calib_09h, "output/tables/09h_myxg_decile_and_action_calib.csv", bom = TRUE)

# ------------------------------------------------------------------------------
# 5. CR1 聚类稳健标准误、GVIF、完全分离、过离散与杠杆 / Cook 距离诊断
# ------------------------------------------------------------------------------
cat("[5/6] 计算 M5 比赛/球员聚类 CR1 标准误、GVIF、分离度与影响点诊断...\n")
p_hat <- m5_full$fitted.values
w_glm <- p_hat * (1 - p_hat)
resid_raw <- y_m5 - p_hat
H_inv <- solve(crossprod(X_m5, X_m5 * w_glm))
naive_se <- sqrt(diag(H_inv))

cr1_match  <- calc_glm_cr1(X_m5, resid_raw, H_inv, us_np$match_id)
cr1_player <- calc_glm_cr1(X_m5, resid_raw, H_inv, us_np$player_id)
gvif_dt    <- calc_weighted_gvif(X_m5, w_glm, term_labels_m5)

coef_vec <- stats::coef(m5_full)
coef_09i <- data.table(
  term        = names(coef_vec),
  estimate    = as.numeric(coef_vec),
  naive_se    = naive_se,
  match_cr1_se = cr1_match,
  player_cr1_se = cr1_player,
  match_se_ratio  = cr1_match / pmax(naive_se, 1e-12),
  player_se_ratio = cr1_player / pmax(naive_se, 1e-12),
  p_naive      = 2 * stats::pnorm(-abs(coef_vec / pmax(naive_se, 1e-12))),
  p_match_cr1  = 2 * stats::pnorm(-abs(coef_vec / pmax(cr1_match, 1e-12))),
  p_player_cr1 = 2 * stats::pnorm(-abs(coef_vec / pmax(cr1_player, 1e-12)))
)
coef_09i <- merge(coef_09i, gvif_dt, by = "term", all.x = TRUE, sort = FALSE)
fwrite(coef_09i, "output/tables/09i_myxg_cluster_se_and_gvif.csv", bom = TRUE)

non_int <- coef_09i[term != "(Intercept)"]
add_metric("My_xG_M5_Main", "Cluster_SE_Match",  "median_se_ratio", stats::median(non_int$match_se_ratio))
add_metric("My_xG_M5_Main", "Cluster_SE_Match",  "max_se_ratio",    max(non_int$match_se_ratio))
add_metric("My_xG_M5_Main", "Cluster_SE_Player", "median_se_ratio", stats::median(non_int$player_se_ratio))
add_metric("My_xG_M5_Main", "Cluster_SE_Player", "max_se_ratio",    max(non_int$player_se_ratio))
add_metric("My_xG_M5_Main", "Cluster_SE_Counts", "n_sig_naive_005", sum(non_int$p_naive < 0.05))
add_metric("My_xG_M5_Main", "Cluster_SE_Counts", "n_sig_match_005", sum(non_int$p_match_cr1 < 0.05))
add_metric("My_xG_M5_Main", "Cluster_SE_Counts", "n_sig_player_005", sum(non_int$p_player_cr1 < 0.05))

add_metric("My_xG_M5_Main", "Multicollinearity", "max_col_vif",  max(gvif_dt$col_vif))
add_metric("My_xG_M5_Main", "Multicollinearity", "max_gvif_adj", max(gvif_dt$gvif_adj),
           gvif_dt$term_group[which.max(gvif_dt$gvif_adj)])

add_metric("My_xG_M5_Main", "Separation", "max_abs_beta", max(abs(non_int$estimate)))
add_metric("My_xG_M5_Main", "Separation", "max_naive_se", max(non_int$naive_se))
add_metric("My_xG_M5_Main", "Separation", "n_p_lt_1e4",   sum(p_hat < 1e-4))
add_metric("My_xG_M5_Main", "Separation", "n_p_gt_0999",  sum(p_hat > 0.999))

df_res <- nrow(X_m5) - ncol(X_m5)
pearson_phi <- sum(resid_raw^2 / w_glm) / df_res
dev_phi <- stats::deviance(m5_full) / df_res
ply_disp_dt <- us_np[, .(
  n_shots  = .N,
  g_tot    = sum(y_goal),
  xg_tot   = sum(my_xg),
  var_bern = sum(my_xg * (1 - my_xg))
), by = player_id][n_shots >= 50L & var_bern > 0]
ply_phi <- sum((ply_disp_dt$g_tot - ply_disp_dt$xg_tot)^2 / ply_disp_dt$var_bern) / nrow(ply_disp_dt)

add_metric("My_xG_M5_Main", "Dispersion", "shot_pearson_chi2_over_df", pearson_phi)
add_metric("My_xG_M5_Main", "Dispersion", "shot_deviance_over_df",     dev_phi)
add_metric("My_xG_M5_Main", "Dispersion", "player_50shots_chi2_over_n", ply_phi,
           sprintf("n_players=%d", nrow(ply_disp_dt)))

h_ii <- w_glm * rowSums((X_m5 %*% H_inv) * X_m5)
r_p  <- resid_raw / sqrt(w_glm)
cooks_d <- (r_p^2 * h_ii) / (ncol(X_m5) * pmax(1 - h_ii, 1e-12)^2)
p_clip <- pmin(pmax(p_hat, 1e-12), 1 - 1e-12)
r_dev <- sign(resid_raw) * sqrt(2 * pmax(-(y_m5 * log(p_clip) + (1 - y_m5) * log(1 - p_clip)), 0))
hat_thr <- 3 * ncol(X_m5) / nrow(X_m5)

add_metric("My_xG_M5_Main", "Leverage_Influence", "mean_hat",          mean(h_ii))
add_metric("My_xG_M5_Main", "Leverage_Influence", "max_hat",           max(h_ii))
add_metric("My_xG_M5_Main", "Leverage_Influence", "n_hat_gt_3p_over_n", sum(h_ii > hat_thr))
add_metric("My_xG_M5_Main", "Leverage_Influence", "max_cooks_d",       max(cooks_d))
add_metric("My_xG_M5_Main", "Leverage_Influence", "n_cooks_gt_1",      sum(cooks_d > 1))
add_metric("My_xG_M5_Main", "Leverage_Influence", "max_abs_dev_resid", max(abs(r_dev)))

# ------------------------------------------------------------------------------
# 6. 补充实验 A (StatsBomb 15/16) 逻辑回归假设检验与图表输出
# ------------------------------------------------------------------------------
cat("[6/6] 运行 StatsBomb 15/16 补充实验 A 核心诊断并绘制 diag04...\n")
sb <- readRDS("cache/sb1516_shots_enriched.rds")[!is_pen & !is_dfk & !is.na(statsbomb_xg)]
sb[, `:=`(x_m = x * (105 / 120), y_m = y * (68 / 80))]
geom_sb <- calc_shot_geom(sb$x_m, sb$y_m, goal_x = 105, goal_y = 34, post_half_width = 3.66)
sb[, `:=`(
  y_goal        = as.integer(is_goal),
  dist_m_cap    = pmin(pmax(geom_sb$dist, 0.5), 45.0),
  angle_cap     = pmin(pmax(geom_sb$angle, 0.02), 2.80),
  is_head       = (body_part == "Head"),
  is_other_body = (body_part == "Other"),
  sb_sit        = factor(
    ifelse(shot_type_sb == "Corner", "Corner",
           ifelse(play_pattern == "From Counter", "Counter", "Regular")),
    levels = c("Regular", "Counter", "Corner")
  ),
  d_near_imp    = ifelse(is.na(d_nearest_def), median(d_nearest_def, na.rm = TRUE), d_nearest_def),
  gk_dist_imp   = ifelse(is.na(gk_dist_goal),  median(gk_dist_goal, na.rm = TRUE),  gk_dist_goal)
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

diag_sb_mod <- function(fml_sb, mod_lbl) {
  oof_sb <- numeric(nrow(sb))
  for (fid in 1:5) {
    tr <- sb[fold != fid]; te_ix <- which(sb$fold == fid)
    m_f <- stats::glm(fml_sb, data = tr, family = binomial())
    oof_sb[te_ix] <- as.numeric(predict(m_f, newdata = sb[te_ix], type = "response"))
  }
  full_sb <- stats::glm(fml_sb, data = sb, family = binomial())
  X_sb <- stats::model.matrix(full_sb)
  y_sb <- sb$y_goal
  p_sb <- full_sb$fitted.values
  w_sb <- p_sb * (1 - p_sb)
  res_sb <- y_sb - p_sb
  H_inv_sb <- solve(crossprod(X_sb, X_sb * w_sb))
  naive_sb <- sqrt(diag(H_inv_sb))
  cr1_sb   <- calc_glm_cr1(X_sb, res_sb, H_inv_sb, sb$match_id)
  gvif_sb  <- calc_weighted_gvif(X_sb, w_sb, attr(stats::terms(full_sb), "term.labels"))

  h_sb <- w_sb * rowSums((X_sb %*% H_inv_sb) * X_sb)
  rp_sb <- res_sb / sqrt(w_sb)
  cd_sb <- (rp_sb^2 * h_sb) / (ncol(X_sb) * pmax(1 - h_sb, 1e-12)^2)
  pg_sb <- run_pregibon(y_sb, oof_sb)
  hl_sb <- calc_decile_hl(y_sb, oof_sb)

  add_metric(mod_lbl, "SuppA_Pregibon",   "gamma2",              pg_sb$gamma2)
  add_metric(mod_lbl, "SuppA_Pregibon",   "gamma2_p",            pg_sb$gamma2_p)
  add_metric(mod_lbl, "SuppA_Calib",      "ece_10decile",        hl_sb$ece)
  add_metric(mod_lbl, "SuppA_Calib",      "mce_10decile",        hl_sb$mce)
  add_metric(mod_lbl, "SuppA_Cluster_SE", "max_match_se_ratio",  max((cr1_sb / pmax(naive_sb, 1e-12))[-1L]))
  add_metric(mod_lbl, "SuppA_Collinear",  "max_gvif_adj",        max(gvif_sb$gvif_adj))
  add_metric(mod_lbl, "SuppA_Dispersion", "pearson_chi2_over_df", sum(res_sb^2 / w_sb) / (nrow(X_sb) - ncol(X_sb)))
  add_metric(mod_lbl, "SuppA_Influence",  "max_cooks_d",         max(cd_sb))
}

diag_sb_mod(fml_sb_nodef, "SuppA_SB_NoDefCoords")
diag_sb_mod(fml_sb_full,  "SuppA_SB_Full_FreezeFrame")

fwrite(rbindlist(assump_rows), "output/tables/09g_myxg_full_assumptions.csv", bom = TRUE)

bin_m5_p[, band_lbl := ifelse(within_2se, "±2 SE 内", "超出 ±2 SE")]
bin_m5_p[, band_lbl := factor(band_lbl, levels = c("±2 SE 内", "超出 ±2 SE"))]

y_rng_l <- range(c(bin_m5_p$mean_resid, 2 * bin_m5_p$se_bin, -2 * bin_m5_p$se_bin))
ann_lbl_4 <- sprintf(
  "Pregibon: M2 p=%.1e · M5 p=%.3f\nECE = %.4f · MCE = %.4f · GVIF = %.2f",
  pg_m2$gamma2_p, pg_m5$gamma2_p, hl_logit$ece, hl_logit$mce, max(gvif_dt$gvif_adj)
)

p_d4_left <- ggplot(bin_m5_p, aes(x = x_mean, y = mean_resid)) +
  geom_ribbon(aes(ymin = -2 * se_bin, ymax = 2 * se_bin), fill = "#CBD5E1", alpha = 0.55) +
  geom_line(aes(y = 2 * se_bin), linetype = "dashed", color = "#64748B", linewidth = 0.5) +
  geom_line(aes(y = -2 * se_bin), linetype = "dashed", color = "#64748B", linewidth = 0.5) +
  geom_hline(yintercept = 0, color = "#334155", linewidth = 0.55) +
  geom_point(aes(color = band_lbl), size = 2.8) +
  scale_color_manual(name = NULL, values = c("±2 SE 内" = PAL_ON, "超出 ±2 SE" = PAL_STAR)) +
  annotate(
    "label", x = min(bin_m5_p$x_mean), y = y_rng_l[1] - 0.25 * diff(y_rng_l),
    hjust = 0, vjust = 0, family = CN_FONT_FAMILY, size = 3.2, fill = "#FFFFFFF2", color = "#1E293B",
    label = ann_lbl_4
  ) +
  coord_cartesian(ylim = c(y_rng_l[1] - 0.30 * diff(y_rng_l), y_rng_l[2] + 0.12 * diff(y_rng_l))) +
  labs(
    title = "分箱残差 vs 预测 My_xG",
    x = "预测概率 My_xG", y = "实际 − 预测"
  ) +
  theme_book(base_size = 12.5)

dist_cmp <- rbind(
  bin_m2_d[, .(x_mean, mean_resid, model_cn = factor("M2 线性基准", levels = c("M2 线性基准", "M5 样条主模型")))],
  bin_m5_d[, .(x_mean, mean_resid, model_cn = factor("M5 样条主模型", levels = c("M2 线性基准", "M5 样条主模型")))]
)

p_d4_right <- ggplot() +
  geom_ribbon(data = bin_m5_d, aes(x = x_mean, ymin = -2 * se_bin, ymax = 2 * se_bin),
              fill = "#CBD5E1", alpha = 0.55) +
  geom_hline(yintercept = 0, color = "#334155", linewidth = 0.55) +
  geom_line(data = dist_cmp, aes(x = x_mean, y = mean_resid, color = model_cn, linetype = model_cn),
            linewidth = 1.05) +
  geom_point(data = dist_cmp, aes(x = x_mean, y = mean_resid, color = model_cn),
             size = 2.3, alpha = 0.9) +
  scale_color_manual(name = NULL, values = c("M2 线性基准" = PAL_STAR, "M5 样条主模型" = PAL_ON)) +
  scale_linetype_manual(name = NULL, values = c("M2 线性基准" = "dashed", "M5 样条主模型" = "solid")) +
  labs(
    title = "按射门距离（≤ 35m）残差对照",
    x = "射门距离（米）", y = "实际 − 预测"
  ) +
  theme_book(base_size = 12.5)

save_cn_png_pair(
  p_d4_left, p_d4_right, file.path(diag_dir, "diag04_myxg_binned_residuals_and_link.png"),
  width = 15.6, height = 7.0, widths = c(1.02, 1.02),
  main_title = "My_xG 分箱残差与非线性检验",
  main_subtitle = sprintf("40 等频箱 · ±2 SE 随机带 · %s", PERIOD_MAIN),
  main_caption = "数据来源：understat.com"
)

# ------------------------------------------------------------------------------
# 7. 自建 My_xG 经典四联诊断图 (diag06: Dunn-Smyth Q-Q, 残差 vs 拟合, 杠杆, GVIF)
# ------------------------------------------------------------------------------
cat("    正在绘制 My_xG 经典四联诊断图 (diag06_myxg_classic_4panel.png)...\n")
set.seed(2026)
p_oof_c <- pmin(pmax(us_np$my_xg, 1e-12), 1 - 1e-12)
u_lo <- ifelse(y_m5 == 1L, 1 - p_oof_c, 0)
u_hi <- ifelse(y_m5 == 1L, 1, 1 - p_oof_c)
r_ds <- stats::qnorm(pmin(pmax(stats::runif(length(y_m5), u_lo, u_hi), 1e-12), 1 - 1e-12))
ks_ds <- suppressWarnings(stats::ks.test(r_ds, "pnorm"))
ds_skew <- mean(((r_ds - mean(r_ds)) / sd(r_ds))^3)

probs_ds <- stats::ppoints(2000L)
qq_ds_df <- data.table(
  theo = stats::qnorm(probs_ds),
  samp = as.numeric(stats::quantile(r_ds, probs = probs_ds, names = FALSE))
)

p6_1 <- ggplot(qq_ds_df, aes(x = theo, y = samp)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = PAL_STAR, linewidth = 0.7) +
  geom_point(color = PAL_ON, size = 1.2, alpha = 0.75) +
  annotate(
    "label", x = min(qq_ds_df$theo) * 0.96, y = max(qq_ds_df$samp) * 0.96,
    hjust = 0, vjust = 1, family = CN_FONT_FAMILY, size = 3.1, fill = "#FFFFFFEE", color = "#1E293B",
    label = sprintf("均值 %.4f · SD %.4f\n偏度 %.4f · KS D = %.5f",
                    mean(r_ds), sd(r_ds), ds_skew, unname(ks_ds$statistic))
  ) +
  labs(
    title = "1. Dunn-Smyth Normal Q-Q",
    x = "正态理论分位数 N(0,1)", y = "样本随机分位残差"
  ) +
  theme_book(base_size = 12.5)

idx_5k <- sample.int(length(r_ds), min(5000L, length(r_ds)))
ds_samp <- data.table(p = p_oof_c[idx_5k], r = r_ds[idx_5k])

p6_2 <- ggplot(ds_samp, aes(x = p, y = r)) +
  geom_hline(yintercept = 0, color = "#334155", linewidth = 0.55) +
  geom_hline(yintercept = c(-2, 2), linetype = "dashed", color = "#94A3B8", linewidth = 0.5) +
  geom_point(alpha = 0.22, size = 1.1, color = "#475569") +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = PAL_ON, linewidth = 1.05) +
  labs(
    title = "2. 随机分位残差 vs My_xG",
    x = "预测概率 My_xG", y = "Dunn-Smyth 残差"
  ) +
  theme_book(base_size = 12.5)

top5_ix <- order(-cooks_d)[1:5]
idx_lev <- unique(c(idx_5k, top5_ix))
lev_dt <- data.table(
  hat = h_ii[idx_lev],
  rp  = r_p[idx_lev],
  cd  = cooks_d[idx_lev],
  is_top = idx_lev %in% top5_ix
)

p6_3 <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.5) +
  geom_point(data = lev_dt[is_top == FALSE], aes(x = hat, y = rp), alpha = 0.22, size = 1.05, color = "#475569") +
  geom_point(data = lev_dt[is_top == TRUE],  aes(x = hat, y = rp), size = 3.2, color = PAL_STAR) +
  annotate(
    "label", x = max(lev_dt$hat) * 0.98, y = max(lev_dt$rp) * 0.96,
    hjust = 1, vjust = 1, family = CN_FONT_FAMILY, size = 3.1, fill = "#FFFFFFEE", color = "#1E293B",
    label = sprintf("max h_ii = %.5f\nmax Cook D = %.5f", max(h_ii), max(cooks_d))
  ) +
  labs(
    title = "3. 杠杆值 vs 皮尔逊残差",
    x = "杠杆值 h_ii", y = "皮尔逊残差"
  ) +
  theme_book(base_size = 12.5)

gvif_grp <- unique(gvif_dt[, .(term_group, term_df, gvif_adj)])
term_cn_map <- c(
  "ns(dist_m_cap, df = 7, Boundary.knots = c(0.5, 45))" = "距离样条 ns(df=7)",
  "ns(angle_cap, df = 6, Boundary.knots = c(0.02, 2.8))" = "张角样条 ns(df=6)",
  "is_head"          = "头球主效应",
  "is_other_body"    = "其他部位",
  "situation_clean"  = "进攻场景",
  "int_head_dist"    = "头球 × 对数距离",
  "int_head_angle"   = "头球 × 射门张角",
  "lastAction_group" = "前置动作"
)
gvif_grp[, grp_cn := ifelse(term_group %in% names(term_cn_map), unname(term_cn_map[term_group]), term_group)]
gvif_grp <- gvif_grp[order(gvif_adj)]
gvif_grp[, grp_cn := factor(grp_cn, levels = grp_cn)]

p6_4 <- ggplot(gvif_grp, aes(x = gvif_adj, y = grp_cn)) +
  geom_vline(xintercept = 5.0, linetype = "dashed", color = PAL_STAR, linewidth = 0.65) +
  geom_col(fill = PAL_OFF, width = 0.62, alpha = 0.92) +
  geom_text(aes(label = sprintf("%.2f", gvif_adj)),
            hjust = -0.15, size = 3.4, fontface = "bold", family = CN_FONT_FAMILY, color = "#1E293B") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.22))) +
  annotate(
    "label", x = max(gvif_grp$gvif_adj) * 1.18, y = 1.4, hjust = 1, vjust = 0,
    family = CN_FONT_FAMILY, size = 3.1, fill = "#FFFFFFEE", color = "#1E293B",
    label = sprintf("聚类 SE 最大膨胀\n比赛 %.2f× · 球员 %.2f×",
                    max(non_int$match_se_ratio), max(non_int$player_se_ratio))
  ) +
  labs(
    title = "4. 广义方差膨胀因子 GVIF",
    x = "GVIF^(1/(2·Df))（虚线 = 5.0）", y = NULL
  ) +
  theme_book(base_size = 12.5) +
  theme(panel.grid.major.y = element_blank())

save_cn_png_2x2(
  p6_1, p6_2, p6_3, p6_4,
  path = file.path(diag_dir, "diag06_myxg_classic_4panel.png"),
  width = 16.0, height = 11.2,
  main_title = "My_xG（M5）逻辑回归四联诊断",
  main_subtitle = sprintf("N = %s 射门 · %s", format(length(y_m5), big.mark = ","), PERIOD_MAIN),
  main_caption = "数据来源：understat.com"
)

cat("=== [Step 9b] 完成！已输出 09g–09i 表与 diag04 / diag06 图 ===\n")
