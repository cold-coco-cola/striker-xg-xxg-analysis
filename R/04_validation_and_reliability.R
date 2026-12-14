suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
})

source("R/helpers.R", encoding = "UTF-8")
ensure_project_dirs()

MIN_MINUTES_VAL <- 900  # 宏观质检最低出场分钟门槛

macro_dt <- readRDS("cache/unified_10yr_decomp_panel.rds")[Min_Playing >= MIN_MINUTES_VAL]
micro_dt <- readRDS("cache/sb1516_micro_decomp.rds")

calc_var_contrib <- function(df, y_col, comp_cols, comp_labels, scope_label) {
  y  <- df[[y_col]]
  vy <- var(y, na.rm = TRUE)
  shares <- vapply(comp_cols, function(cc) cov(df[[cc]], y, use = "complete.obs") / vy, numeric(1))
  sds    <- vapply(comp_cols, function(cc) sd(df[[cc]], na.rm = TRUE), numeric(1))
  stopifnot(abs(sum(shares) - 1.0) < 1e-8)
  data.table(section = scope_label, item = comp_labels, n = nrow(df), stat_a = unname(shares),
    stat_b = unname(sds), p_value = NA_real_)
}

var_macro <- calc_var_contrib(
  macro_dt, "net_goal_contrib_90",
  c("off_total_90", "on_total_90", "eff_total_90"),
  c("I. 无球产量 (xG_off - xxG_off)/90", "II. 有球产量 (xG_on - xxG_on)/90", "III. 射门效率 (G - xG)/90"),
  "4A_精确方差贡献_主分析10季PPML_Understat_xG")

var_micro <- calc_var_contrib(
  micro_dt, "net_goal_contrib_100",
  c("off_total_100", "on_total_100", "eff_total_100"),
  c("I. 无球产量 (xG_off - xxG_off)/100回合", "II. 有球产量 (xG_on - xxG_on)/100回合", "III. 射门效率 (G - xG)/100回合"),
  "4A_精确方差贡献_补充B_StatsBomb回合")

audit_usage_conc <- function(df, x_col, y_col, scope_label) {
  sub <- df[!is.na(get(x_col)) & !is.na(get(y_col))]
  xv <- sub[[x_col]]
  yv <- sub[[y_col]]
  ct <- cor.test(xv, yv)
  fit <- lm(yv ~ xv)
  pos_x <- sub[xv > 0]
  data.table(section = scope_label, item = c(
      "Pearson r (个人超额射门 vs 队友超额射门)", "OLS 斜率 (个人每 +1 超额射门对应队友变化)", "个人超额>0 样本中：队友同时>=0（协同做大蛋糕占比）",
      "个人超额>0 样本中：队友<0（开火权倾斜信号占比）"),
    n = c(nrow(sub), nrow(sub), nrow(pos_x), nrow(pos_x)), stat_a = c(
      unname(ct$estimate),
      unname(coef(fit)[2]),
      mean(pos_x[[y_col]] >= 0),
      mean(pos_x[[y_col]] < 0)),
    stat_b = c(ct$conf.int[1], summary(fit)$r.squared, NA_real_, NA_real_),
    p_value = c(ct$p.value, summary(fit)$coefficients[2, 4], NA_real_, NA_real_))
}

conc_macro_att <- audit_usage_conc(
  macro_dt, "S_excess_90", "teammates_att_S_excess_90",
  "4B_防资源倾斜_宏观其余攻击手对比")
conc_macro_all <- audit_usage_conc(
  macro_dt, "S_excess_90", "teammates_all_S_excess_90",
  "4B_防资源倾斜_宏观全队其余球员对比")
conc_micro <- audit_usage_conc(
  micro_dt, "S_excess_100", "teammates_onpitch_S_excess_100",
  "4B_防资源倾斜_微观同场在场回合队友对比")

team_ppm <- as.data.table(readRDS("data/fbref_big5_season/big5_team_playing_time.rds"))[
  Team_or_Opponent == "team" & Season_End_Year %in% 2015:2024,
  .(Season_End_Year, Squad_clean = normalize_squad(Squad), team_PPM = PPM_Team.Success)]
macro_dt[team_ppm, on = .(Season_End_Year, Squad_clean), team_PPM := i.team_PPM]

# 按球员和赛季排序，同季保留面板原始行序，用原始行号读取两季指标。
pairs <- macro_dt[, .(row = .I, player_fbid, Season_End_Year, Squad_clean, Mins_90, Min_Playing)]
setorder(pairs, player_fbid, Season_End_Year, row)
pairs[, c("prev", "prev_yr", "prev_squad", "prev_m90", "prev_min") :=
        shift(.SD), by = player_fbid,
      .SDcols = c("row", "Season_End_Year", "Squad_clean", "Mins_90", "Min_Playing")]
pairs <- pairs[Season_End_Year - prev_yr == 1L & Min_Playing >= MIN_MINUTES_VAL & prev_min >= MIN_MINUTES_VAL]
pairs[, w := 2 * Mins_90 * prev_m90 / (Mins_90 + prev_m90)]
transfers <- pairs[Squad_clean != prev_squad]

weighted_pearson <- function(x, y, w) {
  xc <- x - weighted.mean(x, w)
  yc <- y - weighted.mean(y, w)
  sum(w * xc * yc) / sqrt(sum(w * xc^2) * sum(w * yc^2))
}

repeatability_cols <- c(
  "G_np_shot_90", "xG_total_90", "eff_total_90", "off_total_90", "on_total_90",
  "vol_total_90", "net_goal_contrib_90")
pair_scopes <- list(All_Consec = pairs, Club_Transfers = transfers)
repeatability <- rbindlist(lapply(names(pair_scopes), function(scope) {
  p <- pair_scopes[[scope]]
  rbindlist(lapply(repeatability_cols, function(metric) {
    current <- macro_dt[[metric]][p$row]
    previous <- macro_dt[[metric]][p$prev]
    data.table(section = paste0("4C_跨季重复性_", scope), item = metric, n = nrow(p),
      stat_a = weighted_pearson(current, previous, p$w),
      stat_b = cor(current, previous, method = "spearman"), p_value = NA_real_)
  }))
}))

transfer_leakage <- rbindlist(lapply(c("xG_total_90", "vol_total_90", "off_total_90"), function(metric) {
  delta_y <- macro_dt[[metric]][transfers$row] - macro_dt[[metric]][transfers$prev]
  rbindlist(lapply(c("team_PPM", "team_Poss"), function(predictor) {
    delta_x <- macro_dt[[predictor]][transfers$row] - macro_dt[[predictor]][transfers$prev]
    coefs <- summary(lm(delta_y ~ delta_x, weights = transfers$w))$coefficients
    data.table(section = "4C_转会环境泄漏_Club_Transfers", item = paste0(metric, " ~ delta_", predictor),
      n = nrow(transfers), stat_a = coefs[2L, 1L], stat_b = coefs[2L, 2L], p_value = coefs[2L, 4L])
  }))
}))

out_tbl <- rbindlist(list(
  var_macro, var_micro, conc_macro_att, conc_macro_all, conc_micro, repeatability, transfer_leakage))
fwrite(out_tbl, "output/tables/04_validation_summary.csv", bom = TRUE)

vc <- copy(out_tbl[grepl("^4A_精确方差贡献", section)])
vc[, layer := ifelse(grepl("主分析|宏观", section), "比赛级 · 十赛季", "回合级 · 2015/16")]
vc[, comp := ifelse(grepl("^I\\.", item), "无球创造",
                    ifelse(grepl("^II\\.", item), "有球自创", "射门把握效率"))]
vc[, comp := factor(comp, levels = c("无球创造", "有球自创", "射门把握效率"))]

for (lang in c("zh", "en")) {
  tr <- figure_text(lang)
  p_variance <- ggplot(vc, aes(comp, stat_a, fill = layer)) +
    geom_col(position = position_dodge(width = 0.65), width = 0.56, alpha = 0.92) +
    geom_text(aes(label = sprintf("%.1f%%", stat_a * 100)),
      position = position_dodge(width = 0.65), vjust = -0.35, size = 4.6,
      fontface = "bold", family = CN_FONT_FAMILY) +
    scale_x_discrete(labels = tr(waiver(), c("Off-ball creation", "On-ball creation", "Finishing"))) +
    scale_fill_manual(labels = tr(waiver(), c("比赛级 · 十赛季" = "Match level · ten seasons",
      "回合级 · 2015/16" = "Possession level · 2015/16")), values = c(
      "比赛级 · 十赛季" = "#2B6CB0", "回合级 · 2015/16" = "#1B9E77"
    )) +
    scale_y_continuous(labels = function(x) sprintf("%.0f%%", x * 100), limits = c(0, max(vc$stat_a) * 1.18)) +
    labs(title = tr("净进球差距的来源", "What Drives Net Goal Contribution?"),
      subtitle = "Cov(Xk, Y) / Var(Y)",
      caption = paste(tr(SOURCE_MAIN, SOURCE_MAIN_EN), "· statsbomb.com"),
      x = NULL, y = tr("方差贡献占比", "Share of Variance"), fill = NULL) +
    theme_book() +
    theme(legend.position = "bottom", panel.grid.major.x = element_blank())
  save_fig(p_variance, "fig10_variance_decomposition.png", lang)
}
