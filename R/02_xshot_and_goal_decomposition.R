# ==============================================================================
# R/02_xshot_and_goal_decomposition.R
# 第 2 步：11 季完全统一主面板（2014/15–2024/25，100% 自建 My_xG + 基础上游 WLS）
#         与留一俱乐部交叉验证三分解 + 队友超额射门防“资源倾斜”对比
#
# 口径彻底统一：
#   - 射门数、进球数、无球/有球划分与 My_xG 全部来自 Understat 2014–2024 完整 11 季；
#   - 仅从 FBref 11 季基础表引入“出场分钟、位置、年龄、造点、球队控球率”；
#   - 对手联赛防线强度 opp_league_My_npxGA_90 直接用自建 My_xG 汇总计算（留出本队），
#     全流程完全不引入任何黑盒商业 xG！
#
# 输出表格：
#   output/tables/02_main11yr_player_decomposition.csv
#   output/tables/02a_main11yr_wls_summary.csv
# 输出缓存：
#   cache/unified_11yr_decomp_panel.rds
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
})

source("R/helpers.R")
ensure_project_dirs()

# ---------------- 用户可调参数 ----------------
MIN_MINUTES <- 900    # 单赛季最低出场分钟门槛（10 场完整时间）
PK_XG_VALUE <- 0.76   # 造点球 (PKwon) 的期望进球折算系数（用于敏感性附列）

# 清理旧版命名输出表
for (old_f in c("output/tables/02_macro_player_decomposition.csv",
                "output/tables/02a_macro_model_summary.csv")) {
  if (file.exists(old_f)) unlink(old_f)
}

cat(sprintf("=== [Step 2] 开始 11 季完全统一主模型 WLS 建模与三分解 (MIN_MINUTES = %d) ===\n", MIN_MINUTES))

us_np   <- readRDS("cache/understat_shots_with_myxg.rds")
panel11 <- readRDS("cache/unified_11yr_panel.rds")
us_map  <- readRDS("cache/us_fbref_player_map.rds")

# ------------------------------------------------------------------------------
# 1. 基于自建 My_xG 直接构造严格外生的对手防线尺度 opp_league_My_npxGA_90
# ------------------------------------------------------------------------------
opp_allowed <- us_np[, .(
  team_My_npxGA = sum(my_xg)
), by = .(Squad_clean = Opp_Squad_clean, Season_End_Year, Comp)]

team_11 <- unique(panel11[, .(Season_End_Year, Squad_clean, Comp, team_Mins_90, team_Poss, team_FW_Mins_Share)])
team_11 <- merge(team_11, opp_allowed, by = c("Squad_clean", "Season_End_Year", "Comp"), all.x = TRUE)
team_11[is.na(team_My_npxGA), team_My_npxGA := 0]
team_11[, team_My_npxGA_90 := team_My_npxGA / pmax(team_Mins_90, 1)]
# 留出本队的同联赛同赛季其余各队场均失自建 My_xG（严格外生）
team_11[, opp_league_My_npxGA_90 := (sum(team_My_npxGA_90) - team_My_npxGA_90) / pmax(.N - 1, 1),
        by = .(Comp, Season_End_Year)]

stopifnot(sum(is.na(team_11$opp_league_My_npxGA_90)) == 0L)

panel11 <- merge(
  panel11,
  team_11[, .(Season_End_Year, Squad_clean, Comp, opp_league_My_npxGA_90)],
  by = c("Season_End_Year", "Squad_clean", "Comp"),
  all.x = TRUE
)
stopifnot(sum(is.na(panel11$opp_league_My_npxGA_90)) == 0L)

# ------------------------------------------------------------------------------
# 2. 按唯一对齐键汇总 11 季非点球非任意球射门与自建 My_xG（分无球/有球）
# ------------------------------------------------------------------------------
us_mapped <- merge(
  us_np,
  unique(us_map, by = c("player_id", "Squad_clean", "Season_End_Year", "Comp")),
  by = c("player_id", "Squad_clean", "Season_End_Year", "Comp"),
  all.x = FALSE
)

agg_us <- us_mapped[, .(
  S_off    = sum(shot_mode_us == "offball"),
  xG_off   = sum(my_xg[shot_mode_us == "offball"]),
  G_off    = sum(y_goal[shot_mode_us == "offball"]),
  S_on     = sum(shot_mode_us == "onball"),
  xG_on    = sum(my_xg[shot_mode_us == "onball"]),
  G_on     = sum(y_goal[shot_mode_us == "onball"])
), by = .(player_fbid, Season_End_Year, Squad_clean, Comp)]

dt <- merge(
  panel11[!is.na(Min_Playing) & Min_Playing >= MIN_MINUTES & pos_group %in% c("FW", "FW_MF", "MF")],
  agg_us,
  by = c("player_fbid", "Season_End_Year", "Squad_clean", "Comp"),
  all.x = TRUE
)

zero_cols <- c("S_off", "xG_off", "G_off", "S_on", "xG_on", "G_on")
for (col in zero_cols) dt[is.na(get(col)), (col) := 0]

dt[, `:=`(
  S_total   = S_off + S_on,
  xG_total  = xG_off + xG_on,
  G_np_shot = G_off + G_on,
  Mins_90   = pmax(Min_Playing / 90, 0.1),
  PKwon     = ifelse(is.na(PKwon), 0, as.numeric(PKwon))
)]

dt[, `:=`(
  S_off_90_obs  = S_off / Mins_90,
  S_on_90_obs   = S_on / Mins_90,
  xG_off_90_obs = xG_off / Mins_90,
  xG_on_90_obs  = xG_on / Mins_90,
  squad_season  = paste(Squad_clean, Season_End_Year, Comp, sep = "_")
)]

# ------------------------------------------------------------------------------
# 3. 留一俱乐部交叉验证 WLS（weights = Mins_90）拟合 11 季上游基准
#    自变量严格上游且 11 季全覆盖：位置、联赛、赛季、控球率(含二次项)、队内前锋比重、外生对手失My_xG
# ------------------------------------------------------------------------------
rhs_str <- "pos_group + Comp + factor(Season_End_Year) + team_Poss + I(team_Poss^2) + team_FW_Mins_Share + opp_league_My_npxGA_90"

fit_oof_wls <- function(df, target_col, floor_rate) {
  clubs <- unique(df$Squad_clean)
  pred  <- numeric(nrow(df))
  fml   <- as.formula(paste(target_col, "~", rhs_str))

  for (clb in clubs) {
    tr_idx <- which(df$Squad_clean != clb)
    te_idx <- which(df$Squad_clean == clb)
    mod <- lm(fml, data = df[tr_idx], weights = df$Mins_90[tr_idx])
    pred[te_idx] <- pmax(as.numeric(predict(mod, newdata = df[te_idx])), floor_rate)
  }
  full_mod <- lm(fml, data = df, weights = df$Mins_90)
  list(pred_oof = pred, full_mod = full_mod)
}

cat("    正在用留一俱乐部交叉验证拟合 11 季上游供给 WLS 基准...\n")
res_s_off  <- fit_oof_wls(dt, "S_off_90_obs",  floor_rate = 0.03)
res_s_on   <- fit_oof_wls(dt, "S_on_90_obs",   floor_rate = 0.02)
res_xg_off <- fit_oof_wls(dt, "xG_off_90_obs", floor_rate = 0.002)
res_xg_on  <- fit_oof_wls(dt, "xG_on_90_obs",  floor_rate = 0.001)

extract_wls_summary <- function(mod, label) {
  sm <- summary(mod)
  cf <- as.data.table(sm$coefficients, keep.rownames = "term")
  setnames(cf, c("term", "estimate", "std_error", "t_value", "p_value"))
  cf[, `:=`(model = label, n_obs = nrow(mod$model), r_squared = sm$r.squared, adj_r_squared = sm$adj.r.squared)]
  cf
}
coef_summary <- rbindlist(list(
  extract_wls_summary(res_s_off$full_mod,  "xShots_off_90 (无球射门/90)"),
  extract_wls_summary(res_s_on$full_mod,   "xShots_on_90 (有球射门/90)"),
  extract_wls_summary(res_xg_off$full_mod, "xxG_off_90 (无球基准预期/90)"),
  extract_wls_summary(res_xg_on$full_mod,  "xxG_on_90 (有球基准预期/90)")
))
fwrite(coef_summary, "output/tables/02a_main11yr_wls_summary.csv", bom = TRUE)

# ------------------------------------------------------------------------------
# 4. 精确恒等式三分解（数量超额 + 位置质量超额 = My_xG - xxG，再加效率端 G - My_xG）
# ------------------------------------------------------------------------------
dt[, `:=`(
  xShots_off = res_s_off$pred_oof  * Mins_90,
  xShots_on  = res_s_on$pred_oof   * Mins_90,
  xxG_off    = res_xg_off$pred_oof * Mins_90,
  xxG_on     = res_xg_on$pred_oof  * Mins_90
)]
dt[, `:=`(
  xShots_total = xShots_off + xShots_on,
  xxG_total    = xxG_off + xxG_on,
  q0_off       = xxG_off / xShots_off,
  q0_on        = xxG_on  / xShots_on,
  q_off        = ifelse(S_off > 0, xG_off / S_off, xxG_off / xShots_off),
  q_on         = ifelse(S_on  > 0, xG_on  / S_on,  xxG_on  / xShots_on)
)]

dt[, `:=`(
  off_qty      = (S_off - xShots_off) * q0_off,
  off_qual     = S_off * (q_off - q0_off),
  off_total    = xG_off - xxG_off,
  on_qty       = (S_on - xShots_on) * q0_on,
  on_qual      = S_on * (q_on - q0_on),
  on_total     = xG_on - xxG_on,
  eff_total    = G_np_shot - xG_total,
  S_excess     = S_total - (xShots_off + xShots_on),
  S_off_excess = S_off - xShots_off,
  S_on_excess  = S_on  - xShots_on
)]
dt[, `:=`(
  qty_total         = off_qty + on_qty,
  qual_total        = off_qual + on_qual,
  vol_total         = off_total + on_total,
  net_goal_contrib  = G_np_shot - xxG_total,
  off_total_with_pk = off_total + PKwon * PK_XG_VALUE
)]

stopifnot(
  max(abs((dt$off_qty + dt$off_qual) - dt$off_total)) < 1e-8,
  max(abs((dt$on_qty  + dt$on_qual)  - dt$on_total))  < 1e-8,
  max(abs((dt$qty_total + dt$qual_total) - dt$vol_total)) < 1e-8,
  max(abs((dt$off_total + dt$on_total + dt$eff_total) - dt$net_goal_contrib)) < 1e-8
)

per90_cols <- c(
  "S_off", "xShots_off", "S_on", "xShots_on", "S_total", "xShots_total",
  "S_excess", "S_off_excess", "S_on_excess",
  "xG_off", "xxG_off", "xG_on", "xxG_on",
  "off_qty", "off_qual", "off_total", "on_qty", "on_qual", "on_total",
  "qty_total", "qual_total", "vol_total", "eff_total",
  "net_goal_contrib", "G_np_shot"
)
for (col in per90_cols) {
  dt[, (paste0(col, "_90")) := get(col) / Mins_90]
}

# ------------------------------------------------------------------------------
# 5. 防“资源倾斜”检验：计算同队同季其余攻击手 (S - xShots)/90
# ------------------------------------------------------------------------------
dt[, `:=`(
  sq_all_S_ex = sum(S_excess),
  sq_all_m90  = sum(Mins_90),
  sq_att_S_ex = sum(S_excess[pos_group %in% c("FW", "FW_MF")]),
  sq_att_m90  = sum(Mins_90[pos_group %in% c("FW", "FW_MF")])
), by = .(Squad_clean, Season_End_Year, Comp)]

dt[, is_att := pos_group %in% c("FW", "FW_MF")]
dt[, `:=`(
  other_att_S_ex_sum = sq_att_S_ex - ifelse(is_att, S_excess, 0),
  other_att_m90_sum  = sq_att_m90  - ifelse(is_att, Mins_90,  0),
  other_all_S_ex_sum = sq_all_S_ex - S_excess,
  other_all_m90_sum  = sq_all_m90  - Mins_90
)]
dt[, `:=`(
  teammates_att_S_excess_90     = ifelse(other_att_m90_sum >= 5, other_att_S_ex_sum / other_att_m90_sum, NA_real_),
  teammates_all_S_excess_90     = ifelse(other_all_m90_sum >= 5, other_all_S_ex_sum / other_all_m90_sum, NA_real_),
  teammates_att_S_excess_team90 = other_att_S_ex_sum / pmax(team_Mins_90, 1)
)]

drop_tmp <- c("sq_all_S_ex", "sq_all_m90", "sq_att_S_ex", "sq_att_m90",
              "is_att", "other_att_S_ex_sum", "other_att_m90_sum",
              "other_all_S_ex_sum", "other_all_m90_sum")
dt[, (drop_tmp) := NULL]

export_cols <- c(
  "player_fbid", "Player", "Squad_clean", "Comp", "Season_End_Year", "pos_group", "age_num", "Mins_90",
  "team_Poss", "team_FW_Mins_Share", "opp_league_My_npxGA_90",
  "S_total", "xShots_total", "S_excess", "S_off", "xShots_off", "S_on", "xShots_on",
  "xG_off", "xxG_off", "xG_on", "xxG_on", "G_np_shot", "PKwon",
  "off_qty_90", "off_qual_90", "off_total_90", "on_qty_90", "on_qual_90", "on_total_90",
  "qty_total_90", "qual_total_90", "vol_total_90", "eff_total_90",
  "net_goal_contrib_90", "S_excess_90", "teammates_att_S_excess_90", "teammates_all_S_excess_90"
)
fwrite(dt[, ..export_cols][order(-net_goal_contrib_90)], "output/tables/02_main11yr_player_decomposition.csv", bom = TRUE)
saveRDS(dt, "cache/unified_11yr_decomp_panel.rds")

cat(sprintf("=== [Step 2] 完成！11 季统一面板样本=%d 行 (%d–%d)，恒等式误差 < 1e-8 ===\n",
            nrow(dt), min(dt$Season_End_Year), max(dt$Season_End_Year)))
