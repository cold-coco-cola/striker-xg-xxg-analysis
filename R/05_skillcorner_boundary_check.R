# ==============================================================================
# R/05_skillcorner_boundary_check.R
# 第 5 步：总结双拼图（宏微观精确方差贡献对照 + SkillCorner 10Hz 追踪无球边界）
#
# 输出表格：output/tables/05_skillcorner_offball_boundary.csv
# 输出图表：output/figures/fig13_variance_and_skillcorner_pair.png (220 dpi)
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
})

source("R/helpers.R")
ensure_project_dirs()

cat("=== [Step 5] 开始统计 SkillCorner 无球跑动观测边界并绘制总结双拼图 ===\n")

dyn_files <- sort(list.files("data/skillcorner/matches", pattern = "_dynamic_events\\.csv$",
                             recursive = TRUE, full.names = TRUE))
keep_cols <- c("match_id", "event_type", "event_subtype", "targeted", "received",
               "lead_to_shot", "lead_to_goal", "separation_gain")

sc_obr <- rbindlist(lapply(dyn_files, function(f) {
  dt <- fread(f, select = keep_cols, encoding = "UTF-8")
  dt[event_type == "off_ball_run"]
}))

to_bool <- function(x) tolower(as.character(x)) %in% c("true", "1", "t", "yes")
sc_obr[, `:=`(
  targeted_b     = to_bool(targeted),
  received_b     = to_bool(received),
  lead_to_shot_b = to_bool(lead_to_shot),
  lead_to_goal_b = to_bool(lead_to_goal),
  sep_gain       = suppressWarnings(as.numeric(separation_gain))
)]

sc_obr[, outcome_bucket := ifelse(
  lead_to_shot_b, "1. 最终形成射门",
  ifelse(received_b, "2. 接到传球但未射门",
         ifelse(targeted_b, "3. 传了但未接到且未射门", "4. 跑了但队友未传"))
)]

by_sub <- sc_obr[, .(
  n_runs            = .N,
  targeted_rate     = mean(targeted_b),
  received_rate     = mean(received_b),
  lead_to_shot_rate = mean(lead_to_shot_b),
  lead_to_goal_rate = mean(lead_to_goal_b),
  untargeted_rate   = 1 - mean(targeted_b),
  no_shot_rate      = 1 - mean(lead_to_shot_b),
  b1_shot           = mean(outcome_bucket == "1. 最终形成射门"),
  b2_recv_noshot    = mean(outcome_bucket == "2. 接到传球但未射门"),
  b3_targ_norecv    = mean(outcome_bucket == "3. 传了但未接到且未射门"),
  b4_untargeted     = mean(outcome_bucket == "4. 跑了但队友未传"),
  mean_sep_gain_m   = mean(sep_gain, na.rm = TRUE),
  median_sep_gain_m = median(sep_gain, na.rm = TRUE)
), by = event_subtype][order(-n_runs)]

all_row <- sc_obr[, .(
  event_subtype     = "ALL_OFF_BALL_RUNS",
  n_runs            = .N,
  targeted_rate     = mean(targeted_b),
  received_rate     = mean(received_b),
  lead_to_shot_rate = mean(lead_to_shot_b),
  lead_to_goal_rate = mean(lead_to_goal_b),
  untargeted_rate   = 1 - mean(targeted_b),
  no_shot_rate      = 1 - mean(lead_to_shot_b),
  b1_shot           = mean(outcome_bucket == "1. 最终形成射门"),
  b2_recv_noshot    = mean(outcome_bucket == "2. 接到传球但未射门"),
  b3_targ_norecv    = mean(outcome_bucket == "3. 传了但未接到且未射门"),
  b4_untargeted     = mean(outcome_bucket == "4. 跑了但队友未传"),
  mean_sep_gain_m   = mean(sep_gain, na.rm = TRUE),
  median_sep_gain_m = median(sep_gain, na.rm = TRUE)
)]

stopifnot(max(abs((by_sub$b1_shot + by_sub$b2_recv_noshot + by_sub$b3_targ_norecv + by_sub$b4_untargeted) - 1)) < 1e-8)
fwrite(rbind(all_row, by_sub), "output/tables/05_skillcorner_offball_boundary.csv", bom = TRUE)

if (file.exists("output/figures/fig13_variance_and_skillcorner_pair.png")) {
  unlink("output/figures/fig13_variance_and_skillcorner_pair.png")
}

# 绘制图 10 左图：主分析 11 季统一 My_xG vs 补充 B 微观回合级精确协方差方差贡献对照
val_df <- fread("output/tables/04_validation_summary.csv")
vc <- val_df[grepl("^4A_精确方差贡献", section)]
vc[, layer := ifelse(grepl("主分析|宏观", section), "主分析：11 季统一 My_xG (2015–2025)", "补充 B：StatsBomb 15/16 微观回合")]
vc[, comp := ifelse(grepl("^I\\.", item), "I. 无球产量超额",
                    ifelse(grepl("^II\\.", item), "II. 有球自创超额", "III. 射门把握效率"))]
vc[, comp := factor(comp, levels = c("I. 无球产量超额", "II. 有球自创超额", "III. 射门把握效率"))]

p13_left <- ggplot(vc, aes(x = comp, y = stat_a, fill = layer)) +
  geom_col(position = position_dodge(width = 0.65), width = 0.56, alpha = 0.92) +
  geom_text(
    aes(label = sprintf("%.1f%%", stat_a * 100)),
    position = position_dodge(width = 0.65), vjust = -0.35, size = 3.4,
    fontface = "bold", family = CN_FONT_FAMILY
  ) +
  scale_fill_manual(values = c(
    "主分析：11 季统一 My_xG (2015–2025)" = "#2B6CB0",
    "补充 B：StatsBomb 15/16 微观回合"    = "#1B9E77"
  )) +
  scale_y_continuous(labels = function(x) sprintf("%.0f%%", x * 100), limits = c(0, max(vc$stat_a) * 1.18)) +
  labs(
    title = "到底谁拉开了前锋间的真实进球差距？（方差贡献总和 = 100%）",
    x = NULL, y = "占总超额进球方差 Cov(Xk, Y)/Var(Y)", fill = NULL
  ) +
  theme_book() +
  theme(legend.position = "bottom", panel.grid.major.x = element_blank())

# 绘制图 13 右图：SkillCorner 无球跑动四分类互斥结局边界
plot_df <- rbind(
  by_sub[, .(subtype = event_subtype, stage = "1. 形成射门",   rate = b1_shot)],
  by_sub[, .(subtype = event_subtype, stage = "2. 接球未射",   rate = b2_recv_noshot)],
  by_sub[, .(subtype = event_subtype, stage = "3. 传出未接",   rate = b3_targ_norecv)],
  by_sub[, .(subtype = event_subtype, stage = "4. 未获传球",   rate = b4_untargeted)]
)
sub_cn <- c(
  "run_ahead_of_the_ball" = "球前向前冲刺 (ahead)",
  "support"               = "接应支援跑 (support)",
  "coming_short"          = "回撤迎球跑 (short)",
  "dropping_off"          = "退防/回拉接应 (drop)",
  "cross_receiver"        = "禁区抢传中 (cross)",
  "behind"                = "反越位插身后 (behind)",
  "pulling_wide"          = "拉边扯动 (wide)",
  "overlap"               = "外线套上 (overlap)",
  "pulling_half_space"    = "拉扯半空间 (half-space)",
  "underlap"              = "肋部内插套上 (underlap)"
)
plot_df[, subtype_cn := ifelse(subtype %in% names(sub_cn), sub_cn[subtype], subtype)]
ord_levels <- plot_df[stage == "1. 形成射门"][order(rate)]$subtype_cn
plot_df[, subtype_cn := factor(subtype_cn, levels = ord_levels)]
plot_df[, stage := factor(stage, levels = c(
  "4. 未获传球", "3. 传出未接", "2. 接球未射", "1. 形成射门"
))]

p13_right <- ggplot(plot_df, aes(x = subtype_cn, y = rate, fill = stage)) +
  geom_col(width = 0.70) +
  coord_flip() +
  scale_fill_manual(values = c(
    "1. 形成射门" = PAL_STAR,
    "2. 接球未射" = PAL_EFF,
    "3. 传出未接" = "#5C9EAD",
    "4. 未获传球" = "#CBD5E1"
  )) +
  scale_y_continuous(labels = function(x) sprintf("%.0f%%", x * 100)) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(
    title = sprintf("事件数据的天然盲区：10Hz 追踪下的 %d 次无球跑动结局", nrow(sc_obr)),
    x = NULL, y = "占该类无球跑动总次数的比例", fill = "跑动去向"
  ) +
  theme_book() +
  theme(legend.position = "bottom", panel.grid.major.y = element_blank())

save_cn_png_pair(
  p13_left, p13_right, "output/figures/fig10_variance_and_skillcorner_pair.png",
  width = 15.0, height = 6.6, widths = c(0.95, 1.15),
  main_title = "框架收束检验与追踪边界：主分析 vs 微观补充方差解释力对照 & 光学追踪盲区",
  main_subtitle = "左：精确协方差分解 (和=100%)；右：补充 C（SkillCorner 20 场 10Hz 追踪）定量界定纯事件数据的覆盖半径"
)

cat("=== [Step 5] 完成！已输出 fig10 与边界审计表 ===\n")
