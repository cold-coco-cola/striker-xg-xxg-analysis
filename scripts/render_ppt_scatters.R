# Render the five slide-only exhibits. Run from the project root with an
# existing scratch directory as the sole argument.
suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(ggrepel)
})

source("R/helpers.R", encoding = "UTF-8")

args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L, dir.exists(args[1]))
out_dir <- args[1]
special_stars <- c("Lionel Messi", "Cristiano Ronaldo")
omitted_players <- c("Victor Osimhen", "Timo Werner")

highlighted <- function(plot, players, x, y, name, exclude, mode = "both_pos", padding = 0.50) {
  players <- players[!get(name) %in% omitted_players]
  tagged <- tag_focus_and_extremes(
    players, x, y, DEFAULT_STARS_FBREF_8, name_col = name,
    mode = mode, exclude_ext_vec = exclude, special_vec = special_stars
  )
  stopifnot(
    setequal(tagged[point_tier == "特别关注（梅/罗）", get(name)], special_stars),
    identical(tagged[get(name) == "Robert Lewandowski", as.character(point_tier)], "指定球星"),
    identical(tagged[get(name) == "Darwin Núñez", as.character(point_tier)], "代表极值")
  )
  add_highlight_layers(plot, tagged, x, y, nudge_box = padding)
}

compact_theme <- function() {
  theme_book() +
    theme(
      plot.title = element_blank(),
      plot.subtitle = element_blank(),
      plot.caption = element_blank(),
      plot.margin = margin(4, 10, 2, 5)
    )
}

emit <- function(plot, name, width, height) {
  save_cn_png(plot, file.path(out_dir, paste0(name, ".png")), width, height, dpi = 240)
  cat(sprintf("Rendered %s.png\n", name))
}

# The comparison table already contains the player totals and the canonical
# Understat names, including the distinction between the two Luis Suárezes.
comparison <- fread("output/tables/01h_myxg_vs_commercial_players.csv", encoding = "UTF-8")
# The legacy export contains some Windows-1252 player names alongside UTF-8.
comparison[!validUTF8(display_name), display_name := iconv(display_name, from = "CP1252", to = "UTF-8")]
reference_shots <- readRDS("cache/understat_shots_with_myxg.rds")
reference_shots <- reference_shots[!is.na(my_xg) & !is.na(xG)]
reference_ligue1 <- ligue1_majority_ids(reference_shots, "player_id", "league_clean")
agreement <- sprintf(
  "逐脚相关 r = %.4f（MAE = %.4f）\n球员累计 r = %.4f（MAE = %.2f 球）",
  cor(reference_shots$my_xg, reference_shots$xG),
  mean(abs(reference_shots$my_xg - reference_shots$xG)),
  cor(comparison$my_xg, comparison$commercial_xg),
  mean(abs(comparison$my_xg - comparison$commercial_xg))
)
xg_comparison <- highlighted(
  ggplot() + geom_abline(slope = 1, intercept = 0, linetype = "dashed",
                        color = "#475569", linewidth = 0.7),
  comparison, "commercial_xg", "my_xg", "display_name",
  comparison[player_id %in% reference_ligue1, display_name]
) +
  annotate(
    "label", x = 5, y = max(comparison$my_xg, comparison$commercial_xg) * 0.99,
    hjust = 0, vjust = 1, family = CN_FONT_FAMILY, size = 3.9,
    fill = "#FFFFFFF2", color = "#1E293B", label.padding = grid::unit(0.42, "lines"),
    label = agreement
  ) +
  labs(x = "Understat 原生累计 xG", y = "参考自建 My_xG（10 折样本外）") +
  compact_theme()
emit(xg_comparison, "fig03c", 12.06, 4.50)

shots <- readRDS("cache/understat_shots_clean.rds")
shots <- shots[season %in% 2014:2023 & !is_pen & !is_dfk & !is_own_goal]
career_shots <- shots[, .(
  shots = .N, goals = sum(is_goal), npxg = sum(xG),
  var_bern = sum(xG * (1 - xG)),
  display_name = names(sort(table(player), decreasing = TRUE))[1L]
), by = player_id][shots >= 150L & var_bern > 0]
career_shots[comparison, on = "player_id", display_name := i.display_name]
career_shots[, g_minus_npxg := goals - npxg]
shot_ligue1 <- ligue1_majority_ids(shots, "player_id", "league_clean")
x_grid <- seq(max(5, min(career_shots$npxg)), max(career_shots$npxg) * 1.03, length.out = 250)
limit95 <- 1.96 * sqrt(x_grid * (1 - mean(shots$xG, na.rm = TRUE)))
band <- data.table(npxg = x_grid, lower = -limit95, upper = limit95)
funnel <- ggplot() +
  geom_ribbon(data = band, aes(x = npxg, ymin = lower, ymax = upper), fill = "#E2E8F0", alpha = 0.55) +
  geom_line(data = band, aes(x = npxg, y = upper), linetype = "dashed", color = "#64748B", linewidth = 0.6) +
  geom_line(data = band, aes(x = npxg, y = lower), linetype = "dashed", color = "#64748B", linewidth = 0.6) +
  geom_hline(yintercept = 0, color = "#334155", linewidth = 0.5)
funnel <- highlighted(
  funnel, career_shots, "npxg", "g_minus_npxg", "display_name",
  career_shots[player_id %in% shot_ligue1, display_name], mode = "y_pos", padding = 0.52
) +
  labs(x = "10 季累计非点球 xG", y = "累计超额终结  (G − xG)") +
  compact_theme()
emit(funnel, "fig01", 7.16, 5.70)

panel <- readRDS("cache/unified_10yr_decomp_panel.rds")
career <- panel[, .(
  minutes90 = sum(Mins_90),
  vol_total_90 = sum(vol_total) / sum(Mins_90),
  eff_total_90 = sum(eff_total) / sum(Mins_90),
  off_total_90 = sum(off_total) / sum(Mins_90),
  on_total_90 = sum(on_total) / sum(Mins_90),
  S_excess_90 = sum(S_excess) / sum(Mins_90),
  Teammates_Att_S_Excess_90 = weighted.mean(teammates_att_S_excess_90, pmax(Mins_90, 0), na.rm = TRUE)
), by = .(player_fbid, Player)][minutes90 >= 30]
league_ids <- union(
  ligue1_majority_ids(panel, "player_fbid", "Comp", "Mins_90"),
  ligue1_majority_ids(panel, "player_fbid", "Comp", "S_total")
)
league_names <- career[player_fbid %in% league_ids, Player]

main_scatter <- function(plot, data, x, y, title, x_label, y_label, file) {
  plot <- highlighted(plot, data, x, y, "Player", league_names) +
    labs(title = title, subtitle = PERIOD_MAIN, caption = SOURCE_MAIN, x = x_label, y = y_label) +
    theme_book()
  emit(plot, file, 12, 6.75)
}

zero_axes <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45)
main_scatter(
  zero_axes +
    geom_abline(intercept = c(0, 0.2, 0.4), slope = -1, linetype = "dotted", color = "#94A3B8", linewidth = 0.5),
  career, "vol_total_90", "eff_total_90", "产量 vs 效率",
  "机会产量  (xG − xxG) / 90", "射门把握  (G − xG) / 90", "fig04"
)
main_scatter(
  zero_axes +
    geom_abline(intercept = 0, slope = 1, linetype = "dotted", color = "#94A3B8", linewidth = 0.45),
  career, "off_total_90", "on_total_90", "无球 vs 有球",
  "无球创造  (xG_off − xxG_off) / 90", "有球自创  (xG_on − xxG_on) / 90", "fig05"
)
teammates <- career[is.finite(Teammates_Att_S_Excess_90) & !Player %in% omitted_players]
main_scatter(
  zero_axes +
    geom_smooth(data = teammates, aes(x = S_excess_90, y = Teammates_Att_S_Excess_90),
                method = "lm", formula = y ~ x, se = TRUE, color = "#334155", fill = "#CBD5E1",
                linewidth = 0.75, alpha = 0.35),
  teammates, "S_excess_90", "Teammates_Att_S_Excess_90", "个人 vs 锋线队友",
  "个人超额射门 / 90", "其余锋线队友人均超额射门 / 90", "fig07"
)
