# Render the 24 main-line English figures from the project root.
# Usage: Rscript scripts/render_en_figures.R
suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(ggrepel)
  library(splines)
})

source("R/helpers.R", encoding = "UTF-8")
SOURCE_MAIN_EN <- "Source: understat.com · fbref.com · 11footy"
out_dir <- file.path("output", "figures", "en")

save_figure <- function(plot, filename, ...) {
  stopifnot(identical(basename(filename), filename))
  save_cn_png(plot, file.path(out_dir, filename), ...)
  message("Rendered ", filename)
}

short_player_name <- function(player) {
  surnames <- c(
    "lionel messi" = "Messi",
    "cristiano ronaldo" = "Ronaldo",
    "robert lewandowski" = "Lewandowski",
    "erling haaland" = "Haaland",
    "luis suárez" = "Suárez",
    "luis suarez" = "Suárez",
    "harry kane" = "Kane",
    "karim benzema" = "Benzema",
    "neymar" = "Neymar",
    "neymar da silva santos junior" = "Neymar",
    "son heung-min" = "Son",
    "heung-min son" = "Son",
    "antoine griezmann" = "Griezmann",
    "mohamed salah" = "Salah",
    "darwin núñez" = "Núñez",
    "darwin nunez" = "Núñez",
    "arjen robben" = "Robben",
    "gareth bale" = "Bale",
    "gareth frank bale" = "Bale",
    "sergio agüero" = "Agüero",
    "sergio aguero" = "Agüero",
    "sergio leonel agüero del castillo" = "Agüero",
    "zlatan ibrahimović" = "Ibrahimović",
    "zlatan ibrahimovic" = "Ibrahimović",
    "pierre-emerick aubameyang" = "Aubameyang",
    "ciro immobile" = "Immobile",
    "romelu lukaku" = "Lukaku",
    "sadio mané" = "Mané",
    "sadio mane" = "Mané",
    "paulo dybala" = "Dybala",
    "jamie vardy" = "Vardy",
    "gonzalo higuaín" = "Higuaín",
    "gonzalo higuain" = "Higuaín"
  )

  # Understat can append a numeric ID to distinguish players with the same name.
  player <- sub("[[:space:]]+\\([0-9]+\\)$", "", trimws(as.character(player)))
  short <- unname(surnames[tolower(player)])
  missing <- is.na(short)
  short[missing] <- sub("^[^[:space:]]+[[:space:]]+([^[:space:]]+)$", "\\1", player[missing])
  short
}

highlight_english <- function(plot, df_labeled, ...) {
  df_labeled <- copy(df_labeled)
  df_labeled[, plot_label := short_player_name(plot_label)]
  plot <- add_highlight_layers(plot, df_labeled, ...)
  legend_text <- c("Background Players", "Notable Extremes", "Focus Stars", "Messi, Ronaldo & Lewandowski")
  for (aesthetic in c("colour", "shape")) {
    scale <- plot$scales$get_scales(aesthetic)
    scale$labels <- setNames(legend_text, names(scale$labels))
  }
  plot
}

# Give the 14-point surnames room between the portraits and the plot panel.
star_rows_english <- local({
  STAR_CN_SHORT_MAP <- setNames(
    sub("^.* ", "", DEFAULT_STARS_FBREF_8), DEFAULT_STARS_FBREF_8
  )
  render_rows <- star_rows
  environment(render_rows) <- environment()

  function(players, ...) {
    rows <- render_rows(players, ...)
    rows[[1L]] <- lapply(rows[[1L]], function(layer) {
      badge <- layer$geom_params$grob
      badge$children[[1L]]$x <- grid::unit(-1.86, "in")
      badge$children[[2L]]$x <- grid::unit(-1.49, "in")
      layer$geom_params$grob <- badge
      layer
    })
    rows[[4L]] <- rows[[4L]] + ggplot2::theme(plot.margin = ggplot2::margin(16, 24, 12, 168))
    rows
  }
})

MIN_SHOTS_DIAG      <- 30L
MIN_CAREER_SHOTS_US <- 150L
MIN_CAREER_SHOTS_FB <- 120L
AUTO_EXTREME_TOP_K  <- 2L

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

us_np <- readRDS("cache/understat_shots_with_myxg.rds")


# Fig. 1. Understat conversion funnel
us_career <- us_np[, .(
  shots    = .N,
  goals    = sum(y_goal),
  npxg     = sum(xG),
  var_bern = sum(xG * (1 - xG)),
  player   = names(sort(table(player), decreasing = TRUE))[1]
), by = player_id][shots >= MIN_CAREER_SHOTS_US & var_bern > 0]
us_career[, g_minus_npxg := goals - npxg]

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
fig1 <- highlight_english(fig1, us_career_tag, x_col = "npxg", y_col = "g_minus_npxg", nudge_box = 0.52) +
  labs(
    title = "Finishing Above Expectation",
    subtitle = sprintf("95%% chance band · %s", PERIOD_MAIN),
    x = "Cumulative Non-Penalty xG",
    y = "Cumulative Finishing Efficiency (G_np − xG)",
    caption = "Source: understat.com"
  ) +
  theme_book()
save_figure(fig1, "fig01_conversion_funnel_understat.png")

# Fig. 2. Post-shot xG
fb <- readRDS("cache/fbref_shots_clean.rds")[Season_End_Year %in% 2018:2024 & !is_pen & !is_dfk & !is.na(xG)]
fb_ps <- fb[, .(
  shots = .N,
  goals = sum(is_goal),
  xg    = sum(xG),
  psxg  = sum(PSxG0)
), by = .(player_fbid, player_clean, Season_End_Year, Comp)][shots >= MIN_SHOTS_DIAG]
fb_ps[, `:=`(psxg_minus_xg = psxg - xg, g_minus_psxg = goals - psxg)]

fb_ps_car <- fb[, .(
  shots  = .N,
  goals  = sum(is_goal),
  xg     = sum(xG),
  psxg   = sum(PSxG0),
  Player = names(sort(table(player_clean), decreasing = TRUE))[1]
), by = player_fbid][shots >= MIN_CAREER_SHOTS_FB]
fb_ps_car[, `:=`(psxg_minus_xg = psxg - xg, g_minus_psxg = goals - psxg)]
fb_ligue1_ids <- ligue1_majority_ids(fb, "player_fbid", "Comp")
fb_ps_tag <- tag_focus_and_extremes(
  fb_ps_car, x_col = "psxg_minus_xg", y_col = "g_minus_psxg",
  focus_vec = DEFAULT_STARS_FBREF_8, name_col = "Player",
  top_k = AUTO_EXTREME_TOP_K, mode = "both_pos",
  exclude_ext_vec = fb_ps_car[player_fbid %in% fb_ligue1_ids, Player]
)

p2_hist_df <- rbind(
  fb_ps[, .(component = "Finishing Execution (PSxG_0 − xG)", value = psxg_minus_xg)],
  fb_ps[, .(component = "Goalkeeper & Luck (G − PSxG_0)", value = g_minus_psxg)]
)
p2_hist_df[, component := factor(component, levels = c(
  "Finishing Execution (PSxG_0 − xG)", "Goalkeeper & Luck (G − PSxG_0)"
))]
p2_left <- ggplot(p2_hist_df, aes(x = value, fill = component)) +
  geom_histogram(bins = 42, alpha = 0.72, position = "identity") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#334155", linewidth = 0.6) +
  scale_fill_manual(values = c("Finishing Execution (PSxG_0 − xG)" = PAL_ON,
                               "Goalkeeper & Luck (G − PSxG_0)" = PAL_EFF)) +
  labs(
    title = "Season-Level Finishing Breakdown",
    subtitle = "G − xG = (PSxG_0 − xG) + (G − PSxG_0) · 2018–2024",
    caption = "Source: fbref.com",
    x = "Season Difference (Goals)", y = "Player-Seasons", fill = NULL
  ) +
  theme_book()

p2_right <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.5) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.5) +
  geom_abline(intercept = 0, slope = -1, linetype = "dotted", color = "#94A3B8", linewidth = 0.55)
p2_right <- highlight_english(p2_right, fb_ps_tag, x_col = "psxg_minus_xg", y_col = "g_minus_psxg", nudge_box = 0.50) +
  labs(
    title = "Finishing Execution vs Goalkeeper & Luck",
    subtitle = "Cumulative Non-Penalty Shots · 2018–2024",
    caption = "Source: fbref.com",
    x = "Finishing Execution (PSxG_0 − xG)", y = "Goalkeeper & Luck (G − PSxG_0)"
  ) +
  theme_book()

save_figure(p2_left,  "fig02a_psxg_season_dist.png")
save_figure(p2_right, "fig02b_psxg_career_scatter.png")

# Fig. 3a–b. My_xG curves and calibration
# The two full-sample fits define the distance curves. The cached My_xG values
# are leave-one-season-out predictions and are used directly for calibration.
linear_mod <- glm(
  y_goal ~ dist_m_cap + angle_cap + is_head + is_other_body + situation_clean,
  data = us_np, family = binomial()
)
main_mod <- glm(
  y_goal ~ ns(dist_m_cap, df = 7, Boundary.knots = c(0.5, 45.0)) +
    ns(angle_cap, df = 6, Boundary.knots = c(0.02, 2.80)) +
    is_head + is_other_body + situation_clean + int_head_dist + int_head_angle + lastAction_group,
  data = us_np, family = binomial()
)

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
    p_linear = as.numeric(predict(linear_mod, newdata = nd, type = "response"))
  )
}
curve_dt <- rbind(
  make_curve_df(FALSE, "OpenPlay", "Pass",  "Footed Shot from a Pass"),
  make_curve_df(TRUE,  "OpenPlay", "Cross", "Header from a Cross")
)
curve_long <- rbind(
  curve_dt[, .(dist_m, curve_type, spec = "M5 (Splines + Interactions)", prob = p_main)],
  curve_dt[, .(dist_m, curve_type, spec = "M2 (Linear Geometry)",   prob = p_linear)]
)

curve_long[, `:=`(
  curve_type = factor(curve_type, levels = c("Footed Shot from a Pass", "Header from a Cross")),
  spec = factor(spec, levels = c("M2 (Linear Geometry)", "M5 (Splines + Interactions)"))
)]
p3_left <- ggplot(curve_long, aes(x = dist_m, y = prob, color = curve_type, linetype = spec)) +
  geom_line(linewidth = 1.2) +
  scale_color_manual(values = c("Footed Shot from a Pass" = PAL_ON, "Header from a Cross" = PAL_STAR)) +
  scale_linetype_manual(values = c("M5 (Splines + Interactions)" = "solid", "M2 (Linear Geometry)" = "dashed")) +
  scale_y_continuous(labels = function(x) sprintf("%.0f%%", x * 100)) +
  coord_cartesian(ylim = c(0, 0.85)) +
  guides(color = guide_legend(nrow = 1), linetype = guide_legend(nrow = 1)) +
  labs(
    title = "Scoring Probability by Shot Distance",
    subtitle = sprintf("My_xG · Open Play · %s", PERIOD_MAIN),
    caption = "Source: understat.com",
    x = "Central Shot Distance (m)", y = "Scoring Probability (My_xG)",
    color = NULL, linetype = NULL
  ) +
  theme_book() +
  theme(legend.box = "vertical")
save_figure(p3_left, "fig03a_myxg_distance_curves.png")

us_np[, cal_bin := dplyr::ntile(my_xg, 20)]
cal_df <- us_np[, .(
  n = .N,
  mean_pred = mean(my_xg),
  obs_rate  = mean(y_goal),
  se_obs    = sqrt(mean(y_goal) * (1 - mean(y_goal)) / .N)
), by = cal_bin][order(mean_pred)]

m5_row <- fread("output/tables/01c_myxg_model_selection.csv",
                select = c("model_id", "oof_logloss", "oof_auc", "oof_calib_ratio"))[
  model_id == "M5_Main_WithAction"
]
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
    label = sprintf("Out of sample (n = %s)\nLog loss = %.5f · AUC = %.4f\nPredicted / actual goals = %.3f",
                    format(nrow(us_np), big.mark = ","),
                    m5_row$oof_logloss, m5_row$oof_auc, m5_row$oof_calib_ratio)
  ) +
  scale_x_continuous(labels = function(x) sprintf("%.0f%%", x * 100)) +
  scale_y_continuous(labels = function(x) sprintf("%.0f%%", x * 100)) +
  labs(
    title = "My_xG Out-of-Sample Calibration",
    subtitle = sprintf("20 equal-count bins · Leave-one-season-out CV · %s", PERIOD_MAIN),
    caption = "Source: understat.com",
    x = "Mean Predicted Probability (My_xG)", y = "Observed Goal Rate (95% CI)"
  ) +
  theme_book()
save_figure(p3_right, "fig03b_myxg_oof_calibration.png")

# Fig. 3c–f. My_xG and Understat xG comparisons
us_cmp <- us_np[!is.na(my_xg) & !is.na(xG)]
stopifnot(nrow(us_cmp) > 0L)

shot_r_pearson  <- cor(us_cmp$my_xg, us_cmp$xG, method = "pearson")
shot_mae        <- mean(abs(us_cmp$my_xg - us_cmp$xG))

ply_all <- us_cmp[, .(
  shots         = .N,
  goals_np      = sum(y_goal),
  commercial_xg = sum(xG),
  my_xg         = sum(my_xg),
  player_raw    = names(sort(table(player), decreasing = TRUE))[1]
), by = player_id]

ply_all[, display_name := ifelse(
  as.character(player_id) %in% names(US_STAR_ID_MAP),
  US_STAR_ID_MAP[as.character(player_id)],
  ifelse(player_raw == "Luis Suárez", "Luis Suárez (8978)", player_raw)
)]

ply_bg <- ply_all[shots >= MIN_CAREER_SHOTS_US][order(-commercial_xg)]

stopifnot(all(DEFAULT_STARS_FBREF_8 %in% ply_all$display_name))

ply_r <- cor(ply_bg$my_xg, ply_bg$commercial_xg)
ply_mae <- mean(abs(ply_bg$my_xg - ply_bg$commercial_xg))

# ------------------------------------------------------------------------------
# ------------------------------------------------------------------------------
ply_ligue1_ids <- ligue1_majority_ids(us_cmp, "player_id", "league_clean")
ply_tag <- tag_focus_and_extremes(
  ply_bg, x_col = "commercial_xg", y_col = "my_xg",
  focus_vec = DEFAULT_STARS_FBREF_8, name_col = "display_name",
  top_k = AUTO_EXTREME_TOP_K, mode = "both_pos",
  exclude_ext_vec = ply_bg[player_id %in% ply_ligue1_ids, display_name]
)

ann_txt <- sprintf(
  "Per shot: r = %.4f (MAE %.4f)\nPlayer totals: r = %.4f (MAE %.2f goals)",
  shot_r_pearson, shot_mae, ply_r, ply_mae
)

p_left <- ggplot() +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#475569", linewidth = 0.7)
p_left <- highlight_english(p_left, ply_tag, x_col = "commercial_xg", y_col = "my_xg", nudge_box = 0.50) +
  annotate(
    "label", x = 5, y = max(ply_tag$my_xg, ply_tag$commercial_xg) * 0.99,
    hjust = 0, vjust = 1, family = CN_FONT_FAMILY, size = 3.9,
    fill = "#FFFFFFF2", color = "#1E293B", label.padding = grid::unit(0.42, "lines"),
    label = ann_txt
  ) +
  labs(
    title = "Understat xG vs My_xG",
    subtitle = sprintf("Player Totals · Non-Penalty xG · %s", PERIOD_MAIN),
    caption = "Source: understat.com",
    x = "Cumulative Understat xG",
    y = "Cumulative My_xG (Out of Sample)"
  ) +
  theme_book()

bar8 <- copy(ply_all[display_name %in% DEFAULT_STARS_FBREF_8])
setorder(bar8, goals_np)
bar8[, row := seq_len(.N)]

bar_long <- rbindlist(list(
  bar8[, .(row = row + 0.24, metric = "Actual Goals",      val = goals_np)],
  bar8[, .(row = row,        metric = "Understat xG", val = commercial_xg)],
  bar8[, .(row = row - 0.24, metric = "My_xG",    val = my_xg)]
))
bar_long[, metric := factor(metric, levels = c("Actual Goals", "Understat xG", "My_xG"))]
vmax_3d <- max(bar_long$val)

p_right <- ggplot(bar_long, aes(x = val, y = row, fill = metric)) +
  geom_col(orientation = "y", width = 0.22) +
  geom_text(
    aes(x = val + vmax_3d * 0.015, label = sprintf("%.1f", val)),
    hjust = 0, size = 3.6, color = "#1E293B", family = CN_FONT_FAMILY
  ) +
  scale_fill_manual(
    name = NULL,
    values = c("Actual Goals" = "#1E293B", "Understat xG" = PAL_EFF, "My_xG" = PAL_OFF)
  ) +
  scale_x_continuous(breaks = pretty(c(0, vmax_3d), n = 5)) +
  labs(
    title = "Goals and xG for Eight Stars",
    subtitle = sprintf("Non-Penalty Goals vs Understat xG and My_xG · %s", PERIOD_MAIN),
    caption = "Source: understat.com",
    x = "10-Season Total (Goals)"
  ) +
  theme_book() +
  star_rows_english(bar8$display_name, x_limits = c(0, vmax_3d * 1.18))

save_figure(p_left,  "fig03c_myxg_vs_understat_players.png")
save_figure(p_right, "fig03d_myxg_vs_understat_stars.png")

build_binned_calibration <- function(shots, bin, title, x_title) {
  averages <- shots[, .(
    actual_rate = mean(y_goal),
    comm_xg     = mean(xG),
    my_xg       = mean(my_xg)
  ), by = .(bin)][order(bin)]
  series_labels <- c("Observed Goal Rate", "Understat xG", "My_xG")
  probabilities <- melt(averages, id.vars = "bin", variable.name = "series", value.name = "prob")
  probabilities[, series := factor(series, levels = c("actual_rate", "comm_xg", "my_xg"),
                                   labels = series_labels)]

  ggplot(probabilities, aes(x = bin, y = prob, fill = series)) +
    geom_col(position = position_dodge(width = 0.74), width = 0.66, alpha = 0.93) +
    geom_text(aes(label = sprintf("%.1f%%", prob * 100)),
              position = position_dodge(width = 0.74), vjust = -0.35, size = 3.5,
              fontface = "bold", family = CN_FONT_FAMILY, color = "#1E293B") +
    scale_fill_manual(name = NULL, values = setNames(c("#1E293B", PAL_EFF, PAL_OFF), series_labels)) +
    scale_y_continuous(labels = function(x) sprintf("%.0f%%", x * 100), expand = expansion(mult = c(0, 0.16))) +
    labs(
      title = title,
      subtitle = sprintf("Observed Rate vs Understat xG and My_xG · %s", PERIOD_MAIN),
      caption = "Source: understat.com",
      x = x_title, y = "Mean Probability / Goal Rate"
    ) +
    theme_book() + theme(panel.grid.major.x = element_blank())
}

dist_bin <- cut(
  us_cmp$dist_m, breaks = c(0, 5.5, 11, 16.5, 22, 30, 120),
  labels = c("0–5.5m", "5.5–11m", "11–16.5m", "16.5–22m", "22–30m", ">30m"),
  include.lowest = TRUE
)
comm_bin <- cut(
  us_cmp$xG, breaks = c(0, 0.03, 0.07, 0.15, 0.30, 0.50, 1.01),
  labels = c("0–0.03", "0.03–0.07", "0.07–0.15", "0.15–0.30", "0.30–0.50", "0.50–1.0"),
  include.lowest = TRUE
)
save_figure(
  build_binned_calibration(us_cmp, dist_bin, "Calibration by Shot Distance", "Shot Distance (m)"),
  "fig03e_myxg_vs_understat_by_dist.png"
)
save_figure(
  build_binned_calibration(us_cmp, comm_bin, "Calibration by Understat xG", "Understat xG Bin"),
  "fig03f_myxg_vs_understat_by_prob.png"
)

# Figs. 4–7. Ten-season career comparisons
safe_wmean <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  if (!any(ok)) return(NA_real_)
  sum(x[ok] * w[ok]) / sum(w[ok])
}

MIN_CAREER_MINS90 <- 30
MIN_PEER_RANK_MINS90 <- 100
dt_main <- readRDS("cache/unified_10yr_decomp_panel.rds")

career_m <- dt_main[, .(
  Total_Mins_90             = sum(Mins_90),
  Actual_G_np               = sum(G_np_shot),
  Actual_Shots              = sum(S_total),
  S_excess                  = sum(S_excess),
  off_total                 = sum(off_total),
  on_total                  = sum(on_total),
  qty_total                 = sum(qty_total),
  qual_total                = sum(qual_total),
  vol_total                 = sum(vol_total),
  eff_total                 = sum(eff_total),
  net_goal_contrib          = sum(net_goal_contrib),
  Teammates_Att_S_Excess_90 = safe_wmean(teammates_att_S_excess_90, Mins_90)
), by = .(player_fbid, Player)]

# The original sorted career join determines scatter layering and tied ranks.
setkey(career_m, player_fbid, Player)
career_m[, `:=`(
  Actual_G_np_90      = Actual_G_np / Total_Mins_90,
  Actual_Shots_90     = Actual_Shots / Total_Mins_90,
  Actual_Conv_Rate    = ifelse(Actual_Shots > 0, Actual_G_np / Actual_Shots, NA_real_),
  S_excess_90         = S_excess / Total_Mins_90,
  off_total_90        = off_total / Total_Mins_90,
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

main_ligue1_ids <- union(
  ligue1_majority_ids(dt_main, "player_fbid", "Comp", "Mins_90"),
  ligue1_majority_ids(dt_main, "player_fbid", "Comp", "S_total")
)
main_ligue1_names <- career_bg[player_fbid %in% main_ligue1_ids, Player]

df_f4 <- tag_focus_and_extremes(career_bg, "vol_total_90", "eff_total_90",
                                DEFAULT_STARS_FBREF_8, "Player", top_k = AUTO_EXTREME_TOP_K, mode = "both_pos",
                                exclude_ext_vec = main_ligue1_names)
fig4 <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_abline(intercept = c(0, 0.2, 0.4), slope = -1, linetype = "dotted", color = "#94A3B8", linewidth = 0.5)
fig4 <- highlight_english(fig4, df_f4, "vol_total_90", "eff_total_90", nudge_box = 0.50) +
  labs(title = "Chance Creation vs Finishing", subtitle = PERIOD_MAIN, caption = SOURCE_MAIN_EN,
       x = "Chance Creation Excess (xG − xxG) / 90", y = "Finishing Efficiency (G_np − xG) / 90") +
  theme_book() +
  theme(legend.position = "bottom")
save_figure(fig4, "fig04_main10yr_volume_vs_efficiency.png")

df_f5 <- tag_focus_and_extremes(career_bg, "off_total_90", "on_total_90",
                                DEFAULT_STARS_FBREF_8, "Player", top_k = AUTO_EXTREME_TOP_K, mode = "both_pos",
                                exclude_ext_vec = main_ligue1_names)
fig5 <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_abline(intercept = 0, slope = 1, linetype = "dotted", color = "#94A3B8", linewidth = 0.45)
fig5 <- highlight_english(fig5, df_f5, "off_total_90", "on_total_90", nudge_box = 0.50) +
  labs(title = "Off-Ball vs On-Ball Creation", subtitle = PERIOD_MAIN, caption = SOURCE_MAIN_EN,
       x = "Off-Ball Creation (xG_off − xxG_off) / 90", y = "On-Ball Creation (xG_on − xxG_on) / 90") +
  theme_book() +
  theme(legend.position = "bottom")
save_figure(fig5, "fig05_main10yr_offball_vs_onball.png")

df_f6 <- tag_focus_and_extremes(career_bg, "qty_total_90", "qual_total_90",
                                DEFAULT_STARS_FBREF_8, "Player", top_k = AUTO_EXTREME_TOP_K, mode = "both_pos",
                                exclude_ext_vec = main_ligue1_names)
fig6 <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_abline(intercept = c(0, 0.2, 0.4), slope = -1, linetype = "dotted", color = "#94A3B8", linewidth = 0.5)
fig6 <- highlight_english(fig6, df_f6, "qty_total_90", "qual_total_90", nudge_box = 0.50) +
  labs(title = "Shot Quantity vs Location Quality", subtitle = PERIOD_MAIN, caption = SOURCE_MAIN_EN,
       x = "Shot Quantity Excess (S − xShots) × q0 / 90", y = "Shot Location Quality S × (q − q0) / 90") +
  theme_book() +
  theme(legend.position = "bottom")
save_figure(fig6, "fig06_main10yr_qty_vs_quality.png")

bg_conc <- career_bg[!is.na(Teammates_Att_S_Excess_90)]
df_f7 <- tag_focus_and_extremes(bg_conc, "S_excess_90", "Teammates_Att_S_Excess_90",
                                DEFAULT_STARS_FBREF_8, "Player", top_k = AUTO_EXTREME_TOP_K, mode = "both_pos",
                                exclude_ext_vec = bg_conc[player_fbid %in% main_ligue1_ids, Player])
fig7 <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_smooth(data = bg_conc, aes(x = S_excess_90, y = Teammates_Att_S_Excess_90),
              method = "lm", formula = y ~ x, se = TRUE, color = "#334155", fill = "#CBD5E1", linewidth = 0.75, alpha = 0.35)
fig7 <- highlight_english(fig7, df_f7, "S_excess_90", "Teammates_Att_S_Excess_90", nudge_box = 0.50) +
  labs(title = "Shot Excess for Players and Teammates", subtitle = PERIOD_MAIN, caption = SOURCE_MAIN_EN,
       x = "Player Shot Quantity Excess / 90", y = "Mean Attacking Teammate Shot Excess / 90") +
  theme_book() +
  theme(legend.position = "bottom")
save_figure(fig7, "fig07_main10yr_usage_concentration.png")

# Fig. 8. Star decomposition and attacking-peer comparisons
# Values to the right of the bars share fixed column centres and headers.
build_decomp_bar_plot <- function(d, players, metrics, stats, title, subtitle, x_title, source) {
  ord <- order(d[[metrics[4]]])
  d <- d[ord]
  components <- c("Off-Ball Creation", "On-Ball Creation", "Finishing Efficiency")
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
    geom_point(data = d, aes(x = .data[[metrics[4]]], y = seq_len(nrow(d)), shape = "Net Goal Contribution"),
               size = 3.8, color = "#0F172A") +
    geom_text(data = ann, aes(x, row, label = label), family = CN_FONT_FAMILY,
              size = 4, color = "#334155") +
    annotate("text", x = table_x, y = nrow(d) + 0.77, label = names(stats),
             size = 3.9, family = CN_FONT_FAMILY, fontface = "bold", color = "#475569") +
    scale_fill_manual(NULL, values = setNames(c(PAL_OFF, PAL_ON, PAL_EFF), components)) +
    scale_shape_manual(NULL, values = c("Net Goal Contribution" = 18)) +
    scale_x_continuous(breaks = ticks[ticks >= limits[1] & ticks <= bar_range[2]]) +
    labs(title = title, subtitle = subtitle, caption = source, x = x_title) +
    theme_book() + star_rows_english(d[[players]], limits, headers = TRUE)
}

bar8_df <- career_m[Player %in% DEFAULT_STARS_FBREF_8]
stats8 <- bar8_df[, .(Goals = sprintf("%.2f", Actual_G_np_90), Shots = sprintf("%.2f", Actual_Shots_90),
                      Conversion = sprintf("%.1f%%", Actual_Conv_Rate * 100),
                      `Teammate\nShot Excess` = sprintf("%+.2f", Teammates_Att_S_Excess_90))]
fig8 <- build_decomp_bar_plot(
  bar8_df, "Player", c("off_total_90", "on_total_90", "eff_total_90", "net_goal_contrib_90"),
  stats8, "Star Goal Contribution", paste("(G_np − xxG) / 90 ·", PERIOD_MAIN), "Excess Goals per 90", SOURCE_MAIN_EN
)
save_figure(fig8, "fig08_main10yr_stars_decomp_bar.png")

front3_roles <- readRDS("cache/match_10yr_panel.rds")[, {
  w_cf <- pmax(0, 1 - (w_wf + w_wam + w_am + w_wm + w_cm_dm + w_def))
  .(front3_share = safe_wmean(w_cf + w_wf + w_wam, minutes_played))
}, by = player_fbid]

front3_career <- career_m[front3_roles[front3_share >= 0.50], on = "player_fbid", nomatch = NULL]

front3_100 <- front3_career[Total_Mins_90 >= MIN_PEER_RANK_MINS90]
metric_labels <- c(
  net_goal_contrib_90 = "Net Goal Contribution", off_total_90 = "Off-Ball Creation",
  on_total_90 = "On-Ball Creation", eff_total_90 = "Finishing Efficiency"
)
pair_names <- c("Cristiano Ronaldo", "Lionel Messi")
pair_stars <- bar8_df[match(pair_names, Player)]

primary_n <- nrow(front3_100)
primary_z <- rbindlist(lapply(names(metric_labels), function(metric_id) {
  x <- front3_100[[metric_id]]
  values <- pair_stars[[metric_id]]
  pool_mean <- mean(x)
  pool_sd <- sd(x)
  stopifnot(is.finite(pool_sd), pool_sd > 0, all(is.finite(values)))
  data.table(
    Player = pair_stars$Player,
    metric = metric_id,
    metric_label = unname(metric_labels[metric_id]),
    player_val = values,
    pool_mean = pool_mean,
    pool_sd = pool_sd,
    z_score = (values - pool_mean) / pool_sd,
    rank_in_pool = vapply(values, function(value) 1L + sum(x > value), integer(1)),
    n_pool = primary_n
  )
}))
primary_stats <- unique(primary_z[, .(metric, metric_label, pool_mean, pool_sd)])

metric_formulas <- c(
  net_goal_contrib_90 = "(G_np − xxG) / 90",
  off_total_90        = "(xG_off − xxG_off) / 90",
  on_total_90         = "(xG_on − xxG_on) / 90",
  eff_total_90        = "(G_np − xG) / 90"
)

build_star_metric_bar <- function(metric_id, positive_fill) {
  stat <- primary_stats[metric == metric_id]
  bars <- bar8_df[, .(Player, value = get(metric_id))]
  setorder(bars, value, Player)
  bars[, row := seq_len(.N)]
  value_range <- range(0, bars$value, stat$pool_mean)
  span <- diff(value_range)
  bars[, `:=`(
    label = sprintf("%+.3f  (%+.2f SD)", value, (value - stat$pool_mean) / stat$pool_sd),
    label_x = value + ifelse(value < 0, -0.025, 0.025) * span,
    label_hjust = as.numeric(value < 0)
  )]
  x_limits <- value_range + c(if (any(bars$value < 0)) -0.44 else -0.04, 0.42) * span
  mean_label <- sprintf("Attacking Peer Mean %+.4f", stat$pool_mean)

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
      caption = SOURCE_MAIN_EN,
      x = "Excess Goals per 90"
    ) +
    theme_book() +
    star_rows_english(bars$Player, x_limits)
}

save_figure(build_star_metric_bar("off_total_90", PAL_OFF),
            "fig08b_main10yr_stars_offball_bar.png")
save_figure(build_star_metric_bar("on_total_90", PAL_ON),
            "fig08c_main10yr_stars_onball_bar.png")
save_figure(build_star_metric_bar("eff_total_90", PAL_EFF),
            "fig08d_main10yr_stars_finishing_bar.png")

pair_colors <- setNames(c(PAL_SPECIAL, PAL_ON), pair_names)
pair_bars <- copy(primary_z)
pair_bars[, `:=`(
  star = factor(Player, levels = pair_names),
  row = match(metric, rev(names(metric_labels))) + ifelse(Player == pair_names[1], 0.18, -0.18),
  label = sprintf("%+.2f SD · %d/%d", z_score, rank_in_pool, n_pool)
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
  annotate("text", x = badge_x - 0.58, y = 0.76, label = "Ronaldo",
           family = CN_FONT_FAMILY, fontface = "bold", size = 4.6, color = PAL_SPECIAL) +
  avatar_at("Lionel Messi", badge_x + 0.34, 1.38, size_in = 0.72) +
  annotate("text", x = badge_x + 0.34, y = 0.76, label = "Messi",
           family = CN_FONT_FAMILY, fontface = "bold", size = 4.6, color = PAL_ON) +
  scale_fill_manual(name = NULL, values = pair_colors, labels = short_player_name) +
  scale_x_continuous(breaks = seq(0, 5, by = 1), limits = z_limits, expand = expansion(mult = c(0.01, 0.02))) +
  scale_y_continuous(breaks = seq_along(metric_labels), labels = rev(unname(metric_labels)),
                     limits = c(0.45, 4.55)) +
  coord_cartesian(clip = "off") +
  labs(
    title = "Messi vs Ronaldo in Z-Scores",
    subtitle = sprintf("%d Attacking Peers (≥ %d × 90 min) · %s", primary_n, MIN_PEER_RANK_MINS90, PERIOD_MAIN),
    caption = SOURCE_MAIN_EN,
    x = "Standard Deviations Above the Peer Mean", y = NULL
  ) +
  theme_book() +
  theme(
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(face = "bold", size = 14, color = "#0F172A")
  )
save_figure(fig8e, "fig08e_main10yr_messi_ronaldo_zscores.png")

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

  y_cr_curve <- stats::approx(dens_df$x, dens_df$y, xout = cr_row$player_val, rule = 2)$y
  y_lm_curve <- stats::approx(dens_df$x, dens_df$y, xout = lm_row$player_val, rule = 2)$y

  y_cr <- max(y_cr_curve + 0.34 * peak_y, 0.78 * peak_y)
  y_lm <- max(y_lm_curve + 0.34 * peak_y, 0.78 * peak_y)

  if (abs(cr_row$player_val - lm_row$player_val) / x_span < 0.28) {
    if (y_cr_curve >= y_lm_curve) {
      y_cr <- max(y_cr, 1.32 * peak_y)
      y_lm <- max(y_lm_curve + 0.32 * peak_y, 0.80 * peak_y)
    } else {
      y_lm <- max(y_lm, 1.32 * peak_y)
      y_cr <- max(y_cr_curve + 0.32 * peak_y, 0.80 * peak_y)
    }
  } else {
    if (cr_row$player_val >= lm_row$player_val) {
      y_cr <- max(y_cr, 0.96 * peak_y)
      y_lm <- max(y_lm, 1.24 * peak_y)
    } else {
      y_lm <- max(y_lm, 0.96 * peak_y)
      y_cr <- max(y_cr, 1.24 * peak_y)
    }
  }

  y_top <- max(y_cr, y_lm, peak_y) + 0.38 * peak_y

  lbl_hj <- function(xv) if ((x_lim[2] - xv) / diff(x_lim) < 0.16) 0.75 else 0.50

  cr_lbl <- sprintf("Ronaldo  %+.2f SD\nRank %d/%d", cr_row$z_score, cr_row$rank_in_pool, primary_n)
  lm_lbl <- sprintf("Messi  %+.2f SD\nRank %d/%d", lm_row$z_score, lm_row$rank_in_pool, primary_n)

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
             label = sprintf("Mean %+.3f", stat$pool_mean),
             hjust = 1, vjust = 0.5, fill = "#FFFFFFE8",
             label.padding = grid::unit(0.14, "lines"),
             family = CN_FONT_FAMILY, size = 3.9, fontface = "bold", color = "#475569") +
    annotate("segment", x = cr_row$player_val, xend = cr_row$player_val, y = 0, yend = y_cr - 0.12 * peak_y,
             color = PAL_SPECIAL, linewidth = 1.25) +
    annotate("point", x = cr_row$player_val, y = 0, color = PAL_SPECIAL, size = 3.6) +
    avatar_at("Cristiano Ronaldo", cr_row$player_val, y_cr, size_in = 0.80) +
    annotate("text", x = cr_row$player_val, y = y_cr + 0.24 * peak_y, label = cr_lbl,
             hjust = lbl_hj(cr_row$player_val), vjust = 0, lineheight = 1.08,
             family = CN_FONT_FAMILY, size = 4.2, fontface = "bold", color = PAL_SPECIAL) +
    annotate("segment", x = lm_row$player_val, xend = lm_row$player_val, y = 0, yend = y_lm - 0.12 * peak_y,
             color = PAL_ON, linewidth = 1.25) +
    annotate("point", x = lm_row$player_val, y = 0, color = PAL_ON, size = 3.6) +
    avatar_at("Lionel Messi", lm_row$player_val, y_lm, size_in = 0.80) +
    annotate("text", x = lm_row$player_val, y = y_lm + 0.24 * peak_y, label = lm_lbl,
             hjust = lbl_hj(lm_row$player_val), vjust = 0, lineheight = 1.08,
             family = CN_FONT_FAMILY, size = 4.2, fontface = "bold", color = PAL_ON) +
    scale_x_continuous(breaks = pretty(c(x_lo, x_hi), n = 6)) +
    scale_y_continuous(breaks = NULL, expand = expansion(mult = c(0.02, 0))) +
    coord_cartesian(xlim = x_lim, ylim = c(0, y_top), clip = "off") +
    labs(
      title = sprintf("%s · Messi and Ronaldo", stat$metric_label),
      subtitle = sprintf("%s · %d Attacking Peers · %s", unname(metric_formulas[metric_id]), primary_n, PERIOD_MAIN),
      caption = SOURCE_MAIN_EN,
      x = "Excess Goals per 90", y = NULL
    ) +
    theme_book() +
    theme(panel.grid.major.y = element_blank())

  save_figure(p, out_path)
}

build_dist_avatar_plot("net_goal_contrib_90", "fig08f_main10yr_dist_net.png")
build_dist_avatar_plot("off_total_90",        "fig08g_main10yr_dist_offball.png")
build_dist_avatar_plot("on_total_90",         "fig08h_main10yr_dist_onball.png")
build_dist_avatar_plot("eff_total_90",        "fig08i_main10yr_dist_finishing.png")

# Fig. 9. Season-level star profiles
traj_raw <- dt_main[Player %in% DEFAULT_STARS_FBREF_8, .(
  Mins_90             = sum(Mins_90),
  off_total_90        = sum(off_total) / sum(Mins_90),
  on_total_90         = sum(on_total) / sum(Mins_90),
  eff_total_90        = sum(eff_total) / sum(Mins_90),
  net_goal_contrib_90 = sum(net_goal_contrib) / sum(Mins_90)
), by = .(Player, Season_End_Year)]

star_order <- bar8_df[order(-net_goal_contrib_90), Player]
traj_raw[, Player := factor(Player, levels = star_order)]

traj_long <- rbindlist(list(
  traj_raw[, .(Player, Season_End_Year, comp = "Off-Ball Creation", val = off_total_90)],
  traj_raw[, .(Player, Season_End_Year, comp = "On-Ball Creation", val = on_total_90)],
  traj_raw[, .(Player, Season_End_Year, comp = "Finishing Efficiency", val = eff_total_90)],
  traj_raw[, .(Player, Season_End_Year, comp = "Net Goal Contribution",   val = net_goal_contrib_90)]
))
traj_long[, comp := factor(comp, levels = c("Net Goal Contribution", "Off-Ball Creation", "On-Ball Creation", "Finishing Efficiency"))]

fig9 <- ggplot(traj_long, aes(x = Season_End_Year, y = val, color = comp, linetype = comp)) +
  geom_hline(yintercept = 0, color = "#64748B", linewidth = 0.5, linetype = "dotted") +
  geom_line(linewidth = 1.05) +
  geom_point(size = 2.1) +
  facet_wrap(~Player, ncol = 4, labeller = labeller(Player = short_player_name)) +
  scale_color_manual(
    name = NULL,
    values = c("Net Goal Contribution" = "#0F172A", "Off-Ball Creation" = PAL_OFF, "On-Ball Creation" = PAL_ON, "Finishing Efficiency" = PAL_EFF)
  ) +
  scale_linetype_manual(
    name = NULL,
    values = c("Net Goal Contribution" = "solid", "Off-Ball Creation" = "solid", "On-Ball Creation" = "solid", "Finishing Efficiency" = "dashed")
  ) +
  scale_x_continuous(breaks = c(2015, 2018, 2021, 2024)) +
  labs(
    title = "Season Profiles of Eight Stars",
    subtitle = sprintf("(G_np − xxG) / 90 by Component · %s", PERIOD_MAIN),
    caption = SOURCE_MAIN_EN,
    x = "Season End Year", y = "Excess Goals per 90"
  ) +
  theme_book() +
  theme(panel.spacing = grid::unit(1.1, "lines"))

save_figure(fig9, "fig09_main10yr_stars_trajectory.png", width = 14.5, height = 7.6)

# Fig. 10. Variance decomposition
variance_shares <- function(panel, suffix, layer) {
  net <- panel[[paste0("net_goal_contrib_", suffix)]]
  components <- paste0(c("off_total_", "on_total_", "eff_total_"), suffix)
  shares <- vapply(components, function(component) {
    cov(panel[[component]], net, use = "complete.obs") / var(net, na.rm = TRUE)
  }, numeric(1))
  stopifnot(abs(sum(shares) - 1) < 1e-8)
  data.table(
    comp = unname(metric_labels[c("off_total_90", "on_total_90", "eff_total_90")]),
    stat_a = unname(shares), layer = layer
  )
}

variance_layers <- c("Match Level · 10 Seasons", "Possession Level · 2015/16")
vc <- rbind(
  variance_shares(dt_main[Min_Playing >= 900], "90", variance_layers[1]),
  variance_shares(readRDS("cache/sb1516_micro_decomp.rds"), "100", variance_layers[2])
)
vc[, `:=`(
  comp = factor(comp, levels = unname(metric_labels[-1])),
  layer = factor(layer, levels = variance_layers)
)]

p_variance <- ggplot(vc, aes(x = comp, y = stat_a, fill = layer)) +
  geom_col(position = position_dodge(width = 0.65), width = 0.56, alpha = 0.92) +
  geom_text(
    aes(label = sprintf("%.1f%%", stat_a * 100)),
    position = position_dodge(width = 0.65), vjust = -0.35, size = 4.6,
    fontface = "bold", family = CN_FONT_FAMILY
  ) +
  scale_fill_manual(values = c(
    "Match Level · 10 Seasons" = "#2B6CB0",
    "Possession Level · 2015/16" = "#1B9E77"
  )) +
  scale_y_continuous(labels = function(x) sprintf("%.0f%%", x * 100), limits = c(0, max(vc$stat_a) * 1.18)) +
  labs(
    title = "What Drives Net Goal Contribution?",
    subtitle = "Cov(Xk, Y) / Var(Y)",
    caption = paste(SOURCE_MAIN_EN, "· statsbomb.com"),
    x = NULL, y = "Share of Variance", fill = NULL
  ) +
  theme_book() +
  theme(legend.position = "bottom", panel.grid.major.x = element_blank())
save_figure(p_variance, "fig10_variance_decomposition.png")
