suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
})

source("R/helpers.R", encoding = "UTF-8")
ensure_project_dirs()

MIN_CAREER_MINS90  <- 30   # 10 季主分析散点背景总体样本最低合计出场 (90 分钟场次)
MIN_PEER_RANK_MINS90 <- 100 # 球员标准分与同侪排名的主参照最低合计出场 (90 分钟场次)
AUTO_EXTREME_TOP_K <- 2L   # 正向极值排名时每轴取前 k 名，再按白名单保留标签

STARS_FBREF_8  <- DEFAULT_STARS_FBREF_8
# 06a、06b 保留原有案例名单。
REPORT_PLAYERS <- c(STARS_FBREF_8, "Victor Osimhen", "Darwin Núñez", "Timo Werner")
STARS_SB_9     <- DEFAULT_STARS_SB_9
STARS_SB_6     <- DEFAULT_STARS_SB_6

round_numeric_cols <- function(dt, cols_keep_int = character(0), digits = 4) {
  out <- copy(dt)
  for (col in names(out)) {
    if (is.numeric(out[[col]]) && !(col %in% cols_keep_int)) out[, (col) := round(get(col), digits)]
  }
  out
}

safe_wmean <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  if (!any(ok)) return(NA_real_)
  sum(x[ok] * w[ok]) / sum(w[ok])
}

save_decomp_bars <- function(d, players, metrics, stats, title, subtitle, x_title, source, filename, languages = "zh") {
  ord <- order(d[[metrics[4]]])
  d <- d[ord]
  components <- c("无球创造", "有球自创", "射门把握效率")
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
  for (lang in languages) {
    tr <- figure_text(lang)
    p <- ggplot(parts, aes(value, row)) +
      geom_col(aes(fill = component), orientation = "y", width = 0.56) +
      geom_vline(xintercept = 0, linewidth = 0.45, color = "#64748B") +
      geom_point(data = d, aes(x = .data[[metrics[4]]], y = seq_len(nrow(d)), shape = "净贡献"),
                 size = 3.8, color = "#0F172A") +
      geom_text(data = ann, aes(x, row, label = label), family = CN_FONT_FAMILY,
                size = 4, color = "#334155") +
      annotate("text", x = table_x, y = nrow(d) + 0.77, label = tr(names(stats), c("Goals", "Shots", "Conversion", "Teammate excess")),
               size = 3.9, family = CN_FONT_FAMILY, fontface = "bold", color = "#475569") +
      scale_fill_manual(NULL, breaks = components, labels = tr(components, c("Off-ball creation", "On-ball creation", "Finishing")), values = setNames(c(PAL_OFF, PAL_ON, PAL_EFF), components)) +
      scale_shape_manual(NULL, labels = tr("净贡献", "Net contribution"), values = c("净贡献" = 18)) +
      scale_x_continuous(breaks = ticks[ticks >= limits[1] & ticks <= bar_range[2]]) +
      labs(title = tr(title[1], title[2]), subtitle = subtitle, caption = tr(source, SOURCE_MAIN_EN),
           x = tr(x_title[1], x_title[2])) +
      theme_book() + star_rows(d[[players]], limits, headers = TRUE, lang = lang)
    save_fig(p, filename, lang)
  }
}

dt_main <- readRDS("cache/unified_10yr_decomp_panel.rds")
pos_by_mins <- dt_main[, .(m = sum(Mins_90)), by = .(player_fbid, Player, pos_group)]
pos_primary <- pos_by_mins[order(player_fbid, -m)][, .(Primary_Pos = as.character(pos_group[1])),
                                                   by = .(player_fbid, Player)]

career_m <- dt_main[, .(
  Seasons = uniqueN(Season_End_Year),
  Season_Span = sprintf("%d-%d", min(Season_End_Year), max(Season_End_Year)),
  Age_Span = sprintf("%.0f-%.0f", floor(min(age_num, na.rm = TRUE)), floor(max(age_num, na.rm = TRUE))),
  Squads = paste(unique(Squad_clean), collapse = " / "), Total_Mins_90 = sum(Mins_90),
  Actual_G_np = sum(G_np_shot), Actual_Shots = sum(S_total), Actual_S_off = sum(S_off),
  Actual_S_on = sum(S_on), Actual_xG = sum(xG_total), Actual_PKwon = sum(PKwon),
  xShots_total = sum(xShots_total), xxG_total = sum(xxG_total),
  Teammates_Att_S_Excess_90 = safe_wmean(teammates_att_S_excess_90, Mins_90),
  Teammates_All_S_Excess_90 = safe_wmean(teammates_all_S_excess_90, Mins_90)
), by = .(player_fbid, Player)]

components <- c("S_excess", "off_qty", "off_qual", "off_total", "on_qty", "on_qual", "on_total",
                "qty_total", "qual_total", "vol_total", "eff_total", "net_goal_contrib")
totals <- dt_main[, lapply(.SD, sum), by = .(player_fbid, Player), .SDcols = components]
career_m <- merge(career_m, totals, by = c("player_fbid", "Player"))
career_m <- merge(pos_primary, career_m, by = c("player_fbid", "Player"))
career_m[, `:=`(
  Actual_G_np_90 = Actual_G_np / Total_Mins_90, Actual_Shots_90 = Actual_Shots / Total_Mins_90,
  Actual_xG_90 = Actual_xG / Total_Mins_90,
  Actual_Conv_Rate = ifelse(Actual_Shots > 0, Actual_G_np / Actual_Shots, NA_real_),
  Actual_xG_per_Shot = ifelse(Actual_Shots > 0, Actual_xG / Actual_Shots, NA_real_))]
career_m[, (paste0(components, "_90")) := lapply(.SD, function(x) x / Total_Mins_90), .SDcols = components]

career_bg    <- career_m[Total_Mins_90 >= MIN_CAREER_MINS90]
career_stars <- career_m[Player %in% REPORT_PLAYERS][order(-net_goal_contrib_90)]
main_ligue1_ids <- union(
  ligue1_majority_ids(dt_main, "player_fbid", "Comp", "Mins_90"),
  ligue1_majority_ids(dt_main, "player_fbid", "Comp", "S_total"))
main_ligue1_names <- career_bg[player_fbid %in% main_ligue1_ids, Player]

cols_06a <- c(
  "Player", "player_fbid", "Primary_Pos", "Seasons", "Season_Span", "Age_Span", "Squads", "Total_Mins_90",
  "Actual_G_np", "Actual_Shots", "Actual_S_off", "Actual_S_on", "Actual_xG", "Actual_PKwon",
  "Actual_Conv_Rate", "Actual_xG_per_Shot", "Actual_G_np_90", "Actual_Shots_90", "Actual_xG_90",
  "xShots_total", "S_excess", "S_excess_90", "xxG_total",
  "off_qty_90", "off_qual_90", "off_total_90", "on_qty_90", "on_qual_90", "on_total_90",
  "qty_total_90", "qual_total_90", "vol_total_90", "eff_total_90",
  "net_goal_contrib_90", "Teammates_Att_S_Excess_90", "Teammates_All_S_Excess_90")
fwrite(
  round_numeric_cols(career_stars[, ..cols_06a],
                     c("Seasons", "Actual_G_np", "Actual_Shots", "Actual_S_off", "Actual_S_on", "Actual_PKwon")),
  "output/tables/06a_main10yr_stars_career_compare.csv", bom = TRUE)

season_stars <- dt_main[Player %in% REPORT_PLAYERS][order(Player, Season_End_Year)]
season_stars[, Conv_Rate := ifelse(S_total > 0, G_np_shot / S_total, NA_real_)]
cols_06b <- c(
  "Player", "player_fbid", "Season_End_Year", "age_num", "Squad_clean", "Comp", "pos_group",
  "Min_Playing", "Mins_90", "G_np_shot", "S_total", "S_off", "S_on",
  "xG_total", "Conv_Rate", "PKwon", "xShots_total", "S_excess", "xxG_total",
  "off_total_90", "on_total_90", "qty_total_90", "qual_total_90", "vol_total_90",
  "eff_total_90", "net_goal_contrib_90", "teammates_att_S_excess_90")
fwrite(
  round_numeric_cols(season_stars[, ..cols_06b],
                     c("Season_End_Year", "Min_Playing", "G_np_shot", "S_total", "S_off", "S_on", "PKwon")),
  "output/tables/06b_main10yr_stars_by_season.csv", bom = TRUE)

bar8_df <- career_m[Player %in% STARS_FBREF_8]
stats8 <- bar8_df[, .(进球 = sprintf("%.2f", Actual_G_np_90), 射门 = sprintf("%.2f", Actual_Shots_90),
                      转化率 = sprintf("%.1f%%", Actual_Conv_Rate * 100),
                      队友超额射门 = sprintf("%+.2f", Teammates_Att_S_Excess_90))]
save_decomp_bars(bar8_df, "Player", c("off_total_90", "on_total_90", "eff_total_90", "net_goal_contrib_90"),
  stats8, c("球星进球贡献", "Goal Contribution of Eight Stars"), paste("(G − xxG) / 90 ·", PERIOD_MAIN),
  c("每 90 分钟超额贡献", "Excess Goals per 90"), SOURCE_MAIN, "fig08_main10yr_stars_decomp_bar.png", c("zh", "en"))

# The first three scatters overlay reference lines. The teammate comparison uses a fitted trend.
scatter_specs <- list(
  list("vol_total_90", "eff_total_90", "产量 vs 效率", "Chance Creation vs Finishing",
       "机会产量  (xG − xxG) / 90", "Chance Creation Excess (xG − xxG) / 90",
       "射门把握  (G − xG) / 90", "Finishing Excess (G − xG) / 90", "fig04_main10yr_volume_vs_efficiency.png"),
  list("off_total_90", "on_total_90", "无球 vs 有球", "Off-Ball vs On-Ball Creation",
       "无球创造  (xG_off − xxG_off) / 90", "Off-Ball Creation (xG_off − xxG_off) / 90",
       "有球自创  (xG_on − xxG_on) / 90", "On-Ball Creation (xG_on − xxG_on) / 90", "fig05_main10yr_offball_vs_onball.png"),
  list("qty_total_90", "qual_total_90", "数量 vs 质量", "Shot Quantity vs Location Quality",
       "数量贡献  (S − xShots) × q0 / 90", "Shot Quantity Excess (S − xShots) × q0 / 90",
       "位置质量贡献  S × (q − q0) / 90", "Location Quality S × (q − q0) / 90", "fig06_main10yr_qty_vs_quality.png"),
  list("S_excess_90", "Teammates_Att_S_Excess_90", "个人 vs 锋线队友", "Shot Excess for Players and Teammates",
       "个人超额射门 / 90", "Player Shot Excess / 90", "其余锋线队友人均超额射门 / 90",
       "Mean Attacking Teammate Shot Excess / 90", "fig07_main10yr_usage_concentration.png"))
for (spec in scatter_specs) {
  x <- spec[[1]]
  y <- spec[[2]]
  peers <- career_bg[!is.na(get(y))]
  tagged <- tag_focus_and_extremes(peers, x, y, STARS_FBREF_8, exclude_ext_vec = main_ligue1_names)
  base <- ggplot() +
    geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45)
  reference <- switch(x,
    S_excess_90 = geom_smooth(data = peers, aes(.data[[x]], .data[[y]]), method = "lm", formula = y ~ x,
                              se = TRUE, color = "#334155", fill = "#CBD5E1", linewidth = 0.75, alpha = 0.35),
    off_total_90 = geom_abline(intercept = 0, slope = 1, linetype = "dotted", color = "#94A3B8", linewidth = 0.45),
    geom_abline(intercept = c(0, 0.2, 0.4), slope = -1, linetype = "dotted", color = "#94A3B8", linewidth = 0.5))
  for (lang in c("zh", "en")) {
    tr <- figure_text(lang)
    p <- add_highlight_layers(base + reference, tagged, x, y, lang = lang) +
      labs(title = tr(spec[[3]], spec[[4]]), subtitle = PERIOD_MAIN, caption = tr(SOURCE_MAIN, SOURCE_MAIN_EN),
           x = tr(spec[[5]], spec[[6]]), y = tr(spec[[7]], spec[[8]])) + theme_book()
    save_fig(p, spec[[9]], lang)
  }
}

front3_roles <- readRDS("cache/match_10yr_panel.rds")[, {
  w_cf <- pmax(0, 1 - (w_wf + w_wam + w_am + w_wm + w_cm_dm + w_def))
  .(front3_share = safe_wmean(w_cf + w_wf + w_wam, minutes_played))
}, by = player_fbid]

all_30 <- career_m[Total_Mins_90 >= 30]
all_100 <- career_m[Total_Mins_90 >= MIN_PEER_RANK_MINS90]
front3_career <- career_m[front3_roles[front3_share >= 0.50], on = "player_fbid", nomatch = NULL]
front3_30 <- front3_career[Total_Mins_90 >= 30]
front3_100 <- front3_career[Total_Mins_90 >= MIN_PEER_RANK_MINS90]
metric_labels <- c(
  net_goal_contrib_90 = "净进球贡献", off_total_90 = "无球创造",
  on_total_90 = "有球自创", eff_total_90 = "射门把握效率")
pair_names <- c("Cristiano Ronaldo", "Lionel Messi")
pair_stars <- bar8_df[match(pair_names, Player)]

score_against_pool <- function(pool, id, label, weighting) {
  weighted <- weighting == "mins_weighted"
  w <- if (weighted) pool$Total_Mins_90 else rep(1, nrow(pool))
  rbindlist(lapply(names(metric_labels), function(metric_id) {
    x <- pool[[metric_id]]
    values <- pair_stars[[metric_id]]
    stopifnot(length(x) >= 2L, all(is.finite(x)), all(is.finite(values)))
    mu <- if (weighted) weighted.mean(x, w) else mean(x)
    centered <- x - mu
    # 加权样本标准差采用可靠性权重修正，等权时分母为 n - 1。
    sigma <- if (weighted) sqrt(sum(w * centered^2) / (sum(w) - sum(w^2) / sum(w))) else sd(x)
    stopifnot(is.finite(sigma), sigma > 0)
    data.table(pool_id = id, pool_label = label, weighting = weighting, n_pool = length(x),
      Player = pair_stars$Player, metric = metric_id, metric_label = unname(metric_labels[metric_id]),
      player_val = values, pool_mean = mu, pool_sd = sigma, z_score = (values - mu) / sigma,
      rank_in_pool = vapply(values, function(value) 1L + sum(x > value), integer(1)),
      percentile = vapply(values, function(value) 100 * sum(w[x <= value]) / sum(w), numeric(1)),
      pool_skewness = weighted.mean(centered^3, w) / weighted.mean(centered^2, w)^1.5)
  }))
}

primary_label <- sprintf("11footy 长出场锋线同侪（累计至少 %d×90 分钟）", MIN_PEER_RANK_MINS90)
primary_z <- score_against_pool(front3_100, "front3_100", primary_label, "unweighted")
zscores <- rbindlist(list(
  primary_z,
  score_against_pool(front3_100, "front3_100", primary_label, "mins_weighted"),
  score_against_pool(front3_30, "front3_30", "11footy 锋线同侪（累计至少 30×90 分钟）", "unweighted"),
  score_against_pool(all_100, "all_100",
                     sprintf("全位置背景球员（累计至少 %d×90 分钟）", MIN_PEER_RANK_MINS90), "unweighted"),
  score_against_pool(all_30, "all_30", "全位置背景球员（累计至少 30×90 分钟）", "unweighted")))
fwrite(zscores, "output/tables/06e_main10yr_messi_ronaldo_zscores.csv", bom = TRUE)
primary_stats <- unique(primary_z[, .(metric, metric_label, pool_mean, pool_sd)])
primary_n <- nrow(front3_100)

metric_formulas <- c(
  net_goal_contrib_90 = "(G − xxG) / 90", off_total_90 = "(xG_off − xxG_off) / 90",
  on_total_90 = "(xG_on − xxG_on) / 90", eff_total_90 = "(G − xG) / 90")

metric_en <- c(net_goal_contrib_90 = "Net goal contribution", off_total_90 = "Off-ball creation",
               on_total_90 = "On-ball creation", eff_total_90 = "Finishing")
save_star_metric <- function(metric_id, positive_fill, filename) {
  stat <- primary_stats[metric == metric_id]
  bars <- bar8_df[, .(Player, value = get(metric_id))]
  setorder(bars, value, Player)
  bars[, row := seq_len(.N)]
  value_range <- range(0, bars$value, stat$pool_mean)
  span <- diff(value_range)
  bars[, `:=`(
    label = sprintf("%+.3f  (%+.2f SD)", value, (value - stat$pool_mean) / stat$pool_sd),
    label_x = value + ifelse(value < 0, -0.025, 0.025) * span,
    label_hjust = as.numeric(value < 0))]
  x_limits <- value_range + c(if (any(bars$value < 0)) -0.44 else -0.04, 0.42) * span
  for (lang in c("zh", "en")) {
    tr <- figure_text(lang)
    mean_label <- sprintf(tr("前场主力均值 %+.4f", "Peer mean %+.4f"), stat$pool_mean)
    p <- ggplot(bars, aes(x = value, y = row)) +
      geom_col(aes(fill = value < 0), orientation = "y", width = 0.56) +
      geom_vline(xintercept = 0, color = "#334155", linewidth = 0.55) +
      geom_vline(data = stat, aes(xintercept = pool_mean, linetype = mean_label),
                 color = "#475569", linewidth = 0.75, show.legend = TRUE) +
      geom_text(aes(x = label_x, label = label, hjust = label_hjust),
                family = CN_FONT_FAMILY, size = 4.2, fontface = "bold", color = "#1E293B") +
      scale_fill_manual(values = c("FALSE" = positive_fill, "TRUE" = "#64748B"), guide = "none") +
      scale_linetype_manual(name = NULL, values = "dashed") +
      scale_x_continuous(breaks = pretty(value_range, n = 5), labels = scales::label_number(accuracy = 0.01)) +
      labs(title = tr(stat$metric_label, metric_en[[metric_id]]),
        subtitle = sprintf("%s · %s", unname(metric_formulas[metric_id]), PERIOD_MAIN),
        caption = tr(SOURCE_MAIN, SOURCE_MAIN_EN),
        x = tr("每 90 分钟超额贡献（进球）", "Excess Goals per 90")) +
      theme_book() +
      star_rows(bars$Player, x_limits, lang = lang)
    save_fig(p, filename, lang)
  }
}
save_star_metric("off_total_90", PAL_OFF, "fig08b_main10yr_stars_offball_bar.png")
save_star_metric("on_total_90", PAL_ON, "fig08c_main10yr_stars_onball_bar.png")
save_star_metric("eff_total_90", PAL_EFF, "fig08d_main10yr_stars_finishing_bar.png")

pair_bars <- copy(primary_z)
pair_bars[, row := match(metric, rev(names(metric_labels))) + ifelse(Player == pair_names[1], 0.18, -0.18)]
z_limits <- c(0, max(pair_bars$z_score) * 1.42)
badge_x <- z_limits[2] * 0.85
for (lang in c("zh", "en")) {
  tr <- figure_text(lang)
  rank_format <- tr("%+.2f SD · 第 %d/%d", "%+.2f SD · %d/%d")
  fig8e <- ggplot(pair_bars, aes(z_score, row, fill = Player)) +
    geom_col(orientation = "y", width = 0.31) +
    geom_vline(xintercept = 0, color = "#334155", linewidth = 0.6) +
    geom_text(aes(x = z_score + 0.09, label = sprintf(rank_format, z_score, rank_in_pool, n_pool)), hjust = 0,
              family = CN_FONT_FAMILY, size = 4.3, fontface = "bold", color = "#0F172A") +
    avatar_at("Cristiano Ronaldo", badge_x - 0.58, 1.38, size_in = 0.72) +
    annotate("text", x = badge_x - 0.58, y = 0.76, label = tr("C罗", "Ronaldo"),
             family = CN_FONT_FAMILY, fontface = "bold", size = 4.6, color = PAL_SPECIAL) +
    avatar_at("Lionel Messi", badge_x + 0.34, 1.38, size_in = 0.72) +
    annotate("text", x = badge_x + 0.34, y = 0.76, label = tr("梅西", "Messi"),
             family = CN_FONT_FAMILY, fontface = "bold", size = 4.6, color = PAL_ON) +
    scale_fill_manual(name = NULL, values = setNames(c(PAL_SPECIAL, PAL_ON), pair_names),
      labels = tr(STAR_CN_SHORT_MAP[pair_names], setNames(short_en_name(pair_names), pair_names))) +
    scale_x_continuous(breaks = seq(0, 5, by = 1), limits = z_limits, expand = expansion(mult = c(0.01, 0.02))) +
    scale_y_continuous(breaks = seq_along(metric_labels), labels = rev(unname(tr(metric_labels, metric_en))),
                       limits = c(0.45, 4.55)) +
    coord_cartesian(clip = "off") +
    labs(title = tr("梅西 vs C罗：四维标准分", "Messi vs Ronaldo in Z-Scores"),
      subtitle = sprintf(tr("相对 %d 名长期前场主力（≥ %d×90 分钟） · %s", "Relative to %d attacking peers (≥ %d × 90 min) · %s"), primary_n, MIN_PEER_RANK_MINS90, PERIOD_MAIN),
      caption = tr(SOURCE_MAIN, SOURCE_MAIN_EN),
      x = tr("超过前场主力均值（标准差倍数 SD）", "Standard Deviations Above the Peer Mean"), y = NULL) +
    theme_book() +
    theme(
      panel.grid.major.y = element_blank(),
      axis.text.y = element_text(face = "bold", size = 14, color = "#0F172A")
    )
  save_fig(fig8e, "fig08e_main10yr_messi_ronaldo_zscores.png", lang)
}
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
  markers <- copy(primary_z[metric == metric_id])
  curve_y <- approx(dens$x, dens$y, xout = markers$player_val, rule = 2)$y
  marker_y <- pmax(curve_y + 0.34 * peak_y, 0.78 * peak_y)
  if (diff(range(markers$player_val)) < 0.28 * x_span) {
    higher <- which.max(curve_y)
    marker_y[higher] <- max(marker_y[higher], 1.32 * peak_y)
    marker_y[-higher] <- max(curve_y[-higher] + 0.32 * peak_y, 0.80 * peak_y)
  } else {
    right <- which.max(markers$player_val)
    marker_y[right] <- max(marker_y[right], 0.96 * peak_y)
    marker_y[-right] <- max(marker_y[-right], 1.24 * peak_y)
  }
  markers[, height := marker_y]
  y_top <- max(marker_y, peak_y) + 0.38 * peak_y
  for (lang in c("zh", "en")) {
    tr <- figure_text(lang)
    names <- tr(unname(STAR_CN_SHORT_MAP[markers$Player]), short_en_name(markers$Player))
    labels <- sprintf(tr("%s  %+.2f SD\n第 %d/%d 名", "%s  %+.2f SD\nRank %d/%d"),
                      names, markers$z_score, markers$rank_in_pool, primary_n)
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
               label = sprintf(tr("均值 %+.3f", "Mean %+.3f"), stat$pool_mean),
               hjust = 1, vjust = 0.5, fill = "#FFFFFFE8",
               label.padding = grid::unit(0.14, "lines"),
               family = CN_FONT_FAMILY, size = 3.9, fontface = "bold", color = "#475569") +
      geom_segment(data = markers, aes(x = player_val, xend = player_val, y = 0,
        yend = height - 0.12 * peak_y, colour = Player), linewidth = 1.25) +
      geom_point(data = markers, aes(player_val, 0, colour = Player), size = 3.6) +
      lapply(seq_len(nrow(markers)), function(i) avatar_at(markers$Player[i], markers$player_val[i], marker_y[i], 0.80)) +
      geom_text(data = markers, aes(player_val, height + 0.24 * peak_y, colour = Player),
        label = labels, hjust = ifelse((x_lim[2] - markers$player_val) / diff(x_lim) < 0.16, 0.75, 0.5),
        vjust = 0, lineheight = 1.08, family = CN_FONT_FAMILY, size = 4.2, fontface = "bold") +
      scale_colour_manual(values = setNames(c(PAL_SPECIAL, PAL_ON), pair_names), guide = "none") +
      scale_x_continuous(breaks = pretty(c(x_lo, x_hi), n = 6)) +
      scale_y_continuous(breaks = NULL, expand = expansion(mult = c(0.02, 0))) +
      coord_cartesian(xlim = x_lim, ylim = c(0, y_top), clip = "off") +
      labs(
        title = sprintf(tr("%s：梅罗所处位置", "%s · Messi and Ronaldo"), tr(stat$metric_label, metric_en[[metric_id]])),
        subtitle = sprintf(tr("%s · %d 名长期前场主力 · %s", "%s · %d attacking peers · %s"), unname(metric_formulas[metric_id]), primary_n, PERIOD_MAIN),
        caption = tr(SOURCE_MAIN, SOURCE_MAIN_EN),
        x = tr("每 90 分钟超额贡献（进球）", "Excess Goals per 90"), y = NULL) +
      theme_book() +
      theme(panel.grid.major.y = element_blank())
    save_fig(p, out_path, lang)
  }
}

build_dist_avatar_plot("net_goal_contrib_90", "fig08f_main10yr_dist_net.png")
build_dist_avatar_plot("off_total_90",        "fig08g_main10yr_dist_offball.png")
build_dist_avatar_plot("on_total_90",         "fig08h_main10yr_dist_onball.png")
build_dist_avatar_plot("eff_total_90",        "fig08i_main10yr_dist_finishing.png")

traj_raw <- dt_main[Player %in% STARS_FBREF_8, .(
  Mins_90 = sum(Mins_90), off_total_90 = sum(off_total) / sum(Mins_90),
  on_total_90 = sum(on_total) / sum(Mins_90), eff_total_90 = sum(eff_total) / sum(Mins_90),
  net_goal_contrib_90 = sum(net_goal_contrib) / sum(Mins_90)
), by = .(Player, Season_End_Year)]

star_order <- bar8_df[order(-net_goal_contrib_90), Player]
traj_raw[, Player := factor(Player, levels = star_order)]
traj_long <- melt(traj_raw, id.vars = c("Player", "Season_End_Year"), measure.vars = names(metric_labels),
                  variable.name = "metric", value.name = "value")

for (lang in c("zh", "en")) {
  tr <- figure_text(lang)
  components <- tr(c("净贡献", "无球创造", "有球自创", "射门把握"), unname(metric_en))
  strip <- tr(function(x) unname(STAR_CN_SHORT_MAP[x]), short_en_name)
  p <- ggplot(traj_long, aes(Season_End_Year, value, colour = metric, linetype = metric)) +
    geom_hline(yintercept = 0, color = "#64748B", linewidth = 0.5, linetype = "dotted") +
    geom_line(linewidth = 1.05) + geom_point(size = 2.1) +
    facet_wrap(~Player, ncol = 4, labeller = labeller(Player = strip)) +
    scale_color_manual(NULL, labels = components, values = c("#0F172A", PAL_OFF, PAL_ON, PAL_EFF)) +
    scale_linetype_manual(NULL, labels = components, values = c("solid", "solid", "solid", "dashed")) +
    scale_x_continuous(breaks = c(2015, 2018, 2021, 2024)) +
    labs(title = tr("8 位核心球星年度轨迹", "Season Profiles of Eight Stars"),
         subtitle = paste(tr("(G − xxG) / 90 三分解", "(G − xxG) / 90 by component"), "·", PERIOD_MAIN),
         caption = tr(SOURCE_MAIN, SOURCE_MAIN_EN), x = tr("赛季结束年份", "Season End Year"),
         y = tr("每 90 分钟超额贡献", "Excess Goals per 90")) +
    theme_book() + theme(panel.spacing = grid::unit(1.1, "lines"))
  save_fig(p, "fig09_main10yr_stars_trajectory.png", lang, width = 14.5, height = 7.6)
}

sb_micro <- readRDS("cache/sb1516_micro_decomp.rds")
sb_micro[, short_label := ifelse(
  player_name %in% names(STARS_SB_9), unname(STARS_SB_9[player_name]), player_name)]
sb_ligue1_ids <- ligue1_majority_ids(sb_micro, "player_id", "league", "S_total")
sb_ligue1_names <- sb_micro[player_id %in% sb_ligue1_ids, player_name]

sb_stars <- sb_micro[player_name %in% names(STARS_SB_9)][order(-net_goal_contrib)]
sb_stars[, `:=`(
  Conv_Rate = ifelse(S_total > 0, G_np_shot / S_total, NA_real_), G_minus_xG = eff_total)]
cols_06c <- c(
  "short_label", "player_name", "player_id", "team_name", "league", "n_poss_total",
  "S_total", "S_off", "S_on", "G_np_shot", "xG_total", "Conv_Rate",
  "xShots_total", "S_excess", "xxG_total", "off_total", "on_total", "vol_total",
  "eff_total", "net_goal_contrib", "teammates_onpitch_S_excess",
  "S_excess_100", "off_total_100", "on_total_100", "vol_total_100", "eff_total_100",
  "net_goal_contrib_100", "teammates_onpitch_S_excess_100")
fwrite(
  round_numeric_cols(sb_stars[, ..cols_06c],
                     c("player_id", "n_poss_total", "S_total", "S_off", "S_on", "G_np_shot")),
  "output/tables/06c_suppB_sb1516_stars_compare.csv", bom = TRUE)

# 补充图 3a：微观产量 vs 效率散点（英文名）
df_s3a <- tag_focus_and_extremes(sb_micro, "vol_total_100", "eff_total_100",
                                 names(STARS_SB_9), "player_name", label_map = STARS_SB_9,
                                 top_k = AUTO_EXTREME_TOP_K, mode = "both_pos",
                                 exclude_ext_vec = sb_ligue1_names)
fig_s3a <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_abline(intercept = c(0, 0.3), slope = -1, linetype = "dotted", color = "#94A3B8", linewidth = 0.45)
fig_s3a <- add_highlight_layers(fig_s3a, df_s3a, "vol_total_100", "eff_total_100", nudge_box = 0.48) +
  labs(title = "回合级：产量 vs 效率",
    subtitle = "2015/16 四大联赛（每百进攻回合）",
    caption = SOURCE_SB,
    x = "机会产量  (xG − xxG) / 100回合", y = "射门把握  (G − xG) / 100回合") +
  theme_book()
save_fig(fig_s3a, "fig_supp03a_micro_volume_vs_efficiency.png")

# 补充图 3b：6 位核心球星回合级三分解条形图（圆形头像 + 中文简称）
bar6_df <- sb_stars[short_label %in% STARS_SB_6]
stats6 <- bar6_df[, .(
  进球 = sprintf("%.2f", G_np_shot_100), 射门 = sprintf("%.2f", S_total_100),
  队友超额 = sprintf("%+.2f", teammates_onpitch_S_excess_100),
  净贡献 = sprintf("%+.2f", net_goal_contrib_100))]
save_decomp_bars(
  bar6_df, "short_label", c("off_total_100", "on_total_100", "eff_total_100", "net_goal_contrib_100"),
  stats6, "回合级球星进球贡献", "(G − xxG) / 100回合 · 2015/16", "每百进攻回合超额贡献", SOURCE_SB,
  "fig_supp03b_micro_stars_decomp_bar.png")

# 补充图 4：同场在场回合队友资源倾斜检验（英文名）
df_s4 <- tag_focus_and_extremes(sb_micro, "S_excess_100", "teammates_onpitch_S_excess_100",
                                names(STARS_SB_9), "player_name", label_map = STARS_SB_9,
                                top_k = AUTO_EXTREME_TOP_K, mode = "both_pos",
                                exclude_ext_vec = sb_ligue1_names)
cor_micro_conc <- cor.test(sb_micro$S_excess_100, sb_micro$teammates_onpitch_S_excess_100)

fig_s4 <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#64748B", linewidth = 0.45) +
  geom_smooth(data = sb_micro, aes(x = S_excess_100, y = teammates_onpitch_S_excess_100),
              method = "lm", formula = y ~ x, se = TRUE, color = "#334155", fill = "#CBD5E1", linewidth = 0.85, alpha = 0.35)
fig_s4 <- add_highlight_layers(fig_s4, df_s4, "S_excess_100", "teammates_onpitch_S_excess_100", nudge_box = 0.48) +
  labs(title = "回合级：个人 vs 同场队友",
    subtitle = sprintf("r = %.3f · 2015/16", unname(cor_micro_conc$estimate)),
    caption = SOURCE_SB,
    x = "个人超额射门 / 100回合", y = "同场其余进攻队友超额射门 / 100回合") +
  theme_book()
save_fig(fig_s4, "fig_supp04_micro_teammate_tilt.png")
