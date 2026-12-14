# From the repository root: Rscript course_report/render_reports.R
# In RStudio: source("course_report/render_reports.R"); render_reports()

read_results <- function(name) {
  read.csv(file.path("..", "output", "tables", paste0(name, ".csv")),
           fileEncoding = "UTF-8", check.names = FALSE)
}

read_cache <- function(name) readRDS(file.path("..", "cache", paste0(name, ".rds")))
fmt <- function(x, digits = 2L) formatC(x, digits = digits, format = "f")
p_tex <- function(x) {
  parts <- strsplit(formatC(x, digits = 1, format = "e"), "e", fixed = TRUE)[[1L]]
  sprintf("$%s \\times 10^{%d}$", parts[1L], as.integer(parts[2L]))
}

report_table <- function(data, caption, columns = names(data), align = NULL,
                         fontsize = "\\small", escape = TRUE, note = NULL, zh = FALSE) {
  tab <- as.character(knitr::kable(data, format = "latex", booktabs = TRUE,
                                   row.names = FALSE, col.names = columns, align = align,
                                   escape = escape))
  cat("\n\n\\begin{table}[!htbp]\n\\centering\n\\setlength{\\tabcolsep}{5pt}\n",
      "\\begin{threeparttable}\n",
      sprintf("\\caption{%s}\n", caption),
      fontsize, "\n", tab, "\n", sep = "")
  if (!is.null(note) && nzchar(note)) {
    label <- if (zh) "{\\sffamily\\bfseries 注：}" else "{\\itshape Note.}"
    cat("\\begin{tablenotes}[flushleft]\n",
        "\\vspace{2pt}\\footnotesize\\setstretch{1.12}\\color{black!75}\n",
        "\\item ", label, " ", note, "\n",
        "\\end{tablenotes}\n", sep = "")
  }
  cat("\\end{threeparttable}\n\\end{table}\n\n")
}

figure_path <- function(id, language, diagnostic = FALSE) {
  folder <- file.path("..", "output", "figures")
  if (diagnostic) folder <- file.path(folder, "diagnostics")
  if (!diagnostic && language == "en") folder <- file.path(folder, "en")
  found <- Sys.glob(file.path(folder, paste0(id, "_*.png")))
  if (length(found) != 1L) stop("Expected one figure for ", id, " in ", folder)
  gsub("\\\\", "/", found)
}

report_figure <- function(id, caption, language, width = .85, legend = NULL) {
  diagnostic <- startsWith(id, "diag")
  graphic <- figure_path(id, language, diagnostic)
  cat("\n\n\\begin{figure}[!htbp]\n\\centering\n",
      sprintf("\\includegraphics[width=%.3f\\linewidth]{%s}\n", width, graphic),
      sprintf("\\caption{%s}\n", caption), sep = "")
  if (!is.null(legend)) cat("{\\footnotesize\\itshape ", legend, "\\par}\n", sep = "")
  cat("\\end{figure}\n\n")
}

report_distributions <- function(caption, language) {
  files <- vapply(paste0("fig08", letters[6:9]), figure_path, "", language = language)
  panels <- sprintf("\\includegraphics[width=.488\\linewidth]{%s}", files)
  cat("\n\n\\begin{figure}[!htbp]\n\\centering\n",
      paste(panels[1:2], collapse = "\\hfill\n"), "\\par\\smallskip\n",
      paste(panels[3:4], collapse = "\\hfill\n"), "\n",
      sprintf("\\caption{%s}\n", caption), "\\end{figure}\n\n", sep = "")
}

report_data <- function() {
  stars <- read_results("06a_main10yr_stars_career_compare")
  stars <- subset(stars, !Player %in% c("Darwin Núñez", "Timo Werner", "Victor Osimhen"))
  stopifnot(nrow(stars) == 8L)
  shots <- read_cache("understat_shots_with_myxg")
  raw <- read_cache("understat_shots_clean")
  minutes <- read_cache("unified_11yr_panel")
  ids <- unique(as.data.frame(read_cache("us_fbref_player_map"))[c("player_fbid", "player_id")])
  raw <- raw[raw$Season_End_Year %in% 2015:2024, ]
  minutes <- minutes[minutes$Season_End_Year %in% 2015:2024, ]
  baseline <- lapply(seq_len(nrow(stars)), function(i) {
    fbid <- stars$player_fbid[i]
    us_id <- ids$player_id[ids$player_fbid == fbid & !is.na(ids$player_fbid)]
    stopifnot(length(us_id) == 1L)
    m90 <- sum(minutes$Min_Playing[minutes$player_fbid %in% fbid]) / 90
    goals <- raw$player_id == us_id & raw$is_goal & !raw$is_own_goal
    penalties <- sum(goals & raw$is_pen)
    free_kicks <- sum(goals & raw$is_dfk)
    shot_rows <- shots$player_id == us_id
    np <- sum(shots$y_goal[shot_rows])
    total <- sum(goals)
    stopifnot(total == np + penalties + free_kicks)
    data.frame(Player = stars$Player[i], M90 = m90, Total = total,
               PK = penalties, DFK = free_kicks, NP = np, NP90 = np / m90,
               Shots = sum(shot_rows), Conversion = np / sum(shot_rows))
  })
  baseline <- do.call(rbind, baseline)
  baseline <- baseline[order(-baseline$NP90), ]

  panel <- read_results("02_main10yr_player_decomposition")
  panel$xG <- panel$xG_off + panel$xG_on
  totals <- function(groups) {
    grouped <- aggregate(panel[c("G_np_shot", "xG")], panel[groups], sum)
    c(n = nrow(grouped), r2 = cor(grouped$G_np_shot, grouped$xG)^2)
  }
  r2 <- rbind(stint = totals(c("player_fbid", "Season_End_Year", "Squad_clean")),
              season = totals(c("player_fbid", "Season_End_Year")),
              career = totals("player_fbid"))

  # Reproduce the randomized quantile residuals shown in diag06.
  set.seed(2026)
  p <- pmin(pmax(shots$my_xg, 1e-12), 1 - 1e-12)
  scored <- shots$y_goal == 1L
  u <- runif(length(p), ifelse(scored, 1 - p, 0), ifelse(scored, 1, 1 - p))
  ds <- qnorm(pmin(pmax(u, 1e-12), 1 - 1e-12))
  ds_ks <- unname(suppressWarnings(ks.test(ds, "pnorm"))$statistic)

  list(baseline = baseline, r2 = r2, ds_ks = ds_ks,
       peers = read_results("06e_main10yr_messi_ronaldo_zscores"),
       ppml = read_results("09a_ppml_oof_diagnostics"),
       xg_source = subset(read_results("09b_ppml_xg_source_corr"), metric == "net_contrib_90"),
       selection = read_results("01c_myxg_model_selection"),
       assumptions = read_results("09g_myxg_full_assumptions"),
       validation = read_results("04_validation_summary"),
       ronaldo = subset(read_results("01h_myxg_vs_commercial_players"), player_id == 2371))
}

baseline_table <- function(data, zh, note = NULL) {
  x <- data$baseline
  if (zh) x$Player <- c("哈兰德", "莱万多夫斯基", "苏亚雷斯", "C罗",
                         "梅西", "凯恩", "本泽马", "内马尔")[
                           match(x$Player, c("Erling Haaland", "Robert Lewandowski",
                                 "Luis Suárez", "Cristiano Ronaldo", "Lionel Messi",
                                 "Harry Kane", "Karim Benzema", "Neymar"))]
  x$M90 <- fmt(x$M90, 1)
  x$NP90 <- fmt(x$NP90)
  x$Conversion <- paste0(fmt(100 * x$Conversion, 1), "\\%")
  columns <- c(if (zh) "球员" else "Player", "$M_{90}$",
               if (zh) "总进球" else "Total G", "PK", "DFK", "$G_{\\mathrm{np}}$",
               "npG/90", if (zh) "射门" else "Shots", "ConvRate")
  report_table(x, if (zh) "八位球员的十季基础数据（所有出场）"
                  else "Ten-season totals for eight featured players (all appearances)",
               columns, "lrrrrrrrr", escape = FALSE, note = note, zh = zh)
}

peer_table <- function(data, zh, note = NULL) {
  x <- data$peers
  metrics <- c("net_goal_contrib_90", "off_total_90", "on_total_90", "eff_total_90")
  groups <- c("front3_100", "front3_100", "front3_30", "all_100", "all_30")
  weighting <- c("unweighted", "mins_weighted", rep("unweighted", 3))
  names <- if (zh) c("锋线 100+", "锋线 100+，按分钟加权", "锋线 30+", "全位置 100+", "全位置 30+")
           else c("Front three, 100+", "Front three, 100+, weighted",
                  "Front three, 30+", "All roles, 100+", "All roles, 30+")
  rows <- lapply(seq_along(groups), function(i) {
    pool <- x[x$pool_id == groups[i] & x$weighting == weighting[i], ]
    scores <- vapply(metrics, function(key) {
      item <- pool[pool$metric == key, ]
      pair <- item$z_score[match(c("Cristiano Ronaldo", "Lionel Messi"), item$Player)]
      paste(fmt(pair), collapse = " / ")
    }, "")
    c(names[i], unique(pool$n_pool), unname(scores))
  })
  report_table(do.call(rbind, rows),
               if (zh) "同侪定义敏感性：标准分（C罗 / 梅西）"
               else "Peer-pool sensitivity of z-scores (Ronaldo / Messi)",
               if (zh) c("同侪组", "$n$", "净贡献", "无球创造", "有球创造", "终结效率")
               else c("Peer pool", "$n$", "Net", "Off-ball", "On-ball", "Finishing"),
               "lrrrrr", escape = FALSE, note = note, zh = zh)
}

ppml_table <- function(data, zh, note = NULL) {
  x <- data$ppml[match(c("xxG_off", "xxG_on", "xShots_off", "xShots_on"),
                       sub("_90 .*", "", data$ppml$target)), ]
  targets <- c("$\\mathrm{xxG}_{\\mathrm{off}}$", "$\\mathrm{xxG}_{\\mathrm{on}}$",
               "$\\mathrm{xShots}_{\\mathrm{off}}$", "$\\mathrm{xShots}_{\\mathrm{on}}$")
  out <- data.frame(targets, fmt(x$match_w_oof_r2, 3), fmt(x$season_w_oof_r2, 3),
                    fmt(x$match_w_oof_rmse, 3), fmt(x$season_w_oof_rmse, 3),
                    fmt(x$sum_pred_over_obs, 4), fmt(x$dispersion_phi, 3),
                    fmt(x$max_gvif_adj), fmt(x$max_hat, 5), fmt(x$max_cooks_d, 5))
  columns <- if (zh)
    c("目标", "\\shortstack{单场\\\\$R^2$}", "\\shortstack{赛季\\\\$R^2$}",
      "\\shortstack{单场\\\\RMSE}", "\\shortstack{赛季\\\\RMSE}",
      "\\shortstack{总量\\\\比值}", "$\\phi$", "\\shortstack{最大\\\\GVIF}",
      "\\shortstack{最大\\\\杠杆值}", "\\shortstack{最大\\\\Cook's $D$}")
  else
    c("Target", "\\shortstack{Match\\\\$R^2$}", "\\shortstack{Season\\\\$R^2$}",
      "\\shortstack{Match\\\\RMSE}", "\\shortstack{Season\\\\RMSE}",
      "\\shortstack{Sum\\\\ratio}", "$\\phi$", "\\shortstack{Max adj.\\\\GVIF}",
      "\\shortstack{Max\\\\leverage}", "\\shortstack{Max\\\\Cook's $D$}")
  report_table(out, if (zh) "四个 PPML 基准的折外表现及拟合诊断"
                    else "Out-of-fold performance and fit diagnostics for the four PPML baselines",
               columns, "lrrrrrrrrr", "\\footnotesize", FALSE, note = note, zh = zh)
}

diagnostic_value <- function(data, scope, block, metric) {
  x <- data$assumptions
  value <- x$metric_value[x$model_scope == scope & x$check_block == block & x$metric_name == metric]
  stopifnot(length(value) == 1L)
  value
}

myxg_table <- function(data, zh, note = NULL) {
  x <- data$selection
  diagnostics <- expand.grid(scope = c("My_xG_M2_Linear", "My_xG_M5_Main"),
                             metric = c("gamma2_p", "share_within_2se"))
  values <- mapply(function(scope, metric) {
    block <- if (metric == "gamma2_p") "Pregibon_Link_Test" else "Gelman_Hill_PredProb"
    diagnostic_value(data, scope, block, metric)
  }, diagnostics$scope, diagnostics$metric)
  m <- sub("_.*", "", x$model_id)
  tested <- m %in% c("M2", "M5")
  link <- bins <- rep("\\textemdash{}", length(m))
  link[tested] <- c(p_tex(values[1]), fmt(values[2], 3))
  bins[tested] <- paste0(fmt(100 * values[3:4], 1), "\\%")
  out <- data.frame(m, fmt(x$oof_logloss, 4), fmt(x$oof_brier, 4), fmt(x$oof_auc, 4),
                    format(round(x$full_bic), big.mark = ",", trim = TRUE),
                    fmt(x$oof_calib_ratio, 6), link, bins)
  report_table(out, if (zh) "My\\_xG 模型选择与关键残差检验"
                    else "My\\_xG model selection and targeted residual checks",
               c(if (zh) "模型" else "Model", "Log loss", "Brier", "AUC", "BIC",
                 if (zh) "校准比" else "Calib. ratio", "Link $p$",
                 if (zh) "分箱带内" else "Bins in band"), "lrrrrrrr",
               escape = FALSE, note = note, zh = zh)
}

validation_table <- function(data, zh, note = NULL) {
  v <- data$validation
  main <- v[startsWith(v$section, "4A") & grepl("Understat", v$section), ]
  micro <- v[startsWith(v$section, "4A") & grepl("StatsBomb", v$section), ]
  repeatability <- v[endsWith(v$section, "_All_Consec"), ]
  transfers <- v[endsWith(v$item, "~ delta_team_PPM"), ]
  variants <- function(rows, keys) rows[match(keys, rows$item), ]
  repeatability <- variants(repeatability, c("vol_total_90", "eff_total_90"))
  transfers <- variants(transfers, c("xG_total_90 ~ delta_team_PPM", "vol_total_90 ~ delta_team_PPM"))
  n <- function(x) paste(unique(format(x$n, big.mark = ",", trim = TRUE)), collapse = " / ")
  shares <- function(x) paste(paste0(fmt(100 * x$stat_a, 1), "\\%"), collapse = " / ")
  slopes <- function(i) paste0(sprintf("%+.4f", transfers$stat_a[i]), " ($p=",
                               if (i == 1L) gsub("\\$", "", p_tex(transfers$p_value[i])) else fmt(transfers$p_value[i]),
                               "$)")
  out <- rbind(
    c(if (zh) "方差：主分析，每 90 分钟" else "Variance: main, per 90", n(main),
      shares(main), if (zh) "无球 / 有球 / 终结" else "Off / On / Finishing"),
    c(if (zh) "方差：StatsBomb，每 100 回合" else "Variance: StatsBomb, per 100 possessions", n(micro),
      shares(micro), if (zh) "无球 / 有球 / 终结" else "Off / On / Finishing"),
    c(if (zh) "跨季重复性，Pearson $r$" else "Adjacent seasons, Pearson $r$", n(repeatability),
      paste(fmt(repeatability$stat_a, 3), collapse = " / "),
      if (zh) "创造 / 终结" else "Creation / Finishing"),
    c(if (zh) "转会斜率：原始 xG/90" else "Transfer slope: raw xG/90", n(transfers),
      slopes(1L), if (zh) "每场积分变化" else "Points per match"),
    c(if (zh) "转会斜率：创造差值/90" else "Transfer slope: excess creation/90", n(transfers),
      slopes(2L), if (zh) "每场积分变化" else "Points per match"))
  report_table(out, if (zh) "方差分解、跨季重复性与转会检验"
                    else "Variance contributions, repeatability and the transfer check",
               if (zh) c("检验", "$n$", "结果", "分量或解释变量")
               else c("Check", "$n$", "Estimate", "Terms or covariate"),
               "lrrl", "\\footnotesize", FALSE, note = note, zh = zh)
}

check_latex_log <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  page_line <- grep("^Output written on .* \\([0-9]+ pages?\\)", lines, value = TRUE)
  if (length(page_line) != 1L) stop("Could not verify the page count from ", path)
  pages <- as.integer(sub("^.* \\(([0-9]+) pages?\\).*$", "\\1", page_line))
  if (pages > 16L) stop(path, " reports ", pages, " pages, exceeding the 16-page limit.")
  hboxes <- grep("^Overfull .*hbox.*pt too wide", lines, value = TRUE)
  widths <- as.numeric(sub("^.*\\(([0-9.]+)pt too wide\\).*$", "\\1", hboxes))
  if (any(widths > 10)) stop("Overfull box above 10 pt in ", path)
  unresolved <- grepl("Missing character:|There were undefined references|Reference .* undefined", lines)
  if (any(unresolved)) stop("Missing glyphs or references in ", path)
  pages
}

render_reports <- function(report_dir = "course_report") {
  report_dir <- normalizePath(report_dir, winslash = "/", mustWork = TRUE)
  # A non-Windows locale inherited by the CLI can hide libraries in Unicode paths.
  if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
    Sys.setlocale("LC_CTYPE", ".UTF-8")
    user_library <- file.path(Sys.getenv("LOCALAPPDATA"), "R", "win-library",
                              paste(R.version$major, sub("\\..*$", "", R.version$minor), sep = "."))
    .libPaths(c(user_library, .libPaths()))
  }
  if (!nzchar(Sys.getenv("RSTUDIO_PANDOC"))) Sys.setenv(RSTUDIO_PANDOC = "D:/anaconda/Scripts")
  miktex_bin <- file.path(Sys.getenv("LOCALAPPDATA"), "Programs", "MiKTeX", "miktex", "bin", "x64")
  if (file.exists(file.path(miktex_bin, "xelatex.exe"))) {
    Sys.setenv(PATH = paste(miktex_bin, Sys.getenv("PATH"), sep = .Platform$path.sep))
  }
  stopifnot(rmarkdown::pandoc_available(), nzchar(Sys.which("xelatex")))
  old_directory <- setwd(report_dir)
  on.exit(setwd(old_directory), add = TRUE)
  old_options <- options(tinytex.clean = FALSE, tinytex.compile.min_times = 2L)
  on.exit(options(old_options), add = TRUE)
  for (language in c("zh", "en")) {
    stem <- paste0("striker_report_", language)
    rmarkdown::render(paste0(stem, ".Rmd"),
                      output_options = list(keep_tex = TRUE),
                      envir = new.env(parent = globalenv()), encoding = "UTF-8")
    pages <- check_latex_log(paste0(stem, ".log"))
    message(stem, " passed LaTeX checks (", pages, " pages).")
    intermediates <- paste0(stem, c(".aux", ".log", ".out", ".toc", ".tex", ".xdv",
                                   ".fls", ".fdb_latexmk", ".synctex.gz"))
    file.remove(intermediates[file.exists(intermediates)])
  }
}

if (sys.nframe() == 0L) {
  script_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  render_reports(dirname(sub("^--file=", "", script_arg[[1L]])))
}
