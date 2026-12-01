# ==============================================================================
# R/helpers.R —— 公共工具函数（目录初始化、ID 清洗、几何/位置映射、杂志风绘图工具）
# 仅依赖基础 R 及已安装的 data.table / dplyr / ggplot2 / ggrepel / scales / jsonlite
# ==============================================================================

ensure_project_dirs <- function() {
  for (d in c("cache", "output/tables", "output/figures")) {
    if (!dir.exists(d)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  }
}

# 统一默认球星名单（已按用户确认剔除瓦尔迪、孙兴慜、斯特林、哈弗茨、莫拉塔、穆勒、登贝莱、萨拉赫、劳塔罗）
DEFAULT_STARS_FBREF_13 <- c(
  "Erling Haaland", "Kylian Mbappé", "Lionel Messi", "Cristiano Ronaldo",
  "Robert Lewandowski", "Harry Kane", "Karim Benzema", "Luis Suárez",
  "Neymar", "Edinson Cavani", "Victor Osimhen", "Darwin Núñez", "Timo Werner"
)

DEFAULT_STARS_FBREF_9 <- c(
  "Lionel Messi", "Cristiano Ronaldo", "Robert Lewandowski", "Karim Benzema",
  "Luis Suárez", "Harry Kane", "Neymar", "Erling Haaland", "Kylian Mbappé"
)

DEFAULT_STARS_SB_11 <- c(
  "Cristiano Ronaldo dos Santos Aveiro" = "C. Ronaldo",
  "Lionel Andrés Messi Cuccittini"     = "L. Messi",
  "Luis Alberto Suárez Díaz"            = "L. Suárez",
  "Neymar da Silva Santos Junior"       = "Neymar",
  "Harry Kane"                          = "H. Kane",
  "Edinson Roberto Cavani Gómez"        = "E. Cavani",
  "Gonzalo Gerardo Higuaín"             = "G. Higuaín",
  "Sergio Leonel Agüero del Castillo"   = "S. Agüero",
  "Karim Benzema"                       = "K. Benzema",
  "Antoine Griezmann"                   = "A. Griezmann",
  "Zlatan Ibrahimović"                  = "Z. Ibrahimović"
)

DEFAULT_STARS_SB_6 <- c(
  "C. Ronaldo", "L. Messi", "L. Suárez", "Neymar", "K. Benzema", "H. Kane"
)

# 从 FBref 的 URL 或相对路径中提取 8 位唯一球员 ID（例如 "aeed5c06"）
extract_fbid <- function(url_vec) {
  out <- sub(".*/en/players/([^/]+)/.*", "\\1", as.character(url_vec))
  out[!grepl("/en/players/", as.character(url_vec), fixed = TRUE)] <- NA_character_
  out
}

# 去掉 "(pen)" 后缀并修剪空白
clean_player_name <- function(x) {
  trimws(sub("\\s*\\(pen\\)\\s*$", "", as.character(x)))
}

# 统一跨表（understat vs fbref_match_shooting vs fbref_big5_season）全部 165 支球队名称
SQUAD_ALIAS_MAP <- c(
  "AC Milan"                 = "Milan",
  "Arminia Bielefeld"        = "Arminia",
  "Bayer Leverkusen"         = "Leverkusen",
  "Borussia Dortmund"        = "Dortmund",
  "Borussia M.Gladbach"      = "Gladbach",
  "M'Gladbach"               = "Gladbach",
  "Mönchengladbach"          = "Gladbach",
  "Borussia Mönchengladbach" = "Gladbach",
  "Darmstadt"                = "Darmstadt 98",
  "Eintracht Frankfurt"      = "Eint Frankfurt",
  "FC Cologne"               = "Köln",
  "Fortuna Duesseldorf"      = "Düsseldorf",
  "Greuther Fuerth"          = "Greuther Fürth",
  "Hertha Berlin"            = "Hertha BSC",
  "Ingolstadt"               = "Ingolstadt 04",
  "Nuernberg"                = "Nürnberg",
  "Paderborn"                = "Paderborn 07",
  "RasenBallsport Leipzig"   = "RB Leipzig",
  "VfB Stuttgart"            = "Stuttgart",
  "Deportivo La Coruna"      = "La Coruña",
  "Real Betis"               = "Betis",
  "Real Valladolid"          = "Valladolid",
  "Evian Thonon Gaillard"    = "Evian",
  "GFC Ajaccio"              = "Gazélec Ajaccio",
  "Paris Saint Germain"      = "Paris S-G",
  "Cardiff"                  = "Cardiff City",
  "Hull"                     = "Hull City",
  "Ipswich"                  = "Ipswich Town",
  "Leeds"                    = "Leeds United",
  "Leicester"                = "Leicester City",
  "Luton"                    = "Luton Town",
  "Manchester United"        = "Manchester Utd",
  "Newcastle United"         = "Newcastle Utd",
  "Norwich"                  = "Norwich City",
  "Nottingham Forest"        = "Nott'ham Forest",
  "Queens Park Rangers"      = "QPR",
  "Sheffield United"         = "Sheffield Utd",
  "Stoke"                    = "Stoke City",
  "Swansea"                  = "Swansea City",
  "West Bromwich Albion"     = "West Brom",
  "Wolverhampton Wanderers"  = "Wolves",
  "Parma Calcio 1913"        = "Parma",
  "SPAL 2013"                = "SPAL",
  "Verona"                   = "Hellas Verona",
  "Alaves"                   = "Alavés",
  "Almeria"                  = "Almería",
  "Atletico Madrid"          = "Atlético Madrid",
  "Cadiz"                    = "Cádiz",
  "Cordoba"                  = "Córdoba",
  "Leganes"                  = "Leganés",
  "Malaga"                   = "Málaga",
  "Nimes"                    = "Nîmes",
  "Saint-Etienne"            = "Saint-Étienne",
  "Sporting Gijon"           = "Sporting Gijón",
  "FC Heidenheim"            = "Heidenheim",
  "SD Huesca"                = "Huesca",
  "SC Bastia"                = "Bastia"
)

normalize_squad <- function(x) {
  s <- trimws(as.character(x))
  hit <- s %in% names(SQUAD_ALIAS_MAP)
  s[hit] <- unname(SQUAD_ALIAS_MAP[s[hit]])
  s
}

# 基于 stringi 拉丁字母标准化，避免 Windows 中文区域 iconv 丢字
norm_player_ascii <- function(x) {
  s <- as.character(x)
  if (requireNamespace("stringi", quietly = TRUE)) {
    s <- stringi::stri_trans_general(s, "Latin-ASCII")
  }
  s <- tolower(gsub("[^a-z0-9 ]", " ", s))
  trimws(gsub("\\s+", " ", s))
}

# 将 FBref Age 字符串（如 "35-283" 或 "29"）解析为数值岁数
parse_fbref_age <- function(x) {
  s <- trimws(as.character(x))
  out <- rep(NA_real_, length(s))
  has_dash <- grepl("-", s, fixed = TRUE)
  out[!has_dash] <- suppressWarnings(as.numeric(s[!has_dash]))
  if (any(has_dash)) {
    pts <- strsplit(s[has_dash], "-", fixed = TRUE)
    out[has_dash] <- vapply(pts, function(p) {
      y <- suppressWarnings(as.numeric(p[1]))
      d <- suppressWarnings(as.numeric(p[2]))
      if (is.na(y)) NA_real_ else if (is.na(d)) y else y + d / 365.25
    }, numeric(1))
  }
  out
}

# Understat [0,1] Opta 标定坐标分段线性对齐到国际标准 105m x 68m 球场并计算几何距离与张角
understat_to_meters <- function(X, Y) {
  xc <- pmin(pmax(as.numeric(X), 0), 1)
  yc <- pmin(pmax(as.numeric(Y), 0), 1)
  x_m <- stats::approx(
    x = c(0, 0.50, 0.83, 0.885, 0.942, 1.00),
    y = c(0, 52.5, 88.5, 94.0,  99.5,  105.0),
    xout = xc, rule = 2
  )$y
  y_m <- stats::approx(
    x = c(0, 0.211, 0.368, 0.452, 0.500, 0.548, 0.632, 0.789, 1.00),
    y = c(0, 13.84, 24.84, 30.34, 34.00, 37.66, 43.16, 54.16, 68.00),
    xout = yc, rule = 2
  )$y
  geom <- calc_shot_geom(x_m, y_m, goal_x = 105, goal_y = 34, post_half_width = 3.66)
  list(x_m = x_m, y_m = y_m, dist_m = geom$dist, angle_rad = geom$angle)
}

# 纯基础 R 计算二分类 ROC-AUC（使用 numeric 防止整数溢出）与对数损失 Log-Loss
calc_auc_roc <- function(y, pred) {
  ok <- !is.na(y) & !is.na(pred)
  y <- as.numeric(y[ok]); pred <- as.numeric(pred[ok])
  n1 <- as.numeric(sum(y == 1))
  n0 <- as.numeric(sum(y == 0))
  if (n1 == 0 || n0 == 0) return(NA_real_)
  rk <- rank(pred, ties.method = "average")
  (sum(rk[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

safe_logloss <- function(y, pred, eps = 1e-12) {
  p <- pmin(pmax(as.numeric(pred), eps), 1 - eps)
  yy <- as.numeric(y)
  -mean(yy * log(p) + (1 - yy) * log(1 - p), na.rm = TRUE)
}

# 统一跨数据源的联赛名称
normalize_league <- function(x) {
  s <- trimws(gsub("_", " ", as.character(x)))
  s_low <- tolower(s)
  out <- s
  out[s_low %in% c("epl", "premier league", "english first division")] <- "Premier League"
  out[s_low %in% c("la liga", "laliga", "spanish first division")] <- "La Liga"
  out[s_low %in% c("serie a", "italian first division")] <- "Serie A"
  out[s_low %in% c("bundesliga", "1. bundesliga", "german first division")] <- "Bundesliga"
  out[s_low %in% c("ligue 1", "french first division")] <- "Ligue 1"
  out
}

# 将 FBref 位置标签归纳为 4 档（FW / FW_MF / MF / DF_GK）
assign_pos_group <- function(pos_vec) {
  p <- trimws(as.character(pos_vec))
  out <- rep("Other", length(p))
  out[p == "FW"] <- "FW"
  out[p %in% c("FW,MF", "MF,FW", "FW,DF", "DF,FW")] <- "FW_MF"
  out[p %in% c("MF", "MF,DF", "DF,MF")] <- "MF"
  out[p %in% c("DF", "GK", "DF,GK", "FW,GK")] <- "DF_GK"
  factor(out, levels = c("FW", "FW_MF", "MF", "DF_GK", "Other"))
}

# 将 StatsBomb 21 种细分位置归类为干净的 6 档战术角色
map_sb_role <- function(pos_vec) {
  p <- trimws(as.character(pos_vec))
  out <- rep("DF", length(p))
  out[p == "Goalkeeper"] <- "GK"
  out[p %in% c("Center Forward", "Left Center Forward", "Right Center Forward", "Secondary Striker")] <- "CF"
  out[p %in% c("Left Wing", "Right Wing", "Left Midfield", "Right Midfield",
               "Left Attacking Midfield", "Right Attacking Midfield")] <- "Winger"
  out[p %in% c("Center Attacking Midfield")] <- "CAM"
  out[grepl("Defensive Midfield|Center Midfield", p)] <- "CM_DM"
  factor(out, levels = c("CF", "Winger", "CAM", "CM_DM", "DF", "GK"))
}

# 根据球场坐标系计算射门距离与两门柱张角（弧度）
calc_shot_geom <- function(x, y, goal_x = 120, goal_y = 40, post_half_width = 4) {
  dx <- pmax(goal_x - x, 0.1)
  dy <- y - goal_y
  dist_goal <- sqrt(dx^2 + dy^2)

  w <- post_half_width
  d1_sq <- dx^2 + (dy - w)^2
  d2_sq <- dx^2 + (dy + w)^2
  cos_ang <- (d1_sq + d2_sq - (2 * w)^2) / (2 * sqrt(d1_sq * d2_sq))
  cos_ang <- pmin(pmax(cos_ang, -1), 1)
  angle_rad <- acos(cos_ang)

  list(dist = dist_goal, angle = angle_rad)
}

# 判断两个离散坐标中哪些属于“指定球星”及自动识别“正向极值点（非球星突出点）”
tag_focus_and_extremes <- function(dt, x_col, y_col, focus_vec,
                                   name_col = "Player", label_map = NULL,
                                   top_k = 2L, mode = c("both_pos", "x_pos", "y_pos", "total_pos")) {
  mode <- match.arg(mode)
  out <- data.table::copy(dt)
  xv <- as.numeric(out[[x_col]])
  yv <- as.numeric(out[[y_col]])
  nm <- as.character(out[[name_col]])

  is_star <- nm %in% focus_vec
  cand <- which(!is_star & !is.na(xv) & !is.na(yv))

  ext_idx <- integer(0)
  if (length(cand) > 0L) {
    sd_x <- stats::sd(xv, na.rm = TRUE); if (is.na(sd_x) || sd_x < 1e-9) sd_x <- 1
    sd_y <- stats::sd(yv, na.rm = TRUE); if (is.na(sd_y) || sd_y < 1e-9) sd_y <- 1
    z_sum <- (xv - mean(xv, na.rm = TRUE)) / sd_x + (yv - mean(yv, na.rm = TRUE)) / sd_y

    pick_top <- function(idx, score_vec, k, require_pos = TRUE) {
      if (length(idx) == 0L || k <= 0L) return(integer(0))
      sc <- score_vec[idx]
      if (require_pos) idx <- idx[sc > 0]
      if (length(idx) == 0L) return(integer(0))
      ord <- idx[order(-score_vec[idx])]
      ord[seq_len(min(k, length(ord)))]
    }

    if (mode == "both_pos") {
      tx <- pick_top(cand, xv, top_k, TRUE)
      ty <- pick_top(cand, yv, top_k, TRUE)
      ts <- pick_top(cand, z_sum, 1L, TRUE)
      ext_idx <- unique(c(tx, ty, ts))
    } else if (mode == "x_pos") {
      tx <- pick_top(cand, xv, top_k, TRUE)
      ext_idx <- unique(tx)
    } else if (mode == "y_pos") {
      ty <- pick_top(cand, yv, top_k, TRUE)
      ext_idx <- unique(ty)
    } else {
      ts <- pick_top(cand, z_sum, top_k, TRUE)
      ext_idx <- unique(ts)
    }
  }

  tier <- rep("背景总体", nrow(out))
  tier[ext_idx] <- "正向极值（自动标出）"
  tier[is_star] <- "指定球星"
  out[, point_tier := factor(tier, levels = c("背景总体", "正向极值（自动标出）", "指定球星"))]

  lbl <- rep(NA_character_, nrow(out))
  show_idx <- which(tier != "背景总体")
  if (!is.null(label_map)) {
    mapped <- unname(label_map[nm[show_idx]])
    # 未在自定义简称表中的极值球员，自动缩写过长复姓，避免遮挡画布
    auto_short <- vapply(nm[show_idx], function(s) {
      if (nchar(s) <= 22L) return(s)
      pts <- strsplit(s, "\\s+")[[1]]
      if (length(pts) >= 3L) paste(pts[1], pts[3]) else paste0(substr(pts[1], 1L, 1L), ". ", pts[length(pts)])
    }, character(1))
    lbl[show_idx] <- ifelse(!is.na(mapped) & nzchar(mapped), mapped, auto_short)
  } else {
    lbl[show_idx] <- nm[show_idx]
  }
  out[, plot_label := lbl]
  out[order(point_tier)]
}

# 统一高分杂志风调色板与 Windows 微软雅黑字体注册
PAL_STAR    <- "#C92A2A"  # 指定球星：深赤红
PAL_EXTREME <- "#087F5B"  # 正向极值：祖母绿
PAL_BG      <- "#B8C2CC"  # 背景灰点
PAL_OFF     <- "#1B9E77"  # 无球端：青绿
PAL_ON      <- "#2B6CB0"  # 有球端：钴蓝
PAL_EFF     <- "#D97706"  # 射门效率：琥珀金

if (.Platform$OS.type == "windows") {
  try(grDevices::windowsFonts(CN_FONT = grDevices::windowsFont("Microsoft YaHei")), silent = TRUE)
}
CN_FONT_FAMILY <- if ("CN_FONT" %in% names(grDevices::windowsFonts())) "CN_FONT" else ""

theme_book <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size, base_family = CN_FONT_FAMILY) +
    ggplot2::theme(
      plot.background  = ggplot2::element_rect(fill = "#FFFFFF", color = NA),
      panel.background = ggplot2::element_rect(fill = "#FAFBFD", color = NA),
      panel.grid.major = ggplot2::element_line(color = "#E5E9F0", linewidth = 0.45),
      panel.grid.minor = ggplot2::element_blank(),
      plot.title       = ggplot2::element_text(face = "bold", size = base_size + 2.5,
                                               color = "#1E293B", margin = ggplot2::margin(b = 4)),
      plot.subtitle    = ggplot2::element_text(color = "#475569", size = base_size - 0.8,
                                               margin = ggplot2::margin(b = 10)),
      plot.caption     = ggplot2::element_text(color = "#64748B", size = base_size - 2,
                                               margin = ggplot2::margin(t = 8)),
      axis.title       = ggplot2::element_text(color = "#334155", size = base_size - 0.5, face = "bold"),
      axis.text        = ggplot2::element_text(color = "#475569", size = base_size - 1.2),
      strip.text       = ggplot2::element_text(face = "bold", color = "#1E293B", size = base_size),
      legend.title     = ggplot2::element_text(face = "bold", color = "#334155", size = base_size - 0.5),
      legend.text      = ggplot2::element_text(color = "#334155", size = base_size - 1),
      plot.margin      = ggplot2::margin(t = 12, r = 14, b = 10, l = 12)
    )
}

# 标准保存高清 PNG（默认 220 dpi）
save_cn_png <- function(plot_obj, path, width = 10.6, height = 6.5, dpi = 220) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  grDevices::png(filename = path, width = width, height = height, units = "in", res = dpi, type = "windows")
  on.exit(grDevices::dev.off(), add = TRUE)
  print(plot_obj)
}

# 使用 base grid 拼装双联图，不依赖 patchwork/gridExtra
save_cn_png_pair <- function(p1, p2, path, width = 14.4, height = 6.4, dpi = 220,
                             widths = c(1, 1), main_title = NULL, main_subtitle = NULL) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  grDevices::png(filename = path, width = width, height = height, units = "in", res = dpi, type = "windows")
  on.exit(grDevices::dev.off(), add = TRUE)

  grid::grid.newpage()
  grid::grid.rect(gp = grid::gpar(fill = "#FFFFFF", col = NA))

  has_hdr <- !is.null(main_title) && nzchar(main_title)
  hdr_lines <- if (has_hdr && !is.null(main_subtitle) && nzchar(main_subtitle)) 3.4 else if (has_hdr) 2.2 else 0

  if (has_hdr) {
    root_lay <- grid::grid.layout(
      nrow = 2, ncol = 1,
      heights = grid::unit(c(hdr_lines, 1), c("lines", "null"))
    )
    grid::pushViewport(grid::viewport(layout = root_lay))
    grid::pushViewport(grid::viewport(layout.pos.row = 1, layout.pos.col = 1))
    grid::grid.text(
      main_title,
      x = grid::unit(0.015, "npc"), y = grid::unit(if (hdr_lines > 3) 0.68 else 0.5, "npc"),
      just = "left",
      gp = grid::gpar(fontfamily = CN_FONT_FAMILY, fontface = "bold", fontsize = 14.5, col = "#1E293B")
    )
    if (!is.null(main_subtitle) && nzchar(main_subtitle)) {
      grid::grid.text(
        main_subtitle,
        x = grid::unit(0.015, "npc"), y = grid::unit(0.24, "npc"),
        just = "left",
        gp = grid::gpar(fontfamily = CN_FONT_FAMILY, fontsize = 10.2, col = "#475569")
      )
    }
    grid::popViewport()
    grid::pushViewport(grid::viewport(layout.pos.row = 2, layout.pos.col = 1))
  }

  sub_lay <- grid::grid.layout(nrow = 1, ncol = 2, widths = grid::unit(widths, "null"))
  grid::pushViewport(grid::viewport(layout = sub_lay))

  grid::pushViewport(grid::viewport(layout.pos.row = 1, layout.pos.col = 1))
  print(p1, newpage = FALSE)
  grid::popViewport()

  grid::pushViewport(grid::viewport(layout.pos.row = 1, layout.pos.col = 2))
  print(p2, newpage = FALSE)
  grid::popViewport()

  grid::popViewport()
  if (has_hdr) {
    grid::popViewport()
    grid::popViewport()
  }
}

# 生成散点图通用的“指定球星 + 自动标出正向极值点”美学图层
add_highlight_layers <- function(p, df_labeled, x_col, y_col, nudge_box = 0.50) {
  d <- data.table::copy(df_labeled)
  d[, .px := as.numeric(get(x_col))]
  d[, .py := as.numeric(get(y_col))]
  df_bg  <- d[point_tier == "背景总体"]
  df_ext <- d[point_tier == "正向极值（自动标出）"]
  df_str <- d[point_tier == "指定球星"]
  df_lbl <- d[!is.na(plot_label)]

  p +
    ggplot2::geom_point(
      data = df_bg,
      ggplot2::aes(x = .px, y = .py, color = point_tier, shape = point_tier),
      alpha = 0.40, size = 1.45
    ) +
    ggplot2::geom_point(
      data = df_ext, ggplot2::aes(x = .px, y = .py),
      shape = 18, color = "#0F172A", size = 4.3, show.legend = FALSE
    ) +
    ggplot2::geom_point(
      data = df_ext,
      ggplot2::aes(x = .px, y = .py, color = point_tier, shape = point_tier),
      size = 3.3, alpha = 0.96
    ) +
    ggplot2::geom_point(
      data = df_str, ggplot2::aes(x = .px, y = .py),
      shape = 19, color = "#0F172A", size = 4.0, show.legend = FALSE
    ) +
    ggplot2::geom_point(
      data = df_str,
      ggplot2::aes(x = .px, y = .py, color = point_tier, shape = point_tier),
      size = 3.0, alpha = 0.96
    ) +
    ggrepel::geom_label_repel(
      data = df_lbl,
      ggplot2::aes(x = .px, y = .py, label = plot_label, color = point_tier),
      family = CN_FONT_FAMILY, size = 2.85, fontface = "bold",
      fill = "#FFFFFFDC", label.size = NA, label.padding = grid::unit(0.10, "lines"),
      box.padding = nudge_box, point.padding = 0.28, min.segment.length = 0,
      segment.color = "#475569", segment.size = 0.42, force = 5.5, force_pull = 0.45,
      max.iter = 20000, max.overlaps = Inf, seed = 42, show.legend = FALSE
    ) +
    ggplot2::scale_color_manual(
      name = "样本层级",
      values = c("背景总体" = PAL_BG, "正向极值（自动标出）" = PAL_EXTREME, "指定球星" = PAL_STAR),
      drop = FALSE
    ) +
    ggplot2::scale_shape_manual(
      name = "样本层级",
      values = c("背景总体" = 16, "正向极值（自动标出）" = 18, "指定球星" = 19),
      drop = FALSE
    )
}
