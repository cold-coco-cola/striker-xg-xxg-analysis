# ==============================================================================
# R/helpers.R —— 公共工具函数（目录初始化、ID 清洗、几何/位置映射、杂志风绘图工具）
# 仅依赖基础 R 及已安装的 data.table / dplyr / ggplot2 / ggrepel / scales / jsonlite
# ==============================================================================

ensure_project_dirs <- function() {
  for (d in c("cache", "output/tables", "output/figures")) {
    if (!dir.exists(d)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  }
}

# 10 季关注球星与核心对照球星
DEFAULT_STARS_FBREF_8 <- c(
  "Lionel Messi", "Cristiano Ronaldo", "Robert Lewandowski", "Karim Benzema",
  "Luis Suárez", "Harry Kane", "Neymar", "Erling Haaland"
)
DEFAULT_STARS_FBREF_11 <- DEFAULT_STARS_FBREF_8
DEFAULT_STARS_FBREF_13 <- DEFAULT_STARS_FBREF_8

DEFAULT_STARS_SB_9 <- c(
  "Cristiano Ronaldo dos Santos Aveiro" = "C. Ronaldo",
  "Lionel Andrés Messi Cuccittini"     = "L. Messi",
  "Luis Alberto Suárez Díaz"            = "L. Suárez",
  "Neymar da Silva Santos Junior"       = "Neymar",
  "Harry Kane"                          = "H. Kane",
  "Gonzalo Gerardo Higuaín"             = "G. Higuaín",
  "Sergio Leonel Agüero del Castillo"   = "S. Agüero",
  "Karim Benzema"                       = "K. Benzema",
  "Antoine Griezmann"                   = "A. Griezmann"
)
DEFAULT_STARS_SB_11 <- DEFAULT_STARS_SB_9

DEFAULT_SPECIAL_STARS <- c(
  "Lionel Messi", "Cristiano Ronaldo", "Robert Lewandowski",
  "Lionel Andrés Messi Cuccittini", "Cristiano Ronaldo dos Santos Aveiro"
)

DEFAULT_STARS_SB_6 <- c(
  "C. Ronaldo", "L. Messi", "L. Suárez", "Neymar", "K. Benzema", "H. Kane"
)

DEFAULT_FAMOUS_EXTREMES <- c(
  "Antoine Griezmann", "Son Heung-min", "Son Heung-Min", "Heung-Min Son",
  "Arjen Robben", "Sergio Agüero", "Sergio Leonel Agüero del Castillo",
  "Mohamed Salah", "Gareth Bale", "Gareth Frank Bale", "Miroslav Klose", "Lautaro Martínez"
)

# 这些球员保留为背景点，在极值排名前排除。
EXTREME_EXCLUDED_PLAYERS <- c(
  "Kylian Mbappé", "Kylian Mbappé Lottin",
  "Edinson Cavani", "Edinson Roberto Cavani Gómez", "E. Cavani",
  "Zlatan Ibrahimović", "Z. Ibrahimović",
  "Victor Osimhen", "Timo Werner"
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

# Fox–Monette 项级 GVIF，按设计矩阵的项编号保留因子与交互项的整块系数。
calc_term_gvif <- function(model) {
  assignment <- attr(stats::model.matrix(model), "assign")
  term_ids <- unique(assignment[assignment > 0L])
  keep <- assignment > 0L
  stopifnot(model$rank == length(assignment), all(is.finite(stats::coef(model))))

  R <- stats::cov2cor(stats::vcov(model)[keep, keep, drop = FALSE])
  logdet <- function(x) {
    if (nrow(x) == 0L) return(0)
    2 * sum(log(diag(chol(x))))
  }
  logdet_full <- logdet(R)
  term_labels <- attr(stats::terms(model), "term.labels")
  data.table::rbindlist(lapply(term_ids, function(id) {
    block <- assignment[keep] == id
    df <- sum(block)
    log_gvif <- logdet(R[block, block, drop = FALSE]) +
      logdet(R[!block, !block, drop = FALSE]) - logdet_full
    data.table::data.table(
      term_group = term_labels[id],
      term_df = df,
      gvif_adj = exp(max(0, log_gvif) / (2 * df))
    )
  }))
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

# 从当前绘图样本中识别法甲出场时间或射门占比过半的球员。
ligue1_majority_ids <- function(dt, id_col, league_col, weight_col = NULL) {
  league <- normalize_league(dt[[league_col]])
  weight <- if (is.null(weight_col)) rep(1, nrow(dt)) else dt[[weight_col]]
  shares <- data.table::data.table(
    player_id = dt[[id_col]], weight = weight, in_ligue1 = league %in% "Ligue 1"
  )[, .(ligue1_share = sum(weight[in_ligue1], na.rm = TRUE) / sum(weight, na.rm = TRUE)),
    by = player_id]
  shares[ligue1_share > 0.5 & !is.na(player_id), player_id]
}

# 预先标记指定的代表极值，其余极值按正向排名与白名单筛选。
tag_focus_and_extremes <- function(dt, x_col, y_col, focus_vec,
                                   name_col = "Player", label_map = NULL,
                                   top_k = 2L, mode = c("both_pos", "x_pos", "y_pos", "total_pos"),
                                   ext_whitelist = DEFAULT_FAMOUS_EXTREMES, exclude_ext_vec = NULL,
                                   special_vec = DEFAULT_SPECIAL_STARS, special_label = NULL,
                                   always_green_vec = c("Darwin Núñez")) {
  mode <- match.arg(mode)
  out <- data.table::copy(dt)
  xv <- as.numeric(out[[x_col]])
  yv <- as.numeric(out[[y_col]])
  nm <- as.character(out[[name_col]])
  nm_key <- norm_player_ascii(tolower(nm))

  is_excluded <- nm_key %in% norm_player_ascii(tolower(c(EXTREME_EXCLUDED_PLAYERS, exclude_ext_vec)))
  is_always_green <- nm_key %in% norm_player_ascii(tolower(always_green_vec))
  is_focus <- nm %in% focus_vec & !is_always_green
  is_special <- is_focus & is.finite(xv) & is.finite(yv) &
    nm_key %in% norm_player_ascii(tolower(special_vec))
  is_star <- is_focus & (!is_excluded | nm_key %in% c("neymar", "neymar da silva santos junior"))
  is_star <- is_star | is_special
  cand <- which(!is_star & !is_excluded & !is_always_green & is.finite(xv) & is.finite(yv))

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
  ext_idx <- ext_idx[nm_key[ext_idx] %in% norm_player_ascii(tolower(ext_whitelist))]

  special_tier <- special_label
  if (is.null(special_tier)) {
    special_tier <- if ("robert lewandowski" %in% nm_key[is_special]) {
      "特别关注（梅/罗/莱万）"
    } else {
      "特别关注（梅/罗）"
    }
  }

  tier <- rep("背景总体", nrow(out))
  tier[c(ext_idx, which(is_always_green))] <- "代表极值"
  tier[is_star] <- "指定球星"
  tier[is_special] <- special_tier
  out[, point_tier := factor(tier, levels = c("背景总体", "代表极值", "指定球星", special_tier))]

  lbl <- rep(NA_character_, nrow(out))
  show_idx <- which(tier != "背景总体")
  lbl[show_idx] <- nm[show_idx]
  if (!is.null(label_map)) {
    # 未在自定义简称表中的极值球员，自动缩写过长复姓，避免遮挡画布
    auto_short <- vapply(nm[show_idx], function(s) {
      if (nchar(s) <= 22L) return(s)
      pts <- strsplit(s, "\\s+")[[1]]
      if (length(pts) >= 3L) paste(pts[1], pts[3]) else paste0(substr(pts[1], 1L, 1L), ". ", pts[length(pts)])
    }, character(1))
    lbl[show_idx] <- auto_short
  }
  label_map <- c(label_map, "Gareth Frank Bale" = "Gareth Bale",
                 "Sergio Leonel Agüero del Castillo" = "Sergio Agüero")
  mapped <- unname(label_map[nm[show_idx]])
  has_label <- !is.na(mapped) & nzchar(mapped)
  lbl[show_idx[has_label]] <- mapped[has_label]
  out[, plot_label := lbl]
  out[order(point_tier)]
}

# 统一高分杂志风调色板与 Windows 微软雅黑字体注册
PAL_SPECIAL <- "#7C3AED"  # 特别关注：亮皇家紫
PAL_STAR    <- "#C92A2A"  # 指定球星：深赤红
PAL_EXTREME <- "#087F5B"  # 代表极值：祖母绿
PAL_BG      <- "#B8C2CC"  # 背景灰点
PAL_OFF     <- "#1B9E77"  # 无球端：青绿
PAL_ON      <- "#2B6CB0"  # 有球端：钴蓝
PAL_EFF     <- "#D97706"  # 射门效率：琥珀金

if (.Platform$OS.type == "windows") {
  try(grDevices::windowsFonts(CN_FONT = grDevices::windowsFont("Microsoft YaHei")), silent = TRUE)
}
CN_FONT_FAMILY <- if ("CN_FONT" %in% names(grDevices::windowsFonts())) "CN_FONT" else ""

STAR_CN_SHORT_MAP <- c(
  "Cristiano Ronaldo" = "C罗", "Lionel Messi" = "梅西", "Erling Haaland" = "哈兰德",
  "Robert Lewandowski" = "莱万", "Luis Suárez" = "苏亚雷斯", "Harry Kane" = "凯恩",
  "Neymar" = "内马尔", "Karim Benzema" = "本泽马"
)
STAR_AVATAR_MAP <- setNames(file.path("assets", "avatars", c(
  "cristiano_ronaldo.png", "lionel_messi.png", "erling_haaland.png", "robert_lewandowski.png",
  "luis_suarez.png", "harry_kane.png", "neymar.png", "karim_benzema.png"
)), names(STAR_CN_SHORT_MAP))
sb_aliases <- c("C. Ronaldo" = "Cristiano Ronaldo", "L. Messi" = "Lionel Messi",
                "L. Suárez" = "Luis Suárez", "H. Kane" = "Harry Kane", "K. Benzema" = "Karim Benzema")
STAR_CN_SHORT_MAP[names(sb_aliases)] <- STAR_CN_SHORT_MAP[sb_aliases]
STAR_AVATAR_MAP[names(sb_aliases)] <- STAR_AVATAR_MAP[sb_aliases]

PERIOD_MAIN <- "2014/15–2023/24"
SOURCE_MAIN <- "数据来源：understat.com · fbref.com · 11footy"
SOURCE_BOX <- "数据来源：understat.com · fbref.com"
SOURCE_SB <- "数据来源：statsbomb.com"

avatar_grob <- function(player, size_in = 0.45) {
  path <- unname(STAR_AVATAR_MAP[as.character(player)])
  stopifnot(length(path) == 1L, !is.na(path))
  diameter <- grid::unit(size_in, "in")
  grid::rasterGrob(png::readPNG(path), width = diameter, height = diameter, interpolate = TRUE)
}

avatar_at <- function(player, x, y, size_in) {
  ggplot2::annotation_custom(avatar_grob(player, size_in), xmin = x, xmax = x, ymin = y, ymax = y)
}

# Anchor each row at the left panel boundary. Portrait and name offsets are in
# inches so labels never consume data space, including when values are negative.
star_rows <- function(players, x_limits, headers = FALSE, avatar_in = 0.46) {
  badges <- lapply(seq_along(players), function(i) {
    player <- as.character(players[i])
    badge <- grid::grobTree(
      grid::editGrob(avatar_grob(player, size_in = avatar_in), x = grid::unit(-1.32, "in")),
      grid::textGrob(STAR_CN_SHORT_MAP[[player]], x = grid::unit(-0.98, "in"), just = "left",
                     gp = grid::gpar(fontfamily = CN_FONT_FAMILY, fontface = "bold",
                                     fontsize = 14, col = "#0F172A"))
    )
    ggplot2::annotation_custom(badge, xmin = x_limits[1], xmax = x_limits[1], ymin = i, ymax = i)
  })
  list(badges,
       ggplot2::scale_y_continuous(breaks = NULL),
       ggplot2::coord_cartesian(xlim = x_limits,
                                ylim = c(0.48, length(players) + if (headers) 1.08 else 0.52),
                                expand = FALSE, clip = "off"),
       ggplot2::theme(axis.title.y = ggplot2::element_blank(),
                      panel.grid.major.y = ggplot2::element_blank(),
                      plot.margin = ggplot2::margin(16, 24, 12, 128)))
}

theme_book <- function(base_size = 14) {
  ggplot2::theme_minimal(base_size = base_size, base_family = CN_FONT_FAMILY) +
    ggplot2::theme(
      plot.background  = ggplot2::element_rect(fill = "white", color = NA),
      panel.background = ggplot2::element_rect(fill = "white", color = NA),
      panel.grid.major = ggplot2::element_line(color = "#E5E9F0", linewidth = 0.38),
      panel.grid.minor = ggplot2::element_blank(),
      plot.title.position = "plot", plot.caption.position = "plot",
      plot.title = ggplot2::element_text(face = "bold", size = base_size + 5.5, color = "#0F172A",
                                         margin = ggplot2::margin(b = 4)),
      plot.subtitle = ggplot2::element_text(color = "#475569", size = base_size - 1,
                                            margin = ggplot2::margin(b = 12)),
      plot.caption = ggplot2::element_text(color = "#64748B", size = base_size - 3.5,
                                           hjust = 1, margin = ggplot2::margin(t = 6)),
      axis.title = ggplot2::element_text(color = "#334155", size = base_size - 0.5, face = "bold"),
      axis.text = ggplot2::element_text(color = "#475569", size = base_size - 2),
      strip.text = ggplot2::element_text(face = "bold", color = "#0F172A", size = base_size - 0.5),
      legend.title = ggplot2::element_text(face = "bold", size = base_size - 1),
      legend.text = ggplot2::element_text(color = "#334155", size = base_size - 1),
      legend.position = "bottom",
      plot.margin = ggplot2::margin(16, 23, 12, 20)
    )
}

save_cn_png <- function(plot_obj, path, width = 11.4, height = 6.5, dpi = 240) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  grDevices::png(filename = path, width = width, height = height, units = "in", res = dpi, type = "windows")
  on.exit(grDevices::dev.off(), add = TRUE)
  print(plot_obj)
}

# 使用 base grid 拼装双联图（仅用于 diagnostics 模型诊断图）
save_cn_png_pair <- function(p1, p2, path, width = 14.8, height = 6.8, dpi = 240,
                             widths = c(1, 1), main_title = NULL, main_subtitle = NULL,
                             main_caption = NULL) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  grDevices::png(filename = path, width = width, height = height, units = "in", res = dpi, type = "windows")
  on.exit(grDevices::dev.off(), add = TRUE)

  grid::grid.newpage()
  grid::grid.rect(gp = grid::gpar(fill = "#FFFFFF", col = NA))

  has_hdr <- !is.null(main_title) && nzchar(main_title)
  has_cap <- !is.null(main_caption) && nzchar(main_caption)
  hdr_lines <- if (has_hdr && !is.null(main_subtitle) && nzchar(main_subtitle)) 4.0 else if (has_hdr) 2.5 else 0
  cap_lines <- if (has_cap) 1.7 else 0

  heights <- c()
  units_v <- c()
  if (has_hdr) { heights <- c(heights, hdr_lines); units_v <- c(units_v, "lines") }
  heights <- c(heights, 1); units_v <- c(units_v, "null")
  if (has_cap) { heights <- c(heights, cap_lines); units_v <- c(units_v, "lines") }

  root_lay <- grid::grid.layout(nrow = length(heights), ncol = 1, heights = grid::unit(heights, units_v))
  grid::pushViewport(grid::viewport(layout = root_lay))
  row_i <- 1L

  if (has_hdr) {
    grid::pushViewport(grid::viewport(layout.pos.row = row_i, layout.pos.col = 1))
    grid::grid.text(
      main_title,
      x = grid::unit(0.018, "npc"), y = grid::unit(if (hdr_lines > 3) 0.68 else 0.5, "npc"),
      just = "left",
      gp = grid::gpar(fontfamily = CN_FONT_FAMILY, fontface = "bold", fontsize = 18.5, col = "#0F172A")
    )
    if (!is.null(main_subtitle) && nzchar(main_subtitle)) {
      grid::grid.text(
        main_subtitle,
        x = grid::unit(0.018, "npc"), y = grid::unit(0.22, "npc"),
        just = "left",
        gp = grid::gpar(fontfamily = CN_FONT_FAMILY, fontsize = 12.2, col = "#475569")
      )
    }
    grid::popViewport()
    row_i <- row_i + 1L
  }

  grid::pushViewport(grid::viewport(layout.pos.row = row_i, layout.pos.col = 1))
  sub_lay <- grid::grid.layout(nrow = 1, ncol = 2, widths = grid::unit(widths, "null"))
  grid::pushViewport(grid::viewport(layout = sub_lay))

  grid::pushViewport(grid::viewport(layout.pos.row = 1, layout.pos.col = 1))
  print(p1, newpage = FALSE)
  grid::popViewport()

  grid::pushViewport(grid::viewport(layout.pos.row = 1, layout.pos.col = 2))
  print(p2, newpage = FALSE)
  grid::popViewport()

  grid::popViewport()
  grid::popViewport()
  row_i <- row_i + 1L

  if (has_cap) {
    grid::pushViewport(grid::viewport(layout.pos.row = row_i, layout.pos.col = 1))
    grid::grid.text(
      main_caption,
      x = grid::unit(0.982, "npc"), y = grid::unit(0.52, "npc"),
      just = "right",
      gp = grid::gpar(fontfamily = CN_FONT_FAMILY, fontsize = 10.5, col = "#64748B")
    )
    grid::popViewport()
  }
  grid::popViewport()
}

# 使用 base grid 拼装 2x2 经典四联诊断图
save_cn_png_2x2 <- function(p1, p2, p3, p4, path, width = 16.0, height = 11.2, dpi = 240,
                            main_title = NULL, main_subtitle = NULL, main_caption = NULL) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  grDevices::png(filename = path, width = width, height = height, units = "in", res = dpi, type = "windows")
  on.exit(grDevices::dev.off(), add = TRUE)

  grid::grid.newpage()
  grid::grid.rect(gp = grid::gpar(fill = "#FFFFFF", col = NA))

  has_hdr <- !is.null(main_title) && nzchar(main_title)
  has_cap <- !is.null(main_caption) && nzchar(main_caption)
  hdr_lines <- if (has_hdr && !is.null(main_subtitle) && nzchar(main_subtitle)) 4.0 else if (has_hdr) 2.5 else 0
  cap_lines <- if (has_cap) 1.7 else 0

  heights <- c()
  units_v <- c()
  if (has_hdr) { heights <- c(heights, hdr_lines); units_v <- c(units_v, "lines") }
  heights <- c(heights, 1); units_v <- c(units_v, "null")
  if (has_cap) { heights <- c(heights, cap_lines); units_v <- c(units_v, "lines") }

  root_lay <- grid::grid.layout(nrow = length(heights), ncol = 1, heights = grid::unit(heights, units_v))
  grid::pushViewport(grid::viewport(layout = root_lay))
  row_i <- 1L

  if (has_hdr) {
    grid::pushViewport(grid::viewport(layout.pos.row = row_i, layout.pos.col = 1))
    grid::grid.text(
      main_title,
      x = grid::unit(0.018, "npc"), y = grid::unit(if (hdr_lines > 3) 0.68 else 0.5, "npc"),
      just = "left",
      gp = grid::gpar(fontfamily = CN_FONT_FAMILY, fontface = "bold", fontsize = 18.5, col = "#0F172A")
    )
    if (!is.null(main_subtitle) && nzchar(main_subtitle)) {
      grid::grid.text(
        main_subtitle,
        x = grid::unit(0.018, "npc"), y = grid::unit(0.22, "npc"),
        just = "left",
        gp = grid::gpar(fontfamily = CN_FONT_FAMILY, fontsize = 12.2, col = "#475569")
      )
    }
    grid::popViewport()
    row_i <- row_i + 1L
  }

  grid::pushViewport(grid::viewport(layout.pos.row = row_i, layout.pos.col = 1))
  sub_lay <- grid::grid.layout(nrow = 2, ncol = 2,
                               widths = grid::unit(c(1, 1), "null"),
                               heights = grid::unit(c(1, 1), "null"))
  grid::pushViewport(grid::viewport(layout = sub_lay))

  panels <- list(list(p1, 1L, 1L), list(p2, 1L, 2L), list(p3, 2L, 1L), list(p4, 2L, 2L))
  for (it in panels) {
    grid::pushViewport(grid::viewport(layout.pos.row = it[[2]], layout.pos.col = it[[3]]))
    print(it[[1]], newpage = FALSE)
    grid::popViewport()
  }

  grid::popViewport()
  grid::popViewport()
  row_i <- row_i + 1L

  if (has_cap) {
    grid::pushViewport(grid::viewport(layout.pos.row = row_i, layout.pos.col = 1))
    grid::grid.text(
      main_caption,
      x = grid::unit(0.982, "npc"), y = grid::unit(0.52, "npc"),
      just = "right",
      gp = grid::gpar(fontfamily = CN_FONT_FAMILY, fontsize = 10.5, col = "#64748B")
    )
    grid::popViewport()
  }
  grid::popViewport()
}

# 散点图共用的样本层级图例
highlight_tier_scales <- function(special_tier) {
  labels <- setNames(c("背景球员", "代表极值", "关注球星",
                       if (grepl("莱万", special_tier)) "梅/罗/莱万" else "梅/罗"),
                     c("背景总体", "代表极值", "指定球星", special_tier))
  list(
    ggplot2::scale_color_manual(
      name = NULL, labels = labels,
      values = c("背景总体" = PAL_BG, "代表极值" = PAL_EXTREME,
                 "指定球星" = PAL_STAR, stats::setNames(PAL_SPECIAL, special_tier)),
      drop = TRUE
    ),
    ggplot2::scale_shape_manual(
      name = NULL, labels = labels,
      values = c("背景总体" = 16, "代表极值" = 18,
                 "指定球星" = 19, stats::setNames(15, special_tier)),
      drop = TRUE
    ),
    ggplot2::guides(color = ggplot2::guide_legend(override.aes = list(size = 4.6, alpha = 1)))
  )
}

# 生成散点图通用的球星与知名极值图层
add_highlight_layers <- function(p, df_labeled, x_col, y_col, nudge_box = 0.50) {
  d <- data.table::copy(df_labeled)
  d[, .px := as.numeric(get(x_col))]
  d[, .py := as.numeric(get(y_col))]
  df_bg  <- d[point_tier == "背景总体"]
  df_ext <- d[point_tier == "代表极值"]
  df_str <- d[point_tier == "指定球星"]
  special_tier <- tail(levels(d$point_tier), 1L)
  df_spc <- d[point_tier == special_tier]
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
    ggplot2::geom_point(
      data = df_spc, ggplot2::aes(x = .px, y = .py),
      shape = 15, color = "#0F172A", size = 4.7, show.legend = FALSE
    ) +
    ggplot2::geom_point(
      data = df_spc,
      ggplot2::aes(x = .px, y = .py, color = point_tier, shape = point_tier),
      size = 3.6, alpha = 0.98
    ) +
    ggrepel::geom_label_repel(
      data = df_lbl,
      ggplot2::aes(x = .px, y = .py, label = plot_label, color = point_tier),
      family = CN_FONT_FAMILY, size = 3.6, fontface = "bold",
      fill = "#FFFFFFDC", label.size = 0.18, label.padding = grid::unit(0.10, "lines"),
      box.padding = nudge_box + 0.15, point.padding = 0.28, min.segment.length = 0,
      segment.color = "#475569", segment.size = 0.42, force = 5.5, force_pull = 0.45,
      max.iter = 20000, max.overlaps = Inf, seed = 42, show.legend = FALSE
    ) +
    highlight_tier_scales(special_tier)
}


# 11footy 逐场首发和出场时间由 Python 标准库提取，R 端直接读两张 UTF-8 表。
ensure_11footy_cache <- function(refresh = "--refresh-11footy" %in% commandArgs(TRUE)) {
  files <- file.path("cache", c("11footy_player_matches_10yr.csv", "11footy_fixtures_10yr.csv"))
  if (!refresh && all(file.exists(files) & file.size(files) > 0)) return(invisible(files))
  python <- Sys.getenv("PYTHON", unset = unname(Sys.which("python")))
  if (!nzchar(python)) python <- unname(Sys.which("python3"))
  if (!nzchar(python)) stop("需要 Python 3 来提取 11footy SQLite 数据。")
  status <- system2(python, shQuote("scripts/extract_11footy_matches.py"))
  if (status != 0L || !all(file.exists(files) & file.size(files) > 0)) {
    stop("11footy 提取失败。请先运行 python scripts/download_datasets.py --tier 11footy。")
  }
  invisible(files)
}

# 比赛级模型共用设计与 160 家俱乐部留一法。CF 是省略的战术角色。
MATCH_PPML_TARGETS <- c("S_off", "S_on", "xG_off", "xG_on")
MATCH_ROLE_WEIGHTS <- c("w_wf", "w_wam", "w_am", "w_wm", "w_cm_dm", "w_def")
MATCH_BENCHMARK_TOTALS <- c("xShots_off", "xShots_on", "xxG_off", "xxG_on")

match_model_rhs <- function(interaction = TRUE, own_poss = "own_Poss_c") {
  roles <- paste(MATCH_ROLE_WEIGHTS, collapse = " + ")
  terms <- c(roles, "is_2cf_xi", "is_home", own_poss, "opp_Poss_c",
             "log_own_SA_lmo_c", "log_own_qA_lmo_c", "log_opp_SA_lmo_c", "log_opp_qA_lmo_c")
  if (interaction) terms <- c(terms, sprintf("(%s):%s", roles, own_poss))
  paste(c(terms, "comp_season"), collapse = " + ")
}

# 替补仅在球员本季和历年均无首发时使用训练俱乐部的 FBref Pos 角色均值。
fill_match_role_fallback <- function(x, excluded = character()) {
  rows <- which(x$role_source == "FBref_pos")
  if (!length(rows)) return(invisible(x))
  donor <- x[role_source == "match_start" & !Squad_clean %in% excluded]
  weights <- MATCH_ROLE_WEIGHTS
  by_pos <- donor[, lapply(.SD, mean), by = Pos, .SDcols = weights]
  for (w in weights) {
    rates <- by_pos[[w]][match(x$Pos[rows], by_pos$Pos)]
    set(x, rows, w, fcoalesce(rates, rep(mean(donor[[w]]), length(rows))))
  }
  invisible(x)
}

match_term_gvif <- function(bread, labels) {
  non_intercept <- labels != "(Intercept)"
  corr <- cov2cor(bread[non_intercept, non_intercept, drop = FALSE])
  labels <- labels[non_intercept]
  logdet <- function(m) 2 * sum(log(diag(chol(m))))
  total_det <- logdet(corr)
  rbindlist(lapply(unique(labels), function(term) {
    hit <- labels == term
    df <- sum(hit)
    log_gvif <- logdet(corr[hit, hit, drop = FALSE]) +
      logdet(corr[!hit, !hit, drop = FALSE]) - total_det
    data.table(term_group = term, term_df = df, gvif_adj = exp(max(0, log_gvif) / (2 * df)))
  }))
}

# The intercept and 49 contrasts are reparameterized as 50 cell intercepts.
# Profiling the intercepts enforces each cell's total exactly. The Schur
# complement of the Poisson Hessian is the exact Hessian for the remaining terms.
make_match_design <- function(rhs, d, scales = NULL) {
  f <- as.formula(paste("~", rhs))
  x <- model.matrix(f, d, na.action = na.fail)
  stopifnot(nrow(x) == nrow(d), all(is.finite(x)))
  labels <- c("(Intercept)", attr(terms(f), "term.labels"))[attr(x, "assign") + 1L]
  keep <- !(labels %in% c("(Intercept)", "comp_season"))
  ncells <- nlevels(d$comp_season)
  stopifnot(ncells == 50L, sum(!keep) == 50L)
  if (is.null(scales)) scales <- sqrt(colMeans(x[, keep, drop = FALSE]^2))
  stopifnot(all(scales > 0))
  list(x = x, f = f, labels = labels, keep = keep, scale = scales,
       z = sweep(x[, keep, drop = FALSE], 2L, scales, "/"),
       cell = as.integer(d$comp_season), cells = seq_len(ncells))
}

prepare_match_blocks <- function(design, data, targets) {
  ix <- split(seq_len(nrow(data)), design$cell)
  lapply(ix, function(i) {
    # Exact sufficient aggregation for duplicate feature rows. The same
    # feature vector within the same club has a common fold and log rate.
    z <- as.data.table(design$z[i, , drop = FALSE])
    cols <- copy(names(z))
    z[, ":="(club = data$Squad_clean[i], exp = data$exposure[i])]
    for (v in targets) z[, (v) := data[[v]][i]]
    z <- z[, lapply(.SD, sum), by = c("club", cols), .SDcols = c("exp", targets)]
    Z <- as.matrix(z[, ..cols])
    y <- as.matrix(z[, ..targets])
    stopifnot(is.numeric(Z), is.numeric(y), ncol(Z) == ncol(design$z))
    list(Z = Z, club = z$club, exp = z$exp, y = y, original = i)
  })
}

fit_match_ppml <- function(blocks, target, leave = "", start = NULL, initial_h = NULL) {
  q <- ncol(blocks[[1L]]$Z)
  beta <- if (is.null(start)) numeric(q) else start
  sz <- length(blocks)
  # Held-out rows retain their matrix positions but have zero mass in every
  # likelihood and derivative. This avoids copying each dense design per fold.
  b <- lapply(blocks, function(d) {
    y <- d$y[, target]
    off <- d$exp
    if (nzchar(leave)) {
      held <- d$club == leave
      y[held] <- 0
      off[held] <- 0
    }
    list(z = d$Z, exp = off, sy = sum(y), zy = drop(crossprod(d$Z, y)))
  })
  sy <- vapply(b, "[[", 0, "sy")
  stopifnot(all(sy > 0))
  zy <- Reduce("+", lapply(b, "[[", "zy"))
  evaluate <- function(par) {
    mass <- lapply(b, function(d) exp(drop(d$z %*% par)) * d$exp)
    denom <- vapply(mass, sum, 0)
    list(mass = mass, denom = denom,
         objective = sum(sy * log(denom)) - sum(zy * par))
  }
  state <- evaluate(beta)
  for (iter in 0:30) {
    mu <- Map(function(m, scale) m * scale, state$mass, sy / state$denom)
    mz <- Map(function(d, w) drop(crossprod(d$z, w)), b, mu)
    grad <- Reduce("+", mz) - zy
    if (max(abs(grad)) < max(5e-10, sum(sy) * 5e-13)) break
    # A full-data Hessian gives a cheap first step close to the fold optimum.
    # Every subsequent step uses the fold Hessian, and convergence checks
    # the actual fold score even if the first step alone suffices.
    h <- if (iter == 0L && !is.null(initial_h)) initial_h else
      Reduce("+", Map(function(d, w, m, n) {
        crossprod(d$z * sqrt(w)) - tcrossprod(m) / n
      }, b, mu, mz, sy))
    delta <- drop(chol2inv(chol(h)) %*% grad)
    if (max(abs(delta)) < 1e-12) break
    descent <- sum(grad * delta)
    step <- 1
    repeat {
      proposal <- evaluate(beta - step * delta)
      if (is.finite(proposal$objective) &&
          proposal$objective <= state$objective - 1e-4 * step * descent +
            8 * .Machine$double.eps * max(1, abs(state$objective))) break
      step <- step / 2
      if (step < 2^-24) stop("PPML line search stalled")
    }
    beta <- beta - step * delta
    state <- proposal
  }
  stopifnot(iter < 30L, all(is.finite(beta)),
            max(abs(grad)) < max(1e-7, sum(sy) * 2e-11))
  h <- if (nzchar(leave)) NULL else
    Reduce("+", Map(function(d, w, m, n)
      crossprod(d$z * sqrt(w)) - tcrossprod(m) / n, b, mu, mz, sy))
  list(beta = beta, alpha = log(sy / state$denom), h = h,
       iterations = iter, score_error = max(abs(grad)))
}

predict_match_ppml <- function(fit, design, rows) {
  exp(fit$alpha[design$cell[rows]] + drop(design$z[rows, , drop = FALSE] %*% fit$beta))
}

summarize_match_ppml <- function(fit, design, dt, target, model) {
  x <- design$x
  cf <- numeric(ncol(x))
  cf[design$keep] <- fit$beta / design$scale
  cf[1L] <- fit$alpha[1L]
  cf[design$labels == "comp_season"] <- fit$alpha[-1L] - fit$alpha[1L]
  mu <- predict_match_ppml(fit, design, seq_len(nrow(dt))) * dt$exposure
  stopifnot(max(abs(mu - exp(drop(x %*% cf)) * dt$exposure)) < 1e-9)
  bread <- chol2inv(chol(crossprod(x * sqrt(mu))))
  scores <- rowsum(x * (dt[[target]] - mu), dt$Squad_clean, reorder = FALSE)
  g <- nrow(scores)
  cr1 <- (g / (g - 1)) * ((nrow(x) - 1) / (nrow(x) - ncol(x)))
  cr1_v <- tcrossprod(bread %*% t(scores)) * cr1
  se <- sqrt(pmax(diag(cr1_v), 0))
  vif <- match_term_gvif(bread, design$labels)
  tab <- data.table(model, target, term_group = design$labels, term = colnames(x),
                    estimate = cf, club_cr1_se = se, clusters = g,
                    p_club_cr1 = 2 * pt(-abs(cf / se), df = g - 1L))
  tab[vif, on = "term_group", ":="(term_df = i.term_df, gvif_adj = i.gvif_adj)]
  list(coef = tab, vif = vif)
}

check_match_ppml_glm <- function(design, dt, target, holdout, custom, start) {
  te <- which(dt$Squad_clean == holdout)
  tr <- which(dt$Squad_clean != holdout)
  form <- update(design$f, paste(target, "~ . + offset(log(exposure))"))
  full_start <- numeric(ncol(design$x))
  full_start[design$keep] <- start$beta / design$scale
  full_start[1L] <- start$alpha[1L]
  full_start[design$labels == "comp_season"] <- start$alpha[-1L] - start$alpha[1L]
  # Poisson AIC warns on fractional xG; the likelihood score still defines PPML.
  fit <- suppressWarnings(stats::glm(form, dt[tr], family = poisson(link = "log"),
                                     start = full_start, control = glm.control(epsilon = 1e-13, maxit = 100)))
  other <- predict(fit, newdata = dt[te], type = "response") / dt$exposure[te]
  err <- max(abs(custom - other))
  stopifnot(fit$converged, fit$rank == ncol(design$x), err < 1e-8)
  err
}

fit_match_ppml_oof <- function(rhs, d, targets = MATCH_PPML_TARGETS) {
  design <- make_match_design(rhs, d)
  blocks <- prepare_match_blocks(design, d, targets)
  folds <- split(seq_len(nrow(d)), d$Squad_clean)
  stopifnot(length(folds) == 160L)
  full <- setNames(lapply(targets, function(target) fit_match_ppml(blocks, target)), targets)
  rate <- matrix(NA_real_, nrow(d), length(targets), dimnames = list(NULL, targets))
  error <- setNames(numeric(length(targets)), targets)
  has_fallback <- any(d$role_source == "FBref_pos")
  for (club in names(folds)) {
    te <- folds[[club]]
    fold_d <- d
    fold_design <- design
    fold_blocks <- blocks
    if (has_fallback) {
      fold_d <- copy(d)
      fill_match_role_fallback(fold_d, club)
      fold_design <- make_match_design(rhs, fold_d, scales = design$scale)
      fold_blocks <- prepare_match_blocks(fold_design, fold_d, targets)
    }
    for (target in targets) {
      start <- full[[target]]
      fit <- fit_match_ppml(fold_blocks, target, club, start$beta, start$h)
      rate[te, target] <- predict_match_ppml(fit, fold_design, te)
      if (club == names(folds)[1L]) {
        error[target] <- check_match_ppml_glm(fold_design, fold_d, target, club, rate[te, target], start)
      }
    }
  }
  stopifnot(all(is.finite(rate)), all(rate > 0))
  list(rate = rate, full = full, design = design, fold1_error = error)
}

weighted_rate_metrics <- function(obs, pred, weight) {
  sse <- sum(weight * (obs - pred)^2)
  c(rmse = sqrt(sse / sum(weight)),
    r2 = 1 - sse / sum(weight * (obs - weighted.mean(obs, weight))^2))
}

sum_match_predictions <- function(d, rate) {
  rowsum(rate * d$exposure, d$panel_row, reorder = TRUE)
}
