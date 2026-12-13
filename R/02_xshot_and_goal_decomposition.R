# ==============================================================================
# R/02_xshot_and_goal_decomposition.R
# 第 2 步：10 季完整主面板（2014/15–2023/24，Understat 原生 xG 主口径 + 对数联结 PPML 上游基准）
#         与留一俱乐部交叉验证三分解 + 队友超额射门防“资源倾斜”对比
#
# 重要口径说明：
#   - 基于 R/09 全流程假设检验发现：FBref `big5_team_*.rds` 与 `big5_player_misc.rds`
#     在 2024/25 赛季仅覆盖开赛前 ~7 轮，因此主分解面板严格锁定 2014/15–2023/24 完整 10 季
#     (Season_End_Year %in% 2015:2024)，与全篇第 1–6 章保持 100% 一致的时间窗口与样本。
#   - 主线预期进球指标直接采用 Understat 原生 xG（含单刀/防守场景等底层信息）；同时保留第 2 章
#     参考自建 My_xG (M5) 在面板中的汇总值 (My_xG_off / My_xG_on) 供第 6.3 节稳健性对照。
#   - 仅从 FBref 补充 Understat 缺失的出场分钟、场上位置、年龄、造点与球队控球率。
#   - 上游供给基准采用 M2_DefCore（对数联结准泊松、出场时间偏置项、联赛×赛季固定效应、
#     位置×控球交互与防守端被射门量/质控制）。
#
# 输出表格：
#   output/tables/02_main10yr_player_decomposition.csv
#   output/tables/02a_main10yr_ppml_summary.csv
# 输出缓存：
#   cache/match_10yr_panel.rds
#   cache/unified_10yr_decomp_panel.rds
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(stringi)
})

source("R/helpers.R", encoding = "UTF-8")
ensure_project_dirs()
ensure_11footy_cache()

# ---------------- 用户可调参数 ----------------
MAIN_SEASONS <- 2015:2024 # 严格完整 10 个赛季（2014/15–2023/24）
MIN_MINUTES  <- 900       # 单赛季最低出场分钟门槛（10 场完整时间）
PK_XG_VALUE  <- 0.76      # 造点球 (PKwon) 的期望进球折算系数（用于敏感性附列）

cat(sprintf("=== [Step 2] 开始 10 季完整主模型 PPML 建模与三分解 (Seasons = %d-%d, MIN_MINUTES = %d) ===\n",
            min(MAIN_SEASONS), max(MAIN_SEASONS), MIN_MINUTES))

us_np   <- readRDS("cache/understat_shots_with_myxg.rds")[Season_End_Year %in% MAIN_SEASONS]
panel10 <- readRDS("cache/unified_11yr_panel.rds")[Season_End_Year %in% MAIN_SEASONS]
us_map  <- readRDS("cache/us_fbref_player_map.rds")[Season_End_Year %in% MAIN_SEASONS]

# ------------------------------------------------------------------------------
# 1. 基于 Understat 原生 xG 构造本队防守端被射门量与单次被射门质量
# ------------------------------------------------------------------------------
ha <- if ("h_a_clean" %in% names(us_np)) {
  us_np$h_a_clean
} else {
  h_a <- if ("h_a" %in% names(us_np)) us_np$h_a else rep(NA_character_, nrow(us_np))
  home_away <- if ("home_away" %in% names(us_np)) us_np$home_away else NA_character_
  ifelse(!is.na(h_a) & nzchar(h_a), h_a, home_away)
}
stopifnot(length(ha) == nrow(us_np), all(ha %in% c("h", "a")))
opp_clean_chk <- normalize_squad(ifelse(ha == "h", us_np$away_team, us_np$home_team))
stopifnot(all(opp_clean_chk == us_np$Opp_Squad_clean))

defense <- us_np[, .(
  own_npxGA_90 = sum(xG, na.rm = TRUE) / uniqueN(match_id),
  own_SA_90    = .N / uniqueN(match_id)
), by = .(Season_End_Year, Squad_clean = Opp_Squad_clean)]
defense[, own_qA := own_npxGA_90 / own_SA_90]

# ------------------------------------------------------------------------------
# 2. 按唯一对齐键汇总 10 季非点球非任意球射门、Understat 原生 xG（主）与 My_xG（参考）
# ------------------------------------------------------------------------------
us_mapped <- merge(
  us_np,
  us_map,
  by = c("player_id", "Squad_clean", "Season_End_Year", "Comp"),
  all.x = FALSE
)

agg_us <- us_mapped[, .(
  S_off     = sum(shot_mode_us == "offball"),
  xG_off    = sum(xG[shot_mode_us == "offball"], na.rm = TRUE),
  G_off     = sum(y_goal[shot_mode_us == "offball"]),
  S_on      = sum(shot_mode_us == "onball"),
  xG_on     = sum(xG[shot_mode_us == "onball"], na.rm = TRUE),
  G_on      = sum(y_goal[shot_mode_us == "onball"]),
  My_xG_off = sum(my_xg[shot_mode_us == "offball"], na.rm = TRUE),
  My_xG_on  = sum(my_xg[shot_mode_us == "onball"], na.rm = TRUE)
), by = .(player_fbid, Season_End_Year, Squad_clean, Comp)]

dt <- merge(
  panel10[!is.na(Min_Playing) & Min_Playing >= MIN_MINUTES & pos_group %in% c("FW", "FW_MF", "MF")],
  agg_us,
  by = c("player_fbid", "Season_End_Year", "Squad_clean", "Comp"),
  all.x = TRUE
)

dt <- merge(dt, defense, by = c("Season_End_Year", "Squad_clean"), all.x = TRUE, sort = FALSE)
stopifnot(
  nrow(dt) == 9625L,
  !anyNA(dt[, .(own_npxGA_90, own_SA_90, own_qA)]),
  all(dt$own_SA_90 > 0),
  all(dt$own_qA > 0)
)

zero_cols <- c("S_off", "xG_off", "G_off", "S_on", "xG_on", "G_on", "My_xG_off", "My_xG_on")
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
  squad_season  = paste(Squad_clean, Season_End_Year, Comp, sep = "_"),
  pos_group     = factor(as.character(pos_group), levels = c("FW", "FW_MF", "MF")),
  Comp          = factor(Comp),
  comp_season   = factor(paste(Comp, Season_End_Year, sep = "_")),
  team_Poss_c   = team_Poss - mean(team_Poss),
  log_own_SA_c  = log(own_SA_90) - mean(log(own_SA_90)),
  log_own_qA_c  = log(own_qA) - mean(log(own_qA))
)]

# ------------------------------------------------------------------------------
# 3. 赛事与球员三方对齐，逐场建模，留一俱乐部样本外预测后按球员赛季求和
# ------------------------------------------------------------------------------
align_match_panel <- function(panel, us, us_mapped, umap) {
  key <- c("Comp", "Season_End_Year", "Squad_clean")
  pkey <- c(key, "player_fbid")
  fixture_key <- c("Comp", "Season_End_Year", "Home_Squad_clean", "Away_Squad_clean")
  outcomes <- c(MATCH_PPML_TARGETS, "G_np_shot", "My_xG_off", "My_xG_on")
  name_key <- function(x) norm_player_ascii(stri_trans_tolower(fcoalesce(as.character(x), "")))
  star_key <- function(x) {
    n <- name_key(x)
    n[n == "heung min son"] <- "son heung min"
    n[n == "sergio leonel aguero del castillo"] <- "sergio aguero"
    n
  }
  panel <- copy(panel)
  panel[, ":="(Comp = as.character(Comp), panel_row = .I)]
  stopifnot(nrow(panel) == 9625L, uniqueN(panel$Squad_clean) == 160L,
            !anyDuplicated(panel, by = pkey), all(panel$Min_Playing >= 900),
            identical(sort(unique(panel$Season_End_Year)), 2015:2024))
  # 逐场链接的审计名单独立于散点高亮。
  star_names <- c(DEFAULT_STARS_FBREF_8, "Victor Osimhen", "Darwin Núñez", "Timo Werner",
                  "Mohamed Salah", "Arjen Robben", "Son Heung-min",
                  "Antoine Griezmann", "Sergio Agüero", "Gareth Bale", "Miroslav Klose", "Lautaro Martínez")
  stars <- merge(data.table(star = star_names, name = star_key(star_names)),
                 unique(panel[, .(name = star_key(Player), player_fbid)]), by = "name")
  stopifnot(nrow(stars) == 19L, !anyDuplicated(stars$player_fbid))
  panel[stars, on = "player_fbid", star := i.star]


  umap_key <- c(key, "player_id")
  stopifnot(nrow(us) == 428352L, uniqueN(us$match_id) == 18083L,
            !anyDuplicated(umap, by = umap_key), !anyDuplicated(us$id))
  usf <- unique(us[, .(Comp, Season_End_Year, match_id_us = match_id,
                       Home_Squad_clean = normalize_squad(home_team),
                       Away_Squad_clean = normalize_squad(away_team))])
  stopifnot(nrow(usf) == 18083L, !anyDuplicated(usf, by = fixture_key))
  league_names <- c(PL = "Premier League", LL = "La Liga", SA = "Serie A", BL = "Bundesliga", L1 = "Ligue 1")
  f <- fread("cache/11footy_fixtures_10yr.csv", encoding = "UTF-8")
  f[, Comp := unname(league_names[league_code])]
  team_aliases <- c(
    "athletic club" = "athletic bilbao", "athletic" = "athletic bilbao",
    "deportivo" = "la coruna", "paris saint germain" = "paris s g", "psg" = "paris s g",
    "as roma" = "roma", "chievo verona" = "chievo", "internazionale" = "inter",
    "as monaco" = "monaco", "stade rennais" = "rennes", "stade de reims" = "reims",
    "aj auxerre" = "auxerre", "as nancy lorraine" = "nancy", "dijon fco" = "dijon",
    "le havre ac" = "le havre", "sc amiens" = "amiens", "clermont foot" = "clermont",
    "ac ajaccio" = "ajaccio", "afc bournemouth" = "bournemouth",
    "brighton hove albion" = "brighton", "huddersfield town" = "huddersfield town",
    "tottenham hotspur" = "tottenham", "west ham united" = "west ham",
    "1 fc heidenheim 1846" = "heidenheim", "1 fc nurnberg" = "nurnberg",
    "1 fc union berlin" = "union berlin", "bayern munich" = "bayern munich",
    "fc augsburg" = "augsburg", "fc ingolstadt 04" = "ingolstadt 04",
    "hamburg sv" = "hamburger sv", "hamburg" = "hamburger sv",
    "mainz" = "mainz 05", "sc freiburg" = "freiburg", "sc paderborn 07" = "paderborn 07",
    "sv darmstadt 98" = "darmstadt 98", "spvgg greuther furth" = "greuther furth",
    "tsg hoffenheim" = "hoffenheim", "vfl bochum" = "bochum", "vfl wolfsburg" = "wolfsburg"
  )
  team_key <- function(x) {
    name <- name_key(normalize_squad(x))
    hit <- name %chin% names(team_aliases)
    name[hit] <- unname(team_aliases[name[hit]])
    name
  }

  teams <- unique(rbindlist(list(
    f[, .(Comp, Season_End_Year, team_name = home_team_name, team_short = home_team_short)],
    f[, .(Comp, Season_End_Year, team_name = away_team_name, team_short = away_team_short)]
  )))
  clubs <- unique(panel[, ..key])
  club_alias <- unique(rbindlist(list(
    clubs[, .(Comp, Season_End_Year, Squad_clean, club_key = name_key(Squad_clean))],
    clubs[, .(Comp, Season_End_Year, Squad_clean, club_key = team_key(Squad_clean))]
  )))
  team_keys <- unique(rbindlist(list(
    teams[, .(Comp, Season_End_Year, team_name, club_key = name_key(team_name))],
    teams[, .(Comp, Season_End_Year, team_name, club_key = team_key(team_name))],
    teams[, .(Comp, Season_End_Year, team_name, club_key = team_key(team_short))]
  )))
  cross <- unique(club_alias[team_keys, on = .(Comp, Season_End_Year, club_key), nomatch = NULL,
                             allow.cartesian = TRUE][, .(Comp, Season_End_Year, team_name, Squad_clean)])
  stopifnot(!anyDuplicated(cross, by = key),
            !anyDuplicated(cross, by = c("Comp", "Season_End_Year", "team_name")))
  f[cross, on = .(Comp, Season_End_Year, home_team_name = team_name), Home_Squad_clean := i.Squad_clean]
  f[cross, on = .(Comp, Season_End_Year, away_team_name = team_name), Away_Squad_clean := i.Squad_clean]
  stopifnot(!anyNA(f[, .(Home_Squad_clean, Away_Squad_clean)]), !anyDuplicated(f, by = fixture_key))
  f[usf, on = fixture_key, match_id_us := i.match_id_us]
  stopifnot(sum(!is.na(f$match_id_us)) == 18083L, !anyDuplicated(f[!is.na(match_id_us), match_id_us]))
  fkey <- c("league_code", "match_id_11f")

  apps <- fread("cache/11footy_player_matches_10yr.csv", encoding = "UTF-8")
  stopifnot(all(apps$minutes_played %in% 1:90), all(apps$started %in% 0:1),
            !anyNA(apps[started == 1L, starter_role]),
            !anyDuplicated(apps, by = c(fkey, "is_home", "player_id_11f")))
  apps[f, on = fkey, ":="(Comp = i.Comp, match_id_us = i.match_id_us,
                           H = i.Home_Squad_clean, A = i.Away_Squad_clean)]
  apps[, ":="(Squad_clean = fifelse(is_home == 1L, H, A), Opp_Squad_clean = fifelse(is_home == 1L, A, H))]
  apps[, c("H", "A") := NULL]
  stopifnot(!anyNA(apps$Squad_clean))
  apps[, source_row := .GRP, by = c(key, "player_id_11f")]
  src <- apps[, .(player_id_11f = player_id_11f[1L], Comp = Comp[1L], Season_End_Year = Season_End_Year[1L],
                  Squad_clean = Squad_clean[1L], player_name = player_name[1L], short_name = short_name[1L],
                  birth_date = birth_date[1L], mins11 = sum(minutes_played), starts11 = sum(started),
                  apps11 = .N, shots11 = sum(shots_11f, na.rm = TRUE), goals11 = sum(goals_11f, na.rm = TRUE),
                  missing_shots11 = sum(is.na(shots_11f))), by = source_row]
  src[, ":="(birth11 = as.integer(substr(birth_date, 1L, 4L)), full11 = name_key(player_name), short11 = name_key(short_name))]

  fb <- as.data.table(readRDS("data/fbref_big5_season/big5_player_standard.rds"))[
    Season_End_Year %in% 2015:2024,
    .(Comp = as.character(Comp), Season_End_Year, Squad_clean = normalize_squad(Squad),
      player_fbid = extract_fbid(Url), birthfb = as.integer(Born), startsfb = Starts_Playing)]
  fb <- unique(fb[!is.na(player_fbid)])
  stopifnot(!anyDuplicated(fb, by = pkey))
  panel[fb, on = pkey, ":="(birthfb = i.birthfb, startsfb = i.startsfb)]
  stopifnot(!anyNA(panel$birthfb), !anyNA(panel$startsfb))
  us <- copy(us_mapped)
  us[panel, on = pkey, panel_row := i.panel_row]
  ups <- us[!is.na(panel_row)]
  shots <- ups[, .(S_off = sum(shot_mode_us == "offball"), S_on = sum(shot_mode_us == "onball"),
                   xG_off = sum(xG[shot_mode_us == "offball"]), xG_on = sum(xG[shot_mode_us == "onball"]),
                   My_xG_off = sum(my_xg[shot_mode_us == "offball"]),
                   My_xG_on = sum(my_xg[shot_mode_us == "onball"]),
                   G_np_shot = sum(y_goal)),
               by = .(panel_row, match_id_us = match_id)]
  p_sum <- shots[, lapply(.SD, sum), by = panel_row, .SDcols = outcomes]
  for (col in outcomes) stopifnot(max(abs(p_sum[[col]] - panel[[col]][p_sum$panel_row])) < 1e-9,
                                  all(panel[[col]][-p_sum$panel_row] == 0))
  # The clean cache adds direct free kicks and penalties back for identity evidence.
  # Player outcomes and defensive profiles retain the production shot definition.
  us_raw <- readRDS("cache/understat_shots_clean.rds")[Season_End_Year %in% 2015:2024 & !is_own_goal]
  us_raw <- umap[us_raw, on = umap_key, nomatch = NULL]
  us_raw[panel, on = pkey, panel_row := i.panel_row]
  signatures <- us_raw[!is.na(panel_row), .(us_shots = .N, us_goals = sum(is_goal)),
                       by = .(panel_row, match_id_us = match_id)]
  raw_sum <- signatures[, .(shots_us_all = sum(us_shots), goals_us_all = sum(us_goals)), by = panel_row]
  panel[raw_sum, on = "panel_row", ":="(shots_us_all = i.shots_us_all, goals_us_all = i.goals_us_all)]
  panel[is.na(shots_us_all), ":="(shots_us_all = 0L, goals_us_all = 0L)]
  unames <- us_raw[!is.na(panel_row), .(usname = name_key(player[1L])), by = panel_row]
  panel[unames, on = "panel_row", usname := i.usname]
  panel[is.na(usname), usname := ""]

  p <- panel[, .(Comp, Season_End_Year, Squad_clean, panel_row, player_fbid, Player,
                 fbname = name_key(Player), usname, birthfb, age_num, Min_Playing, startsfb,
                 MP_Playing, S_total, G_np_shot, Gls, shots_us_all, goals_us_all)]
  cand <- merge(p, src, by = key, allow.cartesian = TRUE)
  # Yan Valery（Angers）与 Valery Fernández（Girona）是不同球员。
  cand <- cand[!(player_id_11f == 44511L & player_fbid == "4acd733a")]
  cand[, age_birth := Season_End_Year - 1 - floor(age_num)]
  cand[, age_compatible := is.na(birth11) | is.na(age_birth) | abs(birth11 - age_birth) <= 1L]
  cand <- cand[(is.na(birth11) | birth11 == birthfb) & age_compatible]
  cand[, bd := !is.na(birth11) & birth11 == birthfb]
  cand[, ":="(dm = abs(Min_Playing - mins11), ds = abs(startsfb - starts11),
              da = abs(MP_Playing - apps11), dg = abs(Gls - goals11),
              dshot = pmin(abs(shots11 - shots_us_all), abs(shots11 - S_total)))]
  compact <- function(x) gsub(" ", "", x, fixed = TRUE)
  cand[, name_exact := (nzchar(fbname) & (compact(fbname) == compact(full11) | compact(fbname) == compact(short11))) |
                       (nzchar(usname) & (compact(usname) == compact(full11) | compact(usname) == compact(short11)))]
  tokens <- function(x) setdiff(strsplit(x, " ", fixed = TRUE)[[1L]], c("", "da", "de", "del", "do", "dos", "di", "van", "von"))
  token_grade <- function(a, b, full, short) {
    x <- tokens(a)
    u <- tokens(b)
    y <- tokens(full)
    z <- tokens(short)
    if (!length(y) && !length(z)) return(0L)
    xy <- max(length(intersect(x, y)), length(intersect(u, y)), length(intersect(x, z)), length(intersect(u, z)))
    if (xy >= 2L) return(2L)
    as.integer(xy == 1L && any(nchar(intersect(c(x, u), c(y, z))) >= 3L))
  }
  cand[, token := mapply(token_grade, fbname, usname, full11, short11)]
  sig_n <- signatures[, .(shot_games = .N), by = panel_row]
  cand[sig_n, on = "panel_row", shot_games := i.shot_games]
  cand[is.na(shot_games), shot_games := 0L]
  source_sig <- apps[!is.na(match_id_us), .(source_row, match_id_us, shots_11f, goals_11f)]
  stopifnot(!anyDuplicated(source_sig, by = c("source_row", "match_id_us")))
  ev <- merge(cand[, .(panel_row, source_row)], signatures, by = "panel_row", allow.cartesian = TRUE)
  ev[source_sig, on = .(source_row, match_id_us), ":="(in_game = TRUE,
      shot_ok = is.na(i.shots_11f) | i.shots_11f >= us_shots,
      shot_known = !is.na(i.shots_11f) & i.shots_11f >= us_shots,
      goal_ok = is.na(i.goals_11f) | i.goals_11f >= us_goals,
      goal_short = !is.na(i.goals_11f) & i.goals_11f < us_goals)]
  ev[, eligible := in_game %in% TRUE & shot_known %in% TRUE & goal_ok %in% TRUE]
  only <- ev[eligible == TRUE, .N, by = .(panel_row, match_id_us)][N == 1L]
  ev[only, on = .(panel_row, match_id_us), unique_shooter := eligible]
  evidence <- ev[, .(present = sum(in_game %in% TRUE), covers = sum(eligible),
                     unique_shots = sum(unique_shooter %in% TRUE), goal_short = sum(goal_short %in% TRUE)),
                 by = .(panel_row, source_row)]
  cand[evidence, on = .(panel_row, source_row), ":="(present = i.present, covers = i.covers,
                                                      unique_shots = i.unique_shots, goal_short = i.goal_short)]
  cand[is.na(present), ":="(present = 0L, covers = 0L, unique_shots = 0L, goal_short = 0L)]
  rm(ev, source_sig, evidence)
  cand[, missing_shot_games := shot_games - present]
  cand[, score := 75 * name_exact + 9 * token + 6 * bd + 3 * pmin(unique_shots, 6L) +
         10 * covers / pmax(1, present) - 9 * missing_shot_games - 4 * goal_short -
         10 * pmin(dm / pmax(75, Min_Playing * .08), 6) - 3 * pmin(ds, 8L) -
         1.5 * pmin(da, 10L) - 4 * pmin(dg, 6) - .4 * pmin(dshot, 35)]
  # Reciprocal, margin-checked matching, followed by globally consistent exact identity
  # anchors. Weak names need concordant exposure and independent match signatures.
  links <- cand[0][, method := character()]
  accept <- function(pool, rule) {
    if (!nrow(pool)) return(invisible(0L))
    pool <- pool[!links, on = "panel_row"][!links, on = "source_row"]
    setorder(pool, -score)
    pool[, row_gap := if (.N > 1L) score[1L] - score[2L] else Inf, by = panel_row]
    top <- pool[!duplicated(panel_row) & row_gap >= 4]
    top[, src_gap := if (.N > 1L) score[1L] - score[2L] else Inf, by = source_row]
    top <- top[!duplicated(source_row) & src_gap >= 4]
    links <<- rbindlist(list(links, top[, method := rule]), fill = TRUE)
    invisible(nrow(top))
  }
  accept(cand[name_exact & (dm <= 180 | (present >= 8 & missing_shot_games <= 1))], "exact_name")
  anchors <- unique(links[, .(player_id_11f, player_fbid)])
  anchors <- anchors[, .SD[.N == 1L], by = player_id_11f][, .SD[.N == 1L], by = player_fbid]
  cand[anchors, on = .(player_id_11f, player_fbid), anchored := TRUE]
  accept(cand[anchored == TRUE & (dm <= 350 | (shot_games >= 4 & missing_shot_games <= 2))], "identity_other_season")
  accept(cand[bd & token > 0L & dm <= 145 & ds <= 3 & missing_shot_games <= pmax(2L, .12 * shot_games)],
         "birth_name_exposure")
  accept(cand[bd & dm <= 100 & ds <= 2 & da <= 4 & dg <= 1 & shot_games >= 2L &
                missing_shot_games <= pmax(1L, .10 * shot_games) &
                (unique_shots >= 1L | covers >= pmax(2L, .65 * shot_games))], "birth_exposure_exact_matches")
  accept(cand[bd & dm <= 5 & ds == 0L & da <= 1L & dg == 0L & missing_shot_games == 0L], "birth_exact_exposure")
  accept(cand[(bd | token >= 1L) & unique_shots >= 2L & dm <= 250 & ds <= 4L & dg <= 1 &
                missing_shot_games <= pmax(2L, .10 * shot_games)], "unique_shooters")
  identity_conflicts <- links[, .(names_n = uniqueN(fbname[nzchar(fbname)]), births_n = uniqueN(birthfb)), by = player_id_11f][births_n > 1L, player_id_11f]
  links <- links[!player_id_11f %in% identity_conflicts | name_exact]
  stopifnot(!anyDuplicated(links$panel_row), !anyDuplicated(links$source_row))

  panel[links, on = "panel_row", ":="(source_row = i.source_row, player_id_11f = i.player_id_11f, mins11 = i.mins11)]
  app_keys <- c("panel_row", "match_id_us")
  a <- apps[links[, .(source_row, panel_row, player_fbid)], on = "source_row", nomatch = NULL]
  am <- a[!is.na(match_id_us)]
  stopifnot(!anyDuplicated(am, by = app_keys), !anyDuplicated(am, by = c("player_fbid", "match_id_us")))
  shots[, exact := FALSE]
  shots[am, on = app_keys, exact := TRUE]
  stopifnot(!any(shots$panel_row %in% links$panel_row & !shots$exact))
  am[shots, on = app_keys, (outcomes) := mget(paste0("i.", outcomes))]
  for (col in outcomes) set(am, which(is.na(am[[col]])), col, 0)
  panel[, linked := !is.na(source_row)]

  linked <- !is.na(panel$source_row)
  stopifnot(sum(linked) == 9538L, mean(linked) >= .99, all(linked[!is.na(panel$star)]),
            nrow(am) == 264002L, uniqueN(am$Squad_clean) == 160L)
  cat(sprintf("    对齐 %s 场联赛、%s 场球员出场、%s/%s 个球员赛季，覆盖全部 %d 位关注球星。\n",
              nrow(usf), nrow(am), sum(linked), nrow(panel), nrow(stars)))
  list(appearances = am, all_apps = apps, fixtures = usf)
}

build_match_covariates <- function(aligned, p, shots) {
  a <- aligned$appearances
  fixtures <- aligned$fixtures
  clubs_key <- c("Comp", "Season_End_Year", "Squad_clean")
  w_names <- MATCH_ROLE_WEIGHTS
  roles <- c("WF", "WAM", "AM", "WM", "CM_DM", "DEF")
  ix <- a$panel_row
  a[, ":="(Pos = p$Pos[ix], comp_season = p$comp_season[ix], exposure = minutes_played / 90)]
  stopifnot(!any(a$starter_role == "GK", na.rm = TRUE), all(a$is_2cf_xi == (a$n_cf_xi >= 2L)))
  all_starts <- aligned$all_apps[started == 1L,
                            .(player_id_11f, Season_End_Year, starter_role)]
  season_role <- all_starts[, setNames(lapply(roles, function(r) mean(starter_role == r)), w_names),
                            by = .(player_id_11f, Season_End_Year)]
  career_role <- all_starts[, setNames(lapply(roles, function(r) mean(starter_role == r)), w_names),
                            by = player_id_11f]
  a[, (w_names) := lapply(roles, function(r) as.numeric(starter_role == r))]
  a[started == 0L, role_source := "FBref_pos"]
  a[started == 1L, role_source := "match_start"]
  a[career_role, on = "player_id_11f", (w_names) := Map(function(original, fill)
      fifelse(started == 0L, fill, original), mget(w_names), mget(paste0("i.", w_names)))]
  a[career_role, on = "player_id_11f", role_source := fifelse(started == 0L, "career_starts", role_source)]
  a[season_role, on = .(player_id_11f, Season_End_Year), (w_names) := Map(function(original, fill)
      fifelse(started == 0L, fill, original), mget(w_names), mget(paste0("i.", w_names)))]
  a[season_role, on = .(player_id_11f, Season_End_Year), role_source := fifelse(started == 0L, "season_starts", role_source)]
  stopifnot(all(rowSums(a[started == 1L, ..w_names]) %in% 0:1))

  fill_match_role_fallback(a)
  stopifnot(all(rowSums(a[, ..w_names]) <= 1 + 1e-12), all(as.matrix(a[, ..w_names]) >= 0))

  s_against <- shots[, .(S_conceded = .N, xG_conceded = sum(xG)),
                    by = .(match_id_us = match_id, Squad_clean = Opp_Squad_clean)]
  schedule <- rbindlist(list(
    fixtures[, .(Comp, Season_End_Year, match_id_us, Squad_clean = Home_Squad_clean)],
    fixtures[, .(Comp, Season_End_Year, match_id_us, Squad_clean = Away_Squad_clean)]
  ))
  stopifnot(nrow(schedule) == 2L * 18083L, !anyDuplicated(schedule, by = c("match_id_us", "Squad_clean")))
  schedule[, ":="(S_conceded = 0L, xG_conceded = 0)]
  schedule[s_against, on = .(match_id_us, Squad_clean),
           ":="(S_conceded = i.S_conceded, xG_conceded = i.xG_conceded)]
  stopifnot(sum(schedule$S_conceded) == nrow(shots))
  schedule[, ":="(total_S = sum(S_conceded), total_xG = sum(xG_conceded), n_lmo = .N - 1L),
           by = clubs_key]
  schedule[, ":="(lmo_S = (total_S - S_conceded) / n_lmo,
                  lmo_xG = (total_xG - xG_conceded) / n_lmo)]
  schedule[, lmo_q := lmo_xG / pmax(lmo_S, 1e-6)]
  # Directly recalculate every omission from the other fixtures as an independent check.
  check <- schedule[, .(dS = max(abs(lmo_S - vapply(seq_len(.N), function(i) mean(S_conceded[-i]), 0))),
                        dx = max(abs(lmo_xG - vapply(seq_len(.N), function(i) mean(xG_conceded[-i]), 0)))),
                    by = clubs_key]
  stopifnot(max(check$dS, check$dx) < 1e-12, all(schedule$lmo_S > 0), all(schedule$lmo_q > 0))
  a[schedule, on = .(match_id_us, Squad_clean),
    ":="(own_S = i.lmo_S, own_q = i.lmo_q)]
  a[schedule, on = .(match_id_us, Opp_Squad_clean = Squad_clean),
    ":="(opp_S = i.lmo_S, opp_q = i.lmo_q)]
  for (nm in c("own_S", "own_q", "opp_S", "opp_q")) {
    prefix <- paste0("log_", nm, "A_lmo_c")
    a[, (prefix) := log(get(nm)) - mean(log(get(nm)))]
  }
  fbteam <- as.data.table(readRDS("data/fbref_big5_season/big5_team_standard.rds"))[
    Team_or_Opponent == "team" & Season_End_Year %in% 2015:2024,
    .(Comp = as.character(Comp), Season_End_Year, Squad_clean = normalize_squad(Squad), Poss)]

  stopifnot(!anyDuplicated(fbteam, by = clubs_key), !anyNA(fbteam$Poss))
  a[fbteam, on = clubs_key, own_Poss := i.Poss]
  a[fbteam, on = .(Comp, Season_End_Year, Opp_Squad_clean = Squad_clean), opp_Poss := i.Poss]
  stopifnot(all(a$own_Poss == p$team_Poss[ix]), !anyNA(a$opp_Poss))
  a[, ":="(own_Poss_c = own_Poss - mean(own_Poss), opp_Poss_c = opp_Poss - mean(opp_Poss))]
  setorder(a, comp_season, Squad_clean, match_id_us, panel_row)
  a
}

match_dt <- build_match_covariates(align_match_panel(dt, us_np, us_mapped, us_map), dt, us_np)
rate_cols <- paste0("oof_", MATCH_BENCHMARK_TOTALS, "_rate")
cat("    拟合 M2b_Pure：160 家俱乐部留一法，四个逐场目标。\n")
match_fit <- fit_match_ppml_oof(match_model_rhs(), match_dt)
match_dt[, (rate_cols) := as.data.table(match_fit$rate)]
match_sums <- sum_match_predictions(match_dt, match_fit$rate)
matched <- as.integer(rownames(match_sums))
dt[, is_match_ppml := seq_len(.N) %in% matched]
stopifnot(sum(dt$is_match_ppml) == 9538L, sum(!dt$is_match_ppml) == 87L)

# 无逐场链接的 87 行使用同一俱乐部折的赛季 PPML，只使用可用的球队环境变量。
unlinked <- which(!dt$is_match_ppml)
fallback <- copy(dt)[, exposure := Mins_90]
fallback_rhs <- "team_Poss_c + log_own_SA_c + log_own_qA_c + comp_season"
fallback_design <- make_match_design(fallback_rhs, fallback)
fallback_blocks <- prepare_match_blocks(fallback_design, fallback, MATCH_PPML_TARGETS)
coef_summary <- rbindlist(lapply(seq_along(MATCH_PPML_TARGETS), function(j) {
  target <- MATCH_PPML_TARGETS[j]
  total <- numeric(nrow(dt))
  total[matched] <- match_sums[, j]
  full_fallback <- fit_match_ppml(fallback_blocks, target)
  for (club in unique(dt$Squad_clean[unlinked])) {
    te <- unlinked[dt$Squad_clean[unlinked] == club]
    fit <- fit_match_ppml(fallback_blocks, target, club, full_fallback$beta, full_fallback$h)
    total[te] <- predict_match_ppml(fit, fallback_design, te) * dt$Mins_90[te]
  }
  stopifnot(all(is.finite(total)), all(total > 0))
  set(dt, j = MATCH_BENCHMARK_TOTALS[j], value = total)
  match_metrics <- weighted_rate_metrics(match_dt[[target]] / match_dt$exposure,
                                         match_fit$rate[, j], match_dt$exposure)
  season_metrics <- weighted_rate_metrics(dt[[target]] / dt$Mins_90, total / dt$Mins_90, dt$Mins_90)
  matched_metrics <- weighted_rate_metrics(dt[[target]][matched] / dt$Mins_90[matched],
                                           total[matched] / dt$Mins_90[matched], dt$Mins_90[matched])
  full <- match_fit$full[[target]]
  design <- match_fit$design
  mu <- predict_match_ppml(full, design, seq_len(nrow(match_dt))) * match_dt$exposure
  phi <- sum((match_dt[[target]] - mu)^2 / mu) / (nrow(match_dt) - ncol(design$x))
  tab <- summarize_match_ppml(full, design, match_dt, target, "M2b_Pure")$coef[
    !term_group %in% c("(Intercept)", "comp_season")]
  tab[, ":="(n_obs = nrow(match_dt), match_oof_w_rmse = match_metrics[["rmse"]],
             match_oof_w_r2 = match_metrics[["r2"]], season_oof_w_rmse = season_metrics[["rmse"]],
             season_oof_w_r2 = season_metrics[["r2"]],
             matched_season_oof_w_rmse = matched_metrics[["rmse"]],
             matched_season_oof_w_r2 = matched_metrics[["r2"]],
             dispersion_phi = phi, fold1_max_rate_diff = match_fit$fold1_error[[j]])]
  tab
}))
stopifnot(sum(dt$S_total) == sum(agg_us[
  dt, on = .(player_fbid, Season_End_Year, Squad_clean, Comp), S_off + S_on], na.rm = TRUE))
attr(match_dt, "ppml_fold1_error") <- match_fit$fold1_error

# ------------------------------------------------------------------------------
# 4. 精确恒等式三分解（数量超额 + 位置质量超额 = xG - xxG，再加效率端 G - xG）
# ------------------------------------------------------------------------------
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
  "xG_off", "xxG_off", "xG_on", "xxG_on", "xG_total",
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
  "is_match_ppml", "team_Poss", "own_SA_90", "own_npxGA_90", "own_qA",
  "S_total", "xShots_total", "S_excess", "S_off", "xShots_off", "S_on", "xShots_on",
  "xG_off", "xxG_off", "xG_on", "xxG_on", "My_xG_off", "My_xG_on", "G_np_shot", "PKwon",
  "off_qty_90", "off_qual_90", "off_total_90", "on_qty_90", "on_qual_90", "on_total_90",
  "qty_total_90", "qual_total_90", "vol_total_90", "eff_total_90",
  "net_goal_contrib_90", "S_excess_90", "teammates_att_S_excess_90", "teammates_all_S_excess_90"
)
fwrite(dt[, ..export_cols][order(-net_goal_contrib_90)], "output/tables/02_main10yr_player_decomposition.csv", bom = TRUE)
fwrite(coef_summary, "output/tables/02a_main10yr_ppml_summary.csv", bom = TRUE)
saveRDS(dt, "cache/unified_10yr_decomp_panel.rds")
saveRDS(match_dt, "cache/match_10yr_panel.rds")

cat(sprintf("=== [Step 2] 完成！10 季完整 PPML 主面板样本=%d 行 (%d–%d, %d 队)，恒等式误差 < 1e-8 ===\n",
            nrow(dt), min(dt$Season_End_Year), max(dt$Season_End_Year), uniqueN(dt$Squad_clean)))
