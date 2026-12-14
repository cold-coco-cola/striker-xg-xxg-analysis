suppressPackageStartupMessages(library(data.table))

source("R/helpers.R", encoding = "UTF-8")
ensure_project_dirs()
ensure_11footy_cache()

us_cache <- "cache/understat_shots_clean.rds"
if (!file.exists(us_cache)) {
  us_files <- sort(list.files("data/understat_shots", pattern = "\\.rds$", full.names = TRUE))
  us_dt <- rbindlist(lapply(us_files, readRDS), use.names = TRUE, fill = TRUE)
  us_dt <- us_dt[season %in% 2014:2024]
  us_dt[, league_clean := normalize_league(league)]

  # 关键修复：Understat 2014-2021 主客队标识在 h_a，2022-2024 切换到 home_away
  us_dt[, ha_clean := ifelse(!is.na(h_a) & nzchar(trimws(h_a)), trimws(h_a), trimws(home_away))]
  stopifnot(sum(is.na(us_dt$ha_clean) | !(us_dt$ha_clean %in% c("h", "a"))) == 0L)
  us_dt[, `:=`(
    Squad_clean = normalize_squad(ifelse(ha_clean == "h", home_team, away_team)),
    Opp_Squad_clean = normalize_squad(ifelse(ha_clean == "h", away_team, home_team)),
    Season_End_Year = as.integer(season) + 1L, Comp = league_clean,
    is_pen = (situation == "Penalty"), is_dfk = (situation == "DirectFreekick"),
    is_own_goal = (result == "OwnGoal"), is_goal = (result == "Goal"))]
  geom_m <- understat_to_meters(us_dt$X, us_dt$Y)
  us_dt[, `:=`(
    x_m = geom_m$x_m, y_m = geom_m$y_m, dist_m = geom_m$dist_m, angle_rad = geom_m$angle_rad,
    dist_m_cap = pmin(pmax(geom_m$dist_m, 0.5), 45.0),
    angle_cap = pmin(pmax(geom_m$angle_rad, 0.02), 2.80), is_head = (shotType == "Head"),
    is_other_body = (shotType == "OtherBodyPart"))]
  us_dt[, situation_clean := factor(
    ifelse(situation %in% c("OpenPlay", "FromCorner", "SetPiece"), situation, "Other"),
    levels = c("OpenPlay", "FromCorner", "SetPiece", "Other"))]
  actions <- c("Pass", "Cross", "Throughball", "Chipped", "Rebound", "TakeOn", "BallRecovery", "Aerial")
  us_dt[, lastAction_group := factor(fcase(lastAction %in% actions, lastAction,
    lastAction %in% c("LayOff", "HeadPass"), "LayOff_HeadPass", default = "Other_None"),
    levels = c(actions, "LayOff_HeadPass", "Other_None"))]

  # 关键修复：Rebound（82.8% 无助攻者记录）与 Aerial 属于无球补射/争顶抢点，不受 player_assisted 非空限制
  assisted_pass_actions <- c("Pass", "Cross", "Throughball", "Chipped", "LayOff", "HeadPass")
  has_assister <- !is.na(us_dt$player_assisted) & nzchar(trimws(us_dt$player_assisted))
  us_dt[, shot_mode_us := ifelse(
    lastAction %in% c("Rebound", "Aerial") | (has_assister & lastAction %in% assisted_pass_actions),
    "offball", "onball")]
  saveRDS(us_dt, us_cache)
}

fb_shots_cache <- "cache/fbref_shots_clean.rds"
if (!file.exists(fb_shots_cache)) {
  fb_files <- sort(list.files("data/fbref_match_shooting", pattern = "\\.csv$", full.names = TRUE))
  fb_dt <- rbindlist(lapply(fb_files, fread, encoding = "UTF-8"), use.names = TRUE, fill = TRUE)
  fb_dt <- fb_dt[Season_End_Year %in% 2018:2025]
  country_to_comp <- c(ENG = "Premier League", ESP = "La Liga", ITA = "Serie A", GER = "Bundesliga", FRA = "Ligue 1")
  fb_dt[, Comp := unname(country_to_comp[Country])]
  fb_dt[, player_fbid := extract_fbid(Player_Href)]
  fb_dt[, player_clean := clean_player_name(Player)]
  fb_dt[, Squad_clean := normalize_squad(Squad)]
  fb_dt[, xG := as.numeric(xG)]
  fb_dt[, PSxG := as.numeric(PSxG)]
  fb_dt[, PSxG0 := ifelse(is.na(PSxG), 0, PSxG)]
  fb_dt[, is_pen := grepl("\\(pen\\)", Player)]
  fb_dt[, is_dfk := grepl("Free kick", Notes, ignore.case = TRUE)]
  fb_dt[, is_goal := (Outcome == "Goal")]
  sca_p_clean <- clean_player_name(fb_dt$Player_SCA_1)
  is_teammate_pass <- !is.na(sca_p_clean) & nzchar(sca_p_clean) &
    (sca_p_clean != fb_dt$player_clean) &
    (fb_dt$Event_SCA_1 %in% c("Pass (Live)", "Pass (Dead)"))
  is_rebound <- (fb_dt$Event_SCA_1 == "Shot")
  fb_dt[, shot_mode := ifelse(is_teammate_pass | is_rebound, "offball", "onball")]
  saveRDS(fb_dt, fb_shots_cache)
}

#    重要：此处不取任何商业 Opta xG，仅提取出场分钟、位置、年龄、造点与球队控球率
panel_11_cache <- "cache/unified_11yr_panel.rds"
map_11_cache   <- "cache/us_fbref_player_map.rds"
need_11_rebuild <- !file.exists(panel_11_cache) || !file.exists(map_11_cache)

if (need_11_rebuild) {
  read_fb_11 <- function(fname, cols) {
    dt <- as.data.table(readRDS(file.path("data/fbref_big5_season", fname)))
    dt <- dt[Season_End_Year %in% 2015:2025]
    dt[, player_fbid := extract_fbid(Url)]
    dt[, Squad_clean := normalize_squad(Squad)]
    keep <- intersect(c("player_fbid", "Season_End_Year", "Squad_clean", "Comp", cols), names(dt))
    dt <- dt[, ..keep]
    unique(dt, by = c("player_fbid", "Season_End_Year", "Squad_clean", "Comp"))
  }
  std_11 <- read_fb_11(
    "big5_player_standard.rds",
    c("Player", "Pos", "Age", "MP_Playing", "Min_Playing", "Mins_Per_90_Playing",
      "Gls", "Ast", "G_minus_PK", "PK", "PKatt"))
  misc_11 <- read_fb_11("big5_player_misc.rds", c("PKwon", "Off", "Fld", "Won_Aerial", "Lost_Aerial"))
  key_cols <- c("player_fbid", "Season_End_Year", "Squad_clean", "Comp")
  panel11 <- merge(std_11, misc_11, by = key_cols, all.x = TRUE)
  panel11[, pos_group := assign_pos_group(Pos)]
  panel11[, age_num := parse_fbref_age(Age)]
  panel11[, k_nm := norm_player_ascii(Player)]
  tstd <- as.data.table(readRDS("data/fbref_big5_season/big5_team_standard.rds"))
  tstd <- tstd[Season_End_Year %in% 2015:2025 & Team_or_Opponent == "team"]
  tstd[, Squad_clean := normalize_squad(Squad)]
  t_keys <- c("Season_End_Year", "Squad_clean", "Comp")
  team_ctx <- unique(tstd[, .(
    Season_End_Year, Squad_clean, Comp,
    team_Mins_90 = as.numeric(Mins_Per_90_Playing), team_Poss = as.numeric(Poss),
    team_Gls = as.numeric(Gls)
  )], by = t_keys)
  fw_density <- panel11[, .(
    fw_mins90_team = sum(Min_Playing[pos_group == "FW"] / 90, na.rm = TRUE)
  ), by = t_keys]
  team_ctx <- merge(team_ctx, fw_density, by = t_keys, all.x = TRUE)
  team_ctx[is.na(fw_mins90_team), fw_mins90_team := 0]
  team_ctx[, team_FW_Mins_Share := fw_mins90_team / pmax(team_Mins_90, 1)]
  panel11 <- merge(panel11, team_ctx, by = t_keys, all.x = TRUE)
  stopifnot(
    sum(is.na(panel11$team_Poss)) == 0L,
    sum(is.na(panel11$team_Mins_90)) == 0L,
    sum(is.na(panel11$team_FW_Mins_Share)) == 0L)

  # 三阶段对齐 Understat 球员 <-> FBref 球员（同队×同赛季×同联赛内部对齐）
  us_raw <- readRDS(us_cache)
  us_ps <- us_raw[, .(
    us_shots = .N, us_gls = sum(is_goal),
    us_name = names(sort(table(player), decreasing = TRUE))[1]
  ), by = .(player_id, Squad_clean, Season_End_Year, Comp)]
  us_ps[, k_nm_raw := norm_player_ascii(us_name)]
  PLAYER_ASCII_ALIAS <- c(
    "kylian mbappe lottin"     = "kylian mbappe", "heung min son"            = "son heung min",
    "alexjandro gomez"         = "papu gomez", "alejandro gomez"          = "papu gomez",
    "chicharito"               = "javier hernandez", "carlos henrique casemiro" = "casemiro",
    "rodrigo hernandez"        = "rodri", "vinicius junior"          = "vinicius junior",
    "vinicius paula"           = "vinicius junior", "rafael alcantara"         = "rafinha",
    "gabriel fernando"         = "gabriel jesus", "joao felix sequeira"      = "joao felix",
    "bruno borges fernandes"   = "bruno fernandes", "pedro gonzalez"           = "pedri",
    "pablo gaviria"            = "gavi", "jeremy doku"              = "jeremy doku",
    "benjamin bourigeaud"      = "benjamin bourigeaud")
  us_ps[, k_nm := ifelse(k_nm_raw %in% names(PLAYER_ASCII_ALIAS),
                         PLAYER_ASCII_ALIAS[k_nm_raw], k_nm_raw)]

  # 预构建 FBref 查找池（同队×同季）
  fb_pool <- panel11[, .(player_fbid, Player, k_nm, Min_Playing, Gls, Squad_clean, Season_End_Year, Comp)]
  # 每个 (Squad_clean, Season_End_Year, Comp, k_nm) 若极端有重复，保留出场最多者
  fb_pool_uniq <- fb_pool[order(-Min_Playing)][, .SD[1], by = .(Squad_clean, Season_End_Year, Comp, k_nm)]

  # Stage 1: 精确 ASCII 匹配（经标准别名字典）
  m1 <- merge(
    us_ps,
    fb_pool_uniq[, .(Squad_clean, Season_End_Year, Comp, k_nm, player_fbid_s1 = player_fbid)],
    by = c("Squad_clean", "Season_End_Year", "Comp", "k_nm"), all.x = TRUE)

  # 同细胞下建立已知 player_id -> player_fbid 跨季记忆字典（利用全时期高置信 Stage 1 匹配反推别名）
  id_fb_bridge <- m1[!is.na(player_fbid_s1), .(n_yr = .N), by = .(player_id, player_fbid = player_fbid_s1)][
    order(player_id, -n_yr)
  ][, .SD[1], by = player_id]
  m1 <- merge(m1, id_fb_bridge[, .(player_id, player_fbid_bridge = player_fbid)], by = "player_id", all.x = TRUE)
  # 只有当 bridge 的 player_fbid 在当季当队 fb_pool 中确实存在时，才启用 Stage 2 跨季 ID 桥接
  fb_cell_exist <- unique(fb_pool[, .(Squad_clean, Season_End_Year, Comp, player_fbid, exist_flag = 1L)])
  m1 <- merge(
    m1, fb_cell_exist,
    by.x = c("Squad_clean", "Season_End_Year", "Comp", "player_fbid_bridge"),
    by.y = c("Squad_clean", "Season_End_Year", "Comp", "player_fbid"), all.x = TRUE)
  m1[, player_fbid := ifelse(!is.na(player_fbid_s1), player_fbid_s1,
                             ifelse(!is.na(exist_flag), player_fbid_bridge, NA_character_))]

  # Stage 3: 对仍未匹配的高射门/有出场记录，在同一 (Squad_clean, Season_End_Year, Comp) 内做词元包含 + 编辑距离贪心 1-to-1 匹配
  unm_cells <- unique(m1[is.na(player_fbid), .(Squad_clean, Season_End_Year, Comp)])
  if (nrow(unm_cells) > 0L) {
    matched_pairs <- vector("list", nrow(unm_cells))
    for (idx in seq_len(nrow(unm_cells))) {
      cl <- unm_cells[idx]
      used_fb <- m1[Squad_clean == cl$Squad_clean & Season_End_Year == cl$Season_End_Year &
                      Comp == cl$Comp & !is.na(player_fbid), player_fbid]
      cand_fb <- fb_pool[Squad_clean == cl$Squad_clean & Season_End_Year == cl$Season_End_Year &
                           Comp == cl$Comp & !(player_fbid %in% used_fb)]
      cand_us <- m1[Squad_clean == cl$Squad_clean & Season_End_Year == cl$Season_End_Year &
                      Comp == cl$Comp & is.na(player_fbid)]
      if (nrow(cand_fb) == 0L || nrow(cand_us) == 0L) next
      # 计算相似度矩阵并贪心对齐
      cand_us <- cand_us[order(-us_shots)]
      res_cell <- list()
      avail_fb <- rep(TRUE, nrow(cand_fb))
      for (u_i in seq_len(nrow(cand_us))) {
        uk <- cand_us$k_nm[u_i]
        u_toks <- strsplit(uk, " ", fixed = TRUE)[[1]]
        u_gls <- cand_us$us_gls[u_i]
        if (!any(avail_fb)) break
        scores <- vapply(which(avail_fb), function(f_i) {
          fk <- cand_fb$k_nm[f_i]
          f_toks <- strsplit(fk, " ", fixed = TRUE)[[1]]
          tok_ov <- length(intersect(u_toks, f_toks)) / max(1, min(length(u_toks), length(f_toks)))
          # 允许如 "gomez" 在 "alejandro gomez" 内或无空格缩写匹配
          sub_hit <- as.numeric(grepl(paste0("\\b", u_toks[length(u_toks)], "\\b"), fk) ||
                                  grepl(paste0("\\b", f_toks[length(f_toks)], "\\b"), uk))
          ad <- utils::adist(uk, fk)[1, 1] / max(nchar(uk), nchar(fk), 1)
          gls_pen <- abs(u_gls - cand_fb$Gls[f_i]) * 0.05
          (1 - ad) + 0.6 * tok_ov + 0.3 * sub_hit - gls_pen
        }, numeric(1))
        best_pos <- which(avail_fb)[which.max(scores)]
        best_sc  <- max(scores)
        # 严格阈值：只有词元重合或拼写接近才允许对齐，杜绝乱配
        fk_best <- cand_fb$k_nm[best_pos]
        f_toks_b <- strsplit(fk_best, " ", fixed = TRUE)[[1]]
        has_shared_tok <- length(intersect(u_toks, f_toks_b)) >= 1L
        ad_best <- utils::adist(uk, fk_best)[1, 1] / max(nchar(uk), nchar(fk_best), 1)
        if ((has_shared_tok && best_sc >= 0.85) || ad_best <= 0.25) {
          avail_fb[best_pos] <- FALSE
          res_cell[[length(res_cell) + 1L]] <- data.table(
            player_id = cand_us$player_id[u_i], Squad_clean = cl$Squad_clean,
            Season_End_Year = cl$Season_End_Year, Comp = cl$Comp,
            fbid_s3 = cand_fb$player_fbid[best_pos])
        }
      }
      if (length(res_cell) > 0L) matched_pairs[[idx]] <- rbindlist(res_cell)
    }
    s3_map <- rbindlist(matched_pairs)
    if (nrow(s3_map) > 0L) {
      m1 <- merge(m1, s3_map, by = c("player_id", "Squad_clean", "Season_End_Year", "Comp"), all.x = TRUE)
      m1[is.na(player_fbid) & !is.na(fbid_s3), player_fbid := fbid_s3]
    }
  }

  # 同一 player_fbid 若在极端极少数边角出现同队同季双映射，保留射门最多映射或由上层按 (player_fbid, Squad, Season, Comp) 汇总
  map_dt <- m1[!is.na(player_fbid), .(player_id, player_fbid, Squad_clean, Season_End_Year, Comp, us_shots)]
  shot_match_rate <- sum(map_dt$us_shots) / sum(m1$us_shots)
  stopifnot(shot_match_rate >= 0.98)
  panel11[, k_nm := NULL]
  saveRDS(panel11, panel_11_cache)
  saveRDS(map_dt[, .(player_id, player_fbid, Squad_clean, Season_End_Year, Comp)], map_11_cache)
}

if (!all(file.exists(file.path("cache", c("sb1516_shots_enriched.rds", "sb1516_possessions_stints.rds"))))) {
  stop("The StatsBomb 2015/16 shot and possession caches are required.")
}
