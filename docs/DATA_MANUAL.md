# 足球数据分析公开数据集本地手册（DATA MANUAL）

> **说明**：本手册记录存放在 `data/` 目录下的全部本地公开数据集的目录结构、实测规模、赛季覆盖、字段字典、坐标系与常见踩坑点，供后续用 R 自主开展探索与建模时快速查阅。所有数据规模、行数、列名与枚举值均经本地元数据脚本实测核验（11footy 加入前约 9.29 GiB，新增规模见 2.8 节）。

---

## 一、总览与目录结构

### 1.1 工作区目录树

```text
striker-xg-xxg-analysis/
├── docs/DATA_MANUAL.md                # 本数据手册
├── scripts\
│   ├── download_datasets.py           # 断点续传下载与自动解压脚本
│   ├── extract_11footy_matches.py     # 从 SQLite 提取逐场赛程和出场记录
│   ├── inspect_rds_metadata.R         # .rds 文件元数据扫描脚本
│   └── inspect_raw_metadata.py        # .csv / .json 元数据扫描脚本
└── data\                              # 本地数据包根目录
    ├── understat_shots\               # [132.50 MB] 5 个 .rds (2014–2025 五大联赛逐次射门)
    ├── fbref_big5_season\             # [ 97.24 MB] 21 个 .rds (2010–2026 五大联赛赛季汇总)
    ├── fbref_match_shooting\          # [ 88.07 MB] 5 个 .csv (2018–2026 五大联赛逐场射门)
    ├── fbref_match_summary\           # [ 31.52 MB] 10 个 .csv (五大联赛逐场汇总)
    ├── fotmob_match_details\          # [103.34 MB] 8 个 .rds (欧冠/欧联/欧洲杯/五大联赛射门图)
    ├── wyscout_2017_18\               # [1007.54 MB] 24 个文件 (17/18 五大联赛+18世界杯+16欧洲杯全事件)
    ├── statsbomb\                     # [7964.49 MB] 4,233 个文件 (1,955 场全事件 + 293 场 360 空间帧)
    ├── skillcorner\                   # [ 89.56 MB] 61 个文件 (20 场澳超追踪衍生动态事件, 含 off_ball_run)
    └── 11footy/                       # 五大联赛与球员主表共 6 个 SQLite 库
```

### 1.2 数据源全景速查表

| 本地目录 | 数据来源 | 覆盖赛事与赛季 | 数据颗粒度 | 实测规模 | 文件格式 | 原生 xG / 空间信息 |
| :--- | :--- | :--- | :--- | :--- | :--- | :--- |
| `understat_shots/` | Understat（经 `worldfootballR_data` 归档） | 五大联赛 `2014`–`2025`（**11 完整季** + 25/26 开头） | 逐次射门 | 502,406 脚射门 | `.rds` | 含 `xG`、`X/Y`、`lastAction` |
| `fbref_big5_season/` | FBref/Opta 历史归档 | 五大联赛 `2010`–`2025/26`（`xG` 列自 `2018` 起） | 球员/球队赛季汇总 | 21 张表 | `.rds` | 含 `npxG`、禁区触球、`PrgR`、`On-Off` |
| `fbref_match_shooting/` | FBref 历史归档 | 五大联赛 `2018`–`2025`（英超含 `2026` 开头） | 逐次射门（带 SCA） | 343,922 脚射门 | `.csv` | 含 `xG`、`PSxG`、`Distance`、`SCA1/2` |
| `fbref_match_summary/` | FBref 历史归档 | 五大联赛球队(`2018–2026`) / 球员(`2025–2026`) | 逐场汇总 | 10 张表 | `.csv` | 含 `xG`、`npxG`、`Touches`、`PrgC/P` |
| `fotmob_match_details/` | FotMob 历史归档 | 欧冠/欧联/欧洲杯/五大联赛（约 2022–2024/25） | 逐次射门 | 226,191 脚射门 | `.rds` | 含 `expected_goals`、`PSxG`、是否在禁区 |
| `wyscout_2017_18/` | Wyscout Open Dataset (Figshare) | 17/18 五大联赛 + 2018 世界杯 + 2016 欧洲杯 | 逐次比赛事件 | 1,941 场 / 325.1 万事件 | `.json` + `.csv` | **无原生 `xG`**，含 `[0,100]` 起止坐标 |
| `statsbomb/` | Hudl StatsBomb Open Data | 2024/2020 欧洲杯、2022/2018 世界杯、2024 美洲杯、15/16 四大联赛整季+药厂、欧冠决赛等 | 逐次事件 + 阵容 + 360 空间帧 | 1,955 场（含 **293 场 360**） | `.json` | 含 `statsbomb_xg`、`freeze_frame`、`under_pressure` |
| `skillcorner/` | SkillCorner Open Data | 2024/25 澳超（2024-11 至 2025-05） | 10Hz 追踪衍生动态事件 | 20 场 / 94,361 动态事件 | `.csv` + `.json` | **9,898 条明确标注的 `off_ball_run`** |

| `11footy/` | fm-devlab 社区阵容档案 | 分析窗口为五大联赛 2014/15–2023/24 | 赛程、阵型、首发位置与球员出场 | 18,085 条常规赛赛程、521,790 次出场 | `.db.xz` / `.db` | 主线使用阵容与出场，射门目标来自 Understat |

---

## 二、各数据集详细说明

### 2.1 `understat_shots/`（五大联赛长周期逐次射门）

- **文件清单（共 5 个，132.50 MB，总计 502,406 行 × 22 列）**：
  - `epl_shot_data.rds`（28.27 MB，107,838 行）
  - `la_liga_shot_data.rds`（26.25 MB，100,188 行）
  - `serie_a_shot_data.rds`（28.71 MB，110,026 行）
  - `bundesliga_shot_data.rds`（24.15 MB，88,214 行）
  - `ligue_1_shot_data.rds`（25.12 MB，96,140 行）
- **赛季与日期范围**：
  - `season` 取值 `2014` 至 `2025`（Understat 以**赛季起始年份**命名，如 `2014` 代表 `2014/15`）。
  - **完整性提醒**：`2014`–`2024`（即 2014/15 至 2024/25）为**完整 11 个赛季**（例如英超每年约 9,200–10,500 脚射门）；`2025`（2025/26）因档案于 `2025-09-18` 冻结，仅包含截至 `2025-09-15` 的开局前几轮数据（例如英超 `2025` 仅 914 行）。
- **核心字段（共 22 列）**：
  - 标识与赛果：`league`, `season`, `match_id`, `date`, `home_team`, `away_team`, `home_goals`, `away_goals`, `h_a`, `home_away`, `minute`, `id`
  - 球员与助攻：`player`, `player_id`, `player_assisted`（若为无助攻/带球自创造可能为空字符串或 `NA`）
  - 射门与质量：`X`, `Y`（归一化坐标 `0–1`，越接近 `X=1` 越接近对方球门线，`Y=0.5` 为球门中路）、`xG`、`result`（`Goal`, `SavedShot`, `MissedShots`, `BlockedShot`, `ShotOnPost`, `OwnGoal`）
  - 动作上下文：`situation`（`OpenPlay`, `FromCorner`, `SetPiece`, `DirectFreekick`, `Penalty`）、`shotType`（`RightFoot`, `LeftFoot`, `Head`, `OtherBodyPart`）、`lastAction`（包含 `Pass`, `Cross`, `Throughball`, `Chipped`, `LayOff`, `HeadPass`, `Rebound`, `TakeOn`, `BallRecovery`, `Aerial`, `None` 等 40 种枚举值）
- **避坑提醒**：`la_liga`、`ligue_1`、`serie_a` 文件内 `league` 列的写法随年份同时存在 `"La liga"` 与 `"La_liga"`、`"Ligue 1"` 与 `"Ligue_1"`、`"Serie A"` 与 `"Serie_A"`，筛选时建议直接按文件名区分或先统一替换空格/下划线。

---

### 2.2 `fbref_big5_season/`（五大联赛多赛季球员 & 球队汇总表）

- **文件清单（共 21 个 `.rds`，97.24 MB，10 张球员表 + 11 张球队表）**：

| 文件名 | 大小 | 行数 × 列数 | `Season_End_Year` 实测跨度 | 核心内容 |
| :--- | :---: | :---: | :---: | :--- |
| `big5_player_standard.rds` | 17.25 MB | 46,258 × 38 | `2010–2026` | 出场、进球、助攻、点球、`xG`/`npxG`/`xAG`、`PrgC`/`PrgP`/`PrgR` |
| `big5_player_shooting.rds` | 13.36 MB | 46,258 × 27 | `2010–2026` | 射门数、射正数、平均射门距离 `Dist_Standard`、`xG`/`npxG`、`G-xG` |
| `big5_player_playing_time.rds` | 16.90 MB | 52,906 × 31 | `2010–2026` | 上场时间、首发/替补、`On_minus_Off`（在场 vs 不在场净胜球与净预期进球） |
| `big5_player_misc.rds` | 12.26 MB | 43,588 × 26 | `2010–2025` | 越位 `Off`、传中 `Crs`、造犯规 `Fld`、**造点 `PKwon`**、送点 `PKcon`、抢回球权 `Recov`、争顶胜负 |
| `big5_player_passing.rds` | 8.92 MB | 24,413 × 37 | `2018–2026` | 短/中/长传成功率、`xA`/`xAG`、关键传球 `KP`、入进攻三区/禁区传球 `PPA`、`CrsPA`、`PrgP` |
| `big5_player_passing_types.rds` | 6.68 MB | 24,403 × 25 | `2018–2026` | 传球方式分布（直塞 `TB_Pass`、传中 `Crs_Pass`、转移 `Sw_Pass`、越位结果 `Off_Outcomes`） |
| `big5_player_possession.rds` | 7.12 MB | 21,743 × 32 | `2018–2025` | 各区域触球（**`Att Pen_Touches` 进攻禁区触球**、`Att 3rd`）、过人、`Carries`/`CPA_Carries`、**接球 `Rec_Receiving` 与推进接球 `PrgR_Receiving`** |
| `big5_player_defense.rds` | 6.13 MB | 21,743 × 26 | `2018–2025` | 分区域抢断、挑战过人拦截、封堵、解围 |
| `big5_player_keepers.rds` | 0.97 MB | 3,289 × 28 | `2010–2025` | 门将基础扑救与点球扑救 |
| `big5_player_keepers_adv.rds` | 0.57 MB | 1,580 × 36 | `2018–2025` | 门将高阶指标（`PSxG`、防传中、出击清道夫） |
| `big5_team_*.rds`（共 11 张） | 0.38–1.10 MB | 1,560 或 3,128 行 | `2018–2025` 或 `2010–2025` | 对应球队级数据（含进攻方与对手方 `Team_or_Opponent`，其中 `big5_team_gca.rds` 含射门创造动作 `SCA` 与进球创造动作 `GCA` 细分类） |

- **重要完整性与版本跨度提醒**：
  1. FBref 以**赛季结束年份**命名（如 `2018` 代表 `2017/18` 赛季）。
  2. 凡包含 `2010–2017` 的表（如 `big5_player_shooting`），Opta 高阶指标列（如 `xG_Expected`、`npxG_Expected`）在 **`2010–2017` 全部为 `NA`**，**从 `2018`（2017/18 赛季）起才连续完整有值**（`2018`–`2025` 为完整 8 个赛季）。
  3. 含 `2026` 的 5 张表（`standard`、`shooting`、`playing_time`、`passing`、`passing_types`），其 `2026` 年份仅覆盖至 `2025-09` 归档时点的赛季初数据，跨赛季比较时建议过滤 `Season_End_Year <= 2025`。
  4. **重要实测补遗（`2025` 年即 `2024/25` 赛季表级差异）**：`big5_player_standard.rds`、`shooting`、`passing` 在 `Season_End_Year == 2025` 为完整赛季（球员均值 `13.47` 个 90 分钟），但所有 **`big5_team_*.rds`（球队表均值 `Mins_Per_90_Playing = 7.23`，往年约 `37.3`）** 及 `big5_player_misc.rds` / `possession` / `defense`（均值 `3.49`）在该归档中仅覆盖 **`2024/25` 开季前约 7 轮**。因此本项目将第 1–5 章全部主线严格统一并锁定为 `Season_End_Year %in% 2015:2024`（对应 `Understat` `2014–2023`，即 `2014/15–2023/24` 共 10 个完整赛季）。
  5. **关于 `big5_player_gca`**：注意当前 release 中仅含 `big5_team_gca.rds`（无单独的 `player_gca` 表），但球员逐场的 `SCA`（前序两个创造动作明细 `Player_SCA_1/2`、`Event_SCA_1/2`）可在 `fbref_match_shooting/` 里直接获取！

---

### 2.3 `fbref_match_shooting/` & `fbref_match_summary/`（逐场射门与赛果摘要 CSV）

1. **`fbref_match_shooting/`（5 个 CSV，88.07 MB，共 343,922 行 × 23 列）**：
   - `ENG_M_1st_match_shooting.csv`（74,813 行，`2018–2026`）
   - `ESP_M_1st_match_shooting.csv`（67,533 行，`2018–2025`）
   - `FRA_M_1st_match_shooting.csv`（64,837 行，`2018–2025`）
   - `GER_M_1st_match_shooting.csv`（61,355 行，`2018–2025`）
   - `ITA_M_1st_match_shooting.csv`（75,384 行，`2018–2025`）
   - **字段亮眼之处（23 列）**：除了 `xG`、`Outcome`、`Distance`、`Body Part`、`Notes`，还包含射正后预期进球 **`PSxG`**、以及**本次射门前最后两个创造动作及其执行者**（`Player_SCA_1`, `Event_SCA_1`, `Player_SCA_2`, `Event_SCA_2`）和 `Player_Href`（唯一球员 URL ID，比单纯用姓名连接可靠得多！）。
2. **`fbref_match_summary/`（10 个 CSV，31.52 MB）**：
   - **球队级（5 个 `*_summary_team_advanced_match_stats.csv`）**：每场每队一行，覆盖 **`2018–2026`**（2017/18–2024/25 完整 + 2025/26 开头），英/西为 53 列，法/德/意为 61 列。
   - **球员级（5 个 `*_summary_player_advanced_match_stats.csv`）**：⚠️ **注意实测仅覆盖 `2025` 与 `2026` 两季**（英 8,464 行、西 8,163 行、意 8,087 行、法 6,659 行、德 6,469 行；英/西 58 列，法/德/意 66 列），含单场 `Min`, `Sh`, `SoT`, `Touches`, `xG_Expected`, `npxG_Expected`, `xAG_Expected`, `SCA_SCA`, `GCA_SCA`, `PrgP_Passes`, `PrgC_Carries`。
   - *(扩展说明)*：若需要更多逐场控球（含单场禁区触球、`PrgR`）和杂项（单场越位、造点）明细，可运行下载脚本追加 `--include-fbref-full-match`（约 400 MB 额外空间）。

---

### 2.4 `fotmob_match_details/`（欧战、欧洲杯与五大联赛射门详情）

- **文件清单（8 个 `.rds`，103.34 MB，总计 226,191 行 × 45 列扁平化逐次射门表）**：

| 文件名 | 大小 | 实测行数 | 覆盖赛事（`league_name`） | `parent_league_season` |
| :--- | :---: | :---: | :--- | :--- |
| `42_match_details.rds` | 7.32 MB | 15,550 | **UEFA 欧冠**（资格赛、小组赛至决赛） | `2022/2023`, `2023`, `2023/2024`, `2024/2025` |
| `73_match_details.rds` | 7.76 MB | 16,557 | **UEFA 欧联杯**（资格赛、小组赛至决赛） | `2021/2022`, `2022/2023`, `2023`, `2023/2024`, `2024/2025` |
| `50_match_details.rds` | 3.68 MB | 8,209 | **UEFA 欧洲杯**（含正赛、预选赛及欧国联附加赛） | `2020`, `2022/2023`, `2023`, `2024`, `2024/2025` |
| `47_match_details.rds` | 19.88 MB | 40,212 | Premier League（英超） | `2022/2023`, `2023/2024`, `2024/2025` |
| `87_match_details.rds` | 16.28 MB | 37,024 | LaLiga（西甲） | `2022/2023`, `2023/2024`, `2024/2025` |
| `54_match_details.rds` | 14.93 MB | 32,648 | Bundesliga（德甲） | `2022/2023`, `2023/2024`, `2024/2025` |
| `55_match_details.rds` | 17.59 MB | 39,889 | Serie A（意甲，含保级附加赛） | `2021/2022`, `2022/2023`, `2023/2024`, `2024/2025` |
| `53_match_details.rds` | 15.90 MB | 36,102 | Ligue 1（法甲） | `2022/2023`, `2023/2024`, `2024/2025` |

- **关键字段（统一 45 列）**：
  - 坐标与位置：`x`, `y`（单位为米，标准 **`105 × 68`** 球场坐标系，射门主要集中在 `x ∈ [0, 105]`, `y ∈ [0, 68]`）、`is_from_inside_box`（是否在禁区内）
  - 预期进球与射门结果：`expected_goals`、`expected_goals_on_target`（射正后门将视角 `xGOT / PSxG`）、`event_type`（`Goal`, `AttemptSaved`, `Miss`, `Post`）、`is_blocked`、`is_on_target`、`is_own_goal`、`is_saved_off_line`、`goal_crossed_y`, `goal_crossed_z`
  - 射门上下文：`shot_type`（`RightFoot`, `LeftFoot`, `Header`, `OtherBodyParts`）、`situation`（`RegularPlay`, `FastBreak`, `FromCorner`, `FreeKick`, `SetPiece`, `ThrowInSetPiece`, `IndividualPlay`, `Penalty`）
- **完整性提醒**：归档更新于 `2024-09-18`，因此各文件里的 `2024/2025` 赛季仅为开局少量场次（如英超 `2024/2025` 仅 1,053 行、欧冠 `2024/2025` 仅 717 行）。

---

### 2.5 `wyscout_2017_18/`（2017/18 五大联赛 + 2018 世界杯 + 2016 欧洲杯全事件）

- **总计 24 个文件（含已解压 JSON 与原始 ZIP），共 1,007.54 MB**，来自 Pappalardo et al. (*Scientific Data*, 2019)。
- **分赛区比赛与事件清单（总计 1,941 场、3,251,294 条事件）**：

| 赛区文件 | 比赛数（`matches/*.json`） | 事件数（`events/*.json`） | 对应赛事 |
| :--- | :---: | :---: | :--- |
| `England` | 380 | 643,150 | 2017/18 英超完整赛季 |
| `Spain` | 380 | 628,659 | 2017/18 西甲完整赛季 |
| `Italy` | 380 | 647,372 | 2017/18 意甲完整赛季 |
| `France` | 380 | 632,807 | 2017/18 法甲完整赛季 |
| `Germany` | 306 | 519,407 | 2017/18 德甲完整赛季 |
| `World_Cup` | 64 | 101,759 | 2018 俄罗斯世界杯完整正赛 |
| `European_Championship` | 51 | 78,140 | 2016 法国欧洲杯完整正赛 |

- **元数据字典与附加文件**：
  - `competitions.json`（7 项赛事）、`teams.json`（142 队）、`players.json`（3,603 名球员，含惯用脚 `foot`、场上角色 `role`、身高体重、出生日期）。
  - `eventid2name.csv`（37 行事件编码映射，如 `1/10=Air duel`, `8/*=Pass`, `10/*=Shot`）与 `tags2name.csv`（60 行标签编码映射，如 `101=Goal`, `102=own_goal`, `301=assist`, `302=keyPass`, `1801=accurate`, `1802=not accurate`）。
  - 同目录另含学术附加文件：`playerank.json`（46,897 条逐场 PlayeRank 评分记录）、`data_paper_soccer_nsd.pdf`（原数据论文说明）、`soccer_nsd_code.ipynb`（论文配套代码）。
- **字段与关键提醒**：
  - 事件 JSON 核心键：`eventId`, `subEventId`, `eventName`, `subEventName`, `tags`, `positions`（起止点数组 `[{"x":..., "y":...}, ...]`，范围 `0–100`）、`matchId`, `teamId`, `playerId`, `matchPeriod`, `eventSec`。
  - **重要差异**：原始 Wyscout 数据**不自带原生 `xG` 字段**，如需在此赛季使用 `xG` 需基于射门特征自行建模计算或按外部口径映射。

---

### 2.6 `statsbomb/`（核心逐事件流 + 360 空间定格帧）

- **总计 4,233 个文件（7,964.49 MB），覆盖 1,955 场唯一比赛，其中 293 场配备 360 全场可见球员空间帧（0 个 404 缺失）**。
- **已下载赛事明细表（全部核验完成 `events/` 与 `lineups/` 100% 齐全）**：

| 赛事 (`competition_name`) | `cid` / `sid` | 赛季 | 比赛数 | 含 360 场次 | 实际覆盖范围说明 |
| :--- | :---: | :---: | :---: | :---: | :--- |
| **Premier League** | `2 / 27` | 2015/2016 | 380 | 0 | **完整整季** |
| **La Liga** | `11 / 27` | 2015/2016 | 380 | 0 | **完整整季** |
| **Serie A** | `12 / 27` | 2015/2016 | 380 | 0 | **完整整季** |
| **Ligue 1** | `7 / 27` | 2015/2016 | 377 | 0 | 近完整整季（官方开源缺 3 场无录像场次） |
| **1. Bundesliga** | `9 / 27` | 2015/2016 | **34** | 0 | ⚠️ **非全联赛！实为勒沃库森单队整季 34 场** |
| **UEFA Euro** | `55 / 282` | 2024 | 51 | **51** | **完整正赛 + 全量 360** |
| **UEFA Euro** | `55 / 43` | 2020 | 51 | **51** | **完整正赛 + 全量 360** |
| **FIFA World Cup** | `43 / 106` | 2022 | 64 | **64** | **完整正赛 + 全量 360** |
| **FIFA World Cup** | `43 / 3` | 2018 | 64 | 0 | 完整正赛 |
| **Copa America** | `223 / 282` | 2024 | 32 | 0 | 完整正赛 |
| **1. Bundesliga** | `9 / 281` | 2023/2024 | 34 | **34** | 勒沃库森不败夺冠整季 34 场 + 全量 360 |
| **La Liga** | `11 / 90` | 2020/2021 | 35 | **35** | 巴塞罗那单队 35 场 + 全量 360 |
| **Ligue 1** | `7 / 108` & `235` | 2021/22–22/23 | 26 + 32 | **26 + 32** | 巴黎圣日耳曼单队两个赛季 + 全量 360 |
| **Champions League** | `16 / 76..4` | 1999/00–2018/19 (共15季) | 每季 1 场 (共 15 场) | 0 | 历届欧冠决赛名局 |

> 注：`competitions.json` 中另存有 2004/05–2019/20 巴萨西甲全季（梅西生涯集）及 2003/04 阿森纳不败赛季（未在本次默认脚本中下载；如有需要可在脚本中添加对应 `(cid, sid)` 随时增量拉取）。

- **关键字段与结构说明**：
  1. **事件表 (`events/{match_id}.json`)**：
     - 坐标系固定 **`120 × 80` 码**，无论主客场、上下半场，始终按**当前持球/事件执行方从左（`x=0`）向右（`x=120` 球门）进攻**记录。
     - **全事件核心字段**：`id`, `index`, `period`, `minute`, `second`, `timestamp`, `type.name`（如 `Pass`, `Ball Receipt*`, `Carry`, `Shot`, `Pressure`, `Dribble`, `Foul Won`）, `location` (`[x, y]`), `play_pattern.name`（`Regular Play`, `From Counter`, `From Corner`, `From Free Kick` 等）, `player.id/name`, `team.id/name`, `position.name`, `possession`, `related_events`, **`under_pressure`**（全局布尔/存在标识，在普通五大联赛整季同样完整可用！）。
     - **`shot` 嵌套字段**：`statsbomb_xg`（官方原生 xG）、`freeze_frame`（**在 2015/16 五大联赛每脚射门中也全量可用！**包含射门瞬间门将与周围防守/队友坐标）、`first_time`（是否一脚不停球直接打门）、`body_part`, `technique`, `type`, `outcome`, `key_pass_id`, `one_on_one`, `aerial_won`。
     - **`pass` 嵌套字段**：`end_location`, `length`, `angle`, `height.name`（地面/半高/高空）, `cross`, `cut_back`, `through_ball`, `switch`, `shot_assist`, `goal_assist`, `outcome`（成功传球无 `outcome` 键，失败传球标有 `Incomplete` / `Out` / `Pass Offside` 等）, **`recipient`**。
     - **关于 `pass.recipient` 的实测规则**：在抽样比赛核验中，成功传球 100% 存在 `pass.recipient`；而**失败传球**（如被解围/出界/传偏）中仅约 **53%–92%** 标有明确的意图接球人 `pass.recipient`（在混战传中、盲传解围等意图不明确情况下为缺失），后续若基于全部传球做分析需明确区分“接球口径”与“明确目标传球口径”。
  2. **360 空间定格帧 (`three-sixty/{match_id}.json`)**：
     - 每行对应一个 `event_uuid`（可与 `events` 表的 `id` 精确 1:1 关联），包含 `visible_area`（当前转播镜头多边形可视范围）与 `freeze_frame` 数组（镜头内所有可见球员的 `location [x, y]`、`teammate`、`actor`、`keeper`）。
     - **方法论提示**：由于传球事件 $t_0$ 与后续接球/射门事件 $t_1$ 均带 `event_uuid`，在 293 场 360 数据里可以同步比对**传球起脚瞬间 $t_0$** 与 **接球/射门瞬间 $t_1$** 两帧之间的防守空间变化。

---

### 2.7 `skillcorner/`（真实 10Hz 光学/视频追踪衍生无球跑动数据）

- **文件清单（61 个文件，89.56 MB）**：
  - `matches.json`（20 场信息，澳超 `AUS - A-League - 2024/2025`，日期 `2024-11-23` 至 `2025-05-17`）
  - 每场 3 个文件：`{id}_dynamic_events.csv`（合计 **94,361 行 × 322 列**）、`{id}_phases_of_play.csv`（合计 **8,834 行 × 44 列**）、`{id}_match.json`（场次元数据，标准球场 `105 × 68` 米）。
- **核心特征（直接刻画无球跑动）**：
  - `event_type` 精确分布（4 类）：`passing_option`（48,308）、`player_possession`（18,710）、`on_ball_engagement`（17,445）、**`off_ball_run`（9,898 条）**。
  - **`off_ball_run` 的 10 种官方细分 `event_subtype`（按实测频次）**：
    - `run_ahead_of_the_ball`（球前向空当冲刺，2,716）
    - `support`（接应支援跑位，1,653）
    - `coming_short`（回撤迎球跑位，1,274）
    - `dropping_off`（向后拉开接应，1,097）
    - `cross_receiver`（禁区接传中抢点跑位，936）
    - `behind`（反越位插防线身后，749）
    - `pulling_wide`（拉边扯动跑位，645）
    - `overlap`（外线套上，301）
    - `pulling_half_space`（向肋部半空间拉扯，294）
    - `underlap`（内切肋部套插，233）
  - **关键列示例（共 322 列）**：起止帧 `frame_start/end`（10Hz）、起止坐标 `x_start/y_start` 与 `x_end/y_end`、跑动速度与距离（`speed_avg`, `distance_covered`）、**`targeted` 与 `received`（跑了之后队友到底传没传、接没接到！）**、`received_in_space`、`separation_start / separation_end / separation_gain`（跑动前后的摆脱距离变化！）、`n_opponents_bypassed`、`lead_to_shot`、`lead_to_goal`、`xthreat`、`xpass_completion`。
- **定位说明**：因样本仅为 20 场澳超，当前精简版主线流水线已不再调用此目录；保留于 `data/` 作为原始参考数据，便于后续独立探索无球追踪事件。

---

### 2.8 `11footy/`（五大联赛赛程与比赛阵容）

固定发行版 `11footy-2026-11-10` 含英超、西甲、意甲、德甲、法甲的五个比赛库及 `players.db`。六个压缩档合计约 156.5 MiB，解压约 615.9 MiB。`--tier 11footy` 和 `--tier all` 均校验固定版本的 SHA-256，已有 SQLite 文件可直接复用。[11footy 发行版](https://github.com/fm-devlab/11footy-dataset/releases/tag/11footy-2026-11-10)

| 表 | 使用的字段与用途 |
| :--- | :--- |
| `seasons`、`matches`、`teams` | 赛季起始年、`stage`、`match_id`、`local_date`、主客队 ID 和名称。使用 `stage IS NULL` 筛出常规赛。 |
| `match_players` | `match_id`、`team_id`、`player_id`、`started`、`position_code`、`minutes_played`。按三键连接出场统计。 |
| `player_match_statistics` | 阵容分钟缺失时补用 `minutes_played`，`goals` 和 `shots` 用于跨源身份核验。 |
| `match_team_sheets`、`players` | `formation` 用于阵型核对。姓名、简称和出生日期用于跨源球员对齐。 |

2014–2023 起始赛季提取 18,085 条常规赛赛程和 521,790 次有效出场。出场仅保留 1–90 分钟。`RCF` 在已核验的阵型中指单前锋身后的支援位置，按 AM 处理。经联赛–赛季与主客队对齐，保留 Understat 全部 18,083 场常规赛。球员身份再用 FBref 和 Understat 证据核对，比赛级 PPML 最终使用 264,002 次出场、9,538 个球员赛季和 160 家俱乐部。[提取脚本](../scripts/extract_11footy_matches.py)

感谢 11footy（fm-devlab）维护社区档案。该发行版采用 CC BY-NC 4.0，使用或再分发前请查阅上游条款及署名要求。[上游许可](https://github.com/fm-devlab/11footy-dataset/blob/main/LICENSE)

### 2.9 `assets/avatars/`（球星肖像素材与署名）

8 位核心球星的圆形肖像由 [fetch_player_avatars.py](../scripts/fetch_player_avatars.py) 从 Wikimedia Commons 公开许可照片裁切生成，用于核心柱状图与梅罗分布定位图。每张肖像对应的原始文件名、来源页面与 Creative Commons 署名详见 [ATTRIBUTION.md](../assets/avatars/ATTRIBUTION.md)。

---

## 三、跨数据源坐标系与避坑速查

### 3.1 球场坐标系对照表

| 数据源 | 长度范围 ($x$) | 宽度范围 ($y$) | 进攻方向约定 |
| :--- | :---: | :---: | :--- |
| **StatsBomb** | `[0, 120]`（码） | `[0, 80]`（码） | 永远由 `x=0` 攻向 `x=120`（对方球门中心 `(120, 40)`） |
| **Wyscout** | `[0, 100]`（百分比） | `[0, 100]`（百分比） | 永远由 `x=0` 攻向 `x=100`（对方球门中心 `(100, 50)`） |
| **Understat** | `[0, 1]`（比例） | `[0, 1]`（比例） | 射门点接近 `X=1`，中路为 `Y=0.5` |
| **FotMob** | `[0, 105]`（米） | `[0, 68]`（米） | 射门靠近 `x=105`，中路约 `y=34` |
| **SkillCorner** | `[-52.5, +52.5]`（米） | `[-34, +34]`（米） | **原点 `(0, 0)` 在球场正中心！** 方向按 `attacking_side` 标识 |

### 3.2 跨源与清洗避坑清单

1. **半成品赛季不要直接混进完整赛季排名**：
   - `understat_shots` 的 `season == 2025`（仅至 `2025-09-15`）；
   - `fbref_big5_season` 的 `Season_End_Year == 2026`（且 `2010–2017` 无 Opta `xG` 列）；
   - `fotmob_match_details` 的 `parent_league_season == "2024/2025"`（仅至 `2024-09`）。
2. **注意 StatsBomb“单队整季”和“全联赛”的区别**：
   - `2015/16` 只有英超(380)、西甲(380)、意甲(380)、法甲(377) 为全联赛，**德甲 `9/27` 仅有 34 场（勒沃库森单队视角）**，做全联赛横向对比时切忌把德甲 15/16 的 34 场当作全联赛样本！同理 `La Liga 20/21` (35)、`Ligue 1 21/22 & 22/23`、`Bundesliga 23/24` (34) 均只完整覆盖焦点球队及其当场对手。
3. **跨库对齐球员 ID 需谨慎**：
   - 各平台球员 ID（Understat `player_id`、FBref `Player_Href`、StatsBomb `player.id`、Wyscout `wyId`、FotMob `player_id`）互不通用，姓名拼写也常有重音符号或简称差异（如 `Son Heung-Min` vs `Heung-Min Son`），跨库匹配建议做姓名标准化 + 球队/赛季校验，不要纯靠原始字符串 `inner_join`。
4. **FBref `summary_player` 仅两季且列数略异**：
   - `fbref_match_summary/` 里 `player_advanced_match_stats.csv` 仅含 `2025–2026`，且英/西为 58 列、法/德/意为 66 列（多出几项传球/事件细节列），用 `dplyr::bind_rows()` 合并比 `rbind()` 更安全。

---

## 四、R 语言快速读取模板（仅数据加载与预览）

> 本地环境已确认安装：`R 4.6.1`（路径 `C:\Program Files\R\R-4.6.1\bin\Rscript.exe`），以及 `jsonlite`、`dplyr`、`tidyr`、`data.table`、`ggplot2` 包（未安装 `readr` 和 `StatsBombR`，下方代码无需额外安装包即可直接运行）。

```r
library(data.table)
library(jsonlite)
library(dplyr)
library(tidyr)

# 1. 读取 Understat 逐次射门 (.rds)
epl_shots <- readRDS("data/understat_shots/epl_shot_data.rds")
str(epl_shots)

# 2. 读取 FBref 五大联赛多赛季汇总 (.rds)
fb_shoot <- readRDS("data/fbref_big5_season/big5_player_shooting.rds")
fb_poss  <- readRDS("data/fbref_big5_season/big5_player_possession.rds")

# 3. 读取 FotMob 欧冠/联赛射门详情 (.rds)
ucl_shots <- readRDS("data/fotmob_match_details/42_match_details.rds")

# 4. 读取 FBref 逐场 CSV（使用 data.table::fread 速度极快）
eng_match_shots <- fread("data/fbref_match_shooting/ENG_M_1st_match_shooting.csv")

# 5. 读取 SkillCorner 单场动态事件 CSV（筛选 off_ball_run 示例）
sc_ev <- fread("data/skillcorner/matches/2017461/2017461_dynamic_events.csv")
sc_obr <- sc_ev |> filter(event_type == "off_ball_run")

# 6. 读取单场 StatsBomb 事件 JSON 与对应的 360 空间帧并按 event_id 关联
sb_ev  <- fromJSON("data/statsbomb/events/3930166.json", flatten = TRUE)
sb_360 <- fromJSON("data/statsbomb/three-sixty/3930166.json", flatten = FALSE)
sb_merged <- sb_ev |> left_join(sb_360, by = c("id" = "event_uuid"))

# 7. 读取 Wyscout 2017/18 赛事事件与码表
wy_tags <- fread("data/wyscout_2017_18/tags2name.csv")
wy_wc   <- fromJSON("data/wyscout_2017_18/events/events_World_Cup.json", flatten = TRUE)
```

*(提示：批量读取 StatsBomb 多场比赛时，强烈建议先按场次循环读取并过滤出你关心的事件子集（如 `Pass`、`Ball Receipt*`、`Carry`、`Shot` 等）后再合并成轻量化 `.rds` 缓存，避免一次性把上千场完整 JSON 全部读入内存。)*

---

## 五、数据收集日志参考与增量扩展命令

本工作区全部公开数据均通过 [download_datasets.py](../scripts/download_datasets.py) 与手动官方归档获取，可直接用于分析项目的“数据收集日志”记录：

- **复现/断点检查下载**：
  - 核心层（Understat + FBref + FotMob + SkillCorner + StatsBomb 360/大赛/欧冠）：
    `python -u scripts/download_datasets.py --tier core --workers 12`
  - StatsBomb 2015/16 五大联赛全季：
    `python -u scripts/download_datasets.py --tier statsbomb_1516 --workers 8`
  - 11footy 五大联赛比赛阵容与球员主表：
    `python -u scripts/download_datasets.py --tier 11footy`
  - **可选扩展**：若后续想补齐 FBref 逐场级 `possession` 与 `misc` 明细表（约 400 MB）：
    `python -u scripts/download_datasets.py --tier core --include-fbref-full-match`
