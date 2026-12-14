# 公开数据集手册（DATA MANUAL）

> **说明**：本手册记录本项目实际使用的公开足球数据集的目录结构、赛季覆盖、核心字段、球场坐标系与清洗要点，便于复现 [完整实证手册](STRIKER_EVALUATION_GUIDE.md) 中的全部统计分析。

---

## 一、目录结构与数据源总览

```text
striker-xg-xxg-analysis/
├── docs/DATA_MANUAL.md                # 本数据手册
├── scripts/
│   ├── download_datasets.py           # 断点续传下载脚本（core / 11footy / statsbomb_1516 / all）
│   └── extract_11footy_matches.py     # 从 11footy SQLite 提取逐场赛程与出场记录
└── data/                              # 本地原始数据根目录（不入库）
    ├── understat_shots/               # 5 个 .rds（五大联赛逐次射门）
    ├── fbref_big5_season/             # 21 个 .rds（五大联赛球员/球队赛季汇总）
    ├── fbref_match_shooting/          # 5 个 .csv（五大联赛逐场射门与 PSxG）
    ├── fotmob_match_details/          # 2 个 .rds（欧冠 42 / 欧联 73 射门详情）
    ├── 11footy/                       # 6 个 SQLite 库（五大联赛阵容、赛程与球员主表）
    └── statsbomb/                     # 2015/16 四大完整联赛全事件与防守帧（补充实验）
```

| 本地目录 | 数据来源 | 覆盖赛事与赛季 | 颗粒度 | 核心用途 |
| :--- | :--- | :--- | :--- | :--- |
| `understat_shots/` | Understat（`worldfootballR_data` 归档） | 五大联赛 `2014`–`2025`（主线锁定 `2014–2023` 完整 10 季） | 逐次射门 | 坐标、`xG`、`lastAction`、无球/有球划分与自建参考 `My_xG` |
| `fbref_big5_season/` | FBref 历史归档 | 五大联赛 `2010–2026`（主线锁定 `2015–2024`） | 赛季汇总 | 出场时间 `M90`、年龄、控球率、球队场均积分（转会检验） |
| `fbref_match_shooting/` | FBref 历史归档 | 五大联赛 `2018–2025` | 逐次射门 | `PSxG` 脚法增值 vs 门将运气拆解 |
| `fotmob_match_details/` | FotMob 历史归档 | 欧冠（`42`）/ 欧联（`73`）`2021/22–2023/24` | 逐次射门 | 欧战 `PSxG` 对照样本 |
| `11footy/` | [11footy 发行版](https://github.com/fm-devlab/11footy-dataset/releases/tag/11footy-2026-11-10)（CC BY-NC 4.0） | 五大联赛 `2014–2023` 常规赛 | 逐场阵容与出场 | 赛前 6 位置权重、单/双中锋与逐场出场分钟（PPML 基准） |
| `statsbomb/` | [Hudl StatsBomb Open Data](https://github.com/hudl/open-data) | `2015/16` 英超、西甲、意甲、法甲四联赛完整赛季（1,517 场） | 逐事件 + 防守帧 | 第 6 章防守空间消融与 295,560 回合微观 `xShot` 检验 |

---

## 二、各数据集字段与清洗要点

### 2.1 `understat_shots/`
- **文件**：`epl_shot_data.rds`、`la_liga_shot_data.rds`、`serie_a_shot_data.rds`、`bundesliga_shot_data.rds`、`ligue_1_shot_data.rds`（共 502,406 脚射门；主线 `2014/15–2023/24` 运动战非点球射门为 `428,352` 脚）。
- **关键字段**：`season`（赛季起始年，`2014` 即 `2014/15`）、`match_id`、`h_a` / `home_away`、`player_id`、`player_assisted`、`X`/`Y`（归一化 `[0, 1]`，点球点 `X = 0.885`、大禁区线 `X = 0.83`）、`xG`、`result`、`situation`、`shotType`、`lastAction`。
- **清洗规则**：
  1. 2014–2021 主客队标识在 `h_a`，2022–2023 切换至 `home_away`，需合并清洗；
  2. `league` 字段同时存在空格与下划线写法（如 `"La liga"` vs `"La_liga"`），统一按文件名归一化；
  3. 82.8% 的 `Rebound` 补射无 `player_assisted`，显式将 `Rebound` 与 `Aerial` 归入无球创造（`offball`）；
  4. 剔除未完赛的 `season == 2025`（仅覆盖至 2025-09）。

### 2.2 `fbref_big5_season/` 与 `fbref_match_shooting/`
- **赛季汇总（21 个 `.rds`）**：以**赛季结束年份**命名（`2015` 即 `2014/15`）。主线核心读取 `big5_player_standard.rds`（出场分钟与年龄）、`big5_player_shooting.rds`、`big5_player_misc.rds`（`PKwon`）、`big5_team_standard.rds`（控球率）与 `big5_team_playing_time.rds`（场均积分 `PPM`）。
- **重要完整性提示**：该归档中 `big5_team_*.rds` 在 `Season_End_Year == 2025` 仅含开季前约 7 轮，`2026` 为赛季初截断数据；主线严格锁定 `Season_End_Year %in% 2015:2024`。另注意 `Age` 字段形如 `"35-283"`（岁-天），需解析为数值岁数。
- **逐场射门（5 个 CSV）**：覆盖 `2018–2025`，包含 `xG`、`PSxG`、`Outcome` 与唯一球员链接 ID `Player_Href`，用于第 3.2 节脚法与门将运气拆解。

### 2.3 `fotmob_match_details/`
- 使用 `42_match_details.rds`（欧冠）与 `73_match_details.rds`（欧联），提供 `expected_goals` 与 `expected_goals_on_target`（`PSxG`），剔除未完赛的 `2024/2025` 开季样本后用于欧战 `PSxG` 交叉对照。

### 2.4 `11footy/`
- 固定发行版 `11footy-2026-11-10` 含五大联赛 5 个比赛 SQLite 库与 `players.db`（解压约 615.9 MiB），下载脚本自动校验 SHA-256。
- [extract_11footy_matches.py](../scripts/extract_11footy_matches.py) 筛选 `2014–2023` 常规赛（`stage IS NULL`）与 `1–90` 分钟出场记录，将 `4-4-1-1`/`3-5-1-1` 中的 `RCF` 归入 `AM`，输出 `cache/11footy_player_matches_10yr.csv` 与 `cache/11footy_fixtures_10yr.csv`。与 Understat 全部 `18,083` 场常规赛对齐后，比赛级 PPML 共使用 `264,002` 次出场、`9,538` 个球员赛季与 `160` 家俱乐部。

### 2.5 `statsbomb/`（补充实验：2015/16 四大完整联赛）
- 使用 `2015/16` 英超（`2/27`，380 场）、西甲（`11/27`，380 场）、意甲（`12/27`，380 场）与法甲（`7/27`，377 场）共 1,517 场完整赛事（排除仅含勒沃库森 34 场的德甲 `9/27`）。
- 坐标系为固定 `120 × 80` 码（始终由左向右进攻），每脚射门自带 `statsbomb_xg`、`freeze_frame`（门将与周围防守/队友坐标）、`first_time` 与 `under_pressure`，用于第 6 章防守空间消融与 295,560 个进攻回合的微观 `xShot` 验证。

### 2.6 `assets/avatars/`
- 8 位核心球星圆形肖像由 [fetch_player_avatars.py](../scripts/fetch_player_avatars.py) 从 Wikimedia Commons 开源照片裁切生成，署名与许可明细见 [ATTRIBUTION.md](../assets/avatars/ATTRIBUTION.md)。

---

## 三、球场坐标系与下载命令

| 数据源 | 长度 ($x$) | 宽度 ($y$) | 进攻方向约定 |
| :--- | :---: | :---: | :--- |
| **Understat** | `[0, 1]`（比例） | `[0, 1]`（比例） | 射门点接近 `X = 1`，中路为 `Y = 0.5`；按锚点分段映射至 `105 × 68 m` |
| **StatsBomb** | `[0, 120]`（码） | `[0, 80]`（码） | 始终由 `x = 0` 攻向 `x = 120`（球门中心 `(120, 40)`） |
| **FotMob** | `[0, 105]`（米） | `[0, 68]`（米） | 射门靠近 `x = 105`，中路约 `y = 34` |

```bash
# 下载全部所需公开数据（core + 11footy + statsbomb_1516）
python scripts/download_datasets.py --tier all

# 或按需分层拉取
python scripts/download_datasets.py --tier core
python scripts/download_datasets.py --tier 11footy
python scripts/download_datasets.py --tier statsbomb_1516
```
