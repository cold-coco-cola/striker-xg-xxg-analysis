# 如何科学衡量前锋的进球能力：自建 `My_xG` 与 11 季统一 `xxG` 三分解

仅靠“赛季总进球”或“射门转化率”评价前锋，常常会和球场直觉打架；而直接引用数据网站的商业 `xG`，又容易遇到黑箱特征不透明、跨年份口径漂移，以及“只衡量射门之后、忽略如何把半机会变成射门”的问题。

本项目只使用公开足球数据与基础概率统计模型，在 **2014/15–2024/25 连续 11 个完整五大联赛赛季（`470,044` 脚非点球、非直接任意球运动战射门）** 上，建立了一套**完全不依赖商业黑盒 `xG`** 的长周期分析框架：用自然三次样条与物理交互项逻辑回归从零建出 `My_xG`，再进一步以预期基准 `xxG` 把前锋超越同位置、同球队供给基线的净进球贡献精确拆为**无球创造、有球自创、射门把握效率**三部分，并结合**禁区内/外空间切片**、**队友超额射门防“资源倾斜”对照**以及 **StatsBomb / SkillCorner 补充实验**检验模型边界。

> 完整公式推导、全套高清图表与逐章思考提纲见：[STRIKER_EVALUATION_GUIDE.md](STRIKER_EVALUATION_GUIDE.md)

---

## 方法框架一览

整个分析按“从基础到深入、主线与补充严格分层”的思路推进：

| 阶段 | 核心问题 | 使用方法与数据口径 | 对应核心输出 |
| :--- | :--- | :--- | :--- |
| **1. 基础口径与 `My_xG` 建模** | 为什么总进球与转化率会失真？不依赖商业黑箱能否建出高质量 `xG`？ | 标定 $105\times 68\text{ m}$ 坐标 + 6 阶嵌套逻辑回归（自然三次样条、头球$\times$对数距离交互、10 类前置动作）+ **11 折留一赛季交叉验证（LOSO-CV）** | [fig03](output/figures/fig03_myxg_model_and_curves.png), [fig03b](output/figures/fig03b_myxg_vs_commercial_xg.png), [01c](output/tables/01c_myxg_model_selection.csv) |
| **2. `xG` 缺陷与 11 季 `xxG` 三分解** | 只看 $G - \text{xG}$ 会漏掉什么？如何公平区分“跑位抢点”“持球单干”和“射门手感”？ | `Understat` 11 季自建 `My_xG` 对齐 `FBref` 11 季基础面板（`99.69%` 匹配率，零商业 `xG`）+ 上游供球 WLS 基准 + 队友 `S - xShots` 对照 + 11 季演化轨迹 | [fig01](output/figures/fig01_conversion_funnel_myxg.png), [fig04](output/figures/fig04_main11yr_volume_vs_efficiency.png)–[fig09](output/figures/fig09_main11yr_stars_trajectory.png), [02](output/tables/02_main11yr_player_decomposition.csv) |
| **3. 空间切片与结构收敛** | 禁区内抢点型与禁区外远射型前锋分化在哪？三项里谁主导了球员差距？ | FIFA 大/小禁区三分区统计、精确协方差方差贡献分解（和恒为 `1`） | [fig11](output/figures/fig11_box_split_scatter_pair.png)–[fig13](output/figures/fig13_box_split_myxg_vs_comm_by_zone.png), [fig10](output/figures/fig10_variance_and_skillcorner_pair.png) |
| **4. 独立补充实验与追踪边界** | 主模型缺防守球员位置代价多大？赛季级均值会受阵型/比分干扰吗？事件数据还漏掉了什么？ | **补充 A**：`StatsBomb 15/16` 防守帧消融；**补充 B**：`295,560` 回合微观逻辑回归 `xShot`；**补充 C**：`SkillCorner 10Hz` 无球跑动四结局审计 | [fig_supp01](output/figures/fig_supp01_freezeframe_ablation.png)–[fig_supp04](output/figures/fig_supp04_micro_teammate_and_poaching.png), [05](output/tables/05_skillcorner_offball_boundary.csv) |

两条支撑全篇的核心数学表达式：

1. **透明自建 `My_xG`（`M5` 主模型）**：
   $$\ln\!\left(\frac{\text{My\_xG}_i}{1 - \text{My\_xG}_i}\right) = \beta_0 + s_5(d_i) + s_4(\theta_i) + \beta_{\text{head}}\mathbb{I}_{\text{head},i} + \beta_{\text{oth}}\mathbb{I}_{\text{oth},i} + \boldsymbol{\beta}_{\text{sit}}^\top \mathbf{I}_{\text{sit},i} + \gamma_1\mathbb{I}_{\text{head},i}\ln(1+d_i) + \gamma_2\ln(1+d_i)\theta_i + \gamma_3\mathbb{I}_{\text{head},i}\theta_i + \boldsymbol{\beta}_{\text{act}}^\top \mathbf{I}_{\text{act},i}$$
2. **精确代数三分解与防“浪射”扣分机制**：
   $$G_{\text{np}} - \text{xxG}_{\text{总}} = \underbrace{(\text{My\_xG}_{\text{off}} - \text{xxG}_{\text{off}})}_{\text{I. 无球创造}} + \underbrace{(\text{My\_xG}_{\text{on}} - \text{xxG}_{\text{on}})}_{\text{II. 有球自创}} + \underbrace{(G_{\text{np}} - \text{My\_xG}_{\text{总}})}_{\text{III. 射门效率}}, \qquad \text{My\_xG} - \text{xxG} = \underbrace{(S - \text{xShots})\bar{q}_0}_{\text{数量超额}} + \underbrace{S(\bar{q} - \bar{q}_0)}_{\text{位置质量溢价}}$$

---

## 核心图表预览

下列代表性图表均由仓库内脚本从公开原始数据直接生成（`220 dpi`），完整 25 张图存放在 [`output/figures/`](output/figures)：

| 1. 自建 `My_xG` 物理曲线与 11 季样本外校准 | 2. 9 位核心球星 11 季全周期三分解与实值对照 |
| :---: | :---: |
| ![自建 My_xG 曲线与校准](output/figures/fig03_myxg_model_and_curves.png) | ![9 位核心球星 11 季三分解](output/figures/fig08_main11yr_stars_decomp_bar.png) |
| **3. 9 位核心球星 2014/15–2024/25 逐年能力演化轨迹** | **4. 9 位核心球星禁区内 vs 禁区外结构与终结超额** |
| ![9 位核心球星 11 季逐年演化轨迹](output/figures/fig09_main11yr_stars_trajectory.png) | ![禁区内 vs 禁区外对比](output/figures/fig12_box_split_9stars_compare.png) |

---

## 仓库目录与阅读建议

如果你主要想阅读思路、模型与图表，推荐按 **`README.md` $\to$ `STRIKER_EVALUATION_GUIDE.md` $\to$ `output/figures/` 与 `output/tables/`** 的顺序浏览；如果你想自己动手复现或改动参数，可再查看 `R/` 与 `DATA_MANUAL.md`。

```text
striker-xg-xxg-analysis/
├── README.md                      # 项目总览与复现说明（当前文件）
├── STRIKER_EVALUATION_GUIDE.md    # 科普教材风完整方法手册（嵌排全部 20 组正文/附图）
├── DATA_MANUAL.md                 # 8 大公开数据集规模、字段字典与坐标系避坑指南
├── run_all.R                      # 一键顺序运行全套 R 分析流水线入口
├── R/                             # 核心 R 脚本（按 00 -> 08 模块化拆分）
│   ├── helpers.R                  # 坐标标定、165 队名对齐、绘图与指标工具库
│   ├── 00_prepare_cache.R         # 清洗 Understat/FBref 11 季并完成跨库球员对齐
│   ├── 01_diagnose_xg_and_conversion.R   # 6 阶 My_xG 选型、漏斗、PSxG 与补充 A 消融
│   ├── 01b_myxg_vs_commercial_compare.R  # 自建 My_xG vs 商业 Understat xG 对照
│   ├── 02_xshot_and_goal_decomposition.R # 11 季零商业 xG 上游 WLS 基准与三分解
│   ├── 03_micro_statsbomb_and_wyscout.R  # 补充 B：StatsBomb 15/16 单回合 xShot 与抢点画像
│   ├── 04_validation_and_reliability.R   # 精确协方差方差贡献拆解与全局防倾斜审计
│   ├── 05_skillcorner_boundary_check.R   # 补充 C：SkillCorner 10Hz 无球跑动观测边界
│   ├── 06_player_case_comparison.R       # 生成主图集 fig04–fig09 与补充 B 图表
│   ├── 07_compare_previous_commercial_plots.R # 新旧商业口径对照与偏差机理分桶诊断
│   └── 08_inside_vs_outside_box_analysis.R    # 禁区内 vs 禁区外及三分区专题分析
├── scripts/                       # 公开数据下载与元数据扫描 Python/R 脚本
│   ├── download_datasets.py       # 支持断点续传拉取全部公开数据集至 data/
│   ├── inspect_raw_metadata.py    # 扫描 JSON / CSV 元数据
│   └── inspect_rds_metadata.R     # 扫描 .rds 表结构
├── output/
│   ├── figures/                   # 全套导出高清图表（含 compare_previous_commercial/）
│   └── tables/                    # 全套系数表、球星汇总表与分区统计 CSV
├── .gitignore                     # 自动忽略约 9.5 GB 原始数据 data/ 与缓存 cache/
└── LICENSE                        # MIT 开源代码协议
```

> **为什么仓库里没有放 `data/` 和 `cache/`？**
> 原始多平台比赛事件与射门数据总计约 **9.5 GB**（共 4,367 个文件），远超 GitHub 单仓库常规托管建议。所有数据均可通过下方的公开下载脚本一键从原官方渠道拉取，本地缓存会由 `R/00_prepare_cache.R` 自动重建。

---

## 如何完整复现实验结果

### 1. 环境准备

- **R 环境**：建议 `R >= 4.4`（本项目在 `R 4.6.1` 测试通过），安装所需 CRAN 包：

```r
install.packages(c(
  "data.table", "dplyr", "tidyr", "jsonlite",
  "ggplot2", "ggrepel", "scales", "stringi"
))
```

*(注：`splines` 为 R 基础自带包，无需单独安装。)*

- **Python 环境**（仅用于拉取原始数据集）：`Python >= 3.9`，安装 `requests`：

```bash
pip install requests
```

### 2. 下载公开数据并运行全流程

在仓库根目录下依次执行（由于包含 `Understat` 47 万脚 11 折交叉验证与 `StatsBomb` 29.5 万回合解析，全套运行约需 5–8 分钟）：

```bash
# 1. 拉取全部公开足球数据集至 data/（若只复现主分析可按需下载，详见 DATA_MANUAL.md）
python scripts/download_datasets.py --tier all

# 2. 一键运行全部 10 个 R 脚本，重新生成全部 tables 与 figures
Rscript run_all.R
```

如果只需要重跑某一个专题（例如已有缓存后调整禁区内外对比图或 `My_xG` 商业对照），也可以单独运行对应脚本，例如：

```bash
Rscript R/01b_myxg_vs_commercial_compare.R
Rscript R/08_inside_vs_outside_box_analysis.R
```

---

## 数据来源、参考文献与开源协议

### 公开数据致谢
- **射门与联赛基础数据**：Understat、FBref（经 `worldfootballR_data` 历史开源归档整理）
- **欧战射门诊断数据**：FotMob（经 `worldfootballR_data` 历史开源归档整理）
- **全事件与防守定格帧**：[Hudl StatsBomb Open Data](https://github.com/hudl/open-data) & Wyscout Open Dataset (Pappalardo et al., *Scientific Data*, 2019)
- **光学追踪衍生无球跑动**：[SkillCorner Open Data](https://github.com/SkillCorner/opendata)

### 主要学术与公开方法参考
1. **Rathke, A. (2017)**. *An Examination of Expected Goals and Shot Efficiency in Soccer*. Journal of Human Sport and Exercise.
2. **Robberechts, P., & Davis, J. (2020)**. *How Data Availability Affects the Ability to Learn Good xG Models*. MLSA / ECML-PKDD Workshop.
3. **Davis, J., & Robberechts, P. (2024)**. *Biases in Expected Goals Models Confound Finishing Ability*. arXiv:2401.09940.
4. **Decroos, T., Bransen, L., Van Haaren, J., & Davis, J. (2019)**. *Actions Speak Louder than Goals: Valuing Player Actions in Soccer* (`VAEP`). ACM SIGKDD.
5. **Spearman, W. (2018)**. *Beyond Expected Goals* (`Pitch Control` / `OBSO`). MIT Sloan Sports Analytics Conference.
6. **Fernández, J., & Bornn, L. (2018)**. *Wide Open Spaces: A Statistical Technique for Measuring Space Creation in Professional Soccer*. MIT Sloan Sports Analytics Conference.
7. **Sumpter, D. (2016)**. *Soccermatics: Mathematical Adventures in the Beautiful Game*. Bloomsbury Sigma.

### 许可说明
- 本仓库全部原创分析脚本与文档按 **[MIT License](LICENSE)** 开源；
- 所有原始比赛与追踪数据的版权及许可条款均归各自原发布方所有，请遵守相应的数据开源协议使用。
