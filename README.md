简体中文 | [English](README.en.md)

# 如何科学衡量前锋的终结能力：统一 10 季 `xG` 与 `xxG` 三分解

仅靠“赛季总进球”或“射门转化率”评价前锋，常常与球场直觉打架；而只用 `G - xG` 看射门把握效率，又彻底抹平了更关键的上游能力——**“能不能创造出这脚射门”**。

本项目同时作为统计/数据分析课程项目完成，全部基于公开足球数据与透明统计模型，将主线统一锁定于 **`2014/15–2023/24` 完整 10 个五大联赛赛季（`428,352` 脚运动战非点球射门、`9,625` 球员-赛季、`160` 家俱乐部）**：
- 先用透明逻辑回归建出参考 **`My_xG`**（10 折留一赛季交叉验证）并与原生 `Understat xG` 逐脚对比，确立统一主口径；
- 主线基于 `11footy` 赛前首发战术角色与比赛级对数联结准泊松模型（PPML）估计同条件基线 **`xxG`**，将球员净进球贡献精确拆为**无球创造、有球自创、射门把握效率**三部分，并配套**长期锋线同侪标准分**、**方差贡献与跨队转会稳健性检验**、**全流程模型残差诊断**与 **StatsBomb 细粒度补充实验**。

- **完整实证手册**（7 章全部方法推导、实证解读与 35 张图）：[中文手册](docs/STRIKER_EVALUATION_GUIDE.md) · [English guide](docs/STRIKER_EVALUATION_GUIDE.en.md) ｜ **完整 PDF**：[中文 PDF](docs/pdf/striker_evaluation_guide_zh.pdf) · [English PDF](docs/pdf/striker_evaluation_guide_en.pdf)
- **10 页精简学术报告**（适合快速通读与打印，含全部核心图表与模型诊断表）：[中文版 PDF](course_report/striker_report_zh.pdf) · [English PDF](course_report/striker_report_en.pdf)

---

## 方法框架一览

| 阶段 | 核心问题 | 方法与数据口径 | 主要输出 |
| :--- | :--- | :--- | :--- |
| **1. 基础口径与参考 `My_xG`** | 总进球与转化率为何失真？`xG` 如何建模？ | $105\times 68\text{ m}$ 物理标定 + 样条/交互逻辑回归（10 折 LOSO-CV），与原生 `Understat xG` 逐脚与分组校准对照 | [fig03a](output/figures/fig03a_myxg_distance_curves.png)–[fig03f](output/figures/fig03f_myxg_vs_understat_by_prob.png), [01c](output/tables/01c_myxg_model_selection.csv) |
| **2. `xG` 缺陷与 `xxG` 三分解** | 只看 $G - \text{xG}$ 为何漏掉机会创造？如何区分无球、有球与射术？ | 比赛级对数 PPML（`264,002` 次出场、160 队留一验证）估计 `xxG` 并完成三分解，辅以 `xShots` 选位质量与队友对照 | [fig01](output/figures/fig01_conversion_funnel_understat.png), [fig02a](output/figures/fig02a_psxg_season_dist.png)–[fig02b](output/figures/fig02b_psxg_career_scatter.png), [fig04](output/figures/fig04_main10yr_volume_vs_efficiency.png)–[fig09](output/figures/fig09_main10yr_stars_trajectory.png), [02](output/tables/02_main10yr_player_decomposition.csv), [02a](output/tables/02a_main10yr_ppml_summary.csv) |
| **3. 结构检验与模型诊断** | 净进球差距主要来自哪一项？换队后指标是否稳健？模型假设是否可靠？ | 精确协方差方差分解、跨季重复性与 `1,238` 对转会不变性检验，以及比赛级 PPML 与逻辑回归残差诊断 | [fig10](output/figures/fig10_variance_decomposition.png), [04](output/tables/04_validation_summary.csv), [09a](output/tables/09a_ppml_oof_diagnostics.csv), [diag05](output/figures/diagnostics/diag05_benchmark_classic_4panel.png) |
| **4. 独立补充实验** | 缺防守空间坐标代价多大？单回合战术环境下结论是否一致？ | `StatsBomb 15/16` 防守帧消融、`295,560` 回合微观 `xShot` 与同场队友检验 | [fig_supp01a](output/figures/fig_supp01a_freezeframe_odds_ratio.png)–[fig_supp04](output/figures/fig_supp04_micro_teammate_tilt.png), [03d](output/tables/03d_sb1516_possession_decomp.csv) |

### 核心数学表达

1. **核心三分解（主线统一采用原生 `Understat xG`）**：
   $$G_{\text{np}} - \text{xxG} = \underbrace{(\text{xG}_{\text{off}} - \text{xxG}_{\text{off}})}_{\text{I. 无球创造}} + \underbrace{(\text{xG}_{\text{on}} - \text{xxG}_{\text{on}})}_{\text{II. 有球自创}} + \underbrace{(G_{\text{np}} - \text{xG})}_{\text{III. 射门把握效率}}$$
2. **比赛级 `xxG` 基准模型（对数联结准泊松 PPML，[完整特征展开](docs/STRIKER_EVALUATION_GUIDE.md#42-比赛级-xxg-基准模型)）**：
   $$\ln \mathbb{E}[Y_{ij}] = \ln\!\left(\frac{t_{ij}}{90}\right) + \mathbf{x}_{ij}^\top \boldsymbol{\beta} + \alpha_{c(ij)}$$
   特征向量 $\mathbf{x}_{ij}$ 包含 `11footy` 赛前首发战术角色与双中锋指示项、主客场、双方控球率及剔除当场的防守被射门量/质，以及角色 × 本队控球交互项。
3. **参考 `My_xG` 模型（逻辑回归，第 2 章原理对照）**：
   $$\ln\!\left(\frac{\text{My\_xG}_i}{1 - \text{My\_xG}_i}\right) = \beta_0 + \mathbf{x}_i^\top \boldsymbol{\beta}$$
   特征向量 $\mathbf{x}_i$ 包含距离/张角自然三次样条、射门部位与进攻情境、头球距离/张角交互项及 10 类前置动作。

---

## 核心图表预览

全套图表均为 `240 dpi` 宽屏单图演示版，存放于 `output/figures/` 与 `output/figures/diagnostics/`。

| 1. 8 位核心球星 10 季三分解与实值对照 | 2. 无球创造：梅西与 C罗在长期前场主力中的位置 |
| :---: | :---: |
| ![8 位核心球星 10 季三分解](output/figures/fig08_main10yr_stars_decomp_bar.png) | ![无球创造分布定位](output/figures/fig08g_main10yr_dist_offball.png) |
| **3. 梅西 vs C罗四维标准分对比** | **4. 比赛级 PPML 基准四联诊断** |
| ![梅西 vs C罗四维标准分](output/figures/fig08e_main10yr_messi_ronaldo_zscores.png) | ![比赛级 PPML 基准四联诊断图](output/figures/diagnostics/diag05_benchmark_classic_4panel.png) |

个人标准分与同侪排名采用长期前场主力池 **`front3_100`**（266 人：累计出场 $\ge 100\times 90$ 分钟且 `11footy` 前场角色占比 $\ge 50\%$，含法甲背景），滤除短样本波动并避免低射门中场压缩标准差。[无球（fig08b）](output/figures/fig08b_main10yr_stars_offball_bar.png) · [有球（fig08c）](output/figures/fig08c_main10yr_stars_onball_bar.png) · [射术（fig08d）](output/figures/fig08d_main10yr_stars_finishing_bar.png) · [梅罗四维标准分（fig08e）](output/figures/fig08e_main10yr_messi_ronaldo_zscores.png) · [分布定位四单图（fig08f–08i）](output/figures/fig08f_main10yr_dist_net.png) · [敏感性明细表（06e）](output/tables/06e_main10yr_messi_ronaldo_zscores.csv)

---

## 仓库目录与阅读建议

完整推导与结果解读见实证手册。核对数据来源、字段与清洗规则时，可查阅 [数据手册](docs/DATA_MANUAL.md)。

```text
striker-xg-xxg-analysis/
├── README.md                         # 中文首页
├── README.en.md                      # 英文首页
├── docs/
│   ├── STRIKER_EVALUATION_GUIDE.md    # 中文实证手册
│   ├── STRIKER_EVALUATION_GUIDE.en.md # 英文实证手册
│   ├── DATA_MANUAL.md                 # 数据集字典与清洗说明
│   └── pdf/                           # 完整手册双语 PDF
├── course_report/                     # 10 页精简学术报告（中/英 R Markdown 源码与 PDF）
├── requirements.txt                  # 核心 Python 依赖
├── CITATION.cff                      # 项目引用信息
├── run_all.R                         # 依次执行 9 个 R 分析与诊断脚本（同步生成中/英主图）
├── assets/avatars/                   # 球星头像与署名
├── R/                                # 分析、诊断与公共函数（00–09b + helpers.R）
├── scripts/                          # 数据下载、11footy 提取、头像裁切与手册 PDF 编译脚本
├── output/
│   ├── figures/                      # 240 dpi 图表
│   │   ├── en/                       # 24 张英文主线图
│   │   └── diagnostics/              # 模型诊断图
│   └── tables/                       # 系数、球员汇总与诊断表
├── .gitignore                        # 忽略本地 data/ 与 cache/
└── LICENSE                           # MIT 协议
```

> 原始数据 `data/` 约 **10 GiB**，不直接入库；通过 `scripts/download_datasets.py` 拉取公开存档后，流水线自动构建 `cache/`。

---

## 如何复现实验

### 1. 环境准备

- **R 环境**：建议 `R >= 4.4`（已在 `R 4.6.1` 验证通过）：

```r
install.packages(c(
  "data.table", "dplyr", "tidyr", "jsonlite",
  "ggplot2", "ggrepel", "scales", "stringi", "png"
))
```

- **Python 环境**（下载数据、提取 `11footy` 数据与裁切头像）使用 `Python >= 3.9`。

```bash
pip install -r requirements.txt
```

### 2. 下载数据并运行全流程

```bash
# 下载公开数据集并运行分析
python scripts/download_datasets.py --tier all
Rscript run_all.R

# 可选：重新编译完整手册双语 PDF（需要 Pandoc 与 XeLaTeX）
python scripts/build_pdf.py

# 可选：重新编译 10 页精简学术报告（需要 rmarkdown + XeLaTeX）
Rscript course_report/render_reports.R
```

以上命令均在仓库根目录运行。只需补齐阵容库时，可用 `python scripts/download_datasets.py --tier 11footy`。如已有缓存，可单独重跑脚本，例如 `Rscript R/06_player_case_comparison.R`。

---

## 数据来源、参考文献与许可

### 公开数据与素材致谢
- **射门与联赛统计**：Understat、FBref（经 `worldfootballR_data` 历史开源归档整理）
- **首发阵容与逐场出场**：[11footy 数据集](https://github.com/fm-devlab/11footy-dataset)（fm-devlab，CC BY-NC 4.0）
- **欧战射门诊断**：FotMob（经 `worldfootballR_data` 历史开源归档整理）
- **全事件与防守帧**：[Hudl StatsBomb Open Data](https://github.com/hudl/open-data)
- **球星圆形肖像**：[Wikimedia Commons](assets/avatars/ATTRIBUTION.md)（CC 开源肖像，详见署名表）

### 主要方法参考
1. **Rathke, A. (2017)**. *An Examination of Expected Goals and Shot Efficiency in Soccer*. Journal of Human Sport and Exercise.
2. **Robberechts, P., & Davis, J. (2020)**. *How Data Availability Affects the Ability to Learn Good xG Models*. MLSA / ECML-PKDD Workshop.
3. **Davis, J., & Robberechts, P. (2024)**. *Biases in Expected Goals Models Confound Finishing Ability*. arXiv:2401.09940.
4. **Decroos, T., Bransen, L., Van Haaren, J., & Davis, J. (2019)**. *Actions Speak Louder than Goals: Valuing Player Actions in Soccer* (`VAEP`). ACM SIGKDD.
5. **Spearman, W. (2018)**. *Beyond Expected Goals* (`Pitch Control` / `OBSO`). MIT Sloan Sports Analytics Conference.
6. **Fernández, J., & Bornn, L. (2018)**. *Wide Open Spaces: A Statistical Technique for Measuring Space Creation in Professional Soccer*. MIT Sloan Sports Analytics Conference.
7. **Sumpter, D. (2016)**. *Soccermatics: Mathematical Adventures in the Beautiful Game*. Bloomsbury Sigma.

### 开源协议
- 本仓库原创分析脚本与文档按 **[MIT License](LICENSE)** 开源；
- 所有原始比赛数据与肖像素材版权归各自原发布方所有，复用请遵守对应上游条款。
- 项目引用信息见 [CITATION.cff](CITATION.cff)。
