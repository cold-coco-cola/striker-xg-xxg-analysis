# 如何科学衡量前锋的终结能力：统一 10 季 `xG` 与 `xxG` 三分解

仅靠“赛季总进球”或“射门转化率”评价前锋，常常与球场直觉打架；而只用 `G - xG` 看射门把握效率，又彻底抹平了更关键的上游能力——**“能不能创造出这脚射门”**。

本项目同时作为统计/数据分析课程项目完成，全部基于公开足球数据与透明统计模型，将主线统一锁定于 **`2014/15–2023/24` 完整 10 个五大联赛赛季（`428,352` 脚运动战非点球射门、`9,625` 球员-赛季、`160` 家俱乐部）**：
- 先用透明逻辑回归建出参考 **`My_xG`**（10 折留一赛季交叉验证）并与原生 `Understat xG` 逐脚对比，确立统一主口径；
- 主线基于 `11footy` 赛前首发战术角色与比赛级对数联结准泊松模型（PPML）估计同条件基线 **`xxG`**，将球员净进球贡献精确拆为**无球创造、有球自创、射门把握效率**三部分，并配套**长期锋线同侪标准分**、**方差贡献与跨队转会稳健性检验**、**全流程模型残差诊断**与 **StatsBomb 细粒度补充实验**。

> - **完整实证手册**（含全部方法推导、实证解读与全套 `240 dpi` 单图图表）：[STRIKER_EVALUATION_GUIDE.md](STRIKER_EVALUATION_GUIDE.md)
> - **课堂展示 PPT**（针对 8–10 分钟课程汇报精简的 18 页主线演示，扩展诊断与微观校验见手册）：[output/striker_evaluation_presentation.pptx](output/striker_evaluation_presentation.pptx)

---

## 方法框架一览

| 阶段 | 核心问题 | 方法与数据口径 | 主要输出 |
| :--- | :--- | :--- | :--- |
| **1. 基础口径与参考 `My_xG`** | 总进球与转化率为何失真？`xG` 如何建模？ | $105\times 68\text{ m}$ 物理标定 + 样条/交互逻辑回归（10 折 LOSO-CV），与原生 `Understat xG` 逐脚与分组校准对照 | [fig03a](output/figures/fig03a_myxg_distance_curves.png)–[fig03f](output/figures/fig03f_myxg_vs_understat_by_prob.png), [01c](output/tables/01c_myxg_model_selection.csv) |
| **2. `xG` 缺陷与 `xxG` 三分解** | 只看 $G - \text{xG}$ 为何漏掉机会创造？如何区分无球、有球与射术？ | 比赛级对数 PPML（`264,002` 次出场、160 队留一验证）估计 `xxG` 并完成三分解，辅以 `xShots` 选位质量与队友对照 | [fig01](output/figures/fig01_conversion_funnel_understat.png), [fig02a](output/figures/fig02a_psxg_season_dist.png)–[fig02b](output/figures/fig02b_psxg_career_scatter.png), [fig04](output/figures/fig04_main10yr_volume_vs_efficiency.png)–[fig09](output/figures/fig09_main10yr_stars_trajectory.png), [02](output/tables/02_main10yr_player_decomposition.csv), [02a](output/tables/02a_main10yr_ppml_summary.csv) |
| **3. 结构检验与模型诊断** | 净进球差距主要来自哪一项？换队后指标是否稳健？模型假设是否可靠？ | 精确协方差方差分解、跨季重复性与 `1,238` 对转会不变性检验，以及比赛级 PPML 与逻辑回归残差诊断 | [fig10](output/figures/fig10_variance_decomposition.png), [04](output/tables/04_validation_summary.csv), [09a](output/tables/09a_ppml_oof_diagnostics.csv), [diagnostics/](output/figures/diagnostics) |
| **4. 独立补充实验** | 缺防守空间坐标代价多大？单回合战术环境下结论是否一致？ | `StatsBomb 15/16` 防守帧消融、`295,560` 回合微观 `xShot` 与同场队友检验 | [fig_supp01a](output/figures/fig_supp01a_freezeframe_odds_ratio.png)–[fig_supp04](output/figures/fig_supp04_micro_teammate_tilt.png), [03d](output/tables/03d_sb1516_possession_decomp.csv) |

### 核心数学表达

1. **核心三分解（主线统一采用原生 `Understat xG`）**：
   $$G_{\text{np}} - \text{xxG} = \underbrace{(\text{xG}_{\text{off}} - \text{xxG}_{\text{off}})}_{\text{I. 无球创造}} + \underbrace{(\text{xG}_{\text{on}} - \text{xxG}_{\text{on}})}_{\text{II. 有球自创}} + \underbrace{(G_{\text{np}} - \text{xG})}_{\text{III. 射门把握效率}}$$
2. **比赛级 `xxG` 基准模型（对数联结准泊松 PPML，[完整特征展开](STRIKER_EVALUATION_GUIDE.md#42-比赛级-xxg-基准模型)）**：
   $$\ln \mathbb{E}[Y_{ij}] = \ln\!\left(\frac{t_{ij}}{90}\right) + \mathbf{x}_{ij}^\top \boldsymbol{\beta} + \alpha_{c(ij)}$$
   特征向量 $\mathbf{x}_{ij}$ 包含 `11footy` 赛前首发战术角色与双中锋指示项、主客场、双方控球率及剔除当场的防守被射门量/质，以及角色 × 本队控球交互项。
3. **参考 `My_xG` 模型（逻辑回归，第 2 章原理对照）**：
   $$\ln\!\left(\frac{\text{My\_xG}_i}{1 - \text{My\_xG}_i}\right) = \beta_0 + \mathbf{x}_i^\top \boldsymbol{\beta}$$
   特征向量 $\mathbf{x}_i$ 包含距离/张角自然三次样条、射门部位与进攻情境、头球距离/张角交互项及 10 类前置动作。

---

## 核心图表预览

全套图表均为 `240 dpi` 宽屏单图演示版，存放于 [`output/figures/`](output/figures) 与 [`output/figures/diagnostics/`](output/figures/diagnostics)：

| 1. 8 位核心球星 10 季三分解与实值对照 | 2. 无球创造：梅西与 C罗在长期前场主力中的位置 |
| :---: | :---: |
| ![8 位核心球星 10 季三分解](output/figures/fig08_main10yr_stars_decomp_bar.png) | ![无球创造分布定位](output/figures/fig08g_main10yr_dist_offball.png) |
| **3. 梅西 vs C罗四维标准分对比** | **4. 比赛级 PPML 基准四联诊断** |
| ![梅西 vs C罗四维标准分](output/figures/fig08e_main10yr_messi_ronaldo_zscores.png) | ![比赛级 PPML 基准四联诊断图](output/figures/diagnostics/diag05_benchmark_classic_4panel.png) |

个人标准分与同侪排名采用长期前场主力池 **`front3_100`**（266 人：累计出场 $\ge 100\times 90$ 分钟且 `11footy` 前场角色占比 $\ge 50\%$，含法甲背景），滤除短样本波动并避免低射门中场压缩标准差。[无球（fig08b）](output/figures/fig08b_main10yr_stars_offball_bar.png) · [有球（fig08c）](output/figures/fig08c_main10yr_stars_onball_bar.png) · [射术（fig08d）](output/figures/fig08d_main10yr_stars_finishing_bar.png) · [梅罗四维标准分（fig08e）](output/figures/fig08e_main10yr_messi_ronaldo_zscores.png) · [分布定位四单图（fig08f–08i）](output/figures/fig08f_main10yr_dist_net.png) · [敏感性明细表（06e）](output/tables/06e_main10yr_messi_ronaldo_zscores.csv)

---

## 仓库目录与阅读建议

想先快速了解整体思路与可视化结果，可以先翻 [课堂展示 PPT](output/striker_evaluation_presentation.pptx)，再按 **`README.md` → `STRIKER_EVALUATION_GUIDE.md` → `output/figures/` 与 `output/tables/`** 深入阅读；如需复现代码或核对原始字段，再看 `R/` 与 `DATA_MANUAL.md`。

```text
striker-xg-xxg-analysis/
├── README.md                                  # 项目总览与复现说明
├── STRIKER_EVALUATION_GUIDE.md                # 完整方法与实证手册（含全部图表与扩展分析）
├── DATA_MANUAL.md                             # 公开数据集字典与清洗避坑指南
├── run_all.R                                  # 一键顺序运行全套 9 个 R 分析与诊断脚本
├── assets/avatars/                            # 8 位核心球星 Wikimedia Commons 开源圆形头像与署名清单
├── R/                                         # 模块化 R 脚本（00 -> 09b + helpers.R）
├── scripts/                                   # 数据下载、11footy 提取、头像裁切与课程 PPT 自动生成脚本
├── output/
│   ├── striker_evaluation_presentation.pptx   # 课程汇报用 18 页精简展示 PPT（代码自动生成）
│   ├── figures/                               # 全套 240 dpi 单图图表（含 diagnostics/）
│   └── tables/                                # 全套系数表、球星汇总表与诊断表 (01a–09i)
├── .gitignore                                 # 忽略原始数据 data/、缓存 cache/ 与本地编辑器文件
└── LICENSE                                    # MIT 协议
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

- **Python 环境**（拉取原始数据、提取 `11footy`、生成球星头像与重建课程 PPT）：`Python >= 3.9`：

```bash
pip install requests pillow matplotlib numpy
```

### 2. 下载数据并运行全流程

```bash
# 1. 拉取全部公开足球数据集至 data/（可按需指定 --tier，见 DATA_MANUAL.md）
python scripts/download_datasets.py --tier all

# 2. （可选）重新拉取并裁切 8 位球星圆形头像（仓库 assets/avatars/ 已预置）
python scripts/fetch_player_avatars.py

# 3. 一键运行全部 9 个 R 脚本，重新生成全部 tables 与 figures
Rscript run_all.R

# 4. （可选）一键重建 18 页课程汇报 PPT（自动调用 scripts/render_ppt_scatters.R）
python scripts/build_presentation.py
```

单补阵容库可运行 `python scripts/download_datasets.py --tier 11footy`；如已有缓存，也可单独重跑任一脚本（如 `Rscript R/06_player_case_comparison.R`）。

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
