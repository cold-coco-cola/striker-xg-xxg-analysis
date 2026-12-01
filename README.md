# Striker Goalscoring Evaluation: Self-Built `My_xG` & 11-Season `xxG` Decomposition

本项目采用完全公开透明的统计学工具（自然三次样条 + 物理交互项逻辑回归 `My_xG`、加权最小二乘上游供球基准 `xxG`、精确代数分解、协方差方差贡献分解与光学追踪边界校验），在 **2014/15–2024/25 连续 11 个完整五大联赛赛季**口径下拆解前锋的无球机会创造、持球自创、禁区内外表现与射门把握效率。

> 详细原理推导、图文编排与实验手册请直接阅读：[STRIKER_EVALUATION_GUIDE.md](STRIKER_EVALUATION_GUIDE.md)

---

## 目录结构

| 路径 | 说明 |
| :--- | :--- |
| [STRIKER_EVALUATION_GUIDE.md](STRIKER_EVALUATION_GUIDE.md) | 全流程科普教材风方法指南与可视化图册 |
| [DATA_MANUAL.md](DATA_MANUAL.md) | 本地 8 大公开足球数据源说明与坐标系避坑手册 |
| [`R/`](R) | 全套核心建模、验证与绘图脚本（`helpers.R` 及 `00`–`08`） |
| [`scripts/`](scripts) | 数据断点续传下载与元数据巡检脚本 |
| [`output/figures/`](output/figures) | 全套 `220 dpi` 高清分析图与对比附图 |
| [`output/tables/`](output/tables) | 全部建模系数、球星对比与分区统计 CSV 明细表 |

> **注**：`data/`（约 9.5 GB 原始公开数据集）与 `cache/`（中间 `.rds` 缓存）已通过 [`.gitignore`](.gitignore) 自动忽略，不随代码库托管。

---

## 复现流程

1. **准备环境**：安装 `R >= 4.4`（含 `data.table`, `dplyr`, `tidyr`, `splines`, `jsonlite`, `ggplot2`, `ggrepel`, `scales`, `stringi`）与 `Python 3`。
2. **拉取公开数据**：参考 [DATA_MANUAL.md](DATA_MANUAL.md) 运行 [`scripts/download_datasets.py`](scripts/download_datasets.py) 获取底层数据集至 `data/`。
3. **顺序运行 R 分析流水线**（Windows PowerShell 示例）：

```powershell
$r = "C:\Program Files\R\R-4.6.1\bin\Rscript.exe"
foreach ($s in @(
  "R/00_prepare_cache.R",
  "R/01_diagnose_xg_and_conversion.R",
  "R/01b_myxg_vs_commercial_compare.R",
  "R/02_xshot_and_goal_decomposition.R",
  "R/03_micro_statsbomb_and_wyscout.R",
  "R/04_validation_and_reliability.R",
  "R/05_skillcorner_boundary_check.R",
  "R/06_player_case_comparison.R",
  "R/07_compare_previous_commercial_plots.R",
  "R/08_inside_vs_outside_box_analysis.R"
)) {
  & $r $s
  if ($LASTEXITCODE -ne 0) { throw "Failed at $s" }
}
```
