[简体中文](README.md) | English

# How to Evaluate Striker Finishing Scientifically

Season goal totals and conversion rates can mislead when players get different minutes, different chances, or penalty duties. Goals minus expected goals ($G - \text{xG}$) measures finishing relative to the chances a player took, but gives no credit for creating those shots in the first place.

This statistics course project uses public data from **10 complete seasons in Europe's big five leagues (2014/15–2023/24)**, covering **428,352 open-play non-penalty shots, 9,625 player-seasons, and 160 clubs**. We build a transparent reference xG model and compare it shot by shot with Understat. We then use pre-match roles from 11footy and match-level Poisson pseudo-maximum likelihood (PPML) to estimate an xxG baseline for players in comparable roles and match contexts. The difference between actual goals and xxG splits exactly into **Off-Ball Creation, On-Ball Creation, and Finishing Efficiency**. The analysis also provides long-term attacking peer z-scores, variance and transfer checks, model diagnostics, and two possession and shot-level experiments using StatsBomb.

- **Complete empirical guide** (7 chapters, full methodology, and 35 figures): [English guide](docs/STRIKER_EVALUATION_GUIDE.en.md) · [中文手册](docs/STRIKER_EVALUATION_GUIDE.md) | **Full PDFs**: [English PDF](docs/pdf/striker_evaluation_guide_en.pdf) · [Chinese PDF](docs/pdf/striker_evaluation_guide_zh.pdf)
- **10-page concise academic report** (print-ready summary with core results and diagnostics): [English PDF](course_report/striker_report_en.pdf) · [Chinese PDF](course_report/striker_report_zh.pdf)

## Methods at a Glance

| Stage | Question | Method | Selected outputs |
| :--- | :--- | :--- | :--- |
| **1. Shot-level xG** | How do we account for the quality of each chance? | Calibrate shot coordinates to a $105\times 68\text{ m}$ pitch. Fit logistic regressions with splines and interactions, validate with 10 leave-one-season-out folds, and compare My_xG with native Understat xG shot by shot and by calibration group. | [Distance curves](output/figures/en/fig03a_myxg_distance_curves.png) · [Calibration by probability](output/figures/en/fig03f_myxg_vs_understat_by_prob.png) · [Model selection](output/tables/01c_myxg_model_selection.csv) |
| **2. The xxG decomposition** | How much does a player add through chance creation and finishing? | Fit a match-level log-link PPML baseline across 264,002 appearances with leave-one-club-out validation over 160 clubs. Use expected shot counts (xShots) to examine shot quantity, shot location quality, and teammate shot volume. | [Finishing funnel](output/figures/en/fig01_conversion_funnel_understat.png) · [Execution and luck](output/figures/en/fig02b_psxg_career_scatter.png) · [Player decomposition](output/tables/02_main10yr_player_decomposition.csv) · [PPML summary](output/tables/02a_main10yr_ppml_summary.csv) |
| **3. Robustness and diagnostics** | Which components drive differences in goals? Do the measures hold up across seasons and after transfers? | Decompose variance exactly using covariance, test repeatability and invariance across 1,238 transfer pairs, and check PPML and logistic regression residuals. | [Variance contributions](output/figures/en/fig10_variance_decomposition.png) · [Validation summary](output/tables/04_validation_summary.csv) · [Out-of-fold diagnostics](output/tables/09a_ppml_oof_diagnostics.csv) |
| **4. StatsBomb supplements** | How much do defensive positioning and possession-level tactics matter? | Ablate defensive freeze-frame features in 2015/16 and estimate xShot and teammate effects across 295,560 attacking possessions. | [Freeze-frame odds ratios](output/figures/fig_supp01a_freezeframe_odds_ratio.png) · [Teammate shot check](output/figures/fig_supp04_micro_teammate_tilt.png) · [Possession-level decomposition](output/tables/03d_sb1516_possession_decomp.csv) |

### Core Equations

1. **Net Goal Contribution** uses native Understat xG and separates chance creation from finishing.

   $$G_{\text{np}} - \text{xxG} = \underbrace{(\text{xG}_{\text{off}} - \text{xxG}_{\text{off}})}_{\text{I. Off-Ball Creation}} + \underbrace{(\text{xG}_{\text{on}} - \text{xxG}_{\text{on}})}_{\text{II. On-Ball Creation}} + \underbrace{(G_{\text{np}} - \text{xG})}_{\text{III. Finishing Efficiency}}$$

2. **Match-level xxG** controls for 11footy starting roles and two-center-forward lineups, home advantage, both teams' possession and defensive shot volume and quality with the current match omitted, and role × team possession interactions. [Full model specification](docs/STRIKER_EVALUATION_GUIDE.en.md#42-the-match-level-xxg-baseline-model)

   $$\ln \mathbb{E}[Y_{ij}] = \ln\!\left(\frac{t_{ij}}{90}\right) + \mathbf{x}_{ij}^\top \boldsymbol{\beta} + \alpha_{c(ij)}$$

3. **Reference My_xG** uses natural cubic splines for distance and angle, body part and play situation, header interactions with distance and angle, and 10 preceding-action categories.

   $$\ln\!\left(\frac{\text{My\_xG}_i}{1 - \text{My\_xG}_i}\right) = \beta_0 + \mathbf{x}_i^\top \boldsymbol{\beta}$$

## Figure Preview

| Eight featured players over 10 seasons | Messi and Ronaldo in the Off-Ball Creation distribution |
| :---: | :---: |
| ![Three-part decomposition for eight featured players](output/figures/en/fig08_main10yr_stars_decomp_bar.png) | ![Off-Ball Creation distribution for long-term attacking peers](output/figures/en/fig08g_main10yr_dist_offball.png) |
| **Messi and Ronaldo across four measures** | **Match-level PPML diagnostics** |
| ![Messi and Ronaldo z-scores across four measures](output/figures/en/fig08e_main10yr_messi_ronaldo_zscores.png) | ![Four-panel match-level PPML residual and influence diagnostics](output/figures/diagnostics/diag05_benchmark_classic_4panel.png)<br>*Panels show actual minus fitted off-ball xG per 90, a normal Q–Q plot of standardized deviance residuals, residual scale by fitted percentile, and standardized Pearson residuals by leverage with Cook's distance contours.* |

Attacking Peers (`front3_100`) consists of 266 long-term attacking regulars, including Ligue 1 players, with $\ge 100\times 90$ minutes and a minutes-weighted front-three role share of $\ge 50\%$ in 11footy. This reduces short-sample noise and avoids compressing the standard deviation with low-shot midfielders. [Off-ball rankings](output/figures/en/fig08b_main10yr_stars_offball_bar.png) · [On-ball rankings](output/figures/en/fig08c_main10yr_stars_onball_bar.png) · [Finishing rankings](output/figures/en/fig08d_main10yr_stars_finishing_bar.png) · [Sensitivity table](output/tables/06e_main10yr_messi_ronaldo_zscores.csv)

## Repository Layout

The guide explains the methods and results. For source coverage, field definitions, and cleaning notes, see the [Data Manual (Chinese)](docs/DATA_MANUAL.md).

```text
striker-xg-xxg-analysis/
├── README.md                         # Chinese homepage
├── README.en.md                      # English homepage
├── docs/
│   ├── STRIKER_EVALUATION_GUIDE.md    # Chinese empirical guide
│   ├── STRIKER_EVALUATION_GUIDE.en.md # English empirical guide
│   ├── DATA_MANUAL.md                 # Dataset dictionary and cleaning notes
│   └── pdf/                           # Bilingual full-guide PDFs
├── course_report/                     # 10-page concise academic reports (ZH & EN Rmd + PDF)
├── requirements.txt                  # Core Python dependencies
├── CITATION.cff                      # Project citation metadata
├── run_all.R                         # Runs nine R scripts (outputs both ZH & EN main figures)
├── assets/avatars/                   # Player portraits and attribution
├── R/                                # Analysis, diagnostics, and shared helpers (00–09b)
├── scripts/                          # Dataset downloader, 11footy extractor, avatars, and PDF build
├── output/
│   ├── figures/                      # 240 dpi figures
│   │   ├── en/                       # 24 main figures in English
│   │   └── diagnostics/              # Model diagnostics
│   └── tables/                       # Coefficients, player summaries, and diagnostics
├── .gitignore                        # Excludes local data/ and cache/
└── LICENSE                           # MIT license
```

The downloader fetches about **10 GiB** of public data into `data/`. The pipeline builds `cache/` locally.

## Reproducibility

### Environment

Use R 4.4 or later (verified with R 4.6.1) and Python 3.9 or later. Install the R packages in an R session.

```r
install.packages(c(
  "data.table", "dplyr", "tidyr", "jsonlite",
  "ggplot2", "ggrepel", "scales", "stringi", "png"
))
```

From the repository root, install the core Python dependencies, download the datasets, and run the analysis.

```bash
pip install -r requirements.txt
python scripts/download_datasets.py --tier all
Rscript run_all.R
```

The pipeline renders all 24 English main figures in `output/figures/en/`. To rebuild both PDF guides, use Pandoc and XeLaTeX.

```bash
python scripts/build_pdf.py
Rscript course_report/render_reports.R
```

Use `python scripts/download_datasets.py --tier 11footy` to download only the lineup data. With the relevant caches available, rerun individual scripts as needed, for example `Rscript R/06_player_case_comparison.R`.

## Data, References, and License

### Data and Image Credits

- Understat and FBref supply shot and league statistics through historical archives in `worldfootballR_data`.
- The 11footy dataset by fm-devlab supplies starting lineups and match appearances (CC BY-NC 4.0). [11footy dataset](https://github.com/fm-devlab/11footy-dataset)
- FotMob supplies European competition shot data through historical archives in `worldfootballR_data`.
- Hudl StatsBomb supplies event data and defensive freeze frames. [StatsBomb Open Data](https://github.com/hudl/open-data)
- The circular player portraits use openly licensed Wikimedia Commons images. [Image attribution](assets/avatars/ATTRIBUTION.md)

### Methodological References

1. Rathke, A. (2017). *An Examination of Expected Goals and Shot Efficiency in Soccer*. Journal of Human Sport and Exercise.
2. Robberechts, P., & Davis, J. (2020). *How Data Availability Affects the Ability to Learn Good xG Models*. MLSA / ECML-PKDD Workshop.
3. Davis, J., & Robberechts, P. (2024). *Biases in Expected Goals Models Confound Finishing Ability*. arXiv:2401.09940.
4. Decroos, T., Bransen, L., Van Haaren, J., & Davis, J. (2019). *Actions Speak Louder than Goals: Valuing Player Actions in Soccer* (VAEP). ACM SIGKDD.
5. Spearman, W. (2018). *Beyond Expected Goals* (Pitch Control / OBSO). MIT Sloan Sports Analytics Conference.
6. Fernández, J., & Bornn, L. (2018). *Wide Open Spaces: A Statistical Technique for Measuring Space Creation in Professional Soccer*. MIT Sloan Sports Analytics Conference.
7. Sumpter, D. (2016). *Soccermatics: Mathematical Adventures in the Beautiful Game*. Bloomsbury Sigma.

The original analysis code and documentation are released under the MIT license. Data and portraits remain subject to their original publishers' terms. [MIT license](LICENSE) · [CITATION.cff](CITATION.cff)
