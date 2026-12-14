# How to Evaluate Striker Finishing Scientifically: A 10-Season xG and xxG Decomposition

> **Language / 语言**：[简体中文](STRIKER_EVALUATION_GUIDE.md) · English | **PDF Download**: [English PDF](pdf/striker_evaluation_guide_en.pdf) · [Chinese PDF](pdf/striker_evaluation_guide_zh.pdf) | [Back to README](../README.en.md)

> How should we measure a player's finishing scientifically? Should we count goals or measure efficiency? What kind of efficiency, and what else matters? Using 10 seasons of data from Europe's big five leagues, we develop a method for estimating how many extra goals a player contributes to their team in open play and apply it to several prominent players.

---

## Chapter 1 | What Should We Measure?

Season goal totals and shot conversion rates are the most common ways to judge strikers, but both can conflict with what we see on the pitch. This chapter identifies the factors we need to account for first.

### 1.1 Total Goals, Per 90 Minutes, and Non-Penalty Goals

Two factors distort direct comparisons of goal totals.

1. **Unequal playing time.** An ever-present starter, a player who misses time through injury, and a substitute play different minutes. Convert total minutes played into 90-minute equivalents, $M_{90} = \text{total minutes played} / 90$.
2. **Penalty duties obscure open-play creation.** Penalties are converted at about $76\%$–$79\%$, and the team's pecking order usually determines who takes them. A player's ability to create chances in that match has little bearing on the assignment. The starting point for measuring open-play output is therefore **non-penalty goals per 90 minutes**.

$$\text{npG}_{90} = \frac{G_{\text{np}}}{M_{90}}$$

The main analysis uses **10 consecutive complete seasons in Europe's big five leagues, from 2014/15 to 2023/24**. It excludes penalties, direct free kicks (DFKs), and own goals. Shots and goals come from Understat, and minutes played come from FBref. The models and scatterplot background samples include Ligue 1. The featured comparisons exclude Mbappé and Cavani, who played primarily in Ligue 1, and retain Neymar.

The table gives the raw 10-season totals across all appearances for the eight featured players.

| Player (clubs, 2014/15–2023/24) | Appearances (matches / $M_{90}$) | Total goals | Penalties (scored / taken) | Direct free kicks (DFKs) | Goals excluding penalties and DFKs ($G_{\text{np}}$) | Total goals / 90 | $G_{\text{np}}$ / 90 ($\text{npG}_{90}$) |
| :--- | :---: | :---: | :---: | :---: | :---: | :---: | :---: |
| **Haaland** (Dortmund / Man City) | 133 / $118.9$ | 125 | $22 / 25$ | 0 | 103 | $1.05$ | **$0.87$** |
| **Lewandowski** (Bayern / Barcelona) | 322 / $297.7$ | **280** | $39 / 43$ | 4 | 237 | $0.94$ | **$0.80$** |
| **Suárez** (Barcelona / Atlético) | 258 / $224.8$ | 179 | $14 / 17$ | 2 | 163 | $0.80$ | **$0.73$** |
| **Cristiano Ronaldo** (Real Madrid / Juventus / Man United) | 265 / $250.3$ | 234 | **$51 / 63$** | 6 | 177 | $0.93$ | **$0.71$** |
| **Messi** (Barcelona / PSG) | 301 / $283.8$ | 253 | $28 / 39$ | **30** | 195 | $0.89$ | **$0.69$** |
| **Kane** (Tottenham / Bayern) | 338 / $323.4$ | 246 | $38 / 42$ | 2 | 206 | $0.76$ | **$0.64$** |
| **Benzema** (Real Madrid) | 280 / $243.7$ | 166 | $25 / 30$ | 1 | 140 | $0.68$ | **$0.57$** |
| **Neymar** (Barcelona / PSG) | 209 / $195.8$ | 140 | $30 / 35$ | 7 | 103 | $0.72$ | **$0.53$** |

*The table includes every appearance. From Chapter 4 onward, the main analysis uses a season threshold of $\ge 900$ minutes, which drops Ronaldo's 520-minute half-season at Manchester United in 2022/23 (1 goal from 25 shots). His main-panel totals are then $244.1\,M_{90}$, 176 goals, 1,240 shots, and $\text{npG}_{90} = 0.72$. The other 7 players have identical totals in both samples.*

---

### 1.2 Shot Conversion Rate

A player who gets more chances already has more opportunities to score per 90. We also need to measure how efficiently a striker turns those chances into goals.

A common measure after excluding penalties and direct free kicks is **shot conversion rate**.

$$\text{ConvRate} = \frac{G_{\text{np}}}{S_{\text{np}}}$$

| Player (2014/15–2023/24, Understat) | Shots excluding penalties and DFKs ($S_{\text{np}}$) | Goals excluding penalties and DFKs ($G_{\text{np}}$) | Shot conversion rate ($\text{ConvRate}$) |
| :--- | :---: | :---: | :---: |
| **Haaland** | 424 | 103 | **$24.3\%$** |
| **Suárez** | 750 | 163 | **$21.7\%$** |
| **Lewandowski** | 1249 | 237 | **$19.0\%$** |
| **Neymar** | 575 | 103 | **$17.9\%$** |
| **Messi** | 1103 | 195 | **$17.7\%$** |
| **Kane** | 1195 | 206 | **$17.2\%$** |
| **Benzema** | 839 | 140 | **$16.7\%$** |
| **Cristiano Ronaldo** | 1265 | 177 | **$14.0\%$** |

The denominator counts both a tap-in into an empty net from the six-yard box and a strike from outside the penalty area as one shot. Players more willing to shoot from half-chances or from distance swell that denominator and dilute their conversion rates. A fair comparison first estimates each shot's probability of scoring. This is **Expected Goals ($\text{xG}$)**.

---

## Chapter 2 | How Expected Goals Work and How My_xG Compares

Commercial providers publish xG, but their machine-learning or deep-learning algorithms are opaque. To show how xG can be constructed statistically, we build a transparent logistic-regression reference model, **My_xG**, from scratch on $N = 428{,}352$ open-play shots across the 10 complete seasons from 2014/15 to 2023/24. We compare it shot by shot with Understat's native xG to choose the measure used in the rest of the main analysis.

### 2.1 Model Form and Features

Let $Y_i \in \{0, 1\}$ indicate whether shot $i$ scores and let $p_i = \text{My\_xG}_i = \mathbb{P}(Y_i = 1 \mid \mathbf{x}_i)$. The logistic regression is

$$\ln\!\left(\frac{p_i}{1 - p_i}\right) = \beta_0 + \mathbf{x}_i^\top \boldsymbol{\beta} \quad \Longleftrightarrow \quad p_i = \frac{1}{1 + e^{-(\beta_0 + \mathbf{x}_i^\top \boldsymbol{\beta})}}$$

The parameters $\boldsymbol{\theta} = (\beta_0, \boldsymbol{\beta})$ are obtained by maximum likelihood estimation (MLE).

$$\hat{\boldsymbol{\theta}} = \arg\max_{\beta_0, \boldsymbol{\beta}} \sum_{i=1}^{N} \Big[\, y_i \ln p_i + (1 - y_i)\ln(1 - p_i) \,\Big]$$

The main reference model, M5, uses four groups of features in $\mathbf{x}_i$.

- **Nonlinear shot geometry.** A natural cubic spline with 7 degrees of freedom for distance to the center of goal $d_i$, clipped to $[0.5, 45]\text{ m}$, and one with 6 degrees of freedom for the angle between the posts $\theta_i$ ($[0.02, 2.80]$ radians). These capture the steep drop-off close to goal and the more gradual change at long range.
- **Body part and situation.** Headers and other body parts are compared with footed shots. Corners and set-piece moves are compared with regular open play.
- **Header interactions.** The header indicator interacts separately with centered log distance $\ln(1+d_i) - \ln 10.5$ and centered angle $\theta_i - 0.65$. This allows header probabilities to fall faster with distance than those of footed shots while avoiding collinearity with the main distance term.
- **Preceding action.** Understat's inputs are grouped into 10 categories (pass, cross, through ball, chipped pass, rebound, take-on, ball recovery, aerial duel, lay-off, and other). These distinguish how difficult shots from the same location can be depending on how the ball arrives.

Model selection follows M1 (linear geometry) → M2 (body part and situation) → M3 (splines) → M4a/M4b (header interactions) → M5 (preceding action). We use **10-fold leave-one-season-out cross-validation (LOSO-CV)**, training on the other 9 seasons to predict season $s$. [Model selection](../output/tables/01c_myxg_model_selection.csv) · [Coefficients](../output/tables/01d_myxg_coefficients_main.csv)

![Shot probability by distance in the My_xG reference model](../output/figures/en/fig03a_myxg_distance_curves.png)

![My_xG out-of-fold calibration in 20 bins over 10 seasons](../output/figures/en/fig03b_myxg_oof_calibration.png)

- From M1 to M5, adding body part and situation, natural cubic splines for distance and angle, header interactions, and the 10 preceding-action categories steadily reduces out-of-fold log loss from 0.2853 to 0.2681. ROC-AUC rises from 0.7478 to 0.7936, and BIC falls from 244,389 to 229,945. Each step yields a highly significant likelihood-ratio test ($p \le 1.3\times 10^{-28}$).
- In fig03a, scoring probability for both footed shots and headers falls sharply close to goal and more gradually at range. Headers fall off faster as distance increases. In fig03b, the 20 bins closely follow the ideal 45° calibration line. The ratio of total out-of-fold predicted goals to total actual goals across 10 seasons is 1.0003 (42,954.3 vs 42,942).

---

### 2.2 My_xG vs. Native Understat xG

On the same $428{,}352$ shots, we compare out-of-fold My_xG from the 10-fold M5 model with native Understat xG for shot-level accuracy, cumulative player estimates, and calibration by distance and predicted probability. [Table 01g](../output/tables/01g_myxg_vs_commercial_metrics.csv) · [Table 01h](../output/tables/01h_myxg_vs_commercial_players.csv)

![Player totals over 10 seasons for Understat xG and My_xG](../output/figures/en/fig03c_myxg_vs_understat_players.png)

![Actual goals, Understat xG, and My_xG over 10 seasons for eight featured players](../output/figures/en/fig03d_myxg_vs_understat_stars.png)

![Observed scoring rate, Understat xG, and My_xG by shot distance](../output/figures/en/fig03e_myxg_vs_understat_by_dist.png)

![Calibration by native Understat xG probability band](../output/figures/en/fig03f_myxg_vs_understat_by_prob.png)

> Native Understat xG covers all 10 seasons and has better shot-level discrimination and log loss. **Chapters 3–5 use native Understat xG throughout the main analysis.** My_xG remains the reference for explaining the method and checking robustness.

- My_xG broadly tracks commercial xG, with a correlation of $r = 0.995$ for cumulative 10-season player totals.
- At the upper end of the horizontal axis, My_xG systematically underestimates xG for players with high cumulative expected goals. Part of the gap reflects modest overprediction by native Understat xG (about $+4.9\%$ overall and $+7.7\%$ inside the box), and part reflects missing features.
- My_xG lacks details such as how many defenders block the path to goal at the instant of the shot, the goalkeeper's position, and the direction and height of the incoming ball. Chapter 6 examines this gap. From the same coordinates, an open one-on-one and a shot through a crowd look identical to the model. It tends to underestimate players who take many high-probability chances, such as Lewandowski, Suárez, Kane, and Ronaldo. Using $G - \text{My\_xG}$ as a finishing measure would therefore inflate their scores and relatively underrate players who often score difficult chances under heavy pressure, such as Messi.
- Compared with commercial xG and observed scoring rates, My_xG clearly underestimates the probability of close-range, low-difficulty chances in the high-probability band (0.30–1.0).

---

## Chapter 3 | The Main Limitations of xG

Actual goals minus expected goals ($G_{\text{np}} - \text{xG}$) has one major blind spot as a striker evaluation measure, along with several secondary statistical limitations.

### 3.1 The Main Blind Spot in xG Is Chance Creation

Ronaldo scored 177 open-play goals over 10 seasons, yet his $G - \text{xG}$ was just +3.8. Would an average shooter in his place have scored just as many? Were his teams devoting too many resources to strikers who rely on service?

**xG evaluates conversion only once a shot is taken. The ability to create the shot falls outside that measure.**

In probability terms, xG is conditional on **a shot having occurred**. When a striker gets a shot that would otherwise never happen, whether through a sharp off-ball run or by beating a defender with the ball, the extra chance increases both expected actual goals and xG. In $G_{\text{np}} - \text{xG}$, the credit for creating that extra chance cancels out entirely. Skilled, experienced players can also get cleaner, higher-quality looks by adjusting how they make contact, using their strength to hold off a defender, or finding more room to shoot. Their xG rises in those situations even though their own ability produced the improvement.

As a result, $G_{\text{np}} - \text{xG}$ alone systematically underrates prolific poachers and players who excel at creating their own shots. Teams ultimately want to score more goals, so we need to measure both chance creation and conversion. Chapter 4 introduces the **xxG** framework for doing so.

---

### 3.2 Other Limitations

Alongside its omission of chance creation, $G_{\text{np}} - \text{xG}$ is subject to three further complications.

#### 1. Binomial Sampling Variation

Treat each shot as an independent Bernoulli trial $Y_i \sim \text{Bernoulli}(\text{xG}_i)$. The standardized residual is

$$Z = \frac{G_{\text{np}} - \sum_{i=1}^{S} \text{xG}_i}{\sqrt{\sum_{i=1}^{S} \text{xG}_i (1 - \text{xG}_i)}}$$

With a limited shot sample, random variation alone can produce large swings even without exceptional finishing skill. [Bernoulli z-score audit](../output/tables/01a_bernoulli_z_audit.csv)

![Bernoulli funnel plot of non-penalty finishing above native Understat xG over 10 seasons](../output/figures/en/fig01_conversion_funnel_understat.png)

- Most players remain within the confidence bands.
- Son Heung-min, Messi, Kane, and Griezmann sit above the bands on substantial shot samples, giving us reason to believe they are exceptional finishers. Griezmann is the surprise. The others fit the eye test.
- Some players widely regarded as elite finishers look ordinary here. Ronaldo is unremarkable, and Lewandowski and Neymar both fall below zero.
- Núñez's reputation for missing chances also shows up clearly. He is well below zero and outside the confidence bands.

#### 2. Shot Execution and Goalkeeping Are Conflated

xG uses information available before the shot. **Post-shot Expected Goals (PSxG)** re-estimates save difficulty using ball speed and where the shot crosses the goalmouth. Using 7 seasons of FBref PSxG data (2018–2024) and FotMob's European competition sample, we set $\text{PSxG}_0 = 0$ for off-target or blocked shots and split the finishing residual into two components. [PSxG decomposition and variance table](../output/tables/01b_psxg_decomposition.csv)

$$G - \text{xG} = \underbrace{(\text{PSxG}_0 - \text{xG})}_{\text{Finishing Execution}} + \underbrace{(G - \text{PSxG}_0)}_{\text{Goalkeeper \& Luck}}$$

![Single-season distributions of Finishing Execution and Goalkeeper & Luck](../output/figures/en/fig02a_psxg_season_dist.png)

- Messi shows exceptional shot execution, with Son close behind. The two pull clear of the field.
- Compared with the earlier $G-\text{xG}$ results, Messi comes out looking unlucky. His execution was even better than Son's, but the goalkeepers he faced performed better than average.
- Suárez shows a similar pattern to Messi, while Kane combines strong execution with favorable luck.

![Cumulative Finishing Execution vs. Goalkeeper & Luck, 2018–2024](../output/figures/en/fig02b_psxg_career_scatter.png)

- Ronaldo and Lewandowski benefited from favorable outcomes over 2018–2024. Their Finishing Execution was below average, and more of their surplus came from the cumulative Goalkeeper & Luck component.

#### 3. Overcounting Rebounds and Omitting Penalties Won

- **Successive shots in a possession.** A sequence of $m$ shots following rebounds can produce at most 1 goal. Adding the probabilities directly can exceed $1$, so check against the union probability $1 - \prod_{j=1}^m (1 - \text{xG}_j)$.
- **Penalties won.** When a player beats the offside trap with an off-ball run and wins a penalty (PKwon) that a teammate takes, the player gets zero credit in non-penalty statistics. A sensitivity analysis can estimate the contribution at about $0.76 \times \text{PKwon}$. [xG blind spots audit](../output/tables/01f_xg_blindspots.csv)

---

## Chapter 4 | The xxG Baseline

To measure both chance creation and conversion, we estimate a league-average baseline for each player in the same role and match context. We call it **baseline expected goals (xxG)** and use it to break down the player's Net Goal Contribution above that baseline.

### 4.1 The xxG Decomposition into Off-Ball Creation, On-Ball Creation, and Finishing Efficiency

We classify all open-play shots across the 10 seasons by the last action before the shot. Section 6.2 cross-checks the labels against the StatsBomb rule using measured carries of $\le 5$ yards.

- **Off-Ball Creation (offball)** covers close-range rebounds, aerial duels, and shots that come directly from a teammate's pass, cross, through ball, chipped pass, or lay-off.
- **On-Ball Creation (onball)** covers shots after beating a defender, chances created by winning the ball and countering, and other self-created shots without a pass from a teammate.

We estimate separate baselines under comparable conditions for off-ball and on-ball chances, $\text{xxG}_{\text{off}}$ and $\text{xxG}_{\text{on}}$. Together they give $\text{xxG} = \text{xxG}_{\text{off}} + \text{xxG}_{\text{on}}$ and the three-part decomposition used throughout the guide.

$$G_{\text{np}} - \text{xxG} = \underbrace{(\text{xG}_{\text{off}} - \text{xxG}_{\text{off}})}_{\text{I. Off-Ball Creation}} + \underbrace{(\text{xG}_{\text{on}} - \text{xxG}_{\text{on}})}_{\text{II. On-Ball Creation}} + \underbrace{(G_{\text{np}} - \text{xG})}_{\text{III. Finishing Efficiency}}$$

The first two terms sum to **Chance Creation Excess** ($\text{xG} - \text{xxG}$). The third is **Finishing Efficiency** ($G_{\text{np}} - \text{xG}$). The three terms sum exactly to the player's extra goals relative to the average under the same conditions.

---

### 4.2 The Match-Level xxG Baseline Model

The main analysis fits separate **log-link quasi-Poisson models using Poisson pseudo-maximum likelihood (PPML)** for off-ball and on-ball xG and, for the supplementary decomposition, off-ball and on-ball shot counts. The sample covers 264,002 player appearances across all 18,083 regular-season matches, 9,538 eligible player-seasons, and all 19 players of interest in the big five leagues from 2014/15 to 2023/24.

$$\ln \mu_{ij} = \ln\!\left(\frac{t_{ij}}{90}\right) + \mathbf{x}_{ij}^\top \boldsymbol{\beta} + \alpha_{c(ij)}, \qquad \mu_{ij} = \mathbb{E}[Y_{ij}]$$

Here $Y_{ij}$ is player $i$'s non-penalty output in match $j$, $t_{ij}$ is minutes played, and $\alpha_{c(ij)}$ represents 50 league–season fixed effects. We estimate the parameters by Poisson pseudo-maximum likelihood.

$$\hat{\boldsymbol{\theta}} = \arg\max_{\boldsymbol{\beta}, \boldsymbol{\alpha}} \sum_{i,j} \Big(\, Y_{ij}\ln \mu_{ij} - \mu_{ij} \,\Big)$$

**Why use log-link quasi-Poisson PPML?**

1. **Positive predictions and multiplicative effects.** Match-level shots and xG are nonnegative with many zeros. The log link writes expected output as $\mu_{ij} = \frac{t_{ij}}{90}\exp(\mathbf{x}_{ij}^\top \boldsymbol{\beta} + \alpha_{c(ij)})$, which guarantees strictly positive baselines and lets position, possession, and opposition defense act together through proportional scaling. An increase in team possession scales a center forward's and a defender's output in proportion to their respective baseline shot volumes, which better reflects how football works.
2. **Playing time enters as exposure.** The offset $\ln(t_{ij}/90)$ lets us model match totals $Y_{ij}$ directly and avoids the inflated rates and variance that result from dividing by very short substitute appearances. The first-order conditions also ensure that predicted totals match observed totals exactly in the full sample and within each fixed-effect group.
3. **Consistency with continuous xG and unequal dispersion.** xG takes fractional values, and dispersion differs from the Poisson case (shot counts have $\phi > 1$ and match-level xG has $\phi < 1$). PPML gives consistent parameter estimates and baseline predictions when the conditional mean is correctly specified, even with non-integer data, heteroskedasticity, or overdispersion. Inference uses a freely estimated dispersion parameter and cluster-robust standard errors.

The feature vector $\mathbf{x}_{ij}$ has three groups.

- **Starting tactical role from 11footy's pre-match formations.** Center forward (CF) is the reference for 6 role weights (winger WF, wide attacking midfielder WAM, attacking midfielder or second striker AM, wide midfielder WM, central or defensive midfielder CM_DM, and defender DEF). A separate indicator marks starts with two center forwards. Substitute appearances use the player's own starting-role shares from the current or prior seasons. The model avoids inheriting the replaced player's position, using retrospective season position labels, or adding a substitute indicator, which helps avoid outcome leakage and distortions from stoppage-time accounting.
- **Match context.** Home or away status, centered possession shares for both teams, and each side's regular-season shots conceded per match and xG conceded per shot. Both defensive measures are calculated with the match in question strictly left out (LMO), then log-transformed and centered.
- **Role × possession interactions.** The 6 role weights interact with centered team possession so that high-possession teams and low-possession teams can shift the share of shots across positions differently.

**Prediction and aggregation.** We use **leave-one-club-out cross-validation (LOCO-CV) across 160 clubs**. Out-of-fold match predictions are summed to season and 10-season totals, then converted to per-90 rates using FBref minutes. Same-fold season-level PPML fills in the remaining 87 low-minute player-seasons that could not be linked to 11footy, keeping all 9,625 player-seasons in the main panel. Out-of-fold weighted $R^2$ for off-ball xG is about 0.12 by match and 0.68 after aggregation to seasons. The baseline deliberately controls only for role and team context, leaving individual chance creation in the residual $\text{xG} - \text{xxG}$. [Model coefficients and out-of-fold metrics](../output/tables/02a_main10yr_ppml_summary.csv) · [Full player results](../output/tables/02_main10yr_player_decomposition.csv)

---

### 4.3 Shot Quantity, Shot Location Quality, and the Teammate Check

The same model estimates expected shot counts ($\text{xShots}$). These provide a supplementary decomposition of Chance Creation Excess ($\text{xG} - \text{xxG}$) to distinguish taking more shots from getting into better shooting positions.

Define baseline quality per shot as $\bar{q}_0 = \text{xxG} / \text{xShots}$ and the player's actual quality per shot as $\bar{q} = \text{xG} / S$, using $\bar{q}_0$ when $S = 0$. This gives

$$\text{xG} - \text{xxG} = \underbrace{(S - \text{xShots})\bar{q}_0}_{\text{Shot Quantity Excess}} + \underbrace{S(\bar{q} - \bar{q}_0)}_{\text{Shot Location Quality}}$$

A player who racks up shots from poor long-range positions will have $\bar{q} < \bar{q}_0$, so the second term is negative and discounts the extra volume. We also calculate mean excess shots per other attacking teammate on the same team in the same season to check whether an individual's high output comes at the expense of teammates' opportunities to shoot.

---

### 4.4 Ten-Season Results and Attacking Peer Z-Scores

The main scatterplots include players at all positions with $\ge 30\times 90$ minutes across the window. Purple squares mark Messi, Ronaldo, and Lewandowski. Red dots mark the other featured players, and green diamonds mark representative extremes, including Núñez, after excluding players who played primarily in Ligue 1. [Featured player totals](../output/tables/06a_main10yr_stars_career_compare.csv) · [Season-by-season data](../output/tables/06b_main10yr_stars_by_season.csv)

#### Chance Creation and Finishing Efficiency, Off-Ball and On-Ball Creation

![Chance Creation Excess vs. Finishing Efficiency over 10 seasons](../output/figures/en/fig04_main10yr_volume_vs_efficiency.png)

- Ronaldo is the clear leader in Chance Creation Excess ($\text{xG}-\text{xxG}$). His finishing efficiency is ordinary, but he still leads in overall Net Goal Contribution ($\text{G}-\text{xxG}$).
- Among the other players who sustained elite performance, Haaland, Messi, and Bale are in the same tier for extra goals when chance creation and finishing are combined. All three excel in both components.
- Lewandowski looks relatively ordinary here given his remarkable basic numbers.
- Núñez again grades poorly as a finisher. Despite trailing only Ronaldo in Chance Creation Excess, his Net Goal Contribution is below zero.

![Off-Ball Creation vs. On-Ball Creation over 10 seasons](../output/figures/en/fig05_main10yr_offball_vs_onball.png)

- Messi stands out as one of the few prolific on-ball creators. He generates more on-ball xG ($\text{xG}_{\text{on}}$) than a typical player and also posts a solid off-ball surplus.
- Ronaldo is something of a mirror image of Messi. He creates much more $\text{xG}_{\text{off}}$ and maintains a solid on-ball surplus.
- Lewandowski posts respectable surpluses off and on the ball. His chance creation and finishing still fall short of what his raw goals suggest.

#### Shot Quantity, Shot Location Quality, and the Teammate Comparison

![Shot Quantity Excess vs. Shot Location Quality over 10 seasons](../output/figures/en/fig06_main10yr_qty_vs_quality.png)

- Ronaldo raises shot volume mainly by creating a large number of average-quality chances. He may also create more good chances while taking enough long-range or forced shots to bring overall location quality back to average or slightly below zero. Messi and Benzema show a similar pattern, with considerably smaller gains in volume. Neymar and Haaland excel at creating high-quality shots, with less striking contributions in shot quantity. Robben, a winger, has the lowest shot location quality. That fits his preference for cutting inside and shooting from distance and also reflects his relatively small sample within the study window.

![Individual excess shots vs. excess shots for other attacking teammates over 10 seasons](../output/figures/en/fig07_main10yr_usage_concentration.png)

- Ronaldo shows little sign of monopolizing shots at his teammates' expense. Benzema and Bale, his attacking partners for several seasons, also post high excess shot numbers. Real Madrid's BBC (Benzema, Bale, Ronaldo) generated more excess shots overall than Barcelona's MSN (Messi, Suárez, Neymar), reflecting two distinct and highly effective approaches to building a front line. Madrid chose players who raised shot volume most within its system, increasing team firepower through more chances. Ronaldo and Benzema were relatively ordinary in Finishing Efficiency. Barcelona's MSN added fewer shots and relied more on the outstanding Finishing Efficiency of Messi and Suárez and the high-quality positioning of Neymar and Suárez. Neymar's 10-season Finishing Efficiency was actually slightly below zero, so his contribution came mainly from very high-quality chances per shot.
- Haaland stands out for having teammates with negative excess shot counts. His teams' tactics may account for much of this pattern. At Manchester City, the system relies heavily on the center forward to finish, while the wingers focus on retaining possession, crossing, and combining with teammates. Shot opportunities naturally concentrate at center forward, and the available data cannot directly measure this tactical division of labor. Dortmund's quick counters relied heavily on Haaland's sprint speed to finish moves, which would also lower excess shot counts for his attacking teammates.

#### Featured Player Comparisons and Season-by-Season Trajectories

![Three-part decomposition for the eight featured players over 10 seasons](../output/figures/en/fig08_main10yr_stars_decomp_bar.png)

- The decomposition shows Ronaldo well clear of the field. His combined surplus from chance creation and finishing ($\text{G}-\text{xxG}$) is well above 0.3, driven by a large off-ball surplus alongside relatively ordinary execution and on-ball creation. Haaland and Messi are in the next tier, both above 0.25 extra goals per 90. Messi leads the eight players in both On-Ball Creation and Finishing Efficiency, with a smaller off-ball surplus. This fits his position and style as a playmaker who creates threats on the ball in dangerous areas behind the front line and is less often the player arriving to finish the move. Benzema and Lewandowski look relatively ordinary. Lewandowski shows the biggest drop from the impression created by the basic numbers and is the most likely to be overrated by them.

![Season-by-season trajectories for the eight featured players across the 10-season window](../output/figures/en/fig09_main10yr_stars_trajectory.png)

- Consistency sets Messi and Ronaldo apart. Even late in their careers, their impact on scoring remained exceptional and steady. Both exceeded 0.3 extra goals per 90 multiple times, and both show a clear decline with age.
- Messi's finishing was very poor in his two Ligue 1 seasons even as his on-ball creation held up over time.
- Messi is the only player to maintain a substantial on-ball surplus over the long term, and it did not fall significantly with age. Ronaldo's finishing was typically ordinary, but his off-ball surplus was in a class of its own for years before falling to Haaland's level near the end of the window.
- Lewandowski, Benzema, and Kane, three elite center forwards who include Ballon d'Or and European Golden Shoe winners, all have outstanding seasons or stretches that match the impression left by their peaks.
- Lewandowski's Finishing Efficiency and Net Goal Contribution both peaked in 2020/21, with his off-ball and on-ball surpluses also near his personal highs. He and Ronaldo in 2014/15 are the only two of the eight to exceed 0.7 extra goals per 90 in a single season.
- Benzema's 2015/16 season is substantially underrated.
- Neymar's numbers improved markedly in Ligue 1 compared with La Liga.
- Haaland is an outstanding finisher. As a younger player, he may benefit from having all 5 seasons in the sample fall in his prime.

#### Component Rankings and Z-Scores Among Long-Term Attacking Peers

The next three charts rank the eight featured players by Off-Ball Creation, On-Ball Creation, and Finishing Efficiency. The solid line marks zero and the dashed line marks the mean of the main peer group, Attacking Peers (front3_100). Values in parentheses are standard deviations from that peer mean ($z$-scores).

![Off-Ball Creation rankings for eight featured players and the mean of 266 Attacking Peers (front3_100)](../output/figures/en/fig08b_main10yr_stars_offball_bar.png)

![On-Ball Creation rankings for eight featured players and the mean of 266 Attacking Peers (front3_100)](../output/figures/en/fig08c_main10yr_stars_onball_bar.png)

![Finishing Efficiency rankings for eight featured players and the mean of 266 Attacking Peers (front3_100)](../output/figures/en/fig08d_main10yr_stars_finishing_bar.png)

![Messi and Ronaldo z-scores across four measures among 266 Attacking Peers (front3_100)](../output/figures/en/fig08e_main10yr_messi_ronaldo_zscores.png)

![Net Goal Contribution for Messi and Ronaldo in the distribution of 266 long-term attacking regulars](../output/figures/en/fig08f_main10yr_dist_net.png)

![Off-Ball Creation for Messi and Ronaldo in the distribution of 266 long-term attacking regulars](../output/figures/en/fig08g_main10yr_dist_offball.png)

![On-Ball Creation for Messi and Ronaldo in the distribution of 266 long-term attacking regulars](../output/figures/en/fig08h_main10yr_dist_onball.png)

![Finishing Efficiency for Messi and Ronaldo in the distribution of 266 long-term attacking regulars](../output/figures/en/fig08i_main10yr_dist_finishing.png)

The main reference group for player z-scores and ranks, **Attacking Peers (front3_100)**, comprises **266 long-term attacking regulars**. Each played $\ge 100\times 90$ minutes from 2014/15 to 2023/24, and the minutes-weighted sum of their 11footy match-level center-forward, winger, and wide attacking midfield role weights was $\ge 50\%$. With equal player weights, the peer means for Net Goal Contribution, Off-Ball Creation, On-Ball Creation, and Finishing Efficiency are **+0.0317, +0.0249, +0.0062, and +0.0007**, respectively. Among the 266 players, Ronaldo ranks **2nd, 1st, 28th, and 91st** and Messi ranks **5th, 40th, 2nd, and 13th**, in the same order.

The table compares the primary group with alternatives for weighting, playing-time thresholds, and eligible positions. [Full sensitivity results](../output/tables/06e_main10yr_messi_ronaldo_zscores.csv)

| Reference group | Players | Ronaldo z-scores (net / off-ball / on-ball / finishing) | Messi z-scores (net / off-ball / on-ball / finishing) |
| :--- | ---: | :--- | :--- |
| **front3_100, equal player weights (primary)** | **266** | **+4.02 / +4.55 / +1.20 / +0.41** | **+2.61 / +1.04 / +2.93 / +1.88** |
| front3_100, weighted by minutes played | 266 | +3.80 / +4.29 / +1.14 / +0.38 | +2.45 / +0.95 / +2.87 / +1.86 |
| front3_30, attacking players with $\ge 30\times 90$ minutes | 719 | +4.08 / +4.57 / +1.28 / +0.46 | +2.73 / +1.16 / +2.94 / +1.69 |
| all_100, all positions with $\ge 100\times 90$ minutes | 672 | +5.30 / +6.01 / +1.87 / +0.55 | +3.58 / +1.69 / +4.11 / +2.52 |
| all_30, all positions with $\ge 30\times 90$ minutes | 1,942 | +5.42 / +6.17 / +1.94 / +0.55 | +3.72 / +1.80 / +4.16 / +2.18 |

- **Why restrict the group to attackers?** Including many low-shot midfielders shrinks the overall standard deviation (from 0.0860 to 0.0703 for Net Goal Contribution), artificially inflating striker z-scores.
- **Why exclude short samples?** Raising the threshold from 30×90 to 100×90 minutes filters out volatile samples of 1–2 seasons. It particularly reduces noise in Finishing Efficiency, whose standard deviation falls from 0.0593 to 0.0497.
- **Read z-scores alongside empirical ranks.** Net Goal Contribution, Off-Ball Creation, and On-Ball Creation all have right-skewed distributions, so z-scores are best read alongside observed ranks and percentiles.

---

## Chapter 5 | Robustness Checks and Model Diagnostics

This chapter checks how much of the overall variation each component explains, whether the measures hold up across seasons and after transfers, and whether the core models' statistical assumptions are sound.

### 5.1 Variance Contributions, Season-to-Season Repeatability, and Transfer Invariance

Let total net goals above baseline be $Y = X_1 + X_2 + X_3$ for Off-Ball Creation, On-Ball Creation, and Finishing Efficiency, respectively. The covariance identity $\text{Var}(Y) = \sum_{k=1}^3 \text{Cov}(X_k, Y)$ gives the exact variance shares.

$$w_k = \frac{\text{Cov}(X_k, Y)}{\text{Var}(Y)} \quad (k = 1, 2, 3), \qquad \sum_{k=1}^{3} w_k \equiv 1$$

We also pair consecutive seasons for players who logged $\ge 900$ minutes in both. The main panel yields 5,350 pairs, including 1,238 involving a club transfer. This lets us test repeatability across seasons and whether the measures remain stable when team strength or possession changes after a move. [Validation summary](../output/tables/04_validation_summary.csv)

![Exact variance contributions in the main analysis and the possession-level supplement](../output/figures/en/fig10_variance_decomposition.png)

- Off-Ball Creation and Finishing Efficiency explain more of the variation in extra goals, and their shares are close. Evaluating strikers on $G-\text{xG}$ alone therefore misses a substantial part of their contribution.
- On-Ball Creation explains less. Creating a shot on your own is harder, and most chances come from passes.
- **Repeatability and transfer checks.** Across 5,350 consecutive-season pairs, the season-to-season correlation for Chance Creation Excess ($\text{xG} - \text{xxG}$) is $r = 0.510$, with $r = 0.490$ for Off-Ball Creation and $r = 0.254$ for On-Ball Creation. That is about 7 times the correlation for Finishing Efficiency ($r = 0.068$). Chance creation is much more stable than finishing in any one season. Across the 1,238 transfer pairs, raw xG/90 shifts significantly with the change in points per game at the player's new club (slope +0.0608, $p = 9.3\times 10^{-27}$). After subtracting xxG, the slopes for Chance Creation Excess and Off-Ball Creation are statistically close to zero (+0.0014, $p = 0.80$, and +0.0037, $p = 0.45$, respectively). This suggests the baseline effectively removes the advantage conferred by team context.

### 5.2 Model Assumptions and Residual Diagnostics

The diagnostics cover three parts of the analysis. [Table 09a](../output/tables/09a_ppml_oof_diagnostics.csv) · [Table 09b](../output/tables/09b_ppml_xg_source_corr.csv) · [Tables 09e](../output/tables/09e_myxg_subgroup_calibration.csv)–[09i](../output/tables/09i_myxg_cluster_se_and_gvif.csv)

- **Main match-level PPML model.** On 264,002 appearances with leave-one-club-out validation across 160 clubs, we check match- and season-level out-of-fold errors, aggregate calibration ratios, grouped role × possession residuals, dispersion $\phi$, generalized variance inflation factors (GVIF), maximum leverage and Cook's distance, and the consistency of career rankings when the same model uses the My_xG reference instead. [Table 09a](../output/tables/09a_ppml_oof_diagnostics.csv) · [Table 09b](../output/tables/09b_ppml_xg_source_corr.csv)
- **xG logistic regression.** We run the Pregibon link test, compare logit, probit, and complementary log-log links across seasons, inspect Gelman–Hill residuals in 40 equal-frequency bins and Dunn–Smyth randomized quantile residual Q–Q plots, and check year-by-year calibration drift across 10 seasons, subgroup calibration slopes, match- and player-clustered CR1 standard errors, GVIF, leverage, and Cook's distance. [Table 09e](../output/tables/09e_myxg_subgroup_calibration.csv) · [Tables 09g](../output/tables/09g_myxg_full_assumptions.csv)–[09i](../output/tables/09i_myxg_cluster_se_and_gvif.csv)
- **Possession-level supplement and transfer invariance.** We check binomial overdispersion and conditional linearity in the two-part model from Experiment B and use the results alongside the team-context check from 1,238 club transfers. [Table 09f](../output/tables/09f_micro_sb_diagnostics.csv) · [Validation summary](../output/tables/04_validation_summary.csv)

![Four-panel diagnostics for the match-level PPML baseline](../output/figures/diagnostics/diag05_benchmark_classic_4panel.png)

*Match-level off-ball PPML baseline (264,002 appearances). Panels show actual minus fitted xG per 90 vs. fitted xG, standardized deviance residual quantiles vs. normal quantiles, square-root absolute standardized Pearson residuals vs. fitted percentiles, and standardized Pearson residuals vs. leverage with Cook's distance contours.*

![Season-to-season xG stability and subgroup calibration](../output/figures/diagnostics/diag03_myxg_subgroup_calibration.png)

*Left shows observed goals divided by predicted xG by season start year (dashed Understat, solid reference My_xG). Right shows calibration slopes and 95% CIs for the Premier League, La Liga, Serie A, Bundesliga, Ligue 1, foot/other, headers, and inside/outside the box, with 1.0 as the ideal slope.*

![Binned My_xG residuals and the effect of modeling nonlinearity](../output/figures/diagnostics/diag04_myxg_binned_residuals_and_link.png)

*Observed minus predicted goals in 40 equal-frequency bins. Left plots residuals against My_xG probability, with points inside or outside the ±2 SE band. Right compares dashed linear M2 and solid spline M5 by shot distance (≤35 m).*

![Four-panel My_xG diagnostics covering Dunn–Smyth residuals, leverage, and GVIF](../output/figures/diagnostics/diag06_myxg_classic_4panel.png)

*M5 panels show a Dunn–Smyth Q–Q plot (mean and skewness annotated), residuals vs. My_xG, Pearson residuals vs. leverage, and adjusted GVIF (dashed threshold 5.0) for distance and angle splines, header and other-body-part effects, play situation, header × log distance and × angle, and preceding action. The inset gives maximum match and player clustering inflation.*

- **Match-level PPML baseline diagnostics (diag05, 09a, 09b).** In leave-one-club-out validation across 160 clubs, the ratio of total predictions to total observations lies between 0.9991 and 0.9997 for all four baselines. Residuals by role × possession group are close to zero, with a maximum group mean bias of just 0.059 for xxG_off_90. Dispersion is $\phi \in [0.35, 0.42]$ for match-level xG and $\phi \in [1.26, 1.36]$ for shot counts, supporting the use of a quasi-Poisson model with freely estimated dispersion. Maximum adjusted GVIF, $\text{GVIF}^{1/(2\cdot\text{Df})}$, ranges from 1.82 to 2.12 across the models, well below the rule-of-thumb threshold of 5. Maximum leverage is $\le 0.0041$ and maximum Cook's distance is $\le 0.0021$, so highly influential observations do not dominate the regressions. Replacing Understat xG with My_xG in the same model gives a career Net Goal Contribution correlation of $r = 0.9891$ across 1,928 players (rank correlation $\rho = 0.9874$). Correlations for Off-Ball Creation and overall Chance Creation Excess both exceed 0.964, indicating that the main rankings are robust to the xG source.
- **xG logistic regression and subgroup calibration (diag03, diag04, diag06, 09e, 09g–09i).** The linear-geometry baseline M2 fails the Pregibon link test ($\gamma_2 = -0.0353$, $p = 3.6\times 10^{-28}$), with only 42.5% of the binned residuals within $\pm 2\,\text{SE}$. In M5, with splines and interactions, the evidence of link misspecification disappears ($\gamma_2 = 0.0055$, $p = 0.088$), and 85.0% of the bins fall within the band. Dunn–Smyth quantile residuals track the standard normal closely (KS $D = 0.00055$). Across 10 deciles, the expected calibration error is ECE = 0.0018 and MCE = 0.0034. The logit link also beats probit and complementary log-log on LOSO-CV log loss. By season and subgroup, Understat xG discriminates better (AUC 0.8176 vs. 0.7936), but overpredicts by about +4.9% overall (calibration slope 0.936) and drifts slightly downward in the last two seasons. My_xG calibration slopes are close to 1.0 by league, body part, and inside vs. outside the box (0.974–1.012). Relative to naive standard errors, match and player clustering inflates them by at most 1.18× and 1.21×, respectively. Adjusted GVIF is $\le 3.76$ across all feature groups, with the maximum on the centered header interactions. Log loss varies by only about 0.0003 across spline degrees of freedom (5,4), (7,6), and (9,8), indicating a stable specification.
- **Possession-level supplement (09f).** The first-stage binomial logistic regressions in Experiment B show no marked overdispersion (Pearson $\chi^2 / \text{df} = 1.08$ / 1.04). Second-stage conditional xG is heteroskedastic (Breusch–Pagan test $p < 10^{-31}$) and right-skewed. For the single-season 2015/16 validation, it is used only to predict conditional means and aggregate them without bias, so these issues do not change the possession-level comparison.

---

## Chapter 6 | Supplemental Experiments

Two more granular checks use StatsBomb 2015/16 data from four complete leagues (1,517 matches). These experiments isolate the effects of missing defensive spatial information and possession-level tactical context while keeping the 10-season main analysis on a common footing.

### 6.1 Ablation of Defensive Spatial Features

We run 5-fold cross-validation on 35,739 non-penalty shots. We compare a model aligned with the main features against a full model with additional freeze_frame features that capture blockers, defenders within 2 yards, distance to the nearest defender, goalkeeper position, first-time shots, and whether a shot was taken under pressure. [Ablation results](../output/tables/01e_suppA_sb_freezeframe_ablation.csv)

![Experiment A conditional odds ratios for defensive spatial features](../output/figures/fig_supp01a_freezeframe_odds_ratio.png)

*The log-scale x-axis shows odds ratios with 95% CIs for first-time shots, pressure, an extra blocker in the shooting cone, an extra defender within 2 yards, log distance to the nearest defender, and an extra yard off the goalkeeper's line. OR > 1 raises scoring odds and OR < 1 lowers them.*

![Experiment A cumulative player xG with and without defensive freeze-frame features](../output/figures/fig_supp01b_freezeframe_player_xg.png)

*Each dot is a player's cumulative My_xG, without defensive coordinates on the x-axis and with all freeze-frame features on the y-axis. Points above the 45° line gain xG when those features are added.*

- **Marginal effects and predictive gains (fig_supp01a, 01e).** Controlling for shot geometry, body part, and the preceding action, freeze_frame features reduce 5-fold out-of-fold log loss from 0.2618 to 0.2509, improve AUC from 0.7962 to 0.8180, and raise shot-level correlation with the commercial statsbomb_xg measure from 0.816 to 0.915 (likelihood-ratio test $p = 6.3\times 10^{-169}$). Each additional defender in the shooting cone reduces the odds of scoring by about $40\%$ ($\text{OR} = 0.602$, $p = 1.9\times 10^{-60}$). A more distant nearest defender ($\text{OR} = 1.753$) or a goalkeeper farther off the goal line ($\text{OR} = 1.083$ per extra yard) significantly increases the probability of scoring. First-time shots ($\text{OR} = 0.806$) and defenders within 2 yards ($\text{OR} = 0.870$) significantly lower conversion, while the qualitative “under pressure” tag is no longer significant once exact distance is controlled for ($p = 0.14$).
- **Effect on player xG totals and style bias (fig_supp01b).** Player-level cumulative xG without defensive coordinates and with the full freeze frame correlates at $r = 0.9901$. Missing defensive coordinates therefore leave the overall output ranking largely intact, but bias individual styles in predictable directions. Ronaldo, Suárez, and Benzema, who often shoot in open pockets in the box, sit above the 45° line and gain xG with freeze-frame data. Messi and Neymar, who often shoot amid close marking, sit below the line and lose xG. This supports Section 2.2's finding that omitting defensive frames compresses the apparent finishing advantage of players who take difficult shots.

---

### 6.2 Possession-Level xShot and the Teammate Check

We reconstruct **295,560 attacking possessions** and stable-lineup intervals (Stints). We classify shots as off-ball or on-ball using a carry threshold of $\le 5$ yards, with sensitivity checks at 3 and 8 yards. Two-part logistic models control for **role × formation, starting third, attack pattern, live score, home or away, league, and the opposition defense**. We use them to repeat the decomposition at possession level and test whether players crowd out teammates who share the pitch. [Table 03b](../output/tables/03b_threshold_sensitivity.csv) · [Table 03d](../output/tables/03d_sb1516_possession_decomp.csv) · [Table 03e](../output/tables/03e_sb1516_xshot_model_coefs.csv) · [Table 06c](../output/tables/06c_suppB_sb1516_stars_compare.csv)

![Experiment B expected shots per possession by role and formation](../output/figures/fig_supp02a_micro_xshot_by_role.png)

*Predicted shots per 100 attacking possessions, split into off-ball and on-ball xShot, for center forwards, wingers/wide midfielders, attacking midfielders, and central/defensive midfielders in formations with two or more strikers versus one or no out-and-out strikers.*

![Experiment B conditional odds ratios for possession-level tactical context](../output/figures/fig_supp02b_micro_xshot_context_or.png)

*Log-scale odds ratios and 95% CIs for off-ball and on-ball shots by possession context, from top to bottom: attacking-third start, own-third start, counterattack, corner, free kick/throw-in, leading, trailing, home, and an extra xG conceded per match by the opponent.*

![Experiment B possession-level Chance Creation Excess vs. Finishing Efficiency](../output/figures/fig_supp03a_micro_volume_vs_efficiency.png)

*X shows Chance Creation Excess (xG − xxG) and Y shows Finishing Efficiency (G − xG), both per 100 attacking possessions across the four leagues in 2015/16.*

![Experiment B possession-level three-part decomposition for six featured players](../output/figures/fig_supp03b_micro_stars_decomp_bar.png)

*Bars show Off-Ball Creation, On-Ball Creation, and Finishing Efficiency per 100 possessions, with diamonds for Net Goal Contribution. Table columns give goals, shots, teammates' excess shots, and net contribution for Benzema, Suárez, Ronaldo, Messi, Neymar, and Kane.*

![Experiment B excess shots for individuals and the attacking teammates sharing their pitch time](../output/figures/fig_supp04_micro_teammate_tilt.png)

*X shows the player's excess shots and Y shows the other on-pitch attackers' excess shots per 100 possessions in the same lineup stints. The fitted line and shaded confidence band summarize the relationship.*

- **Definition checks and possession-level tactics (03b, 03e, fig_supp02a/b).** The StatsBomb results are highly stable across carry thresholds (3 vs. 5 yards, $r = 0.954$, and 5 vs. 8 yards, $r = 0.927$). Its off-ball share in 2015/16 is significantly positively correlated with the common Understat rule ($r = 0.477$, $p = 2.7\times 10^{-16}$). The difference is largely because Understat does not record short carry distances after a player receives the ball. Possession-level xShot shows that lone center forwards have significantly more expected shots per 100 possessions than center forwards in two-striker systems (off-ball $\text{OR} = 0.851$ for the latter), wingers, or attacking midfielders. Starting in the attacking third (off-ball $\text{OR} = 1.93$) and counterattacking (off-ball $\text{OR} = 2.08$, on-ball $\text{OR} = 5.60$) both substantially raise the probability of a shot in that possession.
- **Comparison with the 10-season decomposition (04_validation_summary.csv, 06c, fig_supp03a/b).** Even after controlling for formation, starting area, and live score in each possession, the exact variance decomposition for 446 players gives **36.7% Off-Ball Creation, 10.0% On-Ball Creation, and 53.3% Finishing Efficiency**, close to the 10-season results (42.3% / 10.0% / 47.7%). Among the featured players in 2015/16, Benzema (+0.76 net and +0.46 off-ball per 100 possessions) and Suárez (+0.74 net, +0.40 efficiency) lead. Ronaldo (+0.57 net, +0.38 off-ball) and Messi (+0.47 net) are also near the top. The possession-level results support the earlier assessment that Benzema's 2015/16 season is substantially underrated.
- **Teammates sharing the pitch (04_validation_summary.csv, fig_supp04).** Within the exact same lineup stints, a player's excess shots per 100 possessions remain significantly positively correlated with those of the other attackers on the pitch ($r = 0.197$, $p = 2.8\times 10^{-5}$, slope +0.432). Benzema, Bale, Ronaldo, and all three MSN players are in the upper-right quadrant. This again weighs against the idea that prolific elite strikers generate their surplus mainly by taking away teammates' opportunities in a zero-sum trade-off.

---

## Chapter 7 | Data Processing, Limitations, and Code Index

### 7.1 Data Cleaning and Reconciliation

1. **Understat home/away field change.** The 2014–2021 seasons store this in h_a, and the 2022–2023 seasons use home_away. We combine the fields and verify 0 missing values.
2. **Misclassifying unassisted Understat rebounds.** The player_assisted field is empty for 82.8% of Rebound shots. We explicitly classify Rebound and Aerial as offball to avoid treating them as self-created on-ball chances.
3. **Nonuniform scaled coordinates and cross-source matching.** Understat places the penalty spot at X = 0.885 and the penalty-area line at X = 0.83. We use these physical landmarks for piecewise mapping to a standard $105\times 68\text{ m}$ pitch. We also map 165 team names, normalize names to ASCII, and validate unique IDs to prevent confusion between players with identical names, such as the two Luis Suárezes.
4. **Incomplete seasons and the common 10-season window.** We exclude partial seasons (Understat 2025, FBref 2026, FotMob 2024/2025) and FBref's 2024/25 team tables, which cover only the first few rounds. The main analysis in Chapters 1–5 uses the same 10 complete seasons, 2014/15–2023/24. We exclude StatsBomb's 2015/16 Bundesliga data, which contains only Leverkusen's 34 matches, and correctly parse FBref age strings such as "35-283".
5. **Three-way regular-season alignment with 11footy.** We pin the 11footy-2026-11-10 release, select the 2014–2023 regular seasons (stage IS NULL) and appearances of 1–90 minutes, and classify RCF as AM in 4-4-1-1 and 3-5-1-1 formations. After checking league, season, home and away teams, and player shot records, we match all 18,083 Understat regular-season games, yielding 264,002 appearances and 9,538 linked player-seasons.

---

### 7.2 Limitations and Potential Model Extensions

- **Data limitations**
  1. **Limited granularity.** Given what Understat and other public sources capture, the main xxG model uses pre-match lineups and match context. Ideally, detailed event features for each attacking possession would predict both shot counts and expected goals and allow finer tactical controls.
  2. **Coverage.** The window covers complete big-five league seasons from 2014/15 onward. It excludes Champions League matches and shot-by-shot coordinates from Messi's and Ronaldo's earlier peak years.
- **Modeling limitations**
  1. **Team tactics and off-ball movement that occupies defenders.** Shots and shot quality conceded by both teams and possession rates provide only a broad picture of team style. They miss more complex roles, such as playing through a single central finisher or the unseen contribution of runs that drag defenders away. Interpreting these differences still requires tactical context from the pitch.

**Three groups of variables would take priority if more data become available.**

1. **Defensive freeze frames or optical-tracking coordinates for every shot across the study window.** Experiment A shows that adding the number of defenders in the shooting cone, nearest-defender distance, and goalkeeper distance from the goal line can lift out-of-fold xG AUC from 0.796 to 0.818 ($p = 6.3\times 10^{-169}$) and correct systematic valuation differences between players who shoot through heavy pressure and those who get clear chances from service.
2. **Shot-level PSxG, incoming-ball height, and ball speed across the study window.** Current PSxG coverage is limited to 2018–2024 and used in aggregate. With shot-level PSxG for all 10 seasons, we could routinely break the third main component, $G - \text{xG}$, into Finishing Execution and Goalkeeper & Luck, reducing random noise in single-season finishing estimates.
3. **Ex ante measures of relative team strength and tactical roles.** Examples include differences in implied win probabilities from pre-match 1X2 odds, the share of final-third attacks using crosses or central penetration, and pressing height. These could capture overall team strength without introducing endogeneity from the evaluated player's current-season performance. The xxG baseline could also explicitly account for tactical structures such as Manchester City's reliance on a center forward to finish or a team's emphasis on quick counters.

---

### 7.3 Data and Script Index

The analysis uses R 4.6.1 and the shared [helpers.R](../R/helpers.R) library. The raw dataset dictionary is in the [Data Manual (Chinese)](DATA_MANUAL.md).

| Script | Role | Methods and tasks | Main tables and figures |
| :--- | :---: | :--- | :--- |
| [00_prepare_cache.R](../R/00_prepare_cache.R) | Data preparation | Physical pitch calibration, h_a and Rebound fixes, basic FBref alignment, and automated 11footy cache extraction | understat_shots_clean.rds, unified_11yr_panel.rds |
| [01_diagnose_xg_and_conversion.R](../R/01_diagnose_xg_and_conversion.R) | Main analysis and Experiment A | 10-season native xG funnel, reference My_xG (10-fold LOSO-CV), PSxG decomposition, and StatsBomb defensive freeze-frame ablation | 01a–01f.csv, fig01, fig02a/b, fig03a/b, fig_supp01a/b |
| [01b_myxg_vs_commercial_compare.R](../R/01b_myxg_vs_commercial_compare.R) | Model comparison | Same-sample 10-season comparison of My_xG with Understat xG, with diagnostics by distance and native probability | 01g–01h.csv, fig03c–03f |
| [02_xshot_and_goal_decomposition.R](../R/02_xshot_and_goal_decomposition.R) | Core analysis | Three-way match alignment, M2b_Pure match-level PPML, leave-one-club-out validation across 160 clubs, season aggregation, and exact three-part decomposition | 02, 02a_main10yr_ppml_summary.csv, match_10yr_panel.rds, unified_10yr_decomp_panel.rds |
| [03_micro_statsbomb_and_wyscout.R](../R/03_micro_statsbomb_and_wyscout.R) | Experiment B | StatsBomb 2015/16 possession-level logistic xShot / xxG and carry-threshold sensitivity at 3/5/8 yards | 03b/d/e.csv, fig_supp02a/b |
| [04_validation_and_reliability.R](../R/04_validation_and_reliability.R) | Robustness checks | 4A exact covariance-based variance shares, 4B overall shot crowd-out audit, and 4C season-to-season repeatability and invariance across 1,238 transfer pairs | 04_validation_summary.csv, fig10 |
| [06_player_case_comparison.R](../R/06_player_case_comparison.R) | Main figures | 10-season scatterplots, bars with circular portraits of the 8 featured players, four Messi–Ronaldo z-scores and 4 distribution plots, and separate Experiment B figures | 06a–06c, 06e.csv, fig04–09 (including fig08b–08i), fig_supp03a/b, fig_supp04 |
| [09_model_diagnostics.R](../R/09_model_diagnostics.R) | Model diagnostics | Match-level PPML, 160-club LOCO-CV diagnostics, career rankings from both xG sources, subgroup calibration, and four-panel diagnostics | 09a/b/e/f.csv, diag03, diag05 |
| [09b_myxg_full_diagnostics.R](../R/09b_myxg_full_diagnostics.R) | Logistic regression diagnostics | Pregibon tests for both xG sources, logit/probit/complementary log-log comparison, binned residuals, Dunn–Smyth Q–Q, CR1, and GVIF | 09g–09i.csv, diag04, diag06 |
| [run_all.R](../run_all.R) | Reproducibility | Runs the 9 analysis and diagnostic scripts above in order | Full set of tables and figures |
| [extract_11footy_matches.py](../scripts/extract_11footy_matches.py) | SQLite extraction | Extracts regular-season fixtures, starting lineups, and player minutes | 11footy_player_matches_10yr.csv, 11footy_fixtures_10yr.csv |
| [fetch_player_avatars.py](../scripts/fetch_player_avatars.py) | Player portraits | Downloads and crops openly licensed Wikimedia Commons portraits of the 8 featured players | assets/avatars/*.png, [ATTRIBUTION.md](../assets/avatars/ATTRIBUTION.md) |
| [build_pdf.py](../scripts/build_pdf.py) | Full-guide PDFs | Compiles both full guide PDFs with Pandoc and XeLaTeX | [Chinese PDF](pdf/striker_evaluation_guide_zh.pdf), [English PDF](pdf/striker_evaluation_guide_en.pdf) |
| [render_reports.R](../course_report/render_reports.R) | Concise reports | Compiles 10-page academic reports with `rmarkdown` and XeLaTeX | [Chinese PDF](../course_report/striker_report_zh.pdf), [English PDF](../course_report/striker_report_en.pdf) |
