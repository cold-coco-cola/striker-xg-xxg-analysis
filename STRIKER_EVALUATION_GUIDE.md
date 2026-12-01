# 如何科学衡量前锋的进球能力

> **使用说明**：本书面指南采用“科普启发 + 本科概率统计教材”的递进脉络，系统串联**指标痛点、模型公式推导与代码架构**，并将全套实证图表与数据表按章节嵌排到位。文中所有**“待补充｜我的实证观察与解读”**方框均刻意留空，供你对照图表与 CSV 明细独立完成数据分析与报告写作。

---

## 第 1 章｜应该看什么数据？

评价一名射手时，最容易拿到的数据是“赛季总进球”和“射门转化率”。但如果直接拿这两个数字给球星排座次，结论往往会和球场直观打架。到底应该先清洗哪些干扰项、从哪类基础数据看起，本章通过同周期公开数据给出答案。

### 1.1 总进球、每 90 分钟与非点球进球

直接对比赛季总进球存在两处最直观的口径失真：

1. **出场时间不等长**：打满全勤与频繁伤缺/替补上阵的前锋无法直接比总数，需先折算为每 90 分钟等效场次 $M_{90} = \text{出场总分钟数} / 90$。
2. **点球权掩盖运动战创造**：点球平均命中率约 $76\%$–$79\%$，且第一主罚手往往取决于队内顺位而非球员当场自己创造出的机会。因此，衡量运动战产出的基本起点是**每 90 分钟非点球进球率**：

$$\text{npG}_{90} = \frac{G_{\text{np}}}{M_{90}} = \frac{G_{\text{总}} - G_{\text{点球}}}{\text{出场总分钟数} / 90}$$

实证分析时还需剔除**直接任意球（DFK）与乌龙球**，并设置最低出场时间门槛（后文主分析取单季至少出场 `900` 分钟），以过滤极小样本带来的比率剧烈抖动。取 **2014/15–2020/21 连续 7 个完整联赛赛季**（`FBref` 五大联赛公开原表），剥离点球后的变化立竿见影：

| 球员（2014/15–2020/21 所属联赛队） | 出场（场次 / $M_{90}$） | 总进球 | 点球（进 / 罚） | 非点球进球 ($G_{\text{np}}$) | 总进球 / 90 | 非点球 / 90 ($\text{npG}_{90}$) |
| :--- | :---: | :---: | :---: | :---: | :---: | :---: |
| **梅西**（巴萨） | 243 场 / $228.3$ | 231 | $28 / 39$ | **203** | $1.01$ | **$0.89$** |
| **C罗**（皇马 / 尤文） | 224 场 / $216.8$ | 215 | $48 / 60$ | **167** | $0.99$ | **$0.77$** |
| **莱万多夫斯基**（拜仁） | 219 场 / $202.8$ | 203 | $30 / 33$ | **173** | $1.00$ | **$0.85$** |
| **苏亚雷斯**（巴萨 / 马竞） | 223 场 / $204.4$ | 167 | $12 / 14$ | **155** | $0.82$ | **$0.76$** |
| **凯恩**（热刺） | 231 场 / $218.1$ | 163 | $24 / 27$ | **139** | $0.75$ | **$0.64$** |
| **内马尔**（巴萨 / 巴黎） | 167 场 / $158.1$ | 115 | $25 / 29$ | **90** | $0.73$ | **$0.57$** |

不过，把点球一刀切掉也有一个小代价：有些前锋靠积极反越位冲击为球队赚到点球（`PKwon`），自己却并非点球手，这笔贡献会在第 3.3 节另行核查。

---

### 1.2 射门转化率

剔除点球后，一个常见的效率指标是**非点球射门转化率**：

$$\text{ConvRate} = \frac{G_{\text{np}}}{S_{\text{np}}}$$

在完全相同的 **2014/15–2020/21 七个完整赛季**（`Understat` 逐射公开数据）中，六位射手的转化率呈现出与直觉相反的排序：

| 球员（2014/15–2020/21，Understat） | 非点球射门 ($S_{\text{np}}$) | 非点球进球 ($G_{\text{np}}$) | 射门转化率 ($\text{ConvRate}$) |
| :--- | :---: | :---: | :---: |
| **苏亚雷斯** | 734 | 156 | **$21.3\%$** |
| **莱万多夫斯基** | 910 | 173 | **$19.0\%$** |
| **梅西** | 1205 | 203 | **$16.8\%$** |
| **凯恩** | 861 | 139 | **$16.1\%$** |
| **内马尔** | 581 | 89 | **$15.3\%$** |
| **C罗** | 1282 | 167 | **$13.0\%$** |

*(注：因极少数界定球归属差异，Understat 与 FBref 在苏亚雷斯、内马尔 7 季累计非点球进球各差 1 球；后文全部建模均严格闭环于单一口径。)*

问题出在分母 $S_{\text{np}}$ 把“小禁区推射空门”和“禁区外强行起脚远射”一律计为 `1`。越擅长把三成半机会抢成射门、或承担大量禁区外打门的球员，射门分母越大，转化率反而被不断摊薄。要公平评价每次射门，不能再把每脚射门等权计数，而必须估计“这脚射门本身有多大概率能进”——这就是 **预期进球 `xG`（Expected Goals）**。

---

## 第 2 章｜通过逻辑回归自建 `xG` 模型

商业数据网站虽然直接提供现成的 `xG`，但其底层特征与模型更新往往不透明，跨平台或跨时期容易出现口径漂移。为了把整条分析链完全置于公开、可解释的统计方法之下，我们不使用商业现成 `xG`，而是基于 **`Understat` 2014/15–2024/25 连续 11 个完整五大联赛赛季（剔除点球、直接任意球与乌龙球后共 $N = 470{,}044$ 脚射门）**，利用逻辑回归从零构建透明的自建模型 **`My_xG`**。

### 2.1 模型原理与极大似然估计

将第 $i$ 脚射门是否进球记为伯努利随机变量 $Y_i \in \{0, 1\}$，预期进球本质上是对条件概率 $\text{My\_xG}_i = \mathbb{P}(Y_i = 1 \mid \mathbf{x}_i)$ 的估计。为了使预测概率严格落在 $(0, 1)$ 内，采用 Logit 联结函数：

$$\ln\!\left(\frac{\text{My\_xG}_i}{1 - \text{My\_xG}_i}\right) = \beta_0 + \mathbf{x}_i^\top \boldsymbol{\beta} \quad \Longleftrightarrow \quad \text{My\_xG}_i = \sigma(\beta_0 + \mathbf{x}_i^\top \boldsymbol{\beta}) = \frac{1}{1 + e^{-(\beta_0 + \mathbf{x}_i^\top \boldsymbol{\beta})}}$$

模型参数 $\boldsymbol{\theta} = (\beta_0, \boldsymbol{\beta})$ 通过**极大似然估计（MLE）**最大化全局对数似然函数求得：

$$\hat{\boldsymbol{\theta}} = \arg\max_{\beta_0, \boldsymbol{\beta}} \sum_{i=1}^{N} \Big[\, y_i \ln \sigma(\beta_0 + \mathbf{x}_i^\top \boldsymbol{\beta}) + (1 - y_i)\ln\big(1 - \sigma(\beta_0 + \mathbf{x}_i^\top \boldsymbol{\beta})\big) \,\Big]$$

---

### 2.2 自建模型 `My_xG` 的具体形式

对应脚本 [01_diagnose_xg_and_conversion.R](file:///D:/Data%20Analysis%20Project/R/01_diagnose_xg_and_conversion.R) 与工具函数 [helpers.R](file:///D:/Data%20Analysis%20Project/R/helpers.R)，主模型 `M5` 的对数几率表达式直接写为：

$$\ln\!\left(\frac{\text{My\_xG}_i}{1 - \text{My\_xG}_i}\right) = \beta_0 + s_5(d_i) + s_4(\theta_i) + \beta_{\text{head}}\mathbb{I}_{\text{head},i} + \beta_{\text{oth}}\mathbb{I}_{\text{oth},i} + \boldsymbol{\beta}_{\text{sit}}^\top \mathbf{I}_{\text{sit},i} + \gamma_1\,\mathbb{I}_{\text{head},i}\ln(1+d_i) + \gamma_2\,\ln(1+d_i)\theta_i + \gamma_3\,\mathbb{I}_{\text{head},i}\theta_i + \boldsymbol{\beta}_{\text{act}}^\top \mathbf{I}_{\text{act},i}$$

式子中各成分的含义与设置原因清晰明确：
- **距离样条 $s_5(d_i)$ 与张角样条 $s_4(\theta_i)$**：由标准化坐标算得距球门中心距离 $d_i$（截尾至 $[0.5, 45]\text{ m}$）与两门柱张角 $\theta_i$（弧度，$[0.02, 2.80]$）。真实球场上 $4\text{ m}$ 退到 $9\text{ m}$ 进球率断崖式暴跌，而 $22\text{ m}$ 退到 $27\text{ m}$ 变化平缓，直接用直线项无法拟合；采用自然三次样条基函数（`splines::ns()`，距离 $df=5$、张角 $df=4$），既保留线性模型的透明度，又能画光滑的非线性衰减曲线。
- **射门部位 $\mathbb{I}_{\text{head},i}, \mathbb{I}_{\text{oth},i}$ 与情境 $\mathbf{I}_{\text{sit},i}$**：区分头球、其他部位（相对脚射）以及运动战、角球、定位球配合三类公共情境。
- **物理交互项 $\gamma_1\mathbb{I}_{\text{head},i}\ln(1+d_i)$ 等**：参考博主「写代码小猴子Tong」的 18 系数逻辑回归设计（距离 5 自由度样条 + 角度 4 自由度样条 + 头球 + 头球 $\times$ 对数距离 + 进攻方式 + 截距），脚射在 $16\text{ m}$ 依然很有威胁，而头球超过 $12\text{ m}$ 后进球率急剧归零；加上“头球 $\times$ 对数距离”等交互项，才能允许不同身体部位和张角随距离以不同速率衰减。
- **前置动作 $\mathbf{I}_{\text{act},i}$**：利用 `Understat` 记录的 10 类归并前置动作（`Pass`、`Cross`、`Throughball`、`Chipped`、`Rebound` 补射、`TakeOn` 过人、`BallRecovery` 抢断、`Aerial` 争顶、`LayOff_HeadPass` 做球、`Other_None`），捕捉同样射门位置下不同来球方式（例如直塞单刀 vs 停球远射）的难度差异。

工程上，我们将 `M1`（仅线性几何）$\to$ `M2`（加部位情境）$\to$ `M3`（改用样条）$\to$ `M4a`（加头球 $\times$ 对数距离）$\to$ `M4b`（扩展交互项）$\to$ `M5`（加入前置动作）按 **11 折留一赛季交叉验证（LOSO-CV）** 逐级评估（预测第 $s$ 季时仅用其余 10 个赛季训练），避免任何样本内泄露。阶梯选型指标见 [01c_myxg_model_selection.csv](file:///D:/Data%20Analysis%20Project/output/tables/01c_myxg_model_selection.csv)，`M5` 全参数估计见 [01d_myxg_coefficients_main.csv](file:///D:/Data%20Analysis%20Project/output/tables/01d_myxg_coefficients_main.csv)：

![自建 My_xG 物理响应曲线与 11 季样本外校准图](output/figures/fig03_myxg_model_and_curves.png)

> **[待补充｜我的实证观察与解读]**（参考 [01c_myxg_model_selection.csv](file:///D:/Data%20Analysis%20Project/output/tables/01c_myxg_model_selection.csv) 与 `fig03`）
> - 对比 `M1` 到 `M5` 的样本外 Log-Loss、BIC 与似然比检验，总结“样条平滑”“物理交互项”“前置动作”三步各自带来了多少提升？
> - 观察 `fig03` 左图的距离衰减曲线与右图 20 等频分箱校准图，评估 `My_xG` 是否达到无偏校准。

---

### 2.3 `My_xG` 和商业 `xG` 对比

为检验自建模型与商业黑箱模型之间的真实差异，脚本 [01b_myxg_vs_commercial_compare.R](file:///D:/Data%20Analysis%20Project/R/01b_myxg_vs_commercial_compare.R) 在完全相同的 $470{,}044$ 脚射门上对比了**自建 `My_xG`（`M5` 11 折样本外）**与**商业原生 `Understat xG`**，脚本 [07_compare_previous_commercial_plots.R](file:///D:/Data%20Analysis%20Project/R/07_compare_previous_commercial_plots.R) 进一步按射门距离和商业 `xG` 档位分桶拆解偏差原因：

![自建 My_xG 与商业 Understat xG 球员累计及 9 核心球星对比](output/figures/fig03b_myxg_vs_commercial_xg.png)

![My_xG 与商业 Understat xG 差异机理分桶诊断](output/figures/compare_previous_commercial/prev_fig10_myxg_vs_comm_mechanism.png)

- 配套明细：[01g_myxg_vs_commercial_metrics.csv](file:///D:/Data%20Analysis%20Project/output/tables/01g_myxg_vs_commercial_metrics.csv)（逐脚指标）｜ [01h_myxg_vs_commercial_players.csv](file:///D:/Data%20Analysis%20Project/output/tables/01h_myxg_vs_commercial_players.csv)（球员 11 季对照）

> **[待补充｜我的实证观察与解读]**（参考 `fig03b`、`prev_fig10` 与 `01g` / `01h`）
> - 总结两套模型在逐脚层面和球员累计层面的相关度与误差水平。
> - 结合 `prev_fig10` 的距离分桶与概率分桶（提示：**缺失门将站位与防守人密度时，模型对“单刀/无人盯防良机”会向同位置均值回缩**），解释为什么在 `fig03b` 右图中多数顶级球星的 `My_xG` 看起来低于商业 `Understat xG`。

---

## 第 3 章｜`xG` 的缺陷

即便我们建出了完全透明且校准无偏的 `My_xG`，如果只把累计“实际进球减去预期进球”（$G_{\text{np}} - \text{My\_xG}$）当作衡量射手的终极标准，依然存在五个关键统计学盲区。

### 3.1 二项抽样波动

把每脚射门视作独立伯努利试验 $Y_i \sim \text{Bernoulli}(\text{My\_xG}_i)$，累计进球的期望和理论抽样方差分别为 $\mathbb{E}[G_{\text{np}}] = \sum \text{My\_xG}_i$、$\text{Var}(G_{\text{np}}) = \sum \text{My\_xG}_i(1 - \text{My\_xG}_i)$，标准化残差为：

$$Z = \frac{G_{\text{np}} - \sum_{i=1}^{S} \text{My\_xG}_i}{\sqrt{\sum_{i=1}^{S} \text{My\_xG}_i (1 - \text{My\_xG}_i)}}$$

只要射门总数有限，即使射手毫无超常终结能力，纯靠二项随机抽样也会产生明显的上下波动。图 `fig01` 在 11 季 `My_xG` 数据上绘制了理论 95% 置信漏斗带：

![11 季自建 My_xG 非点球超额终结伯努利波动漏斗图](output/figures/fig01_conversion_funnel_myxg.png)

- 配套审计表：[01a_bernoulli_z_audit.csv](file:///D:/Data%20Analysis%20Project/output/tables/01a_bernoulli_z_audit.csv)

> **[待补充｜我的实证观察与解读]**（参考 `fig01` 与 `01a_bernoulli_z_audit.csv`）
> - 观察单赛季与 11 季累计样本中 $|Z| > 1.96$ 的比例，识别哪些球星明显跳出了 95% 随机波动通道，哪些仍位于灰色置信带内部。

---

### 3.2 脚法与门将扑救混同

`xG` 只看起脚前的环境，而**射正后预期进球 `PSxG`（Post-Shot xG）** 在球离脚并结合球速与门框落点后重估扑救难度。令未射正或被封堵射门记 $\text{PSxG}_0 = 0$，可将终结差值拆成两段（在配备 `PSxG` 的 `FBref 2018–2025` 与 `FotMob` 欧战样本上检验）：

$$G - \text{xG} \;=\; \underbrace{(\text{PSxG}_0 - \text{xG})}_{\text{前锋射门脚法与角度增值}} \;+\; \underbrace{(G - \text{PSxG}_0)}_{\text{对手门将扑救与运气}}$$

![PSxG 前锋脚法增值 vs 门将扑救与运气拆解双拼图](output/figures/fig02_psxg_decomposition.png)

- 配套方差表：[01b_psxg_decomposition.csv](file:///D:/Data%20Analysis%20Project/output/tables/01b_psxg_decomposition.csv)

> **[待补充｜我的实证观察与解读]**（参考 `fig02` 与 `01b_psxg_decomposition.csv`）
> - 结合 `01b` 的方差占比，判断 $G - \text{xG}$ 的离散度中“前锋脚法”与“门将/运气”各占多少，并举例对比图上代表性球星。

---

### 3.3 连击高估与造点遗漏

还有两处记账细节（汇总于 [01f_xg_blindspots.csv](file:///D:/Data%20Analysis%20Project/output/tables/01f_xg_blindspots.csv)）：
- **同回合连击高估**：同一进攻回合内连续补射 $m$ 脚最多只能进 1 球，直接累加可能使单回合总预期超过 $1$，需按概率并集 $1 - \prod_{j=1}^m (1 - \text{xG}_j)$ 核查。
- **造点遗漏**：无球反越位造出点球（`PKwon`）却由队友主罚时，本人非点球期望记零，敏感性分析时可附列加回 $0.76 \times \text{PKwon}$。

---

### 3.4 **忽略射门机会的创造**

**前三条缺陷都还停留在“已经起脚之后”，但 `xG` 更致命的盲区在起脚之前：`xG` 是把“射门已经发生”当作既定前提的条件概率。** 一名射手靠精妙无球跑动抢出原本不存在的射门、或靠持球突破硬撕出射门空间时，这脚多出来的机会会让进球期望同时加进分母和分子——在 $G_{\text{np}} - \text{My\_xG}$ 里，这部分创造射门产量的功劳被彻底抵消为零。要同时衡量“多造机会（产量）”和“打进机会（效率）”，必须往下一步走，引入 **`xxG`**。

---

## 第 4 章｜`xxG`

要打破 `xG` “只看射门之后”的局限，必须为每位球员在同等球队环境和场上位置下建立一条“同条件联盟平均基准线”——即**预期射门次数 `xShots`** 与 **预期基准进球 `xxG`**，以此把高出平均线的真实净贡献干净地拆成产量与效率两部分。

### 4.1 代数分解与远射惩罚

设同条件基准的单脚平均射门质量为 $\bar{q}_0 = \text{xxG} / \text{xShots}$，球员实际单脚平均质量为 $\bar{q} = \text{My\_xG} / S$（$S=0$ 时取 $\bar{q}=\bar{q}_0$）。在产量超额 $\text{My\_xG} - \text{xxG} = S\bar{q} - \text{xShots}\,\bar{q}_0$ 中同时加上并减去交叉项 $S\bar{q}_0$，即可得到零误差的精确分解恒等式：

$$G_{\text{np}} - \text{xxG} \;=\; \underbrace{\underbrace{(S - \text{xShots}) \cdot \bar{q}_0}_{\text{数量超额（多造出射门次数）}} \;+\; \underbrace{S \cdot (\bar{q} - \bar{q}_0)}_{\text{位置质量超额（射门选位溢价）}}}_{\text{机会产量贡献：}\text{My\_xG} - \text{xxG}} \;+\; \underbrace{(G_{\text{np}} - \text{My\_xG})}_{\text{射门把握贡献（效率端）}}$$

这个拆法同时解决了“量纲统一”和“浪射刷分”两个痛点：所有项都统一折算成“净超额进球数”；一旦某球员用低质量远射硬刷射门次数 $S - \text{xShots}$，其 $\bar{q} \ll \bar{q}_0$ 会立刻使位置质量项 $S(\bar{q} - \bar{q}_0)$ 变成负向扣分。

---

### 4.2 无球与有球三分解

进一步把 `Understat 2014–2024` 全部 11 季非点球非直接任意球射门按前置动作拆分为两类（并在第 7.2 节与 `StatsBomb 15/16` 精确 `Carry <= 5 码` 口径交叉校准）：
- **无球跑动/抢点 `offball`**：门前补射 `Rebound`、空中争顶 `Aerial`，或由队友传球/传中/直塞/挑传/做球直接喂出的射门；
- **有球持球自创 `onball`**：过人摆脱后起脚 `TakeOn`、抢断反击自创 `BallRecovery` 及无队友传球配合的自行起脚。

对无球与有球分别估计基线 $(\text{xShots}_m, \text{xxG}_m)$（$m \in \{\text{off}, \text{on}\}$），得到核心三分解总方程：

$$G_{\text{np}} - \text{xxG}_{\text{总}} \;=\; \underbrace{(\text{My\_xG}_{\text{off}} - \text{xxG}_{\text{off}})}_{\text{I. 无球创造能力贡献}} \;+\; \underbrace{(\text{My\_xG}_{\text{on}} - \text{xxG}_{\text{on}})}_{\text{II. 有球自创能力贡献}} \;+\; \underbrace{(G_{\text{np}} - \text{My\_xG}_{\text{总}})}_{\text{III. 射门效率贡献}}$$

---

### 4.3 基准模型估计与队友对照

对应脚本 [00_prepare_cache.R](file:///D:/Data%20Analysis%20Project/R/00_prepare_cache.R) 与 [02_xshot_and_goal_decomposition.R](file:///D:/Data%20Analysis%20Project/R/02_xshot_and_goal_decomposition.R)，在将 11 季 `Understat` 自建 `My_xG` 与同期 `FBref` 基础面板（仅用出场分钟、位置、年龄、造点与球队控球率，**零商业 `xG`**）匹配得到 `10,543` 条合格球员-赛季样本后，通过**加权最小二乘（WLS，权重为 $M_{90,i}$）+ 留一俱乐部交叉验证**拟合每 90 分钟基准 $Y_{90,i} \in \{S_{\text{off},90}, S_{\text{on},90}, \text{My\_xG}_{\text{off},90}, \text{My\_xG}_{\text{on},90}\}$：

$$Y_{90,i} = \alpha_0 + \boldsymbol{\alpha}_{\text{pos}}^\top \mathbf{I}_{\text{pos},i} + \boldsymbol{\alpha}_{\text{comp}}^\top \mathbf{I}_{\text{comp},i} + \boldsymbol{\alpha}_{\text{yr}}^\top \mathbf{I}_{\text{yr},i} + \alpha_1\,\text{team\_Poss}_i + \alpha_2\,\text{team\_Poss}_i^2 + \alpha_3\,\text{team\_FW\_Share}_i + \alpha_4\,\text{opp\_My\_npxGA}_{90,i} + \varepsilon_i$$

式子全部控制位于射门上游或外生层面的因素：**球员位置、联赛、赛季、球队控球率（含二次项）、队内正印前锋出场占比**（区分单/双前锋体系分流）以及**基于 `My_xG` 算出的同联赛留出本队对手场均失球预期**，刻意回避“禁区喂球传中”（防止减掉前锋自己跑出来的接应传球）和“队友射门数”（防止零和开火权内生性）。同时在回归外部计算同队同季其余进攻手人均超额射门 `teammates_att_S_excess_90`，检验是**协同做大蛋糕**还是**资源单极倾斜**（回归系数见 [02a_main11yr_wls_summary.csv](file:///D:/Data%20Analysis%20Project/output/tables/02a_main11yr_wls_summary.csv)，全员结果见 [02_main11yr_player_decomposition.csv](file:///D:/Data%20Analysis%20Project/output/tables/02_main11yr_player_decomposition.csv)）。

---

### 4.4 11 季实证图表

全套对比由 [06_player_case_comparison.R](file:///D:/Data%20Analysis%20Project/R/06_player_case_comparison.R) 输出（全周期汇总表见 [06a_main11yr_stars_career_compare.csv](file:///D:/Data%20Analysis%20Project/output/tables/06a_main11yr_stars_career_compare.csv)，逐季明细见 [06b_main11yr_stars_by_season.csv](file:///D:/Data%20Analysis%20Project/output/tables/06b_main11yr_stars_by_season.csv)）。所有散点图统一标出 13 位关注球星（红点）及自动识别的 X/Y 正向极值点（绿菱形）。

#### 产量与效率、无球与有球

![11季统一总览：产量超额 vs 效率超额](output/figures/fig04_main11yr_volume_vs_efficiency.png)

![11季机会来源：无球创造 vs 有球自创](output/figures/fig05_main11yr_offball_vs_onball.png)

> **[待补充｜我的实证观察与解读]**（参考 `fig04`、`fig05` 与 `06a` 表）
> - 结合 `fig04`，说明引入“产量超额”后如何区分高产驱动型、产量效率兼备型与高产低效型射手。
> - 结合 `fig05`，对比 13 位球星与极值点在“无球创造”与“有球自创”双轴上的风格分化。

#### 数量与位置质量、队友对照

![11季数量超额 vs 位置质量超额](output/figures/fig06_main11yr_qty_vs_quality.png)

![11季防资源倾斜检验：个人 vs 其余锋线队友超额射门](output/figures/fig07_main11yr_usage_concentration.png)

> **[待补充｜我的实证观察与解读]**（参考 `fig06` 与 `fig07`）
> - 从 `fig06` 找出靠数量支撑但选位质量偏低的代表，与靠高质选位溢价的代表。
> - 从 `fig07` 的全样本斜率/相关系数与球星象限，分析个人高产是否伴随挤占队友开火机会。

#### 核心球星对比与年度轨迹

![9位核心球星11季全周期三分解对照](output/figures/fig08_main11yr_stars_decomp_bar.png)

![9位核心球星11季逐年演化轨迹](output/figures/fig09_main11yr_stars_trajectory.png)

> **[待补充｜我的实证观察与解读]**（参考 `fig08`、`fig09` 与 `06b_main11yr_stars_by_season.csv`）
> - 结合 `fig08` 条形色块与右侧实值，归纳 9 位核心球星不同的能力构成模式。
> - 借助 `fig09` 跨 11 季时间线，分析梅西、C罗等老牌球星从巅峰到 33 岁后的分解项演变，并与哈兰德、姆巴佩等新生代对照。

#### 与商业 `xG` 旧口径对照

为对比“11 季统一自建 `My_xG`”与“旧版 `FBref 2018–2025` 8 季商业 `Opta xG`”之间的差异，脚本 [07_compare_previous_commercial_plots.R](file:///D:/Data%20Analysis%20Project/R/07_compare_previous_commercial_plots.R) 保留了旧版图集并生成并列对照图：

![旧版8季商业xG vs 新版11季自建My_xG 9大球星直接对照](output/figures/compare_previous_commercial/prev_fig09_side_by_side_old_vs_new_9stars.png)

- 其余旧版对照图：[prev_fig04](file:///D:/Data%20Analysis%20Project/output/figures/compare_previous_commercial/prev_fig04_fbref8yr_volume_vs_efficiency.png) ｜ [prev_fig05](file:///D:/Data%20Analysis%20Project/output/figures/compare_previous_commercial/prev_fig05_fbref8yr_offball_vs_onball.png) ｜ [prev_fig06](file:///D:/Data%20Analysis%20Project/output/figures/compare_previous_commercial/prev_fig06_fbref8yr_qty_vs_quality.png) ｜ [prev_fig07](file:///D:/Data%20Analysis%20Project/output/figures/compare_previous_commercial/prev_fig07_fbref8yr_usage_concentration.png) ｜ [prev_fig08](file:///D:/Data%20Analysis%20Project/output/figures/compare_previous_commercial/prev_fig08_fbref8yr_9stars_decomp_bar.png)

> **[待补充｜我的实证观察与解读]**（参考 `prev_fig09`）
> - 对比左右两栏，说明将时间窗口前移囊括 2014/15–2017/18 并换用自建 `My_xG` 后，对哪些球星的排序与三分解结构带来了显著修正。

---

## 第 5 章｜禁区内与禁区外对比

仅看全场地累计指标容易掩盖射手的活动热区：禁区抢点型中锋与禁区外高频远射型前锋的转化率、机会质量与终结超额往往截然不同。在 [08_inside_vs_outside_box_analysis.R](file:///D:/Data%20Analysis%20Project/R/08_inside_vs_outside_box_analysis.R) 中，按国际足联标准球场尺寸切分**禁区内**（大禁区 $x_m \ge 88.5\text{ m},\; |y_m - 34| \le 20.16\text{ m}$）与**禁区外**（并在附表中细拆小禁区 6 码区 / 大禁区其余 / 禁区外三区），对比区域分化以及两种 `xG` 在不同空间的差异：

![禁区内 vs 禁区外射门频率与超额终结散点双拼](output/figures/fig11_box_split_scatter_pair.png)

![9核心球星禁区内 vs 禁区外射门比例与终结超额对比](output/figures/fig12_box_split_9stars_compare.png)

![分区域校对：禁区内 vs 禁区外实际进球、商业xG与自建My_xG](output/figures/fig13_box_split_myxg_vs_comm_by_zone.png)

- 配套区域表：[08a_box_split_all_players.csv](file:///D:/Data%20Analysis%20Project/output/tables/08a_box_split_all_players.csv)（全样本）｜ [08b_box_split_stars_13.csv](file:///D:/Data%20Analysis%20Project/output/tables/08b_box_split_stars_13.csv)（13 球星）｜ [08c_three_zone_stars_9.csv](file:///D:/Data%20Analysis%20Project/output/tables/08c_three_zone_stars_9.csv)（9 核心球星三分区）

> **[待补充｜我的实证观察与解读]**（参考 `fig11`、`fig12`、`fig13` 与 `08a`–`08c`）
> - 结合 `fig11` 与 `fig12`，归纳 9 位核心球星在“禁区内占比”“禁区内外转化率”及“禁区内外超额终结”上的典型分化。
> - 结合 `fig13` 左右两栏，验证自建 `My_xG` 与商业 `xG` 的估值差距主要产生在禁区内还是禁区外，与第 2.3 节机理分析是否一致？

---

## 第 6 章｜结构检验与观测边界

完成三分解之后，还需从全局视角回答两个收束问题：三部分中究竟是谁主导了前锋之间的总进球差距？纯基于射门和触球的事件数据，其物理观测边界又停在哪里？

### 6.1 方差贡献分解

设净超额进球贡献总和为 $Y = X_1 + X_2 + X_3$（分别对应无球创造、有球自创与射门效率）。借助协方差展开恒等式 $\text{Var}(Y) = \sum_{k=1}^3 \text{Cov}(X_k, Y)$，在主分析 11 季与微观补充样本上同步计算三项各自的精确方差解释比例（详情见 [04_validation_and_reliability.R](file:///D:/Data%20Analysis%20Project/R/04_validation_and_reliability.R) 与 [04_validation_summary.csv](file:///D:/Data%20Analysis%20Project/output/tables/04_validation_summary.csv)）：

$$w_k = \frac{\text{Cov}(X_k, Y)}{\text{Var}(Y)} \quad (k = 1, 2, 3), \qquad \sum_{k=1}^{3} w_k \equiv 1$$

### 6.2 光学追踪边界检验

传统事件流无法捕捉“通过无球跑动扯开防线但最终没接到球”的隐性贡献。在 [05_skillcorner_boundary_check.R](file:///D:/Data%20Analysis%20Project/R/05_skillcorner_boundary_check.R) 中，利用 20 场配备 10Hz 光学追踪标签的 `SkillCorner` 数据（9,898 条 `off_ball_run`），将全部无球跑动划入 4 个互斥结局桶（形成射门、接到未射、传出未接、未获传球，见 [05_skillcorner_offball_boundary.csv](file:///D:/Data%20Analysis%20Project/output/tables/05_skillcorner_offball_boundary.csv)）：

![主分析与微观补充方差贡献对照 vs SkillCorner 光学追踪无球跑动边界](output/figures/fig10_variance_and_skillcorner_pair.png)

> **[待补充｜我的实证观察与解读]**（参考 `fig10`、`04_validation_summary.csv` 与 `05_skillcorner_offball_boundary.csv`）
> - 从 `fig10` 左图比较无球创造、有球自创与射门效率各自解释了多少总方差，评估主分析与微观补充模型在驱动结构上是否一致。
> - 从 `fig10` 右图定量指出纯事件数据漏掉了多大比例的无球跑动，哪类跑动子型最容易在纯射门统计中“隐身”。

---

## 第 7 章｜补充实验

为保持主分析 11 季长周期口径的纯粹统一，下面两项基于 `StatsBomb 2015/16` 四大完整联赛（1,517 场）的精细验证统一置于补充实验，用于检验主框架在“防守空间信息”与“单回合战术背景”下的稳健性。

### 7.1 防守空间坐标消融

在 `StatsBomb 15/16` 的 $35{,}739$ 脚非点球射门上执行 5 折匹配交叉验证，对比只用主模型同类特征的无防守坐标版 `SB_MainLike_NoDefCoords` 与额外加入 `freeze_frame` 空间变量（扇面封堵人数、2 码紧逼人数、最近防守人距离、门将位置、`first_time`、`under_pressure`）的满配版 `SB_Full_WithFreezeFrame`（数据见 [01e_suppA_sb_freezeframe_ablation.csv](file:///D:/Data%20Analysis%20Project/output/tables/01e_suppA_sb_freezeframe_ablation.csv)）：

![补充实验A：StatsBomb 15/16 缺失防守坐标定量消融](output/figures/fig_supp01_freezeframe_ablation.png)

> **[待补充｜我的实证观察与解读]**（参考 `fig_supp01` 与 `01e_suppA_sb_freezeframe_ablation.csv`）
> - 结合左图优势比与似然比检验，说明门将与防守封堵密度有多强；结合右图，说明缺失防守坐标对球员累计 `xG` 整体相关度影响有多大。

---

### 7.2 微观回合级 `xShot` 与抢点画像

在 `StatsBomb 15/16` 重建的 **295,560 个进攻回合与稳定阵容区间（`Stint`）** 上（脚本 [03_micro_statsbomb_and_wyscout.R](file:///D:/Data%20Analysis%20Project/R/03_micro_statsbomb_and_wyscout.R)），依据 `Carry <= 5` 码（同步对比 $3/8$ 码敏感性并与 `Understat` 规则交叉校准，见 [03b_threshold_sensitivity.csv](file:///D:/Data%20Analysis%20Project/output/tables/03b_threshold_sensitivity.csv)）精细界定无球/有球，再用两部逻辑回归 + 全期望公式控制**角色 $\times$ 阵型、回合起始三区、进攻形态、实时比分、主客场、联赛与对手防线**（[03e](file:///D:/Data%20Analysis%20Project/output/tables/03e_sb1516_xshot_model_coefs.csv)、[03d](file:///D:/Data%20Analysis%20Project/output/tables/03d_sb1516_possession_decomp.csv)、[06c](file:///D:/Data%20Analysis%20Project/output/tables/06c_suppB_sb1516_stars_compare.csv)），并补充无球抢点难度画像（[03a](file:///D:/Data%20Analysis%20Project/output/tables/03a_sb1516_micro_profile.csv)、[06d](file:///D:/Data%20Analysis%20Project/output/tables/06d_suppB_sb1516_poaching_profile.csv)）：

![补充实验B：微观回合级 xShot 机制解析](output/figures/fig_supp02_micro_xshot_mechanism.png)

![补充实验B：微观产量vs效率散点与 6 核心球星三分解对照](output/figures/fig_supp03_micro_scatter_and_stars.png)

![补充实验B：同场在场队友资源倾斜检验与无球抢点硬度画像](output/figures/fig_supp04_micro_teammate_and_poaching.png)

> **[待补充｜我的实证观察与解读]**（参考 `fig_supp02`–`fig_supp04` 与 `03a`–`06d`）
> - 结合 `fig_supp02`、`fig_supp03` 与 `fig_supp04`，确认在严格控住单回合环境与同场精准队友后，核心分解结论与防资源倾斜方向是否依然稳健，并简评 15/16 代表球星的无球抢点难度分化。

---

## 第 8 章｜数据处理日志、方法局限与代码索引

本章汇总真实数据清洗过程中遇到的工程难点与修复办法、留待本人作答的方法局限性反思提纲，以及本地全套数据与 R 脚本速查表。

### 8.1 数据清洗与排坑记录

1. **年份跨表字段名切换（`Understat`）**：2014–2021 赛季主客队标记存于 `h_a`，而 2022–2024 赛季变为 `home_away`；代码中合并提取并断言 0 缺失，确保 11 季归属连续完整。
2. **补射未标助攻者导致误判（`Understat`）**：核查显示 `82.8%` 的 `Rebound` 补射未填写 `player_assisted`，若要求必须有助攻才算无球，会将大量门前补射误划为持球自创；已显式将 `Rebound` 与 `Aerial` 纳入 `offball`。
3. **非等距比例坐标与跨库身份对齐**：`Understat` 的 `[0,1]` 坐标点球点位于 `X = 0.885`、大禁区线位于 `X = 0.83`，因此采用球场物理锚点分段线性映射到标准 $105\times 68\text{ m}$；同时通过 165 队名映射、避开 Windows 本地编码陷阱的 `stringi` ASCII 清洗与唯一 ID 校验（规避同名球员如两个 `Luis Suárez` 混淆），实现 `99.69%` 11 季射门对齐率。
4. **半成品赛季与单队样本隔离**：自动剔除不完整开头赛季（`Understat 2025`、`FBref 2026`、`FotMob 2024/2025`），将仅含勒沃库森 34 场的 `StatsBomb 15/16` 德甲排除在全联赛横比外，并正确解析 `FBref` 2025 年 `"35-283"` 格式年龄字段。

---

### 8.2 方法局限与变量拓展

> **[待补充｜方法局限性的个人思考]**
> - 从以下维度总结你自己对本研究局限性的思考：
>   1. **射门瞬间空间密度缺失**（主分析 11 季缺少门将站位与封堵人数带来的向均值回缩影响）；
>   2. **赛事覆盖边界**（正文未纳入缺出场分钟与梅罗巅峰期坐标的欧冠赛事，专注五大联赛 11 季）；
>   3. **团队战术与无球牵制盲区**（`SkillCorner` 揭示的未获传球无球跑动，以及教练战术指示差异）。

> **[待补充｜如果再补充一些变量，你会选什么？给出理由]**
> - 写出你最希望在未来数据条件允许时补充的 2–3 个变量及其统计理由（例如：门将位置与射门扇面封堵人数、贯穿全周期的 `PSxG`、接球瞬间相对最近后卫距离/速度差等）。

---

### 8.3 数据集与脚本总表

所有分析脚本基于本地 `R 4.6.1` 与公共函数库 [helpers.R](file:///D:/Data%20Analysis%20Project/R/helpers.R)，本地 8 大数据源规模与字段全貌见 [DATA_MANUAL.md](file:///D:/Data%20Analysis%20Project/DATA_MANUAL.md)：

| 脚本源码（点击打开） | 定位 | 核心方法与实现任务 | 主要输出表与图表 |
| :--- | :---: | :--- | :--- |
| [00_prepare_cache.R](file:///D:/Data%20Analysis%20Project/R/00_prepare_cache.R) | 数据底座 | 11 季物理标定、`h_a`/`Rebound` 修复、FBref 11 季零黑盒基础对齐（`99.69%`） | `understat_shots_clean.rds`, `unified_11yr_panel.rds` |
| [01_diagnose_xg_and_conversion.R](file:///D:/Data%20Analysis%20Project/R/01_diagnose_xg_and_conversion.R) | 主线 + 补充A | 6 阶样条/交互 `My_xG` 选型（11 折 LOSO-CV）、11 季漏斗、`PSxG`、SB 防守帧消融 | `01a`–`01f.csv`, `fig01–03`, `fig_supp01` |
| [01b_myxg_vs_commercial_compare.R](file:///D:/Data%20Analysis%20Project/R/01b_myxg_vs_commercial_compare.R) | 商业对照 | 同样本对比 11 季样本外自建 `My_xG` 与商业 `Understat xG` | `01g`–`01h.csv`, `fig03b` |
| [02_xshot_and_goal_decomposition.R](file:///D:/Data%20Analysis%20Project/R/02_xshot_and_goal_decomposition.R) | 主线核心 | 11 季零商业 `xG` 上游供给 WLS（留一俱乐部 CV）、精确三分解（误差 $< 10^{-8}$） | `02`, `02a`, `unified_11yr_decomp_panel.rds` |
| [03_micro_statsbomb_and_wyscout.R](file:///D:/Data%20Analysis%20Project/R/03_micro_statsbomb_and_wyscout.R) | 补充 B | StatsBomb 15/16 单回合逻辑回归 `xShot` / `xxG`、Carry 3/5/8 敏感性 | `03a/b/d/e.csv`, `fig_supp02` |
| [04_validation_and_reliability.R](file:///D:/Data%20Analysis%20Project/R/04_validation_and_reliability.R) | 收束检验 | 主分析与微观精确协方差方差贡献分解（和恒为 1）、全局防倾斜审计 | `04_validation_summary.csv` |
| [05_skillcorner_boundary_check.R](file:///D:/Data%20Analysis%20Project/R/05_skillcorner_boundary_check.R) | 检验 + 补充C | SkillCorner 10Hz `off_ball_run` 四分类边界与框架收束对比图 | `05_skillcorner_offball_boundary.csv`, `fig10` |
| [06_player_case_comparison.R](file:///D:/Data%20Analysis%20Project/R/06_player_case_comparison.R) | 主图集 | 13 星/9 核 11 季全周期散点、对比条形与逐年演进轨迹 + 补充 B 附图 | `06a`–`06d.csv`, `fig04–09`, `fig_supp03–04` |
| [07_compare_previous_commercial_plots.R](file:///D:/Data%20Analysis%20Project/R/07_compare_previous_commercial_plots.R) | 方法对照 | 重绘旧版 8 季商业 `xG` 图集、新旧 9 星并列图与偏差分桶机理图 | `compare_previous_commercial/prev_fig04–10` |
| [08_inside_vs_outside_box_analysis.R](file:///D:/Data%20Analysis%20Project/R/08_inside_vs_outside_box_analysis.R) | 空间专题 | 禁区内 vs 禁区外及三分区拆解（射门结构、终结超额与两种 `xG` 分区校对） | `08a`–`08c.csv`, `fig11–13` |
