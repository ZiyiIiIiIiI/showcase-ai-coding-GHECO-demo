# Z-TRIAL cost-utility model: modelling decisions

> All data and sources are fictional, except the general-population EQ-5D-3L values from the NICE DSU, used to adjust utilities for age.

This document records every modelling decision taken from the handover pack (`handover/`), with the reason and the source for each. It is the record Meve asked for ("make the choice you think is right and write down why"), and it will become the methods section of the steering-committee report. Terms follow [`GLOSSARY.md`](../GLOSSARY.md).

Items marked **Provisional** rest on working assumptions awaiting confirmation in [#1](https://github.com/ZiyiIiIiIiI/showcase-ai-coding-GHECO-demo/issues/1). Decided on 2026-12-06. Items marked **Confirmed** were confirmed by the PI's answers on #1, recorded on 2026-12-08 and kept as received in `handover/replies/pi-reply.md`.

## 1. Decision problem

| Element | Decision | Reason or source |
|---|---|---|
| Population | Adults with progressive disease Z, entering at diagnosis, aged 55 | PI's email; Z-TRIAL Table 1 |
| Strategies | New-treatment strategy (new treatment plus standard care) against standard-care strategy | PI's email |
| Perspective | NHS and Personal Social Services | NICE reference case |
| Outcome | Cost per QALY gained, plus net monetary benefit | PI's email |
| Time horizon | Lifetime, ending at age 100 (45 years) | The life table ends at age 100. The proportion still alive at 100 is reported. |
| Discounting | 3.5% a year for costs and QALYs | NICE reference case. No 1.5% scenario: the new treatment does not restore near-full health for a long time. |
| Price year | 2024/25 | Every cost in the parameter table is already at 2024/25 prices |
| New treatment price | List price, no confidential discount | Only price available |
| Cost-effectiveness thresholds | £25,000 and £35,000 per QALY | NICE's standard range for technology appraisals since the change announced on 1 December 2025, which replaced £20,000 to £30,000 |

## 2. Model structure

- **Type.** A cohort state-transition model with four states: Sick on new treatment, Sick off new treatment, Sicker and Dead (`handover/model-structure.png`). The allowed transitions are:
  - Sick on → Sick off (discontinuation)
  - Sick on → Sicker
  - Sick off → Sicker
  - every living state → Dead

  There are no backward transitions.
- **Starting states.** The new-treatment strategy starts everyone in Sick on new treatment. The standard-care strategy starts everyone in Sick off new treatment and never enters Sick on new treatment.
- **Clock.** Everyone enters at diagnosis, so model time equals time since diagnosis, which is the clock of the Z-COHORT Weibull. This holds in every state, so no tunnel states are needed.
- **Cycle length.** One month ($\Delta = 1/12$ year), giving 540 cycles. The progression hazard rises with time, and discontinuation is reported over the first year, so a short cycle is needed.
- **Hazards are functions of time.** The progression, discontinuation and death hazards are each supplied as a function of time since diagnosis (and age, for death). A time-varying discontinuation rate or a different baseline distribution is then a change of data, not of structure. This anticipates questions 3 and 5 in #1.
- **Single cohort.** One cohort aged 55. The SD of 9.8 years describes how patients' ages vary, not uncertainty about the mean, so age is fixed in the PSA. Modelling the age spread would need ages below 50, which the life table does not cover.
- **Alternatives rejected.**
  - Partitioned survival: there are no progression-free or overall survival curves for each arm, and it cannot represent discontinuation.
  - Individual patient simulation: nothing in the decision problem needs patient differences or history dependence.

## 3. Transitions

### 3.1 Progression on standard care

The Z-COHORT Weibull in proportional hazards form (Table 2 of the extract), with $t$ in years since diagnosis:

$$h_0(t) = \lambda \gamma t^{\gamma - 1}, \qquad H_0(t) = \lambda t^{\gamma}$$

with $\lambda = 0.080$ and $\gamma = 1.40$. These values reproduce the reported median time to progression (4.68 years) and the 53.3% progressed by 5 years.

- Deaths were censored in the paper, so $h_0$ is the hazard of progression among people still alive (cause-specific). That is what a model with its own death transition needs, so no adjustment is made.
- $\lambda$ is not the `scale` argument of R's `pweibull()`; that would be $\lambda^{-1/\gamma} \approx 6.08$. The hazard is coded directly from the formula above.
- The Weibull is used for the whole 45-year horizon, well beyond Z-COHORT's 10 years of follow-up (median 3.9). Alternative distributions cannot be tested because the extract reports only the Weibull, and the Gompertz AIC was only 2.5 higher. The PI will not ask the authors for the other models' parameters, because the Weibull had the lowest AIC and fitted the Z-COHORT curve well (#1, question 5). The untested alternatives are a limitation, named in the report.
- **Checked against Z-TRIAL.** The PI supplied the Kaplan–Meier estimates of time to progression for the 300 patients in the Z-TRIAL control arm, on standard care, every 0.5 years up to 4.5 years (#1, question 4), transcribed in `data/z-trial-control-arm-km.csv`. Patients were randomised at diagnosis, and deaths before progression were censored, as in Z-COHORT, so the estimates are directly comparable with $S_0(t) = \exp(-\lambda t^{\gamma})$. At the point estimates of $\lambda$ and $\gamma$, the Weibull lies inside the 95% CI at all nine time points after 0. It is above the Kaplan–Meier estimate at some time points and below it at others. The largest gap is 2.7 percentage points, at 4 years (57.3% against 60.0%). The plot and the table are `output/weibull-check.png` and `output/weibull-check.csv`. This is a visual check only: the Weibull stays the base case, and no parameter or result changes. Checked on 2026-12-08 ([#16](https://github.com/ZiyiIiIiIiI/showcase-ai-coding-GHECO-demo/issues/16)).
  - The check covers only the first 4.5 years, and only 37 patients were still at risk at 4.5 years. Beyond that, and beyond Z-COHORT's 10 years of follow-up, the extrapolation rests on the Weibull alone. Alternative distributions remain untested (#1, question 5).

### 3.2 Treatment effect

The hazard ratio for progression is 0.65 (95% CI 0.48 to 0.88), from the Z-TRIAL primary analysis. It is applied to the hazard, never to a probability: $h_1(t) = \mathrm{HR} \times h_0(t)$.

- **Confirmed.** The HR is an on-treatment estimate: Z-TRIAL's pre-specified primary analysis censored patients when they stopped the new treatment (#1, question 1). How the HR is applied is a model input:
  - On-treatment application (base case): the HR applies only to people in Sick on new treatment.
  - ITT application (scenario): the HR applies to everyone Sick in the new-treatment strategy.

  See [ADR 0001](adr/0001-treatment-effect-applies-on-treatment-only.md) and #1, question 1.
- The effect is lost at discontinuation under on-treatment application and in practice kept under ITT application. Gradual waning is not modelled. Z-TRIAL has no data on the effect after discontinuation, so the ITT application scenario shows the result if the full effect continues.
- The new treatment has no direct effect on mortality. It affects death only by delaying progression.

### 3.3 Discontinuation

- **Confirmed.** 54 of 300 patients (18%) stopped the new treatment within 12 months (Z-TRIAL Table 3). These are discontinuations while still Sick, for any reason. Table 3 lists stops at progression and deaths in separate rows, which are not part of the 54 (#1, question 2).
- **Provisional.** A constant rate, $r = -\ln(1 - 0.18) = 0.198$ per year, applies for as long as patients are Sick on new treatment. Z-TRIAL has reported only the first 12 months, and its later data will not be analysed before the steering committee meets. The PI asked to keep the constant rate and the scenario until then (#1, question 3). Scenario: discontinuation happens in year 1 only.

### 3.4 Mortality

- Background mortality comes from the annual probabilities of death by single year of age (50 to 100, persons) in `handover/parameters.xlsx`, sheet "Life table". The probability is held constant within each year of age, so age 56.4 uses the value for 56.
- Each probability is converted to a rate, $\mu(a) = -\ln(1 - q_a)$, and multiplied by a hazard ratio for death against the general population (Z-REGISTRY):
  - 2.0 (95% CI 1.6 to 2.5) in both Sick states
  - 5.0 (95% CI 3.9 to 6.4) in Sicker

### 3.5 Competing risks within a cycle

For a cycle running from $t$ to $t + \Delta$, at age $a$, each possible exit $k$ from a state has a cumulative hazard $\Lambda_k$:

- Progression: $\Lambda_{\mathrm{prog}} = \mathrm{HR} \, [H_0(t + \Delta) - H_0(t)]$, with $\mathrm{HR} = 1$ where the treatment effect does not apply.
- Discontinuation: $\Lambda_{\mathrm{disc}} = r \Delta$, or 0 after the first 12 months with discontinuation in year 1 only.
- Death: $\Lambda_{\mathrm{death}} = \mathrm{HR}_{\mathrm{death}} \, \mu(a) \, \Delta$.

Progression and death are changes in health, and they compete. The probability of leaving by health exit $k$ is

$$p_k = \frac{\Lambda_k}{\sum_j \Lambda_j} \left(1 - e^{-\sum_j \Lambda_j}\right)$$

where $j$ runs over the health exits from the state. Discontinuation changes treatment, not health. It applies to those still in Sick on new treatment at the end of the cycle, who move to Sick off new treatment with probability $1 - e^{-\Lambda_{\mathrm{disc}}}$. Of those who start the cycle in Sick on new treatment, the proportion discontinuing is

$$p_{\mathrm{disc}} = e^{-(\Lambda_{\mathrm{prog}} + \Lambda_{\mathrm{death}})} \left(1 - e^{-\Lambda_{\mathrm{disc}}}\right)$$

so the proportion leaving Sick on new treatment is $1 - e^{-(\Lambda_{\mathrm{prog}} + \Lambda_{\mathrm{disc}} + \Lambda_{\mathrm{death}})}$.

At most one change in health happens per cycle, which is a negligible approximation with monthly cycles. Converting each exit to a probability separately and then adding them, or applying the health exits one after another, is not used.

**Amended on 2026-12-08** ([#4](https://github.com/ZiyiIiIiIiI/showcase-ai-coding-GHECO-demo/issues/4)). At first, discontinuation was a third exit competing with progression and death. That stops anyone who discontinues in a cycle from progressing or dying in that cycle, so the new-treatment strategy gained health from discontinuation alone. With the treatment HR set to 1, it gained 0.008 undiscounted life years over the standard-care strategy, so test 3 could not hold. With HR 0.65 and on-treatment application, its gain was 0.196 life years, 5% above the exact continuous-time solution (0.187). Applied after the health exits, discontinuation gives identical health outcomes in both strategies with HR 1, and a gain of 0.188 life years, within 1% of the exact solution. Solving each cycle exactly (a matrix exponential) was rejected because it is more code for the team to check, for little extra accuracy.

## 4. Costs

GBP per year, 2024/25 prices.

| Item | Value | Applies to | Source |
|---|---|---|---|
| New treatment, acquisition | 6,000 | Sick on new treatment | Example Pharma list price |
| New treatment, monitoring | 0 (placeholder) | Sick on new treatment | To be confirmed by the clinical lead |
| Standard care, drugs | 800 | Everyone alive in both strategies, in Sick and Sicker | Example NHS cost collection 2024/25 |
| Health care, Sick | 2,000 (SE 200) | Both Sick states | Z-TRIAL resource use |
| Health care, Sicker | 9,500 (SE 1,100) | Sicker | Z-REGISTRY |

- The new treatment's costs follow actual treatment under both treatment-effect applications: they stop at discontinuation.
- With monitoring at £0, results are a best case for the new treatment until the schedule is confirmed. A threshold analysis reports the annual monitoring cost at which the ICER reaches £25,000 and £35,000 per QALY.
- No wastage, administration, adverse event or end-of-life costs are included; the pack has no data for them.

## 5. Utilities

- **Sick:** 0.74 (SE 0.02), from Z-TRIAL, in both Sick states.
- **Sicker** (**provisional**): Sick utility minus the Sicker utility decrement, with a placeholder decrement of 0.20 (Sicker ≈ 0.54). A literature search has not yet been done, and the previous modeller made no shortlist (#1, question 6). The PI asked to keep the placeholder and the threshold analysis for the steering committee. The trial team will plan a literature search after the meeting, for values on the same basis as Z-TRIAL (EQ-5D-3L, UK value set). The decrement is fixed in the PSA until there is a source.
  - A larger decrement favours the new treatment, because the new treatment delays progression.
  - A threshold analysis reports the decrement at which the ICER reaches £25,000 and £35,000 per QALY.
- **EQ-5D version** (**confirmed**): Z-TRIAL measured EQ-5D-3L, valued with the UK value set, so the Sick utility is on the basis NICE expects (#1, question 7). This matches the general-population values used for age adjustment. Any literature value for Sicker must be on the same basis.
- **Age adjustment:** multiplicative. The utility in state $s$ at age $a$ is $u_s(a) = u_s \times \mathrm{norm}(a) / \mathrm{norm}(55)$, where $\mathrm{norm}$ is the general-population utility: EQ-5D-3L for England by age and sex (NICE DSU; Hernández Alava et al., 2022), weighted 58% female (Z-TRIAL Table 1; #1, question 8).
  - **Source.** The Health Survey for England 2014 estimates, which the DSU report recommends, by single year of age from 16 to 101. They are read from the DSU's published file (sheet "Expected EQ-5D-3L"), kept unchanged as `data/nice-dsu-eq-5d-3l-by-age-and-sex.xls`, which the parameter table names and cites. The report's Table 1 gives 0.672 for women aged 90, but the file gives 0.666, and 0.672 at 89. Recomputing from the report's appendix coefficients gives 0.665 at 90, so the file is used as published.
  - The general-population utility is held constant within each year of age, as the life table is (section 3.4). With monthly cycles, each cycle falls within one year of age, so the first 12 months have no adjustment.
  - The share of women is a parameter, `proportion_female`. It covers all Z-TRIAL patients, both arms together.
  - Age adjustment changes QALYs only. With the general-population utility flat across age, every result equals the unadjusted base case. In the base case, when the share of women was 50%, it lowers incremental QALYs from 0.173 to 0.167, raising the ICER from £84,574 to £87,627 per QALY. Decided on 2026-12-08 ([#6](https://github.com/ZiyiIiIiIiI/showcase-ai-coding-GHECO-demo/issues/6)).
  - **Amended on 2026-12-08** ([#15](https://github.com/ZiyiIiIiIiI/showcase-ai-coding-GHECO-demo/issues/15)). The share of women was a working assumption of 50% until the PI reported 58%. Relative to age 55, the general-population utility of women falls faster with age than that of men, so weighting towards women lowers QALYs in both strategies. In the base case, incremental QALYs fall from 0.1673 to 0.1672, raising the ICER from £87,627 to £87,694 per QALY.
- **Adverse events:** no adverse events or loss of utility while on treatment are modelled, because the pack has no data. This is a limitation.

## 6. Accumulating costs and outcomes

- Costs, life years and QALYs use a half-cycle (trapezoidal) correction: state occupancy is averaged over the start and end of each cycle.
- Discounting uses exact time, $(1 + r)^{-t}$, with $r$ the annual discount rate (3.5%, section 1) and $t$ in years at the midpoint of the cycle.
- Life years are reported both undiscounted and discounted. Discounted life years use the rate for QALYs, since both are health outcomes.
- The discount rates for costs and for QALYs are separate model settings, next to the cycle length and the horizon, not rows of the parameter table. Like those, they are method choices from the reference case, not evidence, and they are fixed in the PSA. Decided on 2026-12-08 ([#5](https://github.com/ZiyiIiIiIiI/showcase-ai-coding-GHECO-demo/issues/5)).

## 7. Probabilistic sensitivity analysis

| Parameter | Distribution |
|---|---|
| Weibull $\log \lambda$, $\log \gamma$ | Bivariate normal: means $-2.526$ and $0.336$, SEs 0.11 and 0.06, correlation $-0.62$ (Z-COHORT Table 2) |
| Progression HR | Lognormal, log SE 0.155 |
| Death HR, Sick | Lognormal, log SE 0.114 |
| Death HR, Sicker | Lognormal, log SE 0.126, sampled independently of Sick |
| 12-month discontinuation probability | Beta(54, 246), then converted to a rate |
| Health care costs, Sick and Sicker | Gamma, matched to mean and SE |
| Sick utility | Beta, matched to mean and SE |

- **Fixed:** acquisition and standard care drug costs (no uncertainty reported), monitoring cost (placeholder), Sicker utility decrement (placeholder), age, share of women, life table, age-adjustment values and discount rates.
- Sampling $\log \lambda$ and $\log \gamma$ independently would overstate uncertainty, so they are sampled together.
- 5,000 runs with a fixed seed, and a convergence plot of the running mean incremental net benefit.
- The deterministic base case uses point estimates.

**How the parameters are sampled.** Decided on 2026-12-08 ([#8](https://github.com/ZiyiIiIiIiI/showcase-ai-coding-GHECO-demo/issues/8)).

- Lognormal: $\log X \sim \mathrm{Normal}(\mu, \sigma^2)$, with $\mu$ and $\sigma$ the log mean and log SE in the parameter table.
- Bivariate normal: $(\log \lambda, \log \gamma)$ is drawn with `MASS::mvrnorm()`, with covariance $\sigma_\lambda^2$, $\sigma_\gamma^2$ and $\rho \, \sigma_\lambda \sigma_\gamma$, where $\rho = -0.62$.
- Gamma: shape $(m / s)^2$ and scale $s^2 / m$, so that the mean is $m$ and the SE $s$.
- Beta: the shape parameters in the parameter table. Each draw of the 12-month discontinuation probability $p$ is turned into a rate $-\ln(1 - p)$ by the model run, as the point estimate is (section 3.3).
- **Which rows are sampled together.** In the parameter table, the rows for $\lambda$ and $\gamma$ are `bivariate_lognormal`, and their correlation is a row of its own. Only their names link the three rows, so the pair and its correlation row are listed in code (`jointly_sampled_parameters` in `R/parameters.R`). The loader puts the correlation in the pair's distribution definition rather than among the point values, because the deterministic run never uses it. It refuses a table that does not match the list, such as a `bivariate_lognormal` row with no partner, or one row of the pair marked `fixed`.
- **Seed.** 20261208, set only while drawing, together with R's default kinds of random number generator, whatever kinds the session uses. Every parameter is drawn for all runs before the model runs, so the same seed always gives the same draws and results.
- **Placeholders.** The PSA holds the monitoring cost and the Sicker utility decrement at their placeholder values, so its results rest on them, as the base case does. The PSA summary has no `depends_on_placeholder` column, unlike the deterministic tables. Tracing it would mean running all 5,000 runs again for each placeholder.
- **Result.** Over 5,000 runs, the ICER of the mean incremental costs (£14,705) and QALYs (0.166) is £88,450 per QALY, against £87,694 in the deterministic base case. No run is cost-effective at £25,000 or £35,000 per QALY. The highest incremental net monetary benefit at £35,000 is −£374. The probability of being cost-effective reaches 2.2% at £50,000. In 20 runs (0.4%) the new-treatment strategy loses QALYs.
- **Convergence.** After 2,000 runs, the running mean incremental net monetary benefit stays within £31 of its final value at £25,000 per QALY (−£10,549) and within £39 at £35,000 (−£8,886). The Monte Carlo SEs of the final means are £27 and £35, so 5,000 runs are enough.

## 8. Analyses and outputs

- **Deterministic base case:** total costs, life years, QALYs, increments, ICER and net monetary benefit; the cohort trace; the proportion alive at age 100.
- **Weibull check:** the Z-COHORT Weibull against the Z-TRIAL control-arm Kaplan–Meier estimates, as a plot and a table (section 3.1).
- **Scenarios:**
  - ITT application of the treatment effect.
  - Discontinuation in year 1 only.
- **Threshold analyses** (deterministic, at £25,000 and £35,000 per QALY):
  - The Sicker utility decrement, searched from 0 to 0.74, the Sick utility, where Sicker utility reaches 0. A larger decrement favours the new treatment, so the value found is the smallest decrement at which the new treatment is cost-effective.
  - The annual monitoring cost, searched from £0 to £10,000 a year, above the acquisition cost of the new treatment itself. Monitoring only adds costs, so if the ICER already exceeds a threshold at £0 there is no crossing. The analysis script stops if the ICER at £10,000 is still below a threshold, since a crossing could then lie beyond the bound.
  - The search finds where the incremental net monetary benefit is 0, which is where the ICER equals the threshold. Unlike the ICER, the net monetary benefit has no break where incremental QALYs pass through 0. It assumes the ICER moves one way across the range, so that there is at most one crossing. That holds for both parameters: the decrement enters QALYs, and the monitoring cost enters costs, in proportion to its value.
  - If the ICER does not reach a threshold within the range, the output says "no crossing", never a number, and gives the ICER at each end of the range to show how far the parameter moves it. Decided on 2026-12-08 ([#7](https://github.com/ZiyiIiIiIiI/showcase-ai-coding-GHECO-demo/issues/7)).
- **PSA:** mean results, the cost-effectiveness plane, and a cost-effectiveness acceptability curve from £0 to £50,000 per QALY in £500 steps, with reference lines at £25,000 and £35,000 and the probability of being cost-effective at each. Also the convergence plot.
  - The summary gives the mean of each result over runs, with the 2.5th and 97.5th percentiles, and the ICER of the means: mean incremental costs over mean incremental QALYs. The mean of each run's ICER is not used, because a ratio's mean is unstable when incremental QALYs can be close to 0.
  - The acceptability curve shows the new-treatment strategy. With two strategies, the probability for the standard-care strategy is 1 minus this; both are in the curve's table.
- **Not included:** tornado diagrams and one-way sensitivity analyses, because they were not requested.
- **Steering-committee report:** includes a provisional assumptions table listing each open #1 item, its working assumption and how much it moves the ICER. #1 is checked again before the report is sent.

## 9. Verification

The engine (transition functions, cohort trace, accumulation of costs and QALYs) is built test-first. Scripts, plots and the report are checked by rendering them. The tests are:

1. **Weibull:** standard-care strategy with no death → median time to progression 4.68 years and 53.3% progressed at 5 years.
2. **Cohort trace:** every cycle sums to 1, no state is negative and Dead never decreases.
3. **No effect:** with the treatment HR set to 1, both strategies give identical life years and QALYs.
4. **No discontinuation:** with the discontinuation rate set to 0, on-treatment and ITT application give identical results. Otherwise ITT gives at least as many QALYs.
5. **Mortality alone:** with progression switched off, survival in Sick matches the life table with HR 2.0, calculated separately in the test.
6. **Competing risks:** in one cycle, the proportion leaving a state is $1 - e^{-\sum \Lambda}$, summed over all its exits (progression, discontinuation and death from Sick on new treatment), and the exits are split as in section 3.5.
7. **Discounting:** a 0% rate reproduces the undiscounted totals.
8. **Parameters:** every value in `data/parameters.csv` that comes from the handover matches `handover/parameters.xlsx`. The only placeholders allowed are the monitoring cost and the decrement, and both are flagged.
9. **PSA draws:** over 5,000 runs, sample means are close to the point estimates, on the log scale for the lognormal HRs and the Weibull parameters, and sample SDs close to the SEs. The sampled correlation of $\log \lambda$ and $\log \gamma$ is within 0.03 of $-0.62$. Each run's results equal the model run with that run's sampled values and every other parameter at its point value, so fixed parameters cannot vary. The same seed gives identical results.
10. **Threshold analyses:** putting each threshold value found back into the model reproduces its ICER (within tolerance).
11. **Age adjustment:** with the general-population utility flat across age, QALYs equal the unadjusted QALYs and no other result changes. With known values by age, QALYs match a hand calculation from the trace. The values read from the NICE DSU file match the report's Table 1.
12. **Weibull check:** the Kaplan–Meier estimates in `data/z-trial-control-arm-km.csv` match the PI's reply (#1, question 4). The comparison takes the Weibull from the parameter set, and reports whether it lies inside each 95% CI.

## 10. Implementation

- Hand-written functions in base R and tidyverse. No heemod or dampack, so the team can check every line.
- `handover/` is never edited; it is the record as received.
- `data/parameters.csv` holds one row per parameter: value, distribution, distribution parameters, source and notes. It is written by hand from the handover, because the workbook's free-text "Uncertainty" column cannot be parsed reliably. The life table is read directly from `handover/parameters.xlsx` with readxl, and the general-population utility directly from the NICE DSU's file in `data/`.
- Layout:
  - `R/` for functions
  - `tests/testthat/` for tests
  - `analysis/run-model.R`, which writes to `output/`
  - `report/z-trial-cua.qmd`, rendered with the Quarto bundled in Positron
- renv locks package versions.

## 11. When Meve answers

Each answer is posted on #1:

- **It confirms the working assumption:** mark it confirmed here. For question 1, also change ADR 0001 from provisional to accepted.
- **It changes something:** open a follow-up issue linked to #1, scoped to that change.
- **The report has already been sent:** the follow-up also re-renders it.
