# Algorithmic Targeting and Insurgency: An R Replication of Dell & Querubin (2018)

An independent replication, in R, of the bombing regression discontinuity design in:

> Dell, Melissa, and Pablo Querubin. 2018. "Nation Building Through Foreign Intervention: Evidence from Discontinuities in Military Strategies." *Quarterly Journal of Economics* 133(2): 701–764.

The original analysis was written in Stata. I translated the data pipeline and main estimates into R, reproduced the paper's key results, and added further validity checks.

**Author:** Zain Ahmad

---

## The question

Did US bombing during the Vietnam War weaken the communist insurgency, or strengthen it?

Simply comparing bombed and unbombed villages is misleading, because the US bombed places that were already more insecure. Dell and Querubin solve this with a natural experiment created by the US military's own algorithm.

## The design

The US scored each South Vietnamese hamlet on security using an algorithm (the Hamlet Evaluation System). The continuous score was **rounded** into letter grades, and those grades helped decide where air strikes went.

Two hamlets with nearly identical scores could therefore be rounded into different grades. Right around each rounding threshold, which side a hamlet fell on was close to random. Comparing hamlets just below and just above a threshold isolates the effect of bombing.

| Element | In this study |
|---|---|
| Unit | Hamlet |
| Running variable | Distance of the hamlet's score from the nearest rounding threshold (`min_dist`) |
| Cutoff | The rounding thresholds (pooled) |
| Treatment | Share of months with bombing or artillery nearby (`fr_strikes_mean`) |
| Instrument | Falling just below a threshold (`below`) |
| Estimation | Fuzzy RD by 2SLS, bandwidth 0.2, threshold-specific slopes, quarter fixed effects, 249 question-answer controls, standard errors clustered by village |

## Main results

My R estimates reproduce the paper's headline numbers.

| Result | Paper | This replication |
|---|---|---|
| First stage: bombing in the next quarter | 0.054 (F = 14.9) | 0.054*** (0.014), F = 14.4 |
| First stage: cumulative bombing | 0.044 (F = 11.5) | 0.044*** (0.013), F = 12.1 |
| Effect of bombing on security score (next quarter) | −0.67 | −0.676*** (0.249) |
| Effect of bombing on security score (cumulative) | −0.64 (0.25) | −0.645*** (0.249) |

*p < 0.10, **p < 0.05, ***p < 0.01. Standard errors in parentheses. About 12,200 hamlets and 2,260 village clusters.

**In plain terms:** hamlets just below a threshold had a 5.4 percentage point higher share of months with bombing in the following quarter (average: 27%). Bombing then **lowered security** and **increased Viet Cong activity**, including armed VC presence, guerrilla squads, nearby VC bases, active VC infrastructure and extortion of the population. Bombing backfired.

The small difference in first-stage F-statistics (14.4 vs 14.9) most likely comes from differences in how R and Stata apply small-sample corrections to clustered standard errors.

### First stage: bombing jumps at the threshold

Hamlets just below a threshold (left of the dashed line) were bombed more in the following quarter than hamlets just above it.

![First stage: bombing in the next quarter](figures/fig_bomb_immed.png)

![First stage: cumulative bombing until US withdrawal](figures/fig_bomb_cum.png)

### Effect on security

Hamlets just below the threshold, which were bombed more, end up with lower security scores.

![Security score (cumulative)](figures/fig_sec_p1_cum.png)

### Effects on Viet Cong activity and local governance

| | |
|---|---|
| ![Armed VC present](figures/fig_en_pres_cum.png) | ![Active VC infrastructure](figures/fig_vc_infr_vilg_cum.png) |
| *Armed Viet Cong present* | *Active Viet Cong infrastructure* |
| ![Village committee](figures/fig_village_comm_cum.png) | ![Primary school access](figures/fig_prim_access_cum.png) |
| *Village committee filled* | *Primary school access* |
| ![Civic organisation participation](figures/fig_civic_org_part_cum.png) | ![US-initiated attacks](figures/fig_fw_init_cum.png) |
| *Participation in civic organisations* | *US-initiated attacks* |

## Validity checks

| Check | What it tests | Result |
|---|---|---|
| Placebo bombing (quarters t, t−1 and earlier) | The threshold should not predict bombing *before* the score was assigned | ✅ No jump (p = 0.32, 0.93, 0.23) |
| Covariate balance (86 tests) | Hamlets either side of the threshold should look alike beforehand | ✅ 4 of 86 significant at 5%, about what chance predicts (4.3) |
| Placebo cutoffs | No effect at fake thresholds | ✅ 1 of 12 significant at 5% |
| Bandwidth sensitivity (0.10 to 0.30) | Results should not depend on one bandwidth | ✅ First stage significant throughout; security effect negative at every bandwidth |
| Density test (`rddensity`) | No bunching of hamlets on one side of the cutoff | ⚠️ See open issues |

### Placebo: no jump in bombing before the score was assigned

| | |
|---|---|
| ![Bombing in quarter t](figures/fig_bomb_t.png) | ![Bombing in quarter t-1](figures/fig_bomb_tm1.png) |
| *Same quarter (t)* | *Previous quarter (t−1)* |

![Pre-period bombing](figures/fig_bomb_pre.png)

### Bandwidth sensitivity

Estimates and 95% confidence intervals across bandwidths from 0.10 to 0.30. The grey line marks the paper's bandwidth (0.2).

![Bandwidth sensitivity](figures/fig_bandwidth_sensitivity.png)

### Placebo cutoffs

Estimates at fake thresholds (grey) next to the true threshold (black).

![Placebo cutoffs](figures/fig_placebo_cutoffs.png)

### Density of the running variable

![Density test](figures/fig_density.png)

## Open issues

Being transparent about what does not yet line up:

1. **Density test.** `rddensity` rejects continuity (T = 2.98, p = 0.003). The running variable is built from discrete survey answers, so it piles up at particular values on both sides of the cutoff (the spikes in the density plot above). The test assumes a smooth running variable, so this heaping may produce a false positive. I am investigating this.
2. **`rdrobust` cross-check.** A plain `rdrobust` estimate without the question-answer controls does not reproduce the first stage. The controls are central to the design: once the survey answers are held fixed, rounding is the only remaining variation. A version that partials out the controls first is in progress.
3. **Not yet translated:** the 1969 placebo columns of Table 2 (`plac69.do`), and the Marines-vs-Army boundary analysis.

## Why this matters today

This paper studies one of the earliest uses of a machine-generated score to direct military force. The same features that make it a clean natural experiment are the ones that matter for AI in warfare today. Arbitrary thresholds in an algorithm decided which communities were bombed, and the consequences were large and counterproductive.

Current debates about AI-enabled targeting raise the same questions: who sets the thresholds, how they are validated, and what happens to the people on the wrong side of them. This replication is a starting point for my interest in using causal methods to study the governance of AI in security and defence.

## How to run

1. Download the authors' replication folder (`ReplicationFiles`) from Melissa Dell's research page. The data are not redistributed here.
2. Open `replication.R` in RStudio and set `DATA_DIR` to the path of that folder.
3. Click **Source**. Missing packages install automatically.

All tables, figures and logs are written to `rd_output/` inside the data folder.

**Requirements:** R 4.x, with `haven`, `tidyverse`, `fixest`, `rdrobust`, `rddensity` and `modelsummary`.

## Repository contents

```
replication.R          Full pipeline: data build, Tables 1, 2 and 4, validity checks
results_vs_paper.md    Replication estimates next to the paper's values
figures/               RD plots, density plot, bandwidth and placebo figures
tables/                All estimates as CSV, HTML and LaTeX
```

## Acknowledgements

All data and the original Stata code are by Melissa Dell and Pablo Querubin. Any errors in this translation are my own.
