# Did the Trade Shift Survive the 2024 Election? A Bounded Test of County Presidential Voting, 2000-2024

*Did the link between Chinese import exposure and Republican presidential vote share hold from 2020 to 2024?*

In the 2000s, Chinese import competition hit the industries of some US counties much harder than others. Autor, Dorn, Hanson, and Majlesi (2020) find that the most exposed counties shifted toward Republicans in later elections. My earlier project, *Density and Division* (noted here as Part I, covering 1992-2020), estimated a trade gradient going in the same direction. Based on the span of my data in the previous project it seemed to show a 2012 realignment between Republican voters and trade exposure. However it was not statistically significant under state-clustered errors (p ≈ 0.28). That is why this project tests the change in the gradient between two elections rather than its level, the same counties appear in both elections, so most of the county-level noise cancels out.

This project adds the 2024 election to ask whether this trade gradient held at its 2020 size. I wrote the model, test, limits, and how to interpret the result before I ran any estimate with 2024 votes. I committed them to this repository on December 4, 2026 (commit `123182b`). A tariff addendum followed on December 7, 2026 (commit `30ba5c3`), also before any 2024 estimate. The full pre-specification is in [prespec.md](prespec.md).

## Results:

2024 did not erase the trade gradient, nor did it cause it to grow by much. Whether it remained at its 2020 level is beyond what county data can tell. 

From 2020 to 2024 the gradient changed by -0.22 points per SD of exposure (95% interval [-0.60 to +0.28]). This rules out losing all of the 2020 gradient (0.72) and rules out a gain of more than about 40%. However, it can't tell "no change" apart from "lost half," so the reading based on the parameters created when writing the pre-specification is Inconclusive. This was an expected outcome from the power analysis, if nothing changed, Inconclusive was the most likely result (about 2 in 3).

| Estimate (primary model) | Value | 95% bootstrap interval | Role |
|---|---|---|---|
| Δ = β(2024) − β(2020), the change from 2020 to 2024 | −0.219 | [−0.598, 0.276] | **Inconclusive** |
| β(2024), the trade gradient in 2024, relative to 2000 | 0.497 | [−0.919, 1.781] | Secondary |
| β(2020), the trade gradient in 2020, relative to 2000 (*L*) | 0.716 | [−0.625, 1.853] | Reference level, fixed before 2024 |

Unit: percentage points of Republican two-party vote share per standard deviation (SD) of trade exposure. This samples 3,079 county units grouped into 49 state clusters.

### What the data shows:

- **The 2020-2024 change is bounded**. The estimate fell from 0.72 to 0.50, and the interval for the change is wide (−0.60 to +0.28). What it does say is that the drop was smaller than the whole 2020 gradient, and any gain was under roughly 40%. This describes the interval only (see "Why a strict threshold?" under [Fixed reading and power analysis](#fixed-reading-and-power-analysis)).
- **Long-run differences remain**. In the long-difference model of Autor et al. (Design B), exposed counties moved more toward Republicans from 2000 to 2024 than similar counties: 2.50 (*p* = 0.027), and 2.69 with tariff controls (*p* = 0.024). The same estimate through 2016 was 1.73 (*p* = 0.055). In the primary model, the 2024 estimate (0.50) is higher than every election before 2016, but its own interval includes zero. Design B clusters by 722 commuting zones instead of 49 states, which is a part of why it reaches significance, so it will remain as a backing for the primary model.
- **Most of the raw gradient follows education**. Without the education and Hispanic-share slopes, β(2024) is 1.62 (interval [−0.17 to 3.26], bootstrap *p* = 0.075). However, with the slopes β(2024) is 0.50. So about 7-% of the raw trade gradient followswith counties' 2000 education and Hispanic share (about 60% in 2020). The gap between the two models built up from 2004 to 2016. The slopes explain the level but not the change: Δ is −0.15 without them (interval −0.55 to +0.34) and −0.22 with them.
- **Implications for 2024 claims**. With 49 state clusters, the smallest change this test can reliably detect is about 0.68 points per SD. A smaller change is not something county data can show, so county-level claims that 2024 either solidified or undid the "China shock" vote require more than this data can reliably support.
- **Robustness rows and the Weakened outcome**. Of the 13 robustness rows with a fixed threshold, 12 read Inconclusive. The unweighted row reads as Held (Δ = +0.009, interval [−0.170, 0.186]).
- **Pre-specification**. The estimates here were all pre-specified and my explanations about what the interval rulings, the 2016-2024 change regression, and the comparison with pre-2016 elections are descriptions I added after seeing the results.

![Event study of the trade gradient, 1992-2024](03_analysis/figures/event_study.png)

### Trade gradient by election (primary model):

| Election | 1992 | 1996 | 2000 | 2004 | 2008 | 2012 | 2016 | 2020 | 2024 |
|---|---|---|---|---|---|---|---|---|---|
| β(t) | −0.548 | −0.110 | 0 (base) | −0.433 | 0.127 | 0.060 | 0.285 | 0.716 | 0.497 |
| State-clustered SE | 0.324 | 0.177 | | 0.223 | 0.444 | 0.411 | 0.438 | 0.544 | 0.586 |

The years 1992 and 1996 are placebo years. They come before the trade shock, so their true values should be near zero.

### Cautions:

1. The intervals for β(2020) and β(2024) both include zero. The change is measured much more tightly than either level, which is why Δ is the primary test (see "Why Δ and not β(2024)?" under Key terms).
2. The 1992 coefficient is −0.55 (bootstrap *p* = 0.19). The joint test of the two placebo years do not reject the null hypothesis (*p* = 0.23). The negative sign here suggests that exposed counties already moved toward Republicans from 1992 to 2000, even before the trade shock.
3. County data cannot separate lasting realignment from an effect that is specific to Trump. Trump shows up on the ballot in three elections, 2016, 2020, and 2024, the one comparison without Trump, 2008-2012, shows almost no change (−0.067).
4. With 722 commuting zone clusters, the interval for the change is [−0.437, 0.018]. The estimate (−0.219) is still above the −0.358 threshold, so it remains inconclusive.

## Background:

**Part I**. *Density and Division* (1992-2020) studied county-level partisan geography. It asked how race, age, education, density, manufacturing decline, income, poverty, and unemployment affect where Democratic and Republican voters live. One of its results was the trade gradient after 2012.

This project keeps the trade result from Part I. It tests that result on an election that had no part in the design of the test. Before adding 2024, I reproduced earlier results:

- **Part I's main trade estimate**: −0.890 on Democratic share (18,324 county-years, 3,054 units). `06_replication_gate.R` then moves this estimate to the new vote data, units, and outcome. The last step gives +0.894 on Republican share (+0.722 for each SD).
- **Autor, Dorn, Hanson, and Majlesi (2020), Table 5**.

![Trade exposure by county](03_analysis/figures/exposure_map.png)


## Key terms:

- **County units**. Each row of the data is one county (or small group of counties) in one presidential election. Nothing here says anything about individual voters. County data can show where votes moved from and to, but not why voters changed their mind.
- **Trade exposure**. For each county, a measure from Autor, Dorn, Hanson, and Majlesi (2020) detailing how much its local industries competed with Chinese imports between 2000 and 2008. A county affected by import, like one that contains lots of factories, scores very high. A college town may not score very high. I standardize it so that "1 SD" means one typical-sized step up in exposure.
- **Outcome**. Republican two-party vote share, `100 × R / (R + D)`. The outcome does not include third-party votes.
- **β (trade gradient)**. β(t) is the slope and is the main unit of measurement; it shows how much more Republican a county became from 2000 to election *t*, for each 1 SD of trade exposure. This is expressed in percentage points of vote share.
- **Δ (change)**. Delta is the change in β between two elections. The primary test is `Δ = β(2024) - β(2020)`. If Δ is about zero, the pattern held. If Δ is clearly negative, it faded, and if clearly positive, it grew.
- **Why Δ and not β(2024)**? Testing the level of β(2024) would need a very large effect to detect. Testing the change is much more sensitive, because the same counties appear in both years and much of the noise cancels out.
- **IV**. Places that lost factories may differ in other ways. Following Autor et al., exposure is predicted (instrumented) with Chinese import growth into other rich countries, which is unlikely to be driven by US local politics. This is what allows this project to use trade exposure not just correlationally. This is still a conditional claim however.
- **Fixed effects**. These are statistical adjustments that compare like with like. Unit fixed effects mean each county is compared with itself over time. Division by year fixed effects means counties are only compared with other counties in the same Census division in the same election, so a regional wave doesn't muddy the trade effect.
- **Controls**. County characteristics measured at the 2000 baseline (poverty, income, density, education, race and ethnicity, age). Baseline values are used because the trade shock itself changed things like poverty and population, which would muddy post measurements.
- **weights**. Each county has a weight equal to its total presidential vote in 2000, so larger counties count for more.
- **Standard errors, intervals, and p-values**. The confidence interval is the range of values the data can't rule out, and the p-value says how surprising the estimate would be if the true effect were zero.
- **State clustering and the wild cluster bootstrap**. Counties in the same state are not independent, so errors are grouped by state (49 groups: 48 states plus DC). With only 49 groups, the usual formulas would be far too optimistic. A wild cluster bootstrap re-runs the analysis 9,999 times with randomly flipped state-level noise to get more accurate intervals. This is the main inference method, and the standard analytical formulas are reported next to it.
- **Minimum detectable effect (MDE)**. The smallest true effect of this study would catch about 80% of the time. It is used to tell whether a null result means "nothing happened" or just "this data is inconclusive."

## Fixed reading and power analysis:

Before beginning analysis of the 2024 data, I set some parameters for the reading and interpretation of the outcome. The parameters use the 95% bootstrap interval for Δ and a threshold of −0.358. The threshold is the negative of half of β(2020).

| Reading | Parameter |
|---|---|
| Weakened | The full interval is below zero, and Δ is −0.358 or lower. |
| Held | The lower end of the interval is above −0.358. The data rules out a loss of half of the 2020 trade gradient. |
| Inconclusive | All other results. |

**Probability of each result**. When writing the pre-spec I calculated these probabilities from the 2016-2020 change:

| True Δ | Weakened | Held | Inconclusive |
|---|---|---|---|
| +0.358 (grew by half) | 0% | 84% | 16% |
| 0 (no change) | 2.5% | 32% | 66% |
| −0.358 (lost half) | 32% | 2.5% | 66% |
| −0.716 (lost all) | 84% | 0% | 16% |

Held requires an estimate of Δ above about +0.12. Weakened needs an estimate below about −0.47.

**Why a strict threshold**? I chose a stricter threshold because a looser Held parameter (lower end above −0.716) would give the Held outcome more often when the true change is zero, but would also give about 30% of true halvings the Held outcome. The primary interval's lower end (−0.598) is above −0.716, so the looser parameter would have been Held. I decided not to continue with that parameter before running any 2024 estimate, so the reading stays Inconclusive.

**Why no "Absorbed" result**? Originally this project was to have an Absorbed reading. It compared β(2024) with and without the education and Hispanic-share slopes. However, the conditions for the Absorbed result were already true in the 2020 data, so it could not be tested for 2024. The pre-specification explains the replacement with an interpretation row.

The details are in [prespec.md](prespec.md), Sections 4 and 5.

## Robustness:

The pre-specification lists ten robustness rows (Section 7 and the Section 10 addendum). The threshold of −0.358 remains in every row, so each result is comparable with the primary model.

| Row | Change from the primary model | Δ | 95% bootstrap interval | Reading |
|---|---|---|---|---|
| 0 | None (primary model) | −0.219 | [−0.598, 0.276] | Inconclusive |
| 1 | No weights | +0.009 | [−0.170, 0.186] | Held |
| 2a | Year fixed effects only (no division × year) | +0.060 | [−0.384, 0.627] | Inconclusive |
| 2b | State × year fixed effects | −0.036 | [−0.486, 0.441] | Inconclusive |
| 3 | Part I's time-varying controls (panel) | −0.398 | [−1.016, 0.154] | Inconclusive |
| 4a | Commuting-zone clusters (722) | −0.219 | [−0.437, 0.018] | Inconclusive |
| 4b | Two-way clusters, state and commuting zone | −0.219 | [−0.563, 0.125] (analytic) | No reading* |
| 5 | No Connecticut | −0.230 | [−0.609, 0.272] | Inconclusive |
| 6a | Raw MIT votes (no vote fixes) | −0.215 | [−0.590, 0.277] | Inconclusive |
| 6b | Algara and Amlani votes (to 2020 only) | | | No reading* |
| 7a | Majority non-Hispanic white in 2000 (2,832 units) | −0.221 | [−0.586, 0.165] | Inconclusive |
| 7b | Majority-minority in 2000 (247 units) | −0.188 | [−2.180, 2.471] | Inconclusive |
| 9 | No graduate share | −0.218 | [−0.592, 0.272] | Inconclusive |
| 10a | Tariff sample (3,078 units) | −0.225 | [−0.605, 0.275] | Inconclusive |
| 10b | Row 10a plus US and retaliatory tariffs × year | −0.193 | [−0.551, 0.284] | Inconclusive |
| 10c | Row 10b plus 2018 MFP × year | −0.192 | [−0.551, 0.286] | Inconclusive |

\* Row 4b has neither a reading nor a bootstrap interval. Row 6b does not contain a reading nor 2024 votes. Its β(2020) is 0.716, equal to the primary model.

### Row 8

Row 8 does not appear in this table. It uses the form of Part I: one coefficient for all elections after a break year. This means it has no Δ, and therefore no reading. The addition of 2024 makes each pooled coefficient slightly larger.

| Break year | Controls | 2000-2020 | 2000-2024 |
|---|---|---|---|
| 2008 | Part I's controls | 0.383 | 0.490 |
| 2008 | 2000 controls × year | 0.514 | 0.554 |
| 2012 | Part I's controls | 0.506 | 0.578 |
| 2012 | 2000 controls × year | 0.456 | 0.492 |

![Change from 2020 to 2024 in each robustness row](03_analysis/figures/robustness_delta.png)

## Design B: long differences:

Design B extends Table 5 of Autor et al. (2020) to 2024. The outcome is the change in Republican two-party vote share from 2000 to a later election. The sample has 3,107 counties with commuting-zone clusters. The scale is percentage points for each $1,000 of import exposure per worker. Thus the numbers do not compare directly with the primary model. This makes Design B more of a secondary view.

| Period | Votes | Column 2 (bivariate IV) | Column 6 (full controls) |
|---|---|---|---|
| 2000-2016 (check) | Autor et al. | 3.863 | 1.708 |
| 2000-2016 (bridge) | MIT, with fixes | 3.867 | 1.728 |
| 2000-2024 | MIT, with fixes | 3.977 (SE 1.364) | 2.497 (SE 1.126, *p* = 0.027) |
| 2016-2024 | MIT, with fixes | 0.110 (SE 0.536) | 0.769 (SE 0.423, *p* = 0.070) |
| 2000-2024, with tariff controls | MIT, with fixes | | 2.694 (SE 1.193, *p* = 0.024) |

Column 6 adds the full controls of Autor et al. (industry, 1992 and 1996 votes, division dummies, and demographics). The check reproduces their published estimate of 1.708. In this column the change from 2016 to 2024 is positive (+0.77). The primary model also gives a positive change for this period (β(2024)(0.497) − β(2016)(0.285) = +0.21). The negative Δ of the fixed threshold test covers only 2020 to 2024. The 2016-2020 comparison was not the pre-specified test, but I decided to report it here as context.

## Repository layout:

```
README.md         this file
prespec.md        the pre-specification, committed before 2024 estimates
00_admin/         QA logs for each stage (qa_stage*.txt)
01_raw/<source>/  raw downloads (not in git). Each folder has a README.md with the source, version, and date.
02_intermediate/  cleaned files of each source: returns, covariates, exposure, unit crosswalk
03_analysis/      analysis panels, model outputs (CSV and RDS), run logs (run_all/), and figures (figures/)
scripts/          R scripts
```

### Scripts:

`10_run_all.R` runs the scripts in this order. This project was split into 11 stages and there is no `01_` script as stage 1 was downloading the raw data.

| Script | Purpose |
|---|---|
| `00_replication_smoketest.R` | Runs Part I's main model again from its stored panel (−0.890, 18,324 county-years). This is not included in the `10_run_all.R` script |
| `02_clean_returns.R` | Cleans the MIT county returns for 2000-2024. Calculates vote shares. Joins counties into units. |
| `03_build_covariates.R` | Builds the controls from SAIPE, BEA, IPUMS NHGIS, and the Census Gazetteer. |
| `02b_vote_fixes.R` | Corrects 150 county-years: 124 New York fusion-line errors (2004 and 2012), 25 county-years settled by certified FEC state totals, and one missing county (Clifton Forge, Virginia, 2000) |
| `04_build_exposure.R` | Builds trade exposure, the instrument, and the 2000 vote weights from Autor et al. |
| `04b_build_tariff_exposure.R` | Builds 2018 tariff exposure from Blanchard, Bown, and Chor (2024) for robustness row 10. |
| `05_build_panel.R` | Builds the unit-by-election panel, 2000-2024. |
| `05b_build_leads_panel.R` | Builds the panel with the placebo years, 1992-2024. |
| `06_replication_gate.R` | Reproduces Part I on the new data. Compares the units of Part I (3,054) and this project (3,079). |
| `06b_autor_replication.R` | Reproduces Table 5 of Autor et al. (2020). |
| `06c_inference.R` | Sets up and checks the wild cluster bootstrap. |
| `07a_design_comparison.R` | Compares 18 candidate designs on 2000-2020 data only. |
| `07b_primary_inference.R` | Calculates the inference and power before 2024. |
| `07c_tariff_check.R` | Adds the tariff controls to the 2000-2020 models. |
| `08a_frozen_test.R` | Runs the fixed threshold test: Δ and its reading. |
| `08b_event_study.R` | Runs the event study for 1992-2024, with the placebo years. |
| `08c_design_b.R` | Extends the long differences of Autor et al. to 2024. |
| `08d_robustness.R` | Runs robustness rows 1, 2, 4, 5, 6, 7, 9, and 10. |
| `08e_robustness_panel.R` | Runs the panel robustness rows 3 and 8. |
| `09_figures.R` | Produces figures based on the data. |
| `10_run_all.R` | Runs the 19 scripts and compares checksums of the outputs before and after the run. |

## Reproduction:

- R 4.5.3+
- **Packages**: `dplyr`, `tidyr`, `tibble`, `purrr`, `stringr`, `readr`, `readxl`, `haven`, `here`, `fixest`, `fwildclusterboot`, `dqrng`. The figures also need `ggplot2`, `ggrepel`, `ggtext`, `scales`, `ragg`, `sf`, and `tigris`.
- `fwildclusterboot` 0.14.3. CRAN removed this package so the install command requires `install.packages("fwildclusterboot", repos = c('https://s3alfisc.r-universe.dev', 'https://cloud.r-project.org'")`.
- Times New Roman is used for the fonts.
- `09_figures.R` requires internet on its first run for tigris.

`00_admin/qa_stage10.txt` lists the exact package versions of the scripts.

- **Procedure**:

	1. Clone this repo
	2. Open `PartisanGeography.Rproj`, the `here` package will find the project root.
	3. Download the raw sources into their proper folder (Some of the data sources used do not allow redistribution so to avoid any issues, none will be included). The `README.md` in each `01_raw/*` folder gives the file, version, and download date.
	4. Run `scripts/10_run_all.R`.
	5. Read `00_admin/qa_stage10.txt` and make sure that all 19 scripts ran and that the outputs match.

	The full run took me between 2-4 minutes. Each script writes a log to `03_analysis/run_all`.

- **Seeding**. Each bootstrap uses 9,999 replications and the seed 20261204. The scripts set the seed with both `set.seed()` and `dqrng::dqset.seed()`.

## Data sources:

- **Votes**: MIT Election Data and Science Lab, County Presidential Election Returns 2000-2024. Algara and Amlani (2021) for 1992 and 1996, and as a cross-check. FEC certified results to settle differences between the two sources.
- **Trade exposure and instrument**: Autor, Dorn, Hanson, and Majlesi (2020), replication data.
- **Controls**: Census SAIPE (poverty, median income). BEA CAINC1 (population). IPUMS NHGIS time series (education, race and ethnicity, age). Census 2020 Gazetteer (land area).
- **Tariffs**: Blanchard, Bown, and Chor (2024), *Journal of International Economics*, replication file.
- **Map boundaries**: US Census Bureau cartographic boundary files (2020).

The full citations are in the write-up. TODO

## Limitations:

- **Trump on three ballots**. See Caution 3.
- **Small-N clusters**. With 49 state clusters, the test can find a change of 0.68 points for each SD. The estimated change (−0.22) is about one third of that size.
- **County data only**. The results of this analysis can only describe the counties as places, not indivuduals' actions.
- **No second trade measure**. I decided to remove the check with the PNTR exposure (Che et al., 2022). This was built using Stata and I did not have the time nor the means to port the code to R. This will be updated in a future round of analysis.
- **Tariff data stops in 2018**. The tariff measure only includes tariffs in force by October 2018 and does not include the 2019 tariff rounds. This will be updated in a future round of analysis to view the effects, again, due to the time and means, this has been postponed.
- **Connecticut in 2024**. Connecticut decided to replace its counties with planning regions in 2024, so row 3 carries the last county controls forward for that year. However, a model without Connecticut gives almost the same change (Δ = −0.230, row 5) so this does not have a substantial effect.
- **A conditional causal claim**. Only the trade gradient has a causal reading, and only under the IV assumptions. The education and demographic terms are controls.

## Author 

This was created as an independent research project at George Fox University under the guidance of Dr. Ryan Dearinger. 
