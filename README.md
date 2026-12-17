# Did the Post-2012 Shift Hold? Trade Exposure and County-Level Presidential Voting, 2000-2024

*Did the relationship between local exposure to Chinese imports and Republican presidential vote share continue in 2024? The model holds national swing, education, and demographic change constant.*

In the 2000s, Chinese import competition hit the industries of some US counties much harder than others. After 2012, these counties moved toward Republican presidential candidates more than similar counties did. My earlier project, *Density and Division* (Noted here as Part I, covering 1992-2020), found this trade gradient. This project adds the 2024 election and tests if the gradient held.

I wrote the model, the test, the limits, and how to interpret the result before I ran any estimate with 2024 votes. I committed them to this repository on December 4, 2026 (commit `123182b`). A tariff addendum followed on December 7, 2026 (commit `30ba5c3`), also before any 2024 estimate. The full pre-specification is in [prespec.md](prespec.md).

## Results:

**Inconclusive**. The 2024 data does not show that the trade gradient held. The data also does not show that it weakened either. A fixed threshold was established in the pre-specification, which give this reading.

| Estimate (primary model) | Value | 95% bootstrap interval | Role |
|---|---|---|---|
| Δ = β(2024) − β(2020), the change from 2020 to 2024 | −0.219 | [−0.598, 0.276] | **Inconclusive** |
| β(2024), the trade gradient in 2024, relative to 2000 | 0.497 | [−0.919, 1.781] | Secondary |
| β(2020), the trade gradient in 2020, relative to 2000 (*L*) | 0.716 | [−0.625, 1.853] | Reference level, fixed before 2024 |

Unit: percentage points of Republican two-party vote share per standard deviation (SD) of trade exposure. This is sampled over 3,079 county units grouped into 49 state clusters.

### What the results show:

- **The estimate fell, but the data cannot confirm the fall**. The trade gradient fell from 0.72 in 2020 to 0.50 in 2024, a drop of about 30%. The interval for the change goes from -0.60 to +0.28.
- **The interval**. It includes zero, which means no change. It also includes values below -0.358, which means a loss of more than half of the 2020 trade gradient. The fixed threshold considers this Inconclusive.
- **Expected outcome in power analysis**. With 49 state clusters, the test has low power. If the trade gradient did not change at all, the probability of an Inconclusive reading was about 66%. 
- **No robustness row show Weakened**. Of the 13 robustness rows with a fixed threshold, 12 read Inconclusive. The unweighted row reads Held Δ = +0.009, interval [−0.170, 0.186]).
- **Design B corroboration**. The long-difference model of Autor et al. (2020) also finds that exposed counties moved more toward Republicans from 2000 to 2024 than similar counties.

![Event study of the trade gradient, 1992–2024](03_analysis/figures/event_study.png)

### Trade gradient by election (primary model):

| Election | 1992 | 1996 | 2000 | 2004 | 2008 | 2012 | 2016 | 2020 | 2024 |
|---|---|---|---|---|---|---|---|---|---|
| β(t) | −0.548 | −0.110 | 0 (base) | −0.433 | 0.127 | 0.060 | 0.285 | 0.716 | 0.497 |
| State-clustered SE | 0.324 | 0.177 | | 0.223 | 0.444 | 0.411 | 0.438 | 0.544 | 0.586 |

The years 1992 and 1996 are placebo years. They come before the trade shock, so their true values should be near zero.

### Cautions:

- The intervals for β(2020) and β(2024) both have zero. The model without education and Hispanic-share slopes gives a larger β(2024) of 1.62 (bootstrap *p* = 0.075). The slopes give an explanation for much of the level of the trade gradient, but do not say much about the change. Δ is -0.219 with the slopes and -0.154 without them. The gap between the two models grew from 2004 to 2016.
- The 1992 coefficient is -0.55 (bootstrap *p* = 0.19). The joint test of the two placebo years has a value ocer zero (*p* = 0.23). The negative sign here suggests that exposed counties already moved toward Republicans from 1992 to 2000, even before the trade shock.
- County data cannot separate lasting realignment fro an effect that is specific to Trump. The one comparison without trump, 2008-2012, shows almost no change (-0.067).
- With 722 commuting zone clusters, the interval for the change is [-0.437, 0.018]. The estimate (-0.219) is still above the -0.358 threshold, so it remains inconclusive.

## Background:

**Part I**. *Density and Division* (1992–2020) studied county-level partisan geography. It asked how race, age, education, density, manufacturing decline, income, poverty, and unemployment affect where Democratic and Republican voters live. One of its results was the trade gradient after 2012.

This project keeps the trade result from Part I. It tests that result on an election that had no part in the design of the test. Before adding 2024, I reproduced earlier results:

- **Part I's main trade estimate**: −0.890 on Democratic share (18,324 county-years, 3,054 units). `06_replication_gate.R` then moves this estimate to the new vote data, units, and outcome. The last step gives +0.894 on Republican share (+0.722 for each SD).
- **Autor, Dorn, Hanson, and Majlesi (2020), Table 5**:

![Trade exposure by county](03_analysis/figures/exposure_map.png)


## Key terms:

- **County units**. Each row of the data is one county (or small group of counties) in one presidential election. Nothing here says or has the ability to say anything about individual voters. County data can show where votes moved from and to, but not why voters changed their mind.
- **Trade Exposure**. For each county, a measure from Autor, Dorn, Hanson, and Majlesi (2020) measuring how much its local industries competed with Chinese imports between 2000 and 2008. A county effected by import, like one that contains lots of factories, scores very high. A college town may not score very high. I standardize it so that "1 SD" means one typical sized step up in exposure.
- **Outcome**. Republican two-party vote share, `100 × R / (R + D)`. The outcome does not include thrid-party votes.
- **β (trade graident)**. β(t) is the slope and is the main unit of measurement it shows how much more Rebpublican a county became from 2000 to election *t*, for each 1 SD of trade exposure. This is expressed in percentage points of vote share.
- **Δ (change)**. Delta is the change in β between two elections. The primary test is `Δ = β(2024) - β(2020)`. If Δ is about zero, the pattern held. IF Δ is clearly negative, it faded, and vise versa if it grew.
- **Why Δ and not β(2024)**? Testing the level of β(2024) would need a very large effect to detect. Testing the change is much more sensitive, because the same counties appear in both years and much of the noise cancels out.
- **IV**. Places that lost factories may differ in other ways. Following Autor et al., exposure is predicted (instrumented) with Chinese import growth into other rich countries, which is unlikely to be driven by US local politics. This is what allows this project to use trade exposure not just correlationally. This is still a conditional claim however.
- **Fixed effects**. These are statistical adjustments that compare like with like. Unit fixed effects mean each county is compared with itself over time. Division by year fixed effects means counties are only compared with other counties in the same Census division in the same election, so a regional wave doesn't muddy trade effect.
- **Controls**. County characteristics measured at the 2000 baseline (poverty, income, density, education, race and ethnicity, age). Baseline values are used because the trade shock itself changed things like poverty and population, which would muddy post measurements.
- **weights**. Each county has a weight equal to its total presidential vote in 2000, so loarger counties count for more.
- **Standard errors, intervals, and p-values**. The confidence interval is the range of values the data can't rule out, and the p-value says how surprising the estimate would be if the true effect were zero.
- **State clustering and the wild cluster bootstrap**. Counties in the same state are not independent, so errors are grouped by state (49 groups: 48 states plus DC). With only 49 groups, the usual formulas would be far too optimistic. A wild cluster bootstrap re-runs the analysis 9,999 times with randomly flipped state-level noise to get more accurate intervals. This is the main inference method, and the standard analytical formulas are reported next to it.
- **Minimum detectable effect (MDE)**. The smalledst true effect of this study would catch about 80% of the time. It is used to tell whether a null result means "nothing happened" or just "this data is inconclusive."

## Fixed results and power analysis:

Before beginning analysis of the 2024 data, I set some parameters for the reading and interpretation of the outcome. The paramaters use the 95% bootstrap interval for Δ and a threshold of -0.358. The threshold is the negative of half of β(2020)

| Reading | Parameter |
|---|---|
| Weakened | The full interval is below zero, and Δ is −0.358 or lower. |
| Held | The lower end of the interval is above −0.358. The data rules out a loss of half of the 2020 trade gradient. |
| Inconclusive | All other results. |

**Probability of each result**. When writing the pre-spec I calculated these possibilities from the 2016-2020 change:

| True Δ | Weakened | Held | Inconclusive |
|---|---|---|---|
| +0.358 (grew by half) | 0% | 84% | 16% |
| 0 (no change) | 2.5% | 32% | 66% |
| −0.358 (lost half) | 32% | 2.5% | 66% |
| −0.716 (lost all) | 84% | 0% | 16% |

Held requires an estimate of Δ above about +0.12. Weakened needs an estimate below about -0.47.

**Why a strict threshold**? I chose to use a strict threshold for a few reasons. The first is that a looser Held parameter (lower end above -0.716) gives the Held outcome more often when the true change is zero. But that would also give the Held outcome for about 30% of true halvings.

**Why no "Absorbed" result**? Originally this project was to have an Absorbed reading, it compared β(2024) with and without the education and Hispanic-share slopes. However, the conditions for the Absorbed result were already true in the 2020 data, so it could not be tested for 2024. The pre-specification explains the replacement with an interpretation row.

The details are in [prespec.md](prespec.md), Sections 4 and 5.

## Robustness:

The pre-specification lists ten robustness rows (Section 7 and the Section 10 addendum). The threshold of -0.358 remains in every row, so each result is comparable with the primary model.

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

\* Row 4b has neither a reading nor a bootstrap interval. Row 6b does not contain a reading nor 2024 votes. Its β(2024) is 0.716, eqaul to the primary model.

### Row 8:

Row 8 does not appear in this table. It uses the form of Part I: one coefficient for all elections after a break year. This means it has no Δ, and therefore no reading. The addition of 2024 makes each pooled coefficient slighlty larger.

| Break year | Controls | 2000–2020 | 2000–2024 |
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
| 2000–2016 (check) | Autor et al. | 3.863 | 1.708 |
| 2000–2016 (bridge) | MIT, with fixes | 3.867 | 1.728 |
| 2000–2024 | MIT, with fixes | 3.977 (SE 1.364) | 2.497 (SE 1.126, *p* = 0.027) |
| 2016–2024 | MIT, with fixes | 0.110 (SE 0.536) | 0.769 (SE 0.423, *p* = 0.070) |
| 2000–2024, with tariff controls | MIT, with fixes | | 2.694 (SE 1.193, *p* = 0.024) |

Column 6 adds the full controls of Autor et al. (industry, 1992 and 1996 votes, division dummies, and demographics). The check now reproduces their published estimate of 1.708. In this column the change from 2016 to 2024 is positive (+0.77). The primary model also gives a positive change for this period (β(2024)(0.497) − β(2016)(0.285) = +0.21). The negative Δ of the fixed threshold test covers only 2020 to 2024.

## Expectations:

All based on the 95% bootstrap interval for Δ. The threshold is `-0.358`, which is half of β(2020) (`0.716`).
- **Weakened**: the whole interval is below zero and Δ is at least 0.358 points below zero (i.e. the pattern shrank by at least half).
- **Held**: the interval's lower end is above -0.358. The data rules out a loss of half the 2020 pattern.
- **Inconclusive**: Typically Δ isn't clearly negative, but the interval is too wide to rule out a drop.
An earlier fourth outcome, "Absorbed" (the pattern is explained away by education and Hispanic population shares), was dropped, because its conditions already hold in the 2020 data. It is reported as an interpretation row instead.

With 49 state clusters, the study can reliably detect a change of about 0.68 points per SD, and a level of about 1.77 points per SD. If the pattern held exactly (Δ = 0), the most likely outcome is "Inconclusive" (roughly 66% likely). The strict threshold was chosen because a looser one would produce "Held" more often but would also mislabel a halving as "Held" about 30% of the time. Details follow in the pre-spec.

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

`10_run_all.R` runs the scripts in this order. This project was split into 10 stages and there is no `01_` script as stage 1 was downloadin the raw data.

| Script | Purpose |
|---|---|
| `00_replication_smoketest.R` | Runs Part I's main model again from its stored panel (−0.890, 18,324 county-years). |
| `02_clean_returns.R` | Cleans the MIT county returns for 2000–2024. Calculates vote shares. Joins counties into units. |
| `03_build_covariates.R` | Builds the controls from SAIPE, BEA, IPUMS NHGIS, and the Census Gazetteer. |
| `02b_vote_fixes.R` | Corrects county-years: 124 New York errors (2004 and 2012), 25 county-years were checked against certified FEC state totals, and one missing county (Clifton Forge, Virginia, 2000). |
| `04_build_exposure.R` | Builds trade exposure and the 2000 vote weights from Autor et al. |
| `04b_build_tariff_exposure.R` | Builds 2018 tariff exposure from Blanchard, Bown, and Chor (2024) for robustness row 10. |
| `05_build_panel.R` | Builds the unit-by-election panel, 2000–2024. |
| `05b_build_leads_panel.R` | Builds the panel with the placebo years, 1992–2024. |
| `06_replication_gate.R` | Reproduces Part I on the new data. Compares the units of Part I (3,054) and this project (3,079). |
| `06b_autor_replication.R` | Reproduces Table 5 of Autor et al. (2020). |
| `06c_inference.R` | Sets up and checks the wild cluster bootstrap. |
| `07a_design_comparison.R` | Compares 18 candidate designs on 2000–2020 data only. |
| `07b_primary_inference.R` | Calculates the inference and power before 2024. |
| `07c_tariff_check.R` | Adds the tariff controls to the 2000–2020 models. |
| `08a_frozen_test.R` | Runs the fixed threshold test: Δ and its reading. |
| `08b_event_study.R` | Runs the event study for 1992–2024, with the placebo years. |
| `08c_design_b.R` | Extends the long differences of Autor et al. to 2024. |
| `08d_robustness.R` | Runs robustness rows 1, 2, 4, 5, 6, 7, 9, and 10. |
| `08e_robustness_panel.R` | Runs the panel robustness rows 3 and 8. |
| `09_figures.R` | Produces figures based on the data. |
| `10_run_all.R` | Runs the 19 scripts and compares checksums of the outputs before and after the run. |

## Reproduction:

- R 4.5.3+
- **Packages**: `dplyr`, `tidyr`, `tibble`, `purrr`, `stringr`, `readr`, `readxl`, `haven`, `here`, `fixest`, `fwildclusterboot`, `dqrng`. The figures also need `ggplot2`, `ggrepel`, `ggtext`, `scales`, `ragg`, `sf`, and `tigris`.
- `fwildclusterboot` 0.14.3. CRAN removed this package in 2024, the install command requires `install.packages("fwildclusterboot", repos = "https://s3alfisc.r-universe.dev")`.
- Times new Roman is used for the fonts (I doubt this isn't pre-installed on your computer).

`00_admin/qa_stage10.txt` lists the exact package versions of the scripts.

- **Procedure**:

	1. Clone this repo
	2. Open `PartisanGeography.Rproj`, the `here` package will find the project root.
	3. Download the raw sources into their proper folder (Most data sources don't allow redistribution so you will have to download them yourself). The `README.md` in each `01_raw/*` folder gives the file version and download date.
	4. Put Part I's final panel in `01_raw/part1/Code/panel_final.rds`.
	5. Run `scripts/10_run_all.R`.
	6. Read `00_admin/qa_stage10.txt` and make sure that all 19 scripts ran and that the outputs match.

	The full run took me about 2 minutes. Each script writes a log to `03_analysis/run_all`.

- **Seeding**. Each bootstrap uses 9,999 replications and the seed 20261204. The scripts set the seed with both `set.seed()` and `dqrng::dqset.seed()`.

## Data sources:

- **Votes**: MIT Election Data and Science Lab, County Presidential Election Returns 2000–2024. Algara and Amlani (2021) for 1992 and 1996, and as a cross-check. FEC certified results to settle differences between the two sources.
- **Trade exposure and instrument**: Autor, Dorn, Hanson, and Majlesi (2020), replication data.
- **Controls**: Census SAIPE (poverty, median income). BEA CAINC1 (population). IPUMS NHGIS time series (education, race and ethnicity, age). Census 2020 Gazetteer (land area).
- **Tariffs**: Blanchard, Bown, and Chor (2024), *Journal of International Economics*, replication file.
- **Map boundaries**: US Census Bureau cartographic boundary files (2020).

The full citations are in the write-up. TODO

## Limitations:

- **Trump on three ballots**. See Caution 3.
- **Small-N clusters**. With 49 state clusters, the test can find a change of 0.68 points for each SD. The estimated change (−0.22) is about one third of that size.
- **County data only**. The results can only account for a county's movement, not explain why people or who moved.
- **No second trade measure**. I decided to remove the check with the PNTR exposure (Che et al., 2022). This was build using Stata and I did not have the time nor the means to port the code to R. This will be updated in a future round of analysis.
- **Tariff data stops in 2018**. The tariff measure only includes tariffs in force by October 2018 and does not include the 2019 tariff rounds. This will be updated in a future round of analysis to view the effects, again, due to the time and means, this has been postponed.
- **Connecticut in 2024**. For Connecticut in 2024, row 3 carries the last county controls forward. Connecticut decided to replace its counties with planning regions, however a model without Connecticut gives almost the same change (Δ = −0.230, row 5) so this does not have a substantial effect.
- **A conditional causal claim**. Only the trade gradient has a causal reading, and only under the IV assumptions. The education and demographic terms are controls.

## Author 

TODO
