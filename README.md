# Did the Post-2012 Shift Hold? Trade Exposure and County-Level Presidential Voting, 2000-2024

*Did the relationship between local exposure to Chinese imports and Republican presidential vote share continue in 2024? The model holds national swing, education, and demographic change constant.*

In the 2000s, Chinese import competition hit the industries of some US counties much harder than others. After 2012, these counties moved toward Republican presidential candidates more than similar counties did. My earlier project, *Density and Division* (Noted here as Part I, covering 1992-2020), found this trade gradient. This project adds the 2024 election and tests if the gradient held.

I wrote the model, the test, the limits, and how to interpret the result before I ran any estimate with 2024 votes. I committed them to this repository on December 4, 2026 (commit `123182b`). A tariff addendum followed on December 7, 2026 (commit `30ba5c3`), also before any 2024 estimate. The full pre-specification is in [prespec.md](prespec.md).

## Result

**Inconclusive**. The 2024 data does not show that the trade gradient held. The data also does not show that it weakened either. A fixed threshold was established in the pre-specification, which give this reading.

| Estimate (primary model) | Value | 95% bootstrap interval | Role |
|---|---|---|---|
| Δ = β(2024) − β(2020), the change from 2020 to 2024 | −0.219 | [−0.598, 0.276] | **Inconclusive** |
| β(2024), the trade gradient in 2024, relative to 2000 | 0.497 | [−0.919, 1.781] | Secondary |
| β(2020), the trade gradient in 2020, relative to 2000 (*L*) | 0.716 | [−0.625, 1.853] | Reference level, fixed before 2024 |

Unit: percentage points of Republican two-party vote share per standard deviation (SD) of trade exposure. This is sampled over 3,079 county units grouped into 49 state clusters.

### what the result shows 

- **The estimate fell, but the data cannot confirm the fall**. The trade gradient fell from 0.72 in 2020 to 0.50 in 2024, a drop of about 30%. The interval for the change goes from -0.60 to +0.28.
- **The interval**. It includes zero, which means no change. It also includes values below -0.358, which means a loss of more than half of the 2020 trade gradient. The fixed threshold considers this Inconclusive.
- **Expected outcome in power analysis**. With 49 state clusters, the test has low power. If the trade gradient did not change at all, the probability of an Inconclusive reading was about 66%. 
- **No robustness row show Weakened**. Of the 13 robustness rows with a fixed threshold, 12 read Inconclusive. The unweighted row reads Held Δ = +0.009, interval [−0.170, 0.186]).
- **Design B corroboration**. The long-difference model of Autor et al. (2020) also finds that exposed counties moved more toward Republicans from 2000 to 2024 than similar counties.

![Event study of the trade gradient, 1992–2024](03_analysis/figures/event_study.png)

### Trade gradient by election (primary model)

| Election | 1992 | 1996 | 2000 | 2004 | 2008 | 2012 | 2016 | 2020 | 2024 |
|---|---|---|---|---|---|---|---|---|---|
| β(t) | −0.548 | −0.110 | 0 (base) | −0.433 | 0.127 | 0.060 | 0.285 | 0.716 | 0.497 |
| State-clustered SE | 0.324 | 0.177 | | 0.223 | 0.444 | 0.411 | 0.438 | 0.544 | 0.586 |

The years 1992 and 1996 are placebo years. They come before the trade shock, so their true values should be near zero.

### Cautions

- The intervals for β(2020) and β(2024) both have zero. The model without education and Hispanic-share slopes gives a larger β(2024) of 1.62 (bootstrap *p* = 0.075). The slopes give an explanation for much of the level of the trade gradient, but do not say much about the change. Δ is -0.219 with the slopes and -0.154 without them. The gap between the two models grew from 2004 to 2016.

## Background

## Key terms

- **County-level data**. Each row of the data is one county (or small group of counties) in one presidential election. Nothing here says or has the ability to say anything about individual voters. County data can show where votes moved from and to, but not why voters changed their mind.
- **Trade Exposure**. For each county, a number from Autor, Dorn, Hanson, and Majlesi (2020) measuring how much its local industries competed with Chinese imports between 2000 and 2008. A county effected by import, like one that contains lots of factories, scores very high. A college town may not score very high. I standardize it so that "1 SD" means one typical sized step up in exposure.
- **β (beta)**. This is the slope and is the main unit of measurement. It answers: for each election how much more Republican did a high exposure county swing, compared to a lower exposed county, per 1 SD of exposure, measured relative to the year 2000? This is expressed in percentage points of vote share.
- **Δ (delta)**. Delta is the change in β between two elections. The primary test is `Δ = β(2024) - β(2020)`. If Δ is about zero, the pattern held. IF Δ is clearly negative, it faded, and vise versa if it grew.
- **Why Δ and not β(2024)**? Testing the level of β(2024) would need a very large effect to detect. Testing the change is much more sensitive, because the same counties appear in both years and much of the noise cancels out.
- **IV**. Places that lost factories may differ in other ways. Following Autor et al., exposure is predicted (instrumented) with Chinese import growth into other rich countries, which is unlikely to be driven by US local politics. This is what allows this project to use trade exposure not just correlationally. This is still a conditional claim however.
- **Fixed effects**. These are statistical adjustments that compare like with like. Unit fixed effects mean each county is compared with itself over time. Division by year fixed effects means counties are only compared with other counties in the same Census division in the same election, so a regional wave doesn't muddy trade effect.
- **Controls**. County characteristics measured at the 2000 baseline (poverty, income, density, education, race and ethnicity, age). Baseline values are used because the trade shock itself changed things like poverty and population, which would muddy post measurements.
- **Standard errors, intervals, and p-values**. The confidence interval is the range of values the data can't rule out, and the p-value says how surprising the estimate would be if the true effect were zero.
- **State clustering and the wild cluster bootstrap**. Counties in the same state are not independent, so errors are grouped by state (49 groups: 48 states plus DC). With only 49 groups, the usual formulas would be far too optimistic. A wild cluster bootstrap re-runs the analysis 9,999 times with randomly flipped state-level noise to get more accurate intervals. This is the main inference method, and the standard analytical formulas are reported next to it.
- **Minimum detectable effect (MDE)**. The smalledst true effect of this study would catch about 80% of the time. It is used to tell whether a null result means "nothing happened" or just "this data is inconclusive."

## Fixed results and power analysis

## Robustness

## Design B: long differences

## Expectations

All based on the 95% bootstrap interval for Δ. The threshold is `-0.358`, which is half of β(2020) (`0.716`).
- **Weakened**: the whole interval is below zero and Δ is at least 0.358 points below zero (i.e. the pattern shrank by at least half).
- **Held**: the interval's lower end is above -0.358. The data rules out a loss of half the 2020 pattern.
- **Inconclusive**: Typically Δ isn't clearly negative, but the interval is too wide to rule out a drop.
An earlier fourth outcome, "Absorbed" (the pattern is explained away by education and Hispanic population shares), was dropped, because its conditions already hold in the 2020 data. It is reported as an interpretation row instead.

With 49 state clusters, the study can reliably detect a change of about 0.68 points per SD, and a level of about 1.77 points per SD. If the pattern held exactly (Δ = 0), the most likely outcome is "Inconclusive" (roughly 66% likely). The strict threshold was chosen because a looser one would produce "Held" more often but would also mislabel a halving as "Held" about 30% of the time. Details follow in the pre-spec.

## Repository layout

```
README.md         this file
prespec.md        the pre-specification, committed before 2024 estimates
00_admin/         QA logs for each stage (qa_stage*.txt)
01_raw/<source>/  raw downloads (not in git). Each folder has a README.md with the source, version, and date.
02_intermediate/  cleaned files of each source: returns, covariates, exposure, unit crosswalk
03_analysis/      analysis panels, model outputs (CSV and RDS), run logs (run_all/), and figures (figures/)
scripts/          R scripts
```

### Scripts

## Reproduction

## Data sources

## Limitations

## Author 

Symbol Legend
Δ β
