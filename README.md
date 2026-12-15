# Research Project II: PartisanGeography working repository

*Did the relationship between local Chinese import exposure and Republican presidential vote share persist in 2024, once national swing, educational composition, and demographic change are held constant?* 

Set up November 20th, 2026. 

```
00_admin/         QA logs and prespec
01_raw/<source>/  raw data, each with a README for download details
02_intermediate/  script-cleaned single-source files and covariates
03_analysis/      the county-by-election panel and model outputs
scripts/          numbered scripts, all in R (tidyverse for data build, fixest for estimation)
```

## Explanation of key ideas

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

# Expectations

All based on the 95% bootstrap interval for Δ. The threshold is `-0.358`, which is half of β(2020) (`0.716`).
- **Weakened**: the whole interval is below zero and Δ is at least 0.358 points below zero (i.e. the pattern shrank by at least half).
- **Held**: the interval's lower end is above -0.358. The data rules out a loss of half the 2020 pattern.
- **Inconclusive**: Typically Δ isn't clearly negative, but the interval is too wide to rule out a drop.
An earlier fourth outcome, "Absorbed" (the pattern is explained away by education and Hispanic population shares), was dropped, because its conditions already hold in the 2020 data. It is reported as an interpretation row instead.

With 49 state clusters, the study can reliably detect a change of about 0.68 points per SD, and a level of about 1.77 points per SD. If the pattern held exactly (Δ = 0), the most likely outcome is "Inconclusive" (roughly 66% likely). The strict threshold was chosen because a looser one would produce "Held" more often but would also mislabel a halving as "Held" about 30% of the time. Details follow in the pre-spec.

```
script list, data sources list, reproduction steps, to follow. Also a complete README to replace the pre-spec.
```

# Pre-Spec

## 1. What is already established

- **Part I replicated** (−0.890 in Democratic share, so +0.890 in Republican share). The bridge to Part 2 units, outcome and year mapping, with the vote fixes, gives +0.894 in $1,000 units (+0.722 per SD). State-clustered p = 0.27.
- **Autor et al. (2020) Table 5 replicated** (including the bivariate 2SLS 2000–2008 estimate of 1.541 and the full-control 2000–2016 estimate of 1.708).
- **Vote data corrected**: New York 2004 and 2012 fusion lines, 25 county-years settled by certified FEC state totals, and one missing county (Clifton Forge VA, 2000).
- **Inference:** with 49 state clusters, the wild cluster bootstrap p-value runs far above the analytic one (Part I reduced form: 0.285 analytic, 0.411 bootstrap; the primary model's 2016 through 2020 change: 0.032 analytic, 0.093 bootstrap).
- **Primary model, 2000–2020** (from the design comparison, `qa_stage7a.txt`; points of R share per SD of exposure, state-clustered SEs):

  | Term | 1992 | 1996 | 2000 | 2004 | 2008 | 2012 | 2016 | 2020 |
  |---|---|---|---|---|---|---|---|---|
  | β(t) | −0.548 | −0.110 | 0 (base) | −0.433 | 0.127 | 0.060 | 0.285 | **0.716** |
  | SE | 0.324 | 0.177 | | 0.223 | 0.444 | 0.411 | 0.438 | 0.543 |

  Joint test of the two leads: p = 0.23. These 2000–2020 coefficients have been seen, are not part of this test, amd will not change when 2024 is added. In this design each β(t) equals a cross-sectional regression of y(t) − y(2000).

## 2. Primary model

**Outcome:** Republican two-party share, `r_share = 100 × R / (R + D)`.

**Sample:** 3,079 analysis units (3,084 minus Hawaii's 4 counties and Broomfield CO, which have no exposure), elections 1992–2024, base year 2000. Votes: Algara and Amlani for 1992 and 1996; MIT with some fixes for 2000–2024.

**Specification:** an IV event study. Exposure by year (`expo_x1992` … `expo_x2024`, exposure per unweighted SD, decision 25) is instrumented by instrument by year (`inst_x…`). Unit fixed effects plus Census division by year fixed effects. 2000 baseline controls by year: poverty rate, log median income, log density, college share, graduate share, non-Hispanic white, Black, Hispanic, median age.

**Weights:** 2000 presidential votes (`votes_2000`, from Autor et al.).

**Inference:** This design analyzes 49 state clusters, in which, β(t) − β(s) equals the IV regression of the swing y(t) − y(s) on exposure (instrumented), the baseline controls and division dummies, with the same weights (`qa_stage7b.txt`: equal to the panel estimate on every testt). The p-values and 95% intervals come from a WCR bootstrap of the reduced form (swing on instrument, controls and division dummies, weighted `lm()`). Webb weights, B = 9,999, seed 20261204 set with both `set.seed()` and `dqrng::dqset.seed()`, `fwildclusterboot` 0.14.3. The interval for the IV estimate is the reduced-form interval divided by the first stage coefficient (0.734 on 2000–2020 data). The first stage is the same for every swing because it does not involve votes. This treats the first stage as known (state-clustered F ≈ 150). Due to this approximation, near -0.358, this could move the interval bound by about 0.03. Analytic state-clustered SEs and intervals are given alongside.

**Robustness rows** (row 3, Part I's time varying controls; row 8, pooled post period models) cannot be written as one swing regression per unit, so their bootstrap follows 06c. `fwildclusterboot` cannot read fixest fixed effect models, so the reduced form's variabless are demeaned with `fixest::demean()` and the bootstrap runs on `lm()` without an intercept. This should give the same coefficient as the fixest modl. For these rows, the demeaning uses the row's own fixed effects, that being unit and division by year, and the 200 vote weights, and the `lm()` uses the same weights. 06c checked this on unweighted and with unit and year effect, so the 08 scripts check again that the `lm()` coefficient equals the fixest coefficient. Two way state and commuting zone clustering is analytic only.

**First-stage strength:** the cross-sectional first stage (exposure on instrument, controls and division dummies, weighted), with the state-clustered Wald F next to the iid F.

## 3. Estimands

1. **Primary: Δ = β(2024) − β(2020)**, the change in the trade gradient from 2020 to 2024. In this design, Δ equals the slope from regressing each unit's 2020 to 2024 swing (or residual swing; the national change is mostly absorbed) on exposure with the same controls and weights. Checked on 2016 through 2020: 0.4304909 both ways. Here are the possible outcomes: held = 0, growing = positive, fading = negative.
2. **Secondary: β(2024)**, the level of the 2024 gradient relative to 2000.
3. **Reference level L = β(2020) = 0.716** (primary model, already estimated). "Half the 2020 gradient" means 0.358. This is the updated scope of the original propspectus' undefined "2016 to 2020 level".
4. **"No education or Hispanic slopes" model:** the primary model without the `base_college_share`, `base_grad_share` and `base_pct_hispanic` by year terms. The reason for the slopeless model is to show the trade estimate without them. It is used only for the interpretation row in Section 4.

## 4. Decisions while analyzing data

All intervals are 95% WCR bootstrap intervals for Δ from the primary model, in points of Republican vote share per SD of exposure (Section 2). The threshold is L/2 = 0.358.

1. **Weakened.** The interval for Δ lies entirely below 0 and Δ ≤ −0.358: the gradient fell, and by at least half of its 2020 size.
2. **Held.** The lower bound of the interval for Δ is above −0.358: the data rules out a loss of half of the 2020 gradient. Could also be "held and grew" if the lower bound is also above 0.
3. **Inconclusive.** Neither. Typically Δ is not clearly negative, but the interval is too wide to rule out a loss of half the gradient.

**Absorbed is removed as possibility** The scope's Absorbed outcome compared β(2024) with and without the education and Hispanic slopes. In 2000–2020 data its conditions already hold in 2020: the no-slopes β(2020) is 1.773 (WCR p = 0.050), the primary β(2020) is 0.716 (WCR p = 0.258), and their ratio is 0.40. This was checked first, and it would be mostly absorbed in 2024. The primary model already contains the education and Hispanic slopes, so its Δ is already net of them. Instead, an interpretation row will be reported with the result: Δ and β(2024) from the primary and the no-slopes models, with WCR intervals, and the difference of the two Δ values. For reference, 2016 trhough 2020: Δ = 0.430 (primary) and 0.488 (no-slopes). The slopes account for the level gap built up from 2004 to 2016, not for the 2016 through 2020 change.

**Reported with the result** β(2024) and its interval; the 1992 and 1996 leads, with individual WCR p-values and the analytic state-clustered joint Wald test (2000–2020 values: WCR p = 0.19 and 0.55; joint p = 0.23; a joint rejection at 0.10 is stated as a threat to the design); the first-stage F; the 2012 vs 2008 comparison (already seen in 2000–2020 data: β(2012) − β(2008) = −0.07 in the primary model, so it is reported as descriptive, not as a test).

## 5. Power and the likely outcome

- **Stand-in for the 2020 through 2024 interval** (2024 untested as of Dec. 4): the 2016 through 2020 change in the primary model (`qa_stage7b.txt`). Δ = 0.430; analytic SE 0.195, state-clustered interval [0.049, 0.812], p = 0.032; WCR interval [−0.057, 0.890], p = 0.093. The WCR half-width is 0.473, 1.24 times the analytic one.
- **Minimum detectable effects** (80% power, 5% two-sided, WCR width): 2.80 × 0.473 / 1.96 = 0.68 points per SD for the change, and 2.80 × 1.239 / 1.96 = 1.77 for the level β(2024). The level MDE is more than twice the 2020 estimate, so a level-only test would most likly be inconclusive. This is why Δ is the primary.
- **What the effects can show** (normal approximation, `rule_probabilities.csv`):

  | True Δ | Weakened | Held (of which "held and grew") | Inconclusive |
  |---|---|---|---|
  | +0.358 (grew by half) | 0% | 84% (32%) | 16% |
  | 0 (held exactly) | 2.5% | 32% (2.5%) | 66% |
  | −0.358 (lost half) | 32% | 2.5% | 66% |
  | −0.716 (lost all) | 84% | 0% | 16% |

- **Most likely outcome.** Held needs an estimate of Δ above about +0.12; Weakened needs one below about −0.47. If the gradient held exactly, the most likely result is Inconclusive (about 2:3).
- **Threshold.** A looser Held threshold (ruling out losing all of the 2020 gradient: a lower bound above −0.716) would make Held likely when the real Δ is 0, but it would also make a halving show as "Held" about 30% of the time. The stricter threshold will be used to avoid this.

## 6. Design B: long differences (Autor et al.)

- Already replicated: their Table 5.
- **Extension** the same two specifications, column 2 (bivariate 2SLS) and column 6 (full controls: industry, 1992 and 1996 votes, division dummies, demographics), on their 3,107 counties, weights `totvote_2000pres`, commuting-zone clusters, with the dependent variable R share 2024 − R share 2000. The 2024 votes come from the fixed MIT returns, mapped to their county codes. Their `shnr_pres` variables match stage 6 outcome (correlation 0.99999 with this project's `r_share` in 2000 and 2016).
- **Reading:** the 2000 through 2024 coefficient is compared with the 2000through 2016 coefficient on the same votes. This aligns with the design A result.

## 7. Robustness

Additional tests to check for robustness
1. Unweighted.
2. (a) Year fixed effects only; (b) state by year fixed effects.
3. Part I's time-varying controls instead of baseline by year (2000–2024, without leads; Connecticut 2024 uses the carried-forward values, `ct_carried`).
4. (a) Clustering by commuting zone; (b) two-way by state and commuting zone (137 of 722 commuting zones cross state lines).
5. Without Connecticut.
6. (a) Raw MIT votes (b) Algara and Amlani votes for 2000–2020.
7. (a) Split by 2000 majority non-Hispanic white vs (b) majority-minority units. Autor et al. apply this split to House and donor outcomes, not presidential votes, so this is an extension to their work.
8. Pooled post-period models (Part I's form) with break years 2008 and 2012. A 2010 break cannot be told apart from 2012 in presidential data.
9. Baseline set without graduate share.
10. (see addendum)

## 8. Limitations in advance

- 2016, 2020 and 2024 all have Trump on the ballot. County data lacks the ability to separate a realignment from a Trump-specific effect.
- No PNTR robustness check available due to the inability to port the Stata build.
- Bootstrap inference is used with the 49 clusters, and the power is limited.
- Autor et al. does not contain tariff exposure data due to being a working paper. This will be substituted with another paper and data by Blanchard, Bown, and Chor.  
- Blanchard, Bown, and Chor data only covers tariffs in force by October 2018, and not the 2019 ones.

## 9. Procedure after prespec commit

1. Exploratory analysis of Tariff exposure by Blanchard, Bown and Chor. If their data is suitable, this will be applied as additional robustness checks and will be added to design B as a tariff column.
2. Two more scripts will be created, 04b and 07c for building tariff exposure and robustness check respectively.
3. Continuation of data analysis past 07c: 08a will estimate the trade gradient through 2020 and use it to predict 2024 swing. Then 08b will add `panel_leads` and estimate the baseline-by-year IV event study with division by year fixed effects, weighted. Δ = β(2024) - β(2020) and its wild-clustered bootstrap interval will be computed, with β(2024) given as the secondary result.
4. After the results are interpreted a write-up will be written and submitted alongside the packaged repository for replication.

## 10. Addendum (December 7, 2026): tariff exposure

Data: Blanchard, Bown, and Chor (2024), JIE replication file (`workfile_Jan24.dta`). It reproduces their Table 1 Panel C. Measures US Tariff Shock less autos, retalitory tariff shock, and estimated 2018 MFP farm payments. All three are in $1,000 per person aged 15-64, combined into units with `pop1564_16` weights and standardized over the sample units. Coverage is 3,078 of 3,079 units (DC has no measure).
- Robustness row 10: (a) the primary model on the tariff sample (b) plus US by year and Retalitory by year. Reported: Δ and β(2024) with WCR intecals, the tariff coefficients, and the Section 4 bucket under this model next to the primary bucket. Variant: (c) the same model plus MFP by year.
- 2000-2020 check (`qa_stage7c.txt`): β(2020) goes from 0.739 to 0.764, and the 2016 through 2020 change from 0.431 to 0.362 (WCR p from 0.092 to 0.168). In the placebos, the US measure is clean before 2018, but the retaliation and MFP measures track older trendss. Their coeficients are therefore treated as controls rather than tariff effects.
- Design B tariff colum: column 6 plust he US and Retalitory shocks on 3,106 counties (Miami-Dade recoded from 12086 to 12025 and DC dropped). for 2000 to 2016 and 2000 to 2024.
- The tariffs partly responded to the same industrial decline, so this row may absorb part of the trade effect. For ths reason this additional data is used for a sensitivity and robustness check and not for the primary model. 


Symbol Legend
Δ β
