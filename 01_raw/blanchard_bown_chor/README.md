# blanchard_bown_chor

Source: Emily J. Blanchard, Chad P. Bown and Davin Chor, "Did Trump's Trade War Impact the 2018 Election?", Journal of International Economics (2024); NBER Working Paper 26434 (November 2019, revised January 2024).

File(s):
- Main file: `Replication/Data/workfile_Jan24.dta`.
- `w26434.pdf`: the NBER working paper, revised January 2024, https://www.nber.org/papers/w26434.pdf (definitions: Section 2.2, equations 1-2; Table 1).
- `Replication_BBC_15Oct19.zip` the earlier NBER data appendix, https://data.nber.org/data-appendix/w26434/ (file dated 2019-11-12)

Downloaded on: 2026-12-04

Variables used (from `workfile_Jan24.dta`,  2016 FIPS):
- `cty_usa3_TS_na_et2`: US Tariff Shock, new US import tariffs in force by October 2018 (Sections 201, 232, 301), less autos; $1,000 per person aged 15-64.
- `cty_retal3_TS_et2`: Retaliatory Tariff Shock (China, Canada, Mexico, EU), in force by October 2018; same units.
- `cty_MFPest_pop_tot`: estimated 2018 Market Facilitation Program payments per worker ($1,000).
- `pop1564_16`: population aged 15-64, 2016 (the measures' denominator; used to combine counties into analysis units).