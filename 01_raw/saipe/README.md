# saipe

Source: U.S. Census Bureau, Small Area Income and Poverty Estimates (SAIPE), state and county files, https://www.census.gov/programs-surveys/saipe/data/datasets.html
File(s): est00all.dat, est04all.xls, est08all.xls, est12all.xls, est16all.xls, est20all.xls, est24all.xls (election years only)
Downloaded on: 2000-2020 for Part I (byte-identical to 01_raw/part1/SAIPE/, checked 2026-12-02); 2024 (released January 2026) from the Project upload.
Used by: scripts/03_build_covariates*.R (poverty rate, median household income; same year as the election)
Notes: Non-election years (1993-2020) are only in 01_raw/part1/SAIPE/. Connecticut 2024 uses SAIPE 2020 carried forward (decision 15); est21all.xls would be one year closer if wanted.
