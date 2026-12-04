# part1

Archive of the Part I project ("Density and Division," 1992-2020) as it was handed over. Do not edit.

Still read directly by Part II:
- Code/panel_final.rds: Part I's final panel. Target for the replication smoke test (scripts/00) and the Stage 3 rebuild check.

Copied into Part II source folders on 2026-12-02 (byte-identical; the scripts read the copies):
- dataverse_files/ -> 01_raw/algara_amlani/
- Autor et al/president_2000_2016.dta -> 01_raw/adh_2020_replication/
- CAINC1/CAINC1__ALL_AREAS_1969_2024.csv (+ definition, footnotes) -> 01_raw/bea_cainc/
- 2020_Gaz_counties_national/ -> 01_raw/census_gazetteer/
- NHGIS/*/nhgis000{5,6,7}_ts_nominal_county.csv (+ B85 codebook) -> 01_raw/nhgis/
- SAIPE election years: already in 01_raw/saipe/ (identical)

Not copied (not used by Part II):
- CAINC30/ (population comes from CAINC1 line 2, which matches Part I exactly). Part I's paper cites CAINC30, but its import script (Code/CAINC30Import/cainc30Import.R) is empty and the Stage 3 rebuild matches Part I using CAINC1 alone, so CAINC30 did not feed Part I's models. Per the project author, CAINC30 was brought in as a substitute for an earlier dataset that had been discontinued. Note: the annotated bibliography says CAINC30 itself was discontinued, but BEA still publishes it (release of February 5, 2026, data through 2024), so that sentence needs correcting.
- CAINC1 per-state files; SAIPE non-election years
- CountyPoverty/ and Code/CountyPoverty/ (Part I's CSV conversions of SAIPE; duplicates of each other)
- NHGIS older extracts: EducationAttainment.csv (identical to nhgis0005), MedianAge.csv and RaceEthn.csv (older extracts, stop at 2020), CV4.txt and AR9.txt (their codebooks)
- 1993countyPoverty.jasp (JASP file); Code/*.R and result tables (Part I code and output, kept for reference)
