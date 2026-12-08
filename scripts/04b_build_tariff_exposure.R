library(dplyr)
library(readr)
library(haven)
library(tibble)
library(here)

out_dir <- here("02_intermediate")

path <- list(
	bbc = here("01_raw", "blanchard_bown_chor", "jie_2024", "extracted", "Replication", "Data","workfile_Jan24.dta"),
	crosswalk = here("02_intermediate", "geo_unit_crosswalk.csv"),
	leads = file.path(out_dir, "panel_leads.rds"),
	out_dir = out_dir,
	wa_log= file.path(out_dir, "qa_stage4b.txt")
)

bbc_vars <- c(tariff_us = "cty_usa3_TS_na_et2",
				tariff_retal = "cty_retal3_TS_et2",
				mfp = "cty_MFPest_pop_tot")

measures <- names(bbc_vars)

