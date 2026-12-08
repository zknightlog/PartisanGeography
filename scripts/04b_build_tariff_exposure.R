library(dplyr)
library(readr)
library(haven)
library(tibble)
library(here)

out_dir <- here("03_analysis")

paths <- list(
	bbc = here("01_raw", "blanchard_bown_chor", "jie_2024", "extracted", "Replication", "Data", "workfile_Jan24.dta"),
	crosswalk = here("02_intermediate", "geo_unit_crosswalk.csv"),
	leads = file.path(out_dir, "panel_leads.rds"),
	out_dir = out_dir,
	qa_log= here("00_admin", "qa_stage4b.txt")
)

bbc_vars <- c(tariff_us = "cty_usa3_TS_na_et2",
				tariff_retal = "cty_retal3_TS_et2",
				mfp = "cty_MFPest_pop_tot")

measures <- names(bbc_vars)

extra_unit_codes <- tribble(
	~fips, ~unit,
	"12025", "12086",
	"46113", "46102"
)

# pres share bin, page 6
panel_c_targets <- tribble(
	~bin, 			~tariff_us, ~tariff_retal, 	~mfp,
	"(-Inf,0.4]", 	0.134, 		0.092, 			0.108,
	"(0.4,0.5]", 	0.190, 		0.125, 			0.127,
	"(0.5,0.6]", 	0.248, 		0.173, 			0.205,
	"(0.6, Inf]", 	0.236, 		0.216, 			0.537,
)


start_qa_log <- function(path) {
	write_lines(c("Stage 4b QA log (tariff exposure, Blanchard, Bown and Chor 2024)",
			paste("Run:", format(Sys.time(), "%Y-%m-%d %H:%M"))), path)
}

log_qa <- function(title, x = NULL, path = paths$qa_log) {
	if (is.null(x)) {
		body <- character()
	} else if (is.character(x)) {
		body <- x
	} else {
		body <- capture.output(print(as_tibble(x), n = Inf, width = Inf))
	}
	write_lines(c("", paste("##", title), body), path, append = TRUE)
	message("QA: ", title)
	invisible(x)
}

# remove alaska fips and rename to tariff us retal, mfp
load_bbc <- function(path) {
	read_dta(path) |>
		zap_labels() |>
		filter(fips != "", substr(fips, 1, 2) != "02") |>
		select(fips, pop1564_16, all_of(bbc_vars), vote2016pres_rep_2party, votechangehouse_rep_2party)
}

# from panel c checks right vars and vintage
check_panel_c <- function(bbc) {
	bbc |>
		filter(!is.na(votechangehouse_rep_2party)) |>
		mutate(bin = as.character(cut(vote2016pres_rep_2party, c(-Inf, 0.4, 0.5, 0.6, Inf)))) |>
		summarize(n = n(), across(all_of(measures), \(x) round(mean(x), 3)), .by = bin) |>
		left_join(panel_c_targets, join_by(bin), suffix = c("", "_target")) |>
		arrange(bin)
}


zscore <- function(x) (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)

to_units <- function(bbc, crosswalk_path) {
	lookup <- read_csv(crosswalk_path, col_types = cols(.default = col_character())) |>
		select(fips, unit) |>
		bind_rows(extra_unit_codes)
	bbc |>
		left_join(lookup, join_by(fips)) |>
		mutate(fips_unit = coalesce(unit, fips)) |>
		summarize(n_counties = n(),
				across(all_of(measures), \(x) weighted.mean(x, pop1564_16, na.rm = TRUE)),
				pop1564_16 = sum(pop1564_16, na.rm = TRUE),
				.by = fips_unit)
}


sample_units <- function(path) {
	readRDS(path) |>
		filter(year == 2000, complete == 1) |>
		select(fips_unit, state_po, z_exposure, manuf_share)
}


build_tariff_unit <- function(units, tariff) {
	units |>
		left_join(tariff, join_by(fips_unit)) |>
		mutate(has_tariff = as.integer(if_all(all_of(measures), \(x) !is.na(x))),
				z_tariff_us = zscore(tariff_us),
				z_tariff_retal = zscore(tariff_retal),
				z_mfp = zscore(mfp)) |>
		select(fips_unit, state_po, n_counties, pop1564_16, all_of(measures),
				z_tariff_us, z_tariff_retal, z_mfp, has_tariff)
}


start_qa_log(paths$qa_log)

bbc <- load_bbc(paths$bbc)
stopifnot("One row per county" = anyDuplicated(bbc$fips) == 0)

log_qa("1. BBC county file (empty fips and Alaska dropped)",
		tibble(counties = nrow(bbc), states = n_distinct(substr(bbc$fips, 1, 2)),
		missing_any_measure = sum(!complete.cases(bbc[measures]))))

panel_c <- check_panel_c(bbc)
log_qa("2. Check against BBC (2024) Table 1 Panel C (means by 2016 Republican presidential share bin)", panel_c)
stopifnot("Panel C reproduced to 3 decimals" =
			all(abs(panel_c$tariff_us - panel_c$tariff_us_target) < 0.0015,
				abs(panel_c$tariff_retal - panel_c$tariff_retal_target) < 0.0015,
				abs(panel_c$mfp - panel_c$mfp_target) < 0.0015))

tariff_units <- to_units(bbc, paths$crosswalk)
units <- sample_units(paths$leads)
tariff_unit <- build_tariff_unit(units, tariff_units)

log_qa("3. Coverage of the 3,079 sample units",
	tibble(units = nrow(tariff_unit), with_tariff = sum(tariff_unit$has_tariff),
			combination_units = sum(tariff_unit$n_counties > 1, na.rm = TRUE)))
log_qa("3b. Sample units without a tariff measure", tariff_unit |>
	 filter(has_tariff == 0) |> select(fips_unit, state_po))

r3 <- function(x) round(x, 3)
log_qa("4. Unit-level summary ($1,000 per person aged 15-64; unweighted over sample units)",
	tibble(measure = measures,
			mean = r3(sapply(tariff_unit[measures], mean, na.rm = TRUE)),
			sd   = r3(sapply(tariff_unit[measures], sd,   na.rm = TRUE)),
			p50  = r3(sapply(tariff_unit[measures], median, na.rm = TRUE)),
			p90  = r3(sapply(tariff_unit[measures], quantile, 0.9, na.rm = TRUE))))
log_qa("5. Correlation with China-shock exposure and 2000 manufacturing share (sample units)",
	tibble(measure = measures,
			corr_z_exposure  = r3(sapply(measures, \(m) cor(tariff_unit[[m]], units$z_exposure,  use = "complete"))),
			corr_manuf_share = r3(sapply(measures, \(m) cor(tariff_unit[[m]], units$manuf_share, use = "complete")))))

write_rds(tariff_unit, file.path(paths$out_dir, "tariff_unit.rds"))
write_csv(tariff_unit, file.path(paths$out_dir, "tariff_unit.csv"))
message("Saved tariff_unit (", nrow(tariff_unit), " rows) to ", paths$out_dir)
