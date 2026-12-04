# =============================================================================
# 04_build_exposure.R
# Stage 4: trade exposure, instrument, manufacturing share and 2000 vote weights
#		   on the Stage 2 analysis units
# Inputs : Autor, Dorn, Hanson, and Majlesi (2020) county file, president_2000_2016.dta
# 		   Stage 2: returns_unit_year.rds, geo_unit_crosswalk.csv
# 		   Part 1 panel for check: panel_final.rds
# Outputs: scripts/02_intermediate/exposure_unit.{rds, csv}
# 		   scripts/02_intermediate/exposure_dictionary.csv
# 		   scripts/02_intermediate/qa_stage4.txt
# =============================================================================
library(dplyr)
library(tidyr)
library(readr)
library(haven)
library(stringr)
library(purrr)
library(tibble)
library(here)

# ---- vars and paths ----------------------------------------------------------
out_dir <- here("02_intermediate")

paths <- list(
  adh       = here("01_raw", "adh_2020_replication", "president_2000_2016.dta"),
  returns   = here("02_intermediate", "returns_unit_year.rds"),
  crosswalk = here("02_intermediate", "geo_unit_crosswalk.csv"),
  part1     = here("01_raw", "part1", "Code", "panel_final.rds"),
  out_dir   = out_dir,
  qa_log    = file.path(out_dir, "qa_stage4.txt")
)


adh_vars <- c(
  czone       = "czone",
  exposure    = "d_imp_usch_pd_0008",
  instrument  = "d_imp_otch_lag_pd_0008",
  manuf_share = "l_shind_manuf_cbp",
  votes_2000  = "totvote_2000pres"
)

extra_unit_codes <- tribble(
	~fips, ~unit, ~reason,
	"12025", "12086", "Dade County FL, old code (Miami-Dade)",
	"46113", "46102", "Shannon County SD, old code (Oglala Lakota)"
)
	

missing_reasons <- tribble(
	~state_po, ~fips_unit, ~reason,
	"HI", 		NA, 		"Hawaii not in the Autor et al. county file",
	"CO", 		"08014", 	"Broomfield CO created 2001; not in the Autor et al. county file"
)


z_vars <- c("exposure", "instrument", "manuf_share")


start_qa_log <- function(path) {
	write_lines(c("Stage 4 QA log", paste("Run:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))), path)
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


weighted_mean <- function(x, w) {
  ok <- !is.na(x) & !is.na(w)
  if (!any(ok)) return(NA_real_)
  sum(x[ok] * w[ok]) / sum(w[ok])
  }


zscore <- function(x) (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)


make_unit_lookup <- function(crosswalk_path, extra) {
	read_csv(crosswalk_path, col_types = cols(.default = col_character())) |>
		select(fips, unit) |>
		bind_rows(select(extra, fips, unit))
}


add_unit <- function(df, lookup) {
	df |>
		left_join(lookup, join_by(fips)) |>
		mutate(fips_unit = coalesce(unit, fips)) |>
		select(-unit)
}


read_adh <- function(path) {
	  read_dta(path) |>
		zap_labels() |>
		transmute(fips = str_pad(as.integer(city_fips), 5, pad = "0"),
				  !!!sym(adh_vars))
}


check_adh <- function(adh) {
  log_qa("1. Autor et al. file: rows, duplicates, missing values",
		 tibble(rows	  = nrow(adh),
				dup_fips  = sum(duplicated(adh$fips)),
				n_czones  = n_distinct(adh$czone),
				!!!map(adh[names(adh_vars)], \(x) sum(is.na(x)))))


log_qa("1. Largest within_commuting-zone SD (0 = constant within CZ)",
		 adh |>
			summarize(across(all_of(z_vars), sd), .by = czone) |>
			summarize(across(all_of(z_vars), \(x) max(x, na.rm = TRUE))))
}




adh_to_units <- function(adh, lookup) {
	adh |>
		add_unit(lookup) |>
		summarize(
			n_counties = n(),
			n_czones   = n_distinct(czone),
			czone      = czone[which.max(votes_2000)],
			across(c(exposure, instrument, manuf_share), \(x) weighted_mean(x, votes_2000)),
			votes_2000 = sum(votes_2000),
			.by = fips_unit
	)
}


load_sample_units <- function(path) {
	readRDS(path) |>
		filter(in_sample == 1) |>
		distinct(fips_unit, state_po)
}


attach_exposure <- function(units, adh_u, reasons) {
	units |>
		left_join(adh_u, join_by(fips_unit)) |>
		mutate(has_exposure = as.integer(!is.na(exposure))) |>
		left_join(filter(reasons, is.na(fips_unit)) |> select(state_po, reason_st = reason), 
			join_by(state_po)) |>
		left_join(filter(reasons, !is.na(fips_unit)) |> select(fips_unit, reason_unit = reason),
			join_by(fips_unit)) |>
		mutate(missing_reason = case_when(has_exposure == 1 ~ NA_character_, 
										  .default = coalesce(reason_unit, reason_st, "unknown"))) |>
		select(-reason_st, -reason_unit)
}



standardize_exposure <- function(expo) {
	scale_tbl <- expo |>
		filter(has_exposure == 1) |>
		summarize(across(all_of(z_vars), list(mean = mean, sd = sd))) |>
		pivot_longer(everything(), names_to = c("var", ".value"), names_sep = "_(?=[^_]+$)")


	list(
		data = expo |>
			mutate(across(all_of(z_vars), \(x) if_else(has_exposure == 1, x, NA_real_)),
				across(all_of(z_vars), zscore, .names = "z_{.col}")),
			scale = scale_tbl
		)
}

compare_votes <- function(expo, returns_path) {
	mit_2000 <- readRDS(returns_path) |>
		filter(year == 2000L, in_sample == 1) |>
		select(fips_unit, mit_totalvotes)
		
	both <- expo |>
		inner_join(mit_2000, join_by(fips_unit)) |>
		filter(!is.na(votes_2000)) |>
		mutate(ratio = votes_2000 / mit_totalvotes)

	list(
	summary = tibble(units 			  = nrow(both),
					 corr		 	  = round(cor(both$votes_2000, both$mit_totalvotes, 6),
					 ratio_p01 		  = round(quantile(both$ratio, 0.01), 4),
					 ratio_median 	  = round(median(both$ratio), 4),
					 ratio_p99 		  = round(quantile(both$ratio, 0.99), 4),
					 off_by_over_5pct = sum(abs(both$ratio - 1) > 0.05)),
	outliers = both |>
		filter(abs(ratio - 1) > 0.05) |>
		select(fips_unit, state_po, votes_2000, mit_totalvotes, ratio) |>
		arrange(desc(abs(ratio - 1)))
	)
}



compare_to_part1 <- function(expo, part1_path, lookup) {
	part1 <- readRDS(part1_path) |>
		suppressWarnings() |>
		as_tibble() |>
		filter(year == 2000) |>
		select(fips, part1_exposure = trade_shock, part1_instrument = trade_instrument,
				part1_manuf_share = manuf_share) |>
		add_unit(lookup) |>
		select(-fips) |>

	matched <- expo |>
		filter(has_exposure == 1, n_counties == 1) |>
		inner_join(part1, join_by(fips_unit))

	log_qa(paste0("5b. Single-county units with exposure: ",
				  sum(expo$has_exposure == 1 & expo$n_counties == 1, na.rm = TRUE),
				  "; matched in part1: ", nrow(matched)))

	map(z_vars, \(v) {
		a <- matched[[v]]
		b <- matched[[paste0("part1_", v)]]})