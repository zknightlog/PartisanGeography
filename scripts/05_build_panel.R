library(dplyr)
library(tidyr)
library(readr)
library(tibble)
library(here)

out_dir <- here("02_intermediate")

paths <- list(
	returns  = here("02_intermediate", "returns_unit_year.rds"),
	covs_main  = here("02_intermediate", "covariates_main.rds"),
	covs_partI = here("02_intermediate", "covariates_partI.rds"),
	exposure   = here("02_intermediate", "exposure_unit.rds"),
	out_dir   = out_dir,
	qa_log    = here("00_admin", "qa_stage4.txt")
)


years_main <- c(2000L, 2004L, 2008L, 2012L, 2016L, 2020L, 2024L)
years_partI <- c(2000L, 2004L, 2008L, 2012L, 2016L, 2020L)
base_year <- 2000L

returns_cols <- c("fips_unit", "year", "dem", "rep", "two_party", "mit_totalvotes",
                  "r_share", "d_share", "r_margin", "d_r_share", "nat_r_share",
                  "resid_swing")

covariate_cols <- c("fips_unit", "year", "state_po",
                    "poverty_rate", "median_income", "log_median_income",
                    "population", "log_pop", "pop_density", "log_density",
                    "college_share", "grad_share", "pct_nh_white", "pct_black",
                    "pct_hispanic", "median_age", "ct_carried",
                    "z_poverty_rate", "z_log_median_income", "z_log_pop",
                    "z_log_density", "z_college_share", "z_grad_share",
                    "z_pct_nh_white", "z_pct_black", "z_pct_hispanic", "z_median_age")

exposure_cols <- c("fips_unit", "state_po", "czone", "exposure", "instrument",
                   "manuf_share", "votes_2000", "has_exposure", "missing_reason",
                   "z_exposure", "z_instrument", "z_manuf_share")

core_covariates <- c("poverty_rate", "log_median_income", "log_pop", "log_density",
                     "college_share", "grad_share", "pct_nh_white", "pct_black",
                     "pct_hispanic", "median_age")

start_qa_log <- function(path) {
	write_lines(c("Stage 5 QA log",
				  paste0("Run:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))), path)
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

check_unique_key <- function(df, key, label) {
	n_dup <- df |>
		count(across(all_of(key))) |>
		filter(n > 1) |>
		nrow()
	if (n_dup > 0) stop(label, ": ", n_dup, " duplicate rows for key: ", paste(key, collapse = ", "))
	invisible(df)
}


load_returns <- function(path) {
	readRDS(path) |>
		filter(in_sample == 1) |>
		mutate(year = as.integer(year)) |>
		select(all_of(returns_cols))
}

load_covariates <- function(path) {
	readRDS(path) |>
		mutate(year = as.integer(year)) |>
		select(all_of(covariate_cols))
}

load_exposure <- function(path) {
	readRDS(path) |>
		select(all_of(exposure_cols))
}


check_inputs <- function(returns, covs, expo) {
	check_unique_key(returns, c("fips_unit", "year"), "returns")
	check_unique_key(covs, 	  c("fips_unit", "year"), "covariates")
	check_unique_key(expo, 		"fips_unit", 		  "exposure")

	log_qa("1. Input sizes",
			tibble(file  = c("returns (in sample)", "covariates", "exposure"),
				rows  = c(nrow(returns), nrow(covs), nrow(expo)),
				units = c(n_distinct(returns$fips_unit),
						  n_distinct(covs$fips_unit),
						  n_distinct(expo$fips_unit)),
				years = c(n_distinct(returns$year),
						  n_distinct(covs$year), NA)))

	log_qa("1. Units missing from a file (all should be 0)",
        tibble(in_expo_not_covs    = nrow(anti_join(expo, covs, join_by(fips_unit))),
			   in_covs_not_expo    = nrow(anti_join(distinct(covs, fips_unit), expo, join_by(fips_unit))),
               in_expo_not_returns = nrow(anti_join(expo, returns, join_by(fips_unit))),
               in_returns_not_expo = nrow(anti_join(distinct(returns, fips_unit), expo, join_by(fips_unit)))))

	log_qa("1. State code discreps., covariates vs exposure (should be 0)",
        covs |>
        	distinct(fips_unit, state_po) |>
    		inner_join(select(expo, fips_unit, state_expo = state_po), join_by(fips_unit)) |>
        	summarize(disagree = sum(state_po != state_expo)))
}



Build_frame <- function(expo, years) {
	expand_grid(fips_unit = expo$fips_unit, year = years)
}

make_baseline <- function(covs) {
	covs |>
		filter(year == base_year) |>
		select(fips_unit,
			college_share_2000 	   = college_share,
        	grad_share_2000    	   = grad_share,
        	pct_hispanic_2000  	   = pct_hispanic,
        	pct_nh_white_2000	   = pct_nh_white) |>
		mutate(majority_white_2000 = as.integer(pct_nh_white_2000 > 50))
}


add_year_interactions <- function(panel, var, prefix, years) {
	for (y in setdiff(years, base_year)) {
		panel[[paste0(prefix, "_x", y)]] <- panel[[var]] * (panel$year == y)
	}
	panel
}

add_flags <- function(panel) {
	panel |>
		mutate(
			has_votes = as.integer(!is.na(r_share)),
			has_covariates = as.integer(if_all(all_of(core_covariates), \(x) !is.na(x))),
			complete = as.integer(has_votes == 1 $ has_covariates == 1 & has_exposure == 1)
			)
}

build_panel <- function(returns, covs, expo, years) {
	frame <- build_frame(expo, years)

	panel <- frame |>
		left_join(select(expo, -state_po), join_by(fips_unit)) |>
		left_join(filter(covs, year %in% years), join_by(fips_unit, year)) |>
		left_join(filter(returns, year %in% years), join_by(fips_unit, year)) |>
		left_join(make_baseline(covs), join_by(fips_unit)) |>
		add_year_interactions("z_exposure", "expo", years) |>
		add_year_interactions("z_instrument", "inst", years) |>
		add_flags() |>
		relocate(fips_unit, state_po, year, czone) |>
		arrange(fips_unit, year)

	if (nrow(panel) != nrow(frame)) stop("Join changed the row count: ", nrow(panel), " vs ", nrow(frame))
	check_unique_key(panel, c("fips_unit", "year"), "panel")
	panel
}