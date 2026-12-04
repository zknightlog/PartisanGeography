# =============================================================================
# 05_build_panel.R
# Stage 5: 	assemble the unit-by-election panel (7 elections, 2000-2024), add
# 			exposure-by-year interactions (2000 = base), and write a data dictionary.
# Inputs: 	Stage 2: returns_unit_year.rds
# 			Stage 3: covariates_main.rds, covariates_partI.rds
# 			Stage 4: exposure_unit.rds
# Outputs: 	scripts/script_tests/script_test_output/panel_main.{rds,csv}
#			scripts/script_tests/script_test_output/panel_partI.{rds,csv}
#			scripts/script_tests/script_test_output/panel_dictionary.csv
#			scripts/script_tests/script_test_output/qa_stage5.txt
# Note:		No outcome-by-exposure numbers are computed here. The 2024 test is not
# 			looked at until the pre-specification memo (Stage 7) is committed.
# =============================================================================
library(dplyr)
library(tidyr)
library(readr)
library(tibble)
library(here)

# ---- vars and paths ----------------------------------------------------------

out_dir <- here("02_intermediate")

paths <- list(
	returns  	= here("02_intermediate", "returns_unit_year.rds"),
	covs_main  	= here("02_intermediate", "covariates_main.rds"),
	covs_part1 	= here("02_intermediate", "covariates_partI.rds"),
	exposure   	= here("02_intermediate", "exposure_unit.rds"),
	out_dir   	= out_dir,
	qa_log    	= here("00_admin", "qa_stage5.txt")
)


years_main <- c(2000L, 2004L, 2008L, 2012L, 2016L, 2020L, 2024L)
years_part1 <- c(2000L, 2004L, 2008L, 2012L, 2016L, 2020L)
base_year <- 2000L

# cols from each input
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

# part 1 + grad share
core_covariates <- c("poverty_rate", "log_median_income", "log_pop", "log_density",
                     "college_share", "grad_share", "pct_nh_white", "pct_black",
                     "pct_hispanic", "median_age")

# ---- Logs and helpers ----------------------------------------------------------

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

# check for multiplied rows
check_unique_key <- function(df, key, label) {
	n_dup <- df |>
		count(across(all_of(key))) |>
		filter(n > 1) |>
		nrow()
	if (n_dup > 0) stop(label, ": ", n_dup, " duplicate rows for key: ", paste(key, collapse = ", "))
	invisible(df)
}

# ---- Step 1: load the inputs -------------------------------------------------------

# store as int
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
				   rows  = c(nrow(returns), 
				   			 nrow(covs), 
							 nrow(expo)),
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

	log_qa("1. State code disagreements, covariates vs exposure (should be 0)",
        covs |>
        	distinct(fips_unit, state_po) |>
        	inner_join(select(expo, fips_unit, state_expo = state_po), join_by(fips_unit)) |>
        	summarize(disagree = sum(state_po != state_expo)))
}

# ---- Step 2: build the panel --------------------------------------------------------

# frame fix for missing years
build_frame <- function(expo, years) {
	expand_grid(fips_unit = expo$fips_unit, year = years)
}

# time invar 2000 values for hetero split/post period slope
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

# expo election dummies
add_year_interactions <- function(panel, var, prefix, years) {
	for (y in setdiff(years, base_year)) {
		panel[[paste0(prefix, "_x", y)]] <- panel[[var]] * (panel$year == y)
	}
	panel
}

add_flags <- function(panel) {
	panel |>
		mutate(
			has_votes 		= as.integer(!is.na(r_share)),
			has_covariates 	= as.integer(if_all(all_of(core_covariates), \(x) !is.na(x))),
			complete 		= as.integer(has_votes == 1 & has_covariates == 1 & has_exposure == 1)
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

	# can only add if key == key
	if (nrow(panel) != nrow(frame)) stop("Join changed the row count: ", nrow(panel), " vs ", nrow(frame))
	check_unique_key(panel, c("fips_unit", "year"), "panel")
	panel
}

# ---- Step 3: checks ------------------------------------------------------------------

coverage_by_year <- function(panel) {
	panel |>
		summarize(rows 			 = n(),
				  has_votes 	 = sum(has_votes),
				  has_covariates = sum(has_covariates),
				  has_exposure 	 = sum(has_exposure),
				  complete 		 = sum(complete),
				  .by 			 = year)
	
}

# incomplete explain
incomplete_rows <- function(panel) {
	panel |>
		filter(complete == 0) |>
		mutate(reason = case_when(
			has_exposure == 0 ~ paste("no exposure:", missing_reason),
			has_votes == 0 ~ "no returns this year",
			has_covariates == 0 ~ "missing core covariate",
			.default = "other"
		)) |>
		summarize(years = paste(year, collapse = " "), .by = c(fips_unit, state_po, reason)) |>
		arrange(reason, fips_unit)
}

# interaction should = z_expo in its own and 0 in others
check_interactions <- function(panel, years) {
   d <- filter(panel, has_exposure == 1)
		bind_rows(lapply(setdiff(years, base_year), \(y) {
			col <- d[[paste0("expo_x", y)]]
			tibble(column 			= paste0("expo_x", y),
				   matches_own_year = all(col[d$year == y] == d$z_exposure[d$year == y]),
				   zero_other_years = all(col[d$year != y] == 0),
				   nonzero_rows 	= sum(col != 0))
		}))
}

# exposure is tim invariant so shouldn't vary
check_time_invariant <- function(panel) {
	panel |>
		filter(has_exposure == 1) |>
		summarize(across(c(z_exposure, z_instrument, z_manuf_share, votes_2000, majority_white_2000),
							n_distinct), .by = fips_unit) |>
		summarize(across(-fips_unit, \(x) sum(x > 1)))
}

# part 1 version should only cover 2000-2020
compare_part1_sample <- function(panel_part1) {
	tibble(	rows = nrow(panel_part1),
			complete_rows = sum(panel_part1$complete),
			complete_rows_all6 = panel_part1 |>
				summarize(all6 = all(complete == 1), .by = fips_unit) |>
				summarize(n = sum(all6)) |>
				pull(n),
			part1_model3_N = 18324L,
			part1_units = 3045L)
}

# ---- Data dictionary -------------------------------------------------------------------

make_dictionary <- function(years) {
	nhgis_rule 	<- "Mapping (2000 = Census 2000 ... 2024 = ACS 2020-24)"
	same_year 	<- "Same year as the election"

	base_vars 	<- tribble(
		~variable,             ~description,                                                     		~source,                                ~year_rule,
		"fips_unit",           "Analysis unit (county FIPS, or BEA combination code for VA and Maui)", 	"Stage 2 crosswalk",                	"Fixed",
		"state_po",            "State postal code",                                              		"Stage 3 covariates",                   "Fixed",
		"year",                "Presidential election year",                                    		"Panel frame",                          "2000-2024",
		"czone",               "1990 commuting zone (most 2000 votes if several)",               		"Autor et al. (2020) czone",            "Fixed",
		"exposure",            "Change in Chinese import exposure per worker, 2000-2008 ($1,000)", 		"Autor et al. d_imp_usch_pd_0008",    	"Fixed (2000-2008 change)",
		"instrument",          "Same change for other high-income countries, lagged employment", 		"Autor et al. d_imp_otch_lag_pd_0008",  "Fixed (2000-2008 change)",
		"manuf_share",         "Manufacturing employment share, start of period (CBP)",         		"Autor et al. l_shind_manuf_cbp",       "Fixed (start of period)",
		"votes_2000",          "Total presidential votes, 2000 (regression weights)",           		"Autor et al. totvote_2000pres",        "2000",
		"has_exposure",        "1 if the unit has an Autor et al. value",                       		"Stage 4",                              "Fixed",
		"missing_reason",      "Why has_exposure is 0",                                         		"Stage 4",                              "Fixed",
		"z_exposure",          "exposure standardized over units (mean 0, SD 1, unweighted)",   		"Stage 4",                              "Fixed",
		"z_instrument",        "instrument standardized the same way",                          		"Stage 4",                              "Fixed",
		"z_manuf_share",       "manuf_share standardized the same way",                         		"Stage 4",                              "Fixed",
		"poverty_rate",        "Poverty rate, all ages (%)",                                    		"Census SAIPE",                         same_year,
		"median_income",       "Median household income ($, nominal)",                          		"Census SAIPE",                         same_year,
		"log_median_income",   "log(median_income)",                                            		"Derived",                              same_year,
		"population",          "Population",                                                    		"BEA CAINC1",                           same_year,
		"log_pop",             "log(population)",                                               		"Derived",                              same_year,
		"pop_density",         "Population per square mile of land",                            		"BEA CAINC1, Census Gazetteer 2020",    same_year,
		"log_density",         "log(pop_density)",                                              		"Derived",                              same_year,
		"college_share",       "Adults 25+ with a bachelor's degree or higher (%)",             		"IPUMS NHGIS B85",                      nhgis_rule,
		"grad_share",          "Adults 25+ with a graduate or professional degree (%)",         		"IPUMS NHGIS B85",                      nhgis_rule,
		"pct_nh_white",        "Non-Hispanic white share of population (%)",                    		"IPUMS NHGIS CV4",                      nhgis_rule,
		"pct_black",           "Non-Hispanic Black share of population (%)",                    		"IPUMS NHGIS CV4",                      nhgis_rule,
		"pct_hispanic",        "Hispanic share of population (%)",                              		"IPUMS NHGIS CV4",                      nhgis_rule,
		"median_age",          "Median age (years)",                                            		"IPUMS NHGIS AR9",                      nhgis_rule,
		"ct_carried",          "1 if a Connecticut 2024 value is carried forward", 						"Stage 3",                             	"2024 only",
		"z_poverty_rate",      "poverty_rate standardized over unit-years",                     		"Stage 3",                              same_year,
		"z_log_median_income", "log_median_income standardized over unit-years",                		"Stage 3",                              same_year,
		"z_log_pop",           "log_pop standardized over unit-years",                          		"Stage 3",                              same_year,
		"z_log_density",       "log_density standardized over unit-years",                      		"Stage 3",                              same_year,
		"z_college_share",     "college_share standardized over unit-years",                    		"Stage 3",                              nhgis_rule,
		"z_grad_share",        "grad_share standardized over unit-years",                       		"Stage 3",                              nhgis_rule,
		"z_pct_nh_white",      "pct_nh_white standardized over unit-years",                     		"Stage 3",                              nhgis_rule,
		"z_pct_black",         "pct_black standardized over unit-years",                        		"Stage 3",                              nhgis_rule,
		"z_pct_hispanic",      "pct_hispanic standardized over unit-years",                     		"Stage 3",                              nhgis_rule,
		"z_median_age",        "median_age standardized over unit-years",                       		"Stage 3",                              nhgis_rule,
		"dem",                 "Democratic presidential votes",                                 		"MIT Election Lab",                     same_year,
		"rep",                 "Republican presidential votes",                                 		"MIT Election Lab",                     same_year,
		"two_party",           "dem + rep",                                                     		"Derived",                              same_year,
		"mit_totalvotes",      "Total presidential votes (all candidates)",                     		"MIT Election Lab",                     same_year,
		"r_share",             "Republican two-party share, 100 * rep / (rep + dem)",           		"Stage 2",                              same_year,
		"d_share",             "Democratic two-party share (Part I outcome)",                   		"Stage 2",                              same_year,
		"r_margin",            "100 * (rep - dem) / (dem + rep + other candidate votes)",       		"Stage 2",                              same_year,
		"d_r_share",           "Change in r_share since the previous election",                 		"Stage 2",                              "Change from previous election",
		"nat_r_share",         "National Republican two-party share (sample units)",            		"Stage 2",                              same_year,
		"resid_swing",         "d_r_share minus the national change",                           		"Stage 2",                              "Change from previous election",
		"college_share_2000",  "college_share in 2000",                                         		"Derived from Stage 3",                 "Fixed (2000)",
		"grad_share_2000",     "grad_share in 2000",                                            		"Derived from Stage 3",                 "Fixed (2000)",
		"pct_hispanic_2000",   "pct_hispanic in 2000",                                          		"Derived from Stage 3",                 "Fixed (2000)",
		"pct_nh_white_2000",   "pct_nh_white in 2000",                                          		"Derived from Stage 3",                 "Fixed (2000)",
		"majority_white_2000", "1 if pct_nh_white_2000 > 50 (heterogeneity split)",             		"Derived from Stage 3",                 "Fixed (2000)"
  	)

  	event_years <- setdiff(years, base_year)
  	interaction_years <- bind_rows(
		tibble(	variable = paste0("expo_x", event_years),
				description = paste0("z_exposure x (year == ", event_years, "); 2000 as base"),
				source = "Derived", year_rule = as.character(event_years)),
		tibble(	variable = paste0("inst_x", event_years),
				description = paste0("z_instrument x (year == ", event_years, "); 2000 as base"),
				source = "Derived", year_rule = as.character(event_years))
  	)

	flag_vars <- tribble(
		~variable,        ~description,													~source,	~year_rule,
		"has_votes",      "1 if r_share is present",									"Derived",	same_year,
		"has_covariates", "1 if every core covariate is present",						"Derived",	same_year,
		"complete",       "1 if has_votes, has_covariates and has_exposure are all 1",	"Derived",	same_year
  	)

	bind_rows(base_vars, interaction_years, flag_vars)
}

# all columns should be in dict.
check_dictionary <- function(panel, dictionary) {
	tibble(	in_panel_not_dict = paste(setdiff(names(panel), dictionary$variable), collapse = " "),
			in_dict_not_panel = paste(setdiff(dictionary$variable, names(panel)), collapse = " "))
}

# ---- Save ----------------------------------------------------------------------------

save_outputs <- function(panel_main, panel_part1, dictionary, out_dir) {
	dir.create(out_dir, FALSE, TRUE)
	write_rds(panel_main, file.path(out_dir, "panel_main.rds"))
	write_csv(panel_main, file.path(out_dir, "panel_main.csv"))
	write_rds(panel_part1, file.path(out_dir, "panel_part1.rds"))
	write_csv(panel_part1, file.path(out_dir, "panel_part1.csv"))
	write_csv(dictionary, file.path(out_dir, "panel_dictionary.csv"))
	message("Saved panel_main (", nrow(panel_main), " rows) and panel_part1 (",
			nrow(panel_part1), " rows) to ", out_dir)
}

# =============================================================================
# Run
# =============================================================================

dir.create(paths$out_dir, FALSE, TRUE)
start_qa_log(paths$qa_log)

#step 1
returns 	<- load_returns(paths$returns)
covs_main 	<- load_covariates(paths$covs_main)
covs_part1 	<- load_covariates(paths$covs_part1)
expo 		<- load_exposure(paths$exposure)
check_inputs(returns, covs_main, expo)

# step 2
panel_main 	<- build_panel(returns, covs_main, expo, years_main)
panel_part1 <- build_panel(returns, covs_part1, expo, years_part1)
log_qa(paste0("2. panel_main: ", nrow(panel_main), " rows = ",
				n_distinct(panel_main$fips_unit), " units x ", length(years_main), " elections; ",
				ncol(panel_main), " columns"))
log_qa(paste0("2. panel_part1: ", nrow(panel_part1), " rows = ",
				n_distinct(panel_part1$fips_unit), " units x ", length(years_part1), " elections; "))

# Step 3
log_qa("3a. Coverage by year, panel_main", coverage_by_year(panel_main))
log_qa("3b. Incomplete unit-years, panel_main", incomplete_rows(panel_main))
log_qa("3c. Interaction columns (TRUE expected)", check_interactions(panel_main, years_main))
log_qa("3d. Units where a time-invariant column varies (0 expected)",
		check_time_invariant(panel_main))
log_qa("3e. Conecticut carried rows", panel_main |>
		filter(ct_carried == 1) |>
		count(year, name = "rows"))
log_qa("3f. Sample size against Part 1 Model 3", compare_part1_sample(panel_part1))
log_qa("3f. Note", c(
		"Part 2 units differ from Part 1 by design: Virginia is built on BEA combination",
		"areas (Part 1 did not contain most VA rows), Miami-Dade now contains exposure (old",
		"Dade code recoded in Stage 4), and Hawaii has no Autor et al. exposure. Stage 6",
		"reconciles the samples by unit."))

dictionary <- make_dictionary(years_main)
log_qa("4. Dictionary vs panel columns (empty expected)", check_dictionary(panel_main, dictionary))

save_outputs(panel_main, panel_part1, dictionary, paths$out_dir)