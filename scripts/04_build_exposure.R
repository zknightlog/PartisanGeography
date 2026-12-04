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
  qa_log    = here("00_admin", "qa_stage4.txt")
)

# Autor et al. columns to readable names
adh_vars <- c(
  czone       = "czone",
  exposure    = "d_imp_usch_pd_0008",       # change in Chinese imports per worker, 2000-2008
  instrument  = "d_imp_otch_lag_pd_0008",   # same, other high-income countries (lagged employment)
  manuf_share = "l_shind_manuf_cbp",        # manufacturing employment share, start of period
  votes_2000  = "totvote_2000pres"          # total presidential votes, 2000
)

# old codes not in stage 2
extra_unit_codes <- tribble(
	~fips,   ~unit,   ~reason,
	"12025", "12086", "Dade County FL, old code (Miami-Dade)",
	"46113", "46102", "Shannon County SD, old code (Oglala Lakota)"
)
	
# reason for missing Autor data
missing_reasons <- tribble(
	~state_po, ~fips_unit, ~reason,
	"HI", 		NA, 		"Hawaii not in the Autor et al. county file",
	"CO", 		"08014", 	"Broomfield CO created 2001; not in the Autor et al. county file"
)

# variables to standardize
z_vars <- c("exposure", "instrument", "manuf_share")

# ---- Logs and helpers ----------------------------------------------------------

start_qa_log <- function(path) {
	write_lines(c("Stage 4 QA log", 
				  paste("Run:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))), path)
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


# skips pairs where value or weight na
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

# counties not in lookup added to sep unit
add_unit <- function(df, lookup) {
	df |>
		left_join(lookup, join_by(fips)) |>
		mutate(fips_unit = coalesce(unit, fips)) |>
		select(-unit)
}

# ---- Step 1: read the Autor et al. county file -----------------------------------


read_adh <- function(path) {
	read_dta(path) |>
	  zap_labels() |>
	  mutate(fips = str_pad(as.integer(cty_fips), 5, pad = "0")) |>
	  select(fips, all_of(adh_vars))
}

check_adh <- function(adh) {
  	log_qa("1. Autor et al. file: rows, duplicates, missing values",
			tibble(rows	  = nrow(adh),
				   dup_fips  = sum(duplicated(adh$fips)),
				   n_czones  = n_distinct(adh$czone)))
	log_qa("1. Missing values by column",
			adh |> summarize(across(everything(), \(x) sum(is.na(x)))))


	log_qa("1. Largest within_commuting-zone SD (0 = constant within CZ)",
			adh |>
				summarize(across(all_of(z_vars), sd), .by = czone) |>
				summarize(across(all_of(z_vars), \(x) max(x, na.rm = TRUE))))
}

# ---- Step 2: aggregate to analysis units -------------------------------------------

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

# ---- Step 3: attach to the Stage 2 sample ---------------------------------------------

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

# ---- Step 4: standardize -----------------------------------------------------------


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

# ---- Step 5: checks ------------------------------------------------------------------

# Autor 2000 votes against MIT 2000 total votes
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
						 corr		 	  = round(cor(both$votes_2000, both$mit_totalvotes), 6),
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


# Part 1 has same vars, single counties should match fips also through same lookup
compare_to_part1 <- function(expo, part1_path, lookup) {
	part1 <- readRDS(part1_path) |>
		suppressWarnings() |>
		as_tibble() |>
		filter(year == 2000) |>
		select(fips, exposure.p1 = trade_shock, instrument.p1 = trade_instrument,
			   manuf_share.p1 = manuf_share) |>
		add_unit(lookup) |>
		select(-fips)

	matched <- expo |>
		filter(has_exposure == 1, n_counties == 1) |>
		inner_join(part1, join_by(fips_unit))

	log_qa(paste0("5b. Single-county units with exposure: ",
				  sum(expo$has_exposure == 1 & expo$n_counties == 1, na.rm = TRUE),
				  "; matched in part1: ", nrow(matched)))

	map(z_vars, \(v) {
		a  <- matched[[v]]
		b  <- matched[[paste0(v, ".p1")]]
		ok <- !is.na(a) & !is.na(b)
		tibble(var          = v,
           n            = sum(ok),
           corr         = round(cor(a[ok], b[ok]), 6),
           exact_1e6    = sum(abs(a[ok] - b[ok]) < 1e-6),
           max_abs_diff = signif(max(abs(a[ok] - b[ok])), 4),
           na_in_part1  = sum(!is.na(a) & is.na(b)))
	}) |>
		list_rbind()
}

# Diagnostic check, real and controls in Stage 8
first_stage_check <- function(expo) {
	d <- filter(expo, has_exposure == 1)
	fit_one <- function(w, label) {
		fit <- lm(z_exposure ~ z_instrument, data = d, weights = w)
		s   <- summary(fit)
		tibble(spec  = label,
			   n     = nobs(fit),
			   slope = round(coef(fit)[["z_instrument"]], 4),
			   r2    = round(s$r.squared, 4),
			   F     = round(s$fstatistic[["value"]], 1))
	}
	bind_rows(
		fit_one(NULL, "unweighted"),
		fit_one(d$votes_2000, "weighted by 2000 votes")
	)
}

# States vs commuting zones.

cluster_summary <- function(expo) {
	d <- filter(expo, has_exposure == 1)
	tibble(units 			  = nrow(d),
		   states 			  = n_distinct(d$state_po),
		   czones 			  = n_distinct(d$czone),
		   czones_cross_state = d |>
			summarize(n_st = n_distinct(state_po), .by = czone) |>
			filter(n_st > 1) |>
			nrow())
}

# ---- Save ----------------------------------------------------------------------------

make_dictionary <- function() {
	tribble(
		~variable, 		  ~description, 														~source,
		"fips_unit", 	  "Stage 2 analysis unit FIPS code", 									"Stage 2: geo_unit_crosswalk.csv",
		"state_po", 	  "State postal code", 													"Stage 2",
		"n_counties", 	  "Autor et al. counties folded into the unit", 						"Derived",
		"n_czones", 	  "Number of commuting zones among those counties", 					"Derived",
		"czone", 		  "Commuting zone with the largest 2000 votes in the unit", 			"Autor et al. czone",
		"exposure", 	  "Trade exposure (change in imports from China, 2000-2008) ($1,000)", 	"Autor et al. d_imp_usch_pd_0008",
		"instrument", 	  "Same change for other high income countries, lagged employment", 	"Autor et al. d_imp_otch_lag_pd_0008",
		"manuf_share",    "Manufacturing share of employment (2000)", 							"Autor et al. l_shind_manuf_cbp",
		"votes_2000",	  "Total votes in the 2000 presidential election", 						"Autor et al. totvote_2000pres",
		"has_exposure",   "1 if the unit has exposure data in Autor et al.",					"Derived",
		"missing_reason", "Reason for missing exposure data (if applicable)", 					"Derived",
		"z_exposure", 	  "Standardized trade exposure (z-score)", 								"Derived",
		"z_instrument",   "Standardized instrument for trade exposure (z-score)", 				"Derived",
		"z_manuf_share",  "Standardized manufacturing share of employment (z-score)", 			"Derived"
	)
}


save_outputs <- function(expo, dictionary, out_dir) {
	dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
	write_rds(expo, file.path(out_dir, "exposure_unit.rds"))
	write_csv(expo, file.path(out_dir, "exposure_unit.csv"))
	write_csv(dictionary, file.path(out_dir, "exposure_dictionary.csv"))
	message("Saved exposure_unit (", nrow(expo), " rows) to ", out_dir)
}

# =============================================================================
# Run
# =============================================================================

dir.create(paths$out_dir, showWarnings = FALSE, recursive = TRUE)
start_qa_log(paths$qa_log)

unit_lookup <- make_unit_lookup(paths$crosswalk, extra_unit_codes)


adh <- read_adh(paths$adh)
check_adh(adh)

adh_u <- adh_to_units(adh, unit_lookup)
log_qa("2. Combined units: counties and commuting zones", 
		adh_u |> filter(n_counties > 1) |> select(fips_unit, n_counties, n_czones, czone))


units <- load_sample_units(paths$returns)
expo <- attach_exposure(units, adh_u, missing_reasons)
log_qa(paste0("3. Sample units: ", nrow(expo), "; with exposure: ", sum(expo$has_exposure)))
log_qa("3. Sample units without exposure", expo |>
		filter(has_exposure == 0) |>
		select(fips_unit, state_po, n_czones, missing_reason))
log_qa("3. Autor et al. counties not in the sample", 
		adh_u |> anti_join(units, join_by(fips_unit)) |> select(fips_unit, votes_2000))

std <- standardize_exposure(expo)
expo <- std$data
log_qa("4. Scale used for z-scores", std$scale)
log_qa("4. Distribution, standardized",
		expo |>
			filter(has_exposure == 1) |>
			summarize(across(c(exposure, z_exposure, instrument, z_instrument),
				  	list(min = min, median = median, max = max)) |>
					round(3)) |>
			pivot_longer(everything()))



votes <- compare_votes(expo, paths$returns)
log_qa("5a. Autor 2000 votes vs. MIT 2000 total votes", votes$summary)
log_qa("5a. Units where they differ by > 5%", votes$outliers)
log_qa("5a. Note", c(
		"Bedford VA (51019): the Autor et al. file has no row for Bedford City (51515), which",
		"MIT folds into Bedford County, so the Autor 2000 weight is about 2,400 votes short.",
		"Exposure is unaffected. Autor weight is unchanged."))
log_qa("5b. Match to Part 1 panel (single counties only)",
		compare_to_part1(expo, paths$part1, unit_lookup))
log_qa("5b. Note", c(
		"The one na_in_part1 unit is Miami-Dade (12086). Part 1 merged the Autor file on",
		"current FIPS, but the Autor file uses the old Dade code (12025), so Part 1 has no",
		"exposure for Miami-Dade in any year and Model 3 removed it from the sample. Part 2 recodes it."))
log_qa("5c. Instrument relevance (diagnostic; Stage 8 runs the actual first stage)", first_stage_check(expo))
log_qa("5d. Clustering: states vs commuting zones", cluster_summary(expo))

save_outputs(expo, make_dictionary(), paths$out_dir)