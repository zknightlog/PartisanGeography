library(dplyr)
library(tidyr)
library(readr)
library(purrr)
library(tibble)
library(fixest)
library(fwildclusterboot)
library(here)

out_dir <- here("03_analysis")

paths <- list(
  leads     = file.path(out_dir, "panel_leads.rds"),
  tariff    = file.path(out_dir, "tariff_unit.rds"),
  raw_votes = here("02_intermediate", "returns_unit_year.rds"),
  algara    = here("01_raw", "algara_amlani",
                   "dataverse_shareable_presidential_county_returns_1868_2020.Rdata"),
  crosswalk = here("02_intermediate", "geo_unit_crosswalk.csv"),
  frozen    = file.path(out_dir, "frozen_test.csv"),
  estimands = file.path(out_dir, "event_study_estimands.csv"),
  tariff_07c = file.path(out_dir, "tariff_check.csv"),
  out_dir   = out_dir,
  qa_log    = here("00_admin", "qa_stage8d.txt")
)

boot_reps <- 9999L
boot_seed <- 20261204L

level_2020 <- 0.716
threshold <- level_2020 / 2

baseline_vars <- c("base_poverty_rate", "base_log_median_income", "base_log_density",
					"base_college_share", "base_grad_share", "base_pct_nh_white",
					"base_pct_black", "base_pct_hispanic", "base_median_age")
tariff_vars <- c("z_tariff_us", "z_tariff_retal")

control_sets <- list(baseline = baseline_vars,
					no_grad = setdiff(baseline_vars, "base_grad_share"),
					tariffs = c(baseline_vars, tariff_vars),
					tariffs_mfp = c(baseline_vars, tariff_vars, "z_mfp"))

# listed in readme prespec
specs <- tribble(
	~row,	~spec, 									~votes,				~sample, 				~controls, 		~fe, 		~weighted, 	~cluster, 			~wcr,
	"0", 	"Primary", 								"mit_fixed", 		"all", 					"baseline", 	"division", TRUE,		"state_po", 		TRUE,
	"1", 	"Unweighted", 							"mit_fixed", 		"all", 					"baseline", 	"division", FALSE, 		"state_po", 		TRUE,
	"2a",	"Year FE only (no division x year)", 	"mit_fixed", 		"all", 					"baseline", 	"none", 	TRUE,		"state_po", 		TRUE,
	"2b", 	"State x year FE", 						"mit_fixed", 		"all", 					"baseline", 	"state_po", TRUE,		"state_po", 		TRUE,
	"4a", 	"Commuting-zone clusters", 				"mit_fixed", 		"all", 					"baseline", 	"division", TRUE,		"czone", 			TRUE,
	"4b", 	"Two-way clusters: state and CZ", 		"mit_fixed", 		"all", 					"baseline", 	"division", TRUE,		"state_po + czone", FALSE,
	"5", 	"Drop Connecticut", 					"mit_fixed", 		"no_ct", 				"baseline", 	"division", TRUE,		"state_po", 		TRUE,
	"6a", 	"Raw MIT votes (no 02b fixes)", 		"mit_raw", 			"all", 					"baseline", 	"division", TRUE,		"state_po", 		TRUE,
	"6b", 	"Algara and Amlani votes (to 2020)", 	"algara_amlani", 	"all", 					"baseline", 	"division", TRUE,		"state_po", 		TRUE,
	"7a", 	"Majority non-Hispanic white in 2000", 	"mit_fixed", 		"majority_white",		"baseline", 	"division", TRUE,		"state_po", 		TRUE,
	"7b", 	"Majority-minority in 2000", 			"mit_fixed", 		"majority_minority", 	"baseline", 	"division", TRUE,		"state_po", 		TRUE,
	"9", 	"Graduate share dropped", 				"mit_fixed", 		"all", 					"no_grad", 		"division", TRUE,		"state_po", 		TRUE,
	"10a", 	"Primary on the tariff sample", 		"mit_fixed", 		"has_tariff", 			"baseline", 	"division", TRUE,		"state_po", 		TRUE,
	"10b", 	"+ US and retaliatory tariffs x year", 	"mit_fixed", 		"has_tariff", 			"tariffs", 		"division", TRUE,		"state_po", 		TRUE,
	"10c", 	"+ tariffs and 2018 MFP x year", 		"mit_fixed", 		"has_tariff", 			"tariffs_mfp", 	"division", TRUE,		"state_po", 		TRUE
)

contrasts <- tribble(
	~estimand, 				~y1, 	~y0,
	"Delta: 2024 - 2020", 	2024L, 	2020L,
	"beta(2024)", 			2024L, 	2000L,
	"beta(2020)", 			2020L, 	2000L,
	"2020 - 2016", 			2020L, 	2016L
)


vote_years 	<- seq(2000L, 2024L, by = 4L)
aa_years 	<- seq(2000L, 2020L, by = 4L)

old_codes <- tribble(
	~fips,		~fips_unit,
	"12025", 	"12086",
	"46113", 	"46102",
	"51515", 	"51019",
	"51560", 	"51903",
	"51780", 	"51083"
)

start_qa_log <- function(path) {
	write_lines(c("Stage 8d QA log (robustness rows; listed in Pre-Spec Sections 7 and 10)",
				paste("Run:", format(Sys.time(), "%Y-%m-%d %H:%M")),
				paste("fwildclusterboot", packageVersion("fwildclusterboot"),
				"| fixest", packageVersion("fixest"))), path)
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

unit_cross_section <- function(leads, tariff) {
	votes <- leads |>
		select(fips_unit, year, r_share) |>
		pivot_wider(names_from = year, values_from = r_share, names_prefix = "r_")
	leads |>
		filter(year == 2000L) |>
		select(fips_unit, 
				state_po, 
				division, 
				czone, 
				votes_2000, 
				majority_white_2000, 
				z_exposure, 
				z_instrument, 
				all_of(baseline_vars)) |>
		left_join(votes, join_by(fips_unit)) |>
		left_join(select(tariff, fips_unit, z_tariff_us, z_tariff_retal, z_mfp),
				join_by(fips_unit))
}

swap_votes <- function(cs, votes) {
	wide <- votes |>
		filter(fips_unit %in% cs$fips_unit) |>
		select(fips_unit, year, r_share) |>
		pivot_wider(names_from = year, values_from = r_share, names_prefix = "r_")
	cs |>
		select(-all_of(paste0("r_", vote_years))) |>
		left_join(wide, join_by(fips_unit))
}

load_raw_mit <- function(path) {
	readRDS(path) |>
		mutate(year = as.integer(year)) |>
		select(fips_unit, year, r_share)
}


load_algara <- function(path, crosswalk_path) {
	crosswalk <- read_csv(crosswalk_path, col_types = cols(.default = col_character()))
	env <- new.env()
	load(path, envir = env)
	env$pres_elections_release |>
		as_tibble() |>
		filter(election_year %in% aa_years, state != "AK") |>
		transmute(	year 	= as.integer(election_year),
					fips 	= sprintf("%05d", as.integer(fips)),
					dem 	= democratic_raw_votes,
					rep 	= republican_raw_votes) |>
		left_join(select(old_codes, fips, old_unit = fips_unit), join_by(fips)) |>
		left_join(select(crosswalk, fips, bea_unit = unit), join_by(fips)) |>
		mutate(fips_unit = coalesce(old_unit, bea_unit, fips)) |>
		summarize(dem = sum(dem), rep = sum(rep), .by = c(year, fips_unit)) |>
		mutate(r_share = 100 * rep / (dem + rep))
}


row_sample <- function(cs, sample) {
	switch(sample,
			all 				= cs,
			no_ct 				= filter(cs, state_po != "CT"),
			majority_white 		= filter(cs, majority_white_2000 == 1),
			majority_minority 	= filter(cs, majority_white_2000 == 0),
			has_tariff 			= filter(cs, !is.na(z_tariff_us), !is.na(z_tariff_retal), !is.na(z_mfp)),
			stop("Unkown sample: ", sample))
}

swing_iv <- function(cs, controls, fe, cluster) {
	fe_part <- if (fe == "none") "" else paste("|", fe)
	fml <- as.formula(paste("swing ~", paste(controls, collapse = " + "), fe_part,
							"| z_exposure ~ z_instrument"))
	feols(fml, data = cs, weights = ~w, cluster = as.formula(paste("~", cluster)))
}

swing_wcr <- function(cs, controls, fe, cluster) {
	rhs <- controls
	if (fe != "none") rhs <- c(rhs, paste0("factor(", fe, ")"))
	rhs <- paste(rhs, collapse = " + ")
	fs 	<- lm(as.formula(paste("z_exposure ~ z_instrument +", rhs)), data = cs, weights = w)
	rf 	<- lm(as.formula(paste("swing ~ z_instrument +", rhs)), data = cs, weights = w)
	set.seed(boot_seed)
	dqrng::dqset.seed(boot_seed)
	boot <- boottest(rf, 
						param = "z_instrument", 
						clustid = cluster,
						B = boot_reps,
						type = "webb",
						impose_null = TRUE)
	pi_1 	<- unname(coef(fs)["z_instrument"])
	ci 		<- confint(boot)
	tibble(	first_stage = pi_1,
			p_wcr = pval(boot),
			ci_wcr_lo = ci[1] / pi_1,
			ci_wcr_hi = ci[2] / pi_1)
}
no_wcr <- tibble(first_stage = NA_real_, p_wcr = NA_real_, ci_wcr_lo = NA_real_, ci_wcr_hi = NA_real_)

fit_contrast <- function(cs, y1, y0, controls, fe, weighted, cluster, wcr) {
	cs$swing 	<- cs[[paste0("r_", y1)]] - cs[[paste0("r_", y0)]]
	cs$w 		<- if (weighted) cs$votes_2000 else 1
	fit <- swing_iv(cs, controls, fe, cluster)
	ct 	<- coeftable(fit)
	get <- function(term, col) if (term %in% rownames(ct)) ct[term, col] else NA_real_
	est <- get("fit_z_exposure", "Estimate")
	se 	<- get("fit_z_exposure", "Std. Error")
	cluster_vars <- strsplit(cluster, " + ", fixed = TRUE)[[1]]
	out <- tibble(	nobs 		= nobs(fit),
					n_clusters 	= paste(map_int(cluster_vars, \(v) n_distinct(cs[[v]])), collapse = " x "),
					estimate 	= est,
					se 			= se,
					p	 		= get("fit_z_exposure", "Pr(>|t|)"),
					ci_lo 		= est - qnorm(0.975) * se,
					ci_hi 		= est + qnorm(0.975) * se,
					fs_wald_f 	= fitstat(fit, "ivwald1")[[1]]$stat,
					us 			= get("z_tariff_us", "Estimate"),
					us_se 		= get("z_tariff_us", "Std. Error"),
					retal 		= get("z_tariff_retal", "Estimate"),
					retal_se 	= get("z_tariff_retal", "Std. Error"),
					mfp 		= get("z_mfp", "Estimate"),
					mfp_se 		= get("z_mfp", "Std. Error"))
	if (wcr) {
		bind_cols(out, swing_wcr(cs, controls, fe, cluster))
	} else {
		bind_cols(out, no_wcr)
	}
}

fit_spec <- function(spec_row, cs_by_votes) {
	cs <- row_sample(cs_by_votes[[spec_row$votes]], spec_row$sample)
	stopifnot("Incomplete row sample" = !anyNA(select(cs, -any_of(c("z_tariff_us", "z_tariff_retal", "z_mfp")))))
	available <- contrasts |>
		filter(paste0("r_", y1) %in% names(cs), paste0("r_", y0) %in% names(cs))
	available |>
		pmap(\(estimand, y1, y0) {
			message("Row ", spec_row$row, ": ", estimand)
			res <- fit_contrast(cs, y1, y0,
								control_sets[[spec_row$controls]],
								spec_row$fe,
								spec_row$weighted,
								spec_row$cluster,
								spec_row$wcr)
			bind_cols(tibble(row = spec_row$row, spec = spec_row$spec, estimand), res)
		}) |>
		list_rbind()
}


bucket <- function(estimate, lo, hi, threshold) {
	case_when(is.na(lo) 					~ NA_character_,
            hi < 0 & estimate <= -threshold ~ "Weakened",
            lo > -threshold & lo > 0 		~ "Held (held and grew)",
            lo > -threshold 				~ "Held",
            .default 						= "Inconclusive")
}


start_qa_log(paths$qa_log)

leads 	<- readRDS(paths$leads) |>
			filter(complete == 1) |>
			mutate(year = as.integer(year))
tariff 	<- readRDS(paths$tariff)
cs 		<- unit_cross_section(leads, tariff)
stopifnot("Incomplete cross section" = !anyNA(select(cs, -z_tariff_us, -z_tariff_retal, -z_mfp)))

raw_mit <- load_raw_mit(paths$raw_votes)
algara 	<- load_algara(paths$algara, paths$crosswalk)

cs_by_votes <- list(mit_fixed 		= cs,
					mit_raw 		= swap_votes(cs, raw_mit),
					algara_amlani 	= swap_votes(cs, algara))
stopifnot("Raw MIT doesn't cover all units 2000-2024" = 
			!anyNA(select(cs_by_votes$mit_raw, all_of(paste0("r_", vote_years)))),
			"Algara and Amlani doesn't cover all units" = 
			!anyNA(select(cs_by_votes$algara_amlani, all_of(paste0("r_", aa_years)))))


r3 <- function(x) round(x, 3)

vote_compare <- map(c("mit_raw", "algara_amlani"), \(src) {
	other <- cs_by_votes[[src]]
	years <- intersect(vote_years, as.integer(sub("r_", "", grep("^r_", names(other), value = TRUE))))
	map(years, \(yr) {
		a <- cs[[paste0("r_", yr)]]
		b <- other[[paste0("r_", yr)]][match(cs$fips_unit, other$fips_unit)]
		tibble(	source = src, 
				year = yr, 
				correlation = round(cor(a, b), 5),
				units_differ = sum(abs(a - b) > 1e-9),
				units_over_5 = sum(abs(a - b) > 0.5),
				max_abs_diff = r3(max(abs(a - b))))
	}) |> list_rbind()
}) |> list_rbind()

log_qa("1. Vote sources against the fixed MIT returns", vote_compare)


results <- specs |>
	split(seq_len(nrow(specs))) |>
	map(\(s) fit_spec(as.list(s), cs_by_votes)) |>
	list_rbind() |>
	left_join(select(specs, row, votes, sample, controls, fe, weighted, cluster), join_by(row)) |>
	mutate(bucket = if_else(estimand == "Delta: 2024 - 2020",
							bucket(estimate, ci_wcr_lo, ci_wcr_hi, threshold),
							NA_character_))

frozen 		<- read_csv(paths$frozen, show_col_types = FALSE)
estimands 	<- read_csv(paths$estimands, show_col_types = FALSE) |> filter(model == "primary")
t07c 		<- read_csv(paths$tariff_07c, show_col_types = FALSE) |> filter(swing == "2020 - 2016")

primary 	<- filter(results, row == "0")
delta_08a 	<- filter(frozen, swing == "2024 - 2020")
p_delta 	<- filter(primary, estimand == "Delta: 2024 - 2020")
p_b2024 	<- filter(primary, estimand == "beta(2024)")
e_b2024 	<- filter(estimands, estimand == "beta(2024)")

check_07c <- tibble(row = c("10a", "10b", "10c"), model = c("primary", "tariffs", "tariffs_mfp")) |>
	left_join(filter(results, estimand == "2020 - 2016"), join_by(row)) |>
	left_join(select(t07c, model, trade, ci_wcr_lo_07c = ci_wcr_lo, ci_wcr_hi_07c = ci_wcr_hi),
			join_by(model))

stopifnot(
	"Row 0 Delta != 08a" 			= abs(p_delta$estimate - delta_08a$estimate) < 1e-8,
	"Row 0 Delta WCR != 08a" 		= abs(p_delta$ci_wcr_lo - delta_08a$ci_wcr_lo) < 1e-8 &
											abs(p_delta$ci_wcr_hi - delta_08a$ci_wcr_hi) < 1e-8,
	"Row 0 bucket != 08a" 			= p_delta$bucket == delta_08a$bucket,
	"Row 0 beta(2024) != 08b" 		= abs(p_b2024$estimate - e_b2024$estimate) < 1e-8,
	"Row 0 beta(2024) WCR != 08b" 	= abs(p_b2024$ci_wcr_lo - e_b2024$ci_wcr_lo) < 1e-8 &
											abs(p_b2024$ci_wcr_hi - e_b2024$ci_wcr_hi) < 1e-8,
	"Rows 10a/10b/10c != 07c" 		= all(abs(check_07c$estimate - check_07c$trade) < 1e-8),
	"Rows 10a/10b/10c WCR != 07c" 	= all(abs(check_07c$ci_wcr_lo - check_07c$ci_wcr_lo_07c) < 1e-8 &
											abs(check_07c$ci_wcr_hi - check_07c$ci_wcr_hi_07c) < 1e-8)
)

log_qa("2. Checks",
       c("Row 0 Delta, its WCR interval and bucket equal 08a (frozen_test.csv), 1e-8.",
         "Row 0 beta(2024) and its WCR interval equal 08b (event_study_estimands.csv), 1e-8.",
         "Rows 10a, 10b and 10c: the 2016 to 2020 change and WCR interval equal 07c (tariff_check.csv), 1e-8."))


ci_text <- function(lo, hi) if_else(is.na(lo),
									"",
									paste0("[", r3(lo), ", ", r3(hi), "]"))

log_qa("3. Samples by row",
		results |>
			filter(estimand == "Delta: 2024 - 2020" | (row == "6b" & estimand == "2020 - 2016")) |>
			transmute(	row, spec, 
						units = nobs, 
						clusters = n_clusters, 
						weighted, fe, cluster, 
						first_stage = r3(first_stage), 
						fs_wald_f = round(fs_wald_f, 1)))
			
			

estimate_table <- function(which) {
	results |>
			filter(estimand == which) |>
			transmute(	row, spec, 
						estimate = r3(estimate), 
						se = r3(se),
						ci_analytic = ci_text(ci_lo, ci_hi), 
						p_wcr = r3(p_wcr),
						ci_wcr = ci_text(ci_wcr_lo, ci_wcr_hi),
						vs_primary = r3(estimate - primary$estimate[primary$estimand == which]), 
						bucket)
}


log_qa(paste0("4. Delta = beta(2024) - beta(2020) by row (points of R share per SD of exposure). ",
			"Bucket: WCR interval, threshold L/2 = ", threshold, " for every row; these don't replace primary bucket."),
		estimate_table("Delta: 2024 - 2020"))

log_qa("5. beta(2024) by row", estimate_table("beta(2024)") |> select(-bucket))

log_qa("6. beta(2020) by row",
		estimate_table("beta(2020)") |> select(-bucket))

log_qa("7. 2020 - 2016 change by row",
		estimate_table("2020 - 2016") |> select(-bucket))

cell <- function(b, s) if_else(is.na(b),
								"",
								paste0(r3(b), " (", r3(s), ")"))

log_qa("8. Row 10: tariff coefficients (per SD of each measure; state-clustered SEs)",
	results |>
		filter(row %in% c("10b", "10c")) |>
		transmute(	row, estimand, 
					trade = cell(estimate, se), 
					us = cell(us, us_se),
					retal = cell(retal, retal_se), 
					mfp = cell(mfp, mfp_se)))

log_qa("9. Row 10: bucket under the tariff model next to the primary bucket",
	results |>
		filter(row %in% c("0", "10a", "10b", "10c"), estimand == "Delta: 2024 - 2020") |>
		transmute(	row, spec, 
					units = nobs, 
					estimate = r3(estimate),
					ci_wcr = ci_text(ci_wcr_lo, ci_wcr_hi), bucket))

log_qa("10. Note",
		c("Every bucket here uses a fixed threshold (L/2 = 0.358 from the primary beta(2020)); ",
		"it is reported mainly to show whether the row would change the result. Row 4b (the",
		" two-way clusters) is analytic only so it does not have a WCR interval or bucket. Row ",
		"7 keeps exposure standardized over all units. Row 2a has no division dummies: in the ",
		"panel this is year FE only. Row 2b: fixest drops DC as a fixed-effect singleton (the ",
		"only unit in its state), which adds nothing to the estimate, so it reports 3,078 units. ",
		"Rows 3 and 8 (panel, demeaning route) are in 08e."))

write_csv(results, file.path(paths$out_dir, "robustness.csv"))
message("Saved robustness.csv to ", paths$out_dir)