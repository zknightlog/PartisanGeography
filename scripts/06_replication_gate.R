library(dplyr)
library(readr)
library(tibble)
library(fixest)
library(here)

out_dir <- here("03_analysis")
panel_dir <- here("03_analysis")

paths <- list(
	part1 		= here("01_raw", "part1", "Code", "panel_final.rds"),
	part1_se 	= here("01_raw", "part1", "Code", "model3_all_se_specs.txt"),
	returns 	= here("03_analysis", "returns_county_year_fixed.rds"),
	crosswalk 	= here("02_intermediate", "geo_unit_crosswalk.csv"),
	panel_part1 = file.path(panel_dir, "panel_part1.rds"),
	panel_main 	= file.path(panel_dir, "panel_main.rds"),
	out_dir 	= out_dir,
	log_qa 		= here("00_admin", "qa_stage6.txt")
)


last_year <- 2020L

part1_controls <- c("poverty_rate", "median_income", "pop_density", "college_share",
					"pct_nh_white", "pct_black", "pct_hispanic", "median_age")



typed_targets <- tribble(
	~model, 			~se_type, 	~term, 				~estimate, 	~std_error, ~nobs,
	"FE log density", 	"iid", 		"log_pop_density", 	4.803, 		0.454, 		24468,
	"FE log density", 	"iid", 		"poverty_rate", 	0.329, 		0.021,		24468,
	"FE log density", 	"iid", 		"college_share", 	0.571,		0.020, 		24468
)

extra_unit_codes <- tribble(
	~fips, 	~unit,
	"12025","12086", 	# Dade : Miami-Dade
	"46113", "46102",	# Shannon : oglala
	"51515", "51019",	# Beford city : county
	"51560", "51903"	# Clifton : Alleghany
)

start_qa_log <- function(path) {
	write_lines(c("Stage 6 QA log",
				paste("Run:",format(Sys.time(), "%Y-%m-%d %H:%M"))), path)
}


log_qa <- function(title, x = NULL, path = paths$log_qa) {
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


model3_formula <- function(outcome, controls = part1_controls) {
	as.formula(paste(outcome, "~", paste(controls, collapse = " + "), "| unit + year | trade_post ~ instrument_post"))
}

add_post_terms <- function(df) {
	df |>
		mutate(post_2012 	= as.integer(year >= 2012),
		trade_post 			= trade_shock 		* post_2012,
		instrument_post 	= trade_instrument 	* post_2012)
}


summarize_iv <- function(fit, step, description) {
	term <- "fit_trade_post"
	s_county <- summary(fit, cluster = ~unit)
	s_state <- summary(fit, cluster = ~state)
	tibble(	step 			= step,
			description 	= description,
			estimate		= unname(coef(fit)[term]),
			se_county		= unname(se(s_county)[term]),
			se_state		= unname(se(s_state)[term]),
			p_state			= unname(pvalue(s_state)[term]),
			nobs			= nobs(fit),
			units			= n_distinct(fit$fixef_id$unit),
			first_stage_F	= unname(fitstat(fit, "ivf1")[[1]]$stat)
	)
}

read_crosswalk <- function(crosswalk_path) {
	read_csv(crosswalk_path, col_types = cols(.default = col_character())) |>
	select(fips, unit)
}


make_unit_lookup <- function(crosswalk) {
	bind_rows(crosswalk, extra_unit_codes)
}

to_unit <- function(fips, lookup) {
	lookup$unit[match(fips, lookup$fips)] |> 
	coalesce(fips)
}



load_part1 <- function(path) {
	readRDS(path) |>
		as_tibble() |>
		rename(unit = fips) |>
		mutate(year = as.integer(year),
				log_pop_density = log(pop_density + 1))
}



reproduce_part1 <- function(p1) {
	iv_data <- p1 |>
		filter(year >= 2000) |>
		add_post_terms()

	m3 <- feols(model3_formula("dem_two_party_share"), data = iv_data)
	fe_log <- feols(dem_two_party_share ~ 
					poverty_rate + 
					median_income + 
					log_pop_density +
					college_share +
					pct_nh_white +
					pct_black +
					pct_hispanic +
					median_age |
					unit + year, data = p1, vcov = "iid")
	list(m3 = m3, fe_log = fe_log, iv_data = iv_data)
}



read_part1_targets <- function(path) {
	lines 		<- read_lines(path)

	se_labels 	<- c("Clustered (fips)" = "county", "Clustered (state)" = "state", "IID" = "iid")
	starts		<- grep("^Standard-errors:", lines)
	nobs 		<- parse_number(lines[grep("^Observations:", lines)])

	blocks 		<- lapply(seq_along(starts), \(i) {
		first 		<- starts[i] + 2
		last 		<- first + grep("^---", lines[first:length(lines)])[1] - 2
		rows 		<- strsplit(trimws(lines[first:last]), "\\s+")
		se_text 	<- trimws(sub("Standard-errors:", "", lines[starts[i]]))
		tibble(model 		= "Model 3 (IV)",
				se_type 	= se_labels[[se_text]],
				term 		= sapply(rows, `[`, 1),
				estimate 	= as.numeric(sapply(rows, `[`, 2)),
				std_error 	= as.numeric(sapply(rows, `[`, 3)),
				nobs 		= nobs[i])
	})
	bind_rows(blocks)
}


build_targets <- function(se_specs_path) {
	bind_rows(
		read_part1_targets(se_specs_path) 	|> mutate(digits = 6),
		typed_targets 						|> mutate(digits = 3)
	)
}



compare_targets <- function(fits, targets) {
	vcovs 		<- list(iid = "iid", county = ~unit, state = ~state)
	models 		<- list("Model 3 (IV)" = fits$m3, "FE log density" = fits$fe_log)

	term_map 	<- c(fit_trade_shock_post = "fit_trade_post")

	rows 		<- lapply(seq_len(nrow(targets)), \(i) {
		t 		<- targets[i, ]
		fit 	<- models[[t$model]]
		s 		<- summary(fit, vcov = vcovs[[t$se_type]])

		term_here <- if (t$term %in% names(term_map)) {
						term_map[[t$term]]
					} else t$term
		tibble(t,
				estimate_rep 	= unname(coef(s)[term_here]),
				std_error_rep 	= unname(se(s)[term_here]),
				nobs_rep 		= nobs(fit))
	})

	bind_rows(rows) |>
		mutate(tol = 0.5 * 10^(-digits),
				match = abs(estimate_rep - estimate) <= tol &
						abs(std_error_rep - std_error) <= tol &
						nobs_rep == nobs)
}




swap_in_mit_votes <- function(iv_data, returns_path) {
	mit <- readRDS(returns_path) |>
		mutate(year = as.integer(year)) |>
		filter(year >= 2000, year <= last_year) |>
		select(unit = fips, year, mit_d_share = d_share)

	iv_data |>
		left_join(mit, join_by(unit, year))
}


prepare_part2 <- function(path) {
	readRDS(path) |>
		filter(year <= last_year, complete == 1) |>
		rename(unit = fips_unit, state = state_po, trade_shock = z_exposure, trade_instrument = z_instrument) |>
	add_post_terms()
}


to_part1_scale <- function(df) {
	df |>
		mutate(	trade_post = exposure * post_2012,
				instrument_post = instrument * post_2012)
}


build_bridge <- function(fits, returns_path, panel_part1_path, panel_main_path, lookup, combo_units) {
	iv <- fits$iv_data
	part1_units <- unique(iv$unit[obs(fits$m3)])

	b1_data <- swap_in_mit_votes(filter(iv, unit %in% part1_units), returns_path)

	p2_part1 <- prepare_part2(panel_part1_path) |> to_part1_scale()
	p2_main <- prepare_part2(panel_main_path) |> to_part1_scale()


	part1_as_units <- setdiff(to_unit(part1_units, lookup), combo_units)

	steps <- list(
		list("B0", "Part 1 panel as stored (Algara and Amlani votes)",
			"dem_two_party_share", iv),
		list("B1", "B0 with MIT votes in place of Algara and Amlani",
			"mit_d_share", b1_data),
		list("B2", "Rebuilt Part 2 panel, Part 1's single-county units",
			"d_share", filter(p2_part1, unit %in% part1_as_units)),
		list("B3", "B2 on all 3,079 Part 2 units",
			"d_share", p2_part1),
		list("B4", "B3 with Republican share as the outcome",
			"r_share", p2_part1),
		list("B5", "B4 with the Part 2 NHGIS year mapping",
			"r_share", p2_main)
	)

	rows <- lapply(steps, \(s) {
		fit <- feols(model3_formula(s[[3]]), data = s[[4]])
		summarize_iv(fit, s[[1]], s[[2]]) |>
			mutate(states = n_distinct(s[[4]]$state[obs(fit)]))
	})

	list(table 			= bind_rows(rows),
		b1_unmatched 	= sum(is.na(b1_data$mit_d_share)),
		part1_as_units 	= part1_as_units)
}




part1_missing_reason <- function(iv_data) {
	iv_data |>
		group_by(unit) |>
		summarize(
			part1_rows		= n(),
			part1_no_votes	= any(is.na(dem_two_party_share)),
			part1_no_expo	= any(is.na(trade_shock) | is.na(trade_instrument)),
			part1_no_pop	= any(is.na(population)),
			part1_no_covs	= any(if_any(all_of(part1_controls), is.na)),
			.groups = "drop")
}

reconcile_samples <- function(fits, panel_part1_path, lookup, combo_units) {
	iv <- fits$iv_data
	part1_used <- unique(iv$unit[obs(fits$m3)])
	p1_status <- part1_missing_reason(iv) |>
		mutate(in_part1_model3 = unit %in% part1_used)

	p1_by_unit <- p1_status |>
		mutate(fips_unit = to_unit(unit, lookup)) |>
		group_by(fips_unit) |>
		summarize(	n_part1_counties 	= n(),
					n_part1_in_model3 	= sum(in_part1_model3),
					part1_no_votes 		= any(part1_no_votes),
					part1_no_expo 		= any(part1_no_expo),
					part1_no_pop 		= any(part1_no_pop),
					part1_no_covs 		= any(part1_no_covs),
					.groups = "drop")

	p2 <- readRDS(panel_part1_path) |>
		group_by(fips_unit, state_po) |>
		summarize(part2_complete_all6 = all(complete == 1),
					part2_has_exposure = first(has_exposure) == 1,
					.groups = "drop")

	full_join(p2, p1_by_unit, join_by(fips_unit)) |>
		mutate(
			combined_unit	= fips_unit %in% combo_units,
			in_part1		= coalesce(n_part1_in_model3 > 0, FALSE),
			in_part2		= coalesce(part2_complete_all6, FALSE),
			status			= case_when(
				in_part1 & in_part2		~ "in both",
				in_part2 & !in_part1 	~ "Part 2 only",
				in_part1 & !in_part2 	~ "Part 1 only",
				.default = "in neither"),
			reason = case_when(
				status == "in both" & combined_unit & n_part1_in_model3 < n_part1_counties ~
					"combined unit; some Part I components dropped",
				status == "in both" ~ NA_character_,
        		status == "Part 2 only" & combined_unit ~
					"Virginia/Maui combination area; Part I lost component(s) (no BEA population on raw FIPS",
				status == "Part 2 only" & coalesce(part1_no_expo, FALSE) ~
					"Part 1 had no exposure",
				status == "Part 2 only" & coalesce(part1_no_pop, FALSE) ~
					"Part 1 missing BEA population",
				status == "Part 2 only" & coalesce(part1_no_covs, FALSE) ~
					"Part 1 missing another covariate",
				status == "Part 2 only" & is.na(n_part1_counties) ~
					"not in Part 1 panel",
				status == "Part 1 only" & !coalesce(part2_has_exposure, TRUE) ~
					"Part 2 has no exposure for this unit",
				status == "Part 1 only" ~ "Part 2 incomplete for this unit",
				status == "in neither" & !coalesce(part2_has_exposure, TRUE) ~
					"no exposure in either (Hawaii/Broomfield)",
				.default = "other: inspect")) |>
		select(fips_unit, state_po, status, reason, combined_unit, n_part1_counties, n_part1_in_model3, part2_complete_all6, part1_no_votes, part1_no_expo, part1_no_pop, part1_no_covs) |>
		arrange(status, reason, fips_unit)
}


save_outputs <- function(target_tbl, bridge_tbl, recon_tbl, out_dir) {
	dir.create(out_dir, FALSE, TRUE)
	write_csv(target_tbl, file.path(out_dir, "replication_targets.csv"))
	write_csv(bridge_tbl, file.path(out_dir, "replication_bridge.csv"))
	write_csv(recon_tbl,  file.path(out_dir, "sample_reconciliation.csv"))
	message("Saved Stage 6 tables to ", out_dir)
}


dir.create(paths$out_dir, FALSE, TRUE)
start_qa_log(paths$log_qa)
setFixest_notes(FALSE)

crosswalk   <- read_crosswalk(paths$crosswalk)
unit_lookup <- make_unit_lookup(crosswalk)
combo_units <- unique(crosswalk$unit)

part1 <- load_part1(paths$part1)
fits  <- reproduce_part1(part1)
targets <- build_targets(paths$part1_se)
target_tbl <- compare_targets(fits, targets)
log_qa("1a. Part I targets vs fixest refit (match = within half a unit of the last printed digit)",
		target_tbl |> select(model, se_type, term, estimate, estimate_rep, std_error, std_error_rep, nobs, nobs_rep, match))
log_qa(paste0("1a. All targets matched: ", all(target_tbl$match)))

flip <- feols(model3_formula("I(100 - dem_two_party_share)"), data = fits$iv_data)
log_qa("1b. Model 3 with Republican share (100 - Democratic share) as outcome",
		tibble(	outcome  	= c("Democratic share (Part 1)", "Republican share (Part II)"),
	   			estimate 	= c(coef(fits$m3)[["fit_trade_post"]], coef(flip)[["fit_trade_post"]]),
            	se_county 	= c(se(summary(fits$m3, cluster = ~unit))[["fit_trade_post"]],
                            	se(summary(flip, cluster = ~unit))[["fit_trade_post"]])))

bridge <- build_bridge(fits, paths$returns, paths$panel_part1, paths$panel_main, unit_lookup, combo_units)

log_qa(paste0("2. B1: Part 1 sample rows with no MIT match (dropped): ", bridge$b1_unmatched))
log_qa("2. Bridge, 2000-2020, trade by post-2012 (IV), exposure in $1,000 per worker",
		bridge$table |> mutate(across(c(estimate, se_county, se_state, p_state), \(x) round(x, 4)), 
										first_stage_F = round(first_stage_F, 1)))


log_qa("2. Note", c(
	"Sequential changes; B0 must equal the Part 1 target. B1 isolates the vote source; ",
	"B2 the rebuilt covariates and exposure on Part I's own single-county units;",
	"B3 the added units; B4 only flips the sign; B5 is the NHGIS year mapping. Exposure stays",
	"in Part 1's $1,000 units so the steps are comparable; Part 2 tables report per SD"))


recon <- reconcile_samples(fits, paths$panel_part1, unit_lookup, combo_units)
log_qa("3. Sample reconciliation: units by status", count(recon, status))
log_qa("3. Units not in both samples",
	recon |> filter(status != "in both" | !is.na(reason)) |> count(status, reason))
log_qa("3. Part 1 only and unexplained units (listed in full)",
    recon |> filter(status == "Part I only" | reason == "other: inspect") |>
    	select(fips_unit, state_po, status, reason, n_part1_counties, n_part1_in_model3))

save_outputs(target_tbl, bridge$table, recon, paths$out_dir)