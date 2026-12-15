library(dplyr)
library(tidyr)
library(readr)
library(haven)
library(tibble)
library(here)

out_dir <- here("03_analysis")

paths <- list(
	panel     = file.path(out_dir, "panel_main.rds"),
	crosswalk = here("02_intermediate", "geo_unit_crosswalk.csv"),
	algara    = here("01_raw", "algara_amlani",
					"dataverse_shareable_presidential_county_returns_1868_2020.Rdata"),
	autor     = here("01_raw", "adh_2020_replication", "president_2000_2016.dta"),
	out_dir   = out_dir,
	qa_log    = here("00_admin", "qa_stage5b.txt")
)

lead_years <- c(1992, 1996)
all_years  <- c(lead_years, seq(2000, 2024, by = 4))

old_codes <- tribble(
	~fips,   ~fips_unit, ~reason,
	"12025", "12086",    "Dade FL to Miami-Dade (1997)",
	"46113", "46102",    "Shannon SD renamed Oglala Lakota (2015)",
	"51515", "51019",    "Bedford city VA into Bedford County",
	"51560", "51903",    "Clifton Forge VA into Alleghany (2001), BEA area 51903",
	"51780", "51083",    "South Boston VA into Halifax County (1995)"
)


divisions <- tribble(
	~division,         ~states,
	"new_england",     c("CT", "ME", "MA", "NH", "RI", "VT"),
	"mid_atlantic",    c("NJ", "NY", "PA"),
	"en_central",      c("IL", "IN", "MI", "OH", "WI"),
	"wn_central",      c("IA", "KS", "MN", "MO", "NE", "ND", "SD"),
	"s_atlantic",      c("DE", "DC", "FL", "GA", "MD", "NC", "SC", "VA", "WV"),
	"es_central",      c("AL", "KY", "MS", "TN"),
	"ws_central",      c("AR", "LA", "OK", "TX"),
	"mountain",        c("AZ", "CO", "ID", "MT", "NV", "NM", "UT", "WY"),
	"pacific",         c("AK", "CA", "HI", "OR", "WA")
	) |>
unnest_longer(states, values_to = "state_po")


unit_cols <- c("fips_unit", "state_po", "czone", "exposure", "instrument",
			"manuf_share", "votes_2000", "has_exposure", "z_exposure",
			"z_instrument", "z_manuf_share", "majority_white_2000")



baseline_vars <- c("poverty_rate", "log_median_income", "log_density", "college_share",
				"grad_share", "pct_nh_white", "pct_black", "pct_hispanic", "median_age")



start_qa_log <- function(path) {
	write_lines(c("Stage 5b QA log (votes-only panel with 1992 and 1996 leads)",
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



load_algara_leads <- function(path, crosswalk) {
	env <- new.env()
	load(path, envir = env)
	env$pres_elections_release |>
		as_tibble() |>
		filter(election_year %in% c(lead_years, 2000), state != "AK") |>
		transmute(year = election_year,
				fips = sprintf("%05d", as.integer(fips)),
				dem  = democratic_raw_votes,
				rep  = republican_raw_votes) |>
		left_join(select(old_codes, fips, old_unit = fips_unit), join_by(fips)) |>
		left_join(select(crosswalk, fips, bea_unit = unit), join_by(fips)) |>
		mutate(fips_unit = coalesce(old_unit, bea_unit, fips)) |>
		summarize(dem = sum(dem), rep = sum(rep), n_counties = n(), .by = c(year, fips_unit)) |>
		mutate(two_party = dem + rep, r_share = 100 * rep / two_party)
}


unit_attributes <- function(panel) {
	base <- panel |>
		filter(year == 2000) |>
		select(fips_unit, all_of(baseline_vars)) |>
		rename_with(\(x) paste0("base_", x), -fips_unit)

	panel |>
		filter(year == 2000) |>
		select(all_of(unit_cols)) |>
		left_join(base, join_by(fips_unit)) |>
		left_join(divisions, join_by(state_po))
}


build_leads_panel <- function(panel, aa, units) {
	votes_aa <- aa |>
		filter(year %in% lead_years) |>
		select(fips_unit, year, dem, rep, two_party, r_share) |>
		mutate(vote_source = "algara_amlani")

	votes_mit <- panel |>
		select(fips_unit, year, dem, rep, two_party, r_share) |>
		mutate(vote_source = "mit_fixed")

	expand_grid(fips_unit = units$fips_unit, year = all_years) |>
		left_join(bind_rows(votes_aa, votes_mit), join_by(fips_unit, year)) |>
		left_join(units, join_by(fips_unit)) |>
		add_event_columns() |>
		mutate(has_votes = as.integer(!is.na(r_share)),
			complete  = as.integer(has_votes == 1 & has_exposure == 1 &
									if_all(starts_with("base_"), \(x) !is.na(x)))) |>
	relocate(fips_unit, state_po, division, year) |>
	arrange(fips_unit, year)
}

add_event_columns <- function(df) {
	for (y in setdiff(all_years, 2000)) {
		df[[paste0("expo_x", y)]] <- if_else(df$year == y, df$z_exposure,   0)
		df[[paste0("inst_x", y)]] <- if_else(df$year == y, df$z_instrument, 0)
	}
	df
}


check_division <- function(units, autor_path) {
	autor <- read_dta(autor_path) |>
		transmute(fips_unit = sprintf("%05d", as.integer(cty_fips)),
				reg_midatl, reg_encen, reg_wncen, reg_satl, reg_escen,
				reg_wscen, reg_mount, reg_pacif) |>
		pivot_longer(-fips_unit, names_to = "reg", values_to = "on") |>
		summarize(autor_division = if (any(on == 1)) reg[on == 1][1] else "reg_newengland",
				.by = fips_unit)
	lookup <- c(new_england = "reg_newengland", mid_atlantic = "reg_midatl",
				en_central = "reg_encen", wn_central = "reg_wncen", s_atlantic = "reg_satl",
				es_central = "reg_escen", ws_central = "reg_wscen", mountain = "reg_mount",
				pacific = "reg_pacif")
	units |>
		inner_join(autor, join_by(fips_unit)) |>
		summarize(units_checked = n(),
				agree = sum(lookup[division] == autor_division))
}

compare_2000 <- function(aa, panel) {
	aa |>
		filter(year == 2000) |>
		select(fips_unit, aa_r_share = r_share) |>
		inner_join(filter(panel, year == 2000) |> select(fips_unit, r_share), join_by(fips_unit)) |>
		mutate(diff = r_share - aa_r_share) |>
		summarize(units = n(), corr = round(cor(r_share, aa_r_share), 6),
				over_0.5pt = sum(abs(diff) > 0.5), max_abs_diff = round(max(abs(diff)), 3))
}


save_outputs <- function(leads, out_dir) {
	write_rds(leads, file.path(out_dir, "panel_leads.rds"))
	write_csv(leads, file.path(out_dir, "panel_leads.csv"))
	message("Saved panel_leads (", nrow(leads), " rows) to ", out_dir)
}



start_qa_log(paths$qa_log)

panel     <- readRDS(paths$panel)
crosswalk <- read_csv(paths$crosswalk, col_types = cols(.default = col_character()))
aa        <- load_algara_leads(paths$algara, crosswalk)
units     <- unit_attributes(panel)

log_qa("1. 1990s codes recoded to Part 2 units", old_codes)
log_qa("2. Algara and Amlani units per year, and units not in the Part 2 panel",
	aa |>
		summarize(n_units = n(),
				not_in_panel = sum(!fips_unit %in% units$fips_unit),
				combined_rows = sum(n_counties > 1), .by = year))
log_qa("3. Part 2 units with no 1992 or 1996 votes",
	units |>
		select(fips_unit, state_po) |>
		cross_join(tibble(year = lead_years)) |>
		anti_join(aa, join_by(fips_unit, year)))
log_qa("4. 2000 Republican share: Algara and Amlani vs the fixed MIT panel",
	compare_2000(aa, panel))
log_qa("5. Census division vs Autor et al. reg_* dummies (single matches by FIPS)",
	check_division(units, paths$autor))

leads <- build_leads_panel(panel, aa, units)

stopifnot("Unit-year key is unique" = anyDuplicated(leads[c("fips_unit", "year")]) == 0,
		"Votes 2000-2024 equal the Stage 5 panel" =
			isTRUE(all.equal(leads$r_share[leads$year >= 2000],
							arrange(panel, fips_unit, year)$r_share)))

log_qa("6. Rows, units and complete rows by year",
	leads |>
		summarize(rows = n(), with_votes = sum(has_votes), complete = sum(complete),
				mean_r_share = round(mean(r_share, na.rm = TRUE), 2), .by = year))
log_qa("7. Event-study columns: each expo_xYYYY equals z_exposure in its own year only",
	tibble(check = "max |expo_xYYYY - z_exposure| in year YYYY, and max |expo_xYYYY| elsewhere",
			own_year = max(sapply(setdiff(all_years, 2000), \(y)
				max(abs(leads[[paste0("expo_x", y)]][leads$year == y] -
						leads$z_exposure[leads$year == y]), na.rm = TRUE))),
			other_years = max(sapply(setdiff(all_years, 2000), \(y)
				max(abs(leads[[paste0("expo_x", y)]][leads$year != y]), na.rm = TRUE)))))
log_qa("8. Columns", names(leads))

save_outputs(leads, paths$out_dir)
