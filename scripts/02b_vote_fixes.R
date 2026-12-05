
library(dplyr)
library(tidyr)
library(readr)
library(readxl)
library(stringr)
library(purrr)
library(tibble)
library(here)

out_dir <- here("03_analysis")
fec_dir <- here("01_raw", "fec_certified")

paths <- list(
	county  = here("02_intermediate", "returns_county_year.rds"),
	unit    = here("02_intermediate", "returns_unit_year.rds"),
	algara  = here("01_raw", "algara_amlani",
					"dataverse_shareable_presidential_county_returns_1868_2020.Rdata"),
	out_dir = out_dir,
	qa_log  = here("00_admin", "qa_stage2b.txt")
)

flag_threshold  <- 0.5   
tie_tolerance   <- 0.0001
ny_fusion_years <- c(2004, 2012)

fec_tables <- tribble(
  ~year, ~file,                       ~table,
  2004,  "federalelections2004.xls",  "Table 2. Pres Elec & Pop Vote",
  2008,  "federalelections2008.xls",  "Table 2. Electoral &  Pop Vote",
  2012,  "federalelections2012.xls",  "Table 2. Electoral &  Pop Vote",
  2016,  "federalelections2016.xlsx", "Table 2. Electoral &  Pop Vote",
  2020,  "federalelections2020.xlsx", "3. Table 2 Electoral & Pop Vote"
)
fec_2024_file <- "2024presgeresults.xlsx"


aa_recodes <- tribble(
  ~from,   ~to,
  "46113", "46102",
  "51515", "51019"
)

missing_counties <- tribble(
  ~year, ~fips,   ~fips_unit, ~state_po, ~county_name,
  2000,  "51560", "51903",    "VA",      "CLIFTON FORGE CITY"
)


start_qa_log <- function(path) {
  write_lines(c("Stage 2b QA log (vote fixes)",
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

read_fec_table2 <- function(year, file, sheet) {
  raw <- read_excel(file.path(fec_dir, file), sheet = sheet, col_names = FALSE,
					col_types = "text", .name_repair = ~ paste0("c", seq_along(.x)))
  n_col    <- ncol(raw)
  pop_cols <- c(n_col - 3, n_col - 2)
  headers  <- map_chr(pop_cols, \(j) paste(na.omit(raw[[j]][1:8]), collapse = " "))
  d_col    <- pop_cols[str_detect(headers, fixed("(D)"))]
  r_col    <- pop_cols[str_detect(headers, fixed("(R)"))]
  stopifnot("One D and R column" = length(d_col) == 1 && length(r_col) == 1)

  raw |>
	transmute(state_po = str_remove(str_trim(c1), fixed("*")),
			  fec_dem  = raw[[d_col]],
			  fec_rep  = raw[[r_col]]) |>
	filter(str_detect(state_po, "^[A-Z]{2}$")) |>
	mutate(across(c(fec_dem, fec_rep), \(v) as.numeric(str_remove_all(v, "[^0-9]"))),
		   year = year)
}

read_fec_2024 <- function(file) {
  read_excel(file.path(fec_dir, file), col_types = "text") |>
	transmute(state_po = str_trim(STATE), fec_dem = HARRIS, fec_rep = TRUMP) |>
	filter(str_detect(state_po, "^[A-Z]{2}$")) |>
	mutate(across(c(fec_dem, fec_rep), \(v) as.numeric(str_remove_all(v, "[^0-9]"))),
		   year = 2024)
}

load_algara <- function(path) {
  env <- new.env()
  load(path, envir = env)
  env$pres_elections_release |>
	as_tibble() |>
	filter(election_year >= 2000, state != "AK") |>
	transmute(year     = election_year,
			  fips     = sprintf("%05d", as.integer(fips)),
			  state_po = state,
			  aa_dem   = democratic_raw_votes,
			  aa_rep   = republican_raw_votes,
			  aa_total = raw_county_vote_totals) |>
	left_join(aa_recodes, join_by(fips == from)) |>
	mutate(fips = coalesce(to, fips)) |>
	summarize(aa_dem = sum(aa_dem), aa_rep = sum(aa_rep), aa_total = sum(aa_total),
			  .by = c(year, fips, state_po))
}

compare_sources <- function(county, aa) {
  county |>
	filter(year <= 2020, alaska == 0) |>
	inner_join(select(aa, -state_po), join_by(year, fips)) |>
	mutate(aa_r_share = 100 * aa_rep / (aa_dem + aa_rep),
		   diff       = r_share - aa_r_share,
		   flagged    = abs(diff) > flag_threshold)
}

state_totals <- function(county, aa, fec) {
  mit_tot <- county |>
	filter(alaska == 0) |>
	summarize(mit_dem = sum(dem), mit_rep = sum(rep), .by = c(year, state_po))
  aa_tot <- aa |>
	summarize(aa_dem = sum(aa_dem), aa_rep = sum(aa_rep), .by = c(year, state_po))

  mit_tot |>
	left_join(aa_tot, join_by(year, state_po)) |>
	left_join(fec,    join_by(year, state_po)) |>
	mutate(gap_mit = abs(mit_dem - fec_dem) + abs(mit_rep - fec_rep),
		   gap_aa  = abs(aa_dem  - fec_dem) + abs(aa_rep  - fec_rep))
}

adjudicate <- function(compared, totals) {
  compared |>
	summarize(n_flagged = sum(flagged), .by = c(year, state_po)) |>
	filter(n_flagged > 0) |>
	left_join(totals, join_by(year, state_po)) |>
	mutate(mit_gap_pct = 100 * gap_mit / (fec_dem + fec_rep),
		   winner      = case_when(is.na(fec_dem)                         ~ "no FEC total: keep MIT",
								   gap_mit <= tie_tolerance * (fec_dem + fec_rep) ~ "mit (both match)",
								   gap_aa < gap_mit                       ~ "algara",
								   TRUE                                   ~ "mit"),
		   near_tie  = abs(gap_aa - gap_mit) < 0.1 * pmax(gap_aa, gap_mit)) |>
	arrange(year, state_po)
}


choose_fixes <- function(compared, decisions) {
  ny <- compared |>
	filter(state_po == "NY", year %in% ny_fusion_years) |>
	mutate(fix_type = "ny_fusion")

  typos <- compared |>
	filter(flagged, !(state_po == "NY" & year %in% ny_fusion_years)) |>
	semi_join(filter(decisions, winner == "algara"), join_by(year, state_po)) |>
	mutate(fix_type = "adjudicated")

  bind_rows(ny, typos) |>
	select(year, fips, state_po, county_name, fix_type,
		   old_dem = dem, old_rep = rep, new_dem = aa_dem, new_rep = aa_rep,
		   old_r_share = r_share, new_r_share = aa_r_share)
}

add_outcomes <- function(df) {
  df |>
	mutate(
	  two_party  = dem + rep,
	  total_cand = dem + rep + other,
	  r_share    = 100 * rep / two_party,
	  d_share    = 100 * dem / two_party,
	  r_margin   = 100 * (rep - dem) / total_cand
	)
}

apply_fixes <- function(county, fixes) {
	county |>
		left_join(select(fixes, year, fips, fix_type, new_dem, new_rep), join_by(year, fips)) |>
		mutate(
		other = case_when(fix_type == "ny_fusion" ~ total_cand - new_dem - new_rep,
							TRUE                    ~ other),
		dem   = coalesce(new_dem, dem),
		rep   = coalesce(new_rep, rep)
		) |>
		select(-new_dem, -new_rep) |>
		add_outcomes() |>
		mutate(vote_fix = replace_na(fix_type, "none")) |>
		select(-fix_type)
}


add_missing_counties <- function(county, aa, missing) {
	added <- missing |>
	inner_join(select(aa, year, fips, aa_dem, aa_rep, aa_total), join_by(year, fips)) |>
	transmute(year, fips, fips_unit, state_po, county_name,
			  dem = aa_dem, rep = aa_rep, other = aa_total - aa_dem - aa_rep,
			  mit_totalvotes = aa_total, mode_rule = "added_from_algara",
			  alaska = 0L, in_sample = 1L, vote_fix = "missing_county") |>
	add_outcomes()
	stopifnot("Every missing county found in Algara and Amlani" = nrow(added) == nrow(missing),
			"Missing county is not already in MIT" =
			nrow(semi_join(added, county, join_by(year, fips))) == 0)

	bind_rows(county, added) |>
		select(all_of(names(county))) |>
		arrange(fips, year)
}

missing_fix_rows <- function(county, missing) {
	county |>
		semi_join(missing, join_by(year, fips)) |>
		transmute(year, fips, state_po, county_name, fix_type = "missing_county",
			old_dem = NA_real_, old_rep = NA_real_, new_dem = dem, new_rep = rep,
			old_r_share = NA_real_, new_r_share = r_share)
}


build_unit_table <- function(county) {
  county |>
	summarize(
		state_po       = first(state_po),
		dem            = sum(dem),
		rep            = sum(rep),
		other          = sum(other),
		mit_totalvotes = sum(mit_totalvotes),
		n_components   = n(),
		alaska         = max(alaska),
		in_sample      = min(in_sample),
		.by = c(year, fips_unit)
	) |>
	add_outcomes() |>
	arrange(fips_unit, year)
}

national_series <- function(unit) {
  unit |>
	filter(in_sample == 1) |>
	summarize(nat_r_share = 100 * sum(rep) / sum(two_party), .by = year) |>
	arrange(year) |>
	mutate(nat_change = nat_r_share - lag(nat_r_share))
}

add_swings <- function(unit, national) {
  unit |>
	mutate(d_r_share = r_share - lag(r_share, order_by = year), .by = fips_unit) |>
	left_join(national, join_by(year)) |>
	mutate(resid_swing = d_r_share - nat_change) |>
	arrange(fips_unit, year)
}

rebuild_units <- function(county) {
  unit <- build_unit_table(county)
  add_swings(unit, national_series(unit))
}

save_outputs <- function(county, unit, fixes, fec, out_dir) {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  write_rds(county, file.path(out_dir, "returns_county_year_fixed.rds"))
  write_csv(county, file.path(out_dir, "returns_county_year_fixed.csv"))
  write_rds(unit,   file.path(out_dir, "returns_unit_year_fixed.rds"))
  write_csv(unit,   file.path(out_dir, "returns_unit_year_fixed.csv"))
  write_csv(fixes,  file.path(out_dir, "vote_fixes.csv"))
  write_csv(fec,    file.path(out_dir, "fec_state_totals.csv"))
  message("Saved fixed returns, vote_fixes.csv (", nrow(fixes), " rows) and ",
		  "fec_state_totals.csv to ", out_dir)
}


start_qa_log(paths$qa_log)

county_old <- readRDS(paths$county)
unit_old   <- readRDS(paths$unit)

fec <- bind_rows(pmap(fec_tables, read_fec_table2), read_fec_2024(fec_2024_file))
log_qa("1. FEC certified totals parsed (states + DC per year)", count(fec, year))

rebuild_check <- all.equal(rebuild_units(county_old), unit_old, check.attributes = FALSE)
log_qa("2. Unit table rebuilt from unchanged county rows equals Stage 2 output",
	   as.character(isTRUE(rebuild_check)))
stopifnot("Rebuild must match Stage 2" = isTRUE(rebuild_check))

aa <- load_algara(paths$algara)

compared <- compare_sources(county_old, aa)
log_qa("3. County-years with |MIT - Algara and Amlani| > 0.5 pts in Republican share",
	   compared |> summarize(matched = n(), flagged = sum(flagged), .by = year))

totals    <- state_totals(county_old, aa, fec)
decisions <- adjudicate(compared, totals)
log_qa("4. State-years with a flagged county: state D+R gap to FEC, and the winner",
	   decisions |>
		 mutate(mit_gap_pct = round(mit_gap_pct, 4)) |>
		 select(year, state_po, n_flagged, gap_mit, gap_aa, mit_gap_pct, winner, near_tie))

fixes  <- choose_fixes(compared, decisions)
county <- apply_fixes(county_old, fixes) |>
  add_missing_counties(aa, missing_counties)
fixes  <- bind_rows(fixes, missing_fix_rows(county, missing_counties))
unit   <- rebuild_units(county)

log_qa("5a. Changed county-years by type and year",
	   count(fixes, fix_type, year))
log_qa("5b. Adjudicated county-years",
	   fixes |>
		 filter(fix_type == "adjudicated") |>
		 mutate(across(c(old_r_share, new_r_share), \(x) round(x, 2))) |>
		 arrange(year, state_po, fips))
log_qa("5c. New York fix: Republican share change across 62 counties",
	   fixes |>
		 filter(fix_type == "ny_fusion") |>
		 summarize(counties     = n(),
				   mean_change  = round(mean(new_r_share - old_r_share), 2),
				   min_change   = round(min(new_r_share - old_r_share), 2),
				   max_change   = round(max(new_r_share - old_r_share), 2),
				   .by = year))
log_qa("5d. Counties added from Algara and Amlani (missing from MIT)",
	   filter(fixes, fix_type == "missing_county"))
log_qa("5e. Fusion fix leaves no negative OTHER",
	   as.character(all(county$other >= 0)))
stopifnot("OTHER must stay non-negative" = all(county$other >= 0))

after <- state_totals(county, aa, fec) |>
  select(year, state_po, gap_after = gap_mit)
log_qa("6a. Changed state-years: MIT gap to FEC before and after",
	   decisions |>
		 filter(winner == "algara" | (state_po == "NY" & year %in% ny_fusion_years)) |>
		 select(year, state_po, gap_before = gap_mit) |>
		 bind_rows(totals |>
					 filter(state_po == "NY", year %in% ny_fusion_years) |>
					 select(year, state_po, gap_before = gap_mit)) |>
		 distinct(year, state_po, .keep_all = TRUE) |>
		 left_join(after, join_by(year, state_po)) |>
		 arrange(year, state_po))
log_qa("6b. Flagged county-years left",
	   compare_sources(county, aa) |>
		 filter(flagged) |>
		 count(year, state_po, name = "flagged_left"))
log_qa("6c. 2000 values: MIT and Algara and Amlani after the fixes",
	   compare_sources(county, aa) |>
		 filter(year == 2000) |>
		 summarize(counties = n(), exact_votes = sum(dem == aa_dem & rep == aa_rep),
				   corr = round(cor(r_share, aa_r_share), 6),
				   flagged = sum(flagged), max_abs_diff = round(max(abs(diff)), 3)))
log_qa("6d. National Republican two-party share, before and after",
	   national_series(build_unit_table(county_old)) |>
		 select(year, before = nat_r_share) |>
		 left_join(select(national_series(build_unit_table(county)), year, after = nat_r_share),
				   join_by(year)) |>
		 mutate(change = after - before, across(c(before, after), \(x) round(x, 3))))
log_qa("6e. Analysis units whose r_share changed, by year",
	   unit |>
		 select(fips_unit, year, r_share_new = r_share) |>
		 left_join(select(unit_old, fips_unit, year, r_share_old = r_share),
				   join_by(fips_unit, year)) |>
		 filter(abs(r_share_new - r_share_old) > 1e-9) |>
		 summarize(units = n(), max_abs_change = round(max(abs(r_share_new - r_share_old)), 2),
				   .by = year))

log_qa("7. 2024 MIT state totals against FEC (states more than 0.5% off on D or R)",
	   state_totals(filter(county, year == 2024), aa, filter(fec, year == 2024)) |>
		 mutate(dem_pct_off = round(100 * (mit_dem - fec_dem) / fec_dem, 2),
				rep_pct_off = round(100 * (mit_rep - fec_rep) / fec_rep, 2)) |>
		 filter(abs(dem_pct_off) > 0.5 | abs(rep_pct_off) > 0.5) |>
		 select(state_po, mit_dem, fec_dem, dem_pct_off, mit_rep, fec_rep, rep_pct_off))

save_outputs(county, unit, fixes, fec, paths$out_dir)
