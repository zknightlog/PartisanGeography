# =============================================================================
# 02_clean_returns.R
# Stage 2: clean MIT county presidential returns (2000-2024) and build the
# vote-share outcomes. tidyverse version (replaced the data.table version
# 2026-12-02; see decisions 17-18).
# Run in RStudio with Data490.Rproj open, or from the Data490 folder:
#   Rscript scripts/02_clean_returns.R
# Outputs: 02_intermediate/returns_county_year.{rds,csv}, returns_unit_year.{rds,csv},
#          geo_unit_crosswalk.csv; QA log 00_admin/qa_stage2.txt
# =============================================================================
library(dplyr)
library(tidyr)
library(readr)
library(stringr)
library(tibble)
library(here)

# ---- vars and paths -------------------------------------------------------

paths <- list(
  mit     = here("01_raw", "mit_returns", "countypres_2000-2024.csv"),
  algara  = here("01_raw", "algara_amlani",
                 "dataverse_shareable_presidential_county_returns_1868_2020.Rdata"),
  out_dir = here("02_intermediate"),
  qa_log  = here("00_admin", "qa_stage2.txt")
)

major_parties <- c("DEMOCRAT", "REPUBLICAN")
n_elections   <- 7

fips_recodes <- tribble(
  ~from,     ~to,     ~reason,
  "2938000", "29095", "Kansas City MO reported separately; folded into Jackson County",
  "36000",   "29095", "Kansas City MO, 2024 code; folded into Jackson County",
  "46113",   "46102", "Shannon/Oglala Lakota SD old code; use current 46102",
  "51515",   "51019", "Bedford city VA merged into Bedford County (2013)"
)

# BEA combination areas: each unit and the counties/cities folded into it.
bea_units <- list(
  "51901" = c("51003", "51540"),
  "51903" = c("51005", "51580"),
  "51907" = c("51015", "51790", "51820"),
  "51911" = c("51031", "51680"),
  "51913" = c("51035", "51640"),
  "51918" = c("51053", "51570", "51730"),
  "51919" = c("51059", "51600", "51610"),
  "51921" = c("51069", "51840"),
  "51923" = c("51081", "51595"),
  "51929" = c("51089", "51690"),
  "51931" = c("51095", "51830"),
  "51933" = c("51121", "51750"),
  "51939" = c("51143", "51590"),
  "51941" = c("51149", "51670"),
  "51942" = c("51153", "51683", "51685"),
  "51944" = c("51161", "51775"),
  "51945" = c("51163", "51530", "51678"),
  "51947" = c("51165", "51660"),
  "51949" = c("51175", "51620"),
  "51951" = c("51177", "51630"),
  "51953" = c("51191", "51520"),
  "51955" = c("51195", "51720"),
  "51958" = c("51199", "51735"),
  "15009" = "15005"
)

geo_crosswalk <- enframe(bea_units, name = "unit", value = "fips") |>
  unnest_longer(fips) |>
  mutate(rule = if_else(str_starts(fips, "51"),
                        "BEA Virginia combination area",
                        "BEA combines Kalawao with Maui"))

# ---- Logs ----------------------------------------------------------

start_qa_log <- function(path) {
  write_lines(c("Stage 2 QA log",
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

# ---- Step 1: read and drop rows with no county --------------------------------

read_mit <- function(path) {
  read_csv(
    path,
    col_types = cols(county_fips = col_character(), .default = col_guess()),
    na = "NA",          # keep empty strings as "", the way fread does
    progress = FALSE
  )
}

has_no_county <- function(fips) is.na(fips) | fips == ""

summarize_unassigned <- function(raw) {
  raw |>
    filter(has_no_county(county_fips), party %in% major_parties) |>
    summarize(
      dem = sum(candidatevotes[party == "DEMOCRAT"]),
      rep = sum(candidatevotes[party == "REPUBLICAN"]),
      .by = c(year, state_po, county_name)
    )
}

# ---- Step 2: repair FIPS codes ------------------------------------------------

fix_fips <- function(df, recodes) {
  out <- df |>
    mutate(fips_reported = str_pad(county_fips, width = 5, pad = "0")) |>
    left_join(select(recodes, from, to), join_by(fips_reported == from)) |>
    mutate(county_fips = coalesce(to, fips_reported)) |>
    select(-to)

  stopifnot("Every county_fips must have 5 digits" = all(nchar(out$county_fips) == 5))
  out
}

count_recodes <- function(df, recodes) {
  recodes |> 
  	left_join(count(df, fips_reported, name = "rows"), join_by(from == fips_reported)) |>
  	mutate(rows = replace_na(rows, 0L))
}

# ---- Steps 3-5: ballot modes and split lines ----------------------------------

choose_mode_rule <- function(candidates) {
  candidates |>
    summarize(has_total = any(mode == "TOTAL"), .by = c(year, county_fips)) |>
    mutate(mode_rule = if_else(has_total, "TOTAL", "summed_modes"))
}

compare_total_vs_modes <- function(major) {
  major |>
    mutate(row_type = if_else(mode == "TOTAL", "total", "modes")) |>
    summarize(votes = sum(candidatevotes), .by = c(year, county_fips, party, row_type)) |>
    pivot_wider(names_from = row_type, values_from = votes) |>
    filter(!is.na(total), !is.na(modes))
}

apply_mode_rule <- function(candidates, rule) {
  candidates |>
    inner_join(select(rule, year, county_fips, mode_rule), join_by(year, county_fips)) |>
    filter(mode_rule == "summed_modes" | mode == "TOTAL")
}

# ---- Step 5 (cont.): one row per county-year ------------------------------------

build_county_table <- function(major_kept, other_kept, all_rows, rule) {
  two_party <- major_kept |>
    summarize(votes = sum(candidatevotes), .by = c(year, county_fips, party)) |>
    pivot_wider(names_from = party, values_from = votes, values_fill = 0) |>
    rename(dem = DEMOCRAT, rep = REPUBLICAN)

  third_party <- other_kept |>
    summarize(other = sum(candidatevotes, na.rm = TRUE), .by = c(year, county_fips))

  # totalvotes is repeated on every row of a reporting unit, so take it once per
  # reported FIPS, then add up the units that were folded into one county.
  meta <- all_rows |>
    summarize(
      state_po    = first(state_po),
      county_name = first(county_name),
      totalvotes  = max(totalvotes, na.rm = TRUE),
      .by = c(year, county_fips, fips_reported)
    ) |>
    summarize(
      state_po       = first(state_po),
      county_name    = first(county_name),
      mit_totalvotes = sum(totalvotes),
      .by = c(year, county_fips)
    )

  two_party |>
    left_join(third_party, join_by(year, county_fips)) |>
    mutate(other = replace_na(other, 0)) |>
    inner_join(meta, join_by(year, county_fips)) |>
    inner_join(select(rule, year, county_fips, mode_rule), join_by(year, county_fips)) |>
    rename(fips = county_fips)
}

# ---- Step 6: geography -------------------------------------------------------

add_geography <- function(county, crosswalk) {
  county |>
    left_join(select(crosswalk, fips, unit), join_by(fips)) |>
    mutate(
      fips_unit = coalesce(unit, fips),
      alaska    = as.integer(state_po == "AK"),
      in_sample = as.integer(alaska == 0)
    ) |>
    select(-unit)
}

# ---- Step 7: outcomes ----------------------------------------------------------

add_outcomes <- function(df) {
  df |>
    mutate(
      two_party  = dem + rep,
      total_cand = dem + rep + other,
      r_share    = 100 * rep / two_party,                # main outcome (Part II)
      d_share    = 100 * dem / two_party,                # Part I outcome
      r_margin   = 100 * (rep - dem) / total_cand        # robustness
    )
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

# ---- Step 8: changes and residual swing ---------------------------------------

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

# ---- Step 10: validation against Algara & Amlani --------------------------------

load_algara <- function(path) {
  env <- new.env()
  load(path, envir = env)
  env$pres_elections_release |>
    as_tibble() |>
    filter(election_year >= 2000) |>
    transmute(
      year   = election_year,
      fips   = sprintf("%05d", as.integer(fips)),
      aa_dem = democratic_raw_votes,
      aa_rep = republican_raw_votes
    ) |>
    mutate(fips = if_else(fips == "46113", "46102", fips))
}

compare_to_algara <- function(county, aa) {
  mit <- filter(county, year <= 2020, alaska == 0)

  coverage <- full_join(
    distinct(mit, year, fips) |> mutate(in_mit = TRUE),
    distinct(aa, year, fips)  |> mutate(in_aa = TRUE),
    join_by(year, fips)
  ) |>
    mutate(across(c(in_mit, in_aa), \(x) replace_na(x, FALSE)))

  matched <- inner_join(mit, aa, join_by(year, fips)) |>
    filter(!is.na(aa_dem)) |>
    mutate(aa_d_share = 100 * aa_dem / (aa_dem + aa_rep),
           diff       = d_share - aa_d_share)

  list(
    coverage = coverage |>
      summarize(both     = sum(in_mit & in_aa),
                mit_only = sum(in_mit & !in_aa),
                aa_only  = sum(!in_mit & in_aa), .by = year),
    mismatched_fips = coverage |>
      filter(!(in_mit & in_aa)) |>
      summarize(years = paste(year, collapse = " "), .by = c(fips, in_mit, in_aa)),
    agreement = matched |>
      summarize(corr              = round(cor(d_share, aa_d_share), 5),
                exact_votes       = sum(dem == aa_dem & rep == aa_rep),
                abs_diff_gt_0.5pt = sum(abs(diff) > 0.5),
                max_abs_diff      = round(max(abs(diff)), 2), .by = year),
    largest = matched |>
      slice_max(abs(diff), n = 10, with_ties = FALSE) |>
      transmute(year, fips, state_po, county_name,
                d_share = round(d_share, 2), aa_d_share = round(aa_d_share, 2),
                dem, aa_dem, rep, aa_rep)
  )
}

# ---- Step 11: save --------------------------------------------------------------

save_outputs <- function(county, unit, crosswalk, out_dir) {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  write_rds(county, file.path(out_dir, "returns_county_year.rds"))
  write_csv(county, file.path(out_dir, "returns_county_year.csv"))
  write_rds(unit,   file.path(out_dir, "returns_unit_year.rds"))
  write_csv(unit,   file.path(out_dir, "returns_unit_year.csv"))
  write_csv(crosswalk, file.path(out_dir, "geo_unit_crosswalk.csv"))
  message("Saved: returns_county_year (", nrow(county), " rows), ",
          "returns_unit_year (", nrow(unit), " rows) to ", out_dir)
}

# =============================================================================
# Run
# =============================================================================

start_qa_log(paths$qa_log)

raw <- read_mit(paths$mit)
log_qa("Raw file", sprintf("Rows: %d | version: %s",
                           nrow(raw), paste(unique(raw$version), collapse = ", ")))
log_qa("1. Rows with no county FIPS (dropped)", summarize_unassigned(raw))

returns <- raw |>
  filter(!has_no_county(county_fips)) |>
  fix_fips(fips_recodes)
log_qa("2. FIPS recodes applied", count_recodes(returns, fips_recodes))

candidates <- filter(returns, party != "")
mode_rule  <- choose_mode_rule(candidates)
log_qa("4. Ballot-mode rule by year",
       mode_rule |>
         count(year, mode_rule) |>
         pivot_wider(names_from = mode_rule, values_from = n, values_fill = 0))

both <- compare_total_vs_modes(filter(candidates, party %in% major_parties))
log_qa("4b. County-party-years with both TOTAL and mode rows",
       tibble(n            = nrow(both),
              total_equal  = sum(both$total == both$modes),
              total_bigger = sum(both$total >  both$modes),
              total_less   = sum(both$total <  both$modes)))
log_qa("4c. Cases where TOTAL is less than the sum of modes",
       filter(both, total < modes))

kept       <- apply_mode_rule(candidates, mode_rule)
major_kept <- filter(kept, party %in% major_parties)
other_kept <- filter(kept, !party %in% major_parties)
log_qa("5. County-party-mode cells with more than one line (summed)",
       major_kept |>
         count(year, county_fips, party, mode) |>
         filter(n > 1) |>
         count(year, name = "cells"))

county <- build_county_table(major_kept, other_kept, returns, mode_rule) |>
  add_geography(geo_crosswalk) |>
  add_outcomes() |>
  select(year, fips, fips_unit, state_po, county_name, dem, rep, other,
         two_party, total_cand, mit_totalvotes, r_share, d_share, r_margin,
         mode_rule, alaska, in_sample) |>
  arrange(fips, year)

unit     <- build_unit_table(county)
national <- national_series(unit)
unit     <- add_swings(unit, national)

# ---- Step 9: QA checks ----
log_qa("9a. Units per year",
       left_join(count(county, year, name = "counties"),
                 summarize(unit, units = n(), units_in_sample = sum(in_sample), .by = year),
                 join_by(year)))
log_qa("9b. Units not present in all elections",
       unit |>
         summarize(n_years = n(), years = paste(year, collapse = " "), .by = fips_unit) |>
         filter(n_years < n_elections))
log_qa("9c. Units with missing or impossible shares, or zero D or R votes",
       filter(unit, is.na(r_share) | r_share < 0 | r_share > 100 | dem == 0 | rep == 0) |>
         select(year, fips_unit, state_po, dem, rep))
log_qa("9d. Candidate votes vs MIT totalvotes",
       county |>
         summarize(over = sum(total_cand > mit_totalvotes), n = n(),
                   median_ratio = round(median(total_cand / mit_totalvotes, na.rm = TRUE), 4),
                   .by = year))
log_qa("9e. National two-party totals (all units incl. Alaska)",
       county |>
         summarize(dem = sum(dem), rep = sum(rep),
                   r_two_party = round(100 * sum(rep) / sum(dem + rep), 2), .by = year))
log_qa("9e. Reference", "FEC official 2024: Trump 77,302,580; Harris 75,017,613.")
log_qa("9f. National Republican two-party share and change, analysis sample", national)

# ---- Step 10: validation ----
algara     <- load_algara(paths$algara)
validation <- compare_to_algara(county, algara)
log_qa("10a. MIT vs Algara & Amlani: coverage, 2000-2020 (excl. Alaska)", validation$coverage)
log_qa("10b. FIPS in only one source", validation$mismatched_fips)
log_qa("10c. Agreement by year", validation$agreement)
log_qa("10d. Largest share differences", validation$largest)

save_outputs(county, unit, geo_crosswalk, paths$out_dir)
