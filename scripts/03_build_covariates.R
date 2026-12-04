# =============================================================================
# 03_build_covariates.R
# Stage 3: build time-varying covariates on the Stage 2 analysis units.
# Inputs : SAIPE county files 2000-2024 (poverty, median household income)
#          BEA CAINC1 (population, per capita income)
#          2020 Census Gazetteer (land area)
#          NHGIS time series B85 (education), CV4 (race/ethnicity), AR9 (median age)
#          Stage 2: returns_unit_year.rds, geo_unit_crosswalk.csv
# Outputs: 02_intermediate/covariates_main.{rds,csv}   unit x election, main year mapping
#          02_intermediate/covariates_partI.{rds,csv}  unit x election, Part I mapping
#          00_admin/qa_stage3.txt
# =============================================================================
library(dplyr)
library(tidyr)
library(readr)
library(readxl)
library(stringr)
library(purrr)
library(tibble)
library(here)

# ---- vars and paths ----------------------------------------------------------

saipe_dir <- here("01_raw", "saipe")
nhgis_dir <- here("01_raw", "nhgis")

paths <- list(
  saipe = c(
    "2000" = file.path(saipe_dir, "est00all.dat"),
    "2004" = file.path(saipe_dir, "est04all.xls"),
    "2008" = file.path(saipe_dir, "est08all.xls"),
    "2012" = file.path(saipe_dir, "est12all.xls"),
    "2016" = file.path(saipe_dir, "est16all.xls"),
    "2020" = file.path(saipe_dir, "est20all.xls"),
    "2024" = file.path(saipe_dir, "est24all.xls")
  ),
  bea        = here("01_raw", "bea_cainc", "CAINC1__ALL_AREAS_1969_2024.csv"),
  gazetteer  = here("01_raw", "census_gazetteer",
                    "2020_Gaz_counties_national.txt"),
  nhgis_educ = file.path(nhgis_dir, "nhgis0005_ts_nominal_county.csv"),
  nhgis_race = file.path(nhgis_dir, "nhgis0006_ts_nominal_county.csv"),
  nhgis_age  = file.path(nhgis_dir, "nhgis0007_ts_nominal_county.csv"),
  returns    = here("02_intermediate", "returns_unit_year.rds"),
  crosswalk  = here("02_intermediate", "geo_unit_crosswalk.csv"),
  part1      = here("01_raw", "part1", "Code", "panel_final.rds"),
  out_dir    = here("02_intermediate"),
  qa_log     = here("02_intermediate", "qa_stage3.txt")
)

elections <- seq(2000L, 2024L, by = 4L)

# Codes that appear in the covariate sources but not in the Stage 2 crosswalk.
extra_unit_codes <- tribble(
  ~fips,   ~unit,   ~reason,
  "46113", "46102", "Shannon County SD, old code (Oglala Lakota since 2015)",
  "51515", "51019", "Bedford city VA, folded into Bedford County",
  "51560", "51903", "Clifton Forge VA, a city until 2001, now in the Alleghany area",
  "12025", "12086", "Dade County FL, old code (Miami-Dade)",
  "15901", "15009", "BEA's code for Maui + Kalawao"
)

# NHGIS column codes, renamed to something readable (codebooks B85.txt, CV4.txt).
educ_codes <- c(
  ed_lt9 = "B85AA", ed_9to12 = "B85AB", ed_hs = "B85AC", ed_some_col = "B85AD",
  ed_assoc = "B85AE", ed_ba = "B85AF", ed_grad = "B85AG"
)
race_codes <- c(
  nh_white = "CV4AA", nh_black = "CV4AB", nh_aian_api = "CV4AC", nh_other = "CV4AD",
  nh_multi = "CV4AE", h_white = "CV4AF", h_black = "CV4AG", h_aian_api = "CV4AH",
  h_other = "CV4AI", h_multi = "CV4AJ"
)

# Which NHGIS window(s) feed each election, and with what weight (decision 6).
# 2004 is the midpoint of Census 2000 and ACS 2006-2010.
year_map_main <- tribble(
  ~year, ~nhgis_year,  ~weight,
  2000L, "2000",       1,
  2004L, "2000",       0.5,
  2004L, "2006-2010",  0.5,
  2008L, "2006-2010",  1,
  2012L, "2008-2012",  1,
  2016L, "2012-2016",  1,
  2020L, "2016-2020",  1,
  2024L, "2020-2024",  1
)
year_map_part1 <- tribble(
  ~year, ~nhgis_year,  ~weight,
  2000L, "2000",       1,
  2004L, "2000",       1,
  2008L, "2008-2012",  1,
  2012L, "2012-2016",  1,
  2016L, "2016-2020",  1,
  2020L, "2016-2020",  1
)

# Connecticut 2024: latest source year that still uses the old counties (decisions 3, 15).
ct_carry_from <- list(saipe = 2020L, bea = 2023L, nhgis = "2017-2021")

nhgis_vars <- c("college_share", "grad_share", "pct_nh_white", "pct_black",
                "pct_hispanic", "median_age")
z_vars     <- c("poverty_rate", "log_median_income", "log_pop", "log_density",
                "college_share", "grad_share", "pct_nh_white", "pct_black",
                "pct_hispanic", "median_age")
core_vars  <- c("poverty_rate", "median_income", "population", "land_sqmi",
                "college_share", "pct_nh_white", "median_age")

# ---- Logs and helpers ----------------------------------------------------------

start_qa_log <- function(path) {
  write_lines(c("Stage 3 QA log",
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

# "12,345" or "(D)" -> number or NA
to_number <- function(x) suppressWarnings(as.numeric(str_remove_all(x, ",")))

# "1" -> "01"; text such as footnotes becomes "NA" and is filtered out later
pad_code <- function(x, width) suppressWarnings(str_pad(as.integer(x), width, pad = "0"))

# Weighted mean that skips pairs where either value or weight is missing.
weighted_mean <- function(x, w) {
  ok <- !is.na(x) & !is.na(w)
  if (!any(ok)) return(NA_real_)
  sum(x[ok] * w[ok]) / sum(w[ok])
}

make_unit_lookup <- function(crosswalk_path, extra) {
  read_csv(crosswalk_path, col_types = cols(.default = col_character())) |>
    select(fips, unit) |>
    bind_rows(select(extra, fips, unit))
}

# Counties not in the lookup are their own unit.
add_unit <- function(df, lookup, fips_col = fips) {
  df |>
    left_join(lookup, join_by({{ fips_col }} == fips)) |>
    mutate(fips_unit = coalesce(unit, {{ fips_col }})) |>
    select(-unit)
}

# ---- Step 1: SAIPE poverty and median household income --------------------------

# 2004 onward: Excel, with a few title rows above the header.
read_saipe_xls <- function(path, year) {
  top        <- read_excel(path, col_names = FALSE, n_max = 6, .name_repair = "minimal")
  header_row <- detect_index(seq_len(nrow(top)),
                             \(i) any(str_detect(unlist(top[i, ]), "^State FIPS"), na.rm = TRUE))

  raw  <- read_excel(path, skip = header_row - 1, col_types = "text", .name_repair = "minimal")
  pick <- function(pattern) raw[[str_which(names(raw), pattern)[1]]]

  tibble(
    st     = pick("^State FIPS"),
    co     = pick("^County FIPS"),
    pov_n  = pick("^Poverty Estimate,? All Ages"),
    pov_rt = pick("^Poverty Percent,? All Ages"),
    medinc = pick("^Median Household Income"),
    year   = year
  )
}

# 2000: fixed-order text fields separated by spaces, county name last.
read_saipe_dat <- function(path, year) {
  fields <- str_split(str_trim(read_lines(path)), "\\s+")
  tibble(
    st     = map_chr(fields, 1),
    co     = map_chr(fields, 2),
    pov_n  = map_chr(fields, 3),
    pov_rt = map_chr(fields, 6),
    medinc = map_chr(fields, 21),
    year   = year
  )
}

read_saipe <- function(path, year) {
  if (str_ends(path, "\\.dat")) read_saipe_dat(path, year) else read_saipe_xls(path, year)
}

clean_saipe <- function(raw) {
  raw |>
    mutate(st = pad_code(st, 2), co = pad_code(co, 3)) |>
    filter(!is.na(st), !is.na(co), co != "000") |>          # drop US, state and footnote rows
    mutate(across(c(pov_n, pov_rt, medinc), to_number),
           fips         = str_c(st, co),
           pov_universe = pov_n / (pov_rt / 100))           # people the rate is out of
}

saipe_to_units <- function(saipe, lookup) {
  saipe |>
    add_unit(lookup) |>
    summarize(
      # one county: keep the published rate; several: pool the counts
      poverty_rate  = if (n() == 1) first(pov_rt)
                      else 100 * sum(pov_n, na.rm = TRUE) / sum(pov_universe, na.rm = TRUE),
      median_income = weighted_mean(medinc, pov_universe),
      .by = c(fips_unit, year)
    )
}

# ---- Step 2: BEA population and per capita income --------------------------------

read_bea <- function(path) {
  read_csv(path, col_types = cols(.default = col_character()), progress = FALSE) |>
    suppressWarnings() |>                                   # footer notes have 1 column
    mutate(GeoFIPS = str_trim(str_remove_all(GeoFIPS, '"'))) |>
    filter(nchar(GeoFIPS) == 5, str_sub(GeoFIPS, 3, 5) != "000", LineCode %in% c("2", "3")) |>
    select(GeoFIPS, GeoName, LineCode, all_of(as.character(2000:2024))) |>
    pivot_longer(all_of(as.character(2000:2024)), names_to = "year", values_to = "value",
                 names_transform = as.integer, values_transform = to_number) |>
    pivot_wider(names_from = LineCode, values_from = value) |>
    rename(population = `2`, pc_income = `3`)
}

bea_to_units <- function(bea, lookup) {
  bea |>
    filter(!is.na(population)) |>
    add_unit(lookup, fips_col = GeoFIPS) |>
    summarize(population = sum(population),
              pc_income  = weighted_mean(pc_income, population),
              .by = c(fips_unit, year))
}

# ---- Step 3: land area ------------------------------------------------------------

read_land_area <- function(path, lookup) {
  read_tsv(path, col_types = cols(GEOID = col_character(), .default = col_guess()),
           progress = FALSE) |>
    rename_with(str_trim) |>                                # last header has trailing spaces
    transmute(fips = str_pad(GEOID, 5, pad = "0"), land_sqmi = as.numeric(ALAND_SQMI)) |>
    add_unit(lookup) |>
    summarize(land_sqmi = sum(land_sqmi), .by = fips_unit)
}

# ---- Step 4: NHGIS education, race/ethnicity, median age -----------------------------

read_nhgis <- function(path) {
  read_csv(path, col_types = cols(.default = col_character()),
           locale = locale(encoding = "latin1"), progress = FALSE) |>
    filter(STATEFP != "72") |>                              # drop Puerto Rico
    mutate(fips = str_c(STATEFP, COUNTYFP))
}

read_nhgis_all <- function() {
  educ <- read_nhgis(paths$nhgis_educ) |>
    select(fips, YEAR, all_of(educ_codes)) |>
    mutate(across(all_of(names(educ_codes)), as.numeric))

  race <- read_nhgis(paths$nhgis_race) |>
    select(fips, YEAR, all_of(race_codes)) |>
    mutate(across(all_of(names(race_codes)), \(x) replace_na(as.numeric(x), 0)))  # 1990 has no "two or more"

  age <- read_nhgis(paths$nhgis_age) |>
    transmute(fips, YEAR, median_age = as.numeric(AR9AA))

  educ |>
    full_join(race, join_by(fips, YEAR)) |>
    full_join(age,  join_by(fips, YEAR))
}

nhgis_to_units <- function(nh, lookup) {
  count_cols <- c(names(educ_codes), names(race_codes))

  nh |>
    add_unit(lookup) |>
    mutate(pop_race = rowSums(pick(all_of(names(race_codes))))) |>
    summarize(
      median_age = weighted_mean(median_age, pop_race),     # before pop_race is summed
      across(all_of(c(count_cols, "pop_race")), \(x) sum(x, na.rm = TRUE)),
      .by = c(fips_unit, YEAR)
    ) |>
    mutate(
      ed_total      = ed_lt9 + ed_9to12 + ed_hs + ed_some_col + ed_assoc + ed_ba + ed_grad,
      race_total    = nh_white + nh_black + nh_aian_api + nh_other + nh_multi +
                      h_white + h_black + h_aian_api + h_other + h_multi,
      college_share = 100 * (ed_ba + ed_grad) / ed_total,
      grad_share    = 100 * ed_grad / ed_total,
      pct_nh_white  = 100 * nh_white / race_total,
      pct_black     = 100 * nh_black / race_total,
      pct_hispanic  = 100 * (h_white + h_black + h_aian_api + h_other + h_multi) / race_total
    ) |>
    select(fips_unit, YEAR, all_of(nhgis_vars))
}

# ---- Step 5: put each source on the election years ----------------------------------

# Each election's value is the weighted sum of its NHGIS window(s). A missing
# window leaves the result NA instead of a half-weighted value.
nhgis_on_elections <- function(nh_units, year_map) {
  year_map |>
    inner_join(nh_units, join_by(nhgis_year == YEAR), relationship = "many-to-many") |>
    summarize(
      across(all_of(nhgis_vars), \(x) sum(weight * x)),
      weight_found = sum(weight),
      .by = c(fips_unit, year)
    ) |>
    mutate(across(all_of(nhgis_vars), \(x) if_else(weight_found < 1, NA_real_, x))) |>
    select(-weight_found)
}

# Connecticut 2024 rows: the latest values that still use the old counties.
ct_2024_values <- function(ct_units, saipe_u, bea_u, nh_u) {
  pull_year <- function(df, year_col, from, vars) {
    df |>
      filter(fips_unit %in% ct_units, {{ year_col }} == from) |>
      select(fips_unit, all_of(vars))
  }
  tibble(fips_unit = ct_units, year = 2024L) |>
    left_join(pull_year(saipe_u, year, ct_carry_from$saipe, c("poverty_rate", "median_income")),
              join_by(fips_unit)) |>
    left_join(pull_year(bea_u, year, ct_carry_from$bea, c("population", "pc_income")),
              join_by(fips_unit)) |>
    left_join(pull_year(nh_u, YEAR, ct_carry_from$nhgis, nhgis_vars),
              join_by(fips_unit))
}

zscore <- function(x) (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)

build_covariates <- function(year_map, units, saipe_u, bea_u, land_u, nh_u) {
  ct_units <- units |> filter(state_po == "CT") |> pull(fips_unit)

  expand_grid(fips_unit = units$fips_unit, year = unique(year_map$year)) |>
    left_join(units, join_by(fips_unit)) |>
    left_join(nhgis_on_elections(nh_u, year_map), join_by(fips_unit, year)) |>
    left_join(saipe_u, join_by(fips_unit, year)) |>
    left_join(bea_u,   join_by(fips_unit, year)) |>
    left_join(land_u,  join_by(fips_unit)) |>
    rows_update(ct_2024_values(ct_units, saipe_u, bea_u, nh_u),
                by = c("fips_unit", "year"), unmatched = "ignore") |>
    mutate(
      ct_carried        = as.integer(state_po == "CT" & year == 2024L),
      pop_density       = population / land_sqmi,
      log_pop           = log(population),
      log_density       = log(population / land_sqmi),
      log_median_income = log(median_income),
      across(all_of(z_vars), zscore, .names = "z_{.col}")    # pooled over all unit-years
    ) |>
    relocate(state_po, .after = year) |>
    arrange(fips_unit, year)
}

log_coverage <- function(cov, label) {
  log_qa(paste0("5. Missing values by year, ", label, " mapping"),
         cov |>
           summarize(across(c(poverty_rate, median_income, population, land_sqmi,
                              college_share, grad_share, pct_nh_white, pct_hispanic,
                              median_age), \(x) sum(is.na(x))), .by = year))
  log_qa(paste0("5. Units with any missing core covariate, ", label, " mapping"),
         cov |>
           filter(if_any(all_of(core_vars), is.na)) |>
           summarize(years = str_c(year, collapse = " "), .by = c(fips_unit, state_po)))
}

# ---- Step 7: rebuild check against Part I ---------------------------------------------

load_part1 <- function(path) {
  readRDS(path) |>
    as_tibble() |>
    filter(year >= 2000) |>
    select(fips, year, poverty_rate, median_income, population, college_share,
           pct_nh_white, pct_black, pct_hispanic, median_age)
}

compare_to_part1 <- function(cov_part1, part1, exclude_units) {
  vars <- setdiff(names(part1), c("fips", "year"))

  matched <- cov_part1 |>
    inner_join(part1, join_by(fips_unit == fips, year), suffix = c("", ".p1")) |>
    filter(!fips_unit %in% exclude_units)                   # combined units differ by design

  stats <- map(vars, \(v) {
    a  <- matched[[v]]
    b  <- matched[[paste0(v, ".p1")]]
    ok <- !is.na(a) & !is.na(b)
    tibble(var            = v,
           n              = sum(ok),
           corr           = round(cor(a[ok], b[ok]), 6),
           exact_1e6      = sum(abs(a[ok] - b[ok]) < 1e-6),
           max_abs_diff   = signif(max(abs(a[ok] - b[ok])), 4),
           na_here_not_p1 = sum(is.na(a) & !is.na(b)),
           na_p1_not_here = sum(!is.na(a) & is.na(b)))
  }) |>
    list_rbind()

  list(n_matched = nrow(matched), stats = stats)
}

# ---- Save ----------------------------------------------------------------------------

save_outputs <- function(cov_main, cov_part1, out_dir) {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  write_rds(cov_main,  file.path(out_dir, "covariates_main.rds"))
  write_csv(cov_main,  file.path(out_dir, "covariates_main.csv"))
  write_rds(cov_part1, file.path(out_dir, "covariates_partI.rds"))
  write_csv(cov_part1, file.path(out_dir, "covariates_partI.csv"))
  message("Saved covariates_main (", nrow(cov_main), " rows) and covariates_partI (",
          nrow(cov_part1), " rows) to ", out_dir)
}

# =============================================================================
# Run
# =============================================================================

dir.create(dirname(paths$qa_log), showWarnings = FALSE, recursive = TRUE)
start_qa_log(paths$qa_log)

unit_lookup <- make_unit_lookup(paths$crosswalk, extra_unit_codes)

units <- readRDS(paths$returns) |>
  filter(in_sample == 1) |>
  distinct(fips_unit, state_po)
log_qa("Analysis units (in sample)", as.character(nrow(units)))

# Step 1
saipe <- imap(paths$saipe, \(path, yr) read_saipe(path, as.integer(yr))) |>
  list_rbind() |>
  clean_saipe()
log_qa("1. SAIPE county rows by year", count(saipe, year))
saipe_u <- saipe_to_units(saipe, unit_lookup)

# Steps 2-4
bea_u  <- read_bea(paths$bea) |> bea_to_units(unit_lookup)
land_u <- read_land_area(paths$gazetteer, unit_lookup)
nh_u   <- read_nhgis_all() |> nhgis_to_units(unit_lookup)

# Step 5
cov_main  <- build_covariates(year_map_main,  units, saipe_u, bea_u, land_u, nh_u)
cov_part1 <- build_covariates(year_map_part1, units, saipe_u, bea_u, land_u, nh_u)
log_coverage(cov_main,  "main")
log_coverage(cov_part1, "Part I")

# Step 6
log_qa("6. Means by year (main mapping)",
       cov_main |>
         summarize(across(c(poverty_rate, median_income, college_share, grad_share,
                            pct_nh_white, pct_hispanic, median_age, log_density),
                          \(x) round(mean(x, na.rm = TRUE), 2)), .by = year))
log_qa("6. Connecticut 2024 rows (carried forward)",
       cov_main |>
         filter(ct_carried == 1) |>
         select(fips_unit, poverty_rate, median_income, population, college_share, grad_share))

# Step 7
rebuild <- compare_to_part1(cov_part1, load_part1(paths$part1), exclude_units = unit_lookup$unit)
log_qa(paste0("7. Rebuild vs Part I panel (", rebuild$n_matched,
              " matched county-years; Virginia combinations and Maui excluded)"),
       rebuild$stats)

save_outputs(cov_main, cov_part1, paths$out_dir)
