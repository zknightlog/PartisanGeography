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
	leads 	= file.path(out_dir, "panel_leads.rds"),
	out_dir = out_dir,
	qa_log  = file.path(out_dir, "qa_stage8a.txt")
)

boot_reps <- 9999L
boot_seed <- 20261204L

baseline_vars <- c("base_poverty_rate", "base_log_median_income", "base_log_density",
					"base_college_share", "base_grad_share", "base_pct_nh_white",
					"base_pct_black", "base_pct_hispanic", "base_median_age")

memo_level_2020  <- 0.716
memo_change_2016 <- 0.430

swings <- tribble(
	~swing,	 		~y1,   ~y0, 	~role,
	"2020 - 2000", 	2020L, 2000L, 	"frozen level L = beta(2020)",
	"2020 - 2016", 	2020L, 2016L, 	"frozen change (memo stand-in)",
	"2024 - 2020", 	2024L, 2020L, 	"test: Delta = beta(2024) - beta(2020)"
)

start_qa_log <- function(path) {
	write_lines(c("Stage 8a QA log (frozen-through-2020 test, Delta = beta(2024) - beta(2020))",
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

unit_cross_section <- function(leads) {
	votes <- leads |>
		select(fips_unit, year, r_share) |>
		pivot_wider(names_from = year, values_from = r_share, names_prefix = "r_")
	leads |>
		filter(year == 2000L) |>
		select(fips_unit, state_po, division, votes_2000, z_exposure, z_instrument,
				all_of(baseline_vars)) |>
		left_join(votes, join_by(fips_unit))
}

add_swing <- function(leads) {
	votes <- leads |>
		select(fips_unit, year, r_share) |>
		pivot_wider(names_from = year, values_from = r_share, names_prefix = "r_")
	leads |>
		filter(year == 2000L) |>
		select(fips_unit, state_po, division, votes_2000, z_exposure. z_instrument)
}