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
	tariff 	= file.path(out_dir, "tariff_unit.rds"),
	out_dir = out_dir,
	qa_log 	= here("00_admin", "qa_stage7c.txt")
)

last_year <- 2020L
boot_reps <- 9999L
boot_seed <- 20261204L

baseline_vars <- c(	"base_poverty_rate", "base_log_median_income", "base_log_density",
					"base_college_share", "base_grad_share", "base_pct_nh_white",
					"base_pct_black", "base_pct_hispanic", "base_median_age")
tariff_vars <- c(	"z_tariff_us", "z_tariff_retal")

control_sets <- list(primary 	= baseline_vars,
					tariffs 	= c(baseline_vars, tariff_vars),
					tariffs_mfp = c(baseline_vars, tariff_vars, "z_mfp"))

swings <- tribble(
~swing, 		~y1, 	~y0, 	~role,
"2020 - 2016", 	2020L, 	2016L, 	"change (stand-in for 2024 - 2020)",
"2020 - 2000", 	2020L, 	2000L, 	"level beta(2020)",
"2016 - 2000", 	2016L, 	2000L, 	"placebo (before tariffs)",
"2012 - 2000", 	2012L, 	2000L, 	"placebo (before tariffs)",
"2008 - 2000", 	2008L, 	2000L, 	"placebo (before tariffs)",
"1996 - 2000", 	1996L, 	2000L, 	"placebo (lead)",
"1992 - 2000", 	1992L, 	2000L, 	"placebo (lead)"
)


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