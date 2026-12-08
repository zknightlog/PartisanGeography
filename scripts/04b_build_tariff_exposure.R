library(dplyr)
library(readr)
library(haven)
library(tibble)
library(here)

out_dir <- here("02_intermediate")

path <- list(
	bbc = here("01_raw", "blanchard_bown_chor", "jie_2024", "extracted", "Replication", "Data","workfile_Jan24.dta"),
	crosswalk = here("02_intermediate", "geo_unit_crosswalk.csv"),
	leads = file.path(out_dir, "panel_leads.rds"),
	out_dir = out_dir,
	wa_log= file.path(out_dir, "qa_stage4b.txt")
)

bbc_vars <- c(tariff_us = "cty_usa3_TS_na_et2",
				tariff_retal = "cty_retal3_TS_et2",
				mfp = "cty_MFPest_pop_tot")

measures <- names(bbc_vars)

extra_fips_codes <- tribble(
	~fips, ~unit,
	"12025", "12086",
	"46113", "46102"
)

# pres share bin, page 6
panel_c_targets <- tribble(
	~bin, 			~tariff_us, ~tariff_retal, 	~mfp,
	"(-Inf,0.4]", 	0.134, 		0.092, 			0.108,
	"(0.4,0.5]", 	0.190, 		0.125, 			0.127,
	"(0.5,0.6]", 	0.248, 		0.173, 			0.205,
	"(0.6,Inf]", 	0.236, 		0.216, 			0.537,
)


start_qa_log <- function(path) {
	write_lines(c("Stage 4b QA log (tariff exposure, Blanchard, Bown and Chor 2024)",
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

# remove alaska fips and rename to tariff us retal, mfp
load_bbc <- function(path) {
	read_dta(path) |>
		zap_labels() |>
		filter(fips != "", substr(fips, 1, 2) != "02") |>
		select(fips, pop1564_16, all_of(bbc_vars), vote2016pres_rep_2party, votechangehouse_rep_2party)
}

# from panel c checks right vars and vintage
check_panel_c <- function(bbc) {
	bbc |>
		filter(!is.na(votechangehouse_rep_2party)) |>
		mutate(bin = as.character(cut(vote2016pres_rep_2party, c(-Inf, 0.4, 0.5, 0.6, Inf)))) |>
		summarize(n = n(), across(all_of(measures), \(x) round(mean(x), 3)), .by = bin) |>
		left_join(panel_c_targets, join_by(bin), suffix = c("", "_target")) |>
		arrange(bin)
}

