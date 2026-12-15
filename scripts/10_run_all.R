library(dplyr)
library(readr)
library(here)

script_dir 	<- here("scripts")
output_dirs	<- c(here("02_intermediate"), here("03_analysis"))
log_dir 	<- here("03_analysis", "run_all")
dir.create(log_dir, showWarnings = FALSE)

paths <- list(
	runs 	= here("03_analysis", "run_all.csv"),
	qa_log 	= here("00_admin", "qa_stage10.txt")
)

rscript <- file.path(R.home("bin"), "Rscript")


pipeline <- tribble(
	~stage, ~script, 						~does,
	"2", 	"02_clean_returns.R", 			"Clean MIT returns, unit crosswalk",
	"03", 	"03_build_covariates.R", 		"Covariates (NHGIS, SAIPE, BEA)",
	"2b", 	"02b_vote_fixes.R", 			"Vote fixes (NY fusion, FEC adjudication)",
	"4", 	"04_build_exposure.R", 			"China trade exposure by unit",
	"4b", 	"04b_build_tariff_exposure.R", 	"Tariff exposure by unit",
	"5", 	"05_build_panel.R", 			"Analysis panels",
	"5b", 	"05b_build_leads_panel.R", 		"Leads panel, 1992-2024",
	"6", 	"06_replication_gate.R", 		"Part I replication and bridge",
	"6b", 	"06b_autor_replication.R", 		"Autor et al. Table 5 replication",
	"6c", 	"06c_inference.R", 				"Inference tool (wild cluster bootstrap)",
	"7a", 	"07a_design_comparison.R",		"Design comparison, 2000-2020",
	"7b", 	"07b_primary_inference.R", 		"Primary-design inference",
	"7c", 	"07c_tariff_check.R", 			"Tariff check, 2000-2020",
	"8a", 	"08a_frozen_test.R", 			"Frozen 2024 test",
	"8b", 	"08b_event_study.R", 			"Event study, 1992-2024",
	"8c", 	"08c_design_b.R", 				"Design B long differences",
	"8d", 	"08d_robustness.R", 			"Robustness rows (cross-section)",
	"8e", 	"08e_robustness_panel.R", 		"Robustness rows (panel)",
	"9", 	"09_figures.R", 				"Figures"
)

checksum_outputs <- function(dir) {
	files <- c(
		list.files(output_dirs, recursive = TRUE, full.names = TRUE),
		list.files(here("00_admin"), pattern = "^qa_stage", full.names = TRUE))
	files <- files[!grepl("run_all", files) & !files %in% unlist(paths)]
	tibble(file = sub(paste0(here(), "/"), "", files), 
			md5 = unname(tools::md5sum(files)))
}

run_script <- function(script) {
	log_file <- file.path(log_dir, sub("\\.R$", ".log", script))
	message("Running ", script, " ...")
	start <- Sys.time()
	status <- system2(rscript, shQuote(file.path(script_dir, script)),
					stdout = log_file, stderr = log_file)
	minutes <- as.numeric(difftime(Sys.time(), start, units = "mins"))
	message(sprintf("  exit status %d, %.1f minutes", status, minutes))
	tibble(script = script, 
			status = status, 
			minutes = round(minutes, 2), 
			log = log_file)
}

compare_outputs <- function(before, after) {
	full_join(before, after, by = "file", suffix = c("_before", "_after")) |>
		mutate(result = case_when(
				is.na(md5_before) ~ "new",
				is.na(md5_after)  ~ "removed",
				md5_before == md5_after ~ "unchanged",
				TRUE ~ "changed"),
			kind = case_when(
				grepl("\\.png$", file) ~ "figure",
				grepl("\\.txt$", file) ~ "qa log",
				TRUE ~ "data")) |>
		arrange(result, file)
}

stopifnot("Not every script is here" = all(file.exists(file.path(script_dir, pipeline$script))))

before <- checksum_outputs(output_dirs)
run_start <- Sys.time()

runs <- tibble()
for (script in pipeline$script) {
	result <- run_script(script)
	runs <- bind_rows(runs, result)
	if (result$status != 0) {
		message("\n", script, " failed. Last lines of its log:\n")
		message(paste(tail(readLines(result$log), 20), collapse = "\n"))
		break
	}
}

runs <- left_join(select(pipeline, stage, script, does), runs, by = "script")
write_csv(select(runs, -log), paths$runs)

after <- checksum_outputs(output_dirs)
outputs <- compare_outputs(before, after)

all_ran <- all(!is.na(runs$status)) && all(runs$status == 0)
data_outputs <- filter(outputs, kind == "data")

qa <- c(
	"Stage 10 run-all",
	paste("Run started:", format(run_start, "%Y-%m-%d %H:%M")),
	sprintf("Total time: %.1f minutes", sum(runs$minutes, na.rm = TRUE)),
	"",
	"1. Scripts (exit status 0 = ran to the end, NA = not reached)",
	capture.output(print(select(runs, stage, script, status, minutes), n = Inf)),
	"",
	sprintf("All %d scripts ran: %s", nrow(runs), all_ran),
	"",
	"2. Data outputs (CSV, RDS): checksums before and after the run",
	capture.output(print(count(data_outputs, result), n = Inf)),
	"",
	"Data files that changed, are new or were removed:",
	if (any(data_outputs$result != "unchanged")) {
		capture.output(print(select(filter(data_outputs, result != "unchanged"), file, result), n = Inf))
	} else {
		"  none: every data output is byte-identical to the one before the run"
	},
	"",
	"3. QA logs and figures (both might change, QA logs report time ran and pngs aren't always byte-identical)",
	capture.output(print(count(filter(outputs, kind != "data"), kind, result), n = Inf)),
	"",
	"4. R and packages",
	capture.output(sessionInfo()),
	"",
	"Package versions used by the pipeline:",
	capture.output(print(tibble(
		package = c("dplyr", "tidyr", "tibble", "purrr", "stringr", "readr", "readxl", "haven",
			"fixest", "fwildclusterboot", "dqrng", "ggplot2", "ggrepel", "ggtext", "scales",
			"ragg", "sf", "tigris", "here"),
		version = vapply(package, function(p) as.character(packageVersion(p)), character(1))),
		n = Inf))
)
writeLines(qa, paths$qa_log)
message("Wrote ", paths$qa_log)

stopifnot("Not every script ran" = all_ran)