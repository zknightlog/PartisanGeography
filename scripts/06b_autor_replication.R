library(dplyr)
library(tidyr)
library(readr)
library(stringr)
library(tibble)
library(haven)
library(fixest)
library(here)
library(purrr)

out_dir <- here("03_analysis")

paths <- list(
	autor   = here("01_raw", "adh_2020_replication", "president_2000_2016.dta"),
	log     = here("01_raw", "adh_2020_replication", "119547-V3", "2-FinalDataPackage",
					"log", "president_2000_2016_analysis.log"),
	out_dir = out_dir,
	qa_log  = here("00_admin", "qa_stage6b.txt")
)

industry <- c("l_shind_manuf_cbp", "l_sh_routine33", "l_task_outsource")
division <- c("reg_midatl", "reg_encen", "reg_wncen", "reg_satl", "reg_escen",
			  "reg_wscen", "reg_mount", "reg_pacif")
demog    <- c("l_sh_pop_f", "l_sh_pop_edu_c", "l_sh_fborn",
			  "l_sh_pop_age_1019", "l_sh_pop_age_2029", "l_sh_pop_age_3039",
			  "l_sh_pop_age_4049", "l_sh_pop_age_5059", "l_sh_pop_age_6069",
			  "l_sh_pop_age_7079", "l_sh_pop_age_8000",
			  "l_sh_pop_white", "l_sh_pop_black", "l_sh_pop_asian", "l_sh_pop_hispanic")
prior_vote <- c("shnr_pres1992", "shnr_pres1996")

columns <- tribble(
	~col, ~method, ~controls,
	1,    "ols",   character(),
	2,    "2sls",  character(),
	3,    "2sls",  industry,
	4,    "2sls",  c(industry, division),
	5,    "2sls",  c(industry, division, demog),
	6,    "2sls",  c(industry, prior_vote, division, demog)
)

panels <- tribble(
	~panel, ~period,      ~end_var,
	"A",    "2000-2008",  "shnr_pres2008",
	"B",    "2000-2016",  "shnr_pres2016"
)


start_qa_log <- function(path) {
	write_lines(c("Stage 6b QA log (Autor et al. 2020 Table 5 replication)",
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

read_targets <- function(path) {
	lines <- read_lines(path)

	coefs <- str_subset(lines, "^d_imp_usch_pd_0008 \\|") |>
		str_remove("^d_imp_usch_pd_0008 \\|") |>
		str_squish() |>
		str_split_fixed(" ", 6)

	kp <- str_subset(lines, "Kleibergen-Paap rk Wald F statistic") |>
		str_extract("[0-9.]+\\s*$") |>
		as.numeric()

	stopifnot("12 coefficient lines" = nrow(coefs) == 12, "10 KP F lines" = length(kp) == 10)

	tibble(	panel     = rep(c("A", "B"), each = 6),
			col       = rep(1:6, times = 2),
			estimate  = as.numeric(coefs[, 1]),
			std_error = as.numeric(coefs[, 2])) |>
	mutate(kp_f = NA_real_) |>
	mutate(kp_f = replace(kp_f, col != 1, kp))
}


load_autor <- function(path) {
	read_dta(path) |>
		zap_labels() |>
		mutate(weight = totvote_2000pres)
}

table5_formula <- function(method, controls) {
	rhs <- if (length(controls) == 0) "1" else paste(controls, collapse = " + ")
	if (method == "ols") {
		as.formula(paste("depvar ~ d_imp_usch_pd_0008 +", rhs))
	} else {
		as.formula(paste("depvar ~", rhs, "| 0 | d_imp_usch_pd_0008 ~ d_imp_otch_lag_pd_0008"))
	}
}

table5_ssc <- function(method) {
	if (method == "ols") ssc(adj = TRUE, cluster.adj = TRUE) else ssc(adj = FALSE, cluster.adj = FALSE)
}

fit_column <- function(data, end_var, method, controls) {
	data$depvar <- data[[end_var]] - data$shnr_pres2000
	feols(table5_formula(method, controls), data = data, weights = ~weight,
		cluster = ~czone, ssc = table5_ssc(method))
}

summarize_column <- function(fit, method) {
	term <- if (method == "ols") "d_imp_usch_pd_0008" else "fit_d_imp_usch_pd_0008"
	if (method == "ols") {
		wald_f <- NA_real_
		iid_f  <- NA_real_
		} else {
		wald_f <- unname(fitstat(fit, "ivwald1")[[1]]$stat)
		iid_f  <- unname(fitstat(fit, "ivf1")[[1]]$stat)
	}
	tibble(estimate_rep  = unname(coef(fit)[term]),
			std_error_rep = unname(se(fit)[term]),
			nobs_rep      = nobs(fit),
			n_coef        = length(coef(fit)),
			wald_f_rep    = wald_f,
			iid_f_rep     = iid_f)
}

scale_like_ivreg2 <- function(wald_f, n, k, g) {
	wald_f * (n - k) / (n - 1) * (g - 1) / g
}

run_table5 <- function(data) {
	cross_join(panels, columns) |>
		mutate(result = pmap(list(end_var, method, controls), \(e, m, cs) {
		summarize_column(fit_column(data, e, m, cs), m)
	})) |>
	unnest(result) |>
	select(-controls)
}


save_outputs <- function(tbl, out_dir) {
	write_csv(tbl, file.path(out_dir, "autor_table5_replication.csv"))
	message("Saved autor_table5_replication.csv to ", out_dir)
}


start_qa_log(paths$qa_log)

targets <- read_targets(paths$log)
autor   <- load_autor(paths$autor)
log_qa("1. Autor et al. county file",
		tibble(	rows = nrow(autor), czones = n_distinct(autor$czone),
				missing_any = sum(!complete.cases(autor))))

n_clusters <- n_distinct(autor$czone)

results <- run_table5(autor) |>
	left_join(targets, join_by(panel, col)) |>
	mutate(	kp_f_ivreg2 = scale_like_ivreg2(wald_f_rep, nobs_rep, n_coef, n_clusters),
			match_coef  = abs(estimate_rep  - estimate)  < 5e-6,
			match_se    = abs(std_error_rep - std_error) < 5e-6,
			match_kp    = is.na(kp_f) | abs(kp_f_ivreg2 - kp_f) < 5e-4)

log_qa("2. Table 5: replication vs Autor et al.'s log",
	results |>
		transmute(	
			panel, period, col, method,
			estimate, estimate_rep = round(estimate_rep, 6),
			std_error, std_error_rep = round(std_error_rep, 6),
			kp_f, kp_f_ivreg2 = round(kp_f_ivreg2, 3), wald_f_rep = round(wald_f_rep, 3),
			iid_f_rep = round(iid_f_rep, 1),
			nobs_rep, match_coef, match_se, match_kp))
log_qa("3. All targets matched",
	as.character(all(results$match_coef & results$match_se & results$match_kp)))
save_outputs(results, paths$out_dir)
