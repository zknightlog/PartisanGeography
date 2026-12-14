library(dplyr)
library(tidyr)
library(readr)
library(purrr)
library(tibble)
library(haven)
library(fixest)
library(here)

out_dir <- here("03_analysis")

paths <- list(
  autor 	= here("01_raw", "adh_2020_replication", "president_2000_2016.dta"),
  bbc		= here("01_raw", "blanchard_bown_chor", "jie_2024", "extracted", "Replication",
                	"Data", "workfile_Jan24.dta"),
  returns 	= file.path(out_dir, "returns_county_year_fixed.rds"),
  rep_06b 	= file.path(out_dir, "autor_table5_replication.csv"),
  out_dir 	= out_dir,
  qa_log  	= here("00_admin", "qa_stage8c.txt")
)

industry <- c("l_shind_manuf_cbp", "l_sh_routine33", "l_task_outsource")
division <- c("reg_midatl", "reg_encen", "reg_wncen", "reg_satl", "reg_escen",
				"reg_wscen", "reg_mount", "reg_pacif")
demog <- c("l_sh_pop_f", "l_sh_pop_edu_c", "l_sh_fborn",
            "l_sh_pop_age_1019", "l_sh_pop_age_2029", "l_sh_pop_age_3039",
            "l_sh_pop_age_4049", "l_sh_pop_age_5059", "l_sh_pop_age_6069",
        	"l_sh_pop_age_7079", "l_sh_pop_age_8000",
            "l_sh_pop_white", "l_sh_pop_black", "l_sh_pop_asian", "l_sh_pop_hispanic")
prior_vote <-  c("shnr_pres1992", "shnr_pres1996")
tariffs <- c("tariff_us", "tariff_retal")

columns <- list(
	col2 		= character(),
	col6 		= c(industry, prior_vote, division, demog),
	col6_tariff = c(industry, prior_vote, division, demog, tariffs)
)

# 51560 clifton forge was a different city in 00, part of alleghany in 01
to_autor_code <- c("12086" = "12025",
					"46102" = "46113",
					"51560" = "51005")

models <- tribble(
	~label, 								~votes, 	~y0,	~y1, 	~column, 		~sample,
	"Check: Autor et al. votes, 2000-2016", "autor", 	2000L, 	2016L, 	"col2", 		"all",
	"Check: Autor et al. votes, 2000-2016", "autor", 	2000L, 	2016L, 	"col6", 		"all",
	"Bridge: MIT votes, 2000-2016", 		"mit", 		2000L, 	2016L, 	"col2", 		"all",
	"Bridge: MIT votes, 2000-2016", 		"mit", 		2000L, 	2016L, 	"col6", 		"all",
	"Extension: MIT votes, 2000-2024", 		"mit", 		2000L, 	2024L, 	"col2", 		"all",
	"Extension: MIT votes, 2000-2024", 		"mit", 		2000L, 	2024L, 	"col6", 		"all",
	"Change: MIT votes, 2016-2024", 		"mit", 		2016L, 	2024L, 	"col2", 		"all",
	"Change: MIT votes, 2016-2024", 		"mit", 		2016L, 	2024L, 	"col6", 		"all",
	"Tariff sample, no tariffs", 			"mit", 		2000L, 	2016L, 	"col6", 		"tariff",
	"Tariff sample, no tariffs", 			"mit", 		2000L, 	2024L, 	"col6", 		"tariff",
	"Tariff column", 						"mit", 		2000L, 	2016L, 	"col6_tariff", 	"tariff",
	"Tariff column", 						"mit", 		2000L, 	2024L, 	"col6_tariff", 	"tariff"
)


start_qa_log <- function(path) {
	write_lines(c("Stage 8c QA log (Design B: Autor et al. long difference, 2000-2024)",
				paste("Run:", format(Sys.time(), "%Y-%m-%d %H:%M")),
				paste("fixest", packageVersion("fixest"))), path)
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

load_autor <- function(path) {
	read_dta(path) |>
		zap_labels() |>
		mutate(fips = sprintf("%05d", as.integer(cty_fips)))
}


mit_shares <- function(path, years) {
	readRDS(path) |>
		filter(year %in% years, alaska == 0) |>
		mutate(	year = as.integer(year),
				fips = if_else(fips %in% names(to_autor_code), to_autor_code[fips], fips)) |>
		summarize(	rep = sum(rep),
					dem = sum(dem),
					.by = c(fips, year)) |>
		mutate(r_share = 100 * rep / (rep + dem)) |>
		select(fips, year, r_share) |>
		pivot_wider(names_from = year, values_from = r_share, names_prefix = "mit_")
}

load_tariffs <- function(path) {
	read_dta(path) |>
		zap_labels() |>
		filter(fips != "") |>
		mutate(fips = if_else(fips == "12086", "12025", fips)) |>
		select(fips, tariff_us = cty_usa3_TS_na_et2, tariff_retal = cty_retal3_TS_et2)
}

build_counties <- function(autor, mit, tariffs) {
	autor |>
		left_join(mit, join_by(fips)) |>
		left_join(tariffs, join_by(fips)) |>
		mutate(autor_2000 = shnr_pres2000,
				autor_2016 = shnr_pres2016,
				has_tariff = !is.na(tariff_us) & !is.na(tariff_retal))
}


design_b_formula <- function(controls) {
	rhs <- if (length(controls) == 0) "1" else paste(controls, collapse = " + ")
	as.formula(paste("swing ~", rhs, "| 0 | d_imp_usch_pd_0008 ~ d_imp_otch_lag_pd_0008"))
}

fit_design_b <- function(counties, votes, y0, y1, column, sample) {
	data <- if (sample == "tariff") filter(counties, has_tariff) else counties
	data$swing <- data[[paste0(votes, "_", y1)]] - data[[paste0(votes, "_", y0)]]
	feols(design_b_formula(columns[[column]]), data = data, weights = ~totvote_2000pres,
			cluster = ~czone, ssc = ssc(adj = FALSE, cluster.adj = FALSE))
}

summarize_fit <- function(fit) {
	term 	<- "fit_d_imp_usch_pd_0008"
	est 	<- unname(coef(fit)[term])
	se 		<- unname(se(fit)[term])
	n 		<- nobs(fit)
	k 		<- length(coef(fit))
	tibble(estimate = est,
			se_cz = se,
			p_cz = unname(pvalue(fit)[term]),
			ci_lo = est - qnorm(0.975) * se,
			ci_hi = est + qnorm(0.975) * se,
			nobs = n,
			n_coef = k,
			wald_f = unname(fitstat(fit, "ivwald1")[[1]]$stat))
}


tariff_coefs <- function(fit) {
	ct <- coeftable(fit)[tariffs, , drop = FALSE]
	tibble(term = rownames(ct), estimate = ct[, "Estimate"], se_cz = ct[, "Std. Error"])
}



start_qa_log(paths$qa_log)

autor <- load_autor(paths$autor)
counties <- build_counties(autor, mit_shares(paths$returns, c(2000L, 2016L, 2024L)), 
						load_tariffs(paths$bbc))

n_czones <- n_distinct(counties$czone)

stopifnot(	"! 3,107 counties" = nrow(counties) == 3107,
			"! MIT votes for all counties" = !anyNA(select(counties, starts_with("mit_"))),
			"DC is not the only without tariffs" = identical(counties$fips[!counties$has_tariff], "11001"))

log_qa("1. Counties", 
		tibble(states = n_distinct(substr(counties$fips, 1, 2)),
				czones = n_czones,
				with_tariffs = sum(counties$has_tariff),
				n_counties = nrow(counties)))

vote_gap <- counties |>
	mutate(fips, gap_2000 = mit_2000 - autor_2000,
				gap_2016 = mit_2016 - autor_2016, .keep = "none")
log_qa("1b. MIT vs Autor et al. R share",
		tibble(year = c(2000L, 2016L),
				corr = c(cor(counties$mit_2000, counties$autor_2000),
						cor(counties$mit_2016, counties$autor_2016)) |> round(6),
				n_over_01 = c(sum(abs(vote_gap$gap_2000) > 0.1), sum(abs(vote_gap$gap_2016) > 0.1)),
				max_abs = c(max(abs(vote_gap$gap_2000)), max(abs(vote_gap$gap_2016))) |> round(3)))
log_qa("1c. Counties where MIT and Autor et al. differ by > 0.1 points",
		vote_gap |>
			filter(abs(gap_2000) > 0.1 | abs(gap_2016) > 0.1) |>
			mutate(across(starts_with("gap"), \(x) round(x, 3))))

fits <- pmap(select(models, votes, y0, y1, column, sample),
			\(votes, y0, y1, column, sample) fit_design_b(counties, votes, y0, y1, column, sample))

results <- models |>
	mutate(summary = map(fits, summarize_fit)) |>
	unnest(summary) |>
	mutate(kp_f = wald_f * (nobs - n_coef) / (nobs - 1) * (n_czones - 1) / n_czones)

r3 <- function(x) round(x, 3)

rep_06b <- read_csv(paths$rep_06b, show_col_types = FALSE) |>
	filter(panel == "B", col %in% c(2,6)) |>
	mutate(column = paste0("col", col), estimate_06b = estimate_rep, target = estimate, .keep = "none")
check <- results |>
	filter(votes == "autor") |>
	select(column, estimate, se_cz, kp_f) |>
	left_join(rep_06b, join_by(column)) |>
	mutate(equal_06b = abs(estimate - estimate_06b) < 1e-8)
log_qa("2a. Check: Autor et al. votes, 2000-2016, equal to 06b test",
		check |> mutate(across(c(estimate, estimate_06b, target, se_cz), \(x) sprintf("%.6f", x)),
						kp_f = r3(kp_f)))
stopifnot("Autor et al. vote columns != 06b" = all(check$equal_06b))

diff_check <- results |>
	filter(sample == "all", votes == "mit") |>
	select(y0, y1, column, estimate) |>
	pivot_wider(names_from = c(y0, y1), values_from = estimate, names_prefix = "b_") |>
	mutate(gap = b_2016_2024 - (b_2000_2024 - b_2000_2016))
log_qa("2b. Check: 2016 to 2024 coeffs = (2000 to 2024) - (2000 to 2016)",
		diff_check |> mutate(across(where(is.numeric), \(x) signif(x, 6))))
stopifnot("Difference row != difference" = all(abs(diff_check$gap) < 1e-8))


log_qa(paste0("3. Design B (points of R share per $1,000 of exposure per worker; CZ clustered, ",
				n_czones, " commuting zones; kp_f)"),
		results |>
			mutate(	label, 
					column, 
					period = paste0(y0, "-", y1), 
					nobs, 
					estimate = r3(estimate), 
					se_cz = r3(se_cz), 
					p_cz = r3(p_cz), 
					ci = paste0("[", r3(ci_lo), ", ", r3(ci_hi), "]"), 
					kp_f = round(kp_f, 1),
					.keep = "none"))

tariff_tbl <- models |>
	mutate(fit = fits) |>
	filter(column == "col6_tariff") |>
	mutate(tc = map(fit, tariff_coefs)) |>
	select(label, y0, y1, tc) |>
	unnest(tc)
log_qa("3b. Tariff coefficients in the tariff column (points of R share per $1,000 per person aged 15-64)",
		tariff_tbl |>
			mutate(	period = paste0(y0, "-", y1), 
						term,
						estimate = r3(estimate),
						se_cz = r3(se_cz),
						.keep = "none"))

log_qa("4. Note",
		c("The 2000 to 2024 coefficient against the 2000 to 2016 coefficient",
			"on the same votes; the 2016 to 2024 row is that difference with its own",
			"SE. Design B doesn't change the Design A bucket and corroborates it. Tariffs are",
			"2018 measures, so in the 2000 to 2016 row it shows what they pick up without",
			"tariffs in effect."))

write_csv(results, file.path(paths$out_dir, "design_b.csv"))
message("Saved design_b.csv to ", paths$out_dir)