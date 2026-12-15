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
	panel 		= file.path(out_dir, "panel_main.rds"),
	leads 		= file.path(out_dir, "panel_leads.rds"),
	coefs_07a 	= file.path(out_dir, "design_comparison_coefs.csv"),
	inf_06c 	= file.path(out_dir, "inference_test.csv"),
	robust_08d 	= file.path(out_dir, "robustness.csv"),
	out_dir 	= out_dir,
	qa_log 		= here("00_admin", "qa_stage8e.txt")
)

boot_reps <- 9999L
boot_seed <- 20261204L

level_2020 <- 0.716
threshold  <- level_2020 / 2

part1_controls <- c("poverty_rate", "median_income", "pop_density", "college_share",
					"pct_nh_white", "pct_black", "pct_hispanic", "median_age")

baseline_vars <- c("base_poverty_rate", "base_log_median_income", "base_log_density",
					"base_college_share", "base_grad_share", "base_pct_nh_white",
					"base_pct_black", "base_pct_hispanic", "base_median_age")

control_vars <- function(controls, last_year) {
	if (controls == "part1") return(part1_controls)
	years <- seq(2004L, last_year, by = 4L)
	as.vector(outer(baseline_vars, years, \(v, y) paste0("bx_", v, "_", y)))
}

fe_sets <- list(division 	= c("fips_unit", "div_year"),
				year 		= c("fips_unit", "year"))

models <- tribble(
	~row, 			~spec, 										~controls,  ~last_year, ~form, 		~break_year, 	~fe, 		~weighted, 	~role,
	"3", 			"Part 1 controls, event study", 			"part1", 	2024L, 		"event", 	NA, 			"division", TRUE, 		"row",
	"3", 			"Part 1 controls, event study", 			"part1", 	2020L, 		"event", 	NA, 			"division", TRUE, 		"row",
	"8a", 			"Pooled, post = 2008 on, Part 1 controls", 	"part1", 	2024L, 		"pooled", 	2008L, 			"division", TRUE, 		"row",
	"8a", 			"Pooled, post = 2008 on, Part 1 controls", 	"part1", 	2020L, 		"pooled", 	2008L, 			"division", TRUE, 		"row",
	"8b", 			"Pooled, post = 2012 on, Part 1 controls", 	"part1", 	2024L, 		"pooled", 	2012L, 			"division", TRUE, 		"row",
	"8b", 			"Pooled, post = 2012 on, Part 1 controls", 	"part1", 	2020L, 		"pooled", 	2012L, 			"division", TRUE, 		"row",
	"8c", 			"Pooled, post = 2008 on, baseline x year", 	"baseline", 2024L, 		"pooled", 	2008L, 			"division", TRUE, 		"row",
	"8c", 			"Pooled, post = 2008 on, baseline x year", 	"baseline", 2020L, 		"pooled", 	2008L, 			"division", TRUE, 		"row",
	"8d", 			"Pooled, post = 2012 on, baseline x year", 	"baseline", 2024L, 		"pooled", 	2012L, 			"division", TRUE, 		"row",
	"8d", 			"Pooled, post = 2012 on, baseline x year", 	"baseline", 2020L, 		"pooled", 	2012L, 			"division", TRUE, 		"row",
	"check_06c",	"Unit + year FE, unweighted", 				"part1", 	2020L, 		"pooled", 	2012L, 			"year", 	FALSE, 		"check",
	"check_primary","Baseline x year event study (= primary)", "baseline", 2024L, 		"event", 	NA, 			"division", TRUE, 		"check"
)

contrasts <- tribble(
	~estimand, 				~y1, 	~y0,
	"Delta: 2024 - 2020", 	2024L, 	2020L,
	"beta(2024)", 			2024L, 	2000L,
	"beta(2020)", 			2020L, 	2000L,
	"2020 - 2016", 			2020L, 	2016L
)

start_qa_log <- function(path) {
	write_lines(c("Stage 8e QA log (robustness rows 3 and 8)",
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


load_panel <- function(panel_path, leads_path) {
	unit_info <- readRDS(leads_path) |>
		filter(year == 2000) |>
		select(fips_unit, division, all_of(baseline_vars))
	panel <- readRDS(panel_path) |>
		filter(complete == 1) |>
		mutate(year = as.integer(year)) |>
		left_join(unit_info, join_by(fips_unit)) |>
		mutate(div_year = paste(division, year))
	for (v in baseline_vars) {
		for (y in seq(2004L, 2024L, by = 4L)) {
			panel[[paste0("bx_", v, "_", y)]] <- panel[[v]] * (panel$year == y)
		}
	}
	panel
}


add_terms <- function(data, form, break_year, last_year) {
	if (form == "event") {
		years <- seq(2004L, last_year, by = 4L)
		return(list(data = data, endog = paste0("expo_x", years), inst = paste0("inst_x", years)))
	}
	data$post 		<- as.integer(data$year >= break_year)
	data$expo_post 	<- data$z_exposure * data$post
	data$inst_post 	<- data$z_instrument * data$post
	list(data = data, endog = "expo_post", inst = "inst_post")
}


fit_iv <- function(data, endog, inst, controls, fe) {
	fml <- as.formula(paste("r_share ~", paste(controls, collapse = " + "),
							"|", paste(fe_sets[[fe]], collapse = " + "),
							"|", paste(endog, collapse = " + "), "~", paste(inst, collapse = " + ")))
	feols(fml, data = data, weights = ~w, cluster = ~state_po)
}

fit_rf <- function(data, inst, controls, fe) {
	fml <- as.formula(paste("r_share ~", paste(c(inst, controls), collapse = " + "),
							"|", paste(fe_sets[[fe]], collapse = " + ")))
	feols(fml, data = data, weights = ~w, cluster = ~state_po)
}

first_stage_matrix <- function(iv, endog, inst) {
	P <- matrix(NA_real_, length(endog), length(inst), dimnames = list(endog, inst))
	for (e in endog) {
		P[e, ] <- coef(iv$iv_first_stage[[e]])[inst]
	}
	P
}

demeaned_rf <- function(data, inst, controls, fe) {
	vars <- c("r_share", inst, controls)
	dm <- demean(as.matrix(data[vars]), f = data[fe_sets[[fe]]], weights = data$w)
	dm <- as.data.frame(dm)
	dm$state_po <- data$state_po
	dm$w 		<- data$w
	lm(as.formula(paste("r_share ~ 0 +", paste(c(inst, controls), collapse = " + "))),
		data = dm, weights = w)
}

event_c <- function(endog, y1, y0) {
	c_vec <- setNames(rep(0, length(endog)), endog)
	if (y1 != 2000L) c_vec[paste0("expo_x", y1)] <- c_vec[paste0("expo_x", y1)] + 1
	if (y0 != 2000L) c_vec[paste0("expo_x", y0)] <- c_vec[paste0("expo_x", y0)] - 1
	c_vec
}

test_contrast <- function(iv, rf_fe, rf_lm, P, c_vec, inst, n_clusters) {
	b <- coef(iv)[paste0("fit_", names(c_vec))]
	V <- vcov(iv)[paste0("fit_", names(c_vec)), paste0("fit_", names(c_vec))]
	est <- sum(c_vec * b)
	se  <- sqrt(drop(t(c_vec) %*% V %*% c_vec))

	a 	<- solve(P, c_vec)
	rho <- coef(rf_fe)[inst]
	stopifnot(	"a'rho equals the IV contrast" = abs(sum(a * rho) - est) < 1e-8,
				"Demeaned lm() equals the fixest reduced form" =
				max(abs(coef(rf_lm)[inst] - rho)) < 1e-8)

	set.seed(boot_seed)
	dqrng::dqset.seed(boot_seed)
	boot <- boottest(rf_lm, param = inst, R = unname(a), clustid = "state_po",
					B = boot_reps, type = "webb", impose_null = TRUE)
	ci <- confint(boot)
	tibble(estimate 	= est,
			se 			= se,
			p 			= 2 * pt(-abs(est / se), df = n_clusters - 1),
			ci_lo 		= est - qnorm(0.975) * se,
			ci_hi 		= est + qnorm(0.975) * se,
			p_wcr 		= pval(boot),
			ci_wcr_lo	= ci[1],
			ci_wcr_hi 	= ci[2])
}


fit_model <- function(m, panel) {
	data 	<- filter(panel, year <= m$last_year)
	data$w 	<- if (m$weighted) data$votes_2000 else 1
	terms 	<- add_terms(data,
						m$form, 
						m$break_year, 
						m$last_year)
	ctrl 	<- control_vars(m$controls, m$last_year)
	data 	<- terms$data

	iv 			<- fit_iv(	data, 
							terms$endog, 
							terms$inst, 
							ctrl, 
							m$fe)
	rf_fe 		<- fit_rf(	data, 
							terms$inst, 
							ctrl, 
							m$fe)
	rf_lm 		<- demeaned_rf(data, terms$inst, ctrl, m$fe)
	P 			<- first_stage_matrix(iv, terms$endog, terms$inst)
	f_by_term 	<- map_dbl(fitstat(iv, "ivwald1"), \(x) x$stat)

	if (m$form == "event") {
		todo <- filter(contrasts, y1 <= m$last_year)
		c_list <- map2(todo$y1, todo$y0, \(y1, y0) event_c(terms$endog, y1, y0))
		estimands <- todo$estimand
	} else {
		c_list <- list(c(expo_post = 1))
		estimands <- paste0("post (", m$break_year, " on)")
	}

	res <- map2(c_list, estimands, \(c_vec, estimand) {
		message("Row ", m$row, " to ", m$last_year, ": ", estimand)
		bind_cols(tibble(estimand), test_contrast(iv, rf_fe, rf_lm, P, c_vec, terms$inst, n_distinct(data$state_po)))
	}) |> list_rbind()

	bind_cols(tibble(row = m$row, 
					spec = m$spec, 
					controls = m$controls,
					years = paste0("2000-", m$last_year),
					role = m$role, 
					nobs = nobs(iv), 
					units = n_distinct(data$fips_unit),
					clusters = n_distinct(data$state_po),
					fs_diag_min = min(diag(P)), fs_diag_max = max(diag(P)),
					fs_offdiag_max = if (length(P) > 1) max(abs(P[row(P) != col(P)])) else 0,
					fs_wald_f_min = min(f_by_term)),
			res)
}

bucket <- function(estimate, lo, hi, threshold) {
	case_when(is.na(lo) 							~ NA_character_,
					hi < 0 & estimate <= -threshold ~ "Weakened",
					lo > -threshold & lo > 0 		~ "Held (held and grew)",
					lo > -threshold 				~ "Held",
					.default 						= "Inconclusive")
}

start_qa_log(paths$qa_log)

panel <- load_panel(paths$panel, paths$leads)
stopifnot("Every model variable present" =
			!anyNA(select(panel, 
								r_share, 
								all_of(part1_controls), 
								all_of(baseline_vars),
								z_exposure, 
								z_instrument,
								votes_2000, 
								division, 
								state_po)))

log_qa("1. Panel (Part 1 controls; complete unit-years)",
	panel |>
		summarize(	units = n_distinct(fips_unit), 
					states = n_distinct(state_po),
					ct_carried = sum(ct_carried, 
					na.rm = TRUE), .by = year))

results <- models |>
	split(seq_len(nrow(models))) |>
	map(\(m) fit_model(as.list(m), panel)) |>
	list_rbind() |>
	mutate(bucket = if_else(estimand == "Delta: 2024 - 2020",
							bucket(estimate, ci_wcr_lo, ci_wcr_hi, threshold), 
							NA_character_))


primary <- read_csv(paths$robust_08d, show_col_types = FALSE) |>
	filter(row == "0") |>
	select(	estimand, 
			primary_estimate = estimate, 
			primary_ci_wcr_lo = ci_wcr_lo,
			primary_ci_wcr_hi = ci_wcr_hi)

coefs_07a <- read_csv(paths$coefs_07a, show_col_types = FALSE) |>
	filter(design == "part1 | 2000-2020 | division FE | weighted")
row3_2020 <- {
	data 	<- filter(panel, year <= 2020L)
	data$w 	<- data$votes_2000
	fit_iv(data, 
		paste0("expo_x", seq(2004L, 2020L, by = 4L)),
		paste0("inst_x", seq(2004L, 2020L, by = 4L)), 
		part1_controls, "division")
}
b_row3 <- coef(row3_2020)[paste0("fit_expo_x", coefs_07a$year)]

inf_06c   <- read_csv(paths$inf_06c, show_col_types = FALSE) |> filter(startsWith(model, "P2"))
check_row <- filter(results, row == "check_06c")


check_primary <- filter(results, row == "check_primary") |>
	inner_join(primary, join_by(estimand))

stopifnot(
	"Row 3 (2000-2020) != 07a" = nrow(coefs_07a) == 5 && max(abs(b_row3 - coefs_07a$estimate)) < 1e-8,
	"Part 1 form != 06c P2" = abs(check_row$estimate - inf_06c$iv_estimate) < 1e-8,
	"Part 1 form WCR p != 06c" = abs(check_row$p_wcr - inf_06c$rf_p_wcr) < 1e-8,
	"Baseline x year event study != the primary model" =
		nrow(check_primary) == 4 && max(abs(check_primary$estimate - check_primary$primary_estimate)) < 1e-6
)

fs_06c <- inf_06c$rf_estimate / inf_06c$iv_estimate
log_qa("2. Checks",
	c(	"Demeaned lm() equals the fixest reduced form, and a'rho equals the IV contrast, for every contrast (1e-8).",
		"Row 3 on 2000-2020 equals 07a's part 1 | division FE | weighted event study (1e-8).",
		"Part 1's form (break 2012, unit + year FE, unweighted, 2000-2020) equals 06c P2: IV estimate and WCR p (1e-8).",
		paste0("  WCR interval here [", 
				round(check_row$ci_wcr_lo, 4), ", ", 
				round(check_row$ci_wcr_hi, 4),
				"]; 06c's reduced-form interval / first stage [", 
				round(inf_06c$rf_ci_wcr_lo / fs_06c, 4), ", ", 
				round(inf_06c$rf_ci_wcr_hi / fs_06c, 4), "]."),
		"The event study with the baseline x year columns here equals the primary model's",
		paste0("  four estimands (08d row 0; largest difference ",
			signif(max(abs(check_primary$estimate - check_primary$primary_estimate)), 2), ").")))

r3 <- function(x) round(x, 3)
ci_text <- function(lo, hi) if_else(is.na(lo), 
									"", 
									paste0("[", r3(lo), ", ", r3(hi), "]"))

log_qa("3. Samples and first stage (diag is each exposure on its own instrument, offdiag is the largest cross term)",
		results |>
			distinct(row, 
					years, 
					role, 
					nobs, 
					units, 
					clusters, 
					fs_diag_min, 
					fs_diag_max,
					fs_offdiag_max, 
					fs_wald_f_min) |>
			mutate(across(starts_with("fs_diag"), r3), 
					fs_offdiag_max = signif(fs_offdiag_max, 2),
					fs_wald_f_min = round(fs_wald_f_min, 1)))

log_qa(paste0("4. Row 3: Part 1's time-varying controls (points of R share per SD of exposure; ",
					"WCR Webb, B = ", 
					boot_reps, 
					"). Bucket: threshold L/2 = ",
					threshold, 
					"; does not replace primary bucket."),
		results |>
			filter(row == "3") |>
			left_join(primary, join_by(estimand)) |>
			transmute(years, estimand, 
					estimate = r3(estimate), 
					se = r3(se),
					ci_analytic = ci_text(ci_lo, ci_hi), 
					p_wcr = r3(p_wcr),
					ci_wcr = ci_text(ci_wcr_lo, ci_wcr_hi), bucket,
					primary = r3(primary_estimate),
					primary_ci_wcr = ci_text(primary_ci_wcr_lo, primary_ci_wcr_hi)))

log_qa(paste0("5. Row 8: pooled post-period coefficient (exposure x post), 2000-2020 and 2000-2024. ",
					"8a and 8b are the Part 1 controls; 8c and 8d are 2000 baseline controls x year"),
	results |>
		filter(role == "row", startsWith(row, "8")) |>
		transmute(	row, controls, years, estimand, 
					estimate = r3(estimate), 
					se = r3(se),
					ci_analytic = ci_text(ci_lo, ci_hi), 
					p_wcr = r3(p_wcr),
					ci_wcr = ci_text(ci_wcr_lo, ci_wcr_hi)))

log_qa("6. Note",
	c(	"Row 3's time-varying controls are not interacted with year, so their coefficients",
		"are pooled over all elections. By adding 2024, this moves every beta(t).",
		"Compare the 2000-2020 and 2000-2024 lines. Row 8 has no Delta and so no bucket.",
		"Its pooled coefficient averages every post-break election. A 2010 break cannot be",
		"told apart from 2012 in presidential data."))

write_csv(results, file.path(paths$out_dir, "robustness_panel.csv"))
message("Saved robustness_panel.csv to ", paths$out_dir)
