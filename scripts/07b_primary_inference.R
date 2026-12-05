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
	leads = file.path(out_dir, "panel_leads.rds"),
	out_dir = out_dir,
	qa_log = here("00_admin", "qa_stage7b.txt")
)

last_year <- 2020L
boot_reps <- 9999L
boot_seed <- 20261204L

baseline_vars <- c(	"base_poverty_rate", "base_log_median_income", "base_log_density",
					"base_college_share", "base_grad_share", "base_pct_nh_white",
					"base_pct_black", "base_pct_hispanic", "base_median_age")
noslopes_drop <- c(	"base_college_share", "base_grad_share", "base_pct_hispanic")

control_sets <- list(primary   = baseline_vars,
					no_slopes = setdiff(baseline_vars, noslopes_drop))

contrasts <- tribble(
	~estimand,				~y1,	~y0,
	"change 2020 - 2016",	2020L,	2016L,
	"level 2020", 			2020L,	2000L,
	"lead 1992",			1992L,	2000L,
	"lead 1996",			1996L,	2000L
)


start_qa_log <- function(path) {
	write_lines(c("Stage 7b QA log (inference for the primary design, 2016 -> 2020 stand-in)",
		paste("Run:", format(Sys.time(), "%Y-%m-%d %H:%M")),
		paste("fwildclusterboot", packageVersion("fwildclusterboot"), "| fixest", packageVersion("fixest"))), path)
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

load_leads <- function(path) {
	readRDS(path) |>
		filter(year <= last_year, complete == 1) |>
		mutate(year = as.integer(year))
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


event_study <- function(leads, controls) {
	years <- setdiff(sort(unique(leads$year)), 2000L)
	fml <- as.formula(paste(
		"r_share ~", paste0("i(year, ", controls, ", ref = 2000)", collapse = " + "),
		"| fips_unit + division^year |",
		paste0("expo_x", years, collapse = " + "), "~", paste0("inst_x", years, collapse = " + ")))
	feols(fml, data = leads, weights = ~votes_2000, cluster = ~state_po)
}

event_coefs <- function(fit) {
	ct <- coeftable(fit)
	keep <- grepl("^fit_expo_x", rownames(ct))
	tibble(year     = as.integer(sub("fit_expo_x", "", rownames(ct)[keep])),
		estimate = ct[keep, "Estimate"],
		se_state = ct[keep, "Std. Error"])
}

panel_contrast <- function(fit, y1, y0) {
	b <- coef(fit)
	get_b <- function(y) if (y == 2000L) 0 else b[[paste0("fit_expo_x", y)]]
	get_b(y1) - get_b(y0)
}

add_swing <- function(cs, y1, y0) {
	cs$swing <- cs[[paste0("r_", y1)]] - cs[[paste0("r_", y0)]]
	cs
}

rhs <- function(controls) paste(c(controls, "factor(division)"), collapse = " + ")

first_stage <- function(cs, controls) {
	fit <- lm(as.formula(paste("z_exposure ~ z_instrument +", rhs(controls))),
		data = cs, weights = votes_2000)
	unname(coef(fit)["z_instrument"])
}

swing_iv <- function(cs, controls) {
	feols(as.formula(paste("swing ~", paste(controls, collapse = " + "),
		"| division | z_exposure ~ z_instrument")),
		data = cs, weights = ~votes_2000, cluster = ~state_po)
}

swing_rf_boot <- function(cs, controls) {
	rf <- lm(as.formula(paste("swing ~ z_instrument +", rhs(controls))),
		data = cs, weights = votes_2000)
	set.seed(boot_seed)
	dqrng::dqset.seed(boot_seed)
	boot <- boottest(rf, param = "z_instrument", clustid = "state_po",
		B = boot_reps, type = "webb", impose_null = TRUE)
	list(rf_coef = unname(coef(rf)["z_instrument"]), boot = boot)
}


test_swing <- function(cs, model, estimand, y1, y0) {
	controls <- control_sets[[model]]
	cs   <- add_swing(cs, y1, y0)
	pi_1 <- first_stage(cs, controls)
	iv   <- swing_iv(cs, controls)
	rf   <- swing_rf_boot(cs, controls)
	ci   <- confint(rf$boot)
	tibble(model, estimand, y1, y0,
		first_stage     = pi_1,
		iv_estimate     = unname(coef(iv)["fit_z_exposure"]),
		rf_over_fs      = rf$rf_coef / pi_1,
		iv_se_state     = unname(se(iv)["fit_z_exposure"]),
		iv_p_state      = unname(pvalue(iv)["fit_z_exposure"]),
		rf_p_wcr        = pval(rf$boot),
		iv_ci_wcr_lo    = ci[1] / pi_1,
		iv_ci_wcr_hi    = ci[2] / pi_1) |>
	mutate(iv_ci_state_lo = iv_estimate - qnorm(0.975) * iv_se_state,
		iv_ci_state_hi = iv_estimate + qnorm(0.975) * iv_se_state,
		half_width_state = (iv_ci_state_hi - iv_ci_state_lo) / 2,
		half_width_wcr   = (iv_ci_wcr_hi - iv_ci_wcr_lo) / 2)
}


rule_probabilities <- function(half_width, threshold, true_changes) {
	se <- half_width / qnorm(0.975)
	tibble(true_change = true_changes) |>
	mutate(p_weakened     = pnorm((pmin(-half_width, -threshold) - true_change) / se),
		p_held         = 1 - pnorm((-threshold + half_width - true_change) / se),
		p_held_grew    = 1 - pnorm((half_width - true_change) / se),
		p_inconclusive = 1 - p_weakened - p_held)
}


start_qa_log(paths$qa_log)

leads <- load_leads(paths$leads)
stopifnot(	"Input cut at 2020" = max(leads$year) <= last_year,
			"Balanced panel" 	= n_distinct(count(leads, year)$n) == 1)
cs <- unit_cross_section(leads)
stopifnot("Complete cross-section" = !anyNA(cs))

log_qa("1. Cross-section", tibble(units = nrow(cs), states = n_distinct(cs$state_po),
	divisions = n_distinct(cs$division)))

fits <- map(control_sets, \(controls) event_study(leads, controls))

results <- pmap(cross_join(tibble(model = names(control_sets)), contrasts) |> select(model, estimand, y1, y0),
	\(model, estimand, y1, y0) test_swing(cs, model, estimand, y1, y0)) |>
	list_rbind() |>
	mutate(panel_estimate = map2_dbl(model, seq_along(model), \(m, i) panel_contrast(fits[[m]], y1[i], y0[i])))

log_qa("2. Checks: cross-section IV = panel contrast; IV = reduced form / first stage",
	results |>
transmute(model, estimand,
	equal_panel = abs(iv_estimate - panel_estimate) < 1e-6,
	equal_ratio = abs(iv_estimate - rf_over_fs) < 1e-8,
	iv_estimate = round(iv_estimate, 6),
	panel_estimate = round(panel_estimate, 6)))
stopifnot(	"Cross-section must equal the panel" 	= all(abs(results$iv_estimate - results$panel_estimate) < 1e-6),
			"IV must equal RF / FS" 				= all(abs(results$iv_estimate - results$rf_over_fs) < 1e-8))

r3 <- function(x) round(x, 3)
log_qa(paste0("3. Analytic (state-clustered) vs WCR bootstrap (Webb, B = ", boot_reps,
						", seed ", boot_seed, "); intervals in points of R share per SD of exposure"),
results |>
	transmute(model, estimand, first_stage = r3(first_stage), estimate = r3(iv_estimate),
	se_state = r3(iv_se_state), p_state = r3(iv_p_state), p_wcr = r3(rf_p_wcr),
	ci_state = paste0("[", r3(iv_ci_state_lo), ", ", r3(iv_ci_state_hi), "]"),
	ci_wcr   = paste0("[", r3(iv_ci_wcr_lo),   ", ", r3(iv_ci_wcr_hi),   "]"),
	hw_state = r3(half_width_state), hw_wcr = r3(half_width_wcr)))

noslopes <- bind_rows(event_coefs(fits$primary)   |> mutate(model = "primary"),
	event_coefs(fits$no_slopes) |> mutate(model = "no_slopes"))
	log_qa("4. Event study 1992-2020, primary vs no-slopes (state-clustered SEs)",
noslopes |>
	mutate(cell = paste0(r3(estimate), " (", r3(se_state), ")")) |>
	select(model, year, cell) |>
	pivot_wider(names_from = model, values_from = cell))
	log_qa("4b. Joint state-clustered Wald test of the 1992 and 1996 leads (analytic)",
	tibble(model = names(fits),
	leads_joint_p = map_dbl(fits, \(f) r3(wald(f, keep = "^fit_expo_x199", print = FALSE)$p))))

primary_change <- filter(results, model == "primary", estimand == "change 2020 - 2016")
level_2020     <- panel_contrast(fits$primary, 2020L, 2000L)
threshold      <- level_2020 / 2
probs <- rule_probabilities(primary_change$half_width_wcr, threshold,
	true_changes = c(level_2020 / 2, 0, -threshold, -level_2020))
log_qa(paste0("5. How often each rule fires (normal approximation). L = beta(2020) = ", r3(level_2020),
					", threshold L/2 = ", r3(threshold), ", WCR half-width = ",
r3(primary_change$half_width_wcr)),
	probs |> mutate(across(everything(), r3)))
log_qa("6. Note",
		c("The 2020 -> 2024 interval will differ from this 2016 -> 2020 stand-in; reduced form interval divided by first stage."))

write_csv(results,  file.path(paths$out_dir, "primary_inference_test.csv"))
write_csv(noslopes, file.path(paths$out_dir, "noslopes_event_study.csv"))
write_csv(probs,    file.path(paths$out_dir, "rule_probabilities.csv"))
message("Saved 07b outputs to ", paths$out_dir)