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
	qa_log  = here("00_admin", "qa_stage8a.txt")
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

add_swing <- function(cs, y1, y0) {
	cs$swing <- cs[[paste0("r_", y1)]] - cs[[paste0("r_", y0)]]
	cs$resid_swing <- cs$swing - weighted.mean(cs$swing, cs$votes_2000)
	cs
}

rhs <- function(controls) paste(c(controls, "factor(division)"), collapse = " + ")


swing_iv <- function(cs) {
	feols(as.formula(paste("swing ~", paste(baseline_vars, collapse = " + "),
						"| division | z_exposure ~ z_instrument")),
			data = cs, weights = ~votes_2000, cluster = ~state_po)
}

swing_wcr <- function(cs) {
	fs 		<- lm(as.formula(paste("z_exposure ~ z_instrument +", rhs(baseline_vars))),
				data = cs, weights = votes_2000)
	rf 		<- lm(as.formula(paste("swing ~ z_instrument +", rhs(baseline_vars))),
				data = cs, weights = votes_2000)
	set.seed(boot_seed)
	dqrng::dqset.seed(boot_seed)
	boot 	<- boottest(rf, param = "z_instrument", clustid = "state_po",
					B = boot_reps, type = "webb", impose_null = TRUE)
	pi_1 	<- unname(coef(fs)["z_instrument"])
	ci 		<- confint(boot)
	tibble(first_stage = pi_1,
			rf_estimate = unname(coef(rf)["z_instrument"]),
			p_wcr = pval(boot),
			ci_wcr_lo = ci[1] / pi_1,
			ci_wcr_hi = ci[2] / pi_1)
}

test_swing <- function(cs, swing, y1, y0, role) {
	cs <- add_swing(cs, y1, y0)
	iv <- swing_iv(cs)
	est <- unname(coef(iv)["fit_z_exposure"])
	se <- unname(se(iv)["fit_z_exposure"])
	tibble(swing, role, nobs = nobs(iv),
			estimate = est,
			se_state = se,
			p_state = unname(pvalue(iv)["fit_z_exposure"]),
			ci_state_lo = est - qnorm(0.975) * se,
			ci_state_hi = est + qnorm(0.975) * se,
			fs_wald_f = fitstat(iv, "ivwald1")[[1]]$stat) |>
		bind_cols(swing_wcr(cs))
}

bucket <- function(estimate, lo, hi, threshold) {
	case_when(	hi < 0 & estimate <= -threshold ~ "Weakened",
				lo > -threshold & lo > 0 		~ "Held (held and grew)",
				lo > -threshold 				~ "Held",
				.default 						= "Inconclusive")
}

ladder <- function(cs) {
	cs <- add_swing(cs, 2024L, 2020L)
	ctrl <- paste(baseline_vars, collapse = " + ")
	fits <- list(
		"OLS, residual swing on exposure" 			= feols(resid_swing ~ z_exposure, cs, weights = ~votes_2000, cluster = ~state_po),
		"OLS, + controls and division"				= feols(as.formula(paste("swing ~ z_exposure +", ctrl, "| division")), cs, weights = ~votes_2000, cluster = ~state_po),
		"Reduced form, swin on instrument overall"	= feols(as.formula(paste("swing ~ z_instrument +", ctrl, "| division")), cs, weights = ~votes_2000, cluster = ~state_po),
		"IV (primary = delta)"						= swing_iv(cs)
	)
	imap(fits, \(f, name) {
		term <- intersect(c("fit_z_exposure", "z_exposure", "z_instrument"), names(coef(f)))[1]
		tibble(step = name, term, estimate = unname(coef(f)[term]), se_state = unname(se(f)[term]))
	}) |> list_rbind()
}

swing_bins <- function(cs) {
	map(list(c(2020L, 2016L), c(2024L, 2020L)), \(yy) {
		add_swing(cs, yy[1], yy[2]) |>
			mutate(decile = ntile(z_exposure, 10)) |>
			summarize(	units = n(),
						mean_z_exposure = mean(z_exposure),
						resid_swing = weighted.mean(resid_swing, votes_2000),
						.by = decile) |>
			mutate(swing = paste(yy[1], "-", yy[2]))
	}) |>
		list_rbind() |>
		arrange(swing, decile)
}


start_qa_log(paths$qa_log)

leads <- readRDS(paths$leads) |>
		filter(complete == 1) |>
		mutate(year = as.integer(year))
stopifnot("Balanced panel" = n_distinct(count(leads, year)$n) == 1,
			"2024 present" = 2024L %in% leads$year)
cs <- unit_cross_section(leads)
stopifnot("Complete cross-section" = !anyNA(cs))

log_qa("1. Cross-section", tibble(units = nrow(cs), states = n_distinct(cs$state_po),
									divisions = n_distinct(cs$division)))

results <- swings |>
	pmap(\(swing, y1, y0, role) test_swing(cs, swing, y1, y0, role)) |>
	list_rbind()

level_2020 <- results$estimate[results$swing == "2020 - 2000"]
change_old <- results$estimate[results$swing == "2020 - 2016"]
stopifnot(	"Frozen beta 20 match pred"  	= round(level_2020, 3) == memo_level_2020,
			"Frozen 2016 change match pred" = round(change_old, 3) == memo_change_2016)
threshold <- memo_level_2020 / 2

r3 <- function(x) round(x, 3)

ci_text <- function(lo, hi) paste0("[", r3(lo), ", ", r3(hi), "]")

log_qa("2. Frozen values (2000-2020 data)",
		results |>
			filter(swing != "2024 - 2020") |>
			transmute(swing, role, estimate = r3(estimate), memo = c(memo_level_2020, memo_change_2016)))

test <- filter(results, swing == "2024 - 2020")

log_qa(paste0("3. Prediction vs result: slope of the 2020 -> 2024 swing on exposure (points of R share per SD of exposure)"),
	tibble(row = c("Predicted if the gradient held",
					"Predicted if it lost half (threshold -L/2)",
					"Predicted if it lost all (-L)",
					"Estimated Delta"),
			slope 		= r3(c(0, -threshold, -memo_level_2020, test$estimate)),
            ci_state 	= c("", "", "", ci_text(test$ci_state_lo, test$ci_state_hi)),
            ci_wcr		= c("", "", "", ci_text(test$ci_wcr_lo, test$ci_wcr_hi))))

log_qa(paste0("3b. Inference for every swing (state-clustered and WCR, B = ", boot_reps, ", seed ", boot_seed, ")"),
		results |>
			transmute(swing, 
						estimate = r3(estimate),
						se_state = r3(se_state),
						p_state = r3(p_state),
						p_wcr = r3(p_wcr), 
						ci_state = ci_text(ci_state_lo, ci_state_hi),
						ci_wcr = ci_text(ci_wcr_lo, ci_wcr_hi),
						half_width_wcr = r3((ci_wcr_hi - ci_wcr_lo) / 2),
						first_stage = r3(first_stage),
						fs_wald_f = round(fs_wald_f, 1)))


results <- results |>
	mutate(bucket = bucket(estimate, ci_wcr_lo, ci_wcr_hi, threshold),
			near_cutoff = abs(ci_wcr_lo + threshold) <0.03 | abs(ci_wcr_lo) < 0.03 | abs(ci_wcr_hi) < 0.03)

log_qa(paste0("4. Section 4 bucket (WCR interval; threshold L/2 = ", threshold, "). "),
	results |>
		filter(swing != "2020 - 2000") |>
		transmute(swing, estimate = r3(estimate), ci_wcr = ci_text(ci_wcr_lo, ci_wcr_hi), bucket, near_cutoff))

log_qa("5. Descriptive ladder, 2020 -> 2024 swing (state-clustered SEs)",
		ladder(cs) |> mutate(across(c(estimate, se_state), r3)))

bins <- swing_bins(cs)
log_qa("6. Vote-weighted mean residual swing by exposure decile",
	bins |>
		mutate(resid_swing = r3(resid_swing)) |>
		select(swing, decile, resid_swing) |>
		pivot_wider(names_from = swing, values_from = resid_swing))

log_qa("7. Note",
		c("Delta is the primary estimand; the bucket uses the WCR interval only.",
		"The panel event study (08b) must reproduce Delta and adds beta(2024), the leads, the",
		"2012 vs 2008 comparison and the interpretation row."))

write_csv(results, file.path(paths$out_dir, "frozen_test.csv"))
write_csv(bins, file.path(paths$out_dir, "swing_bins.csv"))
message("Saved 08a outputs to ", paths$out_dir)