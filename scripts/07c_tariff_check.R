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
	write_lines(c("Stage 7c QA log (tariff-exposure robustness row, 2000-2020 check)", 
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



unit_cross_section <- function(leads, tariff) {
	votes <- leads |>
		select(fips_unit, year, r_share) |>
		pivot_wider(names_from = year, values_from = r_share, names_prefix = "r_")
	leads |>
		filter(year == 2000L) |>
		select(fips_unit, state_po, division, votes_2000, z_exposure, z_instrument,
				all_of(baseline_vars)) |>
		left_join(votes, join_by(fips_unit)) |>
		left_join(select(tariff, fips_unit, z_tariff_us, z_tariff_retal, z_mfp), join_by(fips_unit))
}

swing_iv <- function(cs, controls) {
	feols(as.formula(paste("swing ~", paste(controls, collapse = " + "),
							"| division | z_exposure ~ z_instrument")),
	data = cs, weights = ~votes_2000, cluster = ~state_po)
}


swing_wcr <- function(cs, controls) {
	rhs <- paste(c(controls, "factor(division)"), collapse = " + ")
	fs <- lm(as.formula(paste("z_exposure ~ z_instrument +", rhs)), data = cs, weights = votes_2000)
	rf <- lm(as.formula(paste("swing ~ z_instrument +", rhs)), data = cs, weights = votes_2000)
	set.seed(boot_seed)
	dqrng::dqset.seed(boot_seed)
	boot <- boottest(rf, param = "z_instrument", clustid = "state_po",
					B = boot_reps, type = "webb", impose_null = TRUE)
	pi_1 <- unname(coef(fs)["z_instrument"])
	ci <- confint(boot)
	tibble(p_wcr = pval(boot), ci_wcr_lo = ci[1] / pi_1, ci_wcr_hi = ci[2] / pi_1)
}

test_swing <- function(cs, model, swing, y1, y0, role) {
	cs$swing <- cs[[paste0("r_", y1)]] - cs[[paste0("r_", y0)]]
	fit <- swing_iv(cs, control_sets[[model]])
	ct <- coeftable(fit)
	get <- function(term, col) if (term %in% rownames(ct)) ct[term, col] else NA_real_
	tibble(model, swing, role,
			nobs 		= nobs(fit),
			trade 		= get("fit_z_exposure", "Estimate"),
			trade_se 	= get("fit_z_exposure", "Std. Error"),
			trade_p 	= get("fit_z_exposure", "Pr(>|t|)"),
			us 			= get("z_tariff_us", "Estimate"),
			us_se 		= get("z_tariff_us", "Std. Error"),
			retal 		= get("z_tariff_retal", "Estimate"),
			retal_se 	= get("z_tariff_retal", "Std. Error"),
			mfp 		= get("z_mfp", "Estimate"),
			mfp_se 		= get("z_mfp", "Std. Error"))
}


start_qa_log(paths$qa_log)

leads	<- readRDS(paths$leads) |> filter(year <= last_year, complete == 1) |> mutate(year = as.integer(year))
tariff	<- readRDS(paths$tariff)
stopifnot("Input cut at 2020" = max(leads$year) <= last_year)

cs_all 	<- unit_cross_section(leads, tariff)
cs		<- filter(cs_all, !is.na(z_tariff_us), !is.na(z_tariff_retal), !is.na(z_mfp))
stopifnot("Complete common sample" = !anyNA(cs))

log_qa("1. Common sample", tibble(	units_all = nrow(cs_all), units_with_tariff = nrow(cs), 
									dropped = paste(setdiff(cs_all$fips_unit, cs$fips_unit), collapse = ", ")))

results <- cross_join(tibble(model = names(control_sets)), swings) |>
	pmap(\(model, swing, y1, y0, role) test_swing(cs, model, swing, y1, y0, role)) |>
	list_rbind()

r3 <- function(x) round(x, 3)
cell <- function(b, s) paste0(r3(b), " (", r3(s), ")")

log_qa("2. Trade estimate with and without the tariff terms (points of R share per SD of exposure; state-clustered SEs)",
		results |>
        	filter(swing %in% c("2020 - 2016", "2020 - 2000")) |>
        	transmute(swing, model, nobs, trade = cell(trade, trade_se), p_state = r3(trade_p)))

wcr <- map(names(control_sets), \(m) {
	cs$swing <- cs$r_2020 - cs$r_2016
	mutate(swing_wcr(cs, control_sets[[m]]), model = m)
}) |> list_rbind()
log_qa(paste0("2b. WCR bootstrap for the 2020 - 2016 change (Webb, B = ", boot_reps, ", seed ", boot_seed,
            	"); interval = reduced-form interval / first stage"),
		wcr |> transmute(model, p_wcr = r3(p_wcr),
                        ci_wcr = paste0("[", r3(ci_wcr_lo), ", ", r3(ci_wcr_hi), "]"),
                        half_width = r3((ci_wcr_hi - ci_wcr_lo) / 2)))

log_qa("3. Tariff coefficients by swing (per SD of each measure; state-clustered SEs). Swings ending before 2018 are placebos.",
		results |>
        	filter(model != "primary") |>
        	transmute(model, swing, role, us = cell(us, us_se), retal = cell(retal, retal_se),
            		mfp = if_else(is.na(mfp), "", cell(mfp, mfp_se))))

log_qa("4. Note",
		c("The tariff terms are year-specific, so any older trend they track is absorbed in",
        "each year; the placebo rows show whether the measure tracks such trends. The",
        "2024 row will use the same terms; the tariff measures cover tariffs in force",
        "by October 2018 only."))

write_csv(results |> left_join(mutate(wcr, swing = "2020 - 2016"), join_by(model, swing)),
			file.path(paths$out_dir, "tariff_check.csv"))
message("Saved tariff_check.csv to ", paths$out_dir)