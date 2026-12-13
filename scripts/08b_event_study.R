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
	leads	= file.path(out_dir, "panel_leads.rds"),
	frozen 	= file.path(out_dir, "frozen_test.csv"),
	inf_07b = file.path(out_dir, "primary_inference_test.csv"),
	es_07b 	= file.path(out_dir, "noslopes_event_study.csv"),
	out_dir = out_dir,
	qa_log 	= here("00_admin", "qa_stage8b.txt")
)

boot_reps <- 9999L
boot_seed <- 20261204L

baseline_vars <- c("base_poverty_rate", "base_log_median_income", "base_log_density",
                	"base_college_share", "base_grad_share", "base_pct_nh_white",
                	"base_pct_black", "base_pct_hispanic", "base_median_age")
noslopes_drop <- c("base_college_share", "base_grad_share", "base_pct_hispanic")

control_sets <- list(primary	= baseline_vars,
					no_slopes 	= setdiff(baseline_vars, noslopes_drop))

memo_level_2020	<- 0.716
threshold		<- memo_level_2020 / 2

contrasts <- tribble(
	~estimand,				~y1, 	~y0,	~role,
	"Delta: 2024 - 2020", 	2024L, 	2020L, 	"primary",
	"beta(2024)", 			2024L, 	2000L, 	"secondary",
	"beta(2020)", 			2020L, 	2000L, 	"reference level L",
	"lead 1992", 			1992L, 	2000L, 	"placebo lead",
	"lead 1996", 			1996L, 	2000L, 	"placebo lead",
	"2012 - 2008", 			2012L, 	2008L, 	"descriptive",
	"beta(2004)", 			2004L, 	2000L, 	"event study",
	"beta(2008)", 			2008L, 	2000L, 	"event study",
	"beta(2012)", 			2012L, 	2000L, 	"event study",
	"beta(2016)", 			2016L, 	2000L, 	"event study"
)

start_qa_log <- function(path) {
	write_lines(c("Stage 8b QA log (primary IV event study, 1992-2024)",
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
	tibble(	year 		= as.integer(sub("fit_expo_x", "", rownames(ct)[keep])),
			estimate 	= ct[keep, "Estimate"],
			se_state 	= ct[keep, "Std. Error"])
}

panel_contrast <- function(fit, y1, y0) {
	b <- coef(fit)
	get_b <- function(y) if (y == 2000L) 0 else b[[paste0("fit_expo_x", y)]]
	get_b(y1) - get_b(y0)
}



unit_cross_section <- function(leads) {
	votes <- leads |>
		select(fips_unit, year, r_share) |>
		pivot_wider(names_from = year, values_from = r_share, names_prefix = "r_")
	leads |>
		filter(year == 2000L) |>
		select(fips_unit, state_po, division, votes_2000, z_exposure, z_instrument, all_of(baseline_vars)) |>
		left_join(votes, join_by(fips_unit))
}

add_swing <- function(cs, y1, y0) {
	cs$swing <- cs[[paste0("r_", y1)]] - cs[[paste0("r_", y0)]]
	cs
}

rhs <- function(controls) paste(c(controls, "factor(division)"), collapse = " + ")

swing_iv <- function(cs, controls, vcov = ~state_po) {
	feols(as.formula(paste("swing ~", paste(controls, collapse = " + "), "| division | z_exposure ~ z_instrument")),
			data = cs, weights = ~votes_2000, vcov = vcov)
}


swing_wcr <- function(cs, controls) {
	fs <- lm(as.formula(paste("z_exposure ~ z_instrument +", rhs(controls))), 
			data = cs, weights = votes_2000)
	rf <- lm(as.formula(paste("swing ~ z_instrument +", rhs(controls))),
			data = cs, weights = votes_2000)
	set.seed(boot_seed)
	dqrng::dqset.seed(boot_seed)
	boot <- boottest(rf, param = "z_instrument", clustid = "state_po",
					B = boot_reps, type = "webb", impose_null = TRUE)
	pi_1 <- unname(coef(fs)["z_instrument"])
	ci   <- confint(boot)
	tibble(	first_stage = pi_1,
			p_wcr 		= pval(boot),
			ci_wcr_lo 	= ci[1] / pi_1,
			ci_wcr_hi 	= ci[2] / pi_1)
}


est_contrast <- function(cs, controls, y1, y0) {
	cs  <- add_swing(cs, y1, y0)
	iv  <- swing_iv(cs, controls)
	est <- unname(coef(iv)["fit_z_exposure"])
	se  <- unname(se(iv)["fit_z_exposure"])
	tibble(	estimate 	= est,
			se_state 	= se,
			p_state 	= unname(pvalue(iv)["fit_z_exposure"]),
			ci_state_lo = est - qnorm(0.975) * se,
			ci_state_hi = est + qnorm(0.975) * se) |>
		bind_cols(swing_wcr(cs, controls))
}


first_stage_f <- function(cs, controls) {
	cs <- add_swing(cs, 2024L, 2020L)
	tibble(iid_f 			= fitstat(swing_iv(cs, controls, vcov = "iid"), "ivf1")[[1]]$stat,
			state_wald_f 	= fitstat(swing_iv(cs, controls), "ivwald1")[[1]]$stat)
}

bucket <- function(estimate, lo, hi, threshold) {
	case_when(	hi < 0 & estimate <= -threshold ~ "Weakened",
				lo > -threshold & lo > 0 		~ "Held (held and grew)",
				lo > -threshold 				~ "Held",
				.default 						= "Inconclusive")
}

start_qa_log(paths$qa_log)

leads <- readRDS(paths$leads) |> filter(complete == 1) |> mutate(year = as.integer(year))
stopifnot("Balanced panel" = n_distinct(count(leads, year)$n) == 1,
			"1992 to 2024" = all(c(1992L, 2024L) %in% leads$year))
cs <- unit_cross_section(leads)
stopifnot("Complete cross-section" = !anyNA(cs))

log_qa("1. Samples", tibble(panel_rows = nrow(leads), 
									elections = n_distinct(leads$year),
									units = nrow(cs), 
									states = n_distinct(cs$state_po),
									divisions = n_distinct(cs$division)))

fits <- map(control_sets, \(controls) event_study(leads, controls))

estimands <- cross_join(tibble(model = names(control_sets)), contrasts) |>
	mutate(	est = pmap(list(model, y1, y0),
						\(model, y1, y0) est_contrast(cs, control_sets[[model]], y1, y0)),
			panel_estimate = pmap_dbl(list(model, y1, y0),
						\(model, y1, y0) panel_contrast(fits[[model]], y1, y0))) |>
	unnest(est)


r3 <- function(x) round(x, 3)
ci_text <- function(lo, hi) paste0("[", r3(lo), ", ", r3(hi), "]")

log_qa("2a. Check: cross-section IV = panel",
       estimands |>
         transmute(model, estimand, estimate = round(estimate, 6),
                   panel_estimate = round(panel_estimate, 6),
                   equal = abs(estimate - panel_estimate) < 1e-6))
stopifnot("Cross-section != panel" =
            all(abs(estimands$estimate - estimands$panel_estimate) < 1e-6))

frozen <- read_csv(paths$frozen, show_col_types = FALSE) |> filter(swing == "2024 - 2020")
delta  <- filter(estimands, model == "primary", estimand == "Delta: 2024 - 2020")
delta_check <- tibble(source = c("08a", "08b"),
                      estimate  = c(frozen$estimate,  delta$estimate),
                      ci_wcr_lo = c(frozen$ci_wcr_lo, delta$ci_wcr_lo),
                      ci_wcr_hi = c(frozen$ci_wcr_hi, delta$ci_wcr_hi))
log_qa("2b. Check: Delta + WCR = 08a", delta_check)
stopifnot("Delta != 08a" =
            abs(frozen$estimate - delta$estimate) < 1e-8 &&
            abs(frozen$ci_wcr_lo - delta$ci_wcr_lo) < 1e-8 &&
            abs(frozen$ci_wcr_hi - delta$ci_wcr_hi) < 1e-8)

es_07b <- read_csv(paths$es_07b, show_col_types = FALSE)
es_check <- map(names(fits), \(m) event_coefs(fits[[m]]) |> mutate(model = m)) |>
	list_rbind() |>
	inner_join(es_07b, join_by(model, year), suffix = c("", "_07b")) |>
	mutate(	diff_estimate 	= estimate - estimate_07b,
			diff_se 		= se_state - se_state_07b)
log_qa("2c. Check: panel coefficients 1992-2020 = 07b (SEs can move slightly in the small N sample)",
		es_check |> transmute(model, year, 
							estimate = r3(estimate), 
							diff_estimate = signif(diff_estimate, 2),
							se_state = r3(se_state), 
							diff_se = signif(diff_se, 2)))
stopifnot("1992-2020 coefficients != 07b" = all(abs(es_check$diff_estimate) < 1e-8))

inf_07b <- read_csv(paths$inf_07b, show_col_types = FALSE) |>
	select(model, y1, y0, rf_p_wcr, iv_ci_wcr_lo, iv_ci_wcr_hi)
wcr_check <- estimands |>
	inner_join(inf_07b, join_by(model, y1, y0)) |>
	mutate(equal = 	abs(p_wcr - rf_p_wcr) < 1e-8 &
					abs(ci_wcr_lo - iv_ci_wcr_lo) < 1e-8 & abs(ci_wcr_hi - iv_ci_wcr_hi) < 1e-8)
log_qa("2d. Check: WCR p & interval for beta(2020) & leads = 07b",
		wcr_check |> transmute(model, estimand, p_wcr = r3(p_wcr), p_wcr_07b = r3(rf_p_wcr), equal))
stopifnot("WCR != 07b" = all(wcr_check$equal), "07b rows found" = nrow(wcr_check) == 6)


event_study_tbl <- estimands |>
	filter(y0 == 2000L) |>
	transmute(model, 
				year = y1, 
				estimate, 
				se_state, 
				ci_state_lo, 
				ci_state_hi,
				p_wcr, 
				ci_wcr_lo, 
				ci_wcr_hi) |>
	bind_rows(tibble(model = names(control_sets), 
					year = 2000L, 
					estimate = 0)) |>
	arrange(model, year)

log_qa(paste0("3. Event study, 1992-2024 (base 2000; R share per SD of exposure; ",
	"WCR: Webb, B = ", boot_reps, ", seed ", boot_seed, ")"),
	event_study_tbl |>
		transmute(model, year, 
					estimate = r3(estimate), 
					se_state = r3(se_state),
					ci_state = ifelse(year == 2000L, "base", ci_text(ci_state_lo, ci_state_hi)),
					p_wcr = r3(p_wcr),
					ci_wcr = ifelse(year == 2000L, "base", ci_text(ci_wcr_lo, ci_wcr_hi))))

primary <- filter(estimands, model == "primary")
log_qa(paste0("4. Primary model. Bucket for Delta (threshold L/2 = ", threshold, ")"),
		primary |>
			filter(role != "event study") |>
			transmute(estimand, role, 
						estimate = r3(estimate), 
						p_state = r3(p_state), 
						p_wcr = r3(p_wcr),
						ci_state = ci_text(ci_state_lo, ci_state_hi), 
						ci_wcr = ci_text(ci_wcr_lo, ci_wcr_hi),
						bucket = ifelse(estimand == "Delta: 2024 - 2020",
										bucket(estimate, ci_wcr_lo, ci_wcr_hi, threshold), ""),
						near_cutoff = ifelse(estimand == "Delta: 2024 - 2020",
											abs(ci_wcr_lo + threshold) < 0.03 | abs(ci_wcr_lo) < 0.03 | abs(ci_wcr_hi) < 0.03, NA)))

log_qa("4b. Joint analytic state-clustered Wald test of 1992 and 1996 leads",
	tibble(model = names(fits),
			leads_joint_p = map_dbl(fits, \(f) r3(wald(f, keep = "^fit_expo_x199", print = FALSE)$p))))

log_qa("4c. First-stage F, cross-section (weighted exposure on instrument, controls, division dummies)",
		map(names(control_sets), \(m) first_stage_f(cs, control_sets[[m]]) |> 
			mutate(model = m, .before = 1)) |>
			list_rbind() |>
			left_join(distinct(estimands, model, first_stage), join_by(model)) |>
			mutate(first_stage = r3(first_stage), across(ends_with("_f"), \(x) round(x, 1))))

interp <- estimands |>
	filter(estimand %in% c("Delta: 2024 - 2020", "beta(2024)")) |>
	transmute(model, estimand, estimate, ci_wcr_lo, ci_wcr_hi, p_wcr)
delta_gap <- with(filter(interp, estimand == "Delta: 2024 - 2020"), estimate[model == "primary"] - estimate[model == "no_slopes"])

log_qa("5. Interpretation row: primary vs no education or Hispanic slopes",
	interp |>
		transmute(	estimand, 
					model, 
					estimate = r3(estimate), 
					p_wcr = r3(p_wcr),
					ci_wcr = ci_text(ci_wcr_lo, ci_wcr_hi)) |>
		arrange(estimand, model))
log_qa("5b. Difference of the two Deltas",
c(paste0("Delta(primary) - Delta(no-slopes) = ", r3(delta_gap)),
"2016 -> 2020 reference: 0.430 - 0.488 = -0.058."))

write_csv(event_study_tbl, file.path(paths$out_dir, "event_study.csv"))
write_csv(estimands, file.path(paths$out_dir, "event_study_estimands.csv"))
message("Saved 08b outputs to ", paths$out_dir)
