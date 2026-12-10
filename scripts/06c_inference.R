library(dplyr)
library(readr)
library(tibble)
library(fixest)
library(fwildclusterboot)
library(here)

out_dir <- here("03_analysis")

paths <- list(
	part1   = here("01_raw", "part1", "Code", "panel_final.rds"),
	panel   = file.path(out_dir, "panel_main.rds"),
	out_dir = out_dir,
	qa_log  = here("00_admin", "qa_stage6c.txt")
)

last_year  <- 2020L
boot_reps  <- 9999L
boot_seed  <- 20261204L

part1_controls <- c("poverty_rate", "median_income", "pop_density", "college_share",
					"pct_nh_white", "pct_black", "pct_hispanic", "median_age")


start_qa_log <- function(path) {
	write_lines(c("Stage 6c QA log (inference tool test)",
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

add_post_terms <- function(df) {
	df |>
		mutate(post_2012       = as.integer(year >= 2012),
			trade_post      = trade_shock * post_2012,
			instrument_post = trade_instrument * post_2012)
}

load_p1 <- function(path) {
	readRDS(path) |>
		as_tibble() |>
		rename(unit = fips) |>
		mutate(year = as.integer(year)) |>
		filter(year >= 2000, year <= last_year) |>
		add_post_terms() |>
		mutate(outcome = dem_two_party_share)
}

load_p2 <- function(path) {
	readRDS(path) |>
		filter(year <= last_year, complete == 1) |>
		rename(unit = fips_unit, state = state_po,
			trade_shock = z_exposure, trade_instrument = z_instrument) |>
		mutate(year = as.integer(year)) |>
		add_post_terms() |>
		mutate(outcome = r_share)
}

complete_sample <- function(df) {
	df |>
		filter(if_all(all_of(c("outcome", part1_controls, "trade_post", "instrument_post", "unit", "year", "state")), 
		\(x) !is.na(x)))
}


iv_formula <- function() {
	as.formula(paste("outcome ~", paste(part1_controls, collapse = " + "), "| unit + year | trade_post ~ instrument_post"))
}

rf_formula <- function() {
	as.formula(paste("outcome ~ instrument_post +", paste(part1_controls, collapse = " + "), "| unit + year"))
}


first_stage_strength <- function(data) {
	f_stat <- function(vcov, type) {
		fit <- feols(iv_formula(), data = data, vcov = vcov)
		unname(fitstat(fit, type)[[1]]$stat)
	}
	tibble(iid_f      = f_stat("iid", "ivf1"),
		county_wald_f = f_stat(~unit,  "ivwald1"),
		state_wald_f  = f_stat(~state, "ivwald1"))
}


demean_for_boot <- function(data) {
  vars <- c("outcome", "instrument_post", part1_controls)
  demeaned <- fixest::demean(as.matrix(data[vars]), f = data[c("unit", "year")])
  out <- as.data.frame(demeaned)
  out$state <- data$state
  out
}

wcr_bootstrap <- function(data) {
  demeaned <- demean_for_boot(data)
  lm_fit <- lm(as.formula(paste("outcome ~ 0 + instrument_post +", paste(part1_controls, collapse = " + "))), data = demeaned)
  set.seed(boot_seed)
  dqrng::dqset.seed(boot_seed)
  boot <- boottest(lm_fit, param = "instrument_post", clustid = "state",
				   B = boot_reps, type = "webb", impose_null = TRUE)
  list(boot = boot, lm_coef = unname(coef(lm_fit)["instrument_post"]))
}

test_model <- function(label, data) {
  data   <- complete_sample(data)
  iv_fit <- feols(iv_formula(), data = data, vcov = "iid")
  iv_st  <- summary(iv_fit, vcov = ~state)
  rf_fit <- feols(rf_formula(), data = data, vcov = "iid")
  rf_st  <- summary(rf_fit, vcov = ~state)
  wcr    <- wcr_bootstrap(data)
  boot   <- wcr$boot
  ci     <- confint(boot)

  bind_cols(
	tibble(model         = label,
		   nobs          = nobs(iv_fit),
		   states        = n_distinct(data$state),
		   iv_estimate   = unname(coef(iv_st)["fit_trade_post"]),
		   iv_se_state   = unname(se(iv_st)["fit_trade_post"]),
		   iv_p_state    = unname(pvalue(iv_st)["fit_trade_post"]),
		   rf_estimate   = unname(coef(rf_st)["instrument_post"]),
		   rf_se_state   = unname(se(rf_st)["instrument_post"]),
		   rf_p_state    = unname(pvalue(rf_st)["instrument_post"]),
		   rf_lm_coef    = wcr$lm_coef,
		   rf_p_wcr      = pval(boot),
		   rf_ci_wcr_lo  = ci[1],
		   rf_ci_wcr_hi  = ci[2]),
	first_stage_strength(data)
  )
}


save_outputs <- function(tbl, out_dir) {
  write_csv(tbl, file.path(out_dir, "inference_test.csv"))
  message("Saved inference_test.csv to ", out_dir)
}


start_qa_log(paths$qa_log)

results <- bind_rows(
  test_model("P1: Part 1 Model 3 (B0), Democratic share, $1,000 per worker", load_p1(paths$part1)),
  test_model("P2: Part 2 B5 with vote fixes, Republican share, per SD",      load_p2(paths$panel))
)

log_qa("1. IV estimate and state-clustered inference",
	   results |> select(model, nobs, states, iv_estimate, iv_se_state, iv_p_state))
log_qa(paste0("2. Reduced form: analytic state-clustered p vs WCR bootstrap p (Webb weights, B = ",
			  boot_reps, ", seed ", boot_seed, ")"),
	   results |> select(model, rf_estimate, rf_se_state, rf_p_state, rf_p_wcr,
						 rf_ci_wcr_lo, rf_ci_wcr_hi))
log_qa("2b. Demeaned lm() coefficient equals the fixest two-way FE coefficient",
	   results |> transmute(model, rf_estimate, rf_lm_coef,
							equal = abs(rf_estimate - rf_lm_coef) < 1e-8))
stopifnot("FWL coefficient must equal fixest" = all(abs(results$rf_estimate - results$rf_lm_coef) < 1e-8))
log_qa("3. First-stage F: iid vs cluster-robust Wald F (unscaled; one instrument)",
	   results |> select(model, iid_f, county_wald_f, state_wald_f))
log_qa("3b. Note",
	   c("Stage 6 reported only the iid F (17,824 for Part 1). The state-clustered Wald F",
		 "is the one to report for state-clustered inference."))

save_outputs(results, paths$out_dir)
