library(dplyr)
library(tidyr)
library(readr)
library(purrr)
library(tibble)
library(here)
library(fixest)

out_dir <- here("03_analysis")

paths <- list(
	leads   = file.path(out_dir, "panel_leads.rds"),
	panel   = file.path(out_dir, "panel_main.rds"),
	out_dir = out_dir,
	qa_log  = here("00_admin", "qa_stage7a.txt")
)

last_year <- 2020L
mde_factor <- qnorm(0.975) + qnorm(0.80)

part1_controls <- c("poverty_rate", "median_income", "pop_density", "college_share",
					"pct_nh_white", "pct_black", "pct_hispanic", "median_age")
baseline_vars  <- c("base_poverty_rate", "base_log_median_income", "base_log_density",
					"base_college_share", "base_grad_share", "base_pct_nh_white",
					"base_pct_black", "base_pct_hispanic", "base_median_age")

time_effects <- c(year     = "fips_unit + year",
				division = "fips_unit + division^year",
				state    = "fips_unit + state_po^year")


start_qa_log <- function(path) {
write_lines(c("Stage 7a QA log (design comparison, 2000-2020 and 1992/1996 leads)",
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


load_leads <- function(path) {
readRDS(path) |>
	filter(year <= last_year, complete == 1) |>
	mutate(year = as.integer(year))
}

load_part1_sample <- function(path, leads) {
readRDS(path) |>
	filter(year <= last_year, complete == 1) |>
	mutate(year = as.integer(year)) |>
	left_join(distinct(leads, fips_unit, division), join_by(fips_unit))
}


event_years <- function(years_used) setdiff(sort(unique(years_used)), 2000L)

design_formula <- function(controls, fe, years) {
endog <- paste0("expo_x", years)
inst  <- paste0("inst_x", years)
ctrl  <- if (controls == "part1") {
	part1_controls
} else {
	paste0("i(year, ", baseline_vars, ", ref = 2000)")
}
as.formula(paste("r_share ~", paste(ctrl, collapse = " + "),
				"|", time_effects[[fe]],
				"|", paste(endog, collapse = " + "), "~", paste(inst, collapse = " + ")))
}

fit_design <- function(data, controls, fe, weighted) {
stopifnot("No year after 2020 may enter a model" = max(data$year) <= last_year)
years <- event_years(data$year)
feols(design_formula(controls, fe, years), data = data,
		weights = if (weighted) ~votes_2000 else NULL,
		cluster = ~state_po)
}


design_coefs <- function(fit) {
	ct <- coeftable(fit)
	keep <- grepl("^fit_expo_x", rownames(ct))
	tibble(year     = as.integer(sub("fit_expo_x", "", rownames(ct)[keep])),
			estimate = ct[keep, "Estimate"],
			se_state = ct[keep, "Std. Error"])
}


se_of_change <- function(fit, y1, y0) {
	v  <- vcov(fit)
	a  <- paste0("fit_expo_x", y1)
	b  <- paste0("fit_expo_x", y0)
	sqrt(v[a, a] + v[b, b] - 2 * v[a, b])
}

lead_test <- function(fit) {
	if (!"fit_expo_x1992" %in% names(coef(fit))) return(NA_real_)
	wald(fit, keep = "^fit_expo_x199", print = FALSE)$p
}

summarize_design <- function(fit, coefs) {
	b <- setNames(coefs$estimate, coefs$year)
	s <- setNames(coefs$se_state, coefs$year)
	se_chg <- se_of_change(fit, 2020, 2016)
	tibble(nobs          = nobs(fit),
			units         = fit$fixef_sizes[["fips_unit"]],
			lead_1992     = b["1992"], lead_1996 = b["1996"],
			se_1992       = s["1992"], se_1996   = s["1996"],
			leads_joint_p = lead_test(fit),
			b_2008 = b["2008"], b_2012 = b["2012"], b_2016 = b["2016"], b_2020 = b["2020"],
			se_2020       = s["2020"],
			se_change_2020_2016 = se_chg,
			mde_level_2024  = mde_factor * s["2020"],
			mde_change_2024 = mde_factor * se_chg)
}



design_grid <- function() {
	bind_rows(
		expand_grid(controls = "part1",    years = "2000-2020"),
		expand_grid(controls = "baseline", years = c("1992-2020", "2000-2020"))) |>
	expand_grid(fe = names(time_effects), weighted = c(FALSE, TRUE)) |>
	mutate(design = sprintf("%s | %s | %s FE | %s", controls, years, fe,
							if_else(weighted, "weighted", "unweighted")))
}

run_grid <- function(grid, leads, part1_sample) {
	results <- pmap(grid, \(controls, years, fe, weighted, design) {
		data <- if (controls == "part1") part1_sample else leads
		if (years == "2000-2020") data <- filter(data, year >= 2000)
		fit   <- fit_design(data, controls, fe, weighted)
		coefs <- design_coefs(fit)
		list(coefs   = mutate(coefs, design = design),
			summary = mutate(summarize_design(fit, coefs), design = design))
	})
	list(coefs   = map(results, "coefs")   |> list_rbind(),
		summary = map(results, "summary") |> list_rbind() |>
					left_join(grid, join_by(design)) |>
					relocate(design, controls, years, fe, weighted))
}


save_outputs <- function(res, out_dir) {
	write_csv(res$coefs,   file.path(out_dir, "design_comparison_coefs.csv"))
	write_csv(res$summary, file.path(out_dir, "design_comparison_summary.csv"))
	message("Saved design comparison tables to ", out_dir)
}


start_qa_log(paths$qa_log)

leads        <- load_leads(paths$leads)
part1_sample <- load_part1_sample(paths$panel, leads)
stopifnot("Inputs cut at 2020" = max(leads$year) <= last_year, max(part1_sample$year) <= last_year)

log_qa("1. Estimation samples (complete rows, year <= 2020)",
	bind_rows(leads        |> count(year) |> mutate(sample = "baseline (05b)"),
				part1_sample |> count(year) |> mutate(sample = "Part I controls (05)")) |>
		pivot_wider(names_from = sample, values_from = n))

grid <- design_grid()
res  <- run_grid(grid, leads, part1_sample)

r2 <- function(x) round(x, 3)
log_qa("2. Pre-period: 1992 and 1996 leads",
	res$summary |>
		filter(years == "1992-2020") |>
		transmute(fe, weighted, lead_1992 = r2(lead_1992), se_1992 = r2(se_1992),
				lead_1996 = r2(lead_1996), se_1996 = r2(se_1996),
				leads_joint_p = r2(leads_joint_p)))
log_qa("3. Event-study coefficients 2008-2020 (points of R share per SD of exposure)",
	res$summary |>
		transmute(controls, years, fe, weighted, nobs,
				b_2008 = r2(b_2008), b_2012 = r2(b_2012),
				b_2016 = r2(b_2016), b_2020 = r2(b_2020), se_2020 = r2(se_2020)))
log_qa("4. Power: SE of b(2020) - b(2016) and minimum detectable effects (80% power, 5% two-sided)",
	res$summary |>
		transmute(controls, years, fe, weighted,
				se_change = r2(se_change_2020_2016),
				mde_change_2024 = r2(mde_change_2024),
				mde_level_2024  = r2(mde_level_2024)))
save_outputs(res, paths$out_dir)
