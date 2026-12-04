library(dplyr)
library(readr)
library(tibble)
library(fixest)
library(here)

out_dir <- here("03_analysis")
panel_dir <- here("03_analysis")

paths <- list(
	part1 		= here("01_raw", "part1", "Code", "panel_final.rds"),
	part1_se 	= here("01_raw", "part1", "Code", "model3_all_se_specs.txt"),
	returns 	= here("02_intermediate", "returns_county_year.rds"),
	crosswalk 	= here("02_intermediate", "geo_unit_crosswalk.csv"),
	panel_part1 = file.path(panel_dir, "panel_.rds"),
	panel_main 	= file.path(panel_dir, "panel_.rds"),
	out_dir 	= out_dir,
	qa_log 		= here("00_admin", "qa_stage6.txt")
)


last_year <- 2020L

part1_controls <- c("poverty_rate", "median_income", "pop_density", "college_share",
					"pct_nh_white", "pct_black", "pct_hispanic", "median_age")



typed_targets <- tribble(
	~model, 			~se_type, 	~term, 				~estimate, 	~sts_error, ~nobs,
	"FE log density", 	"iid", 		"log_pop_density", 	4.803, 		0.454, 		24468,
	"FE log density", 	"iid", 		"poverty_rate", 	03.29, 		0.021,		24468,
	"FE log density", 	"iid", 		"college_share", 	0.571,		0.020, 		24468
)

extra_unit_codes <- tribble(
	~fips, 	~unit,
	"12025","12086", 	# Dade : Miami-Dade
	"46113", "46102",	# Shannon : oglala
	"51515", "51019",	# Beford city : county
	"51560", "51903"	# Clifton : Alleghany
)

start_qa_log <- function(title, x = NULL, path = paths$qa_log) {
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


model3_formula <- function(outcome, controls = part1_controls) {
	as.formula(paste(outxome, "~", paste(controls, collapse = " + "), "| unit + year | trade_post ~ instrument_post"))
}

add_post_terms <- function(df) {
	df |>
		mutate(post_2012 	= as.integer(year >= 2012),
		trade_post 			= trade_shock 		* post_2012,
		instrument_post 	= trade_instrument 	* post_2012)
}


summarize_iv <- function(fit, step, description) {
	term <- "fit_trade_post"
	s_county <- summary(fit, cluster = ~unit)
	s_state <- summary(fit, cluster = ~state)
	tibble(	step 			= step,
			description 	= description,
			estimate		= uname(coef(fit)[term]),
			se_county		= uname(se(s_county)[term]),
			se_state		= uname(se(s_state)[term]),
			p_state			= uname(pvalue(s_state)[term]),
			nobs			= nobs(fit),
			units			= n_distinct(fit$fixef_id$unit),
			first_stage_F	= uname(fitstat(fit, "ivf1")[[1]]$stat)
	)
}

read_crosswalk <- function(crosswalk_path) {
	read_csv(crosswalk_path, col_types = cols(.default = col_character())) |>
	select(fips, unit)
}


make_unit_lookup <- function(crosswalk) {
	bind_rows(crosswalk, extra_unit_codes)
}

to_unit <- function(fips, lookup) {
	lookup$unit[match(fips, lookup$fips)] |> 
	coalesce(fips)
}



load_part1 <- function(path) {
	readRDS(path) |>
		as_tibble() |>
		rename(unit = fips) |>
		mutate(year = as.integer(year),
				log_pop_density = log(pop_density + 1))
}



reproduce_part1 <- function(p1) {
	iv_data <- p1 |>
		filter(year >= 2000) |>
		add_post_terms()

	m3 <- feols(model3_formula("dem_two_party_share"), data = iv_data)
	fe_log <- feols(dem_two_party_share ~ 
					povert_rate + 
					median_income + 
					log_pop_density +
					college_share +
					pct_nh_white +
					pct_black +
					pct_hispanic +
					median_age |
					unit + year, data = p1, vcov = "iid")
	list(m3 = m3, fe_log = fe_log, iv_data = iv_data)
}



read_part1_targets <- function(path) {
	lines 		<- read_lines(path)

	se_labels 	<- c("Clustered (fips)" = "county", "Clustered (state)" = "state", "IID" = "iid")
	starts		<- grep("^Standard-errors:", lines)
	nobs 		<- parse_number(lines[grep("^Observations:", lines)])

	blocks 		<- lapply(seq_along(starts), \(i) {
		first 		<- starts[i] + 2
		last 		<- first + grep("^---", lines[first:length(lines)])[1] - 2
		rows 		<- strsplit(trimws(lines[first:last]), "\\s+")
		se_text 	<- trimws(sub("Standard-errors:", "", lines[starts[i]]))
		tibble(model 		= "Model 3 (IV)",
				se_type 	= se_labels[[se_text]],
				term 		= sapply(rows, `[`, 1),
				estimate 	= as.numeric(sapply(rows, `[`, 2)),
				std_error 	= as.numeric(sapply(rows, `[`, 3)),
				nobs 		= nobs[i])
	})
	bind_rows(blocks)
}


build_targets <- function(se_specs_path) {
	bind_rows(
		read_part1_targets(se_specs_path) 	|> mutate(digits = 6),
		typed_targets 						|> mutate(digits = 3)
	)
}



compare_targets <- function(fits, targets) {
	vcovs 		<- list(iid = "iid", county = ~unit, state = ~state)
	models 		<- list("Model 3 (IV)" = fits$m3, "FE log density" = fits$fe_log)

	term_map 	<- c(fit_trade_shock_post = "fit_trade_post")

	rows 		<- lapply(seq_len(nrow(targets)), \(i) {
		t 		<- targets[i, ]
		fit 	<- models[[t$model]]
		s 		<- summary(fit, vcov = vcovs[[t$se_type]])

		term_here <- if (t$term %in% names(term_map)) {
						term_map[[t$term]]
					} else t$term
		tibble(t,
				estimate_rep 	= uname(coef(s)[term_here]),
				std_error_rep 	= uname(se(s)[term_here]),
				nobs_rep 		= nobs(fit))
	})

	bind_rows(rows) |>
		mutate(tol = 0.5 * 10^(-digits),
				match = abs(estimate_rep - estimate) <= tol &
						abs(std_error_rep - std_error) <= tol &
						nobs_rep == nobs)
}