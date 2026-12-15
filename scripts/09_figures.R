library(dplyr)
library(readr)
library(ggplot2)
library(ggrepel)
library(ggtext)
library(sf)
library(tigris)
library(here)

options(tigris_use_cache = TRUE)

out_dir <- here("03_analysis")
fig_dir <- file.path(out_dir, "figures")
dir.create(fig_dir, showWarnings = FALSE)

paths <- list(
	exposure 		= here("02_intermediate", "exposure_unit.rds"),
	crosswalk 		= here("02_intermediate", "geo_unit_crosswalk.csv"),
	panel_leads 	= file.path(out_dir, "panel_leads.rds"),
	bridge 			= file.path(out_dir, "replication_bridge.csv"),
	event_study 	= file.path(out_dir, "event_study.csv"),
	swing_bins 		= file.path(out_dir, "swing_bins.csv"),
	design_b 		= file.path(out_dir, "design_b.csv"),
	robustness 		= file.path(out_dir, "robustness.csv"),
	robust_panel 	= file.path(out_dir, "robustness_panel.csv")
)

fig_numbers <- c(exposure_map = 1, 
				education_trends = 2, 
				replication_bridge = 3,
				event_study = 4, 
				swing_bins = 5, 
				robustness_delta = 6, 
				design_b = 7)

font_family <- "Times New Roman"

level_2020 <- 0.716
threshold  <- level_2020 / 2


non_contiguous <- c("02", "15", "60", "66", "69", "72", "78")


sources <- list(
	mit 	= "MIT Election Data and Science Lab",
	algara 	= "Algara and Amlani (2021)",
	autor 	= "Autor et al. (2020)",
	nhgis 	= "IPUMS NHGIS",
	saipe 	= "U.S. Census Bureau SAIPE",
	bea 	= "Bureau of Economic Analysis",
	bbc 	= "Blanchard et al. (2024)",
	census 	= "U.S. Census Bureau cartographic boundary files (2020)"
)


make_note <- function(text, source_keys) {
	srcs <- paste(unlist(sources[source_keys]), collapse = "; ")
	paste0("*Note.* ", text, "<br>Sources: ", srcs, ".")
}

minus_labels <- scales::label_number(style_negative = "minus")

theme_apa <- function() {
	theme_classic(base_size = 11, base_family = font_family) +
		theme(text 					= element_text(color = "black"),
			plot.title 				= element_text(face = "bold", size = 12, hjust = 0),
			plot.subtitle 			= element_text(face = "italic", size = 12, hjust = 0,
													margin = margin(t = 6, b = 10)),
			plot.caption 			= element_textbox_simple(size = 9, lineheight = 1.2,
															margin = margin(t = 12)),
			axis.title.x 			= element_markdown(size = 11, margin = margin(t = 6)),
			axis.title.y 			= element_markdown(size = 11, angle = 90, margin = margin(r = 6)),
			plot.title.position 	= "plot",
			plot.caption.position 	= "plot",
			axis.line 				= element_line(color = "black", linewidth = 0.5),
			axis.ticks 				= element_line(color = "black"),
			axis.text 				= element_text(color = "black", size = 10),
			legend.position 		= "bottom",
			legend.title 			= element_blank(),
			legend.text 			= element_text(size = 10),
			legend.key.width 		= unit(1.2, "cm"),
			plot.margin 			= margin(t = 20, r = 20, b = 20, l = 20),
			plot.background 		= element_rect(fill = "white", color = NA))
}

save_figure <- function(plot, data, name, width = 7, height = 6) {
	ggsave(file.path(fig_dir, paste0(name, ".png")), plot, width = width, height = height,
		dpi = 300, device = ragg::agg_png, bg = "white")
	write_csv(data, file.path(fig_dir, paste0(name, "_data.csv")))
	message("Saved ", name, ".png and ", name, "_data.csv")
}

fig_title <- function(name) paste("Figure", fig_numbers[[name]])

exposure_quintiles <- function(path) {
	exposure <- readRDS(path) |>
		select(fips_unit, exposure)
	cuts <- quantile(exposure$exposure, probs = seq(0, 1, by = 0.2), na.rm = TRUE)
	labels <- sprintf("%.2f to %.2f", head(cuts, -1), tail(cuts, -1))
	exposure |>
		mutate(quintile = as.character(cut(exposure, cuts, labels = labels, include.lowest = TRUE)),
				quintile = factor(coalesce(quintile, "No data"), levels = c(labels, "No data")))
}

exposure_map_data <- function(path_exposure, path_crosswalk) {
	crosswalk <- read_csv(path_crosswalk, col_types = cols(.default = "c")) |>
		select(fips, fips_unit = unit)
	counties(cb = TRUE, resolution = "20m", year = 2020, progress_bar = FALSE) |>
		filter(!STATEFP %in% non_contiguous) |>
		select(fips = GEOID) |>
		left_join(crosswalk, by = "fips") |>
		mutate(fips_unit = coalesce(fips_unit, fips)) |>
		left_join(exposure_quintiles(path_exposure), by = "fips_unit") |>
		mutate(quintile = coalesce(quintile, factor("No data", levels = levels(quintile)))) |>
		st_transform(5070)
}

state_outlines <- function() {
	states(cb = TRUE, resolution = "20m", year = 2020, progress_bar = FALSE) |>
		filter(!STATEFP %in% non_contiguous) |>
		st_transform(5070)
}

plot_exposure_map <- function(map, outlines) {
	ggplot() +
		geom_sf(data = map, aes(fill = quintile), color = "gray55", linewidth = 0.02) +
		geom_sf(data = outlines, fill = NA, color = "black", linewidth = 0.25) +
		scale_fill_manual(values = c("gray95", "gray75", "gray55", "gray35", "gray12", "white"),
			drop = FALSE) +
		guides(fill = guide_legend(nrow = 2, byrow = TRUE,
			override.aes = list(color = "black", linewidth = 0.2))) +
		coord_sf(datum = NA) +
		labs(title = fig_title("exposure_map"),
			subtitle = "Change in Imports From China per Worker, 2000-2008, by County",
			caption = make_note(paste(
				"Quintiles of the 3,079 analysis units, in $1,000 of imports per worker.",
				"Virginia independent cities are shaded with the county they are combined with.",
				"No data: Broomfield, Colorado, created in 2001 and not in the Autor et al. county",
				"file. Alaska and Hawaii are not shown."),
				c("autor", "census"))) +
		theme_apa() +
		theme(axis.line = element_blank(), axis.ticks = element_blank(),
			axis.text = element_blank(), legend.key.width = unit(0.8, "cm"))
}

education_data <- function(path) {
	panel <- readRDS(path) |>
		filter(!is.na(r_share), !is.na(base_college_share))
	unit_quartiles <- panel |>
		distinct(fips_unit, base_college_share) |>
		mutate(quartile = ntile(base_college_share, 4))
	ranges <- unit_quartiles |>
		group_by(quartile) |>
		summarise(label = sprintf("Q%d: %.1f%% to %.1f%%", first(quartile),
			min(base_college_share), max(base_college_share)), .groups = "drop")
	panel |>
		inner_join(select(unit_quartiles, fips_unit, quartile), by = "fips_unit") |>
		group_by(quartile, year) |>
		summarise(units = n(),
			mean_share = mean(r_share),
			se = sd(r_share) / sqrt(n()),
			.groups = "drop") |>
		mutate(ci_lo = mean_share - 1.96 * se,
			ci_hi = mean_share + 1.96 * se) |>
		left_join(ranges, by = "quartile") |>
		mutate(label = factor(label, levels = ranges$label))
}

plot_education <- function(edu) {
	ggplot(edu, aes(x = year, y = mean_share, group = label)) +
		geom_ribbon(aes(ymin = ci_lo, ymax = ci_hi), fill = "gray50", alpha = 0.15) +
		geom_line(aes(linetype = label), linewidth = 0.6) +
		geom_point(aes(shape = label), size = 2) +
		geom_text_repel(data = filter(edu, year == max(year)), aes(label = label),
			family = font_family, size = 3.3, hjust = 0, nudge_x = 1.2, direction = "y",
			segment.color = "gray50", segment.size = 0.3, min.segment.length = 0) +
		scale_linetype_manual(values = c("solid", "dashed", "dotdash", "dotted")) +
		scale_shape_manual(values = c(16, 17, 15, 18)) +
		scale_x_continuous(breaks = seq(1992, 2024, by = 4), expand = expansion(mult = c(0.03, 0.28))) +
		labs(title = fig_title("education_trends"),
			subtitle = "Republican Two-Party Vote Share by 2000 College Share Quartile, 1992-2024",
			x = "Election Year",
			y = "Mean Republican Two-Party Share (%)",
			caption = make_note(paste(
				"Unweighted mean across analysis units in each quartile of the share of adults",
				"25 and older with a bachelor's degree or higher in 2000 (about 769 units per quartile;",
				"the end labels give each quartile's range). Shaded bands are 95% confidence",
				"intervals of the mean. 1992 and 1996 use Algara and Amlani returns; 2000-2024",
				"use MIT returns."),
				c("mit", "algara", "nhgis"))) +
		theme_apa() +
		theme(legend.position = "none")
}

bridge_labels <- c(
	B0 = "B0. Part I panel (Algara and Amlani votes)",
	B1 = "B1. MIT votes in place of Algara and Amlani",
	B2 = "B2. Rebuilt panel, Part I's units",
	B3 = "B3. All 3,079 Part II units",
	B5 = "B5. Part II NHGIS year mapping"
)

bridge_data <- function(path) {
	bridge <- read_csv(path, show_col_types = FALSE)
	b3 <- bridge$estimate[bridge$step == "B3"]
	b4 <- bridge$estimate[bridge$step == "B4"]
	stopifnot("B4 is B3 with the sign flipped" = abs(b3 + b4) < 1e-8)
	bridge |>
		filter(step != "B4") |>
		mutate(estimate = if_else(step %in% c("B0", "B1", "B2", "B3"), -estimate, estimate),
			ci_lo = estimate - 1.96 * se_state,
			ci_hi = estimate + 1.96 * se_state,
			label = factor(bridge_labels[step], levels = rev(bridge_labels))) |>
		select(step, label, estimate, se_state, ci_lo, ci_hi, nobs, units, states)
}

plot_bridge <- function(bridge) {
	ggplot(bridge, aes(x = estimate, y = label)) +
		geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.4) +
		geom_errorbar(aes(xmin = ci_lo, xmax = ci_hi), width = 0.25, linewidth = 0.5,
			orientation = "y") +
		geom_point(size = 2.6) +
		geom_text(aes(label = sprintf("%.3f", estimate)), vjust = -1, family = font_family,
			size = 3.3) +
		scale_x_continuous(labels = minus_labels) +
		labs(title = fig_title("replication_bridge"),
			subtitle = "From Part I's Model 3 to the Part II Panel: Trade Exposure with Post-2012, 2000-2020",
			x = "Coefficient (Points per $1,000 of Imports per Worker)",
			y = NULL,
			caption = make_note(paste(
				"IV coefficient on China import exposure by post-2012 (instrument: the same change",
				"for other high-income countries by post-2012), with unit and year fixed effects",
				"and Part I's controls, 2000-2020. Outcome: Republican two-party share. B0-B3 were",
				"estimated on the Democratic share and are sign-flipped here; the step that only",
				"flips the sign (B4) is not shown. Bars are 95% intervals from state-clustered",
				"standard errors (49 clusters)."),
				c("mit", "algara", "autor", "nhgis", "saipe", "bea"))) +
		theme_apa() +
		theme(axis.text.y = element_text(hjust = 0))
}

event_study_data <- function(path) {
	read_csv(path, show_col_types = FALSE) |>
		select(model, year, estimate, ci_wcr_lo, ci_wcr_hi) |>
		mutate(model = factor(model, levels = c("primary", "no_slopes"),
				labels = c("Primary model", "Without education and Hispanic slopes")),
			x = year + if_else(model == "Primary model", -0.5, 0.5)) |>
		arrange(model, year)
}

plot_event_study <- function(es) {
	ggplot(es, aes(x = x, y = estimate, shape = model)) +
		annotate("rect", xmin = 1990, xmax = 1998, ymin = -Inf, ymax = Inf, fill = "gray92") +
		annotate("text", x = 1994, y = Inf, label = "Leads (placebo)", vjust = 1.5,
			family = font_family, size = 3.5) +
		geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.4) +
		geom_errorbar(aes(ymin = ci_wcr_lo, ymax = ci_wcr_hi), width = 0.6, linewidth = 0.5,
			na.rm = TRUE) +
		geom_point(size = 2.6, fill = "white", stroke = 0.8) +
		scale_shape_manual(values = c(16, 21)) +
		scale_x_continuous(breaks = seq(1992, 2024, by = 4)) +
		scale_y_continuous(labels = minus_labels) +
		labs(title = fig_title("event_study"),
			subtitle = "Trade Exposure and the Republican Two-Party Vote Share by Election, 1992-2024",
			x = "Election Year",
			y = "Coefficient (Points per *SD* of Exposure)",
			caption = make_note(paste(
				"IV event study: unit and Census division by year fixed effects, 2000 baseline",
				"controls by year, weighted by 2000 votes; 3,079 units. Bars are 95% wild cluster",
				"restricted bootstrap intervals (49 state clusters, Webb weights, *B* = 9,999). 2000 is",
				"the base year. The second model drops the college, graduate and Hispanic share by",
				"year terms."),
				c("mit", "algara", "autor", "nhgis", "saipe", "bea"))) +
		theme_apa()
}

swing_bins_data <- function(path) {
	read_csv(path, show_col_types = FALSE) |>
		mutate(swing = factor(swing, levels = c("2020 - 2016", "2024 - 2020"),
				labels = c("2016 to 2020", "2020 to 2024")))
}

plot_swing_bins <- function(bins) {
	ggplot(bins, aes(x = decile, y = resid_swing, linetype = swing, shape = swing)) +
		geom_hline(yintercept = 0, linetype = "dotted", linewidth = 0.4) +
		geom_line(linewidth = 0.6) +
		geom_point(size = 2.6, fill = "white", stroke = 0.8) +
		scale_linetype_manual(values = c("solid", "dashed")) +
		scale_shape_manual(values = c(16, 21)) +
		scale_x_continuous(breaks = 1:10) +
		scale_y_continuous(labels = minus_labels) +
		labs(title = fig_title("swing_bins"),
			subtitle = "Swing Toward the Republican Candidate by Decile of Trade Exposure",
			x = "China Import Exposure Decile (1 = Least Exposed)",
			y = "Residual Swing (Points)",
			caption = make_note(paste(
				"Vote-weighted mean change in the Republican two-party share minus the national",
				"change. Descriptive: no controls and no instrument. 3,079 units, about 308 per decile."),
				c("mit", "autor"))) +
		theme_apa()
}


robustness_data <- function(path_08d, path_08e) {
	rows_08d <- read_csv(path_08d, show_col_types = FALSE) |>
		filter(estimand == "Delta: 2024 - 2020", !is.na(ci_wcr_lo)) |>
		select(row, spec, estimate, ci_wcr_lo, ci_wcr_hi, bucket)
	rows_08e <- read_csv(path_08e, show_col_types = FALSE) |>
		filter(role == "row", estimand == "Delta: 2024 - 2020", years == "2000-2024") |>
		select(row, spec, estimate, ci_wcr_lo, ci_wcr_hi, bucket)
	bind_rows(rows_08d, rows_08e) |>
		mutate(order = as.numeric(sub("[a-z]$", "", row)) +
				match(sub("^[0-9]+", "", row), c("", "a", "b", "c")) / 10,
			label = gsub(" x ", " × ", paste0(row, ". ", spec)),
			bucket_shape = if_else(bucket == "Inconclusive", "Inconclusive", "Held"),
			is_primary = row == "0") |>
		arrange(order) |>
		mutate(label = factor(label, levels = rev(label)))
}

plot_robustness <- function(rob) {
	ggplot(rob, aes(x = estimate, y = label)) +
		geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.4) +
		geom_vline(xintercept = -threshold, linetype = "dotted", linewidth = 0.5) +
		annotate("richtext", x = -threshold, y = -Inf, label = paste0("-*L*/2 = -", threshold),
			hjust = 1, vjust = 0, family = font_family, size = 3.2, fill = NA, label.color = NA) +
		geom_errorbar(aes(xmin = ci_wcr_lo, xmax = ci_wcr_hi), width = 0.3, linewidth = 0.5,
			orientation = "y") +
		geom_point(aes(shape = bucket_shape), size = 2.6, fill = "white", stroke = 0.8) +
		scale_shape_manual(values = c(Held = 16, Inconclusive = 21)) +
		scale_y_discrete(expand = expansion(add = c(1.2, 0.6))) +
		scale_x_continuous(labels = minus_labels) +
		labs(title = fig_title("robustness_delta"),
			subtitle = "Change in the Trade Gradient From 2020 to 2024 Under Each Robustness Row",
			x = "Δ = β<sub>2024</sub> - β<sub>2020</sub> (Points per *SD* of Exposure)",
			y = NULL,
			caption = make_note(paste(
				"Points are Δ; bars are 95% wild cluster restricted bootstrap intervals. Filled",
				"circles: Held (the lower bound is above -*L*/2, half the 2020 gradient). Open circles:",
				"Inconclusive. No row is Weakened (interval below 0 and Δ at or below -*L*/2).",
				"Rows follow the Pre-Spec robustness list. Row 4b (two-way clusters) has analytic",
				"inference only and is not shown. Row 7b has 247 units."),
				c("mit", "algara", "autor", "nhgis", "saipe", "bea", "bbc"))) +
		theme_apa() +
		theme(axis.text.y = element_text(hjust = 0))
}



design_b_periods <- c(
	"Check: Autor et al. votes, 2000-2016" = "2000-2016, Autor et al. votes",
	"Bridge: MIT votes, 2000-2016"         = "2000-2016, MIT votes",
	"Extension: MIT votes, 2000-2024"      = "2000-2024, MIT votes",
	"Change: MIT votes, 2016-2024"         = "2016-2024 (change), MIT votes",
	"Tariff column"                        = NA
)

design_b_data <- function(path) {
	read_csv(path, show_col_types = FALSE) |>
		filter(label %in% names(design_b_periods)) |>
		mutate(period = if_else(label == "Tariff column",
				paste0(y0, "-", y1, ", MIT votes"), design_b_periods[label]),
			period = factor(period, levels = na.omit(design_b_periods)),
			series = factor(column, levels = c("col2", "col6", "col6_tariff"),
				labels = c("Column 2 (no controls)", "Column 6 (all controls)",
					"Column 6 (added tariff shocks)")),
			y = as.numeric(period) + c(-0.22, 0, 0.22)[as.numeric(series)]) |>
		select(period, series, y, estimate, se_cz, ci_lo, ci_hi, nobs)
}

plot_design_b <- function(db) {
	ggplot(db, aes(x = estimate, y = y, shape = series)) +
		geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.4) +
		geom_errorbar(aes(xmin = ci_lo, xmax = ci_hi), width = 0.12, linewidth = 0.5,
			orientation = "y") +
		geom_point(size = 2.6, fill = "white", stroke = 0.8) +
		scale_shape_manual(values = c(16, 21, 17)) +
		guides(shape = guide_legend(nrow = 2, byrow = TRUE)) +
		scale_y_reverse(breaks = seq_along(levels(db$period)), labels = levels(db$period)) +
		scale_x_continuous(labels = minus_labels) +
		labs(title = fig_title("design_b"),
			subtitle = "Autor et al. (2020) Long Differences Extended to 2024",
			x = "Coefficient (Points per $1,000 of Imports per Worker)",
			y = NULL,
			caption = make_note(paste(
				"2SLS of the change in Republican two-party share on the 2000-2008 change in",
				"imports from China per worker, instrumented with the same change for other",
				"high-income countries; weighted by 2000 votes; 3,107 counties. Bars are 95%",
				"intervals from commuting-zone-clustered standard errors. Column 6 adds industry,",
				"1992 and 1996 vote, Census division, and demographic controls. The tariff column",
				"adds the US and retaliatory tariff shocks on 3,106 counties (DC has no measure).",
				"2016-2024 is the 2000-2024 coefficient minus the 2000-2016 coefficient."),
				c("autor", "mit", "bbc"))) +
		theme_apa() +
		theme(axis.text.y = element_text(hjust = 0))
}

exposure_map <- exposure_map_data(paths$exposure, paths$crosswalk)
stopifnot("Every county has a fill" = !any(is.na(exposure_map$quintile)))
message("Counties shaded No data: ", sum(exposure_map$quintile == "No data"))
save_figure(plot_exposure_map(exposure_map, state_outlines()),
	st_drop_geometry(exposure_map), "exposure_map", width = 7.5, height = 6.5)

edu <- education_data(paths$panel_leads)
stopifnot("Four quartiles, 1992-2024" = nrow(edu) == 4 * 9)
save_figure(plot_education(edu), edu, "education_trends", width = 7.5, height = 6.5)

bridge <- bridge_data(paths$bridge)
stopifnot("Five bridge steps" = nrow(bridge) == 5)
save_figure(plot_bridge(bridge), bridge, "replication_bridge", width = 7.5, height = 6)

es <- event_study_data(paths$event_study)
stopifnot("Two models, 1992-2024" = nrow(es) == 2 * 9)
save_figure(plot_event_study(es), select(es, -x), "event_study", width = 7.5, height = 6.5)

bins <- swing_bins_data(paths$swing_bins)
save_figure(plot_swing_bins(bins), bins, "swing_bins", width = 7.5, height = 6)

rob <- robustness_data(paths$robustness, paths$robust_panel)
stopifnot("Primary model present once" = sum(rob$is_primary) == 1,
	"Every bucket is Held or Inconclusive" = all(rob$bucket %in% c("Held", "Inconclusive")))
save_figure(plot_robustness(rob), select(rob, -order, -is_primary, -bucket_shape),
	"robustness_delta", width = 7.5, height = 7.5)

db <- design_b_data(paths$design_b)
stopifnot("Ten Design B estimates" = nrow(db) == 10)
save_figure(plot_design_b(db), select(db, -y), "design_b", width = 7.5, height = 6)

message("Saved figures to ", fig_dir)
