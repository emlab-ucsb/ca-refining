## Compare CEC 2025 IEPR fuel demand forecast with the demand used in the paper
## (ERL revision; not in targets)
## ------------------------------------------------------------------------------
## Reviewer 2 asked for a more realistic fuel demand trajectory than Brown et al.
## (2021). These plots compare the CEC 2025 IEPR forecast (four scenarios) with the
## two demand scenarios in the paper (Figure 2 A/B), before deciding which CEC
## scenarios to use.
##
## Inputs:
##   revision-data/processed/cec_2025_iepr_fuel_demand_tidy.csv
##     made by before-targets/data-prep/prep_cec_demand_2025.R (GGE, 2025-2045)
##   outputs/rev-submission/cuf=0.6_beta-scenario=main/results/figures/figure-2/
##     fuel_demand_summary_2020_2045.csv
##     the paper's Figure 2 demand table (pipeline output, million bge). Demand does
##     not depend on the CUF; the table is identical in the cuf=0.5/0.6/0.7 folders.
##     Its "Jet Fuel" is intrastate + interstate jet (CEC 2017 mid case) + military
##     jet (R/data-processing/cec_forecast.R, R/figures/fig_combined_production.R).
##
##   revision-data/processed/cec_consumption_history_tidy.csv
##     made by before-targets/data-prep/prep_cec_consumption_history.R (CEC
##     consumption summary, 2015-2019; used only in the *_hist_* figures)
##
## Outputs (revision-data/figures/ and revision-data/processed/):
##   cec_vs_paper_demand_stacked_{incl,excl}_offroad.png  stacked area by fuel
##   cec_vs_paper_demand_stacked_hist_{carry,blank}_{incl,excl}_offroad.png
##     same, with CEC history (2015-2019) before the CEC forecast. Years without
##     history are filled with each fuel's last observed value ("carry", shaded) or
##     left empty ("blank").
##   cec_vs_paper_refined_fuels_{incl,excl}_offroad.png   lines: gasoline, diesel, jet
##   cec_vs_paper_demand_plot_data.csv                    data behind the plots
##   cec_history_plot_data.csv                            history data behind the *_hist_* plots
##
## Run from the repo root:  Rscript before-targets/exploratory/plot_cec_demand_comparison.R

library(data.table)
library(ggplot2)
library(hrbrthemes)
library(stringr)

source("extras/plot_settings.R") # theme_line, pal_fuel
source("data_config.R") # data_path
rev_path <- file.path(dirname(data_path), "revision-data")
fig_path <- file.path(rev_path, "figures")
dir.create(fig_path, showWarnings = FALSE)

## assumptions (from Tracey's Nov 10 2026 project notes, meeting with Ranjit) --------
## 1. CEC "Gasoline" is gallons of retail gasoline (10% ethanol), so the volume that
##    refineries supply (CARBOB) is about 90% of it. For now 0.9 is applied to every
##    CEC gasoline vehicle type, including Aviation (aviation gasoline) and Off-Road.
##    Ranjit is asking CEC which categories it should apply to, since aviation
##    gasoline should not contain ethanol. Paper gasoline is not adjusted.
carbob_factor <- 0.9
## 2. E85 is ignored for now (its gasoline share is negligible).
drop_fuels <- "E85"
## 3. Units: GGE are converted to barrels of gasoline equivalent (bge = GGE / 42),
##    as in Figure 2 (R/figures/fig_combined_production.R).
## Open questions sent to CEC (same notes): whether CEC jet fuel includes interstate
## and military aviation, and how renewable diesel, renewable gasoline and SAF are
## treated (the forecast has no separate categories for them).
## Off-road: Tracey asked for versions with and without CEC Off-Road vehicles.

notes_common <- paste(
  "CEC gasoline x 0.9 (retail gasoline to CARBOB), applied to all CEC gasoline incl. aviation gasoline (and off-road gasoline when",
  "off-road is included), per Nov 10 2026 notes; CEC E85 excluded.",
  "CEC jet fuel: not yet known whether it includes interstate and military aviation. Paper jet fuel = intrastate + interstate + military.",
  "CEC has no separate renewable diesel, renewable gasoline or SAF categories. Paper values are Figure 2 A/B (ITS BAU and LC1 + CEC 2017 jet).",
  sep = "\n"
)

## CEC forecast ---------------------------------------------------------------------
cec <- fread(file.path(rev_path, "processed", "cec_2025_iepr_fuel_demand_tidy.csv"))
cec <- cec[!fuel_type %chin% drop_fuels]
cec[fuel_type == "Gasoline", consumption_gge := consumption_gge * carbob_factor]
cec[fuel_type == "Electric", fuel_type := "Electricity"]

cec_version <- function(dt, offroad) {
  x <- if (offroad) copy(dt) else dt[vehicle_type != "Off-Road"]
  x <- x[, .(consumption_bge = sum(consumption_gge) / 42), by = .(scenario, year, fuel = fuel_type)]
  x[, `:=`(source = "CEC 2025 IEPR", panel = paste0("CEC: ", scenario))]
  x[]
}

## paper (Figure 2 demand table) -------------------------------------------------------
paper <- fread("outputs/rev-submission/cuf=0.6_beta-scenario=main/results/figures/figure-2/fuel_demand_summary_2020_2045.csv")
paper <- paper[, .(
  scenario = fifelse(scenario == "BAU Demand", "BAU", "Low Carbon"),
  year,
  fuel,
  consumption_bge = consumption_million_bge * 1e6,
  source = "Paper",
  panel = fifelse(scenario == "BAU Demand", "Paper: BAU", "Paper: Low Carbon")
)]

## combine ------------------------------------------------------------------------------
panel_levels <- c(
  "Paper: BAU", "Paper: Low Carbon",
  "CEC: Base", "CEC: AATE3",
  "CEC: AATE2", "CEC: AATE4"
)
fuel_levels <- rev(c(
  "Gasoline", "Renewable Gasoline", "Diesel", "Renewable Diesel",
  "Jet Fuel", "Sustainable Aviation Fuel", "Ethanol", "Biodiesel",
  "Renewable Natural Gas", "Natural Gas", "Propane", "Hydrogen", "Electricity"
))
## pal_fuel has no CEC natural gas or propane colors; add them here only
pal_demand <- c(pal_fuel, "Natural Gas" = "#f2c57c", "Propane" = "#bdbdbd")
pal_scen <- c(
  "Paper: BAU" = "#4d4d4d", "Paper: Low Carbon" = "#a6a6a6",
  "CEC: Base" = "#1f78b4", "CEC: AATE2" = "#33a02c",
  "CEC: AATE3" = "#ff7f00", "CEC: AATE4" = "#e31a1c"
)

plot_data <- rbindlist(lapply(c(TRUE, FALSE), function(o) {
  x <- rbindlist(list(paper, cec_version(cec, o)), use.names = TRUE)
  x[, offroad := fifelse(o, "incl. CEC off-road", "excl. CEC off-road")]
  x
}), use.names = TRUE)
stopifnot(all(unique(plot_data$fuel) %chin% fuel_levels))
plot_data[, panel := factor(panel, levels = panel_levels)]
plot_data[, fuel := factor(fuel, levels = fuel_levels)]

fwrite(
  plot_data[, .(offroad, source, scenario, panel, year, fuel, consumption_million_bge = consumption_bge / 1e6)],
  file.path(rev_path, "processed", "cec_vs_paper_demand_plot_data.csv")
)

## figure 1: stacked area by fuel (Figure 2 A/B style) ----------------------------------
plot_stacked <- function(o) {
  d <- plot_data[offroad == o]
  ggplot(d, aes(x = year, y = consumption_bge / 1e6, fill = fuel, group = fuel)) +
    geom_area() +
    geom_vline(
      data = data.table(panel = factor(grep("^CEC", panel_levels, value = TRUE), levels = panel_levels)),
      aes(xintercept = 2025), linetype = "dashed", linewidth = 0.4
    ) +
    facet_wrap(~panel, ncol = 2) +
    scale_x_continuous(breaks = seq(2020, 2045, 5), limits = c(2020, 2045), expand = c(0, 0)) +
    scale_y_continuous(expand = c(0, 0), labels = scales::comma) +
    scale_fill_manual(values = pal_demand, breaks = rev(fuel_levels), drop = TRUE) +
    labs(
      title = paste0("Transportation fuel demand: paper vs CEC 2025 IEPR (", o, ")"),
      subtitle = "CEC pairings per Nov 10 2026 notes: Base + AATE3 (row 2), AATE2 + AATE4 (row 3). Dashed line: CEC forecast start (2025).",
      x = NULL, y = "Fuel demand (million bge per year)", fill = NULL,
      caption = notes_common
    ) +
    theme_line +
    theme(legend.position = "bottom", plot.caption = element_text(hjust = 0)) +
    guides(fill = guide_legend(nrow = 3))
}

## figure 2: lines for fuels refineries supply --------------------------------------------
plot_lines <- function(o) {
  d <- plot_data[offroad == o & fuel %in% c("Gasoline", "Diesel", "Jet Fuel")]
  d <- rbindlist(list(
    d[, .(panel, source, year, fuel = as.character(fuel), consumption_bge)],
    d[, .(fuel = "Gasoline + Diesel + Jet Fuel", consumption_bge = sum(consumption_bge)), by = .(panel, source, year)]
  ), use.names = TRUE)
  d[, fuel := factor(fuel, levels = c("Gasoline", "Diesel", "Jet Fuel", "Gasoline + Diesel + Jet Fuel"))]
  ggplot(d, aes(x = year, y = consumption_bge / 1e6, color = panel, linetype = source)) +
    geom_line(linewidth = 0.7) +
    geom_vline(xintercept = 2025, linetype = "dashed", linewidth = 0.3, color = "grey40") +
    facet_wrap(~fuel, nrow = 1, scales = "free_y") +
    scale_x_continuous(breaks = seq(2020, 2045, 5), limits = c(2020, 2045), expand = c(0, 0)) +
    scale_y_continuous(limits = c(0, NA), labels = scales::comma) +
    scale_color_manual(values = pal_scen) +
    scale_linetype_manual(values = c("Paper" = "dashed", "CEC 2025 IEPR" = "solid")) +
    labs(
      title = paste0("Petroleum fuels supplied by refineries: paper vs CEC 2025 IEPR (", o, ")"),
      subtitle = "Paper values exclude renewable gasoline, renewable diesel and SAF. Note the free y-axes. Jet fuel: the four CEC lines overlap, as do the two paper lines (jet demand is nearly the same across scenarios).",
      x = NULL, y = "Fuel demand (million bge per year)", color = NULL, linetype = NULL,
      caption = notes_common
    ) +
    theme_line +
    theme(legend.position = "bottom", plot.caption = element_text(hjust = 0))
}

## CEC history (2015-2019), for the *_hist_* stacked figures -------------------------------
## Same treatment as the forecast: gasoline x carbob_factor, GGE / 42. Coverage differs
## by fuel (gasoline and diesel 2015-2019, jet 2015-2016, other fuels 2015-2017), so
## the gap to the 2025 forecast start is filled with each fuel's last observed value
## ("carry") or left empty ("blank").
hist_end <- 2024
hist <- fread(file.path(rev_path, "processed", "cec_consumption_history_tidy.csv"))
hist[fuel_type == "Gasoline", consumption_gge := consumption_gge * carbob_factor]
hist[fuel_type == "Electric", fuel_type := "Electricity"]

hist_version <- function(offroad_version) {
  ## offroad_version: "incl" or "excl" (only diesel differs; other fuels are "both")
  h <- hist[offroad %chin% c("both", offroad_version), .(year, fuel = fuel_type, consumption_bge = consumption_gge / 42)]
  h[, filled := FALSE]
  last_obs <- h[, .SD[which.max(year)], by = fuel]
  fill <- last_obs[, .(year = (year + 1):hist_end, consumption_bge, filled = TRUE), by = fuel]
  rbindlist(list(h, fill[year <= hist_end]), use.names = TRUE)
}

hist_plot_data <- rbindlist(lapply(c("incl", "excl"), function(v) {
  h <- hist_version(v)
  h <- h[, .(panel = grep("^CEC", panel_levels, value = TRUE)), by = .(year, fuel, consumption_bge, filled)]
  h[, offroad := fifelse(v == "incl", "incl. CEC off-road", "excl. CEC off-road")]
  h
}), use.names = TRUE)
fwrite(
  hist_plot_data[, .(offroad, panel, year, fuel, filled, consumption_million_bge = consumption_bge / 1e6)],
  file.path(rev_path, "processed", "cec_history_plot_data.csv")
)

notes_hist <- paste(
  "CEC history: CEC 'California Transportation Fuel Consumption - Summary' (2020-06-01): gasoline (finished + aviation, also x 0.9) and diesel 2015-2019;",
  "jet (commercial + military) 2015-2016; propane, natural gas, electricity (excl. rail transit) and hydrogen 2015-2017.",
  "History diesel includes biodiesel and renewable diesel; excl. off-road history removes dyed diesel only. Paper panels unchanged (start 2020).",
  sep = "\n"
)

plot_stacked_hist <- function(o, fill_mode) {
  ## fill_mode: "carry" (last observed value, shaded) or "blank" (no gap filling)
  d <- plot_data[offroad == o, .(panel, year, fuel = as.character(fuel), consumption_bge, period = "forecast")]
  h <- hist_plot_data[offroad == o & (fill_mode == "carry" | !filled), .(panel, year, fuel, consumption_bge, period = "history")]
  if (fill_mode == "carry") {
    ## one continuous series per fuel so the areas join at 2024-2025
    h[, period := "forecast"]
  }
  d <- rbindlist(list(d, h), use.names = TRUE)
  d[, panel := factor(panel, levels = panel_levels)]
  d[, fuel := factor(fuel, levels = fuel_levels)]
  cec_panels <- factor(grep("^CEC", panel_levels, value = TRUE), levels = panel_levels)
  fill_note <- if (fill_mode == "carry") {
    "Missing years (to 2024) repeat each fuel's last observed value: jet from 2016, propane/natural gas/electricity/hydrogen from 2017,\ngasoline and diesel from 2019. Shaded: 2020-2024, when no fuel has CEC history."
  } else {
    "Years without CEC history are left blank."
  }
  p <- ggplot(d, aes(x = year, y = consumption_bge / 1e6, fill = fuel, group = interaction(fuel, period))) +
    geom_area()
  if (fill_mode == "carry") {
    p <- p + geom_rect(
      data = data.table(panel = cec_panels, xmin = 2019, xmax = 2025), inherit.aes = FALSE,
      aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf), fill = "white", alpha = 0.45
    )
  }
  p +
    geom_vline(data = data.table(panel = cec_panels), aes(xintercept = 2025), linetype = "dashed", linewidth = 0.4) +
    facet_wrap(~panel, ncol = 2) +
    scale_x_continuous(breaks = seq(2015, 2045, 5), limits = c(2015, 2045), expand = c(0, 0)) +
    scale_y_continuous(expand = c(0, 0), labels = scales::comma) +
    scale_fill_manual(values = pal_demand, breaks = rev(fuel_levels), drop = TRUE) +
    labs(
      title = paste0("Transportation fuel demand with CEC history: paper vs CEC 2025 IEPR (", o, ")"),
      subtitle = paste("CEC pairings per Nov 10 2026 notes: Base + AATE3 (row 2), AATE2 + AATE4 (row 3). Dashed line: CEC forecast start (2025).", fill_note, sep = "\n"),
      x = NULL, y = "Fuel demand (million bge per year)", fill = NULL,
      caption = paste(notes_common, notes_hist, sep = "\n")
    ) +
    theme_line +
    theme(legend.position = "bottom", plot.caption = element_text(hjust = 0)) +
    guides(fill = guide_legend(nrow = 3))
}

## save ---------------------------------------------------------------------------------------
for (o in unique(plot_data$offroad)) {
  suffix <- fifelse(o == "incl. CEC off-road", "incl_offroad", "excl_offroad")
  ggsave(file.path(fig_path, paste0("cec_vs_paper_demand_stacked_", suffix, ".png")),
    plot_stacked(o), width = 9, height = 10, dpi = 300, bg = "white"
  )
  for (m in c("carry", "blank")) {
    ggsave(file.path(fig_path, paste0("cec_vs_paper_demand_stacked_hist_", m, "_", suffix, ".png")),
      plot_stacked_hist(o, m), width = 9, height = 10.5, dpi = 300, bg = "white"
    )
  }
  ggsave(file.path(fig_path, paste0("cec_vs_paper_refined_fuels_", suffix, ".png")),
    plot_lines(o), width = 12, height = 5, dpi = 300, bg = "white"
  )
}
message("Saved figures to ", fig_path)
