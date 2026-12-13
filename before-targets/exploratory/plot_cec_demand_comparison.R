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
##   targets store: cdtfa_annual (CDTFA taxable gasoline and diesel, 2017-2025,
##     gallons; R/data-processing/cdtfa_fuel_sales.R), converted to GGE here with
##     revision-data/processed/cec_gge_conversion_factors.csv (used only in the
##     *_cdtfa_hist_* line plots). Build cdtfa_annual before running this script.
##   revision-data/processed/cec_consumption_history_tidy.csv
##     made by before-targets/data-prep/prep_cec_consumption_history.R (CEC
##     consumption summary, 2003-2019, GGE; used only in the *_cec_hist_* line plots)
##   outputs/rev-submission/cuf=0.6_beta-scenario=main/results/figures/figure-2/
##     fuel_demand_summary_2020_2045.csv
##     the paper's Figure 2 demand table (pipeline output, million bge). Demand does
##     not depend on the CUF; the table is identical in the cuf=0.5/0.6/0.7 folders.
##     Its "Jet Fuel" is intrastate + interstate jet (CEC 2017 mid case) + military
##     jet (R/data-processing/cec_forecast.R, R/figures/fig_combined_production.R).
##
## Outputs (revision-data/figures/ and revision-data/processed/):
##   cec_vs_paper_demand_stacked_{incl,excl}_offroad.png   stacked area by fuel
##   cec_vs_paper_refined_fuels_{incl,excl}_offroad.png    lines: gasoline, diesel, jet
##   cec_vs_paper_refined_fuels_cdtfa_hist_{incl,excl}_offroad.png
##     same lines, with CDTFA history (gasoline and diesel, 2017-2025)
##   cec_vs_paper_refined_fuels_cec_hist_{incl,excl}_offroad.png
##     same lines, with CEC consumption summary history (2003-2019; jet 2004-2016)
##   cec_vs_paper_demand_plot_data.csv                     data behind the plots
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
##    gasoline should not contain ethanol. The same factor is applied to CDTFA
##    taxable gasoline (which includes aviation gasoline). Paper gasoline is not adjusted.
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
  "CEC has no separate renewable diesel, renewable gasoline, or SAF categories. Paper values are Figure 2 A/B (ITS BAU and LC1 + CEC 2017 jet).",
  sep = "\n"
)
## dyed diesel: CDTFA, Diesel Fuel and Motor Vehicle Fuel Tax industry topics
## (https://cdtfa.ca.gov/taxes-and-fees/fuel-tax-and-fee-guides/diesel-fuel-and-motor-vehicle-fuel-tax/industry-topics.htm):
## dyed diesel is "considered destined for nontaxable, off-highway uses", and its sales
## are exempt from the diesel excise tax; registered qualified highway vehicle
## operators, exempt bus operators, and government entities may use it on highways.
## CDTFA diesel user refund FAQ (https://cdtfa.ca.gov/taxes-and-fees/refund-faq-users.htm):
## tax is refunded to "the person that paid for the fuel and used the fuel off-highway",
## so some off-road use is tax-paid (clear) diesel. CEC Off-Road (forecast README)
## also includes gasoline and electricity.
note_dyed <- paste(
  "Dyed diesel is untaxed diesel 'destined for nontaxable, off-highway uses' (CDTFA), but it is not an exact match to CEC Off-Road: some dyed diesel is",
  "used on highways (exempt buses, government entities), some off-road use is tax-paid diesel (refundable), and CEC Off-Road also includes gasoline and electricity.",
  sep = "\n"
)
notes_cdtfa <- paste(
  "History: CDTFA net taxable gasoline (incl. aviation gasoline; also x 0.9) and taxable diesel (net of refunds), calendar years 2017-2025.",
  "CDTFA taxable diesel excludes dyed diesel, whose sales are exempt from the diesel excise tax (CDTFA). No CDTFA jet fuel history (taxable jet",
  "fuel is not total jet demand), so the total panel has no history line.",
  note_dyed,
  sep = "\n"
)
notes_cec_hist <- paste(
  "History: CEC 'California Transportation Fuel Consumption - Summary' (2020-06-01). Gasoline = finished + aviation gasoline (also x 0.9), 2003-2019.",
  "Diesel incl. off-road = finished diesel (2003-2019); excl. off-road = finished diesel less dyed diesel (2004-2019). Both include biodiesel and",
  "renewable diesel. Jet = commercial + military, 2004-2016. Total panel: history only for years with all three fuels (2004-2016).",
  note_dyed,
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

## CDTFA history (gasoline and diesel only) ----------------------------------------------
## from the targets store (cdtfa_annual, gallons; R/data-processing/cdtfa_fuel_sales.R),
## converted to GGE with the CEC factors written by prep_cec_demand_2025.R
gge_factors <- fread(file.path(rev_path, "processed", "cec_gge_conversion_factors.csv"))
cdtfa <- targets::tar_read(cdtfa_annual)
cdtfa[, fuel_type := stringr::str_to_title(fuel)]
cdtfa <- merge(cdtfa, gge_factors[, .(fuel_type, gge_per_unit)], by = "fuel_type")
cdtfa[, consumption_gge := gallons * gge_per_unit]
cdtfa[fuel_type == "Gasoline", consumption_gge := consumption_gge * carbob_factor]
cdtfa <- cdtfa[, .(
  scenario = "CDTFA", year, fuel = fuel_type, consumption_bge = consumption_gge / 42,
  source = "History", panel = "History: CDTFA"
)]

## CEC consumption summary history (gasoline, diesel, jet) ---------------------------------
cec_hist <- fread(file.path(rev_path, "processed", "cec_consumption_history_tidy.csv"))
cec_hist <- cec_hist[fuel_type %chin% c("Gasoline", "Diesel", "Jet Fuel")]
cec_hist[fuel_type == "Gasoline", consumption_gge := consumption_gge * carbob_factor]
cec_hist <- cec_hist[, .(
  year, fuel = fuel_type, offroad, consumption_bge = consumption_gge / 42,
  source = "History", panel = "History: CEC summary"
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
## line colors: Okabe-Ito colorblind-safe palette for CEC; greys for the paper;
## black for history
pal_scen <- c(
  "Paper: BAU" = "#555555", "Paper: Low Carbon" = "#aaaaaa",
  "CEC: Base" = "#0072B2", "CEC: AATE2" = "#009E73",
  "CEC: AATE3" = "#E69F00", "CEC: AATE4" = "#CC79A7",
  "History: CDTFA" = "#000000",
  "History: CEC summary" = "#000000"
)
line_alpha <- 0.7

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
line_fuels <- c("Gasoline", "Diesel", "Jet Fuel")
total_label <- "Gasoline + Diesel + Jet Fuel"

plot_lines <- function(o, history = c("none", "cdtfa", "cec")) {
  history <- match.arg(history)
  d <- plot_data[offroad == o & fuel %in% line_fuels]
  d <- rbindlist(list(
    d[, .(panel = as.character(panel), source, year, fuel = as.character(fuel), consumption_bge)],
    d[, .(fuel = total_label, consumption_bge = sum(consumption_bge)), by = .(panel = as.character(panel), source, year)]
  ), use.names = TRUE)
  if (history == "cdtfa") {
    ## no jet history, so no total: history appears in the gasoline and diesel panels only
    d <- rbindlist(list(d, cdtfa[, .(panel, source, year, fuel, consumption_bge)]), use.names = TRUE)
  }
  if (history == "cec") {
    ## diesel history matches the off-road version; total only where all three fuels exist
    h <- cec_hist[offroad %chin% c("both", fifelse(o == "incl. CEC off-road", "incl", "excl"))]
    h_tot <- h[, .(consumption_bge = sum(consumption_bge), n = .N), by = .(panel, source, year)][n == length(line_fuels)]
    d <- rbindlist(list(
      d,
      h[, .(panel, source, year, fuel, consumption_bge)],
      h_tot[, .(panel, source, year, fuel = total_label, consumption_bge)]
    ), use.names = TRUE)
  }
  d[, fuel := factor(fuel, levels = c(line_fuels, total_label))]
  d[, panel := factor(panel, levels = names(pal_scen))]
  x_start <- switch(history, none = 2020, cdtfa = 2017, cec = 2003)
  hist_label <- switch(history, none = "", cdtfa = " with CDTFA history", cec = " with CEC summary history")
  hist_notes <- switch(history, none = NULL, cdtfa = notes_cdtfa, cec = notes_cec_hist)
  ggplot(d, aes(x = year, y = consumption_bge / 1e6, color = panel, linetype = source)) +
    geom_line(linewidth = 0.8, alpha = line_alpha) +
    geom_vline(xintercept = 2025, linetype = "dashed", linewidth = 0.3, color = "grey40") +
    facet_wrap(~fuel, nrow = 1, scales = "free_y") +
    scale_x_continuous(
      breaks = if (history == "cec") seq(2005, 2045, 10) else seq(2020, 2045, 5),
      limits = c(x_start, 2045), expand = c(0, 0)
    ) +
    scale_y_continuous(limits = c(0, NA), labels = scales::comma) +
    scale_color_manual(values = pal_scen, drop = TRUE) +
    scale_linetype_manual(values = c("Paper" = "dashed", "CEC 2025 IEPR" = "solid", "History" = "dotdash")) +
    labs(
      title = paste0(
        "Petroleum fuels supplied by refineries: paper vs CEC 2025 IEPR", hist_label, " (", o, ")"
      ),
      subtitle = paste(
        "Paper values exclude renewable gasoline, renewable diesel, and SAF. Note the free y-axes. Lines are semi-transparent; darker where they overlap.",
        "Jet fuel: the four CEC lines overlap, as do the two paper lines (jet demand is nearly the same across scenarios).",
        sep = "\n"
      ),
      x = NULL, y = "Fuel demand (million bge per year)", color = NULL, linetype = NULL,
      caption = paste(c(notes_common, hist_notes), collapse = "\n")
    ) +
    theme_line +
    ## wide legend keys so the dashed / dot-dash patterns are visible
    theme(
      legend.position = "bottom",
      plot.caption = element_text(hjust = 0),
      legend.key.width = unit(1.6, "cm")
    ) +
    guides(
      color = guide_legend(nrow = 2, override.aes = list(alpha = 1)),
      linetype = guide_legend(override.aes = list(alpha = 1, color = "black"))
    )
}

## save ---------------------------------------------------------------------------------------
for (o in unique(plot_data$offroad)) {
  suffix <- fifelse(o == "incl. CEC off-road", "incl_offroad", "excl_offroad")
  ggsave(file.path(fig_path, paste0("cec_vs_paper_demand_stacked_", suffix, ".png")),
    plot_stacked(o), width = 9, height = 10, dpi = 300, bg = "white"
  )
  ggsave(file.path(fig_path, paste0("cec_vs_paper_refined_fuels_", suffix, ".png")),
    plot_lines(o), width = 12, height = 5.5, dpi = 300, bg = "white"
  )
  ggsave(file.path(fig_path, paste0("cec_vs_paper_refined_fuels_cdtfa_hist_", suffix, ".png")),
    plot_lines(o, history = "cdtfa"), width = 12, height = 6, dpi = 300, bg = "white"
  )
  ggsave(file.path(fig_path, paste0("cec_vs_paper_refined_fuels_cec_hist_", suffix, ".png")),
    plot_lines(o, history = "cec"), width = 13, height = 6, dpi = 300, bg = "white"
  )
}
message("Saved figures to ", fig_path)
