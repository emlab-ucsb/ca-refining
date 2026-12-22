# Demand scenarios in the health, labor, and SI figures
# ------------------------------------------------------------------------------
# The figure code in R/figures/health_labor_revised_figs.R (Figures 3-5 and
# their SI/extra versions), R/figures/fig1.R, and
# R/figures/refinery_count_and_capacity.R was written for the ITS runs, with two
# demand scenarios hard-coded as "BAU" (also the Reference demand) and "LC1".
#
# Rather than rewrite those functions, their inputs are translated first
# (recode_dem_scens_for_figs()). In the figure code, "BAU" and "LC1" are now SLOTS:
#   "BAU" = the first plotted demand scenario (top row / first in legends), and
#           the Reference: "BAU historic production" is always the Reference
#           scenario (reference_demand_scenario + historic production)
#   "LC1" = the second plotted demand scenario
# Displayed scenario names come from the slot labels (fig_slot_labels()), e.g.
# "BAU demand" / "Low demand" for ITS runs, "Base demand" / "AATE3 demand" for
# CEC runs.
#
# ITS runs (dem_scens BAU, LC1; Reference BAU): the translation changes nothing.
# CEC runs: main-text figures plot main_dem_scens (default Base, AATE3; Reference
# Base). SI figures plot si_dem_scens (AATE2, AATE4) against the same Reference
# (Base historic production). That Reference is not one of the plotted
# scenarios, so the first SI scenario's own historic-production case is dropped
# to make room for it; the figures do not plot historic production anyway (it is
# the Reference).

# translate demand scenario codes in a figure input to the BAU / LC1 slots ---------
# dt: data.table/data.frame with demand_scenario and refining_scenario (and
#     optionally scen_id = paste(demand_scenario, refining_scenario)).
# dem_scens_plot: the two demand scenarios to plot (first -> "BAU", second -> "LC1").
# reference_demand_scenario: demand scenario of the Reference (with historic
#     production); must not be the second plotted scenario.
recode_dem_scens_for_figs <- function(dt, dem_scens_plot, reference_demand_scenario) {
  stopifnot(
    length(dem_scens_plot) == 2,
    all(c("demand_scenario", "refining_scenario") %in% names(dt)),
    reference_demand_scenario != dem_scens_plot[2]
  )
  # nothing to translate (ITS runs: plot BAU, LC1 with Reference BAU): return the
  # input untouched, so ITS figures are exactly as before
  if (identical(as.character(dem_scens_plot), c("BAU", "LC1")) &&
      reference_demand_scenario == "BAU" &&
      all(dt$demand_scenario %in% c("BAU", "LC1"))) {
    return(dt)
  }

  # return the same type as the input (data.table with its key, tibble with its
  # grouping, or data.frame)
  in_class <- if (data.table::is.data.table(dt)) "dt" else if (inherits(dt, "tbl_df")) "tbl" else "df"
  in_key <- if (in_class == "dt") data.table::key(dt) else NULL
  in_groups <- if (inherits(dt, "grouped_df")) dplyr::group_vars(dt) else character(0)
  x <- data.table::as.data.table(data.table::copy(dt))

  is_ref <- x$demand_scenario == reference_demand_scenario & x$refining_scenario == "historic production"
  is_slot1 <- x$demand_scenario == dem_scens_plot[1]
  is_slot2 <- x$demand_scenario == dem_scens_plot[2]
  # the first plotted scenario's own historic production gives way to the Reference
  drop_slot1_hist <- is_slot1 & x$refining_scenario == "historic production" & !is_ref

  x <- x[(is_ref | is_slot1 | is_slot2) & !drop_slot1_hist]
  is_ref <- x$demand_scenario == reference_demand_scenario & x$refining_scenario == "historic production"
  new_code <- data.table::fifelse(
    is_ref | x$demand_scenario == dem_scens_plot[1], "BAU",
    data.table::fifelse(x$demand_scenario == dem_scens_plot[2], "LC1", NA_character_)
  )
  stopifnot(!anyNA(new_code))
  x[, demand_scenario := new_code]
  if ("scen_id" %in% names(x)) x[, scen_id := paste(demand_scenario, refining_scenario)]
  if (in_class == "dt" && length(in_key)) data.table::setkeyv(x, in_key)
  if (in_class == "tbl") {
    x <- tibble::as_tibble(x)
    if (length(in_groups)) x <- dplyr::group_by(x, dplyr::across(dplyr::all_of(in_groups)))
  }
  if (in_class == "df") x <- as.data.frame(x)
  x
}

# displayed names for the BAU / LC1 slots ---------------------------------------------
# dem_scen_labels_short: lowercase labels by demand scenario code, e.g.
#   c(BAU = "BAU demand", LC1 = "Low demand") or c(Base = "Base demand", ...)
fig_slot_labels <- function(dem_scens_plot, dem_scen_labels_short) {
  stopifnot(length(dem_scens_plot) == 2, all(dem_scens_plot %in% names(dem_scen_labels_short)))
  c(BAU = unname(dem_scen_labels_short[dem_scens_plot[1]]), LC1 = unname(dem_scen_labels_short[dem_scens_plot[2]]))
}
