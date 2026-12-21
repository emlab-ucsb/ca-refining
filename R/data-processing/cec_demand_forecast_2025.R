# CEC 2025 IEPR transportation fuel demand forecast
# ------------------------------------------------------------------------------
# Alternative to the ITS demand projections (Brown et al. 2021). Selected with
# the demand_projections setting in _targets.R ("its" or "cec").
# get_cec_demand_state() returns a table in the same format as
# state_fuel_demand_df() (demand_state), the demand input to the refinery model.
#
# Inputs:
#   CA_Planning_Library_2025_IEPR_Fuel_Demand_Forecast_ada.xlsx
#     CEC Planning Library, 2025 IEPR forecast. Sheet "Data": Scenario, Fuel Type,
#     Year, Vehicle Type, Consumption (GGE), 2025-2045, scenarios Base, AATE2,
#     AATE3, AATE4. Sheet "README": GGE conversion factors (full precision, no units).
#   conversion-units.xlsx
#     GGE conversion factors with unit labels, sent by CEC with the forecast
#     (rounded). Unit labels are taken from here; factors from the README.
#   California Transportion Fuel Consumption - Summary 2020-06-01 GDS_rename.xlsx
#     CEC historical consumption, 2003-2019 (same file as file_raw_mil_jet). Used
#     only for the 2020-2024 placeholder below.
#
# Assumptions:
#   - Gasoline: CEC gasoline is retail gasoline (10% ethanol); x carbob_factor
#     (0.9) for the CARBOB refineries supply. Applied to all CEC gasoline vehicle
#     types, including aviation gasoline and off-road (pending CEC confirmation).
#   - Diesel: all CEC diesel, including off-road
#   - Jet: all CEC jet fuel. Not yet known whether it includes interstate and
#     military aviation (question for CEC).
#   - E85, electricity, hydrogen, natural gas, and propane are not refinery
#     products and are dropped.
#   - PLACEHOLDER, renewables: the CEC forecast has no separate drop-in gasoline,
#     renewable diesel, or SAF. These are set to 0 until CEC says how renewables
#     are treated (see revision-data/cec_renewables_and_questions.md). With 0,
#     renewable refineries get no renewable fuel demand.
#   - PLACEHOLDER, 2020-2024: the forecast starts in 2025. 2020-2024 demand is a
#     straight line from actual demand in an anchor year to the CEC 2025 value
#     (per scenario). Anchors from the CEC consumption summary: gasoline and
#     diesel 2019 (gasoline = finished + aviation gasoline, x carbob_factor;
#     diesel = finished diesel, incl. dyed/off-road and biodiesel/renewable
#     diesel); jet 2016 (commercial + military; the summary's last year with jet
#     data). To be revisited with actual 2020-2024 data.

# fuels in the CEC forecast that refineries supply -> model fuel names
cec_refinery_fuels <- c("Gasoline" = "gasoline", "Diesel" = "diesel", "Jet Fuel" = "jet")

# read: forecast "Data" sheet -> tidy table -------------------------------------
read_cec_demand_forecast <- function(file) {
  dt <- data.table::as.data.table(readxl::read_excel(file, sheet = "Data"))
  data.table::setnames(dt, c("scenario", "fuel_type", "year", "vehicle_type", "consumption_gge"))
  # last row of the sheet is an "End of sheet" marker
  dt <- dt[scenario != "End of sheet"]
  dt[, year := as.integer(year)]

  stopifnot(
    !anyNA(dt),
    identical(sort(unique(dt$scenario)), c("AATE2", "AATE3", "AATE4", "Base")),
    identical(range(dt$year), c(2025L, 2045L)),
    dt[, .N, by = .(scenario, fuel_type, vehicle_type, year)][, all(N == 1)]
  )
  dt[]
}

# read: GGE conversion factors (README factors, conversion-units.xlsx labels) ------
# The factor is GGE per native unit (README: 32.2 kWh per GGE; electricity factor
# 1/32.2), so native units = GGE / factor.
read_cec_gge_factors <- function(file_forecast, file_units) {
  # unit labels (and rounded factors) from conversion-units.xlsx
  units_file <- data.table::as.data.table(readxl::read_excel(file_units, sheet = "conversion-units"))
  data.table::setnames(units_file, c("fuel_type", "rounded_factor", "native_unit"))
  # the forecast labels electricity "Electric"; the conversion table says "Electricity"
  units_file[fuel_type == "Electricity", fuel_type := "Electric"]

  # full-precision factors (without units) from the forecast README sheet
  readme <- data.table::as.data.table(
    readxl::read_excel(file_forecast, sheet = "README", col_names = FALSE, .name_repair = "minimal")
  )
  data.table::setnames(readme, c("key", "value"))
  first_factor <- which(readme$key == "Fuel Type") + 1
  readme_factors <- readme[first_factor:(first_factor + 7), .(
    fuel_type = data.table::fifelse(key == "Electricity", "Electric", key),
    gge_per_unit = as.numeric(value)
  )]

  # the two sources must list the same fuels and agree to rounding
  units <- merge(readme_factors, units_file, by = "fuel_type", all = TRUE)
  stopifnot(!anyNA(units), units[, all(abs(rounded_factor / gge_per_unit - 1) < 1e-4)])
  units[, rounded_factor := NULL]
  units[]
}

# read: CEC historical consumption summary (anchor years) ------------------------
# Sheet "CA Fuel Consumption Data"; headers over rows 2-6, annual rows up to the
# "Source:" note. Returns gallons by year for the series used.
read_cec_consumption_summary <- function(file) {
  x <- data.table::as.data.table(readxl::read_excel(
    file, sheet = "CA Fuel Consumption Data", col_names = FALSE, col_types = "text", .name_repair = "minimal"
  ))
  data.table::setnames(x, paste0("c", seq_len(ncol(x))))
  headers <- vapply(x[2:6], function(v) paste(na.omit(v), collapse = " "), character(1))
  end_row <- which(grepl("^Source", x$c1))[1] - 1
  dat <- x[7:end_row]
  dat <- dat[!is.na(suppressWarnings(as.integer(c1)))]

  # columns used, with a check that each header is what we expect
  cols <- data.table::data.table(
    col = c(1, 2, 7, 9, 15, 16, 18),
    name = c("year", "finished_gasoline", "finished_diesel", "dyed_diesel", "commercial_jet", "military_jet", "aviation_gasoline"),
    header_pattern = c("^Year", "Finished Gasoline", "Finished Diesel Fuel", "^Dyed Diesel6", "Commercial9 Jet", "Military10 Jet", "Aviation11 Gasoline")
  )
  stopifnot(all(mapply(grepl, cols$header_pattern, headers[cols$col])))
  out <- dat[, cols$col, with = FALSE]
  data.table::setnames(out, cols$name)
  out <- out[, lapply(.SD, as.numeric)]
  out[, year := as.integer(year)]
  out[]
}

# process: CEC demand in the demand_state format ----------------------------------
get_cec_demand_state <- function(
  raw_cec_demand_2025,
  cec_gge_factors,
  raw_cec_consumption_summary,
  carbob_factor,
  ei_gasoline,
  ei_diesel,
  ei_jet,
  gasoline_diesel_anchor_year = 2019,
  jet_anchor_year = 2016
) {
  fc <- data.table::copy(raw_cec_demand_2025)

  # refinery fuels only, summed over vehicle types (incl. off-road and aviation)
  fc <- fc[fuel_type %chin% names(cec_refinery_fuels)]
  fc[, fuel := cec_refinery_fuels[fuel_type]]
  fc <- fc[, .(consumption_gge = sum(consumption_gge)), by = .(scenario, fuel, year)]
  # retail gasoline -> CARBOB
  fc[fuel == "gasoline", consumption_gge := consumption_gge * carbob_factor]

  # PLACEHOLDER 2020-2024: straight line from the anchor-year actual to CEC 2025
  hist <- data.table::copy(raw_cec_consumption_summary)
  gge <- function(f) cec_gge_factors[fuel_type == f, gge_per_unit]
  anchors <- data.table::data.table(
    fuel = c("gasoline", "diesel", "jet"),
    anchor_year = c(gasoline_diesel_anchor_year, gasoline_diesel_anchor_year, jet_anchor_year)
  )
  anchors[, anchor_gge := c(
    hist[year == gasoline_diesel_anchor_year, (finished_gasoline + data.table::fcoalesce(aviation_gasoline, 0)) * gge("Gasoline") * carbob_factor],
    hist[year == gasoline_diesel_anchor_year, finished_diesel * gge("Diesel")],
    hist[year == jet_anchor_year, (commercial_jet + military_jet) * gge("Jet Fuel")]
  )]
  stopifnot(nrow(anchors) == 3, !anyNA(anchors$anchor_gge))

  fill <- data.table::CJ(scenario = unique(fc$scenario), fuel = anchors$fuel, year = 2020:2024)
  fill <- merge(fill, anchors, by = "fuel")
  fill <- merge(fill, fc[year == 2025, .(scenario, fuel, gge_2025 = consumption_gge)], by = c("scenario", "fuel"))
  fill[, consumption_gge := anchor_gge + (gge_2025 - anchor_gge) * (year - anchor_year) / (2025 - anchor_year)]
  demand <- data.table::rbindlist(list(fc, fill[, .(scenario, fuel, year, consumption_gge)]), use.names = TRUE)

  # PLACEHOLDER renewables: no separate renewable fuels in the CEC forecast
  ren <- data.table::CJ(
    scenario = unique(demand$scenario),
    fuel = c("drop-in gasoline", "renewable diesel", "sustainable aviation fuel"),
    year = 2020:2045
  )
  ren[, consumption_gge := 0]
  warning(
    "CEC demand: drop-in gasoline, renewable diesel, and SAF are set to 0 (placeholder ",
    "until CEC says how renewables are treated). Renewable refineries get no demand."
  )
  demand <- data.table::rbindlist(list(demand, ren), use.names = TRUE)

  # units and columns as in state_fuel_demand_df()
  demand[, year := as.numeric(year)]
  demand[, fuel := factor(fuel, c(
    "gasoline", "diesel", "jet",
    "drop-in gasoline", "renewable diesel", "sustainable aviation fuel", "renewable natural gas",
    "ethanol", "biodiesel", "hdv electricity", "hdv hydrogen", "ldv electricity", "ldv hydrogen"
  ))]
  demand[, consumption_bge := consumption_gge / 42]
  demand[fuel %like% "gasoline", consumption_gal := consumption_gge]
  demand[fuel %like% "diesel", consumption_gal := consumption_gge * (ei_gasoline / ei_diesel)]
  demand[fuel %like% "jet" | fuel %like% "aviation", consumption_gal := consumption_gge * (ei_gasoline / ei_jet)]
  demand[, consumption_bbl := consumption_gal / 42]
  demand[fuel %like% "gasoline", fuel_equiv := "gasoline"]
  demand[fuel %like% "diesel", fuel_equiv := "diesel"]
  demand[fuel %like% "jet" | fuel %like% "aviation", fuel_equiv := "jet"]

  demand <- demand[year >= 2020 & year <= 2045]
  data.table::setorder(demand, scenario, fuel, year)
  data.table::setcolorder(demand, c(
    "scenario", "fuel", "year", "consumption_gge", "consumption_bge",
    "consumption_gal", "consumption_bbl", "fuel_equiv"
  ))
  stopifnot(demand[, .N, by = .(scenario, fuel)][, all(N == 26)], !anyNA(demand))
  demand[]
}

# plot: CEC demand input to the model, by fuel and scenario ------------------------
# Lines by scenario; 2020-2024 (placeholder: straight line to CEC 2025) dashed,
# CEC forecast years (2025-2045) solid.
plot_cec_demand_state <- function(cec_demand_state, carbob_factor) {
  d <- data.table::copy(cec_demand_state)[fuel %in% c("gasoline", "diesel", "jet")]
  d[, fuel := as.character(fuel)]
  d <- data.table::rbindlist(list(
    d[, .(scenario, fuel, year, consumption_bge)],
    d[, .(fuel = "total", consumption_bge = sum(consumption_bge)), by = .(scenario, year)]
  ), use.names = TRUE)
  fuel_labels <- c(gasoline = "Gasoline (CARBOB)", diesel = "Diesel (incl. off-road)", jet = "Jet fuel", total = "Gasoline + diesel + jet")
  d[, fuel := factor(fuel_labels[fuel], levels = fuel_labels)]
  d[, scenario := factor(scenario, levels = c("Base", "AATE2", "AATE3", "AATE4"))]
  # two overlapping segments so the dashed and solid lines meet at 2025
  d <- data.table::rbindlist(list(
    d[year <= 2025][, period := "2020-2024: placeholder (straight line to CEC 2025)"],
    d[year >= 2025][, period := "2025-2045: CEC 2025 IEPR forecast"]
  ))

  ggplot2::ggplot(d, ggplot2::aes(x = year, y = consumption_bge / 1e6, color = scenario, linetype = period)) +
    ggplot2::geom_vline(xintercept = 2025, color = "grey50", linewidth = 0.3) +
    ggplot2::geom_line(linewidth = 0.8, alpha = 0.7) +
    ggplot2::facet_wrap(~fuel, nrow = 1, scales = "free_y") +
    ggplot2::scale_x_continuous(breaks = seq(2020, 2045, 5)) +
    ggplot2::scale_y_continuous(limits = c(0, NA), labels = scales::comma) +
    ggplot2::scale_color_manual(values = c("Base" = "#0072B2", "AATE2" = "#009E73", "AATE3" = "#E69F00", "AATE4" = "#CC79A7")) +
    ggplot2::scale_linetype_manual(values = c("dashed", "solid")) +
    ggplot2::labs(
      title = "CEC 2025 IEPR demand projections used in the model (demand_projections = \"cec\")",
      subtitle = "Lines are semi-transparent; scenarios overlap where they are equal (all scenarios through 2025, and jet fuel in all years).",
      x = NULL,
      y = "Million bge per year",
      color = NULL,
      linetype = NULL,
      caption = paste(
        paste0("Gasoline = CEC gasoline x ", carbob_factor, " (retail gasoline to CARBOB), all vehicle types incl. aviation and off-road. Diesel incl. off-road. Jet: all CEC jet fuel"),
        "(coverage of interstate and military aviation not yet known). E85, electricity, hydrogen, natural gas, and propane excluded.",
        "PLACEHOLDERS: 2020-2024 is a straight line from actual 2019 (gasoline, diesel) or 2016 (jet; CEC consumption summary) to CEC 2025.",
        "Renewable fuels (drop-in gasoline, renewable diesel, SAF) are set to 0 and not shown.",
        sep = "\n"
      )
    ) +
    theme_line +
    ggplot2::theme(
      legend.position = "bottom",
      legend.box = "vertical",
      legend.key.width = ggplot2::unit(1.2, "cm"),
      plot.caption = ggplot2::element_text(hjust = 0)
    ) +
    ggplot2::guides(color = ggplot2::guide_legend(override.aes = list(alpha = 1)))
}
