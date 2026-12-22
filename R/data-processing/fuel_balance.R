# Statewide fuel balance check: production + imports - exports vs CDTFA sales
# ------------------------------------------------------------------------------
# A check, not a model input. Implied in-state consumption of each fuel, by year:
#   refinery production (CEC Weekly Fuels Watch, dt_fw_2026)
#   + imports - exports (CEC 2026.11.11 consolidated imports/exports,
#     cec_movements_state; foreign + interstate, north-south transfers excluded)
# compared with CDTFA taxable sales (cdtfa_annual). Storage and inventory
# changes (and fuel bought outside the tax base) mean the two will not match
# exactly; approximate agreement is the goal.
#
# Always uses the newest data (2026 Fuel Watch download and 2026 movements file),
# whatever fuel_watch_data / movements_data are set to: CDTFA covers 2017-2025,
# and the older files end in 2020-04 (Fuel Watch) and 2019 (movements).
#
# Gasoline is on a CARBOB basis, as in the model:
#   - Fuel Watch "Reformulated" (CARB reformulated gasoline) includes ethanol (the
#     CEC adds 10% from 2010 on), so it is x carbob_factor, as the module does
#     (R/module/pre_module_prep.R, calculate_weekly_refined_products()).
#     "Other Finished" (non-California gasoline, made for export) is not adjusted,
#     also as in the module.
#   - CDTFA gasoline (finished gasoline incl. ethanol, plus aviation gasoline) is
#     x carbob_factor.
#   - Movements ("Gasoline & Blendstocks") are used as reported.
# Diesel: one main series and two variants, to show the size of each piece:
#   - main: all Fuel Watch distillates (CARB-Diesel + Other Diesel Fuel) + total
#     diesel movements (incl. renewable diesel and biodiesel)
#   - CARB-Diesel production only + total diesel movements
#   - all distillates + diesel movements excl. renewable diesel and biodiesel
#   Fuel Watch: "Other diesel includes EPA diesel, renewable diesel, and high
#   sulfur diesel". CDTFA taxable diesel excludes dyed diesel, so the table also
#   has CDTFA + dyed diesel, with dyed diesel from the CEC consumption summary
#   (raw_cec_consumption_summary; the summary ends in 2019).
# Jet: production + net imports only (CDTFA has no jet fuel).
# Fuel Watch production is net production (production less refinery input of the
# product), so it can be negative in some weeks.

# annual statewide refinery production by fuel ------------------------------------
# complete calendar years only (52+ weeks in every region)
get_fw_annual_production <- function(dt_fw_2026, carbob_factor) {
  prod <- dt_fw_2026[stock_flow == "Refinery Production"]
  complete_years <- get_fw_complete_years(prod)
  prod <- prod[year %in% complete_years]

  prod[, series := data.table::fcase(
    category == "Motor Gasoline" & sub_cat == "Reformulated", "gasoline_reformulated",
    category == "Motor Gasoline" & sub_cat == "Other Finished", "gasoline_other",
    category == "Distillates" & sub_cat == "CARB-Diesel", "diesel_carb",
    category == "Distillates", "diesel_other",
    category == "Jet Fuel: Kerosene-Naphtha", "jet",
    default = NA_character_
  )]
  stopifnot(prod[is.na(series), all(category == "Residual")])

  annual <- data.table::dcast(
    prod[!is.na(series), .(bbl = sum(thous_barrels, na.rm = TRUE) * 1e3), by = .(year, series)],
    year ~ series,
    value.var = "bbl"
  )
  annual[, .(
    year,
    gasoline = gasoline_reformulated * carbob_factor + gasoline_other,
    diesel_all = diesel_carb + diesel_other,
    diesel_carb,
    jet
  )]
}

# balance table ---------------------------------------------------------------------
# One row per year and series. Volumes in gallons; pct_diff_cdtfa = balance vs
# CDTFA in percent (NA where there is no CDTFA value).
get_fuel_balance <- function(dt_fw_2026, cec_movements_state, cdtfa_annual, raw_cec_consumption_summary, carbob_factor) {
  prod <- get_fw_annual_production(dt_fw_2026, carbob_factor)
  prod <- data.table::melt(prod, id.vars = "year", variable.name = "production", value.name = "production_bbl",
                           variable.factor = FALSE)

  net_imp <- cec_movements_state[flow == "net_import", .(year, movements = fuel, net_imports_bbl = volume_bbl)]

  # series definitions: production column x movements fuel
  series_def <- data.table::data.table(
    fuel = c("gasoline", "diesel", "diesel", "diesel", "jet"),
    series = c(
      "Gasoline (CARBOB)",
      "All distillates + all diesel movements",
      "CARB-Diesel only + all diesel movements",
      "All distillates + movements excl. RD & biodiesel",
      "Jet fuel"
    ),
    main = c(TRUE, TRUE, FALSE, FALSE, TRUE),
    production = c("gasoline", "diesel_all", "diesel_carb", "diesel_all", "jet"),
    movements = c("gasoline", "diesel", "diesel", "diesel_excl_rd_biodiesel", "jet")
  )

  bal <- merge(series_def, prod, by = "production", allow.cartesian = TRUE)
  bal <- merge(bal, net_imp, by = c("year", "movements"))
  bal[, balance_bbl := production_bbl + net_imports_bbl]

  # CDTFA, gasoline on a CARBOB basis
  cdtfa <- data.table::copy(cdtfa_annual)
  cdtfa[, cdtfa_gal := data.table::fifelse(fuel == "gasoline", gallons * carbob_factor, gallons)]
  bal <- merge(bal, cdtfa[, .(year, fuel, cdtfa_gal)], by = c("year", "fuel"), all.x = TRUE)

  # CDTFA + CEC dyed diesel (diesel only; NA where either is missing)
  dyed <- raw_cec_consumption_summary[!is.na(dyed_diesel), .(year, fuel = "diesel", dyed_gal = dyed_diesel)]
  bal <- merge(bal, dyed, by = c("year", "fuel"), all.x = TRUE)
  bal[, cdtfa_plus_dyed_gal := cdtfa_gal + dyed_gal]

  bal[, `:=`(
    production_gal = production_bbl * 42,
    net_imports_gal = net_imports_bbl * 42,
    balance_gal = balance_bbl * 42
  )]
  bal[, pct_diff_cdtfa := 100 * (balance_gal / cdtfa_gal - 1)]
  bal[, pct_diff_cdtfa_plus_dyed := 100 * (balance_gal / cdtfa_plus_dyed_gal - 1)]

  bal <- bal[, .(
    year, fuel, series, main, production, movements,
    production_gal, net_imports_gal, balance_gal, cdtfa_gal, pct_diff_cdtfa,
    dyed_gal, cdtfa_plus_dyed_gal, pct_diff_cdtfa_plus_dyed
  )]
  data.table::setorder(bal, fuel, -main, series, year)
  bal[]
}

# plot: balance vs CDTFA --------------------------------------------------------------
plot_fuel_balance <- function(fuel_balance, carbob_factor) {
  d <- data.table::copy(fuel_balance)
  fuel_labels <- c(gasoline = "Gasoline (CARBOB)", diesel = "Diesel", jet = "Jet fuel")
  d[, fuel_lab := factor(fuel_labels[fuel], levels = fuel_labels)]

  # one legend entry for the main series of every fuel, plus the two diesel variants
  main_lab <- "Main (diesel: all distillates + all diesel movements)"
  var_labs <- c(
    "Diesel variant: CARB-Diesel only + all diesel movements",
    "Diesel variant: all distillates + movements excl. RD & biodiesel"
  )
  lines <- d[, .(year, fuel_lab, value = balance_gal, series = data.table::fifelse(main, main_lab, paste0("Diesel variant: ", sub("^All", "all", series))))]
  stopifnot(all(lines$series %chin% c(main_lab, var_labs)))
  lines[, series := factor(series, levels = c(main_lab, var_labs))]
  cdtfa <- unique(d[!is.na(cdtfa_gal), .(year, fuel_lab, value = cdtfa_gal)])
  cdtfa_dyed <- unique(d[!is.na(cdtfa_plus_dyed_gal), .(year, fuel_lab, value = cdtfa_plus_dyed_gal)])
  cdtfa_shapes <- c("CDTFA taxable sales" = 16, "CDTFA taxable diesel + CEC dyed diesel" = 2)

  series_cols <- stats::setNames(c("#366BA1", "#E69F00", "#009E73"), c(main_lab, var_labs))
  series_lty <- stats::setNames(c("solid", "dashed", "dashed"), c(main_lab, var_labs))

  ggplot2::ggplot() +
    ggplot2::geom_line(
      data = lines,
      ggplot2::aes(x = year, y = value / 1e9, color = series, linetype = series),
      linewidth = 0.8
    ) +
    ggplot2::geom_point(
      data = cdtfa,
      ggplot2::aes(x = year, y = value / 1e9, shape = "CDTFA taxable sales"),
      size = 2,
      color = "black"
    ) +
    ggplot2::geom_point(
      data = cdtfa_dyed,
      ggplot2::aes(x = year, y = value / 1e9, shape = "CDTFA taxable diesel + CEC dyed diesel"),
      size = 2,
      color = "black"
    ) +
    ggplot2::facet_wrap(~fuel_lab, scales = "free_y") +
    ggplot2::scale_color_manual(values = series_cols, name = "Production + imports - exports") +
    ggplot2::scale_linetype_manual(values = series_lty, name = "Production + imports - exports") +
    ggplot2::scale_shape_manual(values = cdtfa_shapes, breaks = names(cdtfa_shapes), name = NULL) +
    ggplot2::scale_x_continuous(breaks = seq(2014, 2025, 2)) +
    ggplot2::scale_y_continuous(limits = c(0, NA)) +
    ggplot2::labs(
      title = "California fuel balance: refinery production + imports - exports vs CDTFA sales",
      x = NULL,
      y = "Billion gallons per year",
      caption = paste0(
        "Production: CEC Weekly Fuels Watch (net production, complete years). Imports/exports: CEC consolidated imports and exports (foreign + interstate).\n",
        "Gasoline on a CARBOB basis: Fuel Watch reformulated gasoline and CDTFA gasoline x ", carbob_factor,
        " (remove 10% ethanol); non-California gasoline and movements as reported.\n",
        "Diesel: Fuel Watch other diesel includes EPA diesel, renewable diesel, and high sulfur diesel; CDTFA taxable diesel excludes dyed diesel. CDTFA has no jet fuel.\n",
        "Dyed diesel: CEC California Transportation Fuel Consumption Summary (2020-06-01), 'Dyed Diesel Consumption Gallons' (CDTFA red dye diesel figures); ends in 2019.\n",
        "Storage and inventory changes mean the balance and sales will not match exactly."
      )
    ) +
    theme_line +
    ggplot2::theme(
      plot.caption = ggplot2::element_text(hjust = 0),
      legend.position = "bottom",
      legend.direction = "vertical",
      legend.key.width = ggplot2::unit(2, "line")
    )
}

# plot: CEC demand forecast with the balance and CDTFA as history -------------------
# Same panels as plot_cec_demand_state() (million bge), but the years before the
# forecast show the balance check's main series (production + imports - exports)
# and CDTFA sales from 2014. The model's 2020-2024 CEC demand is the same
# balance series, but in GGE with the EIA energy ratios (get_cec_demand_state()).
# Gallons -> GGE with the CEC's own factors (cec_gge_factors, from the forecast
# file's README sheet), the factors behind the CEC forecast's GGE, so history and
# forecast are on the same energy basis. bge = GGE / 42, as in cec_demand_state.
# The model converts CEC GGE to gallons with the EIA energy ratios instead
# (get_cec_demand_state()); the caption gives both.
plot_cec_demand_with_balance <- function(cec_demand_state, fuel_balance, cec_gge_factors, carbob_factor,
                                         ei_gasoline, ei_diesel, ei_jet) {
  gge_per_gal <- c(
    gasoline = cec_gge_factors[fuel_type == "Gasoline", gge_per_unit],
    diesel = cec_gge_factors[fuel_type == "Diesel", gge_per_unit],
    jet = cec_gge_factors[fuel_type == "Jet Fuel", gge_per_unit]
  )
  stopifnot(length(gge_per_gal) == 3, !anyNA(gge_per_gal))

  # forecast years only (2025-2045)
  fc <- data.table::copy(cec_demand_state)[fuel %in% c("gasoline", "diesel", "jet") & year >= 2025]
  fc[, fuel := as.character(fuel)]
  fc <- data.table::rbindlist(list(
    fc[, .(scenario, fuel, year, consumption_bge)],
    fc[, .(fuel = "total", consumption_bge = sum(consumption_bge)), by = .(scenario, year)]
  ), use.names = TRUE)

  # history: main balance series and CDTFA, gallons -> bge
  hist <- data.table::copy(fuel_balance)[main == TRUE]
  stopifnot(hist[, .N, by = .(fuel, year)][, all(N == 1)])
  hist[, bal_bge := balance_gal * gge_per_gal[fuel] / 42]
  hist[, cdtfa_bge := cdtfa_gal * gge_per_gal[fuel] / 42]
  # total = gasoline + diesel + jet, only in years with all three; no CDTFA total (no jet)
  bal <- data.table::rbindlist(list(
    hist[, .(fuel, year, value = bal_bge)],
    hist[, .(fuel = "total", value = sum(bal_bge), n = .N), by = year][n == 3, .(fuel, year, value)]
  ), use.names = TRUE)
  cdtfa <- hist[!is.na(cdtfa_bge), .(fuel, year, value = cdtfa_bge)]
  hist[, cdtfa_dyed_bge := cdtfa_plus_dyed_gal * gge_per_gal[fuel] / 42]
  cdtfa_dyed <- hist[!is.na(cdtfa_dyed_bge), .(fuel, year, value = cdtfa_dyed_bge)]
  cdtfa_shapes <- c("CDTFA taxable sales" = 16, "CDTFA taxable diesel + CEC dyed diesel" = 2)

  fuel_labels <- c(gasoline = "Gasoline (CARBOB)", diesel = "Diesel (incl. off-road)", jet = "Jet fuel", total = "Gasoline + diesel + jet")
  fc[, fuel := factor(fuel_labels[fuel], levels = fuel_labels)]
  bal[, fuel := factor(fuel_labels[fuel], levels = fuel_labels)]
  cdtfa[, fuel := factor(fuel_labels[fuel], levels = fuel_labels)]
  cdtfa_dyed[, fuel := factor(fuel_labels[fuel], levels = fuel_labels)]
  fc[, scenario := factor(scenario, levels = c("Base", "AATE2", "AATE3", "AATE4"))]

  bal_lab <- "Production + imports - exports (balance check, main series)"
  cols <- c("Base" = "#0072B2", "AATE2" = "#009E73", "AATE3" = "#E69F00", "AATE4" = "#CC79A7")
  cols[bal_lab] <- "grey30"

  ggplot2::ggplot() +
    ggplot2::geom_vline(xintercept = 2025, color = "grey50", linewidth = 0.3) +
    ggplot2::geom_line(data = bal, ggplot2::aes(x = year, y = value / 1e6, color = bal_lab), linewidth = 0.8) +
    ggplot2::geom_point(data = cdtfa, ggplot2::aes(x = year, y = value / 1e6, shape = "CDTFA taxable sales"), size = 1.8) +
    ggplot2::geom_point(data = cdtfa_dyed, ggplot2::aes(x = year, y = value / 1e6, shape = "CDTFA taxable diesel + CEC dyed diesel"), size = 1.8) +
    ggplot2::geom_line(data = fc, ggplot2::aes(x = year, y = consumption_bge / 1e6, color = scenario), linewidth = 0.8, alpha = 0.7) +
    ggplot2::facet_wrap(~fuel, nrow = 1, scales = "free_y") +
    ggplot2::scale_x_continuous(breaks = seq(2015, 2045, 10)) +
    ggplot2::scale_y_continuous(limits = c(0, NA), labels = scales::comma) +
    ggplot2::scale_color_manual(values = cols, breaks = c(bal_lab, "Base", "AATE2", "AATE3", "AATE4")) +
    ggplot2::scale_shape_manual(values = cdtfa_shapes, breaks = names(cdtfa_shapes)) +
    ggplot2::labs(
      title = "CEC 2025 IEPR demand projections (2025-2045) with historical balance and CDTFA sales",
      subtitle = "Lines are semi-transparent; scenarios overlap where they are equal (all scenarios in 2025, and jet fuel in all years).",
      x = NULL,
      y = "Million bge per year",
      color = NULL,
      shape = NULL,
      caption = paste(
        "History: balance check main series (CEC Weekly Fuels Watch net production + CEC consolidated imports - exports; diesel = all distillates + all diesel movements), 2014-2025;",
        paste0("CDTFA taxable sales, 2017-2025 (diesel excludes dyed diesel; no jet). Gasoline on a CARBOB basis (x ", carbob_factor, "), as in the forecast. Forecast as in the CEC demand figure; the model's"),
        "2020-2024 demand is this balance series, converted to GGE with the EIA energy ratios instead (see Units).",
        "Diesel triangles: CDTFA taxable diesel + dyed diesel from the CEC California Transportation Fuel Consumption Summary (2020-06-01), which ends in 2019.",
        paste0(
          "Units: gallons -> GGE with the CEC's factors from the forecast file (CA_Planning_Library_2025_IEPR_Fuel_Demand_Forecast_ada.xlsx, README sheet): diesel ",
          round(gge_per_gal[["diesel"]], 3), ", jet ", round(gge_per_gal[["jet"]], 3), " GGE per gallon; bge = GGE / 42."
        ),
        paste0(
          "The model currently converts CEC GGE to gallons with EIA energy-content ratios instead (diesel ",
          round(ei_diesel / ei_gasoline, 3), ", jet ", round(ei_jet / ei_gasoline, 3), " GGE per gallon)."
        ),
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
    ggplot2::guides(color = ggplot2::guide_legend(override.aes = list(alpha = 1), order = 1), shape = ggplot2::guide_legend(order = 2))
}
