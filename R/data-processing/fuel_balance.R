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
#   sulfur diesel". CDTFA taxable diesel excludes dyed diesel.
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
get_fuel_balance <- function(dt_fw_2026, cec_movements_state, cdtfa_annual, carbob_factor) {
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

  bal[, `:=`(
    production_gal = production_bbl * 42,
    net_imports_gal = net_imports_bbl * 42,
    balance_gal = balance_bbl * 42
  )]
  bal[, pct_diff_cdtfa := 100 * (balance_gal / cdtfa_gal - 1)]

  bal <- bal[, .(
    year, fuel, series, main, production, movements,
    production_gal, net_imports_gal, balance_gal, cdtfa_gal, pct_diff_cdtfa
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
    ggplot2::facet_wrap(~fuel_lab, scales = "free_y") +
    ggplot2::scale_color_manual(values = series_cols, name = "Production + imports - exports") +
    ggplot2::scale_linetype_manual(values = series_lty, name = "Production + imports - exports") +
    ggplot2::scale_shape_manual(values = c("CDTFA taxable sales" = 16), name = NULL) +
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
