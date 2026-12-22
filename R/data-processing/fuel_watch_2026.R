# CEC Weekly Fuels Watch, 2014 - Feb 2026 (North / South)
# ------------------------------------------------------------------------------
# Input: CEC "WFW_Data_Web_ADA.xlsx" (Weekly Fuels Watch data download), sheet
# "Data": one row per week (Friday week-ending date) x product type x region,
# with the week's Throughput (crude input or net production) and end-of-week
# Stocks, in thousand barrels. Sheet "Info" holds the source line.
# Updates fuel_watch_data.csv (file_fw -> dt_fw, 2014-01-03 to 2020-04-17).
# get_fuel_watch_2026() returns a table in the same format as dt_fw, so it can
# replace it later.
#
# Mapping to dt_fw (stock_flow / category / sub_cat):
#   Throughput, Throughput Type "Input"      -> Refinery Input
#   Throughput, Throughput Type "Production" -> Refinery Production
#   Stocks (every product type)              -> Refinery Stocks
#   Gasoline Blending Components: Throughput is 0 in every week of the file;
#   dt_fw has it under Refinery Stocks only, so its Throughput rows are dropped
#   (after checking they are all 0).
#
# Differences from the older file (and so from dt_fw):
#   - The file has North / South through the week ending 2026-02-06 and only
#     statewide "(All)" rows after that (CEC removed the regional split). Only
#     the regional weeks are kept, as dt_fw is by region.
#   - source is the "Source:" line of the Info sheet ("PIIRA Database" in the
#     2026-12-09 upload); dt_fw has "EIA800 Data, PIIRA Database".
#   - The CEC revises past weeks. Against fuel_watch_data.csv (2014-01-03 to
#     2020-04-17) 6 values differ: Other Diesel Fuel*, South, weeks ending
#     2015-02-20, 2015-02-27 and 2015-03-13 (production and stocks).

# product type in the file -> category / sub_cat used in dt_fw. product_category
# is the file's "Product Category" (checked). order = row order in dt_fw.
fw_product_labels <- data.table::data.table(
  product_type = c(
    "Crude Oil", "Non-California Gasoline", "CARB Reformulated Gasoline",
    "Gasoline Blending Components", "Jet Fuel", "CARB Diesel",
    "Other Diesel Fuel", "Residual"
  ),
  product_category = c(
    "Crude Oil", "Gasoline", "Gasoline", "Gasoline", "Jet Fuel", "Diesel",
    "Diesel", "Residual"
  ),
  category = c(
    "Crude Oil", "Motor Gasoline", "Motor Gasoline",
    "Gasoline Blending Components", "Jet Fuel: Kerosene-Naphtha", "Distillates",
    "Distillates", "Residual"
  ),
  sub_cat = c(
    NA, "Other Finished", "Reformulated", NA, NA, "CARB-Diesel",
    "Other Diesel Fuel*", NA
  ),
  product_order = 1:8
)

# throughput type in the file -> stock_flow used in dt_fw (stocks are separate)
fw_throughput_labels <- data.table::data.table(
  throughput_type = c("Input", "Production"),
  stock_flow = c("Refinery Input", "Refinery Production")
)

# region in the file -> region used in dt_fw ("(All)" rows are dropped)
fw_region_labels <- data.table::data.table(
  region_cec = c("Northern California", "Southern California"),
  region = c("North", "South")
)

# read: Data sheet + source line from the Info sheet ---------------------------
read_fuel_watch_2026 <- function(file) {
  # Data sheet (Date reads as POSIXct, UTC)
  dt <- data.table::as.data.table(readxl::read_excel(file, sheet = "Data"))
  stopifnot(identical(
    names(dt),
    c("Date", "Product Category", "Product Type", "Throughput Type", "Region", "Throughput", "Stocks")
  ))
  data.table::setnames(dt, c(
    "date_time", "product_category", "product_type", "throughput_type",
    "region_cec", "throughput", "stocks"
  ))

  # source line on the Info sheet, e.g. "Source: PIIRA Database"
  info <- readxl::read_excel(file, sheet = "Info", col_names = FALSE, .name_repair = "minimal")[[1]]
  src <- trimws(sub("^Source:", "", grep("^Source:", info, value = TRUE)))
  stopifnot(length(src) == 1)
  dt[, source := src]
  dt[]
}

# process: weekly table in the dt_fw format ------------------------------------
# Columns as in dt_fw: stock_flow, category, sub_cat, region, date (IDate),
# year (integer), thous_barrels, source. North / South weeks from start_year
# through the last regional week.
get_fuel_watch_2026 <- function(raw_fuel_watch_2026, start_year = 2014L) {
  dt <- data.table::copy(raw_fuel_watch_2026)

  # week-ending date (a Friday) and year
  dt[, date := data.table::as.IDate(date_time, tz = "UTC")]
  stopifnot(!anyNA(dt$date), all(data.table::wday(dt$date) == 6L))
  dt[, year := as.integer(data.table::year(date))]

  # keep North / South rows; the statewide "(All)" rows must all come after the
  # last regional week, so dropping them leaves no gap
  stopifnot(all(dt$region_cec %chin% c(fw_region_labels$region_cec, "(All)")))
  stopifnot(dt[region_cec == "(All)", min(date)] > dt[region_cec != "(All)", max(date)])
  dt <- merge(dt, fw_region_labels, by = "region_cec")

  # keep start_year onward
  dt <- dt[year >= start_year]

  # category / sub_cat from the product type (every type must be in the lookup,
  # and the file's product category must agree with the lookup)
  stopifnot(all(dt$product_type %chin% fw_product_labels$product_type))
  dt <- merge(dt, fw_product_labels, by = "product_type", suffixes = c("", "_lookup"))
  stopifnot(dt[, all(product_category == product_category_lookup)])

  # stock_flow for throughput from the throughput type (all must be mapped)
  stopifnot(all(dt$throughput_type %chin% fw_throughput_labels$throughput_type))
  dt <- merge(dt, fw_throughput_labels, by = "throughput_type")

  # gasoline blending components: throughput is all 0, keep stocks only
  stopifnot(dt[product_type == "Gasoline Blending Components", all(throughput == 0)])

  # throughput and stocks -> long, one row per stock_flow
  out <- data.table::rbindlist(list(
    dt[
      product_type != "Gasoline Blending Components",
      .(stock_flow, category, sub_cat, region, date, year, thous_barrels = throughput, source, product_order)
    ],
    dt[, .(stock_flow = "Refinery Stocks", category, sub_cat, region, date, year, thous_barrels = stocks, source, product_order)]
  ))
  stopifnot(!anyNA(out$thous_barrels))

  # no duplicate keys
  keys <- c("stock_flow", "category", "sub_cat", "region", "date")
  stopifnot(!anyDuplicated(out, by = keys))

  # complete weeks: consecutive weeks 7 days apart, and every week has all
  # 15 series (7 input/production + 8 stocks) for both regions
  weeks <- sort(unique(out$date))
  stopifnot(all(diff(weeks) == 7L))
  stopifnot(out[, .N, by = date][, all(N == 2L * 15L)])

  # row order as in dt_fw: region, stock_flow, product, date
  data.table::setorder(out, region, stock_flow, product_order, date)
  out <- out[, .(stock_flow, category, sub_cat, region, date, year, thous_barrels, source)]
  out[]
}

# annual crude oil input to refineries by cluster ----------------------------------
# Fuel Watch "Refinery Input" of crude oil (crude refined, not crude produced),
# complete calendar years only (52+ weeks in both clusters), thousand bbl -> bbl.
# Always the newest Fuel Watch data, whatever fuel_watch_data is set to.
get_fw_annual_crude_input <- function(dt_fw_2026) {
  crude <- dt_fw_2026[stock_flow == "Refinery Input" & category == "Crude Oil"]
  complete_years <- get_fw_complete_years(crude)
  crude <- crude[year %in% complete_years]
  annual <- crude[, .(crude_bbl = sum(thous_barrels) * 1e3), by = .(year, region)]
  data.table::setorder(annual, year, region)
  annual[]
}

# plot: annual crude input by cluster, stacked, statewide total labeled
plot_fw_annual_crude_input <- function(fw_annual_crude_input) {
  d <- data.table::copy(fw_annual_crude_input)
  d[, region := factor(region, levels = c("South", "North"))]
  tot <- d[, .(crude_bbl = sum(crude_bbl)), by = year]

  ggplot2::ggplot(d, ggplot2::aes(x = year, y = crude_bbl / 1e6)) +
    ggplot2::geom_col(ggplot2::aes(fill = region), width = 0.8) +
    ggplot2::geom_text(
      data = tot,
      ggplot2::aes(label = round(crude_bbl / 1e6)),
      vjust = -0.4,
      size = 3
    ) +
    ggplot2::scale_x_continuous(breaks = seq(min(d$year), max(d$year), 1)) +
    ggplot2::scale_y_continuous(labels = scales::comma, expand = ggplot2::expansion(mult = c(0, 0.06))) +
    # cluster colors as in the movements figures
    ggplot2::scale_fill_manual(values = c("North" = "#3B8C7E", "South" = "#E0A458"), breaks = c("North", "South")) +
    ggplot2::labs(
      title = "Crude oil input to California refineries by cluster (CEC Weekly Fuels Watch)",
      subtitle = "Labels: statewide total.",
      x = NULL,
      y = "Million barrels per year",
      fill = "Cluster",
      caption = paste0(
        "Source: CEC Weekly Fuels Watch (WFW_Data_Web_ADA.xlsx), Refinery Input, Crude Oil, summed over weeks. ",
        "Complete calendar years only (", min(d$year), "-", max(d$year), ")."
      )
    ) +
    theme_line +
    ggplot2::theme(
      legend.position = "bottom",
      plot.caption = ggplot2::element_text(hjust = 0)
    )
}

# crude input implied by refinery production (energy balance, alpha) ---------------
# For each cluster and complete year: reported crude input vs the crude implied by
# Fuel Watch production of gasoline, diesel and jet with the model's energy-balance
# equation (module.R): crude = (gasoline x ei_gasoline + diesel x ei_diesel +
# jet x ei_jet) / (ei_crude - alpha), for three alphas (coef by cluster, as in
# calculate_ref_region_ratio()):
#   - submitted: all weeks of the old Fuel Watch file (2014-01 to 2020-04), the
#     alpha behind the submitted results (= crude_refined_region with
#     fuel_watch_data = "2020")
#   - 2015-2019 (the period the SI gives), from the newest Fuel Watch data
#   - 2020-2024, from the newest Fuel Watch data
# Products and crude input are always the newest Fuel Watch data (same years as
# fw_annual_crude_input). Gasoline is adjusted as in the model (reformulated x 0.9).
get_fw_alpha_implied_crude <- function(dt_fw_2020, dt_fw_2026, ei_crude, ei_gasoline, ei_diesel, ei_jet) {
  cw_old <- calculate_weekly_refined_crude(dt_fw_2020, calculate_weekly_refined_products(dt_fw_2020), ei_crude, ei_gasoline, ei_diesel, ei_jet)
  cw <- calculate_weekly_refined_crude(dt_fw_2026, calculate_weekly_refined_products(dt_fw_2026), ei_crude, ei_gasoline, ei_diesel, ei_jet)

  # alpha by cluster from a set of weeks
  get_alpha <- function(x) {
    tot <- x[, lapply(.SD, sum, na.rm = TRUE), by = region, .SDcols = c("crude_bbl", "gasoline", "diesel", "jet")]
    tot[, .(region, coef = ((crude_bbl * ei_crude) - (gasoline * ei_gasoline) - (diesel * ei_diesel) - (jet * ei_jet)) / crude_bbl)]
  }
  alphas <- data.table::rbindlist(list(
    get_alpha(cw_old)[, alpha_years := paste0("Submitted (all weeks ", paste(format(range(cw_old$date), "%Y-%m"), collapse = " to "), ")")],
    get_alpha(cw[year %in% 2015:2019])[, alpha_years := "2015-2019"],
    get_alpha(cw[year %in% 2020:2024])[, alpha_years := "2020-2024"]
  ))

  cw <- cw[year %in% get_fw_complete_years(cw)]
  annual <- cw[, lapply(.SD, sum, na.rm = TRUE),
    by = .(year, region),
    .SDcols = c("crude_bbl", "gasoline", "diesel", "jet")
  ]
  annual <- merge(annual, alphas, by = "region", allow.cartesian = TRUE)
  annual[, implied_crude_bbl := (gasoline * ei_gasoline + diesel * ei_diesel + jet * ei_jet) / (ei_crude - coef)]
  annual[, pct_diff := 100 * (implied_crude_bbl / crude_bbl - 1)]
  annual[, alpha_years := factor(alpha_years, levels = unique(alphas$alpha_years))]
  data.table::setorder(annual, alpha_years, region, year)
  annual[]
}

# plot: reported vs implied crude input (one line per alpha), North, South and statewide
plot_fw_alpha_implied_crude <- function(fw_alpha_implied_crude) {
  d <- data.table::copy(fw_alpha_implied_crude)
  state <- d[, .(crude_bbl = sum(crude_bbl), implied_crude_bbl = sum(implied_crude_bbl)), by = .(year, alpha_years)]
  state[, region := "Statewide"]
  cols <- c("year", "region", "alpha_years", "crude_bbl", "implied_crude_bbl")
  d <- rbind(d[, ..cols], state[, ..cols])
  d[, region := factor(region, levels = c("North", "South", "Statewide"))]
  reported <- unique(d[, .(year, region, crude_bbl)])

  alpha <- unique(fw_alpha_implied_crude[, .(alpha_years, region, coef)])
  alpha_text <- alpha[, .(txt = paste0(alpha_years[1], ": ", paste0(region, " ", sprintf("%.3f", coef), collapse = ", "))), by = alpha_years]$txt
  line_cols <- stats::setNames(c("black", "#0072B2", "#D55E00"), levels(d$alpha_years))

  ggplot2::ggplot() +
    ggplot2::geom_col(data = reported, ggplot2::aes(x = year, y = crude_bbl / 1e6, fill = "Reported crude input"), width = 0.8) +
    # submitted drawn thicker and 2015-2019 dashed: the two nearly coincide
    ggplot2::geom_line(data = d, ggplot2::aes(x = year, y = implied_crude_bbl / 1e6, color = alpha_years, linetype = alpha_years, linewidth = alpha_years)) +
    ggplot2::geom_point(data = d, ggplot2::aes(x = year, y = implied_crude_bbl / 1e6, color = alpha_years), size = 1.1) +
    ggplot2::facet_wrap(~region, nrow = 1) +
    ggplot2::scale_x_continuous(breaks = seq(2014, max(d$year), 2)) +
    ggplot2::scale_y_continuous(labels = scales::comma, expand = ggplot2::expansion(mult = c(0, 0.05))) +
    ggplot2::scale_fill_manual(values = c("Reported crude input" = "grey75")) +
    ggplot2::scale_color_manual(values = line_cols) +
    ggplot2::scale_linetype_manual(values = stats::setNames(c("solid", "22", "solid"), names(line_cols))) +
    ggplot2::scale_linewidth_manual(values = stats::setNames(c(1.4, 0.7, 0.7), names(line_cols))) +
    ggplot2::labs(
      title = "Crude oil input to California refineries: reported vs implied by refinery production",
      subtitle = paste0(
        "Lines: implied crude = (gasoline x ei_gasoline + diesel x ei_diesel + jet x ei_jet) / (ei_crude - alpha),\n",
        "the equation the model uses to convert fuel volumes to crude, with alpha estimated from different years."
      ),
      x = NULL,
      y = "Million barrels per year",
      fill = NULL,
      color = "alpha estimated from:",
      linetype = "alpha estimated from:",
      linewidth = "alpha estimated from:",
      caption = paste0(
        "Source: CEC Weekly Fuels Watch (WFW_Data_Web_ADA.xlsx): Refinery Input (crude oil) and Refinery Production ",
        "(motor gasoline, reformulated x 0.9; distillates; jet fuel), complete calendar years only.\n",
        "alpha by cluster (", paste(alpha_text, collapse = "; "), ").\n",
        "Submitted = the alpha behind the submitted results (old Fuel Watch file); the SI describes alpha as estimated from 2015-2019. Statewide = North + South."
      )
    ) +
    theme_line +
    ggplot2::theme(
      legend.position = "bottom",
      legend.box = "vertical",
      plot.caption = ggplot2::element_text(hjust = 0)
    )
}

# Reference crude input (historical CUF x operating capacity) vs reported ----------
# The Reference (Historic Production) fixes each cluster's crude input at its
# historical CUF (ave_region_cdu: average crude input over historic_production_years
# / capacity table) times that year's operating crude capacity (module.R). This
# compares that with reported Fuel Watch crude input (fw_annual_crude_input).
get_reference_crude_check <- function(ave_region_cdu, dt_refcap, dt_renref, fw_annual_crude_input, historic_production_years) {
  cap <- get_operating_capacity_by_year(dt_refcap, dt_renref, sort(unique(fw_annual_crude_input$year)))
  out <- merge(cap, ave_region_cdu[, .(region, cuf = ave_hist_cdu)], by = "region")
  out[, reference_crude_bbl := cuf * barrels_per_year]
  out <- merge(out, fw_annual_crude_input, by = c("year", "region"))
  out[, pct_diff := 100 * (reference_crude_bbl / crude_bbl - 1)]
  out[, cuf_years := avg_years_label(historic_production_years)]
  data.table::setorder(out, region, year)
  out[]
}

# plot: reported crude input (bars), Reference crude (line), operating capacity (dashed)
plot_reference_crude_check <- function(reference_crude_check) {
  d <- data.table::copy(reference_crude_check)
  state <- d[, .(crude_bbl = sum(crude_bbl), reference_crude_bbl = sum(reference_crude_bbl), barrels_per_year = sum(barrels_per_year)), by = year]
  state[, region := "Statewide"]
  cols <- c("year", "region", "crude_bbl", "reference_crude_bbl", "barrels_per_year")
  d <- rbind(d[, ..cols], state[, ..cols])
  d[, region := factor(region, levels = c("North", "South", "Statewide"))]
  cuf <- unique(reference_crude_check[, .(region, cuf)])
  cuf_text <- paste0(cuf$region, " ", sprintf("%.3f", cuf$cuf), collapse = ", ")
  ref_lab <- paste0("Reference crude input (", unique(reference_crude_check$cuf_years), " CUF x operating capacity)")
  cap_lab <- "Operating crude capacity (model)"

  ggplot2::ggplot(d, ggplot2::aes(x = year)) +
    ggplot2::geom_col(ggplot2::aes(y = crude_bbl / 1e6, fill = "Reported crude input"), width = 0.8) +
    ggplot2::geom_line(ggplot2::aes(y = barrels_per_year / 1e6, color = cap_lab, linetype = cap_lab), linewidth = 0.6) +
    ggplot2::geom_line(ggplot2::aes(y = reference_crude_bbl / 1e6, color = ref_lab, linetype = ref_lab), linewidth = 0.8) +
    ggplot2::geom_point(ggplot2::aes(y = reference_crude_bbl / 1e6, color = ref_lab), size = 1.3) +
    ggplot2::facet_wrap(~region, nrow = 1) +
    ggplot2::scale_x_continuous(breaks = seq(2014, max(d$year), 2)) +
    ggplot2::scale_y_continuous(labels = scales::comma, limits = c(0, NA), expand = ggplot2::expansion(mult = c(0, 0.05))) +
    ggplot2::scale_fill_manual(values = c("Reported crude input" = "grey75")) +
    ggplot2::scale_color_manual(values = stats::setNames(c("black", "grey40"), c(ref_lab, cap_lab)), breaks = c(ref_lab, cap_lab)) +
    ggplot2::scale_linetype_manual(values = stats::setNames(c("solid", "22"), c(ref_lab, cap_lab)), breaks = c(ref_lab, cap_lab)) +
    ggplot2::labs(
      title = "Reference crude input (historical CUF x operating capacity) vs reported crude input",
      subtitle = paste0(
        "The Reference (Historic Production) fixes each cluster's capacity utilization factor (CUF) at its historical average\n",
        "and applies it to the crude capacity operating in each year."
      ),
      x = NULL,
      y = "Million barrels per year",
      fill = NULL,
      color = NULL,
      linetype = NULL,
      caption = paste0(
        "CUF = average crude input over ", unique(reference_crude_check$cuf_years), " / capacity in the refinery capacity table (as in the model): ", cuf_text, ".\n",
        "Operating capacity: refinery capacity table minus converted capacity from each conversion's year, Santa Maria removed from 2023 (as in the model).\n",
        "Outages and closures not in the capacity tables are not reflected. Reported crude input: CEC Weekly Fuels Watch, Refinery Input, crude oil, complete years. Statewide = North + South."
      )
    ) +
    theme_line +
    ggplot2::theme(
      legend.position = "bottom",
      legend.box = "horizontal",
      legend.spacing.x = ggplot2::unit(0.4, "cm"),
      plot.caption = ggplot2::element_text(hjust = 0)
    ) +
    ggplot2::guides(fill = ggplot2::guide_legend(order = 2), color = ggplot2::guide_legend(order = 1), linetype = ggplot2::guide_legend(order = 1))
}
