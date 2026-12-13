# CDTFA taxable gasoline and diesel gallons, 2017-2025
# ------------------------------------------------------------------------------
# Historical in-state sales used to check the CEC 2025 IEPR demand projections
# and the production + imports - exports balance.
#
# Inputs: CDTFA "Fuel Taxes Statistics & Reports" 10-year reports
# (https://www.cdtfa.ca.gov/taxes-and-fees/spftrpts.htm):
#   MVF-10-Year-Report.xlsx     Net Taxable Gasoline Gallons (Including Aviation Gasoline)
#   Diesel-10-Year-Report.xlsx  Taxable Diesel Gallons, Net of Refunds
# Each report has monthly values and a calendar-year "Total" row, in two blocks
# of five years (2017-2021, 2022-2026). Partial years (2026) are dropped.
#
# Notes on what the series cover:
#   - Gasoline is finished gasoline (includes ethanol) and aviation gasoline.
#     Not adjusted to CARBOB: apply the same x 0.9 factor used for the demand
#     projections wherever CDTFA gasoline is compared with refinery supply.
#   - Taxable diesel excludes dyed diesel: CDTFA describes dyed diesel as diesel
#     "considered destined for nontaxable, off-highway uses", and its sales are
#     exempt from the diesel excise tax
#     (https://cdtfa.ca.gov/taxes-and-fees/fuel-tax-and-fee-guides/diesel-fuel-and-motor-vehicle-fuel-tax/industry-topics.htm).
#     That is not the same as excluding all off-road diesel.
# Values are in gallons; no conversion to GGE here.

# read: calendar-year totals from one CDTFA 10-year report ------------------------
read_cdtfa_annual <- function(file, fuel) {
  x <- data.table::as.data.table(
    readxl::read_excel(file, sheet = 1, col_names = FALSE, col_types = "text", .name_repair = "minimal")
  )
  data.table::setnames(x, paste0("c", seq_len(ncol(x))))
  first <- toupper(trimws(x$c1))

  # one block per "Period" header row; years across the columns (e.g. "2017(2)")
  hdr_rows <- which(first == "PERIOD")
  annual <- data.table::rbindlist(lapply(hdr_rows, function(h) {
    years <- as.integer(sub("\\(.*$", "", unlist(x[h, -1])))
    months <- x[(h + 1):(h + 12)]
    stopifnot(toupper(months$c1[1]) == "JANUARY", toupper(months$c1[12]) == "DECEMBER")
    total_row <- h + which(first[(h + 1):length(first)] == "TOTAL")[1]

    data.table::rbindlist(lapply(seq_along(years), function(j) {
      m <- as.numeric(months[[j + 1]])
      data.table::data.table(
        year = years[j],
        n_months = sum(!is.na(m)),
        month_sum = sum(m, na.rm = TRUE),
        gallons = as.numeric(x[[j + 1]][total_row])
      )
    }))
  }))

  # keep complete calendar years; the "Total" row should equal the sum of months
  annual <- annual[n_months == 12]
  stopifnot(annual[, all(abs(gallons / month_sum - 1) < 1e-6)])

  annual[, fuel := fuel]
  annual[, .(year, fuel, gallons)]
}

# combine gasoline and diesel -----------------------------------------------------
get_cdtfa_annual <- function(raw_cdtfa_gasoline, raw_cdtfa_diesel) {
  dt <- data.table::rbindlist(list(raw_cdtfa_gasoline, raw_cdtfa_diesel))
  stopifnot(dt[, .N, by = .(year, fuel)][, all(N == 1)])
  data.table::setorder(dt, fuel, year)
  dt[]
}

# plot: annual taxable gallons ------------------------------------------------------
plot_cdtfa_annual <- function(cdtfa_annual) {
  d <- data.table::copy(cdtfa_annual)
  d[, fuel := factor(
    dplyr::if_else(fuel == "gasoline", "Gasoline (incl. aviation gasoline)", "Diesel (taxable; excludes dyed diesel)"),
    levels = c("Gasoline (incl. aviation gasoline)", "Diesel (taxable; excludes dyed diesel)")
  )]

  ggplot2::ggplot(d, ggplot2::aes(x = year, y = gallons / 1e9)) +
    ggplot2::geom_line(linewidth = 0.8, color = "#366BA1") +
    ggplot2::geom_point(size = 1.5, color = "#366BA1") +
    ggplot2::facet_wrap(~fuel, scales = "free_y") +
    ggplot2::scale_x_continuous(breaks = seq(2017, 2025, 2)) +
    ggplot2::scale_y_continuous(limits = c(0, NA)) +
    ggplot2::labs(
      title = "California taxable fuel sales (CDTFA)",
      x = NULL,
      y = "Billion gallons per year",
      caption = "Source: CDTFA Fuel Taxes Statistics & Reports, 10-year reports (calendar-year totals)."
    ) +
    theme_line +
    ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0))
}
