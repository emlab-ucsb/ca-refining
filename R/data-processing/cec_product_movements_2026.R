# CEC refined product imports and exports, 2007-2025 (ERL revision)
# ------------------------------------------------------------------------------
# Input: CEC "2026.11.11 Public_Consolidated_Imports_Exports.xlsx". Monthly
# volumes (thousand barrels) by cluster (NC = north, SC = south) and movement
# type, Jan 2007 - Dec 2025. Exports are negative numbers in the file.
# Replaces (later) R/data-processing/finished_products_movements.R, which reads
# the older Finished_Products_Movements.xlsx (2007-2019); both run side by side
# for now.
#
# Sheets used (fuel labels used in the outputs):
#   Gasoline Data     "Gasoline & Blendstocks"           -> gasoline
#   Diesel Data       "Diesel, Biodiesel, Renewable Diesel" -> diesel_total
#   Diesel Breakdown  "Diesel" / "Renewable Diesel" / "Bio-Diesel"
#                                                         -> diesel / renewable_diesel / biodiesel
#   Jet Fuel Data     "Jet Fuel"                          -> jet
# The "Gasoline Breakdown" sheet (gasoline vs blendstocks) is not used.

# movement codes in the file -> flow kept in the outputs. Foreign and interstate
# movements are combined: imports into California and exports out of California.
# North-south transfers stay within California and are dropped.
cec_movement_codes <- data.table::data.table(
  code = c("FI", "DI", "FE", "DE", "NS", "SN"),
  movement = c(
    "foreign import", "interstate import", "foreign export", "interstate export",
    "north to south", "south to north"
  ),
  flow = c("import", "import", "export", "export", "transfer", "transfer")
)

# fuel label for each product block (sheet + product name in the file)
cec_movement_products <- data.table::data.table(
  sheet = c("Gasoline Data", "Diesel Data", "Diesel Breakdown", "Diesel Breakdown", "Diesel Breakdown", "Jet Fuel Data"),
  product = c(
    "Gasoline & Blendstocks", "Diesel, Biodiesel, Renewable Diesel",
    "Diesel", "Renewable Diesel", "Bio-Diesel", "Jet Fuel"
  ),
  fuel = c("gasoline", "diesel_total", "diesel", "renewable_diesel", "biodiesel", "jet")
)

# read: one sheet -> monthly long table ----------------------------------------
# Each sheet has one or more blocks: a "Product: ..." row, a "Source: ..." row
# whose columns 3+ hold the month (Excel date numbers or "Mon-YY" text), then
# one row per cluster x movement (label in column 1, code in column 2).
read_cec_movements_sheet <- function(file, sheet) {
  x <- data.table::as.data.table(
    readxl::read_excel(file, sheet = sheet, col_names = FALSE, col_types = "text", .name_repair = "minimal")
  )
  data.table::setnames(x, paste0("c", seq_len(ncol(x))))

  # find the product blocks
  product_rows <- which(grepl("^Product:", x$c1))
  block_end <- c(product_rows[-1] - 1, nrow(x))

  data.table::rbindlist(lapply(seq_along(product_rows), function(b) {
    p <- product_rows[b]
    product <- trimws(sub("^Product:", "", x$c1[p]))

    # month header on the "Source:" row: Excel date numbers or "Mon-YY" text
    hdr <- unlist(x[p + 1, -(1:2)])
    month <- dplyr::if_else(
      grepl("^[0-9]+$", hdr),
      as.Date(suppressWarnings(as.numeric(hdr)), origin = "1899-12-30"),
      as.Date(paste0("01-", hdr), format = "%d-%b-%y")
    )
    stopifnot(!anyNA(month))

    # data rows of this block (rows with a movement code)
    rows <- x[(p + 2):block_end[b]][!is.na(c2)]
    long <- data.table::melt(
      rows,
      id.vars = c("c1", "c2"),
      variable.name = "col",
      value.name = "thous_bbl",
      variable.factor = FALSE
    )
    long[, month := month[match(col, names(x)[-(1:2)])]]
    long[, .(
      sheet = sheet,
      product = product,
      label = c1,
      code = c2,
      month,
      thous_bbl = as.numeric(thous_bbl)
    )]
  }))
}

# read the sheets used -> monthly long table (input to the annual target)
read_cec_movements_2026 <- function(file) {
  dt <- data.table::rbindlist(lapply(
    unique(cec_movement_products$sheet),
    function(s) read_cec_movements_sheet(file, s)
  ))

  # keep the product blocks used and label fuels
  dt <- merge(dt, cec_movement_products, by = c("sheet", "product"))
  stopifnot(identical(sort(unique(dt$fuel)), sort(cec_movement_products$fuel)))

  # every movement code must be in the lookup table
  stopifnot(all(dt$code %chin% cec_movement_codes$code))
  dt <- merge(dt, cec_movement_codes, by = "code")

  # cluster from the row label (NC / SC); transfers have no single cluster
  dt[, cluster := dplyr::case_when(
    grepl("^NC ", label) ~ "north",
    grepl("^SC ", label) ~ "south",
    TRUE ~ NA_character_
  )]
  stopifnot(dt[flow != "transfer", !anyNA(cluster)])

  dt[, .(fuel, cluster, code, movement, flow, month, thous_bbl)]
}

# process: annual imports and exports by cluster and fuel ------------------------
# Drops north-south transfers, sums months to calendar years, and reports exports
# as positive volumes (the file stores them as negative numbers).
get_annual_cec_movements <- function(raw_cec_movements) {
  dt <- data.table::copy(raw_cec_movements)

  # drop movements within California
  dt <- dt[flow != "transfer"]

  # complete calendar years only (every month present for every row)
  dt[, year := as.integer(format(month, "%Y"))]

  # diesel_total ("Diesel Data" sheet) should match diesel + renewable diesel +
  # biodiesel ("Diesel Breakdown" sheet). In the 2026.11.11 file a few months
  # differ (23 of 2,280 month x cluster x code rows, by up to 30 thousand
  # barrels, some offsetting between clusters); annual statewide totals agree
  # within 0.14%. Diesel_total is kept as given in the file. Stop if annual
  # statewide totals differ by more than 0.5%.
  chk <- data.table::dcast(
    dt[fuel %like% "diesel", .(v = sum(thous_bbl, na.rm = TRUE)), by = .(fuel, flow, year)],
    flow + year ~ fuel,
    value.var = "v"
  )
  chk[, pct_diff := 100 * abs(diesel_total / (diesel + renewable_diesel + biodiesel) - 1)]
  stopifnot(chk[, all(pct_diff < 0.5)])
  message(
    "CEC movements: diesel total vs breakdown, max annual statewide difference ",
    round(max(chk$pct_diff), 2), "%"
  )
  n_months <- dt[, .(n = data.table::uniqueN(month)), by = year]
  stopifnot(n_months[, all(n == 12)])

  # annual totals; exports flipped to positive volumes
  annual <- dt[,
    .(volume_bbl = sum(thous_bbl, na.rm = TRUE) * 1e3),
    by = .(year, fuel, cluster, flow)
  ]
  annual[flow == "export", volume_bbl := -volume_bbl]

  data.table::setorder(annual, fuel, flow, cluster, year)
  annual[]
}

# plot: annual imports and exports by fuel and cluster ----------------------------
plot_annual_cec_movements <- function(cec_movements_annual) {
  d <- data.table::copy(cec_movements_annual)
  fuel_labels <- c(
    gasoline = "Gasoline &\nblendstocks",
    diesel_total = "Diesel total",
    diesel = "Diesel",
    renewable_diesel = "Renewable\ndiesel",
    biodiesel = "Biodiesel",
    jet = "Jet fuel"
  )
  d[, fuel := factor(fuel_labels[fuel], levels = fuel_labels)]
  d[, flow := factor(dplyr::if_else(flow == "import", "Imports", "Exports"), levels = c("Imports", "Exports"))]
  d[, cluster := factor(stringr::str_to_title(cluster), levels = c("North", "South"))]

  ggplot2::ggplot(d, ggplot2::aes(x = year, y = volume_bbl / 1e6, fill = cluster)) +
    ggplot2::geom_col(width = 0.8) +
    ggplot2::facet_grid(fuel ~ flow, scales = "free_y") +
    ggplot2::scale_x_continuous(breaks = seq(2008, 2024, 4)) +
    ggplot2::scale_y_continuous(labels = scales::comma) +
    ggplot2::scale_fill_manual(values = c("North" = "#366BA1", "South" = "#D3756B")) +
    ggplot2::labs(
      title = "California refined product imports and exports (CEC)",
      subtitle = "Foreign + interstate movements; north-south transfers excluded. Diesel total = diesel + renewable diesel + biodiesel.",
      x = NULL,
      y = "Million barrels per year",
      fill = "Cluster",
      caption = "Source: CEC, 2026.11.11 Public_Consolidated_Imports_Exports (marine and pipeline; diesel also rail)."
    ) +
    theme_line +
    ggplot2::theme(
      legend.position = "bottom",
      plot.caption = ggplot2::element_text(hjust = 0),
      strip.text.y = ggplot2::element_text(angle = 0)
    )
}
