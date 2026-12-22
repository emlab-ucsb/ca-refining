# CEC refined product imports and exports, 2007-2025
# ------------------------------------------------------------------------------
# Input: CEC "2026.11.11 Public_Consolidated_Imports_Exports.xlsx". Monthly
# volumes (thousand barrels) by cluster (NC = north, SC = south) and movement
# type, Jan 2007 - Dec 2025. Exports are negative numbers in the file.
# Updates R/data-processing/finished_products_movements.R, which reads the older
# Finished_Products_Movements.xlsx (2007-2019); both run side by side for now.
# get_finished_products_movements_2026() returns a table in the same format as
# that script's output (dt_fpm), so it can replace it later.
#
# Sheets used and fuel labels (fuel = "gasoline", "diesel", "jet" as in dt_fpm;
# the diesel breakdown is extra):
#   Gasoline Data     "Gasoline & Blendstocks"              -> gasoline
#   Diesel Data       "Diesel, Biodiesel, Renewable Diesel" -> diesel
#   Diesel Breakdown  "Diesel"                              -> diesel_excl_rd_biodiesel
#                     "Renewable Diesel"                    -> renewable_diesel
#                     "Bio-Diesel"                          -> biodiesel
#   Jet Fuel Data     "Jet Fuel"                            -> jet
# The "Gasoline Breakdown" sheet (gasoline vs blendstocks) is not used.
#
# Differences from the older file (and so from dt_fpm):
#   - Marine, pipeline (and for diesel, rail) movements are combined in each row,
#     so source is "marine_and_pipeline" or "marine_pipeline_and_rail". The older
#     file listed marine rows and pipeline exports (code PE) separately; pipeline
#     exports are now inside interstate exports (DE).
#   - The new file repeats the transfers as negative "Inverse ..." rows; these are
#     dropped (after checking they are exact negatives), as dt_fpm has no such rows.

# movement codes in the file -> movement_type labels used in dt_fpm
cec_movement_codes <- data.table::data.table(
  code = c("FI", "DI", "FE", "DE", "NS", "SN"),
  movement_type = c(
    "foreign_import", "domestic_import", "foreign_export", "domestic_export",
    "north_to_south", "south_to_north"
  )
)

# fuel label for each product block (sheet + product name in the file)
cec_movement_products <- data.table::data.table(
  sheet = c("Gasoline Data", "Diesel Data", "Diesel Breakdown", "Diesel Breakdown", "Diesel Breakdown", "Jet Fuel Data"),
  product = c(
    "Gasoline & Blendstocks", "Diesel, Biodiesel, Renewable Diesel",
    "Diesel", "Renewable Diesel", "Bio-Diesel", "Jet Fuel"
  ),
  fuel = c("gasoline", "diesel", "diesel_excl_rd_biodiesel", "renewable_diesel", "biodiesel", "jet")
)

# read: one sheet -> long table ----------------------------------------------------
# Each sheet has one or more blocks: a "Product: ..." row, a "Source: ..." row
# whose columns 3+ hold the month (Excel date numbers or "Mon-YY" text), then one
# row per movement (label in column 1, code in column 2).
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

    # month header on the "Source:" row: Excel date numbers or "Mon-YY" text
    hdr <- unlist(x[p + 1, -(1:2)])
    month <- dplyr::if_else(
      grepl("^[0-9]+$", hdr),
      as.Date(suppressWarnings(as.numeric(hdr)), origin = "1899-12-30"),
      as.Date(paste0("01-", hdr), format = "%d-%b-%y")
    )
    stopifnot(!anyNA(month))

    # data rows of this block (rows with a movement code), wide -> long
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
      product = trimws(sub("^Product:", "", x$c1[p])),
      source_text = trimws(sub("^Source:", "", x$c1[p + 1])),
      movement = c1,
      code = c2,
      month,
      thous_bbl = as.numeric(thous_bbl)
    )]
  }))
}

# read the sheets used (input to get_finished_products_movements_2026)
read_cec_movements_2026 <- function(file) {
  data.table::rbindlist(lapply(
    unique(cec_movement_products$sheet),
    function(s) read_cec_movements_sheet(file, s)
  ))
}

# process: monthly table in the dt_fpm format --------------------------------------
# Columns as in dt_fpm: movement, code, source, movement_type, location, date,
# thous_bbl, fuel. thous_bbl keeps the file's signs (exports negative).
get_finished_products_movements_2026 <- function(raw_cec_movements_2026) {
  dt <- data.table::copy(raw_cec_movements_2026)

  # keep the product blocks used and label fuels
  dt <- merge(dt, cec_movement_products, by = c("sheet", "product"))
  stopifnot(identical(sort(unique(dt$fuel)), sort(cec_movement_products$fuel)))

  # drop the "Inverse ..." transfer rows after checking they mirror the transfers
  inv <- dt[grepl("^Inverse ", movement)]
  inv[, movement := sub("^Inverse ", "", movement)]
  chk <- merge(
    dt[!grepl("^Inverse ", movement) & code %chin% c("NS", "SN")],
    inv[, .(fuel, movement, code, month, inv_bbl = thous_bbl)],
    by = c("fuel", "movement", "code", "month")
  )
  stopifnot(nrow(chk) == nrow(inv), chk[, all(abs(thous_bbl + inv_bbl) < 1e-9)])
  dt <- dt[!grepl("^Inverse ", movement)]

  # movement type from the code (every code must be in the lookup table)
  stopifnot(all(dt$code %chin% cec_movement_codes$code))
  dt <- merge(dt, cec_movement_codes, by = "code")

  # source: marine and pipeline (and rail for diesel), from the "Source:" row
  dt[, source := dplyr::case_when(
    source_text == "Marine and Pipeline" ~ "marine_and_pipeline",
    source_text == "Marine, Pipeline, Rail" ~ "marine_pipeline_and_rail",
    TRUE ~ NA_character_
  )]
  stopifnot(!anyNA(dt$source))

  # location from the row label (NC / SC); transfers are "both", as in dt_fpm
  dt[, location := dplyr::case_when(
    grepl("^NC ", movement) ~ "north",
    grepl("^SC ", movement) ~ "south",
    code %chin% c("NS", "SN") ~ "both",
    TRUE ~ NA_character_
  )]
  stopifnot(!anyNA(dt$location))

  # date as a "YYYY-MM-DD" factor, as in dt_fpm
  dt[, date := factor(format(month, "%Y-%m-%d"), levels = format(sort(unique(month)), "%Y-%m-%d"))]

  dt <- dt[, .(movement, code, source, movement_type, location, date, thous_bbl, fuel)]
  data.table::setorder(dt, fuel, date, location, code)
  dt[]
}

# process: annual imports and exports by cluster and fuel ------------------------
# Imports = foreign + domestic imports; exports = foreign + domestic exports
# (reported as positive volumes). North-south transfers are dropped.
get_annual_cec_movements <- function(dt_fpm_2026) {
  dt <- data.table::copy(dt_fpm_2026)
  dt <- dt[!code %chin% c("NS", "SN")]
  dt[, flow := dplyr::if_else(code %chin% c("FI", "DI"), "import", "export")]
  dt[, year := as.integer(substr(as.character(date), 1, 4))]

  # complete calendar years only
  n_months <- dt[, .(n = data.table::uniqueN(date)), by = year]
  stopifnot(n_months[, all(n == 12)])

  # diesel ("Diesel Data" sheet) should match diesel_excl_rd_biodiesel +
  # renewable_diesel + biodiesel ("Diesel Breakdown" sheet). In the 2026.11.11
  # file a few months differ (23 of 2,280 month x cluster x code rows, by up to
  # 30 thousand barrels, some offsetting between clusters); annual statewide
  # totals agree within 0.14%. Diesel is kept as given in the file. Stop if annual
  # statewide totals differ by more than 0.5%.
  chk <- data.table::dcast(
    dt[fuel %like% "diesel", .(v = sum(thous_bbl, na.rm = TRUE)), by = .(fuel, flow, year)],
    flow + year ~ fuel,
    value.var = "v"
  )
  chk[, pct_diff := 100 * abs(diesel / (diesel_excl_rd_biodiesel + renewable_diesel + biodiesel) - 1)]
  stopifnot(chk[, all(pct_diff < 0.5)])
  message(
    "CEC movements: diesel total vs breakdown, max annual statewide difference ",
    round(max(chk$pct_diff), 2), "%"
  )

  # annual totals in barrels; exports flipped to positive volumes
  annual <- dt[,
    .(volume_bbl = sum(thous_bbl, na.rm = TRUE) * 1e3),
    by = .(year, fuel, cluster = location, flow)
  ]
  annual[flow == "export", volume_bbl := -volume_bbl]

  data.table::setorder(annual, fuel, flow, cluster, year)
  annual[]
}

# process: annual statewide imports, exports, and net imports ----------------------
# Sums the north and south clusters. Net imports = imports - exports (positive:
# California brought in more than it shipped out of state).
get_state_cec_movements <- function(cec_movements_annual) {
  state <- cec_movements_annual[,
    .(volume_bbl = sum(volume_bbl)),
    by = .(year, fuel, flow)
  ]
  stopifnot(state[, .N, by = .(year, fuel)][, all(N == 2)])

  # net imports from the import and export rows
  net <- data.table::dcast(state, year + fuel ~ flow, value.var = "volume_bbl")
  net <- net[, .(year, fuel, flow = "net_import", volume_bbl = import - export)]

  state <- data.table::rbindlist(list(state, net), use.names = TRUE)
  state[, flow := factor(flow, levels = c("import", "export", "net_import"))]
  data.table::setorder(state, fuel, flow, year)
  state[, flow := as.character(flow)]
  state[]
}

# fuel labels used in the figures
cec_movement_fuel_labels <- c(
  gasoline = "Gasoline & blendstocks",
  diesel = "Diesel total",
  diesel_excl_rd_biodiesel = "Diesel excl. RD & biodiesel",
  renewable_diesel = "Renewable diesel",
  biodiesel = "Biodiesel",
  jet = "Jet fuel"
)

# plot: annual imports and exports by fuel and cluster ----------------------------
# Diverging bars: imports above zero, exports below zero (sign flipped for the
# plot only; the table stores exports as positive volumes), stacked by cluster.
plot_annual_cec_movements <- function(cec_movements_annual) {
  d <- data.table::copy(cec_movements_annual)
  d[flow == "export", volume_bbl := -volume_bbl]
  # panel order: column 1 = gasoline, diesel total, jet; column 2 = diesel breakdown
  fuel_order <- c("gasoline", "diesel", "jet", "diesel_excl_rd_biodiesel", "renewable_diesel", "biodiesel")
  d[, fuel := factor(cec_movement_fuel_labels[fuel], levels = cec_movement_fuel_labels[fuel_order])]
  d[, cluster := factor(stringr::str_to_title(cluster), levels = c("North", "South"))]

  ggplot2::ggplot(d, ggplot2::aes(x = year, y = volume_bbl / 1e6, fill = cluster)) +
    ggplot2::geom_col(width = 0.8) +
    ggplot2::geom_hline(yintercept = 0, color = "grey20", linewidth = 0.3) +
    ggplot2::facet_wrap(~fuel, ncol = 2, dir = "v", scales = "free_y") +
    ggplot2::scale_x_continuous(breaks = seq(2008, 2024, 4)) +
    ggplot2::scale_y_continuous(labels = scales::comma) +
    # cluster colors differ from the import/export colors in the statewide figure
    ggplot2::scale_fill_manual(values = c("North" = "#3B8C7E", "South" = "#E0A458")) +
    ggplot2::labs(
      title = "California refined product imports and exports by cluster (CEC)",
      subtitle = paste(
        "Above zero: imports; below zero: exports. Foreign + interstate movements; north-south transfers excluded.",
        "Diesel total = diesel + renewable diesel (RD) + biodiesel.",
        sep = "\n"
      ),
      x = NULL,
      y = "Million barrels per year",
      fill = "Cluster",
      caption = "Source: CEC, 2026.11.11 Public_Consolidated_Imports_Exports (marine and pipeline; diesel also rail)."
    ) +
    theme_line +
    ggplot2::theme(
      legend.position = "bottom",
      plot.caption = ggplot2::element_text(hjust = 0)
    )
}

# plot: annual statewide imports, exports, and net imports by fuel -----------------
# Diverging bars: imports above zero, exports below zero (sign flipped for the
# plot only; the table stores exports as positive volumes). The line is net
# imports = imports - exports, so it sits where the two bars net out.
plot_state_cec_movements <- function(cec_movements_state) {
  d <- data.table::copy(cec_movements_state)
  d[flow == "export", volume_bbl := -volume_bbl]
  d[, fuel := factor(cec_movement_fuel_labels[fuel], levels = cec_movement_fuel_labels)]
  bars <- d[flow != "net_import"]
  bars[, flow := factor(dplyr::if_else(flow == "import", "Imports", "Exports"), levels = c("Imports", "Exports"))]
  net <- d[flow == "net_import"]

  ggplot2::ggplot() +
    ggplot2::geom_col(
      data = bars,
      ggplot2::aes(x = year, y = volume_bbl / 1e6, fill = flow),
      width = 0.8
    ) +
    ggplot2::geom_hline(yintercept = 0, color = "grey20", linewidth = 0.3) +
    ggplot2::geom_line(
      data = net,
      ggplot2::aes(x = year, y = volume_bbl / 1e6, linetype = "Net imports (above zero = net importer)"),
      linewidth = 0.8,
      color = "black"
    ) +
    ggplot2::geom_point(data = net, ggplot2::aes(x = year, y = volume_bbl / 1e6), size = 1, color = "black") +
    ggplot2::facet_wrap(~fuel, ncol = 2, scales = "free_y") +
    ggplot2::scale_x_continuous(breaks = seq(2008, 2024, 4)) +
    ggplot2::scale_y_continuous(labels = scales::comma) +
    ggplot2::scale_fill_manual(values = c("Imports" = "#366BA1", "Exports" = "#D3756B")) +
    ggplot2::scale_linetype_manual(values = c("Net imports (above zero = net importer)" = "solid")) +
    ggplot2::labs(
      title = "California refined product imports and exports, statewide (CEC)",
      subtitle = paste(
        "Above zero: imports; below zero: exports. Foreign + interstate movements, north + south clusters.",
        "Net imports = imports - exports. Diesel total = diesel + renewable diesel (RD) + biodiesel.",
        sep = "\n"
      ),
      x = NULL,
      y = "Million barrels per year",
      fill = NULL,
      linetype = NULL,
      caption = "Source: CEC, 2026.11.11 Public_Consolidated_Imports_Exports (marine and pipeline; diesel also rail)."
    ) +
    theme_line +
    ggplot2::theme(
      legend.position = "bottom",
      legend.key.width = ggplot2::unit(1.2, "cm"),
      plot.caption = ggplot2::element_text(hjust = 0)
    )
}

# process: annual flows into and out of each cluster, by movement type -------------
# Gasoline, diesel total, and jet only. Each cluster's flows (volumes reported as
# positive barrels):
#   in:  foreign imports (FI), interstate imports (DI), transfer in from the other
#        cluster (South to North for north; North to South for south)
#   out: foreign exports (FE), interstate exports (DE), transfer out to the other
#        cluster (North to South for north; South to North for south)
# In the file, exports are negative and both transfer rows (NS, SN) are positive.
get_annual_cec_cluster_movements <- function(dt_fpm_2026) {
  dt <- data.table::copy(dt_fpm_2026[fuel %chin% c("gasoline", "diesel", "jet")])
  dt[, year := as.integer(substr(as.character(date), 1, 4))]

  # complete calendar years only
  n_months <- dt[, .(n = data.table::uniqueN(date)), by = year]
  stopifnot(n_months[, all(n == 12)])

  # signs in the file: imports and transfers >= 0, exports <= 0
  stopifnot(
    dt[code %chin% c("FI", "DI", "NS", "SN"), all(thous_bbl >= 0, na.rm = TRUE)],
    dt[code %chin% c("FE", "DE"), all(thous_bbl <= 0, na.rm = TRUE)]
  )

  # each code -> cluster, direction, and movement type (each transfer row is an
  # outflow from one cluster and an inflow to the other)
  flow_map <- data.table::data.table(
    code = c("FI", "DI", "FE", "DE", "FI", "DI", "FE", "DE", "NS", "NS", "SN", "SN"),
    location = c("north", "north", "north", "north", "south", "south", "south", "south", "both", "both", "both", "both"),
    cluster = c("north", "north", "north", "north", "south", "south", "south", "south", "north", "south", "south", "north"),
    direction = c("in", "in", "out", "out", "in", "in", "out", "out", "out", "in", "out", "in"),
    movement_type = c(
      "foreign", "interstate", "foreign", "interstate", "foreign", "interstate", "foreign", "interstate",
      "other_cluster", "other_cluster", "other_cluster", "other_cluster"
    )
  )
  stopifnot(all(dt[, paste(code, location)] %chin% flow_map[, paste(code, location)]))
  dt <- merge(
    dt[, .(year, fuel, code, location, thous_bbl)],
    flow_map,
    by = c("code", "location"),
    allow.cartesian = TRUE
  )

  annual <- dt[,
    .(volume_bbl = abs(sum(thous_bbl, na.rm = TRUE)) * 1e3),
    by = .(year, fuel, cluster, direction, movement_type)
  ]
  stopifnot(annual[, .N, by = .(year, fuel, cluster)][, all(N == 6)])

  data.table::setorder(annual, fuel, cluster, direction, movement_type, year)
  annual[]
}

# process: annual net out-of-state exports by cluster ------------------------------
# Net out-of-state exports = (foreign + interstate exports) - (foreign + interstate
# imports); transfers between the clusters are excluded. Summed over the two
# clusters, this is net exports as calculate_annual_movements()
# (R/module/pre_module_prep.R) computes them.
get_cec_cluster_net_exports <- function(cec_movements_cluster) {
  d <- cec_movements_cluster[movement_type != "other_cluster"]
  d[,
    .(net_export_bbl = sum(data.table::fifelse(direction == "out", volume_bbl, -volume_bbl))),
    by = .(year, fuel, cluster)
  ]
}

# process: annual interstate exports by pipeline line (old file) and in total
# (new file) ---------------------------------------------------------------------
# Old file (dt_fpm, Finished_Products_Movements.xlsx, 2007-2019): pipeline export
# rows (code PE), one per line, and marine interstate exports (code DE). The new
# file (dt_fpm_2026, 2007-2025) reports pipeline exports inside interstate exports
# (DE), with no split by line. Gasoline, diesel total, and jet; volumes as
# positive barrels. movement is the row label as given in the file; series is the
# pipeline line name (label without the NC/SC prefix and the " Adjusted" suffix),
# "marine" for old-file DE, and "total" for new-file DE.
get_annual_cec_interstate_exports_by_line <- function(dt_fpm, dt_fpm_2026) {
  old <- data.table::copy(dt_fpm[code %chin% c("PE", "DE")])
  old[, movement := trimws(movement)]
  old[, `:=`(
    file = "old",
    series = data.table::fifelse(code == "PE", sub(" Adjusted$", "", sub("^(NC|SC) ", "", movement)), "marine")
  )]
  new <- data.table::copy(dt_fpm_2026[code == "DE" & fuel %chin% c("gasoline", "diesel", "jet")])
  new[, `:=`(file = "new", movement = trimws(movement), series = "total")]

  dt <- data.table::rbindlist(list(old, new), use.names = TRUE)
  dt[, year := as.integer(substr(as.character(date), 1, 4))]

  # complete calendar years only; exports are negative in both files
  n_months <- dt[, .(n = data.table::uniqueN(date)), by = .(file, year)]
  stopifnot(n_months[, all(n == 12)], dt[, all(thous_bbl <= 0, na.rm = TRUE)])

  annual <- dt[,
    .(volume_bbl = -sum(thous_bbl, na.rm = TRUE) * 1e3),
    by = .(file, year, fuel, cluster = location, code, movement, series)
  ]

  # old-file marine + pipeline vs new-file interstate exports, by cluster and fuel
  chk <- merge(
    annual[file == "old", .(old_bbl = sum(volume_bbl)), by = .(year, fuel, cluster)],
    annual[file == "new", .(new_bbl = sum(volume_bbl)), by = .(year, fuel, cluster)],
    by = c("year", "fuel", "cluster")
  )
  chk[, pct_diff := 100 * abs(new_bbl / old_bbl - 1)]
  chk <- chk[, .(max_pct_diff = round(max(pct_diff), 2)), by = year]
  message(
    "CEC interstate exports, old file (marine + pipeline) vs new file, max annual difference by cluster and fuel: ",
    paste0(chk$year, " ", chk$max_pct_diff, "%", collapse = ", ")
  )

  data.table::setorder(annual, file, fuel, cluster, series, year)
  annual[]
}

# fuel labels for the three fuels in the cluster, pipeline, and transfer figures
cec_movement_fuel_levels_3 <- cec_movement_fuel_labels[c("gasoline", "diesel", "jet")]

# plot: annual flows into and out of each cluster ----------------------------------
# Diverging stacked bars: flows into the cluster above zero, flows out below zero
# (sign flipped for the plot only). Line: net out-of-state exports of the cluster.
plot_cec_cluster_movements <- function(cec_movements_cluster) {
  d <- data.table::copy(cec_movements_cluster)
  net <- get_cec_cluster_net_exports(d)
  d[direction == "out", volume_bbl := -volume_bbl]
  type_labels <- c(
    foreign = "Foreign",
    interstate = "Interstate",
    other_cluster = "Transfer with the other cluster"
  )
  d[, movement_type := factor(type_labels[movement_type], levels = type_labels)]
  d[, fuel := factor(cec_movement_fuel_labels[fuel], levels = cec_movement_fuel_levels_3)]
  d[, cluster := factor(stringr::str_to_title(cluster), levels = c("North", "South"))]
  net[, fuel := factor(cec_movement_fuel_labels[fuel], levels = cec_movement_fuel_levels_3)]
  net[, cluster := factor(stringr::str_to_title(cluster), levels = c("North", "South"))]
  net_label <- "Net out-of-state exports = (foreign + interstate exports) - (foreign + interstate imports)"

  ggplot2::ggplot() +
    ggplot2::geom_col(
      data = d,
      ggplot2::aes(x = year, y = volume_bbl / 1e6, fill = movement_type),
      width = 0.8
    ) +
    ggplot2::geom_hline(yintercept = 0, color = "grey20", linewidth = 0.3) +
    ggplot2::geom_line(
      data = net,
      ggplot2::aes(x = year, y = net_export_bbl / 1e6, linetype = net_label),
      linewidth = 0.6,
      color = "black"
    ) +
    ggplot2::geom_point(data = net, ggplot2::aes(x = year, y = net_export_bbl / 1e6), size = 1, color = "black") +
    ggplot2::facet_grid(fuel ~ cluster, scales = "free_y") +
    ggplot2::scale_x_continuous(breaks = seq(2008, 2024, 4)) +
    ggplot2::scale_y_continuous(labels = scales::comma) +
    ggplot2::scale_fill_manual(
      values = c(
        "Foreign" = "#257de0",
        "Interstate" = "#f47230",
        "Transfer with the other cluster" = "#00b894"
      )
    ) +
    ggplot2::scale_linetype_manual(values = stats::setNames("solid", net_label)) +
    ggplot2::labs(
      title = "California refined product movements by cluster (CEC)",
      subtitle = paste(
        "Bars: above zero, flows into the cluster (imports, transfer in); below zero, flows out (exports, transfer out).",
        "Line: net out-of-state exports (transfers excluded). Summed over the two clusters, this is the annual",
        "statewide net exports that the model averages over export_years.",
        "Diesel total = diesel + renewable diesel (RD) + biodiesel.",
        sep = "\n"
      ),
      x = NULL,
      y = "Million barrels per year",
      fill = NULL,
      linetype = NULL,
      caption = "Source: CEC, 2026.11.11 Public_Consolidated_Imports_Exports (marine and pipeline; diesel also rail)."
    ) +
    ggplot2::guides(
      fill = ggplot2::guide_legend(order = 1),
      linetype = ggplot2::guide_legend(order = 2)
    ) +
    theme_line +
    ggplot2::theme(
      legend.position = "bottom",
      legend.box = "vertical",
      legend.key.width = ggplot2::unit(1.2, "cm"),
      plot.caption = ggplot2::element_text(hjust = 0)
    )
}

# plot: annual interstate exports by pipeline line (old file) and in total (new
# file) ----------------------------------------------------------------------------
# Stacked bars: old file, pipeline lines + marine interstate exports (2007-2019).
# Line: new-file interstate exports (2007-2025), which include pipeline exports
# with no split by line.
plot_cec_interstate_exports_by_line <- function(cec_interstate_exports_by_line) {
  d <- data.table::copy(cec_interstate_exports_by_line)
  d[, fuel := factor(cec_movement_fuel_labels[fuel], levels = cec_movement_fuel_levels_3)]
  d[, cluster := factor(stringr::str_to_title(cluster), levels = c("North", "South"))]
  bars <- d[file == "old"]
  bars[, series := data.table::fifelse(series == "marine", "Other interstate exports (marine)", paste0("Pipeline: ", series))]
  bar_levels <- c(
    "Pipeline: Reno (North)",
    "Pipeline: CalNEv P/L (West)",
    "Pipeline: Phoenix (West)",
    "Other interstate exports (marine)"
  )
  stopifnot(all(bars$series %chin% bar_levels))
  bars[, series := factor(series, levels = bar_levels)]
  line <- d[file == "new"]
  line_label <- "Interstate exports, newer file (pipeline exports included, not split by line)"

  ggplot2::ggplot() +
    ggplot2::geom_col(
      data = bars,
      ggplot2::aes(x = year, y = volume_bbl / 1e6, fill = series),
      width = 0.8
    ) +
    ggplot2::geom_line(
      data = line,
      ggplot2::aes(x = year, y = volume_bbl / 1e6, linetype = line_label),
      linewidth = 0.6,
      color = "black"
    ) +
    ggplot2::geom_point(data = line, ggplot2::aes(x = year, y = volume_bbl / 1e6), size = 1, color = "black") +
    ggplot2::facet_grid(fuel ~ cluster, scales = "free_y") +
    ggplot2::scale_x_continuous(breaks = seq(2008, 2024, 4)) +
    ggplot2::scale_y_continuous(labels = scales::comma, expand = ggplot2::expansion(mult = c(0, 0.05))) +
    ggplot2::scale_fill_manual(
      values = c(
        "Pipeline: Reno (North)" = "#257de0",
        "Pipeline: CalNEv P/L (West)" = "#f47230",
        "Pipeline: Phoenix (West)" = "#00b894",
        "Other interstate exports (marine)" = "#f2a600"
      )
    ) +
    ggplot2::scale_linetype_manual(values = stats::setNames("solid", line_label)) +
    ggplot2::expand_limits(y = 0) +
    ggplot2::labs(
      title = "California interstate exports of refined products by pipeline line (CEC)",
      subtitle = paste(
        "Bars: older CEC file, 2007-2019: pipeline exports by line and marine interstate exports.",
        "Line: newer CEC file, 2007-2025: interstate exports in total. Diesel total = diesel + renewable diesel (RD) + biodiesel.",
        sep = "\n"
      ),
      x = NULL,
      y = "Million barrels per year",
      fill = NULL,
      linetype = NULL,
      caption = paste(
        "Sources: bars, CEC Finished_Products_Movements (pipeline exports listed by line, marine exports listed separately);",
        "line, CEC 2026.11.11 Public_Consolidated_Imports_Exports, which reports pipeline exports inside interstate exports.",
        "Pipeline line names are the older file's row labels; in that file the gasoline South rows are labeled \"... Adjusted\".",
        sep = "\n"
      )
    ) +
    ggplot2::guides(
      fill = ggplot2::guide_legend(order = 1, nrow = 2),
      linetype = ggplot2::guide_legend(order = 2)
    ) +
    theme_line +
    ggplot2::theme(
      legend.position = "bottom",
      legend.box = "vertical",
      legend.key.width = ggplot2::unit(1.2, "cm"),
      plot.caption = ggplot2::element_text(hjust = 0)
    )
}

# plot: annual north-south transfers by fuel ----------------------------------------
# North to South, South to North, and net = North to South - South to North.
plot_cec_cluster_transfers <- function(cec_movements_cluster) {
  d <- cec_movements_cluster[movement_type == "other_cluster" & cluster == "north"]
  d <- d[, .(
    year,
    fuel,
    series = data.table::fifelse(direction == "out", "North to South", "South to North"),
    volume_bbl
  )]
  net <- data.table::dcast(d, year + fuel ~ series, value.var = "volume_bbl")
  net <- net[, .(
    year,
    fuel,
    series = "Net (North to South - South to North)",
    volume_bbl = `North to South` - `South to North`
  )]
  d <- data.table::rbindlist(list(d, net), use.names = TRUE)
  series_levels <- c("North to South", "South to North", "Net (North to South - South to North)")
  d[, series := factor(series, levels = series_levels)]
  d[, fuel := factor(cec_movement_fuel_labels[fuel], levels = cec_movement_fuel_levels_3)]

  ggplot2::ggplot(d, ggplot2::aes(x = year, y = volume_bbl / 1e6, color = series)) +
    ggplot2::geom_hline(yintercept = 0, color = "grey20", linewidth = 0.3) +
    ggplot2::geom_line(linewidth = 0.6) +
    ggplot2::geom_point(size = 1) +
    ggplot2::facet_wrap(~fuel, nrow = 1) +
    ggplot2::scale_x_continuous(breaks = seq(2008, 2024, 4)) +
    ggplot2::scale_y_continuous(labels = scales::comma) +
    ggplot2::scale_color_manual(values = stats::setNames(c("#257de0", "#f47230", "black"), series_levels)) +
    ggplot2::labs(
      title = "Transfers between California's north and south clusters (CEC)",
      subtitle = paste(
        "Net = North to South - South to North; above zero, more moved from north to south than from south to north.",
        "Diesel total = diesel + renewable diesel (RD) + biodiesel.",
        sep = "\n"
      ),
      x = NULL,
      y = "Million barrels per year",
      color = NULL,
      caption = "Source: CEC, 2026.11.11 Public_Consolidated_Imports_Exports (marine and pipeline; diesel also rail)."
    ) +
    theme_line +
    ggplot2::theme(
      legend.position = "bottom",
      plot.caption = ggplot2::element_text(hjust = 0)
    )
}
