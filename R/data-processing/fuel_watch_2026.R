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
