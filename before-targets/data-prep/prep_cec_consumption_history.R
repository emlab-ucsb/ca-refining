## Prep CEC historical transportation fuel consumption, 2003-2019 (ERL revision; not in targets)
## ------------------------------------------------------------------------------
## Historical demand to show before the CEC 2025 IEPR forecast (which starts in
## 2025) in before-targets/exploratory/plot_cec_demand_comparison.R (the
## *_cec_hist_* line plots). The file covers 2003-2019, but coverage differs by
## fuel (see below); nothing after 2019.
##
## Input (candidate data, read from revision-data/):
##   CEC/California Transportion Fuel Consumption - Summary 2020-06-01 GDS.xlsx
##     sheet "CA Fuel Consumption Data", "Source: California Energy Commission
##     technical staff". The pipeline reads a copy of this workbook
##     (..._GDS_rename.xlsx) for military jet fuel only (R/data-processing/cec_forecast.R).
##   processed/cec_gge_conversion_factors.csv
##     CEC GGE conversion factors (GGE per native unit, full precision from the
##     forecast README), written by prep_cec_demand_2025.R (run that first). The
##     same factors as the CEC 2025 IEPR forecast, so history and forecast are in
##     the same GGE.
##
## Fuel categories follow the CEC 2025 IEPR forecast:
##   Gasoline     finished gasoline + aviation gasoline (gallons; 2003-2019).
##                Aviation gasoline has no 2003 value (it is ~0.1% of the total),
##                so 2003 is finished gasoline only.
##                Finished gasoline includes ethanol; the plot script applies the
##                same x 0.9 CARBOB factor as for the forecast. E85 is not included
##                (it is dropped from the forecast plots).
##   Diesel       two versions (gallons):
##                  incl. off-road: finished diesel (2003-2019)
##                  excl. off-road: finished diesel less dyed diesel (2004-2019;
##                  no dyed diesel value for 2003). Dyed diesel is untaxed diesel
##                  "considered destined for nontaxable, off-highway uses" (CDTFA,
##                  https://cdtfa.ca.gov/taxes-and-fees/fuel-tax-and-fee-guides/diesel-fuel-and-motor-vehicle-fuel-tax/industry-topics.htm),
##                  so removing it approximates, but does not exactly match, CEC
##                  Off-Road (see the dyed diesel note in plot_cec_demand_comparison.R).
##                Finished diesel includes biodiesel and renewable diesel (the file
##                also has a "less biodiesel & R-diesel" column).
##   Jet Fuel     commercial + military jet fuel (gallons; 2004-2016). The pipeline
##                treats military jet after 2012 as calculated rather than reported
##                (R/data-processing/cec_forecast.R:8); it is used as is here.
##   Propane      LPG (gallons; 2003-2017)
##   Natural Gas  total natural gas, CNG + LNG (therms; 2003-2017)
##   Electric     LDVs + MD/HD & trolleys (MWh; 2003-2017). Rail & trolley transit
##                electricity is excluded (no matching CEC forecast vehicle type).
##   Hydrogen     kilograms (2003-2017)
## No adjustments are applied here (no CARBOB factor, no gap filling).
##
## Output (revision-data/processed/):
##   cec_consumption_history_tidy.csv: year x fuel_type x offroad (both / incl / excl)
##
## Run from the repo root:  Rscript before-targets/data-prep/prep_cec_consumption_history.R

library(data.table)
library(readxl)

## paths ------------------------------------------------------------------------
source("data_config.R") # data_path
rev_path <- file.path(dirname(data_path), "revision-data")
out_path <- file.path(rev_path, "processed")
dir.create(out_path, showWarnings = FALSE)

file_hist <- file.path(rev_path, "CEC", "California Transportion Fuel Consumption - Summary 2020-06-01 GDS.xlsx")
file_units <- file.path(out_path, "cec_gge_conversion_factors.csv")

## read the main table ------------------------------------------------------------
x <- as.data.table(read_excel(file_hist, sheet = "CA Fuel Consumption Data", col_names = FALSE, col_types = "text"))
## column headers are spread over rows 2-6; data run from the "Year" row to the
## "Source:" note (a second table further down repeats some years)
headers <- vapply(x[2:6], function(v) paste(na.omit(v), collapse = " "), character(1))
end_row <- which(grepl("^Source", x[[1]]))[1] - 1
dat <- x[7:end_row]
dat <- dat[!is.na(suppressWarnings(as.integer(dat[[1]])))]

## columns used, with a check that each header is what we expect
cols <- data.table(
  col = c(1, 2, 7, 9, 10, 15, 16, 18, 20, 24, 29, 30, 33),
  name = c(
    "year", "finished_gasoline", "finished_diesel", "dyed_diesel", "finished_diesel_less_dyed",
    "commercial_jet", "military_jet", "aviation_gasoline", "propane",
    "natural_gas_therms", "electricity_ldv_mwh", "electricity_mdhd_trolley_mwh", "hydrogen_kg"
  ),
  header_pattern = c(
    "^Year", "Finished Gasoline", "Finished Diesel Fuel", "Dyed Diesel", "Finished Diesel Less Dyed",
    "Commercial9 Jet", "Military10 Jet", "Aviation11 Gasoline", "LPG",
    "Total Natural Gas.*Therms", "LDVs14 Only", "MD/HD", "Hydrogen"
  )
)
stopifnot(all(mapply(grepl, cols$header_pattern, headers[cols$col])))
hist <- dat[, cols$col, with = FALSE]
setnames(hist, cols$name)
hist <- hist[, lapply(.SD, as.numeric)]
hist <- hist[year %in% 2003:2019]
stopifnot(identical(hist$year, as.numeric(2003:2019)))
## coverage by column (first and last year with a value)
print(melt(hist, id.vars = "year", variable.factor = FALSE)[!is.na(value), .(first = min(year), last = max(year), n = .N), by = variable])

## to fuel categories (native units) ------------------------------------------------
long <- rbindlist(list(
  hist[, .(year, fuel_type = "Gasoline", offroad = "both", consumption_native = finished_gasoline + fcoalesce(aviation_gasoline, 0))],
  hist[, .(year, fuel_type = "Diesel", offroad = "incl", consumption_native = finished_diesel)],
  hist[, .(year, fuel_type = "Diesel", offroad = "excl", consumption_native = finished_diesel_less_dyed)],
  hist[, .(year, fuel_type = "Jet Fuel", offroad = "both", consumption_native = commercial_jet + military_jet)],
  hist[, .(year, fuel_type = "Propane", offroad = "both", consumption_native = propane)],
  hist[, .(year, fuel_type = "Natural Gas", offroad = "both", consumption_native = natural_gas_therms)],
  hist[, .(year, fuel_type = "Electric", offroad = "both", consumption_native = (electricity_ldv_mwh + electricity_mdhd_trolley_mwh) * 1000)],
  hist[, .(year, fuel_type = "Hydrogen", offroad = "both", consumption_native = hydrogen_kg)]
))
long <- long[!is.na(consumption_native)]

## to GGE with the CEC conversion factors ------------------------------------------------
units <- fread(file_units)
## native units in the history file must match the units the factors apply to
stopifnot(
  units[fuel_type == "Natural Gas", native_unit] == "Therms",
  units[fuel_type == "Electric", native_unit] == "kWh",
  units[fuel_type == "Hydrogen", native_unit] == "Kilograms"
)
long <- merge(long, units, by = "fuel_type", all.x = TRUE, sort = FALSE)
stopifnot(!anyNA(long$gge_per_unit))
long[, consumption_gge := consumption_native * gge_per_unit]

## write ------------------------------------------------------------------------------------
setcolorder(long, c("year", "fuel_type", "offroad", "consumption_gge", "consumption_native", "native_unit", "gge_per_unit"))
setorder(long, fuel_type, offroad, year)
fwrite(long, file.path(out_path, "cec_consumption_history_tidy.csv"))
print(dcast(long, fuel_type + offroad ~ year, value.var = "consumption_gge", fun.aggregate = function(v) round(sum(v) / 1e6)))
message("Wrote ", nrow(long), " rows to ", file.path(out_path, "cec_consumption_history_tidy.csv"))
