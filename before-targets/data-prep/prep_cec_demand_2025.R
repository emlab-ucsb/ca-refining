## Prep CEC 2025 IEPR transportation fuel demand forecast (ERL revision; not in targets)
## ------------------------------------------------------------------------------
## Reviewer 2 asked for a more realistic fuel demand trajectory than Brown et al.
## (2021). This script tidies the CEC 2025 IEPR fuel demand forecast so it can be
## compared with the demand used in the paper (see
## before-targets/exploratory/plot_cec_demand_comparison.R).
##
## Inputs (candidate data, not yet adopted, so read from revision-data/):
##   CA_Planning_Library_2025_IEPR_Fuel_Demand_Forecast_ada.xlsx
##     CEC Planning Library, 2025 IEPR transportation fuel demand forecast.
##     Sheet "Data": Scenario, Fuel Type, Year, Vehicle Type, Consumption.
##     2025-2045; scenarios Base, AATE2, AATE3, AATE4; Consumption in GGE
##     (README sheet: "Energy demand values are reported in GGE").
##
## Conversion factors: the forecast's README sheet lists a GGE conversion factor for
## each fuel type at full precision, but without units. The factor is GGE per native
## unit (README: 32.2 kWh per GGE, and the electricity factor is 1/32.2), so
## native units = GGE / factor. The native unit labels are written out below
## (native_units); they come from conversion-units.xlsx, which CEC sent with the
## forecast (factors rounded to 4-5 significant digits, plus units). That file is not
## read: its rounded factors agreed with the README factors within 0.0044%
## (electricity; checked 2026-12-07).
##
## Outputs (revision-data/processed/):
##   cec_2025_iepr_fuel_demand_tidy.csv: one row per scenario x fuel x vehicle type
##   x year, with consumption in GGE and in native units. No adjustments are applied
##   here (no CARBOB factor, nothing dropped); the plot script applies those.
##   cec_gge_conversion_factors.csv: fuel_type, gge_per_unit (full precision),
##   native_unit. Read by prep_cec_consumption_history.R and prep_cdtfa_history.R,
##   so run this script first.
##
## Run from the repo root:  Rscript before-targets/data-prep/prep_cec_demand_2025.R

library(data.table)
library(readxl)

## paths ------------------------------------------------------------------------
## data_config.R defines data_path (the data folder used by the targets pipeline);
## revision-data/ sits next to it
source("data_config.R")
rev_path <- file.path(dirname(data_path), "revision-data")
out_path <- file.path(rev_path, "processed")
dir.create(out_path, showWarnings = FALSE)

file_forecast <- file.path(rev_path, "CA_Planning_Library_2025_IEPR_Fuel_Demand_Forecast_ada.xlsx")

## forecast ---------------------------------------------------------------------
dt <- as.data.table(read_excel(file_forecast, sheet = "Data"))
setnames(dt, c("scenario", "fuel_type", "year", "vehicle_type", "consumption_gge"))
## last row of the sheet is an "End of sheet" marker
dt <- dt[scenario != "End of sheet"]
dt[, year := as.integer(year)]

stopifnot(
  !anyNA(dt),
  identical(sort(unique(dt$scenario)), c("AATE2", "AATE3", "AATE4", "Base")),
  identical(range(dt$year), c(2025L, 2045L)),
  dt[, .N, by = .(scenario, fuel_type, vehicle_type, year)][, all(N == 1)]
)

## conversion factors -------------------------------------------------------------
## native unit labels, as given by CEC in conversion-units.xlsx (see header). The
## forecast labels electricity "Electric", so that name is used here.
native_units <- data.table(
  fuel_type = c("Diesel", "Electric", "E85", "Gasoline", "Hydrogen", "Jet Fuel", "Natural Gas", "Propane"),
  native_unit = c(
    "Gallons of Diesel", "kWh", "Gallons of Ethanol", "Gallons of Gasoline",
    "Kilograms", "Gallons of Jet Fuel", "Therms", "Gallons of Propane"
  )
)

## full-precision factors (without units) from the forecast README sheet
readme <- as.data.table(read_excel(file_forecast, sheet = "README", col_names = FALSE))
setnames(readme, c("key", "value"))
first_factor <- which(readme$key == "Fuel Type") + 1
readme_factors <- readme[first_factor:(first_factor + 7), .(
  fuel_type = fifelse(key == "Electricity", "Electric", key),
  gge_per_unit = as.numeric(value)
)]

## every README fuel needs a unit label and vice versa
units <- merge(readme_factors, native_units, by = "fuel_type", all = TRUE)
stopifnot(!anyNA(units))
fwrite(units, file.path(out_path, "cec_gge_conversion_factors.csv"))

## every fuel in the forecast needs a factor
stopifnot(all(unique(dt$fuel_type) %chin% units$fuel_type))

dt <- merge(dt, units, by = "fuel_type", all.x = TRUE, sort = FALSE)
dt[, consumption_native := consumption_gge / gge_per_unit]

## write ----------------------------------------------------------------------------
setcolorder(dt, c(
  "scenario", "year", "fuel_type", "vehicle_type",
  "consumption_gge", "consumption_native", "native_unit", "gge_per_unit"
))
setorder(dt, scenario, fuel_type, vehicle_type, year)
fwrite(dt, file.path(out_path, "cec_2025_iepr_fuel_demand_tidy.csv"))
message("Wrote ", nrow(dt), " rows to ", file.path(out_path, "cec_2025_iepr_fuel_demand_tidy.csv"))
