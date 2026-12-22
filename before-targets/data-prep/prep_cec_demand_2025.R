## Prep CEC 2025 IEPR transportation fuel demand forecast (ERL revision; not in targets)
## ------------------------------------------------------------------------------
## ERL revision: compare the fuel demand trajectory from Brown et al. (2021) with a
## more recent forecast. This script tidies the CEC 2025 IEPR fuel demand forecast so it can be
## compared with the demand used in the paper (see
## before-targets/exploratory/plot_cec_demand_comparison.R).
##
## Inputs (candidate data, not yet adopted, so read from revision-data/):
##   CA_Planning_Library_2025_IEPR_Fuel_Demand_Forecast_ada.xlsx
##     CEC Planning Library, 2025 IEPR transportation fuel demand forecast.
##     Sheet "Data": Scenario, Fuel Type, Year, Vehicle Type, Consumption.
##     2025-2045; scenarios Base, AATE2, AATE3, AATE4; Consumption in GGE
##     (README sheet: "Energy demand values are reported in GGE").
##   conversion-units.xlsx
##     GGE conversion factor and native unit for each fuel type, sent by CEC
##     with the forecast. The factor is GGE per native unit (README sheet: 32.2 kWh
##     per GGE, and the electricity factor is 1/32.2), so
##     native units = GGE / factor.
##
## Conversion factors: the forecast's README sheet lists the same factors at full
## precision but without units; conversion-units.xlsx rounds them to 4-5 significant
## digits and adds the units. This script uses the full-precision README factors and
## takes only the unit labels from conversion-units.xlsx (the two must agree within
## 0.01%, which they do; largest difference 0.0044%, electricity).
##
## Outputs (revision-data/processed/):
##   cec_2025_iepr_fuel_demand_tidy.csv: one row per scenario x fuel x vehicle type
##   x year, with consumption in GGE and in native units. No adjustments are applied
##   here (no CARBOB factor, nothing dropped); the plot script applies those.
##   cec_gge_conversion_factors.csv: fuel_type, gge_per_unit (full precision),
##   native_unit. Read by prep_cec_consumption_history.R and by
##   before-targets/exploratory/plot_cec_demand_comparison.R (to convert CDTFA
##   gallons to GGE), so run this script first.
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
file_units <- file.path(rev_path, "conversion-units.xlsx")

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
## unit labels (and rounded factors) from conversion-units.xlsx
units_file <- as.data.table(read_excel(file_units, sheet = "conversion-units"))
setnames(units_file, c("fuel_type", "rounded_factor", "native_unit"))
## the forecast labels electricity "Electric"; the conversion table says "Electricity"
units_file[fuel_type == "Electricity", fuel_type := "Electric"]

## full-precision factors (without units) from the forecast README sheet
readme <- as.data.table(read_excel(file_forecast, sheet = "README", col_names = FALSE))
setnames(readme, c("key", "value"))
first_factor <- which(readme$key == "Fuel Type") + 1
readme_factors <- readme[first_factor:(first_factor + 7), .(
  fuel_type = fifelse(key == "Electricity", "Electric", key),
  gge_per_unit = as.numeric(value)
)]

## the two sources must list the same fuels and agree to rounding
units <- merge(readme_factors, units_file, by = "fuel_type", all = TRUE)
stopifnot(!anyNA(units), units[, all(abs(rounded_factor / gge_per_unit - 1) < 1e-4)])
units[, rounded_factor := NULL]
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
