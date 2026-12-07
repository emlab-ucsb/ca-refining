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
##   conversion-units.xlsx
##     GGE conversion factor and native unit for each fuel type, sent by CEC
##     with the forecast. The factor is GGE per native unit (README sheet: 32.2 kWh
##     per GGE, and the electricity factor is 1/32.2), so
##     native units = GGE / factor.
##
## Output (revision-data/processed/):
##   cec_2025_iepr_fuel_demand_tidy.csv: one row per scenario x fuel x vehicle type
##   x year, with consumption in GGE and in native units. No adjustments are applied
##   here (no CARBOB factor, nothing dropped); the plot script applies those.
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
units <- as.data.table(read_excel(file_units, sheet = "conversion-units"))
setnames(units, c("fuel_type", "gge_per_unit", "native_unit"))
## the forecast labels electricity "Electric"; the conversion table says "Electricity"
units[fuel_type == "Electricity", fuel_type := "Electric"]

## check against the factors listed (without units) in the forecast README sheet
readme <- as.data.table(read_excel(file_forecast, sheet = "README", col_names = FALSE))
setnames(readme, c("key", "value"))
first_factor <- which(readme$key == "Fuel Type") + 1
readme_factors <- readme[first_factor:(first_factor + 7), .(
  fuel_type = fifelse(key == "Electricity", "Electric", key),
  readme_factor = as.numeric(value)
)]
chk <- merge(units, readme_factors, by = "fuel_type", all = TRUE)
stopifnot(!anyNA(chk), chk[, all(abs(gge_per_unit / readme_factor - 1) < 1e-4)])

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
