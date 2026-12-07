## Prep CDTFA taxable gasoline and diesel gallons, 2017-2025 (ERL revision; not in targets)
## ------------------------------------------------------------------------------
## Historical demand to show before the CEC 2025 IEPR forecast in
## before-targets/exploratory/plot_cec_demand_comparison.R (line plots).
##
## Inputs (candidate data, read from revision-data/CDTFA/; see metadata.md there):
##   MVF-10-Year-Report.xlsx     Net Taxable Gasoline Gallons (Including Aviation Gasoline)
##   Diesel-10-Year-Report.xlsx  Taxable Diesel Gallons, Net of Refunds
##   processed/cec_gge_conversion_factors.csv  CEC GGE conversion factors (full
##                               precision), written by prep_cec_demand_2025.R (run that first)
## Each report has monthly values and a calendar-year "Total" row, in two blocks of
## five years (2017-2021, 2022-2026). 2026 is partial (Jan-Aug) and is dropped.
## Jet fuel is not included: CDTFA taxable jet fuel (~165 million gallons a year) is
## far below total jet fuel use, so it does not measure jet demand (metadata.md).
## Taxable diesel excludes dyed diesel: CDTFA says dyed diesel is "considered destined
## for nontaxable, off-highway uses" and its sales are exempt from the diesel excise tax
## (https://cdtfa.ca.gov/taxes-and-fees/fuel-tax-and-fee-guides/diesel-fuel-and-motor-vehicle-fuel-tax/industry-topics.htm).
## That is not the same as excluding all off-road diesel (see the dyed diesel note in
## before-targets/exploratory/plot_cec_demand_comparison.R).
## No adjustments are applied here (no CARBOB factor); the plot script applies them.
##
## Output (revision-data/processed/):
##   cdtfa_history_tidy.csv: year x fuel_type (Gasoline, Diesel), gallons and GGE
##
## Run from the repo root:  Rscript before-targets/data-prep/prep_cdtfa_history.R

library(data.table)
library(readxl)

## paths ------------------------------------------------------------------------
source("data_config.R") # data_path
rev_path <- file.path(dirname(data_path), "revision-data")
out_path <- file.path(rev_path, "processed")
dir.create(out_path, showWarnings = FALSE)

## read calendar-year totals from a CDTFA 10-year report ------------------------------
read_cdtfa_annual <- function(file) {
  x <- as.data.table(read_excel(file, sheet = 1, col_names = FALSE, col_types = "text"))
  first <- toupper(trimws(x[[1]]))
  hdr_rows <- which(first == "PERIOD")
  rbindlist(lapply(hdr_rows, function(h) {
    yrs <- as.integer(sub("\\(.*$", "", unlist(x[h, -1])))
    months <- x[(h + 1):(h + 12)]
    stopifnot(toupper(months[[1]][1]) == "JANUARY", toupper(months[[1]][12]) == "DECEMBER")
    tot_row <- h + which(first[(h + 1):length(first)] == "TOTAL")[1]
    rbindlist(lapply(seq_along(yrs), function(j) {
      m <- as.numeric(months[[j + 1]])
      data.table(
        year = yrs[j],
        n_months = sum(!is.na(m)),
        month_sum = sum(m, na.rm = TRUE),
        total = as.numeric(x[[j + 1]][tot_row])
      )
    }))
  }))
}

gas <- read_cdtfa_annual(file.path(rev_path, "CDTFA", "MVF-10-Year-Report.xlsx"))[, fuel_type := "Gasoline"]
dsl <- read_cdtfa_annual(file.path(rev_path, "CDTFA", "Diesel-10-Year-Report.xlsx"))[, fuel_type := "Diesel"]
cdtfa <- rbindlist(list(gas, dsl))

## keep complete calendar years; the "Total" row should equal the sum of the months
cdtfa <- cdtfa[n_months == 12]
stopifnot(
  identical(sort(unique(cdtfa$year)), 2017:2025),
  cdtfa[, all(abs(total / month_sum - 1) < 1e-6)]
)

## to GGE with the CEC conversion factors -------------------------------------------------
units <- fread(file.path(out_path, "cec_gge_conversion_factors.csv"))
stopifnot(units[fuel_type %chin% c("Gasoline", "Diesel"), all(grepl("^Gallons", native_unit))])
cdtfa <- merge(cdtfa, units, by = "fuel_type", all.x = TRUE)
cdtfa[, `:=`(consumption_native = total, consumption_gge = total * gge_per_unit)]

## write ---------------------------------------------------------------------------------------
cdtfa <- cdtfa[, .(year, fuel_type, consumption_gge, consumption_native, native_unit, gge_per_unit)]
setorder(cdtfa, fuel_type, year)
fwrite(cdtfa, file.path(out_path, "cdtfa_history_tidy.csv"))
print(dcast(cdtfa, fuel_type ~ year, value.var = "consumption_gge", fun.aggregate = function(v) round(sum(v) / 1e6)))
message("Wrote ", nrow(cdtfa), " rows to ", file.path(out_path, "cdtfa_history_tidy.csv"))
