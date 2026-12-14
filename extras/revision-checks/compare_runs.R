# Compare key results across pipeline runs (revision integration tests)
# ------------------------------------------------------------------------------
# Extra (not in the targets pipeline). Reads saved outputs from each run's output
# folder (outputs/<version>/<iteration>/) and reports, by scenario:
#   - cumulative 2020-2045 crude consumption, GHG, and refined fuel production
#     (tables/other/state_refining_*.csv; not saved in rev-submission)
#   - cumulative premature deaths and avoided deaths vs the Reference
#     (tables/health/cumulative_avoided_mortality.csv)
#   - NPV avoided health cost (2019 VSL) and forgone worker compensation (2020
#     prices, bartik-corrected; low = with reemployment, high = no reemployment)
#     (results/figures/figure-3/state_npv_fig_inputs_*.csv)
# and the percent difference of each run from the baseline run.
#
# Scenario codes: the module and health tables use the run's own demand scenario
# codes (BAU/LC1 for ITS; Base/AATE2/AATE3/AATE4 for CEC). Figure 3 inputs use
# the figure slots (BAU = first plotted scenario, LC1 = second), so for CEC runs
# "BAU"/"LC1" there mean Base/AATE3. Rows are compared with the baseline only
# where demand and refining scenario codes match, so CEC rows have no baseline.
#
# Usage (from the repo root):
#   Rscript extras/revision-checks/compare_runs.R
# Writes outputs/rev2-integration-test/run_comparison.csv.

library(data.table)

version <- "rev2-integration-test"
iter <- "cuf=0.6_beta-scenario=main"
# every run folder of this version with the same CUF and beta scenario; the run
# label is the folder's settings suffix (e.g. "movements=2026_expyears=2021-2025"),
# "baseline" for no suffix. Plus the submitted results for reference.
run_dirs <- list.dirs(file.path("outputs", version), recursive = FALSE, full.names = FALSE)
run_dirs <- run_dirs[startsWith(run_dirs, iter)]
run_labels <- sub("^_", "", substring(run_dirs, nchar(iter) + 1))
run_labels[run_labels == ""] <- "baseline"
runs <- c(submitted = file.path("rev-submission", iter), stats::setNames(file.path(version, run_dirs), run_labels))
runs <- runs[c("submitted", "baseline", sort(setdiff(names(runs), c("submitted", "baseline"))))]
runs <- runs[!is.na(runs)]
baseline_run <- "baseline"

# old outputs say "historic", newer figure inputs say "historical"
clean_ref <- function(x) sub("^historic ", "historical ", x)

read_if <- function(dir, rel) {
  f <- file.path("outputs", dir, rel)
  if (file.exists(f)) fread(f) else NULL
}

# metrics from one run --------------------------------------------------------------
run_metrics <- function(dir) {
  out <- list()

  # module: cumulative 2020-2045 totals
  cons <- read_if(dir, "tables/other/state_refining_consumption.csv")
  if (!is.null(cons)) {
    out$crude <- cons[source == "total" & year %between% c(2020, 2045),
      .(metric = "crude consumption (million bbl)", value = sum(value) / 1e6),
      by = .(demand_scenario, refining_scenario)
    ]
  }
  ghg <- read_if(dir, "tables/other/state_refining_ghg.csv")
  if (!is.null(ghg)) {
    out$ghg <- ghg[source == "total" & year %between% c(2020, 2045),
      .(metric = "GHG (MtCO2e)", value = sum(value) / 1e9),
      by = .(demand_scenario, refining_scenario)
    ]
  }
  prod <- read_if(dir, "tables/other/state_refining_production.csv")
  if (!is.null(prod)) {
    out$prod <- prod[source == "total" & year %between% c(2020, 2045),
      .(metric = "refined fuel production, all fuels (million bbl)", value = sum(value) / 1e6),
      by = .(demand_scenario, refining_scenario)
    ]
  }

  # health: cumulative deaths (one demographic category = statewide total)
  mort <- read_if(dir, "tables/health/cumulative_avoided_mortality.csv")
  if (!is.null(mort)) {
    m <- mort[demo_cat == "Race", .(level = sum(cumul_mort_level), delta = sum(cumul_mort_delta)),
      by = .(demand_scenario, refining_scenario)
    ]
    out$mort <- rbind(
      m[, .(demand_scenario, refining_scenario, metric = "premature deaths, cumulative", value = level)],
      m[, .(demand_scenario, refining_scenario, metric = "avoided deaths vs Reference", value = -delta)]
    )
  }

  # Figure 3 inputs (figure slots)
  h <- read_if(dir, "results/figures/figure-3/state_npv_fig_inputs_health.csv")
  if (!is.null(h)) {
    # the file repeats each value (one row per figure panel); keep one
    out$health_npv <- unique(h[metric == "avoided_health_cost" & unit_desc == "USD billion (2019 VSL)",
      .(demand_scenario = paste0("fig3 slot ", demand_scenario), refining_scenario,
        metric = "NPV avoided health cost (USD bn, 2019 VSL)", value)
    ])
  }
  l <- read_if(dir, "results/figures/figure-3/state_npv_fig_inputs_labor.csv")
  if (!is.null(l)) {
    l <- unique(l[metric == "forgone_wages_bil" & product_scenario == "2020 prices" & indirect_induced_scenario == "bartik-corrected",
      .(demand_scenario, refining_scenario, low, high)
    ])
    out$labor_npv <- rbind(
      l[, .(demand_scenario = paste0("fig3 slot ", demand_scenario), refining_scenario,
            metric = "NPV forgone compensation, reemployment (USD bn)", value = low)],
      l[, .(demand_scenario = paste0("fig3 slot ", demand_scenario), refining_scenario,
            metric = "NPV forgone compensation, no reemployment (USD bn)", value = high)]
    )
  }

  res <- rbindlist(out, use.names = TRUE)
  if (nrow(res)) res[, refining_scenario := clean_ref(refining_scenario)]
  res
}

# all runs ------------------------------------------------------------------------------
found <- runs[dir.exists(file.path("outputs", runs))]
message("Runs found: ", paste(names(found), collapse = ", "))
message("Runs not found (yet): ", paste(setdiff(names(runs), names(found)), collapse = ", "))

all <- rbindlist(lapply(names(found), function(r) {
  x <- run_metrics(found[[r]])
  if (nrow(x)) x[, run := r]
  x
}), use.names = TRUE)
all[, run := factor(run, levels = names(runs))]

# percent difference from the baseline run (same scenario codes and metric)
base <- all[run == baseline_run, .(demand_scenario, refining_scenario, metric, baseline_value = value)]
all <- merge(all, base, by = c("demand_scenario", "refining_scenario", "metric"), all.x = TRUE)
all[, pct_diff_vs_baseline := 100 * (value / baseline_value - 1)]

# CEC runs: percent difference from the CEC-demand-only run (same scenario codes)
cec_run <- "demand=cec"
if (cec_run %in% all$run) {
  cec <- all[run == cec_run, .(demand_scenario, refining_scenario, metric, cec_value = value)]
  all <- merge(all, cec, by = c("demand_scenario", "refining_scenario", "metric"), all.x = TRUE)
  all[, pct_diff_vs_cec_run := 100 * (value / cec_value - 1)]
}
setorder(all, metric, demand_scenario, refining_scenario, run)

# print a wide table per metric
for (m in unique(all$metric)) {
  cat("\n==", m, "\n")
  w <- dcast(all[metric == m], demand_scenario + refining_scenario ~ run, value.var = "value")
  num <- setdiff(names(w), c("demand_scenario", "refining_scenario"))
  w[, (num) := lapply(.SD, function(v) signif(v, 5)), .SDcols = num]
  print(w)
}

out_file <- file.path("outputs", version, "run_comparison.csv")
if (dir.exists(dirname(out_file))) {
  fwrite(all, out_file)
  message("\nWrote ", out_file)
}
