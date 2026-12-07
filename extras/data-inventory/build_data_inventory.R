## Data source inventory for the ERL revisions (extra; not part of the targets pipeline)
## ------------------------------------------------------------------------------
## Refreshes extras/data-inventory/data_inventory.csv: one row per data source, with
## the year it represents and whether it is a candidate for updating.
##
## data_inventory.csv holds two kinds of columns:
##   1. Hand-edited columns (hand_cols below): description, source, file path, data
##      year, paper reference, update flag/decision, use overrides, notes. Edit these
##      directly in data_inventory.csv; the script reads them back and keeps them
##      as they are. To add a data source, add a row and fill in these columns.
##   2. Computed columns (listed below), rebuilt on every run from the pipeline
##      (_targets.R, read with tar_manifest() / tar_network()) and the built targets
##      store (_targets/) when one exists. Edits to these columns are overwritten.
##
## file_path (hand-edited): path(s) relative to the data folder, separated by " | ".
##   Upstream files that are not in the data folder are prefixed "calepa-cn Drive: "
##   (path in the calepa-cn project folder on the emlab shared drive) or
##   "not in data folder ...". Blank for parameters. For pipeline inputs the script
##   warns if file_path differs from the path(s) written in _targets.R.
##
## Columns computed here (everything else is hand-edited):
##   parameter_value       value of a parameter target in _targets.R
##   confidential          TRUE if read from <data>/confidential-data/
##   in_public_folder      TRUE if the file exists in data-public (blank stubs ignored)
##   feeds_*               TRUE if that result target depends on the input in the
##                         targets graph (changing the input would rebuild it). This is
##                         a dependency, not proof that the input changes the values.
##                         Anchors: production_ghg = refining_sites_cons_ghg_2019_2045,
##                         health = refining_mortality, labor = annual_all_impacts_labor,
##                         equity = demographic_npv_df, figure_1 = figure_1
##   n_paper/intermediate/extra_outputs_downstream  saved outputs that depend on the
##                         input, by group (paper = figure-1..5, figures-si, tables;
##                         intermediate = file_type health/labor; extra = "extra").
##                         Some SI figures are saved as "extra", so extras count
##                         as analysis outputs.
##   used_in_analysis_graph  "yes" if the input reaches a paper output, "yes - extra
##                         outputs only" if it reaches only extras, otherwise which
##                         kind of output it stops at (or none)
##   used_in_analysis      used_in_analysis_graph, replaced by the hand-edited
##                         used_override where the code shows the dependency does not
##                         carry values into results (see used_override_reason)
##   observed_years_in_store  year columns (or year-named columns) in the target(s)
##                         that read the input, from the built _targets/ store
## Rows of kind "upstream (before-targets)" are inputs to scripts outside the
## pipeline, so the computed columns are NA for them.
##
## Run from the repo root:  Rscript extras/data-inventory/build_data_inventory.R
## Set scan_store <- FALSE to skip reading the store.

library(targets)
library(data.table)

scan_store <- TRUE
inv_dir <- "extras/data-inventory"

## hand-edited fields, read back from the inventory --------------------------------
## (the object is still called `curated`; computed columns are dropped and rebuilt)
hand_cols <- c(
  "input_id", "input_kind", "category", "description", "source", "file_path",
  "data_year", "year_basis", "paper_ref", "produced_by",
  "update_candidate", "update_involves", "update_decision",
  "used_override", "used_override_reason", "notes"
)
curated <- fread(
  file.path(inv_dir, "data_inventory.csv"),
  select = hand_cols,
  colClasses = "character",
  na.strings = "",
  encoding = "UTF-8"
)

## pipeline definition -------------------------------------------------------------
manifest <- as.data.table(tar_manifest(fields = c("name", "command", "format")))
manifest[, command := gsub("\\s+", " ", command)]

## input targets = targets that build a path from main_path and do not save outputs
is_save <- "simple_fwrite_repo|simple_ggsave_repo|save_path|calc_labor"
pipeline_inputs <- manifest[
  grepl("main_path", command) & !grepl(is_save, command) & name != "main_path",
  name
]
pipeline_inputs <- union(pipeline_inputs, "annual_direct_labor")

## keep curated and pipeline in sync
missing_curated <- setdiff(pipeline_inputs, curated$input_id)
if (length(missing_curated)) {
  warning(
    "Inputs in _targets.R with no row in data_inventory.csv (add one by hand): ",
    paste(missing_curated, collapse = ", ")
  )
}
target_rows <- curated[input_kind %chin% c("file target", "in-command read"), input_id]
stale_curated <- setdiff(target_rows, manifest$name)
if (length(stale_curated)) {
  warning(
    "Rows in data_inventory.csv that are no longer targets: ",
    paste(stale_curated, collapse = ", ")
  )
}

## target name each row refers to (parameters are stored as param_<target>)
curated[, target_name := fifelse(
  input_kind == "parameter",
  sub("^param_", "", input_id),
  fifelse(input_kind %chin% c("file target", "in-command read"), input_id, NA_character_)
)]

## file path(s) written in the target command (relative to the data folder)
extract_paths <- function(cmd) {
  if (is.na(cmd)) return(NA_character_)
  p <- regmatches(cmd, gregexpr('"[^"]*/[^"]*"', cmd))[[1]]
  p <- gsub('^"/?|"$', "", p)
  if (!length(p)) return(NA_character_)
  paste(unique(p), collapse = " | ")
}
curated <- merge(
  curated,
  manifest[, .(target_name = name, command)],
  by = "target_name",
  all.x = TRUE,
  sort = FALSE
)
curated[, path_in_pipeline := fifelse(
  input_kind == "parameter",
  NA_character_,
  vapply(command, extract_paths, character(1))
)]
curated[input_kind == "parameter", parameter_value := command]
## file_path is hand-edited; for pipeline inputs it should match the path(s) written
## in _targets.R
path_mismatch <- curated[
  !is.na(path_in_pipeline) & (is.na(file_path) | file_path != path_in_pipeline),
  input_id
]
if (length(path_mismatch)) {
  warning(
    "file_path in data_inventory.csv differs from _targets.R for: ",
    paste(path_mismatch, collapse = ", ")
  )
}
## paths in the data folder have no location prefix ("calepa-cn Drive: ...", "not in ...")
curated[, in_data_folder := !is.na(file_path) & !grepl("^(calepa-cn Drive:|not in )", file_path)]
## confidential = read from <data>/confidential-data/ when confidential_data_access is TRUE
curated[, confidential := fifelse(
  !in_data_folder, NA, grepl("confidential-data/", file_path)
)]

## is the file present in the public data folder? (data-public sits next to the
## configured data folder in the shared Dropbox layout; NA if that folder is absent)
source("data_config.R") # defines data_path
public_dir <- file.path(dirname(data_path), "data-public")
curated[, in_public_folder := NA]
if (dir.exists(public_dir)) {
  curated[
    in_data_folder == TRUE,
    in_public_folder := vapply(
      file_path,
      function(p) {
        parts <- trimws(strsplit(p, "|", fixed = TRUE)[[1]])
        ## ignore the blank stand-ins used when confidential_data_access is FALSE
        parts <- parts[!grepl("confidential-data/|_blank", parts)]
        length(parts) > 0 && any(file.exists(file.path(public_dir, parts)))
      },
      logical(1)
    )
  ]
}

## which results each input feeds ---------------------------------------------------
net <- tar_network(targets_only = TRUE, outdated = FALSE)
g <- igraph::graph_from_data_frame(
  as.data.frame(net$edges),
  vertices = as.data.frame(net$vertices)[, "name", drop = FALSE]
)
## anchor targets for each result family
anchors <- c(
  feeds_production_ghg = "refining_sites_cons_ghg_2019_2045",
  feeds_health = "refining_mortality",
  feeds_labor = "annual_all_impacts_labor",
  feeds_equity = "demographic_npv_df",
  feeds_figure_1 = "figure_1"
)
## saved outputs = file targets that write to save_path, grouped as
##   extra        figure_number = "extra"
##   intermediate file_type = "health" or "labor" (intermediate data files)
##   paper        everything else (figure-1 ... figure-5, figures-si, tables)
outputs <- manifest[
  format == "file" & grepl("simple_fwrite_repo|simple_ggsave_repo|save_path", command),
  .(name, output_group = fifelse(
    grepl('figure_number = "extra"', command, fixed = TRUE),
    "extra",
    fifelse(grepl('file_type = "(health|labor)"', command), "intermediate", "paper")
  ))
]
downstream <- function(t) {
  if (is.na(t) || !t %in% igraph::V(g)$name) return(character(0))
  names(igraph::subcomponent(g, t, mode = "out"))
}
reach <- rbindlist(lapply(curated$target_name, function(t) {
  ds <- downstream(t)
  out <- as.list(vapply(anchors, function(a) if (length(ds)) a %in% ds else NA, logical(1)))
  for (grp in c("paper", "intermediate", "extra")) {
    out[[paste0("n_", grp, "_outputs_downstream")]] <-
      if (length(ds)) sum(ds %in% outputs[output_group == grp, name]) else NA_integer_
  }
  out
}))
curated <- cbind(curated, reach)

## used in the analysis?
##   computed from the graph: does the input reach a paper output (figures, SI
##   figures, tables)? The hand-edited used_override replaces this where the
##   code shows the dependency does not carry values into results (reason given
##   in used_override_reason).
curated[, used_in_analysis_graph := fcase(
  is.na(n_paper_outputs_downstream), NA_character_,
  n_paper_outputs_downstream > 0, "yes",
  ## some SI figures are saved with figure_number = "extra" (e.g. SI Fig 4 inputs in
  ## extra-figure-3), so outputs saved as extra count as analysis outputs
  n_extra_outputs_downstream > 0, "yes - extra outputs only",
  n_intermediate_outputs_downstream > 0, "no - intermediate outputs only",
  default = "no - reaches no saved output"
)]
curated[, used_in_analysis := fifelse(
  !is.na(used_override) & used_override != "",
  used_override,
  used_in_analysis_graph
)]
## upstream rows: used if the pipeline input they feed is used (by curated description)
curated[input_kind == "upstream (before-targets)", used_in_analysis := "yes - via before-targets script"]
curated[input_id == "upstream_lodes_2019", used_in_analysis := "yes - SI robustness only (SI Figs 12-13)"]

## curated update_candidate should agree with the computed use flag
mismatch <- curated[
  (grepl("^no - not used", update_candidate) & grepl("^yes", used_in_analysis)) |
    (!grepl("^no - not used", update_candidate) & grepl("^no", used_in_analysis)),
  input_id
]
if (length(mismatch)) {
  warning(
    "update_candidate disagrees with used_in_analysis for: ",
    paste(mismatch, collapse = ", ")
  )
}

## year range observed in the built store -------------------------------------------
year_range <- function(x) {
  if (inherits(x, "sf")) x <- sf::st_drop_geometry(x)
  if (!is.data.frame(x)) return(NA_character_)
  x <- as.data.frame(x)
  yc <- grep("year|yr$|^date$", names(x), ignore.case = TRUE, value = TRUE)
  ## wide tables with year columns (e.g. 2017 ... 2050 or 2007-01-01 ...)
  wide <- grep("^(19|20)[0-9]{2}(-[0-9]{2}-[0-9]{2})?$", names(x), value = TRUE)
  out <- character(0)
  for (v in yc) {
    z <- x[[v]]
    r <- if (inherits(z, c("Date", "POSIXct", "IDate"))) {
      format(range(z, na.rm = TRUE), "%Y-%m")
    } else if (is.numeric(z) || !anyNA(suppressWarnings(as.numeric(as.character(na.omit(z)))))) {
      range(suppressWarnings(as.numeric(as.character(z))), na.rm = TRUE)
    } else {
      sort(unique(as.character(z)))
    }
    out <- c(out, paste0(v, ": ", paste(unique(range(r)), collapse = " to ")))
  }
  if (length(wide)) out <- c(out, paste0("columns: ", wide[1], " to ", tail(wide, 1)))
  if (!length(out)) return(NA_character_)
  paste(out, collapse = "; ")
}
curated[, observed_years_in_store := NA_character_]
if (scan_store && dir.exists("_targets")) {
  edges <- as.data.table(net$edges)
  for (i in seq_len(nrow(curated))) {
    t <- curated$target_name[i]
    if (is.na(t) || curated$input_kind[i] == "parameter") next
    readers <- if (grepl("^file_", t)) edges[from == t, to] else t
    vals <- vapply(readers, function(r) {
      res <- tryCatch(year_range(tar_read_raw(r)), error = function(e) NA_character_)
      if (is.na(res)) NA_character_ else paste0(r, " (", res, ")")
    }, character(1))
    vals <- vals[!is.na(vals)]
    if (length(vals)) curated$observed_years_in_store[i] <- paste(vals, collapse = " | ")
  }
}

## write ---------------------------------------------------------------------------------
col_order <- c(
  "input_id", "input_kind", "category", "description", "source", "file_path",
  "data_year", "year_basis", "observed_years_in_store", "paper_ref",
  "used_in_analysis", "update_candidate", "update_involves", "update_decision",
  "notes",
  "used_in_analysis_graph", "used_override", "used_override_reason",
  "produced_by", "parameter_value", "confidential", "in_public_folder",
  names(anchors),
  "n_paper_outputs_downstream", "n_intermediate_outputs_downstream", "n_extra_outputs_downstream"
)
inventory <- curated[, ..col_order]
kind_order <- c("file target", "in-command read", "upstream (before-targets)", "parameter")
inventory[, kind_rank := match(input_kind, kind_order)]
setorder(inventory, category, kind_rank, input_id)
inventory[, kind_rank := NULL]

fwrite(inventory, file.path(inv_dir, "data_inventory.csv"))
message(
  "Wrote ", nrow(inventory), " rows to ", file.path(inv_dir, "data_inventory.csv"),
  if (length(missing_curated)) paste0(" (", length(missing_curated), " pipeline inputs have no row in data_inventory.csv)") else ""
)
