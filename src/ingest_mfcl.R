# Ingest MULTIFAN-CL TAF outputs into the common long form.
#
# Contract: ingest_mfcl(assessment_row) returns a tibble with columns
#   source, year, season, area, fishery, age, sex, stage, INDICATOR, OBS_VALUE
# MULTIFAN-CL has no sex concept, so sex is always NA here and becomes _T later.

# The March 2025 upstream rename. Applied unconditionally, because it was rolled
# out retroactively and inconsistently: the 2023 repositories carry the new
# spellings while SKJ 2025 still carries the old ones. Accepting both means this
# code does not need to know which repositories have been updated.
mfcl_measure_renames <- c(
  ssb = "sb",   # biomass.csv, renamed upstream March 2025
  t   = "catch" # catch.csv, renamed upstream March 2025
)

# Measure columns to pivot, per source file.
mfcl_measures <- list(
  biomass     = c("sb", "tb"),
  catch       = c("catch"),
  cpue        = c("obs", "pred"),
  f_aggregate = c("f"),
  f_annual    = c("f"),
  f_season    = c("f"),
  f_stage     = c("f"),
  natage      = c("n"),
  summary     = c("rec", "catch", "tb", "sb", "sbf0", "dep", "f")
)

read_mfcl_source <- function(source_name, repo) {
  raw <- read_taf(source_name, repo)
  if (is.null(raw) || nrow(raw) == 0) {
    return(NULL)
  }

  measures <- mfcl_measures[[source_name]]
  if (is.null(measures)) {
    stop("no measure mapping for MULTIFAN-CL source: ", source_name)
  }

  raw |>
    apply_renames(mfcl_measure_renames) |>
    measures_to_long(measures) |>
    mutate(source = source_name) |>
    finalise_long()
}

ingest_mfcl <- function(assessment) {
  spec <- sources_for("mfcl")

  loaded <- spec$source |>
    set_names() |>
    map(\(src) read_mfcl_source(src, assessment$repo))

  report_missing_sources(loaded, spec, assessment)

  loaded |>
    compact() |>
    list_rbind()
}

# Fishery metadata: number, the upstream label, and the region the fishery sits
# in. TAF/data/fisheries.csv is authoritative for the fishery-to-region mapping,
# which keeps FISHERY codes stable even in sources that omit the area column.
fishery_lookup_mfcl <- function(assessment) {
  raw <- read_taf("fisheries", assessment$repo, taf_phase = "data")
  if (is.null(raw) || nrow(raw) == 0) {
    return(tibble(
      fishery = character(), fishery_area = character(), label = character()
    ))
  }

  raw |>
    transmute(
      fishery = as.character(fishery),
      fishery_area = as.character(area),
      # `code` is the upstream human-readable label, e.g. "1.LL.ALL.1".
      label = as.character(code)
    ) |>
    distinct(fishery, .keep_all = TRUE)
}
