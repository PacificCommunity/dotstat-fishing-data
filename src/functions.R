# Shared helpers: URL construction, cached fetching, small utilities.
#
# The tidyverse member packages are loaded individually rather than through the
# metapackage. The metapackage imports ragg, which needs systemfonts, which
# needs fontconfig development headers that a plain container will not have; the
# pipeline uses none of that graphics stack.

library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(purrr)
library(tibble)

# Local cache for downloaded TAF outputs. Several sources run to megabytes and
# the pipeline reads each one repeatedly across runs, so they are kept on disk.
# Delete the directory to force a refresh.
taf_cache_dir <- ".cache"

# URL of a raw CSV in a PacificCommunity TAF repository, latest commit on main.
taf_url <- function(object_name,
                    repo,
                    taf_phase = "output",
                    base_url = "https://raw.githubusercontent.com/PacificCommunity/") {
  paste0(
    base_url, repo, "/refs/heads/main/TAF/", taf_phase, "/", object_name, ".csv"
  )
}

# Download to cache if absent, then read. Returns NULL when the object does not
# exist upstream, so callers can distinguish absent from empty.
read_taf <- function(object_name, repo, taf_phase = "output") {
  dir.create(taf_cache_dir, showWarnings = FALSE, recursive = TRUE)
  cache_path <- file.path(
    taf_cache_dir,
    paste0(repo, "__", taf_phase, "__", object_name, ".csv")
  )

  if (!file.exists(cache_path) || file.size(cache_path) == 0) {
    url <- taf_url(object_name, repo, taf_phase)
    ok <- try(
      suppressWarnings(
        download.file(url, cache_path, quiet = TRUE, mode = "wb")
      ),
      silent = TRUE
    )
    if (inherits(ok, "try-error") || !file.exists(cache_path) ||
        file.size(cache_path) == 0) {
      unlink(cache_path)
      return(NULL)
    }
  }

  suppressMessages(read_csv(cache_path, show_col_types = FALSE))
}

# Rename columns from a named vector (names are current, values are wanted).
# Base assignment rather than dplyr::rename because Stock Synthesis ships a
# column literally called F, which is awkward to quote through tidy evaluation.
apply_renames <- function(df, mapping) {
  present <- intersect(names(mapping), names(df))
  if (length(present) > 0) {
    names(df)[match(present, names(df))] <- unname(mapping[present])
  }
  df
}

# Guarantee a column exists, so downstream code can rely on the shape.
ensure_cols <- function(df, cols, fill = NA_character_) {
  missing <- setdiff(cols, names(df))
  for (nm in missing) df[[nm]] <- fill
  df
}

# The dimension columns of the common long form produced by both ingest modules.
long_dims <- c("year", "season", "area", "fishery", "age", "sex", "stage")

# Non-dimension columns carried alongside, for values that qualify an
# observation rather than keying it. `se` is the standard error Stock Synthesis
# reports next to each observed CPUE index value.
long_extras <- c("se")

# Pivot the named measure columns into INDICATOR / OBS_VALUE, tolerating
# measures that a particular assessment does not report.
measures_to_long <- function(df, measures) {
  df |>
    pivot_longer(
      any_of(measures),
      names_to = "INDICATOR",
      values_to = "OBS_VALUE"
    )
}

# Report which declared sources actually loaded, and stop when a mandatory one
# did not. The previous pipeline wrapped reads in possibly(), so a renamed or
# withdrawn upstream file produced silently sparse output instead of an error.
report_missing_sources <- function(loaded, spec, assessment) {
  absent <- names(loaded)[map_lgl(loaded, is.null)]
  if (length(absent) == 0) {
    return(invisible(NULL))
  }

  optional <- spec$source[spec$optional]
  missing_optional <- intersect(absent, optional)
  missing_required <- setdiff(absent, optional)

  if (length(missing_optional) > 0) {
    message(
      "  ", assessment$assessment, ": optional sources absent: ",
      paste(missing_optional, collapse = ", ")
    )
  }
  if (length(missing_required) > 0) {
    stop(
      assessment$assessment, ": mandatory sources could not be read: ",
      paste(missing_required, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(NULL)
}

# Normalise the shape of an ingested source: dimensions as character, one row
# per observation, no missing values in the measure.
finalise_long <- function(df) {
  df |>
    ensure_cols(c(long_dims, long_extras)) |>
    # Extras are converted too: a source that does not report one gets the
    # character fill from ensure_cols, and binding sources together would fail
    # on a type clash otherwise.
    mutate(across(any_of(c(long_dims, long_extras)), as.character)) |>
    filter(!is.na(OBS_VALUE)) |>
    select(any_of(c("source", long_dims, long_extras, "INDICATOR", "OBS_VALUE")))
}
