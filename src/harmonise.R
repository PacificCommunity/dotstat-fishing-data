# Map the common long form onto the DSD_SAM_CATCH structure.
#
# Nothing here knows which software produced a row: the ingest modules have
# already reconciled the two schemas.

# Unit of measure per indicator. Values are local to this dataflow; the
# UNIT_MEASURE attribute is Conditional and uncoded in DSD_SAM_CATCH, and the
# data already loaded uses these codes.
indicator_units <- c(
  f        = "I",   # instantaneous rate
  obs      = "Q",   # model quantity
  pred     = "Q",
  sb       = "T",   # tonnes
  tb       = "T",
  sbf0     = "T",
  catch    = "T",
  n        = "NI",  # number of individuals
  rec      = "NR",  # number of recruits
  dep      = "R",   # ratio
  dep_sb0  = "R",
  sb_sbmsy = "R",
  f_fmsy   = "R"
)

# Extensive quantities, for which a sex total is the sum over sexes. Fishing
# mortality is a rate and is deliberately excluded: summing it is meaningless.
#
# Only rows that carry a sex are summed, so the sex-free totals that Stock
# Synthesis reports in summary.csv and timeseries_area.csv are left alone.
sex_summable_indicators <- c("tb", "n")

# COMMENT carries nothing at present. The note about Stock Synthesis numbers
# being reported in thousands is gone: the scaling is confirmed, so the values
# are converted at ingest instead, and a data attribute repeated identically
# across thousands of observations was the wrong instrument for what is a
# statement about how a slice of the data was produced. That belongs in the
# referential metadata, keyed on the slice it describes.

# Build the assessment-scoped AREA code.
#
# A single-region assessment has no regional breakdown to offer: its one region
# is the whole stock, so every value is already the total and is coded _T. That
# keeps it comparable with the other assessments, whose stock-wide values are
# also _T. Coding it as a region instead would be defensible in isolation but
# would hide the assessment from any cross-species view filtered on _T, which is
# the view this dataflow exists to support.
#
# For a multi-region assessment, a missing area column or an "all" value means
# aggregated across regions, which is likewise _T.
build_area <- function(area, assessment) {
  prefix <- assessment$assessment
  if (assessment$n_regions == 1L) {
    return("_T")
  }
  if_else(
    !is.na(area) & str_detect(area, "^[0-9]+$"),
    paste(prefix, area, sep = "_"),
    "_T"
  )
}

harmonise <- function(long_df, assessment, fishery_lookup) {
  prefix <- assessment$assessment

  long_df |>
    # The fishery's region comes from upstream metadata, not from the row, so
    # FISHERY codes stay stable across sources that omit the area column.
    left_join(fishery_lookup, by = "fishery") |>
    mutate(
      YEAR_MODEL = assessment$year,
      SPECIES = assessment$species,
      FREQ = if_else(is.na(season), "A", "Q"),
      TIME_PERIOD = if_else(
        is.na(season),
        as.character(year),
        # SDMx quarterly format, YYYY-Qn
        paste(as.character(year), season, sep = "-Q")
      ),
      AREA = build_area(area, assessment),
      FISHERY = if_else(
        !is.na(fishery) & !is.na(fishery_area),
        paste(prefix, fishery_area, fishery, sep = "_"),
        "_T"
      ),
      # Age indices carry their unit, because they are not comparable across
      # assessments: YFT, BET and SKJ index ages in quarters while ALB, OCS and
      # SWO index them in years, so a bare "4" would mean one year in one
      # assessment and four years in another.
      AGE = if_else(is.na(age), "_T", paste0(assessment$age_unit, age)),
      SEX = replace_na(sex, "_T"),
      STAGE = replace_na(stage, "_T"),
      UNIT_MEASURE = unname(indicator_units[INDICATOR]),
      COMMENT = "",
      OBS_STATUS = "",
      # Uncertainty on the observed index, where the source reports it.
      ERROR_TYPE = if_else(!is.na(se) & INDICATOR == "obs", "SE", ""),
      ERROR_VAL = if_else(!is.na(se) & INDICATOR == "obs", se, NA_character_)
    ) |>
    select(
      YEAR_MODEL, SPECIES, FREQ, TIME_PERIOD,
      AREA, FISHERY, AGE, SEX, STAGE, INDICATOR,
      OBS_VALUE, UNIT_MEASURE, COMMENT, OBS_STATUS, ERROR_TYPE, ERROR_VAL
    ) |>
    distinct()
}

# Add SEX = _T rows for the extensive quantities, by summing over sex.
# Rows that are already _T (all MULTIFAN-CL output) are left alone.
add_sex_totals <- function(df) {
  totals <- df |>
    filter(SEX != "_T", INDICATOR %in% sex_summable_indicators) |>
    summarise(
      OBS_VALUE = sum(OBS_VALUE),
      .by = c(
        YEAR_MODEL, SPECIES, FREQ, TIME_PERIOD,
        AREA, FISHERY, AGE, STAGE, INDICATOR,
        UNIT_MEASURE, COMMENT, OBS_STATUS, ERROR_TYPE, ERROR_VAL
      )
    ) |>
    mutate(SEX = "_T")

  bind_rows(df, totals) |>
    select(
      YEAR_MODEL, SPECIES, FREQ, TIME_PERIOD,
      AREA, FISHERY, AGE, SEX, STAGE, INDICATOR,
      OBS_VALUE, UNIT_MEASURE, COMMENT, OBS_STATUS, ERROR_TYPE, ERROR_VAL
    )
}

fishery_lookup_for <- function(assessment) {
  switch(assessment$software,
    mfcl = fishery_lookup_mfcl(assessment),
    ss3 = fishery_lookup_ss3(assessment),
    stop("unknown software package: ", assessment$software)
  )
}

ingest_for <- function(assessment) {
  switch(assessment$software,
    mfcl = ingest_mfcl(assessment),
    ss3 = ingest_ss3(assessment),
    stop("unknown software package: ", assessment$software)
  )
}

# Full pipeline for one assessment.
build_assessment <- function(assessment) {
  message("Building ", assessment$assessment, " (", assessment$software, ")")
  lookup <- fishery_lookup_for(assessment)
  assessment |>
    ingest_for() |>
    harmonise(assessment, lookup) |>
    add_sex_totals()
}
