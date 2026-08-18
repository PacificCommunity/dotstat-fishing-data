# Ingest Stock Synthesis TAF outputs into the common long form.
#
# Contract: ingest_ss3(assessment_row) returns a tibble with columns
#   source, year, season, area, fishery, age, sex, stage, INDICATOR, OBS_VALUE
#
# Stock Synthesis capitalises its column names, carries a sex index, and splits
# fishing mortality differently from MULTIFAN-CL, so each source gets its own
# rename map rather than one global one.

# Dimension columns, common to every Stock Synthesis source.
ss3_dim_renames <- c(
  Yr = "year", Year = "year",
  Seas = "season",
  Area = "area",
  Sex = "sex",
  Age = "age",
  Fleet = "fishery",
  SE = "se"
)

# Measure columns, per source.
#
# biomass.csv holds `B`, biomass in tonnes broken down by age and sex. It is
# total biomass, not the spawning biomass time series MULTIFAN-CL puts under the
# same file name: summed over age and sex it reproduces `TB` in summary.csv
# exactly, and for SWO it reproduces timeseries_area `TB` per area in every
# area-year cell. It also carries substantial biomass at age 0, which cannot be
# spawning biomass. So it is `tb` with the AGE and SEX dimensions populated,
# rather than an indicator of its own.
ss3_measure_renames <- list(
  biomass         = c(B = "tb"),
  catch           = c(Catch = "catch"),
  # SE is the standard error of the observed index. It qualifies obs
  # rather than being a quantity of its own, so it is carried out of the
  # pivot and attached as the ERROR_VAL attribute in harmonise().
  cpue            = c(Obs = "obs", Exp = "pred"),
  natage          = c(N = "n"),
  fishmort        = c(F = "f"),
  f_age           = c(F = "f"),
  f_area          = c(F = "f"),
  timeseries_area = c(Rec = "rec", TB = "tb", SB = "sb"),
  summary = c(
    Rec = "rec", Catch = "catch", TB = "tb", SB = "sb", F = "f",
    SB_SBmsy = "sb_sbmsy", F_Fmsy = "f_fmsy",
    # SB_SBF0 is measured against dynamic unfished biomass and so matches the
    # MULTIFAN-CL definition of `dep`. SB_SB0 is measured against the static
    # unfished equilibrium and is a different quantity, kept separate.
    SB_SBF0 = "dep",
    SB_SB0  = "dep_sb0"
  )
)

# Stock Synthesis numbers sexes; the SDMx codelist uses letters. Sex 1 is female
# and sex 2 is male: verified from biology.csv, where sex 1 carries a non-zero
# maturity ogive and sex 2 is identically zero in both assessments.
ss3_sex_codes <- c("1" = "F", "2" = "M")

# Fleet labels arrive on catch.csv only; other sources carry the bare number.
ss3_fleet_name_cols <- c("Fleet_Name", "Fleet_name")

# Stock Synthesis reports numbers at age in thousands of individuals where
# MULTIFAN-CL reports individuals, confirmed with the assessment authors. The
# values are scaled here so that counts carry one unit across all six
# assessments and the UNIT_MEASURE codes NI and NR, numbers of individuals and
# of recruits, are accurate.
#
# The alternative, publishing raw values distinguished by unit, would leave a
# user who does not inspect UNIT_MEASURE comparing quantities a thousand-fold
# apart. Harmonising at ingest is the safer default.
#
# Recruitment is included on internal evidence rather than direct confirmation:
# summary.csv Rec is on the same scale as natage.csv N, exactly equal to the sum
# of numbers at age 0 for OCS and a constant 0.9254 of it for SWO across all 72
# years. Leaving rec unscaled would make it inconsistent with n inside the same
# assessment. Flagged for confirmation.
ss3_numbers_scale <- 1000
ss3_scaled_indicators <- c("n", "rec")

scale_ss3_numbers <- function(df) {
  if (!"INDICATOR" %in% names(df)) {
    return(df)
  }
  df |>
    mutate(
      OBS_VALUE = if_else(
        INDICATOR %in% ss3_scaled_indicators,
        OBS_VALUE * ss3_numbers_scale,
        OBS_VALUE
      )
    )
}

read_ss3_source <- function(source_name, repo) {
  raw <- read_taf(source_name, repo)
  if (is.null(raw) || nrow(raw) == 0) {
    return(NULL)
  }

  measures <- ss3_measure_renames[[source_name]]
  if (is.null(measures)) {
    stop("no measure mapping for Stock Synthesis source: ", source_name)
  }

  raw |>
    select(-any_of(ss3_fleet_name_cols)) |>
    apply_renames(ss3_dim_renames) |>
    apply_renames(measures) |>
    measures_to_long(unname(measures)) |>
    mutate(source = source_name) |>
    scale_ss3_numbers() |>
    # ensure_cols first, so the sex recode below has a column to work on even
    # for sources that report no sex at all (catch, summary, timeseries_area).
    ensure_cols(long_dims) |>
    mutate(sex = unname(ss3_sex_codes[as.character(sex)])) |>
    finalise_long()
}

ingest_ss3 <- function(assessment) {
  spec <- sources_for("ss3")

  loaded <- spec$source |>
    set_names() |>
    map(\(src) read_ss3_source(src, assessment$repo))

  report_missing_sources(loaded, spec, assessment)

  loaded |>
    compact() |>
    list_rbind()
}

# Fleet metadata. Both catch.csv and cpue.csv carry fleet labels and must be
# read: a Stock Synthesis model routinely has index-only fleets that land no
# catch and so never appear in catch.csv. SWO 2025 has two of them, fleets 20
# and 21, and taking catch.csv alone would collapse their CPUE series into _T.
#
# Single-region assessments report no area column at all, so the fishery sits in
# region 1 by construction.
fleet_labels_from <- function(source_name, repo) {
  raw <- read_taf(source_name, repo)
  if (is.null(raw) || nrow(raw) == 0 || !"Fleet" %in% names(raw)) {
    return(NULL)
  }

  name_col <- intersect(ss3_fleet_name_cols, names(raw))

  raw |>
    transmute(
      fishery = as.character(Fleet),
      fishery_area = if ("Area" %in% names(raw)) as.character(Area) else "1",
      label = if (length(name_col) > 0) {
        as.character(.data[[name_col[1]]])
      } else {
        paste("Fleet", as.character(Fleet))
      }
    ) |>
    distinct(fishery, .keep_all = TRUE)
}

fishery_lookup_ss3 <- function(assessment) {
  found <- c("catch", "cpue") |>
    map(\(src) fleet_labels_from(src, assessment$repo)) |>
    compact()

  if (length(found) == 0) {
    return(tibble(
      fishery = character(), fishery_area = character(), label = character()
    ))
  }

  found |>
    list_rbind() |>
    distinct(fishery, .keep_all = TRUE)
}
