# Build DF_SAM_CATCH data and codelists for every registered assessment.
#
#   Rscript src/data.R
#
# Outputs:
#   data/DF_FISH_CATCH_<year>_<species>.csv   one file per assessment
#   data/DF_SAM_CATCH_all.csv                 all assessments combined
#   structs/csv/<CL_ID>.csv                   codelists, readable form
#   structs/sdmx/<CL_ID>+SPC+<ver>.xml         codelists and structures, SDMX-ML 2.1
#   structs/csv/DF_SAM_CATCH_METADATA.csv     referential metadata, SDMX-CSV
#   upload/DF_SAM_CATCH_<year>_<sp>.zip       data, SDMX-CSV 2.0, ready to load
#
# Downloads are cached under .cache/; delete it to refresh from GitHub.

library(testthat)

source("src/functions.R")
source("src/assessments.R")
source("src/ingest_mfcl.R")
source("src/ingest_ss3.R")
source("src/harmonise.R")
source("src/codelists.R")
source("src/artefacts.R")
source("src/metadata.R")
source("src/export.R")

# The dimension key of DSD_SAM_CATCH, extended with SEX. A duplicate across
# these columns means two sources disagree about the same observation.
dimension_key <- c(
  "YEAR_MODEL", "SPECIES", "FREQ", "TIME_PERIOD",
  "AREA", "FISHERY", "AGE", "SEX", "STAGE", "INDICATOR"
)

registry <- assessments

# Codes kept in a regenerated codelist even though this dataflow never keys
# against them. TUN is already registered in CL_FISH_SPECIES and dropping it
# would withdraw a published code.
retained_codes <- c("TUN")

# One single-row tibble per assessment. Indexing by row rather than split() on a
# numeric key, because split() orders groups as text and would misalign names
# against data once the registry passes nine rows.
registry_rows <- seq_len(nrow(registry)) |>
  map(\(i) registry[i, ]) |>
  set_names(registry$assessment)

# Build each assessment, keeping results separate so each gets its own file.

built <- map(registry_rows, build_assessment)

all_data <- built |> list_rbind()

# Fishery metadata for every assessment, reused for the FISHERY codelist.

lookups <- registry_rows |>
  map(\(a) fishery_lookup_for(a) |> mutate(
    assessment = a$assessment, species = a$species, year = a$year
  )) |>
  list_rbind()

reset_structs_dirs()
codes <- build_codelists(all_data, registry, lookups)
artefacts <- build_artefacts(registry)
metadata <- build_metadata()

# Validation.

test_that("no conflicting observations are created by binding sources", {
  duplicated_keys <- all_data |>
    summarise(n = n(), .by = all_of(dimension_key)) |>
    filter(n > 1)
  expect_equal(nrow(duplicated_keys), 0)
})

test_that("every observation has a unit of measure", {
  # The previous form of this test used rlang::is_empty(), which returns
  # length(x) == 0 and so could never be TRUE for a column with rows.
  expect_equal(nrow(filter(all_data, is.na(UNIT_MEASURE) | UNIT_MEASURE == "")), 0)
})

test_that("no observation value is missing", {
  expect_equal(nrow(filter(all_data, is.na(OBS_VALUE))), 0)
})

test_that("TIME_PERIOD uses SDMx annual or quarterly format", {
  bad <- all_data |> filter(!str_detect(TIME_PERIOD, "^[0-9]{4}(-Q[1-4])?$"))
  expect_equal(nrow(bad), 0)
})

test_that("FREQ agrees with the shape of TIME_PERIOD", {
  bad <- all_data |>
    filter((FREQ == "Q") != str_detect(TIME_PERIOD, "-Q[1-4]$"))
  expect_equal(nrow(bad), 0)
})

test_that("every dimension value appears in its codelist", {
  walk(names(codes), \(dim) {
    used <- unique(all_data[[dim]])
    uncoded <- setdiff(used, codes[[dim]]$id)
    expect_equal(
      uncoded, character(0),
      info = paste(dim, "values missing from codelist:",
                   paste(uncoded, collapse = ", "))
    )
  })
})

test_that("every generated code is used by the data", {
  walk(names(codes), \(dim) {
    used <- unique(all_data[[dim]])
    # Parent codes in the hierarchical codelists group children and are never
    # keyed against directly, so they are expected to be unused.
    parents <- codes[[dim]]$id[codes[[dim]]$id %in% codes[[dim]]$parent]
    unused <- setdiff(codes[[dim]]$id, c(used, parents, retained_codes))
    expect_equal(
      unused, character(0),
      info = paste(dim, "codes generated but unused:",
                   paste(unused, collapse = ", "))
    )
  })
})

test_that("every fishery observed resolves to a known fishery code", {
  # A fishery number absent from the upstream metadata would silently collapse
  # to _T in harmonise(), quietly merging a real fishery into the total.
  known <- lookups |>
    mutate(id = paste(assessment, fishery_area, fishery, sep = "_")) |>
    pull(id)
  unresolved <- all_data |>
    filter(FISHERY != "_T", !FISHERY %in% known) |>
    distinct(FISHERY) |>
    pull(FISHERY)
  expect_equal(unresolved, character(0))
})

test_that("sex totals exist for the extensive Stock Synthesis quantities", {
  ss3_species <- registry$species[registry$software == "ss3"]
  sexed <- all_data |>
    filter(SPECIES %in% ss3_species, INDICATOR %in% sex_summable_indicators)
  expect_gt(nrow(filter(sexed, SEX == "_T")), 0)
  expect_gt(nrow(filter(sexed, SEX != "_T")), 0)
})

test_that("add_sex_totals sums extensive quantities but never rates", {
  # F is a rate; summing it over sexes would be meaningless. Tested directly on
  # a fixture, because the built data also contains legitimately sex-free F:
  # Stock Synthesis summary.csv reports an annual aggregate with no sex
  # breakdown at all, which is reported rather than computed.
  fixture <- tibble(
    YEAR_MODEL = "2025", SPECIES = "SWO", FREQ = "A", TIME_PERIOD = "2000",
    AREA = "2025_SWO_1", FISHERY = "_T", AGE = "Y3",
    SEX = c("F", "M", "F", "M"), STAGE = "_T",
    INDICATOR = c("n", "n", "f", "f"),
    OBS_VALUE = c(10, 20, 0.1, 0.3),
    UNIT_MEASURE = c("NI", "NI", "I", "I"), COMMENT = "", OBS_STATUS = "",
    ERROR_TYPE = "", ERROR_VAL = NA_character_
  )

  result <- add_sex_totals(fixture)
  totals <- result |> filter(SEX == "_T")

  expect_equal(nrow(totals), 1)
  expect_equal(totals$INDICATOR, "n")
  expect_equal(totals$OBS_VALUE, 30)
})

test_that("the generated DSD describes exactly the data that was built", {
  # Guards against the structure and the data drifting apart: a dimension added
  # to one and not the other would only surface as a rejected upload.
  # Compared as sets, because dimension_key exists for duplicate detection and
  # carries no meaningful order, whereas the DSD list is the key order.
  expect_setequal(dsd_dimensions$id, setdiff(dimension_key, "TIME_PERIOD"))
  expect_setequal(
    c(dsd_dimensions$id, "TIME_PERIOD", dsd_attributes$id, "OBS_VALUE"),
    names(all_data)
  )
})

test_that("the DSD key order extends the published 1.0 order", {
  # Version 1.0 keys on YEAR_MODEL.SPECIES.FREQ.INDICATOR.AREA.FISHERY.AGE.STAGE
  # with TIME_PERIOD last. SEX is inserted after AGE and everything else keeps
  # its relative position, so existing keys stay recognisable.
  expect_equal(
    dsd_dimensions$id,
    c("YEAR_MODEL", "SPECIES", "FREQ", "INDICATOR", "AREA", "FISHERY",
      "AGE", "SEX", "STAGE")
  )
})

test_that("every codelist the DSD enumerates is generated at the version cited", {
  cited <- bind_rows(
    dsd_dimensions |> select(codelist, codelist_version),
    dsd_attributes |> filter(!is.na(codelist)) |> select(codelist, codelist_version)
  )
  ours <- cited |> filter(codelist %in% names(codelist_versions))
  expect_equal(ours$codelist_version, unname(codelist_versions[ours$codelist]))

  # Everything else must be an external codelist we deliberately reuse rather
  # than generate. CL_ERROR_TYPE is SPC's shared uncertainty codelist, where SE
  # is "Standard error".
  external <- setdiff(cited$codelist, names(codelist_versions))
  expect_equal(
    sort(external),
    c("CL_COM_FREQ", "CL_COM_OBS_STATUS", "CL_COM_SEX", "CL_ERROR_TYPE")
  )
})

test_that("no field is written as the literal string NA", {
  # write_delim defaults to na = "NA", which .Stat stores as text rather than
  # treating as absent. Missing attributes must be empty fields.
  offenders <- all_data |>
    summarise(across(everything(), \(x) sum(as.character(x) == "NA", na.rm = TRUE))) |>
    pivot_longer(everything(), names_to = "column", values_to = "n") |>
    filter(n > 0)
  expect_equal(nrow(offenders), 0)
})

test_that("every referential metadata report keys on codes that exist", {
  # A metadata report attaches to a partial key of the dataflow. If a key value
  # is not a real code the report attaches to nothing, silently, and the caveat
  # it carries never reaches a user.
  keyed <- bind_rows(
    metadata_assessments |> transmute(YEAR_MODEL = year, SPECIES = species),
    metadata_slices |> transmute(SPECIES = species, INDICATOR = indicator)
  )

  walk(c("YEAR_MODEL", "SPECIES", "INDICATOR"), \(dim) {
    used <- keyed[[dim]] |> discard(is.na) |> unique()
    unknown <- setdiff(used, codes[[dim]]$id)
    expect_equal(
      unknown, character(0),
      info = paste("metadata keys on unknown", dim, ":",
                   paste(unknown, collapse = ", "))
    )
  })

  # And every key value must actually match observations, or the report is dead.
  walk(seq_len(nrow(metadata_slices)), \(i) {
    row <- metadata_slices[i, ]
    hits <- all_data |>
      filter(SPECIES == row$species, INDICATOR == row$indicator) |>
      nrow()
    expect_gt(hits, 0)
  })
})

test_that("age-resolved total biomass sums to the reported total", {
  # Stock Synthesis reports total biomass twice: broken down by age and sex in
  # biomass.csv, and as a single figure in summary.csv. They must agree, which is
  # the evidence that both are the same indicator rather than two quantities.
  ss3_species <- registry$species[registry$software == "ss3"]

  by_age <- all_data |>
    filter(SPECIES %in% ss3_species, INDICATOR == "tb",
           AGE != "_T", SEX == "_T") |>
    summarise(from_ages = sum(OBS_VALUE), .by = c(SPECIES, TIME_PERIOD))

  # The reported total is the row with no area, age or sex breakdown at all.
  reported <- all_data |>
    filter(SPECIES %in% ss3_species, INDICATOR == "tb",
           AGE == "_T", SEX == "_T", STAGE == "_T", FISHERY == "_T") |>
    summarise(reported = max(OBS_VALUE), .by = c(SPECIES, TIME_PERIOD))

  check <- inner_join(by_age, reported, by = c("SPECIES", "TIME_PERIOD"))
  expect_gt(nrow(check), 0)
  expect_true(all(abs(check$from_ages - check$reported) / check$reported < 1e-3))
})

test_that("age-resolved fishing mortality keeps its sex breakdown", {
  # Age-resolved F comes only from fishmort/f_age/f_area, which are always
  # sex-split, so a _T there would mean add_sex_totals had wrongly summed a rate.
  ss3_species <- registry$species[registry$software == "ss3"]
  bad <- all_data |>
    filter(SPECIES %in% ss3_species, INDICATOR == "f", AGE != "_T", SEX == "_T")
  expect_equal(nrow(bad), 0)
})

# Write outputs.

dir.create("data", showWarnings = FALSE)

iwalk(built, \(df, name) {
  parts <- str_split_1(name, "_")
  path <- paste0("data/DF_FISH_CATCH_", parts[1], "_", parts[2], ".csv")
  # na = "" so that a missing attribute is an empty field. The default writes
  # the literal string NA, which .Stat would store as text rather than absence.
  write_delim(df, path, delim = ";", na = "")
  message("  wrote ", path, " (", nrow(df), " observations)")
})

write_delim(all_data, "data/DF_SAM_CATCH_all.csv", delim = ";", na = "")

# Upload-ready SDMX-CSV, which is what .Stat actually ingests.
upload_files <- write_upload_files(built)

message(
  "\nDone: ", nrow(all_data), " observations across ",
  nrow(registry), " assessments"
)
