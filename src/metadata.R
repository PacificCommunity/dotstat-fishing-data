# Generate the referential metadata for DF_SAM_CATCH.
#
# Structural artefacts say what shape the data has; this says where it came
# from, how it was produced, and how it must be read. It uploads separately from
# the data, against MSD_COM_GENERAL(1.0), which DSD_SAM_CATCH points at through
# its METADATA annotation.
#
# Output is SDMX-CSV 2.0, which is what .Stat Suite ingests for referential
# metadata, written to structs/csv/DF_SAM_CATCH_METADATA.csv.
#
# Attachment level is carried by the dimension columns, one per DSD dimension:
#
#   value   the attachment includes this dimension at this value
#   ~       the dimension is switched off, so the metadata is not attached to it
#
# All dimensions switched off means attachment at dataflow level. Per the .Stat
# documentation, dimension values "cannot be omitted or wild-carded because the
# attachment level of referential metadata attributes is not (necessarily)
# predefined (especially not in our work-around solution based on SDMX 2.1
# structures). Instead, dimension values can be switched off using the dash
# character ~". Empty and * are reserved for delete scoping and are not valid
# for merge or replace.
#
# This is why the format is CSV rather than SDMX-ML. An SDMX 2.1 GenericMetadata
# message carries attachment as a DataKey, which requires at least one KeyValue
# and so cannot express dataflow-level attachment at all. The `~` convention is
# .Stat's extension for exactly that gap.
#
# REVIEW: content is English only. PDH.Stat is bilingual and French should be
# added before publication, as it was for the codelists.

# The MSD is not named in the file: .Stat resolves it from the dataflow, via the
# METADATA annotation on DSD_SAM_CATCH that points at MSD_COM_GENERAL(1.0).
# Recorded here so the dependency is visible.
msd_urn <- "urn:sdmx:org.sdmx.infomodel.metadatastructure.MetadataStructure=SPC:MSD_COM_GENERAL(1.0)"

metadata_id <- "DF_SAM_CATCH_METADATA"

# Licence, matching the CKAN licence already applied to SPC-FAME fisheries
# datasets on the Pacific Data Hub.
data_licence <- paste(
  "Creative Commons Attribution 4.0 International (CC BY 4.0).",
  "Attribution should name the assessment authors, not only the Pacific",
  "Community. The source repositories declare no licence of their own; this",
  "covers the derived dataflow."
)

# Shared across every assessment: what the dataflow is and how it must be read.
diagnostic_caveat <- paste(
  "These are outputs of the diagnostic model, the reference run underpinning",
  "the assessment report. Management advice rests on the uncertainty grid or",
  "model ensemble, not on this single run. The ensembles do not carry full",
  "time series, because estimation uncertainty is computed only for the key",
  "reference point quantities, so the diagnostic model is the only source of",
  "complete series. Stock status must not be derived from these figures: a",
  "depletion value here will not match a published stock status figure, and",
  "that is expected."
)

# Per-assessment reports, keyed on YEAR_MODEL and SPECIES.
metadata_assessments <- tribble(
  ~species, ~year,  ~organization, ~title, ~date, ~link, ~source_comment, ~processing, ~revision,

  "YFT", "2023",
  "Pacific Community, Oceanic Fisheries Programme, with TeTakina Ltd and a private consultant. Lead authors A. Magnusson and J. Day.",
  "Stock assessment of yellowfin tuna in the Western and Central Pacific Ocean: 2023, WCPFC-SC19-2023/SA-WP-04. No recommended citation is stated in the report.",
  "2023-09-15",
  "https://meetings.wcpfc.int/node/19352 and https://github.com/PacificCommunity/ofp-sam-yft-2023-diagnostic",
  "Five model regions, 37 fisheries, 1952 to 2021, quarterly time step, 40 quarterly age classes, single-sex. The report text gives 41 fisheries, which is the count for the abandoned nine-region structure; Table 1 and the outputs give 37.",
  "MULTIFAN-CL 2.2.2.0 with FLR4MFCL 1.6.11, exported through the TAF framework. Reshaped into the DSD structure: measures pivoted to INDICATOR and OBS_VALUE, absent dimensions set to the total code, area and fishery codes scoped to the assessment, age codes prefixed Q for quarters.",
  "Report revised three times, most recently 2026-05-26. Revision 2 corrected annual recruitment values, previously plotted as a seasonal average rather than a sum, a factor of four. Source repositories are updated in place after publication.",

  "BET", "2023",
  "Pacific Community, Oceanic Fisheries Programme, with TeTakina Ltd and a private consultant. Lead authors J. Day and A. Magnusson.",
  "Stock assessment of bigeye tuna in the western and central Pacific Ocean: 2023, WCPFC-SC19-2023/SA-WP-05. No recommended citation is stated in the report.",
  "2023-09-15",
  "https://meetings.wcpfc.int/node/19353 and https://github.com/PacificCommunity/ofp-sam-bet-2023-diagnostic",
  "Nine model regions, 41 fisheries, 1952 to 2021, quarterly time step, 40 quarterly age classes, single-sex. Bigeye has the least tagging data of the three tropical tunas.",
  "MULTIFAN-CL 2.2.2.0 with FLR4MFCL 1.6.11, exported through the TAF framework. Reshaped as for the other MULTIFAN-CL assessments.",
  "Report at revision 2, 2023-09-15, which corrected annual recruitment values by a factor of four. Source repositories are updated in place after publication.",

  "ALB", "2024",
  "Pacific Community, Oceanic Fisheries Programme, with consultants to SPC and the Inter-American Tropical Tuna Commission. Lead author T. Teears.",
  "Stock Assessment of South Pacific Albacore: 2024, WCPFC-SC20-2024/SA-WP-02 Rev.03. No recommended citation is stated in the report.",
  "2024-08-14",
  "https://meetings.wcpfc.int/node/23119 and https://github.com/PacificCommunity/ofp-sam-alb-2024-diagnostic",
  "Two model regions, 20 fisheries, 1954 to 2022, annual time step, 12 annual age classes, single-sex. Uses conditional age-at-length from 654 otolith samples and deliberately excludes tagging data used in the 2021 assessment.",
  "MULTIFAN-CL 2.2.7.0 with FLR4MFCL 1.6.14, exported through the TAF framework. Age codes prefixed Y for years, this being an annual model.",
  "Report at revision 3. Source repositories are updated in place after publication.",

  "SKJ", "2025",
  "Pacific Community, Oceanic Fisheries Programme, with Te Takina and Shearwater Analytics Ltd. Lead author T. Teears.",
  "WCPO skipjack tuna stock assessment, WCPFC-SC21-2025/SA-WP-02 Rev.03. No recommended citation is stated in the report.",
  "2025-08-14",
  "https://meetings.wcpfc.int/node/26679 and https://github.com/PacificCommunity/ofp-sam-skj-2025-diagnostic",
  "Eight model regions, 42 fisheries, 1972 to 2024, quarterly time step, 16 quarterly age classes, single-sex. Tag mixing assumptions are the dominant source of uncertainty in stock status.",
  "MULTIFAN-CL 2.2.7.6 with FLR4MFCL 1.7.2, exported through the TAF framework. Age codes prefixed Q for quarters.",
  "Report at revision 3. This repository still publishes the pre-March-2025 column names, ssb in biomass.csv and t in catch.csv, where the 2023 repositories were updated; the reader accepts both spellings.",

  "OCS", "2025",
  "Dragonfly Data Science, Wellington. Authors P. Neubauer and K. Large. Funded by the WCPFC, with data provided and drafts reviewed by the Pacific Community.",
  "Neubauer, Philipp; Large, Kath (2025). Stock assessment of oceanic whitetip shark in the Western and Central Pacific Ocean 2025, 82 pages. WCPFC-SC21-2025/SA-WP-08-Rev1. Report to the WCPFC Scientific Committee, Twenty-first Regular Session, 13-21 August 2025.",
  "2025-07-31",
  "https://meetings.wcpfc.int/node/26650 and https://github.com/PacificCommunity/ofp-sam-ocs-2025-diagnostic",
  "Single region, three extraction fisheries and two index fisheries, 1995 to 2023, ages in years. The catch history is reconstructed from a spatial model rather than observed. The report states no age structure or sex structure, although the outputs are sex-disaggregated.",
  "Stock Synthesis 3.30.22.1, exported through the TAF framework. Numbers at age and recruitment converted from thousands of individuals to individuals. Because this is a single-region model, the one region is coded as region 1 rather than as an aggregate.",
  "Report at revision 1. Source repositories are updated in place after publication.",

  "SWO", "2025",
  "Pacific Community, Oceanic Fisheries Programme, with TeTakina Ltd and a private consultant. Lead author J. Day. Conditional age-at-length data are CSIRO otolith readings provided by Jess Farley.",
  "Stock assessment of Southwest Pacific swordfish, WCPFC-SC21-2025/SA-WP-05 Rev.03. No recommended citation is stated in the report.",
  "2025-08-18",
  "https://meetings.wcpfc.int/node/26681 and https://github.com/PacificCommunity/ofp-sam-swo-2025-diagnostic",
  "Two model regions across six subregions, 19 extraction fisheries and two index fisheries, 1952 to 2023, quarterly time step, ages 0 to 19 in years, two-sex. The authors report that population scale is not well determined: Mohn's rho is 0.628 for spawning biomass, -0.398 for fishing mortality and 0.816 for recruitment, against their own threshold of 0.30 for strong bias. Trends are more reliable than absolute levels.",
  "Stock Synthesis 3.30.23.1, exported through the TAF framework. Numbers at age and recruitment converted from thousands of individuals to individuals. Mixed catch units in the model inputs, tonnes for EU fisheries and numbers of fish elsewhere, are normalised to tonnes by the TAF export and were verified to reconcile exactly against the reported total.",
  "Report at revision 3, which corrected a mislabelled fishing mortality axis. Source repositories are updated in place after publication."
)

# Finer reports, keyed on SPECIES and INDICATOR, for quantity-specific caveats.
metadata_slices <- tribble(
  ~species, ~indicator, ~comment,
  "OCS", "dep_sb0",
  "Depletion measured against the static unfished equilibrium, SB/SB0, not against the dynamic unfished biomass used by dep. The implied denominator is constant at 1216.4 tonnes across the whole series, where the denominator behind dep varies by 41 to 68 per cent in the MULTIFAN-CL assessments. The two are different quantities and must not be compared. This assessment reports no dynamic unfished reference anywhere in its outputs, so it has no dep.",
  "OCS", "n",
  "Converted from thousands of individuals, as reported by Stock Synthesis, to individuals, so that the series is comparable with the MULTIFAN-CL assessments and the unit code NI is accurate.",
  "SWO", "n",
  "Converted from thousands of individuals, as reported by Stock Synthesis, to individuals, so that the series is comparable with the MULTIFAN-CL assessments and the unit code NI is accurate.",
  "OCS", "rec",
  "Converted from thousands of individuals to individuals. The scale is inferred rather than separately confirmed: reported recruitment equals the sum of numbers at age 0 exactly, so it shares the natage scale.",
  "SWO", "rec",
  "Converted from thousands of individuals to individuals. The scale is inferred rather than separately confirmed: reported recruitment holds a constant ratio of 0.9254 to the sum of numbers at age 0 across all 72 years, so it shares the natage scale.",
  "OCS", "tb",
  "Reported both as an annual total and broken down by age and sex. The breakdown sums to the total exactly, which the pipeline asserts as a test.",
  "SWO", "tb",
  "Reported as an annual total, by area, and broken down by age and sex. The breakdown sums to the total exactly at both the stock and the area level, which the pipeline asserts as a test.",
  "OCS", "obs",
  "Stock Synthesis reports a standard error alongside every observed CPUE index value. It is carried as an observation attribute, ERROR_TYPE set to SE with the value in ERROR_VAL, rather than as an indicator of its own, since it qualifies the observed value rather than being a separate quantity.",
  "SWO", "obs",
  "Stock Synthesis reports a standard error alongside every observed CPUE index value. It is carried as an observation attribute, ERROR_TYPE set to SE with the value in ERROR_VAL, rather than as an indicator of its own, since it qualifies the observed value rather than being a separate quantity."
)

# SDMX-CSV 2.0 serialisation.
#
# One column per DSD dimension, in key order, each carrying either a value or
# the switch-off character. Metadata attributes follow, nested ones flattened
# with a dot.

# Switch-off marker: the dimension takes no part in the attachment. All
# dimensions switched off attaches the report at dataflow level.
md_off <- "~"

# Dimensions of DSD_SAM_CATCH(2.0) in key order, TIME_PERIOD last.
md_key_dimensions <- c(dsd_dimensions$id, "TIME_PERIOD")

# Metadata attribute columns, nested attributes flattened with a dot.
md_attribute_columns <- c(
  "DATA_SOURCE.DATA_SOURCE_ORGANIZATION",
  "DATA_SOURCE.DATA_SOURCE_TITLE",
  "DATA_SOURCE.DATA_SOURCE_LICENSE",
  "DATA_SOURCE.DATA_SOURCE_DATE",
  "DATA_SOURCE.DATA_SOURCE_LINK",
  "DATA_SOURCE.DATA_SOURCE_COMMENT",
  "DATA_PROCESSING",
  "DATA_REVISION",
  "DATA_COMMENT"
)

# One row, with every dimension switched off except those named in `keys`.
md_row <- function(keys = list(), values = list()) {
  dims <- set_names(rep(md_off, length(md_key_dimensions)), md_key_dimensions)
  for (nm in names(keys)) dims[[nm]] <- keys[[nm]]

  attrs <- set_names(rep(NA_character_, length(md_attribute_columns)),
                     md_attribute_columns)
  for (nm in names(values)) attrs[[nm]] <- values[[nm]]

  c(as.list(dims), as.list(attrs)) |> as_tibble()
}

build_metadata_csv <- function() {
  # Dataflow level: everything that is true of the whole dataflow, attached
  # with every dimension switched off.
  dataflow_row <- md_row(values = list(
    DATA_SOURCE.DATA_SOURCE_ORGANIZATION = paste(
      "Pacific Community, Oceanic Fisheries Programme, except the oceanic",
      "whitetip shark assessment, which is a Dragonfly Data Science product",
      "funded by the WCPFC. Per-assessment authorship is given on each",
      "assessment's own metadata."
    ),
    DATA_SOURCE.DATA_SOURCE_LICENSE = data_licence,
    DATA_PROCESSING = paste(
      "Stock assessment model outputs published in TAF format by the",
      "PacificCommunity ofp-sam-*-diagnostic repositories on GitHub, harvested",
      "from the main branch and reshaped into the DSD structure. Measures are",
      "pivoted to INDICATOR and OBS_VALUE, absent dimensions set to the total",
      "code, area and fishery codes scoped to their assessment because model",
      "numbering is assessment-specific, and age codes prefixed with their unit.",
      "Counts are harmonised to individuals. Software versions and",
      "assessment-specific steps are given on each assessment's own metadata."
    ),
    DATA_COMMENT = paste(
      diagnostic_caveat,
      "Age indices are not comparable across assessments unless the unit",
      "prefix matches: Q is quarters, Y is years. Sex disaggregation exists",
      "only for the Stock Synthesis assessments; MULTIFAN-CL models are",
      "single-sex, so SEX is the total code there by construction rather than",
      "through absence of data. Eight indicators are common to all six",
      "assessments; the rest reflect what each software package produces."
    )
  ))

  assessment_rows <- seq_len(nrow(metadata_assessments)) |>
    map(\(i) {
      row <- metadata_assessments[i, ]
      md_row(
        keys = list(YEAR_MODEL = row$year, SPECIES = row$species),
        values = list(
          DATA_SOURCE.DATA_SOURCE_ORGANIZATION = row$organization,
          DATA_SOURCE.DATA_SOURCE_TITLE = row$title,
          DATA_SOURCE.DATA_SOURCE_DATE = row$date,
          DATA_SOURCE.DATA_SOURCE_LINK = row$link,
          DATA_SOURCE.DATA_SOURCE_COMMENT = row$source_comment,
          DATA_PROCESSING = row$processing,
          DATA_REVISION = row$revision
        )
      )
    }) |>
    list_rbind()

  slice_rows <- seq_len(nrow(metadata_slices)) |>
    map(\(i) {
      row <- metadata_slices[i, ]
      md_row(
        keys = list(SPECIES = row$species, INDICATOR = row$indicator),
        values = list(DATA_COMMENT = row$comment)
      )
    }) |>
    list_rbind()

  bind_rows(dataflow_row, assessment_rows, slice_rows) |>
    mutate(
      STRUCTURE = "dataflow",
      STRUCTURE_ID = paste0(sdmx_agency, ":", dataflow_id, "(", dataflow_version, ")"),
      # Replace, so that regenerating and reloading is idempotent and drops
      # attributes that are no longer produced.
      ACTION = "R",
      .before = 1
    )
}

build_metadata <- function() {
  message("Generating referential metadata")
  dir.create(structs_csv_dir, showWarnings = FALSE, recursive = TRUE)

  csv <- build_metadata_csv()
  write_csv(csv, file.path(structs_csv_dir, paste0(metadata_id, ".csv")), na = "")

  levels <- csv |>
    mutate(n_off = rowSums(across(all_of(md_key_dimensions), \(x) x == md_off))) |>
    count(n_off)

  message("  wrote ", metadata_id, " (", nrow(csv), " rows: 1 at dataflow level, ",
          nrow(metadata_assessments), " per assessment, ",
          nrow(metadata_slices), " per indicator slice)")
  invisible(csv)
}
