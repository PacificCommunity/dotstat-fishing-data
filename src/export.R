# Write upload-ready SDMX-CSV for .Stat.
#
# The files under data/ are the historic semicolon-delimited form, kept for
# continuity. .Stat rejects them outright: its importer wants SDMX-CSV, and a
# semicolon file with no structure column returns "Not Implemented".
#
# Two things here are not obvious and were learned the hard way against the
# development dataspace:
#
# ACTION is R, not M. Under Merge an omitted attribute value means "not to be
# changed", so a value written once can never be cleared by re-uploading; the
# import reads every row and reports "0 inserts, 0 updates". Under Replace an
# omitted value is nulled. This pipeline regenerates the whole dataset each run,
# so Replace is both correct and idempotent.
#
# Missing values are empty fields, never the string NA. .Stat stores "NA" as
# text in the attribute, which is why write_delim is given na = "" throughout
# and a test asserts no field is ever written as that literal.
#
# Files are zipped. The import accepts application/zip and the largest
# assessment compresses from roughly 22 MB to 2 MB.

upload_dir <- "upload"

# SDMX-CSV 2.0 column order: the structure reference and action, then the
# dimensions in DSD key order, then the measure, then the attributes.
sdmx_csv_columns <- function() {
  c("STRUCTURE", "STRUCTURE_ID", "ACTION",
    dsd_dimensions$id, "TIME_PERIOD", "OBS_VALUE", dsd_attributes$id)
}

as_sdmx_csv <- function(df) {
  df |>
    mutate(
      STRUCTURE = "dataflow",
      STRUCTURE_ID = paste0(sdmx_agency, ":", dataflow_id, "(", dataflow_version, ")"),
      ACTION = "R"
    ) |>
    select(all_of(sdmx_csv_columns()))
}

write_upload_files <- function(built) {
  message("Writing upload files")
  dir.create(upload_dir, showWarnings = FALSE, recursive = TRUE)
  unlink(list.files(upload_dir, pattern = "[.](csv|zip)$", full.names = TRUE))

  paths <- imap_chr(built, \(df, name) {
    parts <- str_split_1(name, "_")
    stem <- paste0("DF_SAM_CATCH_", parts[1], "_", parts[2])
    csv_path <- file.path(upload_dir, paste0(stem, ".csv"))

    write_csv(as_sdmx_csv(df), csv_path, na = "")

    # zip() is quiet about a missing zip binary, so check the result rather
    # than assume: an unzipped CSV still uploads, only less efficiently.
    zip_path <- file.path(upload_dir, paste0(stem, ".zip"))
    ok <- try(
      utils::zip(zip_path, csv_path, flags = "-jq9"),
      silent = TRUE
    )
    if (!inherits(ok, "try-error") && file.exists(zip_path)) {
      unlink(csv_path)
      zip_path
    } else {
      csv_path
    }
  })

  walk2(names(paths), paths, \(name, p) {
    message("  ", p, " (", round(file.size(p) / 1024), " KB)")
  })
  invisible(paths)
}
