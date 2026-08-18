# Generate the SDMx codelists that DF_SAM_CATCH depends on.
#
# Codelists are derived from the ingested data plus upstream fishery metadata,
# so adding an assessment to the registry and rerunning produces complete files.
# This replaces the previous append-by-hand approach.
#
# Two outputs per codelist:
#   structs/csv/<ID>.csv                 readable and diffable in git
#   structs/sdmx/<ID>+SPC+<VERSION>.xml  SDMX-ML 2.1, the upload format
#
# Every code carries an English and a French name, because PDH.Stat codelists
# are bilingual and uploading English-only artefacts would strip the French
# labels from codes that already have them. English and French for codes that
# already exist are reproduced verbatim from the published codelists.
#
# Agency, two-part versioning and the {ID}+{AGENCY}+{VERSION}.xml filename all
# follow the pdh-dotstat-toolbox conventions.

sdmx_agency <- "SPC"

structs_csv_dir <- "structs/csv"
structs_xml_dir <- "structs/sdmx"

# Versions are two-part M.m and a breaking change bumps the major.
#
# Two codelists break and so bump the major.
#
# CL_SAM_AGE: its codes are recoded from bare numbers to the unit-prefixed form,
# so codes that exist today disappear.
#
# CL_SAM_INDICATORS and CL_SAM_AREAS: both are additive against what is
# published, so 1.0 in place would be correct for a first production load. They
# are versioned anyway because a codelist is shared across data structures, and
# .Stat refuses to initialise any dataflow whose components have lost a code
# since data was loaded against them anywhere in that dataspace. A dataspace
# that has seen an intermediate version of these codelists will otherwise block
# the load, which is exactly what happened in development. Versioning makes the
# bundle load-order independent and leaves 1.0 untouched for DSD_SAM_CATCH(1.0).
#
# Everything else only gains codes or changes labels, which isFinal="false"
# permits in place. Removal never is, whatever isFinal says.
# CL_SAM_UNIT_MEASURE is reproduced unchanged from the published 1.0.
codelist_versions <- c(
  CL_SAM_MODELLIN_YEARS = "1.0",
  CL_FISH_SPECIES       = "1.0",
  CL_SAM_INDICATORS     = "2.0",
  CL_SAM_AREAS          = "2.0",
  CL_SAM_FISHERIES      = "1.0",
  CL_SAM_AGE            = "2.0",
  CL_SAM_STAGE          = "1.0",
  CL_SAM_UNIT_MEASURE   = "1.0"
)

cl_version <- function(codelist_id) unname(codelist_versions[codelist_id])

# Clear generated output before writing.
#
# Artefact filenames carry their version, so a version bump leaves the previous
# file behind rather than overwriting it. That matters because the toolbox
# uploader takes a folder and globs *.xml, so a stale CL_SAM_AGE(1.0) sitting
# next to CL_SAM_AGE(2.0) would be pushed alongside it.
reset_structs_dirs <- function() {
  for (dir in c(structs_csv_dir, structs_xml_dir)) {
    if (dir.exists(dir)) {
      unlink(list.files(dir, pattern = "[.](csv|xml)$", full.names = TRUE))
    }
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  }
}

# Codelist identifiers, as registered against DSD_SAM_CATCH. CL_SAM_MODELLIN_YEARS
# really is spelled truncated in production.
codelist_ids <- c(
  YEAR_MODEL = "CL_SAM_MODELLIN_YEARS",
  SPECIES    = "CL_FISH_SPECIES",
  INDICATOR  = "CL_SAM_INDICATORS",
  AREA       = "CL_SAM_AREAS",
  FISHERY    = "CL_SAM_FISHERIES",
  AGE        = "CL_SAM_AGE",
  STAGE      = "CL_SAM_STAGE",
  # An attribute rather than a dimension, but it is coded and therefore
  # validated and regenerated the same way.
  UNIT_MEASURE = "CL_SAM_UNIT_MEASURE"
)

# Codelist titles, verbatim from the published artefacts.
codelist_titles <- tribble(
  ~id,                     ~name_en,                                                      ~name_fr,
  "CL_SAM_MODELLIN_YEARS", "Codelist for modelling years in SAM CATCH dataflows",          "Liste de codes pour les années de modélisation dans les flux de données fondées sur la gestion de l’évaluation des stocks en fonction des prises",
  "CL_FISH_SPECIES",       "Codes for fish species",                                      "Codes pour les espèces de poissons",
  "CL_SAM_INDICATORS",     "Codelist for fish stocktake assessment modelling indicators",  "Liste de codes pour la modélisation visant à évaluer le bilan des stocks de poissons – Indicateurs",
  "CL_SAM_AREAS",          "Codelist for fish stocktake modelling areas",                  "Liste de codes pour la modélisation visant à dresser le bilan des stocks de poissons – Zones",
  "CL_SAM_FISHERIES",      "Codelist for fish stocktake assessment modelling fisheries",   "Liste de codes pour la modélisation visant à évaluer le bilan des stocks de poissons – Pêcheries",
  "CL_SAM_AGE",            "Age of fish for SAM dataflows",                                "Âge des poissons pour les flux de données relatives à la gestion de l’évaluation des stocks",
  "CL_SAM_STAGE",          "Codelist for fish stocktake assessment modelling life stage",  "Liste de codes pour la modélisation visant à évaluer le bilan des stocks de poissons – Stade biologique",
  "CL_SAM_UNIT_MEASURE",   "Unit of measures for fish stocktake assessment modelling dataflows", "Unités de mesure pour les flux de données fondées sur la modélisation de l’évaluation des stocks de poissons"
)

# Units, reproduced verbatim from the published CL_SAM_UNIT_MEASURE(1.0). The
# five new indicators all map onto codes that already exist, so this codelist
# needs no new entries; it is regenerated only so the bundle is self-contained
# and so the data can be validated against it.
unit_measure_codes <- tribble(
  ~id,  ~name_en,                ~name_fr,                  ~description,
  "T",  "tonnes",                "tonnes",                  "",
  "Q",  "model quantity",        "quantité dans le modèle", "",
  "I",  "instantaneous rate",    "taux instantané",        "",
  "NI", "number of individuals", "nombre d’individus",     "",
  "NR", "number of recruits",    "nombre de recrues",       "",
  "R",  "ratio",                 "ratio",                   ""
)

# Indicators. The first ten are published; English and French are reproduced
# exactly as they appear in CL_SAM_INDICATORS.
#
# REVIEW: the French for the five new indicators is new and needs checking.
indicator_codes <- tribble(
  ~id,        ~name_en,                                     ~name_fr,                                       ~description,                                        ~description_fr,
  "sb",       "Spawning biomass",                           "Biomasse féconde",
  "Model-estimated biomass of individuals capable of reproduction.",
  "Biomasse des individus capables de se reproduire, estimée par le modèle.",
  "tb",       "Total biomass",                              "Biomasse totale",
  "Model-estimated biomass of the whole population, all ages and both sexes.",
  "Biomasse de l’ensemble de la population, tous âges et les deux sexes, estimée par le modèle.",
  "sbf0",     "Spawning biomass in the absence of fishing", "Biomasse féconde en l’absence de toute pêche",
  "Spawning biomass the model estimates for the same year had the stock never been fished. This baseline moves from year to year with recruitment.",
  "Biomasse féconde estimée par le modèle pour la même année en l’absence de toute pêche. Cette référence varie d’une année à l’autre selon le recrutement.",
  # The clarifier is deliberate. Without it, "Catch" reads as the official
  # logbook-derived catch statistic, which this is not. Raised in review by the
  # assessment authors as the highest-risk wording in the release.
  "catch",    "Catch (model estimate)",                     "Prise (estimation du modèle)",
  "Catch as estimated by the stock assessment model. These are model outputs and can differ from the official catch statistics compiled from logbooks, which are published by WCPFC at https://www.wcpfc.int/scientific-data",
  "Prise estimée par le modèle d’évaluation des stocks. Il s’agit de résultats de modélisation, qui peuvent différer des statistiques officielles de capture établies à partir des livres de bord et publiées par la WCPFC à l’adresse https://www.wcpfc.int/scientific-data",
  "obs",      "Observed catch rate",                        "Taux de capture observé",
  "Observed CPUE index, catch per unit of fishing effort, as supplied to the model. Each value carries a standard error in ERROR_VAL.",
  "Indice de CPUE observé, capture par unité d’effort de pêche, tel que fourni au modèle. Chaque valeur est accompagnée d’une erreur type dans ERROR_VAL.",
  "pred",     "Predicted catch rate",                       "Taux de capture prévu",
  "Model-predicted CPUE index, catch per unit of fishing effort. The model’s fit to the observed index.",
  "Indice de CPUE prédit par le modèle, capture par unité d’effort de pêche. Ajustement du modèle à l’indice observé.",
  "f",        "Fishing mortality",                          "Mortalité par pêche",
  "Model-estimated instantaneous fishing mortality rate. A rate rather than a quantity, so it is never summed across sexes, areas or fisheries.",
  "Taux instantané de mortalité par pêche estimé par le modèle. S’agissant d’un taux et non d’une quantité, il n’est jamais additionné entre sexes, zones ou pêcheries.",
  "n",        "Numbers at age",                             "Nombre d’individus en fonction de l’âge",
  "Model-estimated number of individuals by age class, in individuals. Stock Synthesis assessments report thousands and are converted on ingestion.",
  "Nombre d’individus par classe d’âge estimé par le modèle, exprimé en individus. Les évaluations Stock Synthesis les déclarent en milliers et sont converties lors de l’intégration.",
  "rec",      "Recruitment",                                "Recrutement",
  "Model-estimated number of individuals entering the population each period, at the youngest age the model tracks.",
  "Nombre d’individus entrant dans la population à chaque période, au plus jeune âge suivi par le modèle, estimé par le modèle.",
  "dep",      "Depletion ratio sb/sbf0",                    "Taux d’épuisement Bf/BfF=0",
  "Spawning biomass relative to the spawning biomass estimated for the same year with no fishing. The denominator moves from year to year with recruitment. Not comparable with dep_sb0.",
  "Biomasse féconde rapportée à la biomasse féconde estimée pour la même année en l’absence de pêche. Le dénominateur varie d’une année à l’autre selon le recrutement. Non comparable à dep_sb0.",
  "sb_sbmsy", "Spawning biomass relative to SBmsy",         "Biomasse féconde rapportée à SBmsy",
  "Spawning biomass relative to the spawning biomass that would support maximum sustainable yield.",
  "Biomasse féconde rapportée à la biomasse féconde permettant le rendement maximal durable.",
  "f_fmsy",   "Fishing mortality relative to Fmsy",         "Mortalité par pêche rapportée à Fmsy",
  "Fishing mortality relative to the fishing mortality that would produce maximum sustainable yield.",
  "Mortalité par pêche rapportée à la mortalité par pêche produisant le rendement maximal durable.",
  "dep_sb0",  "Depletion ratio sb/sb0",                     "Taux d’épuisement Bf/Bf0",
  "Spawning biomass relative to the static unfished equilibrium, a constant baseline. Measured differently from dep, whose baseline moves year to year, and the two must not be compared.",
  "Biomasse féconde rapportée à l’équilibre statique en l’absence de pêche, référence constante. Mesure différente de dep, dont la référence varie d’une année à l’autre; les deux ne doivent pas être comparées."
)

stage_codes <- tribble(
  ~id,        ~name_en,   ~name_fr,     ~description,
  "_T",       "Total",    "Total",      "",
  "juvenile", "Juvenile", "Juvénile", "",
  "adult",    "Adult",    "Adulte",     ""
)

total_code <- tibble(
  id = "_T", name_en = "Total", name_fr = "Total", description = ""
)

# Codes actually present in the built data, so nothing is invented and nothing
# in use is missed.
observed_values <- function(all_data, column) {
  all_data[[column]] |>
    unique() |>
    discard(is.na) |>
    sort()
}

build_year_codelist <- function(all_data) {
  tibble(id = observed_values(all_data, "YEAR_MODEL")) |>
    mutate(name_en = id, name_fr = id, description = "", parent = NA_character_)
}

build_species_codelist <- function(all_data) {
  used <- observed_values(all_data, "SPECIES")
  species_labels |>
    filter(species %in% c(used, "TUN")) |>
    transmute(
      id = species, name_en, name_fr,
      description = scientific, parent = NA_character_
    )
}

build_indicator_codelist <- function(all_data) {
  used <- observed_values(all_data, "INDICATOR")
  missing <- setdiff(used, indicator_codes$id)
  if (length(missing) > 0) {
    stop("indicators present in data but undescribed: ",
         paste(missing, collapse = ", "), call. = FALSE)
  }
  indicator_codes |>
    filter(id %in% used) |>
    mutate(parent = NA_character_)
}

build_stage_codelist <- function(all_data) {
  used <- observed_values(all_data, "STAGE")
  stage_codes |>
    filter(id %in% used) |>
    mutate(parent = NA_character_)
}

# AGE codes carry their unit: Q for quarters, Y for years. Sorted by unit and
# then numerically, so the list reads Q1, Q2, Q10 rather than Q1, Q10, Q2.
build_age_codelist <- function(all_data) {
  observed <- observed_values(all_data, "AGE") |> discard(\(x) x == "_T")

  bind_rows(
    total_code,
    tibble(id = observed) |>
      mutate(
        unit = str_sub(id, 1, 1),
        n = as.integer(str_sub(id, 2)),
        name_en = if_else(
          unit == "Q",
          paste0("Age ", n, if_else(n == 1L, " quarter", " quarters")),
          paste0("Age ", n, if_else(n == 1L, " year", " years"))
        ),
        # French takes the singular after zero as well as after one.
        name_fr = if_else(
          unit == "Q",
          paste0("Âge ", n, if_else(n <= 1L, " trimestre", " trimestres")),
          paste0("Âge ", n, if_else(n <= 1L, " an", " ans"))
        ),
        description = ""
      ) |>
      arrange(unit, n) |>
      select(id, name_en, name_fr, description)
  ) |>
    mutate(parent = NA_character_)
}

# AREA and FISHERY are hierarchical: each assessment is a parent code, its
# regions and fisheries are children. This matches the codes already in
# production (2023_BET_1, 2023_BET_1_19). Label wording follows the published
# artefacts, including the French genitive forms.
build_area_codelist <- function(all_data, registry) {
  # Only assessments that actually resolve to regions get a parent code. A
  # single-region assessment publishes everything as _T and so contributes no
  # area codes at all.
  with_regions <- all_data |>
    filter(AREA != "_T") |>
    distinct(SPECIES, YEAR_MODEL) |>
    transmute(assessment = paste(YEAR_MODEL, SPECIES, sep = "_")) |>
    pull(assessment)

  parents <- registry |>
    filter(assessment %in% with_regions) |>
    left_join(species_labels, by = "species") |>
    transmute(
      id = assessment,
      name_en = paste0(name_en, " modelling areas ", year),
      name_fr = paste0("Zones de modélisation ", fr_du, ", ", year),
      description = "",
      parent = NA_character_
    )

  children <- all_data |>
    distinct(AREA, SPECIES, YEAR_MODEL) |>
    filter(AREA != "_T") |>
    left_join(species_labels, by = c("SPECIES" = "species")) |>
    transmute(
      id = AREA,
      region = str_extract(AREA, "[^_]+$"),
      parent = paste(YEAR_MODEL, SPECIES, sep = "_"),
      # One label style throughout. Production currently mixes
      # "Area 1 (2023 - YFT)" with "Area 1 (BET 2023)", and mislabels
      # 2024_ALB_2 as "Area 1".
      name_en = paste0("Area ", region, " (", YEAR_MODEL, " - ", SPECIES, ")"),
      name_fr = paste0("Zone ", region, " (", YEAR_MODEL, " – ", name_fr, ")"),
      description = ""
    ) |>
    arrange(parent, as.integer(region)) |>
    select(id, name_en, name_fr, description, parent)

  bind_rows(parents, children, mutate(total_code, parent = NA_character_))
}

build_fishery_codelist <- function(all_data, lookups) {
  parents <- lookups |>
    distinct(assessment, species, year) |>
    left_join(species_labels, by = "species") |>
    transmute(
      id = assessment,
      name_en = paste0(name_en, " Fisheries - ", year),
      name_fr = paste0("Pêcheries ", fr_de, " – ", year),
      description = "",
      parent = NA_character_
    )

  used <- all_data |>
    distinct(FISHERY) |>
    filter(FISHERY != "_T") |>
    pull(FISHERY)

  children <- lookups |>
    mutate(id = paste(assessment, fishery_area, fishery, sep = "_")) |>
    filter(id %in% used) |>
    transmute(
      id,
      # The upstream label (`code` from fisheries.csv for MULTIFAN-CL,
      # Fleet_Name for Stock Synthesis) says which gear, flag and region the
      # fishery covers, which a bare "Fishery 1" does not.
      name_en = paste0("Fishery ", fishery, " (", label, ")"),
      name_fr = paste0("Pêcherie ", fishery, " (", label, ")"),
      description = "",
      parent = assessment,
      sort_key = as.integer(fishery)
    ) |>
    arrange(parent, sort_key) |>
    select(id, name_en, name_fr, description, parent)

  bind_rows(parents, children, mutate(total_code, parent = NA_character_))
}

# SDMX-ML 2.1 serialisation.

xml_escape <- function(x) {
  x |>
    str_replace_all("&", "&amp;") |>
    str_replace_all("<", "&lt;") |>
    str_replace_all(">", "&gt;") |>
    str_replace_all('"', "&quot;")
}

# ORDER annotation, which .Stat uses to order codes in the Data Explorer.
code_annotation <- function(order) {
  paste0(
    "        <com:Annotations>\n",
    "          <com:Annotation>\n",
    "            <com:AnnotationType>ORDER</com:AnnotationType>\n",
    "            <com:AnnotationText xml:lang=\"en\">", order, "</com:AnnotationText>\n",
    "            <com:AnnotationText xml:lang=\"fr\">", order, "</com:AnnotationText>\n",
    "          </com:Annotation>\n",
    "        </com:Annotations>"
  )
}

code_to_xml <- function(id, name_en, name_fr, parent, order,
                        description = "", description_fr = "") {
  parent_block <- if (is.na(parent) || parent == "") {
    ""
  } else {
    paste0(
      "\n        <str:Parent>\n",
      "          <Ref id=\"", xml_escape(parent), "\"/>\n",
      "        </str:Parent>"
    )
  }

  # Only when both languages are present. An English-only description would
  # publish a code that is half localised, which is worse than none.
  description_block <- if (nzchar(description) && nzchar(description_fr)) {
    paste0(
      "\n        <com:Description xml:lang=\"en\">", xml_escape(description),
      "</com:Description>",
      "\n        <com:Description xml:lang=\"fr\">", xml_escape(description_fr),
      "</com:Description>"
    )
  } else {
    ""
  }

  paste0(
    "      <str:Code id=\"", xml_escape(id), "\">\n",
    code_annotation(order), "\n",
    "        <com:Name xml:lang=\"en\">", xml_escape(name_en), "</com:Name>\n",
    "        <com:Name xml:lang=\"fr\">", xml_escape(name_fr), "</com:Name>",
    description_block,
    parent_block, "\n",
    "      </str:Code>"
  )
}

codelist_to_xml <- function(codes, codelist_id, version = cl_version(codelist_id)) {
  urn <- paste0(
    "urn:sdmx:org.sdmx.infomodel.codelist.Codelist=",
    sdmx_agency, ":", codelist_id, "(", version, ")"
  )
  title <- codelist_titles |> filter(id == codelist_id)

  # Codelists that carry no bilingual description fall back to empty, which
  # code_to_xml renders as no Description element at all.
  blank <- rep("", nrow(codes))
  code_blocks <- pmap_chr(
    list(codes$id, codes$name_en, codes$name_fr, codes$parent,
         seq_len(nrow(codes)) * 10L,
         if (is.null(codes$description)) blank else coalesce(codes$description, ""),
         if (is.null(codes$description_fr)) blank else coalesce(codes$description_fr, "")),
    code_to_xml
  )

  paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n",
    "<mes:Structure ",
    "xmlns:com=\"http://www.sdmx.org/resources/sdmxml/schemas/v2_1/common\" ",
    "xmlns:mes=\"http://www.sdmx.org/resources/sdmxml/schemas/v2_1/message\" ",
    "xmlns:str=\"http://www.sdmx.org/resources/sdmxml/schemas/v2_1/structure\">\n",
    "  <mes:Header>\n",
    "    <mes:ID>", codelist_id, "</mes:ID>\n",
    "    <mes:Test>false</mes:Test>\n",
    # Fixed timestamp: a generated-at time would make every rerun a diff.
    "    <mes:Prepared>2026-07-27T00:00:00.000Z</mes:Prepared>\n",
    "    <mes:Sender id=\"", sdmx_agency, "\"/>\n",
    "    <mes:Receiver id=\"UKN\"/>\n",
    "  </mes:Header>\n",
    "  <mes:Structures>\n",
    "    <str:Codelists>\n",
    "      <str:Codelist agencyID=\"", sdmx_agency, "\" id=\"", codelist_id,
    "\" isFinal=\"false\" urn=\"", urn, "\" version=\"", version, "\">\n",
    "        <com:Name xml:lang=\"en\">", xml_escape(title$name_en), "</com:Name>\n",
    "        <com:Name xml:lang=\"fr\">", xml_escape(title$name_fr), "</com:Name>\n",
    paste(code_blocks, collapse = "\n"), "\n",
    "      </str:Codelist>\n",
    "    </str:Codelists>\n",
    "  </mes:Structures>\n",
    "</mes:Structure>\n"
  )
}

write_codelist <- function(codes, codelist_id) {
  dir.create(structs_csv_dir, showWarnings = FALSE, recursive = TRUE)
  dir.create(structs_xml_dir, showWarnings = FALSE, recursive = TRUE)

  codes |>
    select(id, name_en, name_fr, description, any_of("description_fr"), parent) |>
    write_csv(file.path(structs_csv_dir, paste0(codelist_id, ".csv")), na = "")

  xml_path <- file.path(
    structs_xml_dir,
    paste0(codelist_id, "+", sdmx_agency, "+", cl_version(codelist_id), ".xml")
  )
  # useBytes keeps the UTF-8 French labels intact on a latin-1 locale.
  writeLines(codelist_to_xml(codes, codelist_id), xml_path, useBytes = TRUE)

  message("  wrote ", codelist_id, " v", cl_version(codelist_id),
          " (", nrow(codes), " codes)")
  invisible(codes)
}

# Build every codelist and return them keyed by dimension, so the validation
# step can check the data against exactly what was written.
build_codelists <- function(all_data, registry, lookups) {
  message("Generating codelists")
  codes <- list(
    YEAR_MODEL = build_year_codelist(all_data),
    SPECIES    = build_species_codelist(all_data),
    INDICATOR  = build_indicator_codelist(all_data),
    AREA       = build_area_codelist(all_data, registry),
    FISHERY    = build_fishery_codelist(all_data, lookups),
    AGE        = build_age_codelist(all_data),
    STAGE      = build_stage_codelist(all_data),
    UNIT_MEASURE = unit_measure_codes |> mutate(parent = NA_character_)
  )

  iwalk(codes, \(tbl, dim) write_codelist(tbl, codelist_ids[[dim]]))
  codes
}
