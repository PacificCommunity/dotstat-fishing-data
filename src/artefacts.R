# Generate the structural artefacts for DF_SAM_CATCH: the data structure
# definition, the dataflow, and the categorisation.
#
# These are derived from the published 1.0 artefacts, which were read from the
# disseminate endpoint rather than reconstructed from the templates, so concept
# references and annotations match production exactly.
#
# Version 2.0 because adding SEX and recoding AGE both remove structures that
# exist today, and the house rule bumps the major on a breaking change. Loading
# it means the drop-and-recreate sequence in pdh-dotstat-toolbox, not an
# incremental push.
#
# No content constraint is authored. The only one in production is
# CR_A_DF_SAM_CATCH, of type Actual, which .Stat derives from the loaded data.

dsd_version <- "2.0"
dataflow_version <- "2.0"

dsd_id <- "DSD_SAM_CATCH"
dataflow_id <- "DF_SAM_CATCH"
categorisation_id <- "CAT_SAM_CATCH"

# Dimensions in key order. SEX is inserted after AGE so the biological
# dimensions stay adjacent, which shifts STAGE and TIME_PERIOD by one.
#
# AREA uses the GEO_AREA concept and OBS_STATUS is spelled correctly here: the
# published 1.0 points at a concept literally named OBS_SATUS. Both spellings
# exist in CS_COMMON(2.0), and a new major version is the moment to stop
# propagating the typo.
dsd_dimensions <- tribble(
  ~id,           ~concept,      ~scheme,      ~scheme_version, ~codelist,               ~codelist_version, ~extra_format,
  "YEAR_MODEL",  "YEAR_MODEL",  "CS_FISHING", "1.0",           "CL_SAM_MODELLIN_YEARS", "1.0",             " minLength=\"4\" maxLength=\"4\"",
  "SPECIES",     "SPECIES",     "CS_FISHING", "1.0",           "CL_FISH_SPECIES",       "1.0",             "",
  "FREQ",        "FREQ",        "CS_COMMON",  "2.0",           "CL_COM_FREQ",           "1.0",             "",
  "INDICATOR",   "INDICATOR",   "CS_COMMON",  "2.0",           "CL_SAM_INDICATORS",     "2.0",             "",
  "AREA",        "GEO_AREA",    "CS_COMMON",  "2.0",           "CL_SAM_AREAS",          "2.0",             "",
  "FISHERY",     "FISHERY",     "CS_FISHING", "1.0",           "CL_SAM_FISHERIES",      "1.0",             "",
  "AGE",         "AGE",         "CS_FISHING", "1.0",           "CL_SAM_AGE",            "2.0",             "",
  "SEX",         "SEX",         "CS_COMMON",  "2.0",           "CL_COM_SEX",            "1.1",             "",
  "STAGE",       "STAGE",       "CS_FISHING", "1.0",           "CL_SAM_STAGE",          "1.0",             ""
)

# ERROR_TYPE and ERROR_VAL carry uncertainty on an observation, which is what
# the Stock Synthesis CPUE standard error is. It qualifies the observed index
# value rather than being a quantity in its own right, so it is an attribute
# pair rather than an indicator. This is the established SPC pattern: the
# concepts are in CS_COMMON(2.0), the codes in CL_ERROR_TYPE(1.0) where SE is
# "Standard error", and six existing SPC data structures already use it,
# including DSD_CLIMATE_CHANGE and DSD_TOURISM_ARRIVALS.
dsd_attributes <- tribble(
  ~id,            ~concept,        ~codelist,              ~codelist_version, ~attached_to, ~text_type,
  "COMMENT",      "COMMENT",       NA_character_,          NA_character_,     "measure",    NA_character_,
  "UNIT_MEASURE", "UNIT_MEASURE",  "CL_SAM_UNIT_MEASURE",  "1.0",             "INDICATOR",  NA_character_,
  "OBS_STATUS",   "OBS_STATUS",    "CL_COM_OBS_STATUS",    "1.0",             "measure",    NA_character_,
  "ERROR_TYPE",   "ERROR_TYPE",    "CL_ERROR_TYPE",        "1.0",             "measure",    NA_character_,
  "ERROR_VAL",    "ERROR_VAL",     NA_character_,          NA_character_,     "measure",    "Double"
)

dsd_name_en <- "DSD for time based catch related fish stock assessment modelling dataflows"
dsd_name_fr <- "DSD pour les flux de données fondées sur la modélisation de l’évaluation des stocks de poisson en fonction des prises au fil du temps"

# The dataflow now carries an oceanic whitetip shark assessment, which is
# neither a tuna nor a billfish, so the title and description widen to match.
df_name_en <- "Fish stock assessment of Tuna, Billfish and Sharks in the Pacific Ocean"
df_name_fr <- "Évaluation des stocks de thon, de poisson à rostre et de requins dans l’océan Pacifique"
# The description is the most discoverable text this dataflow has. It appears in
# dataflow listings, in search, and to anything reading the API, whereas
# referential metadata sits behind a panel a user may never open. So the caveats
# that change how the numbers should be read belong here as well as there.
#
# REVIEW: the French is a new translation and should be checked before this
# reaches disseminate.
df_desc_en <- paste(
  "Estimated population dynamics from stock assessment models for tuna, billfish and sharks in the Pacific Ocean, including the Western and Central Pacific.",
  "",
  "Six assessments are included: yellowfin tuna (2023), bigeye tuna (2023), South Pacific albacore (2024) and skipjack tuna (2025), assessed with MULTIFAN-CL; and oceanic whitetip shark (2025) and Southwest Pacific swordfish (2025), assessed with Stock Synthesis. Each was published by the Pacific Community's Oceanic Fisheries Programme or, for oceanic whitetip shark, by Dragonfly Data Science, and presented to the WCPFC Scientific Committee. Source model outputs are the TAF exports of the ofp-sam-*-diagnostic repositories on GitHub.",
  "",
  "Indicators cover spawning and total biomass, biomass in the absence of fishing, depletion, recruitment, numbers at age, fishing mortality, catch, and observed and predicted CPUE indices, together with ratios to MSY-based reference points where the assessment reports them. Eight indicators are common to all six assessments; the remainder reflect what each software package produces.",
  "",
  "IMPORTANT. These are outputs of the diagnostic model, the single reference run underpinning each assessment report. Management advice rests on an uncertainty grid or model ensemble, not on this run. The ensembles do not carry full time series, so the diagnostic model is the only complete source, but stock status must not be derived from these figures: a depletion value here will not match a published stock status figure, and that is expected.",
  "",
  "Reading the dimensions. AREA and FISHERY codes are scoped to their assessment, because region and fishery numbering means different things in different models; the total code covers the whole stock. AGE codes carry their unit, Q for quarters and Y for years, since assessments do not index age the same way. SEX is disaggregated only for the Stock Synthesis assessments; the MULTIFAN-CL models are single-sex, so the total code there reflects model structure rather than missing data. Counts are harmonised to individuals across all assessments. Where an observed index carries a standard error, it is attached to the observation through ERROR_TYPE and ERROR_VAL rather than as a separate series.",
  sep = "\n"
)
df_desc_fr <- paste(
  "Dynamique des populations estimée à partir des modèles d’évaluation des stocks de thon, de poisson à rostre et de requins dans l’océan Pacifique, y compris le Pacifique occidental et central.",
  "",
  "Six évaluations sont incluses : thon jaune (2023), thon obèse (2023), germon du Pacifique Sud (2024) et listao (2025), évalués avec MULTIFAN-CL ; requin océanique (2025) et espadon du Pacifique Sud-Ouest (2025), évalués avec Stock Synthesis. Chacune a été produite par le Programme pêche hauturière de la Communauté du Pacifique ou, pour le requin océanique, par Dragonfly Data Science, et présentée au Comité scientifique de la WCPFC. Les données sources sont les exports TAF des dépôts ofp-sam-*-diagnostic sur GitHub.",
  "",
  "Les indicateurs couvrent la biomasse féconde et totale, la biomasse en l’absence de pêche, le taux d’épuisement, le recrutement, le nombre d’individus par âge, la mortalité par pêche, les prises, ainsi que les indices de CPUE observés et prévus, avec les rapports aux points de référence fondés sur le RMD lorsque l’évaluation les publie. Huit indicateurs sont communs aux six évaluations ; les autres dépendent du logiciel utilisé.",
  "",
  "IMPORTANT. Il s’agit des sorties du modèle de diagnostic, l’unique modèle de référence sur lequel s’appuie chaque rapport d’évaluation. Les avis de gestion reposent sur une grille d’incertitude ou un ensemble de modèles, et non sur ce seul modèle. Les ensembles ne produisent pas de séries temporelles complètes ; le modèle de diagnostic en est donc la seule source complète, mais l’état des stocks ne doit pas être déduit de ces chiffres.",
  "",
  "Lecture des dimensions. Les codes AREA et FISHERY sont propres à chaque évaluation, la numérotation des zones et des pêcheries n’ayant pas le même sens d’un modèle à l’autre ; le code de total couvre l’ensemble du stock. Les codes AGE portent leur unité, Q pour les trimestres et Y pour les années. La ventilation par sexe n’existe que pour les évaluations Stock Synthesis ; les modèles MULTIFAN-CL sont non sexués. Les effectifs sont harmonisés en nombre d’individus. L’erreur type d’un indice observé est portée par les attributs ERROR_TYPE et ERROR_VAL.",
  sep = "\n"
)

sdmx_header <- function(id) {
  paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n",
    "<mes:Structure ",
    "xmlns:com=\"http://www.sdmx.org/resources/sdmxml/schemas/v2_1/common\" ",
    "xmlns:mes=\"http://www.sdmx.org/resources/sdmxml/schemas/v2_1/message\" ",
    "xmlns:str=\"http://www.sdmx.org/resources/sdmxml/schemas/v2_1/structure\">\n",
    "  <mes:Header>\n",
    "    <mes:ID>", id, "</mes:ID>\n",
    "    <mes:Test>false</mes:Test>\n",
    "    <mes:Prepared>2026-07-27T00:00:00.000Z</mes:Prepared>\n",
    "    <mes:Sender id=\"", sdmx_agency, "\"/>\n",
    "    <mes:Receiver id=\"UKN\"/>\n",
    "  </mes:Header>\n",
    "  <mes:Structures>\n"
  )
}

sdmx_footer <- "  </mes:Structures>\n</mes:Structure>\n"

concept_identity <- function(concept, scheme, scheme_version, indent) {
  paste0(
    indent, "<str:ConceptIdentity>\n",
    indent, "  <Ref id=\"", concept, "\" maintainableParentID=\"", scheme,
    "\" maintainableParentVersion=\"", scheme_version, "\" agencyID=\"",
    sdmx_agency, "\" package=\"conceptscheme\" class=\"Concept\"/>\n",
    indent, "</str:ConceptIdentity>"
  )
}

enumeration <- function(codelist, version, indent, extra_format = "") {
  paste0(
    indent, "<str:LocalRepresentation>\n",
    indent, "  <str:Enumeration>\n",
    indent, "    <Ref id=\"", codelist, "\" version=\"", version,
    "\" agencyID=\"", sdmx_agency, "\" package=\"codelist\" class=\"Codelist\"/>\n",
    indent, "  </str:Enumeration>\n",
    indent, "  <str:EnumerationFormat textType=\"String\"", extra_format, "/>\n",
    indent, "</str:LocalRepresentation>"
  )
}

dimension_to_xml <- function(id, concept, scheme, scheme_version, codelist,
                             codelist_version, extra_format, position) {
  paste0(
    "            <str:Dimension id=\"", id, "\" position=\"", position, "\">\n",
    concept_identity(concept, scheme, scheme_version, "              "), "\n",
    enumeration(codelist, codelist_version, "              ", extra_format), "\n",
    "            </str:Dimension>"
  )
}

attribute_to_xml <- function(id, concept, codelist, codelist_version,
                             attached_to, text_type) {
  representation <- if (!is.na(codelist)) {
    paste0(enumeration(codelist, codelist_version, "              "), "\n")
  } else if (!is.na(text_type)) {
    paste0(
      "              <str:LocalRepresentation>\n",
      "                <str:TextFormat textType=\"", text_type, "\"/>\n",
      "              </str:LocalRepresentation>\n"
    )
  } else {
    ""
  }

  relationship <- if (attached_to == "measure") {
    paste0(
      "              <str:AttributeRelationship>\n",
      "                <str:PrimaryMeasure>\n",
      "                  <Ref id=\"OBS_VALUE\"/>\n",
      "                </str:PrimaryMeasure>\n",
      "              </str:AttributeRelationship>\n"
    )
  } else {
    paste0(
      "              <str:AttributeRelationship>\n",
      "                <str:Dimension>\n",
      "                  <Ref id=\"", attached_to, "\"/>\n",
      "                </str:Dimension>\n",
      "              </str:AttributeRelationship>\n"
    )
  }

  paste0(
    "            <str:Attribute id=\"", id, "\" assignmentStatus=\"Conditional\">\n",
    concept_identity(concept, "CS_COMMON", "2.0", "              "), "\n",
    representation, relationship,
    "            </str:Attribute>"
  )
}

build_dsd_xml <- function() {
  dims <- dsd_dimensions |>
    mutate(position = row_number()) |>
    pmap_chr(dimension_to_xml)

  time_position <- nrow(dsd_dimensions) + 1L

  attrs <- dsd_attributes |> pmap_chr(attribute_to_xml)

  paste0(
    sdmx_header(dsd_id),
    "    <str:DataStructures>\n",
    "      <str:DataStructure agencyID=\"", sdmx_agency, "\" id=\"", dsd_id,
    "\" isFinal=\"false\" urn=\"urn:sdmx:org.sdmx.infomodel.datastructure.DataStructure=",
    sdmx_agency, ":", dsd_id, "(", dsd_version, ")\" version=\"", dsd_version, "\">\n",
    "        <com:Annotations>\n",
    "          <com:Annotation>\n",
    "            <com:AnnotationTitle>urn:sdmx:org.sdmx.infomodel.metadatastructure.MetadataStructure=",
    sdmx_agency, ":MSD_COM_GENERAL(1.0)</com:AnnotationTitle>\n",
    "            <com:AnnotationType>METADATA</com:AnnotationType>\n",
    "          </com:Annotation>\n",
    "        </com:Annotations>\n",
    "        <com:Name xml:lang=\"en\">", xml_escape(dsd_name_en), "</com:Name>\n",
    "        <com:Name xml:lang=\"fr\">", xml_escape(dsd_name_fr), "</com:Name>\n",
    "        <str:DataStructureComponents>\n",
    "          <str:DimensionList id=\"DimensionDescriptor\">\n",
    paste(dims, collapse = "\n"), "\n",
    "            <str:TimeDimension id=\"TIME_PERIOD\" position=\"", time_position, "\">\n",
    concept_identity("TIME_PERIOD", "CS_COMMON", "2.0", "              "), "\n",
    "              <str:LocalRepresentation>\n",
    "                <str:TextFormat textType=\"ObservationalTimePeriod\"/>\n",
    "              </str:LocalRepresentation>\n",
    "            </str:TimeDimension>\n",
    "          </str:DimensionList>\n",
    "          <str:AttributeList id=\"AttributeDescriptor\">\n",
    paste(attrs, collapse = "\n"), "\n",
    "          </str:AttributeList>\n",
    "          <str:MeasureList id=\"MeasureDescriptor\">\n",
    "            <str:PrimaryMeasure id=\"OBS_VALUE\">\n",
    concept_identity("OBS_VALUE", "CS_COMMON", "2.0", "              "), "\n",
    "              <str:LocalRepresentation>\n",
    "                <str:TextFormat textType=\"Double\"/>\n",
    "              </str:LocalRepresentation>\n",
    "            </str:PrimaryMeasure>\n",
    "          </str:MeasureList>\n",
    "        </str:DataStructureComponents>\n",
    "      </str:DataStructure>\n",
    "    </str:DataStructures>\n",
    sdmx_footer
  )
}

# The DEFAULT annotation is the view the Data Explorer opens on, so it lists the
# modelling years actually present and pins every disaggregating dimension to
# its total, SEX included.
build_dataflow_xml <- function(registry) {
  default_years <- registry$year |> unique() |> sort() |> paste(collapse = "+")
  default_key <- paste0(
    "YEAR_MODEL=", default_years,
    ",FREQ=A,AREA=_T,FISHERY=_T,AGE=_T,SEX=_T,STAGE=_T"
  )

  paste0(
    sdmx_header(dataflow_id),
    "    <str:Dataflows>\n",
    "      <str:Dataflow agencyID=\"", sdmx_agency, "\" id=\"", dataflow_id,
    "\" isFinal=\"false\" urn=\"urn:sdmx:org.sdmx.infomodel.datastructure.Dataflow=",
    sdmx_agency, ":", dataflow_id, "(", dataflow_version, ")\" version=\"",
    dataflow_version, "\">\n",
    "        <com:Annotations>\n",
    "          <com:Annotation>\n",
    "            <com:AnnotationType>NonProductionDataflow</com:AnnotationType>\n",
    "            <com:AnnotationText xml:lang=\"en\">true</com:AnnotationText>\n",
    "          </com:Annotation>\n",
    "          <com:Annotation>\n",
    "            <com:AnnotationTitle>", xml_escape(default_key), "</com:AnnotationTitle>\n",
    "            <com:AnnotationType>DEFAULT</com:AnnotationType>\n",
    "          </com:Annotation>\n",
    "          <com:Annotation>\n",
    "            <com:AnnotationTitle>TIME_PERIOD</com:AnnotationTitle>\n",
    "            <com:AnnotationType>LAYOUT_COLUMN</com:AnnotationType>\n",
    "          </com:Annotation>\n",
    "          <com:Annotation>\n",
    "            <com:AnnotationTitle>SPECIES</com:AnnotationTitle>\n",
    "            <com:AnnotationType>LAYOUT_ROW_SECTION</com:AnnotationType>\n",
    "          </com:Annotation>\n",
    "          <com:Annotation>\n",
    "            <com:AnnotationTitle>INDICATOR</com:AnnotationTitle>\n",
    "            <com:AnnotationType>LAYOUT_ROW</com:AnnotationType>\n",
    "          </com:Annotation>\n",
    "          <com:Annotation>\n",
    "            <com:AnnotationType>LAYOUT_TIME_PERIOD_DESC</com:AnnotationType>\n",
    "          </com:Annotation>\n",
    "        </com:Annotations>\n",
    "        <com:Name xml:lang=\"en\">", xml_escape(df_name_en), "</com:Name>\n",
    "        <com:Name xml:lang=\"fr\">", xml_escape(df_name_fr), "</com:Name>\n",
    "        <com:Description xml:lang=\"en\">", xml_escape(df_desc_en), "</com:Description>\n",
    "        <com:Description xml:lang=\"fr\">", xml_escape(df_desc_fr), "</com:Description>\n",
    "        <str:Structure>\n",
    "          <Ref id=\"", dsd_id, "\" version=\"", dsd_version, "\" agencyID=\"",
    sdmx_agency, "\" package=\"datastructure\" class=\"DataStructure\"/>\n",
    "        </str:Structure>\n",
    "      </str:Dataflow>\n",
    "    </str:Dataflows>\n",
    sdmx_footer
  )
}

# Files the dataflow under the same topic as version 1.0: Industry and Services.
build_categorisation_xml <- function() {
  name <- paste0(
    "Category '", sdmx_agency, ":CAS_COM_TOPIC(1.0).IND' linking to Dataflow '",
    sdmx_agency, ":", dataflow_id, "(", dataflow_version, ")'"
  )

  paste0(
    sdmx_header(categorisation_id),
    "    <str:Categorisations>\n",
    "      <str:Categorisation agencyID=\"", sdmx_agency, "\" id=\"", categorisation_id,
    "\" isFinal=\"false\" urn=\"urn:sdmx:org.sdmx.infomodel.categoryscheme.Categorisation=",
    sdmx_agency, ":", categorisation_id, "(", dataflow_version, ")\" version=\"",
    dataflow_version, "\">\n",
    "        <com:Name xml:lang=\"en\">", xml_escape(name), "</com:Name>\n",
    "        <str:Source>\n",
    "          <Ref id=\"", dataflow_id, "\" version=\"", dataflow_version,
    "\" agencyID=\"", sdmx_agency, "\" package=\"datastructure\" class=\"Dataflow\"/>\n",
    "        </str:Source>\n",
    "        <str:Target>\n",
    "          <Ref id=\"IND\" maintainableParentID=\"CAS_COM_TOPIC\" ",
    "maintainableParentVersion=\"1.0\" agencyID=\"", sdmx_agency,
    "\" package=\"categoryscheme\" class=\"Category\"/>\n",
    "        </str:Target>\n",
    "      </str:Categorisation>\n",
    "    </str:Categorisations>\n",
    sdmx_footer
  )
}

build_artefacts <- function(registry) {
  message("Generating structural artefacts")
  dir.create(structs_xml_dir, showWarnings = FALSE, recursive = TRUE)

  artefacts <- list(
    list(id = dsd_id, version = dsd_version, xml = build_dsd_xml()),
    list(id = dataflow_id, version = dataflow_version,
         xml = build_dataflow_xml(registry)),
    list(id = categorisation_id, version = dataflow_version,
         xml = build_categorisation_xml())
  )

  walk(artefacts, \(a) {
    path <- file.path(
      structs_xml_dir,
      paste0(a$id, "+", sdmx_agency, "+", a$version, ".xml")
    )
    writeLines(a$xml, path, useBytes = TRUE)
    message("  wrote ", a$id, " v", a$version)
  })

  invisible(artefacts)
}
