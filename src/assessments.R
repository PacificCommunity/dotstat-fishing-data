# Registry of stock assessments published as TAF outputs on GitHub.
#
# This is the only file that needs editing when an assessment is added.
# Everything downstream is driven by these rows.
#
# Packages are loaded by functions.R, which data.R sources first.
#
# software    "mfcl" (MULTIFAN-CL) or "ss3" (Stock Synthesis). Selects the
#             ingest module and therefore the expected source schema.
# n_regions   number of model regions. A single-region model reports no area
#             column at all, which is a different thing from a value aggregated
#             across regions, so it is declared rather than inferred.
# age_unit    "Q" (quarters) or "Y" (years). Age indices are NOT comparable
#             across assessments: age 4 means one year for yellowfin and four
#             years for albacore. The unit is carried into the AGE code so the
#             published dimension cannot silently mix the two.

assessments <- tribble(
  ~species, ~year,  ~software, ~n_regions, ~age_unit,
  "YFT",    "2023", "mfcl",    5L,         "Q",
  "BET",    "2023", "mfcl",    9L,         "Q",
  "ALB",    "2024", "mfcl",    2L,         "Y",
  "SKJ",    "2025", "mfcl",    8L,         "Q",
  "OCS",    "2025", "ss3",     1L,         "Y",
  "SWO",    "2025", "ss3",     2L,         "Y"
) |>
  mutate(
    repo = paste("ofp-sam", str_to_lower(species), year, "diagnostic", sep = "-"),
    assessment = paste(year, species, sep = "_")
  )

# Species labels. English names and the French of the existing four are taken
# verbatim from the published CL_FISH_SPECIES so regeneration does not reword
# codes that are already loaded.
#
# fr_du and fr_de carry the French genitive forms the published area and fishery
# labels use ("Zones de modelisation du thon jaune", "Pecheries de thon jaune"),
# because the correct article varies by species and cannot be derived.
#
# REVIEW: the French for SKJ, OCS and SWO is new and needs checking before
# upload. "Listao" is the FAO French name for Katsuwonus pelamis.
species_labels <- tribble(
  ~species, ~name_en,                 ~name_fr,             ~fr_du,                   ~fr_de,               ~scientific,
  "TUN",    "Tuna",                   "Thon",               "du thon",                "de thon",            "Thunnini",
  "YFT",    "Yellowfin Tuna",         "Thon jaune",         "du thon jaune",          "de thon jaune",      "Thunnus albacares",
  "ALB",    "Albacore Tuna",          "Germon",             "du germon",              "de germon",          "Thunnus alalunga",
  "BET",    "Bigeye Tuna",            "Thon obèse",    "du thon obèse",     "de thon obèse", "Thunnus obesus",
  "SKJ",    "Skipjack Tuna",          "Listao",             "du listao",              "de listao",          "Katsuwonus pelamis",
  "OCS",    "Oceanic Whitetip Shark", "Requin océanique", "du requin océanique", "de requin océanique", "Carcharhinus longimanus",
  "SWO",    "Swordfish",              "Espadon",            "de l’espadon",      "d’espadon",     "Xiphias gladius"
)

species_names <- set_names(species_labels$name_en, species_labels$species)

# Source files expected per software package.
#
# Optional sources are those a valid model may legitimately not produce: ALB 2024
# is an annual model and so has no f_season, and only SWO reports area-resolved
# fishing mortality and area time series. A missing mandatory source is an error
# rather than a silently short result.
mfcl_sources <- tribble(
  ~source,        ~optional,
  "biomass",      FALSE,
  "catch",        FALSE,
  "cpue",         FALSE,
  "f_aggregate",  FALSE,
  "f_annual",     FALSE,
  "f_season",     TRUE,
  "f_stage",      FALSE,
  "natage",       FALSE,
  "summary",      FALSE
)

ss3_sources <- tribble(
  ~source,             ~optional,
  "biomass",           FALSE,
  "catch",             FALSE,
  "cpue",              FALSE,
  "natage",            FALSE,
  "summary",           FALSE,
  "fishmort",          TRUE,
  "f_age",             TRUE,
  "f_area",            TRUE,
  "timeseries_area",   TRUE
)

sources_for <- function(software) {
  switch(software,
    mfcl = mfcl_sources,
    ss3 = ss3_sources,
    stop("unknown software package: ", software)
  )
}
