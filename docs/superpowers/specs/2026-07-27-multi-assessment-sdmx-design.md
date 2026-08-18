# Design: multi-assessment ingestion and SDMx artefacts for DF_SAM_CATCH

Date: 2026-07-27
Status: approved (design), implementation in progress

## Goal

Extend the pipeline from three hand-run assessments to six, spanning two stock
assessment software packages, and produce the SDMx artefacts needed to load the
result into PDH.Stat.

## Assessments in scope

| Species | Code | Year | Software | Regions | Repository |
| --- | --- | --- | --- | --- | --- |
| Yellowfin tuna | YFT | 2023 | MULTIFAN-CL | 5 | ofp-sam-yft-2023-diagnostic |
| Bigeye tuna | BET | 2023 | MULTIFAN-CL | 9 | ofp-sam-bet-2023-diagnostic |
| Albacore tuna | ALB | 2024 | MULTIFAN-CL | 2 | ofp-sam-alb-2024-diagnostic |
| Skipjack tuna | SKJ | 2025 | MULTIFAN-CL | 8 | ofp-sam-skj-2025-diagnostic |
| Oceanic whitetip shark | OCS | 2025 | Stock Synthesis | 1 | ofp-sam-ocs-2025-diagnostic |
| Swordfish | SWO | 2025 | Stock Synthesis | 2 | ofp-sam-swo-2025-diagnostic |

All six follow `ofp-sam-<species>-<year>-diagnostic` and publish TAF outputs under
`TAF/output/` on `main`. Region counts were read from the data, not assumed.

## The target already exists in production

The dataflow is live as `SPC:DF_SAM_CATCH(1.0)` over `SPC:DSD_SAM_CATCH`, which
is what the commented-out line at `src/data.R:33` refers to. Its structure,
confirmed against the disseminate endpoint:

```
key: {YEAR_MODEL}.{SPECIES}.{FREQ}.{INDICATOR}.{AREA}.{FISHERY}.{AGE}.{STAGE}
     + TIME_PERIOD (position 9)
attributes: COMMENT, UNIT_MEASURE, OBS_STATUS (all Conditional)
measure: OBS_VALUE
```

| Dimension | Codelist |
| --- | --- |
| YEAR_MODEL | `SPC:CL_SAM_MODELLIN_YEARS(1.0)` (the ID really is truncated) |
| SPECIES | `SPC:CL_FISH_SPECIES(1.0)` |
| FREQ | `SPC:CL_COM_FREQ(1.0)` |
| INDICATOR | `SPC:CL_SAM_INDICATORS(1.0)` |
| AREA | `SPC:CL_SAM_AREAS(1.0)` |
| FISHERY | `SPC:CL_SAM_FISHERIES(1.0)` |
| AGE | `SPC:CL_SAM_AGE(1.0)` |
| STAGE | `SPC:CL_SAM_STAGE(1.0)` |

The composite `AREA` and `FISHERY` coding this repository already generates
(`2023_BET_1`, `2023_BET_1_19`, `_T`) matches production exactly and is kept.
Local output files keep their existing `data/DF_FISH_CATCH_<year>_<species>.csv`
names.

House conventions, from `pdh-dotstat-toolbox`: agency is always `SPC`, artefacts
are SDMX-ML 2.1 XML, versions are two-part `M.m` starting at `1.0` with breaking
changes bumping the major, and artefact files are named `{ID}+SPC+{VERSION}.xml`.
Shared concepts use the `CL_COM_` prefix.

## Findings that drive the design

### The column rename is not chronological

The March 2025 rename (`biomass.csv` `ssb` to `sb`, `catch.csv` `t` to `catch`)
was applied retroactively to the 2023 repositories, but SKJ 2025 still publishes
the old spellings:

| Repository | biomass measure | catch measure |
| --- | --- | --- |
| yft-2023 | `sb` | `catch` |
| bet-2023 | `sb` | `catch` |
| alb-2024 | `sb`, also `tb` | `catch` |
| skj-2025 | `ssb` | `t` |

Branching on assessment year would therefore be wrong. Both spellings are
accepted and normalised on read, so upstream repositories can be updated at any
time without touching this code.

### The two software packages emit different schemas

| Concern | MULTIFAN-CL | Stock Synthesis |
| --- | --- | --- |
| Year column | `year` | `Yr`, but `Year` in `summary.csv` |
| Fishery | `fishery` | `Fleet` plus `Fleet_Name` |
| Sex | absent | `Sex` |
| Fishing mortality | `f_aggregate`, `f_annual`, `f_season`, `f_stage` | `fishmort` (OCS), `f_age` and `f_area` (SWO) |
| Predicted CPUE | `pred` | `Exp`, plus an `SE` column |
| Biomass file | spawning biomass time series | biomass at age by sex |
| Reference points | absent | `refpts.csv` |

Three consequences matter for correctness.

Stock Synthesis `biomass.csv` holds `B`, biomass in tonnes by age and sex, which
is not the quantity MULTIFAN-CL `biomass.csv` reports. It is total biomass, so it
maps to `tb` with the `AGE` and `SEX` dimensions populated rather than to an
indicator of its own. Summed over age and sex it reproduces `summary.csv` `TB`
exactly, and for swordfish it reproduces `timeseries_area` `TB` in all 144
area-year cells; it also carries biomass at age 0, which cannot be spawning
biomass. The comparable spawning biomass comes from `summary.csv` `SB`.

Depletion is defined differently across sources. MULTIFAN-CL `dep` is `sb/sbf0`,
against dynamic unfished biomass. SWO reports `SB_SBF0`, the same definition,
while OCS reports `SB_SB0`, against the static unfished equilibrium. These stay
as two indicators, `dep` and `dep_sb0`, rather than being merged.

Stock Synthesis numbers sexes 1 and 2, and the target codelist uses `M`/`F`. The
mapping was verified from `biology.csv` rather than assumed: in both Stock
Synthesis assessments, sex 1 carries a non-zero maturity ogive and sex 2 is
identically zero, and for SWO sex 1 reaches 262 cm against 205 cm for sex 2.
Sex 1 is female, sex 2 is male. The reverse mapping would silently invert every
sex-disaggregated series.

### Age indices are in two different units

Ages are not comparable across assessments, because the assessments do not index
them in the same unit:

| Assessment | Age range | Unit |
| --- | --- | --- |
| YFT 2023 | 1 to 40 | quarters |
| BET 2023 | 1 to 40 | quarters |
| ALB 2024 | 1 to 12 | years |
| SKJ 2025 | 1 to 16 | quarters |
| OCS 2025 | 0 to 25 | years |
| SWO 2025 | 0 to 19 | years |

The published `CL_SAM_AGE` uses bare numbers, so code `4` currently means four
quarters for yellowfin and four years for albacore: one dimension carrying two
units, with nothing to tell them apart.

Codes therefore carry their unit, `Q1` to `Q40` for quarter-indexed assessments
and `Y0` to `Y25` for year-indexed ones, plus `_T`. Age three years stays
comparable across ALB, OCS and SWO, which assessment-scoping the codes would
have prevented. This is a breaking change to `CL_SAM_AGE` and to the age codes
in already-published YFT, BET and ALB data.

The unit is declared per assessment in the registry rather than inferred, since
nothing in the outputs distinguishes a quarter index from a year index.

### Fishery labels already exist upstream

Every MULTIFAN-CL repository publishes `TAF/data/fisheries.csv`
(`fishery, gear_long, method, code, gear, flag, area`) giving codes such as
`1.LL.ALL.1`. Stock Synthesis repositories carry `Fleet_Name` in `catch.csv`
giving `F_NonTarLL`, `01.DW.1N` and similar. Both are used as codelist labels,
replacing the generated placeholders ("Fishery 1", "Fishery 2") that
`structure_helpers.R` produces today.

### OCS is a single-region model

No OCS output file carries an area column, because the assessment has one region.
That is a different thing from a value aggregated across regions, which is what a
missing area column means in an ALB or YFT file. The registry records region
count explicitly so the two cases are never conflated.

### Defects found

`src/data.R:108` tests `filter(is_empty(UNIT_MEASURE))`. `rlang::is_empty()`
returns `length(x) == 0`, a single value, so the filter is a constant `FALSE` and
the test cannot fail. It becomes `filter(UNIT_MEASURE == "")`.

`src/functions.R:37` declares `read_csv_taf(taf_name, repo_name)` but ignores
`repo_name` and reads the global `this_repo_name`, which blocks looping over
assessments.

In production, `CL_SAM_AREAS` code `2024_ALB_2` is labelled "Area 1 (2024 - ALB)",
a copy-paste error. Regeneration corrects it. Existing area labels are also
inconsistent in style ("Area 1 (2023 - YFT)" against "Area 1 (BET 2023)");
generated labels use one form throughout.

## Structural change: adding SEX

`SEX` is added as a dimension, using the existing shared `SPC:CL_COM_SEX(1.1)`
(`M`, `F`, `_T` are all already present, so no codelist change is needed).

MULTIFAN-CL rows carry `SEX = _T`. Stock Synthesis rows carry the mapped sex, and
for the extensive quantities, biomass at age and numbers at age, a `_T` row is
computed by summing over sex. Fishing mortality is a rate and is never summed, so
those series exist only at sex level.

This is a breaking change to a DSD that currently holds roughly 423,000
observations, as is the age recoding, so both land in a new major version. This
was approved, and the artefacts are generated.

`SEX` sits at position 8, after `AGE`, so the biological dimensions stay
adjacent and every dimension before it keeps its position; `STAGE` and
`TIME_PERIOD` shift by one. It reuses the shared `SPC:CL_COM_SEX(1.1)`, whose
`M`, `F` and `_T` codes are all already present.

Loading means the drop-and-recreate sequence in `dotStatDropRecreate`: delete
`CAT_`, `CR_A_DF_`, `CON_`, dataflow, mappingsets, then `DSD_`, then re-upload in
the order DSD, DF, CAT, data. Running that is outside this repository.

## Indicators

Existing ten, unchanged: `sb`, `tb`, `sbf0`, `catch`, `obs`, `pred`, `f`, `n`,
`rec`, `dep`.

Added four: `sb_sbmsy` (ratio), `f_fmsy` (ratio), `dep_sb0` (ratio against static
unfished biomass), `se` (standard error of the observed CPUE index).

Unit assignment extends the existing `case_when`: `sb_sbmsy`, `f_fmsy` and
`dep_sb0` to `R`; `se` to `Q`.

Nothing else Stock Synthesis reports is a new quantity. Every other series is an
existing indicator at finer resolution, and the aggregation relationships were
verified to be exact identities rather than assumed: catch by fishery sums to the
`summary` catch in all six assessments, area biomass sums to the total, and
biomass by age and sex sums to `tb`. An indicator is only added where the
quantity cannot be expressed as an existing one with dimensions populated.

`dep_sb0` earns its place on the same evidence. The denominator implied by the
OCS ratio is constant at 1216.4 tonnes across all 29 years, whereas the
denominator behind `dep` varies by 41 to 68 per cent in the MULTIFAN-CL
assessments and by 23 per cent for swordfish. Static against dynamic, from the
numbers.

The `UNIT_MEASURE` attribute is coded, against `SPC:CL_SAM_UNIT_MEASURE(1.0)`,
a dataflow-specific codelist rather than the shared `CL_COM_UNIT_MEASURE`. It
already contains exactly the six codes this pipeline emits (`T`, `Q`, `I`, `NI`,
`NR`, `R`), and the five new indicators all map onto existing ones, so it needs
no new entries. It is regenerated unchanged so the bundle is self-contained, and
the data is validated against it.

### Caveat recorded, not silently corrected

Stock Synthesis reports numbers at age in thousands while MULTIFAN-CL reports
individuals. No conversion is applied, because the scaling is model configuration
rather than something derivable from the outputs. Affected rows carry a note in
the `COMMENT` attribute so a cross-species comparison is not read naively.

## Architecture

The current two-file layout does not survive six assessments across two schemas,
so the source is split by responsibility.

```
src/
  assessments.R    registry: species, year, software, repo, region count, sources
  functions.R      URL building, cached fetch, shared helpers
  ingest_mfcl.R    MULTIFAN-CL sources, column normalisation, long pivot
  ingest_ss3.R     Stock Synthesis sources, column normalisation, long pivot
  harmonise.R      long source rows to the DSD_SAM_CATCH structure
  codelists.R      codelist generation, CSV and SDMX-ML 2.1
  data.R           orchestrator: loop the registry, validate, write
```

Data flow: registry row, then the software-specific ingest producing a common
long form (`source, year, season, area, fishery, age, sex, stage, INDICATOR,
OBS_VALUE`), then `harmonise.R` producing the DSD structure, then validation,
then one CSV per assessment plus artefacts under `structs/`.

Both ingest modules share one contract: given a registry row, return the common
long form. Nothing downstream learns which software produced a row, so adding a
third package means adding one module. `assessments.R` is the only file that
changes when an assessment is added.

## Artefacts generated

Into `structs/`, as both CSV (readable, diffable in git) and SDMX-ML 2.1 XML named
`{ID}+SPC+{VERSION}.xml` for upload:

| Codelist | Change |
| --- | --- |
| `CL_SAM_MODELLIN_YEARS` | add 2025 |
| `CL_FISH_SPECIES` | add SKJ, OCS, SWO (TUN, YFT, ALB, BET already present) |
| `CL_SAM_INDICATORS` | add the five new indicators |
| `CL_SAM_AREAS` | add SKJ, OCS, SWO areas; fix the `2024_ALB_2` label |
| `CL_SAM_FISHERIES` | add SKJ, OCS, SWO fisheries with upstream labels |
| `CL_SAM_AGE` | recoded to unit-prefixed `Q1`-`Q40` and `Y0`-`Y25` |
| `CL_SAM_STAGE` | unchanged |
| `CL_COM_SEX` | unchanged, reused as-is |

Generated sizes: 3 modelling years, 7 species, 15 indicators, 34 areas,
171 fisheries, 67 ages, 3 stages, 6 units.

### Structural artefacts

| Artefact | Version | Change |
| --- | --- | --- |
| `DSD_SAM_CATCH` | 2.0 | `SEX` added at position 8; `AGE` repointed at `CL_SAM_AGE(2.0)` |
| `DF_SAM_CATCH` | 2.0 | points at the new DSD; `DEFAULT` view gains 2025 and `SEX=_T` |
| `CAT_SAM_CATCH` | 2.0 | files the dataflow under `CAS_COM_TOPIC(1.0).IND`, as 1.0 did |

Codelist versions: `CL_SAM_AGE`, `CL_SAM_INDICATORS` and `CL_SAM_AREAS` go to
2.0; the rest stay at 1.0.

`isFinal="false"` permits *additive* change in place. Removing a code is
breaking whatever isFinal says, and .Stat enforces it: it refuses to initialise
any dataflow whose components have lost a code since data was loaded against
them **anywhere in that dataspace**, because codelists are shared across data
structures. Cleaning the new DSD cannot clear that, since the offending history
belongs to the codelist and `DSD_SAM_CATCH(1.0)` still uses it.

Against published production all three changes are additive, so 1.0 in place
would load into a clean dataspace. They are versioned anyway so the bundle is
load-order independent and immune to whatever intermediate state a dataspace has
seen, which is what blocked the development load.

These are derived from the published 1.0 artefacts read from the disseminate
endpoint, not rebuilt from the toolbox templates, so concept references and the
Data Explorer layout annotations match production exactly.

Two deliberate corrections come with the new major version. The published DSD
attaches `OBS_STATUS` to a concept named `OBS_SATUS`; both spellings exist in
`CS_COMMON(2.0)` and the correct one is used from 2.0 onward. The dataflow title
and description widen from "Tuna and Billfish" to include sharks, since the
oceanic whitetip assessment is neither.

No content constraint is authored. The only one in production is
`CR_A_DF_SAM_CATCH`, of type `Actual`, which .Stat derives from the loaded data.

### Load order

Codelists first, because the DSD refuses to resolve without them, then structure,
then data. Measured against the live artefacts:

| Order | Artefact | Effect |
| --- | --- | --- |
| 1 | `CL_SAM_MODELLIN_YEARS+SPC+1.0` | adds 2025 |
| 2 | `CL_FISH_SPECIES+SPC+1.0` | adds SKJ, OCS, SWO |
| 3 | `CL_SAM_INDICATORS+SPC+1.0` | adds 5 indicators |
| 4 | `CL_SAM_AREAS+SPC+1.0` | adds 14 codes, relabels 16 |
| 5 | `CL_SAM_FISHERIES+SPC+1.0` | adds 69 codes, relabels 101 |
| 6 | `CL_SAM_AGE+SPC+2.0` | new version: 66 codes added, 40 retired |
| 7 | `DSD_SAM_CATCH+SPC+2.0` | |
| 8 | `DF_SAM_CATCH+SPC+2.0` | |
| 9 | `CAT_SAM_CATCH+SPC+2.0` | |
| 10 | data | into `DF_SAM_CATCH(2.0)`, which starts empty |

`CL_SAM_STAGE` and `CL_SAM_UNIT_MEASURE` are byte-identical to the live 1.0 and
need not be loaded. `CL_COM_FREQ(1.0)`, `CL_COM_SEX(1.1)`, `CL_COM_OBS_STATUS(1.0)`,
`CS_COMMON(2.0)`, `CS_FISHING(1.0)`, `CAS_COM_TOPIC(1.0)` and `MSD_COM_GENERAL(1.0)`
are referenced but owned elsewhere and must not be touched.

Because the DSD, dataflow and categorisation carry a new version, this is
additive rather than a replacement: `DF_SAM_CATCH(1.0)` keeps its roughly 423,000
observations until it is deliberately retired, so no drop-and-recreate is needed
and rollback is simply not switching over.

The exception is items 4 and 5. Those codelists stay at 1.0 and so are modified
in place, which means the relabelling reaches the live 1.0 dataflow as soon as
they load: fisheries change from "Fishery 1" to "Fishery 1 (1.LL.ALL.1)", areas
adopt one label style, and the mislabelled `2024_ALB_2` is corrected. If 1.0 must
stay frozen until switchover, these two need bumping to 2.0 as well and the DSD
repointing at them.

### Bilingual labels

Every published PDH.Stat codelist carries an English and a French name on every
code. Uploading English-only artefacts would strip the French from codes that
already have it, so both are generated.

English and French for codes that already exist are reproduced verbatim from the
live codelists rather than retranslated, including the genitive forms the area
and fishery labels use ("Zones de modelisation du thon jaune",
"Pecheries de thon jaune"), which vary by species and cannot be derived.

**Needs review before upload:** French for the three new species (SKJ, OCS, SWO),
the five new indicators, and the age labels is newly written. "Listao" is the FAO
French name for *Katsuwonus pelamis*. These are marked with `REVIEW` comments in
`src/assessments.R` and `src/codelists.R`.

Codelists are derived from the ingested data plus upstream fishery metadata, so
rerunning after adding an assessment produces complete files with no manual
append step. This replaces `structure_helpers.R`, which is removed. Two existing
artefact defects go with it: `Unit_Measure.csv` has a misspelled `nam` header and
`Fishery_cl_bet.csv` has no header row at all, both consequences of the
`append = TRUE` approach.

## Out of scope

Reference points (`refpts.csv`, roughly twenty scalar metrics per Stock Synthesis
assessment, no time dimension) are not ingested; they do not fit a time series
structure and have no MULTIFAN-CL counterpart. Length and weight composition,
selectivity, biology and likelihood outputs remain out of scope, as today.
Uploading artefacts to PDH.Stat is out of scope: this repository produces files,
and `pdh-dotstat-toolbox` performs the load.

## Validation

Inline `testthat` checks run per assessment:

- no duplicate observations across the full dimension key, now including `SEX`
- every row has a non-empty `UNIT_MEASURE`, with the vacuous test fixed
- every dimension value appears in its codelist, and every generated code is used
- `TIME_PERIOD` matches `^\d{4}(-Q[1-4])?$`
- no missing `OBS_VALUE`
- every mandatory source loaded for each assessment

Fetch failures currently vanish, because `read_csv_taf_poss` wraps the read in
`possibly(..., tibble())`, so a renamed upstream file yields silently sparse
output. The replacement records which sources loaded and fails when a mandatory
one is absent. Genuinely optional sources, such as `f_season` for the annual ALB
model, are declared in the registry rather than discovered by failure.

## Loading, in practice

Verified against the development dataspace.

Order: codelists, then DSD, then dataflow, then categorisation, then data, then
referential metadata. Structures go to `{APIRoot}structure`; data and metadata go
to the Transfer service at `/1.2/import/sdmxFile` with `dataspace`, `dataflow`
and `validationType` form fields.

- **Data must be SDMX-CSV.** The semicolon files under `data/` are rejected with
  "Not Implemented". `src/export.R` writes the uploadable form to `upload/`.
- **Use ACTION=R.** Under Merge an omitted attribute value means "not to be
  changed", so nothing already stored can be cleared; the import reports
  "0 inserts, 0 updates" having read every row. Replace nulls omitted values.
- **Never write the literal NA.** .Stat stores it as attribute text. A test
  guards this.
- **Upload zipped.** The import takes `application/zip`; bigeye is 1.9 MB
  compressed against 21.6 MB raw.
- **Load serially.** Concurrent imports deadlock, and the loser is rolled back.
- **`POST /1.2/init/dataflow` is the diagnostic.** The import API exposes no
  per-request status, but init returns the specific incompatibility that is
  blocking a load. It is the only way to see why a load was refused.
- **422 "no differences were found"** on a structure upload is a no-op, not an
  error.

A full reset is: delete categorisation, dataflow, then DSD, then
`DELETE /1.2/cleanup/dsd` with the `dsd` field, then `cleanup/orphans`, then
re-upload and reload.

## Outcome

All six assessments build and every check passes: 544,035 observations, from
156,170 for YFT down to 6,409 for OCS. The duplicate-key result was confirmed
independently against the raw CSVs before the R environment was available.

The full bundle was loaded into the development dataspace and verified by
querying it back: every species matches its expected count, no attribute carries
a stray value, and all six appear in the default Data Explorer view.

## Local environment note

`renv::restore()` on the full lockfile fails: `systemfonts` cannot build without
fontconfig development headers, and renv stops at the first failure, so nothing
after it installs. `systemfonts` is reached through `ragg`, which the `tidyverse`
metapackage imports and this pipeline never uses.

The pipeline therefore loads the tidyverse member packages it actually needs
(readr, dplyr, tidyr, stringr, purrr, tibble) instead of the metapackage, and
restoring only those succeeds:

```
Rscript -e 'renv::restore(packages = c("readr","dplyr","tidyr","stringr","purrr","tibble","testthat"), prompt = FALSE)'
```

Installing `libfontconfig1-dev`, `libharfbuzz-dev` and `libfribidi-dev` would let
the full lockfile restore, but it is not needed to run this pipeline.
