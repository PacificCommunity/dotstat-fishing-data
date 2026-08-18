# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this repository does

An R pipeline that downloads tuna and billfish stock-assessment model outputs (TAF format) from PacificCommunity GitHub repositories and reshapes them into the SDMx structure of the `SPC:DF_SAM_CATCH` dataflow on PDH.Stat, together with the codelists that dataflow depends on.

Six assessments across two stock assessment software packages are in scope: YFT 2023, BET 2023, ALB 2024 and SKJ 2025 (MULTIFAN-CL), plus OCS 2025 and SWO 2025 (Stock Synthesis).

## Commands

- Install dependencies: `Rscript -e 'renv::restore(packages = c("readr","dplyr","tidyr","stringr","purrr","tibble","testthat"), prompt = FALSE)'`. A full `renv::restore()` fails where fontconfig development headers are absent, because `systemfonts` cannot build and renv stops at the first failure. `systemfonts` is reached via `ragg`, which the `tidyverse` metapackage imports and this pipeline never uses, so the code loads the member packages individually. Install `libfontconfig1-dev`, `libharfbuzz-dev` and `libfribidi-dev` if you want the full lockfile.
- Run everything: `Rscript src/data.R` from the repository root. Relative paths assume the root as working directory. Downloads are cached in `.cache/`; delete it to refresh from GitHub.
- Tests are inline `testthat` blocks at the end of `src/data.R` and run as part of the pipeline. There is no separate test directory or runner.

## Architecture

`src/assessments.R` is the registry and the only file to edit when an assessment is added. Each row carries species, year, software (`mfcl` or `ss3`), repository name and region count, and the per-software source lists declare which TAF outputs are mandatory and which are optional.

The two ingest modules share one contract: given a registry row, return a common long form with columns `source, year, season, area, fishery, age, sex, stage, INDICATOR, OBS_VALUE`. Nothing downstream knows which software produced a row, so a third package means adding one module.

```
assessments.R  registry
functions.R    URL building, cached fetch, shared helpers
ingest_mfcl.R  MULTIFAN-CL sources, column normalisation, long pivot
ingest_ss3.R   Stock Synthesis sources, column normalisation, long pivot
harmonise.R    long form to the DSD_SAM_CATCH structure, sex totals
codelists.R    codelist generation, CSV and SDMX-ML 2.1
data.R         orchestrator: loop the registry, validate, write
```

Outputs: one `data/DF_FISH_CATCH_<year>_<species>.csv` per assessment (semicolon-delimited, the historic naming), a combined `data/DF_SAM_CATCH_all.csv`, codelists as CSV under `structs/csv/` and as SDMX-ML 2.1 under `structs/sdmx/`.

## The target structure is already in production

`SPC:DF_SAM_CATCH` over `DSD_SAM_CATCH` is live. Do not invent artefact names; the registered IDs are:

| Dimension | Codelist |
| --- | --- |
| YEAR_MODEL | `CL_SAM_MODELLIN_YEARS` (truncated spelling is correct) |
| SPECIES | `CL_FISH_SPECIES` |
| FREQ | `CL_COM_FREQ` |
| INDICATOR | `CL_SAM_INDICATORS` |
| AREA | `CL_SAM_AREAS` |
| FISHERY | `CL_SAM_FISHERIES` |
| AGE | `CL_SAM_AGE` |
| STAGE | `CL_SAM_STAGE` |
| SEX (added at position 8) | `CL_COM_SEX` |

`UNIT_MEASURE` is a coded attribute, against the dataflow-specific `CL_SAM_UNIT_MEASURE`, not the shared `CL_COM_UNIT_MEASURE`.

The pipeline generates `DSD_SAM_CATCH(2.0)`, `DF_SAM_CATCH(2.0)` and `CAT_SAM_CATCH(2.0)` in `src/artefacts.R`, derived from the published 1.0 artefacts read from the disseminate endpoint. Only `CL_SAM_AGE` bumps to 2.0 (its codes are replaced, not extended); the other codelists stay at 1.0 since `isFinal="false"` permits additive change in place. No content constraint is authored: `CR_A_DF_SAM_CATCH` is an `Actual` constraint that .Stat derives from loaded data.

House conventions from `pdh-dotstat-toolbox`: agency is always `SPC`, artefacts are SDMX-ML 2.1 XML named `{ID}+SPC+{VERSION}.xml`, versions are two-part `M.m` with breaking changes bumping the major. Shared concepts use the `CL_COM_` prefix. Query the live structure with the `mcp__sdmx__*` tools rather than guessing.

Adding `SEX` is a breaking DSD change, so loading it requires `DSD_SAM_CATCH(2.0)` and the drop-and-recreate sequence in `pdh-dotstat-toolbox`. Uploading is out of scope for this repository, which only produces files.

## Domain traps worth knowing

- **The upstream column rename is not chronological.** `biomass.csv` `ssb` became `sb` and `catch.csv` `t` became `catch` in March 2025, applied retroactively to the 2023 repositories, but SKJ 2025 still ships the old spellings. Never branch on assessment year; accept both spellings.
- **Stock Synthesis sex 1 is female, sex 2 is male.** Verified from `biology.csv`, where sex 1 carries a non-zero maturity ogive and sex 2 is identically zero. Reversing this silently inverts every sex-disaggregated series.
- **Ages are in two different units.** YFT, BET and SKJ index ages in quarters; ALB, OCS and SWO index them in years. AGE codes therefore carry the unit (`Q1`-`Q40`, `Y0`-`Y25`, `_T`). The unit is declared per assessment in the registry because nothing in the outputs reveals it.
- **Codelists are bilingual.** Every PDH.Stat code needs an English and a French name; uploading English-only artefacts strips French from published codes. Wording for pre-existing codes is reproduced verbatim from the live endpoint rather than retranslated. French for the new species, indicators and age labels is marked `REVIEW` and needs checking.
- **Stock Synthesis models have index-only fleets.** SWO fleets 20 and 21 appear in `cpue.csv` but never in `catch.csv`, so fleet metadata must be read from both or those CPUE series silently collapse into `_T`.
- **Stock Synthesis `biomass.csv` is total biomass by age and sex**, not the spawning biomass time series MULTIFAN-CL puts under the same file name. `B` means biomass in tonnes for the whole population or part of it; `SB` is the mature part, `TB` is everything. It maps to `tb` with `AGE` and `SEX` populated, not to an indicator of its own: summed over age and sex it reproduces `summary.csv` `TB` exactly, and it carries biomass at age 0, which cannot be spawning biomass. A test in `data.R` asserts this reconciliation.
- **Before adding an indicator, check whether it is a disaggregation of an existing one.** Reason from the numbers, not the file or column name. Every aggregation relationship in these outputs is an exact identity: catch by fishery sums to `summary` catch, area biomass sums to the total, and so on. The dimensions exist to carry breakdowns.
- **Depletion is defined two ways.** MULTIFAN-CL `dep` and SWO `SB_SBF0` are against dynamic unfished biomass; OCS `SB_SB0` is against the static equilibrium. They are separate indicators (`dep`, `dep_sb0`) and must not be merged.
- **A single-region assessment publishes `AREA = _T`, not a region code.** Its one region is the whole stock, so the value already is the total. Minting `2025_OCS_1` instead creates a code with one assessment behind it and hides that assessment from every cross-species view filtered on `_T` — which is the default Data Explorer view. A missing area column in a multi-region assessment likewise means aggregated across regions, so also `_T`. `n_regions` in the registry disambiguates the two cases for validation, not for coding.
- **Sex totals are summed only for extensive quantities** (`tb`, `n`), and only on rows that carry a sex. Fishing mortality is a rate and is never summed.
- **Stock Synthesis reports numbers at age in thousands**, MULTIFAN-CL in individuals. No conversion is applied; affected rows carry a note in `COMMENT`.
- Fishery labels come from upstream: `TAF/data/fisheries.csv` (`code` column) for MULTIFAN-CL, `Fleet_Name` in `catch.csv` for Stock Synthesis.

## Conventions

- Data CSVs in `data/` are semicolon-delimited; codelist CSVs in `structs/csv/` are comma-delimited.
- `AREA` and `FISHERY` use assessment-scoped composite codes (`2023_BET_1`, `2023_BET_1_19`) because fishery numbering means different things in different assessments. This matches what is already loaded in production.
- The design spec lives in `docs/superpowers/specs/`. Note that `.gitignore` excludes `docs/*` for pkgdown, with an explicit exception for that path.
