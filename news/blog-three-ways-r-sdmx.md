# Pulling data out of a statistics API in R, three ways

Most R analysis starts with a file someone sent you. This one starts with an
API, which is better in every way that matters and awkward in a few that are not
obvious until you hit them.

The data here is Pacific tuna and billfish stock assessments on the Pacific Data
Hub, but almost nothing below is specific to fish. It is a .Stat Suite instance
serving SDMx, the same software and protocol behind OECD, Eurostat, ILO, the ABS
and a long tail of national statistics offices. Learn the shape once and you can
point the same code at any of them.

We wrote the same analysis three times, in base R with no packages, with
`rsdmx`, and with `sdmxdata`. All three produce identical charts. The
interesting part is what each one makes you know.

## The shortest thing that works

```r
library(sdmxdata)

pdh <- sdmx_endpoint("https://stats-sdmx-disseminate.pacificdata.org/rest")

catch <- get_observations(
  pdh, agencyID = "SPC", id = "DF_SAM_CATCH", version = "2.0",
  filter_on = list(FREQ = "A", INDICATOR = "catch", SPECIES = "SKJ",
                   AREA = "_T", FISHERY = "_T", AGE = "_T",
                   SEX = "_T", STAGE = "_T"),
  dim_contents = "label"
)

plot(as.integer(catch$TIME_PERIOD), catch$OBS_VALUE, type = "l",
     xlab = "", ylab = "Skipjack catch (t)")
```

That is a complete program. It returns 53 annual observations, skipjack catch
climbing from 228,000 tonnes in 1972 to about 2 million today, and it never
touches a file.

Three things in it are worth understanding before you change anything: the
endpoint, the dataflow, and that list of filters.

## Finding out what is there

An SDMx endpoint serves many datasets, called dataflows. Ask it:

```r
flows <- list_dataflows(pdh)
nrow(flows)
#> 127
```

127 on this one, covering fisheries, agriculture, balance of payments,
population, and a good deal more. Each row has an `agencyID`, an `id`, a
`version` and a `name`, so finding what you want is a `grepl` away.

Once you have a dataflow, ask what it is made of:

```r
dsd <- get_dataflow_structure(pdh, agencyID = "SPC", id = "DF_SAM_CATCH",
                              version = "2.0")

names(dsd$dimensions)
#> "YEAR_MODEL" "SPECIES" "FREQ" "INDICATOR" "AREA" "FISHERY"
#> "AGE" "SEX" "STAGE" "TIME_PERIOD"

head(dsd$dimensions$SPECIES$codes[, c("id", "name")], 4)
#>    id           name
#> 2 YFT Yellowfin Tuna
#> 3 ALB  Albacore Tuna
#> 4 BET    Bigeye Tuna
#> 5 SKJ  Skipjack Tuna
```

This is the whole discovery loop, and it is the part worth internalising,
because it is identical for every dataflow on every SDMx endpoint. Dimensions
are the columns you can filter on. Each has a codelist. Filtering means naming
codes.

It is also where your labels come from. Nothing in our scripts hardcodes a
species name; they all come from `$codes`, so they stay correct if the publisher
revises one.

## The positional key, and why it will bite you

Under the hood, an SDMx query names dimension values in a single dotted string,
one slot per dimension, in order, empty meaning "any":

```
..A.catch._T._T._T._T._T
```

That is the catch query from the snippet above: any assessment year, any
species, annual frequency, the catch indicator, and totals across area, fishery,
age, sex and life stage. Nine slots, eight dots.

Two failure modes here are worth more attention than they usually get.

**Miscounting is silent.** Put the dot in the wrong place and you get a valid
response to a different question. No error, no warning, just numbers that look
fine.

**The `_T` codes are load-bearing.** This dataflow, like many, publishes totals
and their breakdowns in the same table. Leave `AREA` open and you get catch by
region *and* the stock total, in the same column. Sum that and you get exactly
double. Every dataflow that carries a `_T` code has this property, and it is the
single most common way to produce a confidently wrong number from an SDMx query.

This is why `filter_on` is worth something beyond convenience:

```r
filter_on = list(FREQ = "A", INDICATOR = "catch", AREA = "_T",
                 FISHERY = "_T", AGE = "_T", SEX = "_T", STAGE = "_T")
```

The totals decision is legible. You can see that a choice was made, and review
it later. A row of dots hides it.

## The three clients

**Base R**, no packages. You build the URL and parse SDMX-CSV:

```r
url <- paste0(BASE, "/data/", AGENCY, ",", DATAFLOW, ",", VERSION, "/",
              utils::URLencode(key), "?format=csvfilewithlabels")
utils::download.file(url, path, quiet = TRUE)
d <- utils::read.csv(path, colClasses = "character", check.names = TRUE)
```

Worth doing once. You see exactly what comes back, and it runs anywhere with an
R installation and no install step.

**rsdmx**, on CRAN, ships a table of 29 known providers, the Pacific Data Hub
among them as `PDH`:

```r
readSDMX(providerId = "PDH", resource = "data",
         flowRef = "DF_SAM_CATCH", key = "..A.catch._T._T._T._T._T") |>
  as.data.frame()
```

No URL to build, though you still write the key. The built-in provider covers
data queries only, so codelists still need a URL.

**sdmxdata** takes the key away entirely, as shown above. It is at 0.2.9000 on
r-universe rather than CRAN, so pin it if you depend on it:

```r
install.packages("sdmxdata",
                 repos = c("https://edwindj.r-universe.dev",
                           "https://cloud.r-project.org"))
```

A vector filters on several codes at once, which is how you get an OR:

```r
filter_on = list(INDICATOR = c("dep", "dep_sb0"))
```

## Ask for the slice, not the warehouse

Our three charts move about 212 KB in total. Pulling the whole dataflow to build
the same charts moves 46 MB, or 158 MB if you also ask for labels.

That gap is the single biggest lever in this kind of work, and it is easy to get
backwards, because pulling everything and filtering in `dplyr` is exactly what
you would do with a local CSV. Push the filter into the query. The server is
better at it than you are, and it owns the data.

Labels are the same tradeoff in miniature. They roughly triple the payload on
this dataflow, so ask for them on small queries and skip them on large ones.

## R will corrupt your codes

This one cost us real time. `UNIT_MEASURE` in this dataflow uses the code `T`,
meaning tonnes. `read.csv` converts it to logical `TRUE`.

Nothing warns you. Any code that looks like a number, a date, or a boolean is at
risk, and codelists are full of them.

```r
d <- utils::read.csv(path, colClasses = "character", check.names = TRUE)
d$value <- as.numeric(d$OBS_VALUE)
d$year <- as.integer(substr(d$TIME_PERIOD, 1, 4))
```

Read everything as character, then convert the columns you know are numeric.
This applies to any code-based data, not only SDMx. With `rsdmx` and `sdmxdata`
the problem does not arise, because the client knows codes are codes;
`sdmxdata` goes further and gives you `tonnes` rather than `T`.

A related one specific to the CSV route: send `Accept-Language: fr` and the
response comes back in French *and* switches to semicolon delimiters, following
the local convention. `read.csv` then needs `sep = ";"`.

## Counting without downloading

We wanted a chart showing how many observations each assessment contributes.
That number is not derivable from the slices the other charts use, and
downloading half a million rows to call `nrow()` would undo everything in the
section above.

SDMx has an endpoint for exactly this. It reports which codes a key contains,
its time range, and an `obs_count` annotation, in about 5 KB:

```r
url <- paste0(BASE, "/availableconstraint/", AGENCY, ",", FLOW, ",", VERSION,
              "/.", species, ".......?mode=exact&references=none")
x <- xml2::read_xml(url)
tibble(
  SPECIES = species,
  n = as.integer(text_at(
    "//common:Annotation[@id='obs_count']/common:AnnotationTitle")),
  from = as.integer(substr(text_at("//common:StartPeriod"), 1, 4)),
  to   = as.integer(substr(text_at("//common:EndPeriod"), 1, 4))
)
```

Six calls describe 544,035 observations that never cross the wire. None of the
three clients wraps this endpoint, so all three read the XML directly. Reach for
it whenever you want to know how big something is before you commit to it.

![What the dataflow covers](coverage.png)

## Charting: label the lines, drop the legend

A legend costs the reader a lookup per series. Six species means six trips
between key and chart, and the legend eats space the data could use.

Writing each name beside its own line removes that, and the placement can be
computed rather than fiddled with by hand. The rule: for every year, ask how far
this line runs from the nearest other line; write the name where that gap is
widest, offset to the side the neighbour is not on.

In dplyr it is a self join against the same table:

```r
pos |>
  inner_join(pos, by = "year", relationship = "many-to-many") |>
  filter(SPECIES.x != SPECIES.y) |>
  summarise(gap = min(abs(v.x - v.y)),
            nearest = v.y[which.min(abs(v.x - v.y))],
            v = first(v.x),
            .by = c(SPECIES.x, year)) |>
  slice_max(rank, n = 1, by = SPECIES)
```

Roughly twenty lines, no tuning, and it survives the data changing underneath
it.

![Catch by species](catch-by-species.png)

One subtlety, and a bug worth learning from. The catch chart is log scaled,
where a gap of 1,000 tonnes is large among the sharks and invisible among the
skipjack. Distances have to be measured after the transformation the axis
applies, so the function takes a `scale` and its inverse and works in that space
throughout.

Getting this wrong in base graphics is easy and spectacular. On a log axis R's
`par("usr")` is already log10, and `grconvert` does not return true inches on the
SVG and PNG devices. An earlier version computed label positions in inches,
which put every label thousands of inches off-panel, and the chart came back
with no labels at all and no error. Working in the axis's own space means
`strheight` and the positions share units and nothing needs converting.

![Depletion by species](depletion-by-species.png)

## Make it re-runnable

API-backed analysis has a failure mode that file-backed analysis does not: your
script hits the network every time you tweak a colour. Cache.

```r
cached <- function(label, fn) {
  path <- file.path(cache_dir, paste0(label, ".rds"))
  if (file.exists(path)) return(readRDS(path))
  x <- fn()
  saveRDS(x, path)
  x
}
```

Six lines, and the edit-run loop drops from 17 seconds to under 4. Delete the
directory to refresh. `sdmxdata` also caches within a session, which does not
help across `Rscript` invocations.

## Pointing this somewhere else

The reason to learn this shape rather than copy the script: the shape does not
change.

To use another dataflow on the same endpoint, run `list_dataflows()`, pick an
`id`, run `get_dataflow_structure()` to see its dimensions, and write a new
`filter_on`. The dimension names differ per dataflow, which is the only thing
you have to relearn.

To use another provider, change the URL. `sdmx_endpoint()` accepts any SDMx REST
base, and `sdmxdata` ships nine known ones including OECD, Eurostat, ILO, the
ABS and FAO. `rsdmx` carries 29:

```r
getSDMXServiceProviders()   # rsdmx
data(endpoints)             # sdmxdata
```

Everything else in this post transfers unchanged: the positional key, the totals
trap, the type coercion, the slice-not-the-warehouse rule, the availability
endpoint.

## Which client to reach for

| | base R | rsdmx | sdmxdata |
| --- | --- | --- | --- |
| Packages | none | rsdmx, dplyr, ggplot2, xml2 | sdmxdata, dplyr, ggplot2, xml2 |
| Availability | CRAN | CRAN | r-universe, not yet on CRAN |
| Endpoint | URL by hand | 29 built-in providers | 9 built-in, or any URL |
| Query | positional key | positional key | named `filter_on` list |
| Discovery | read the docs | read the docs | `list_dataflows()`, `get_dataflow_structure()` |
| Labels | `format=csvfilewithlabels` | codelist join | resolved by the client |
| Language | `Accept-Language` header | `label.en` / `label.fr` | `language =` argument |

Start with `sdmxdata`. Named filters remove the error that is hardest to catch,
and discovery from inside R means you can explore an endpoint without a browser
tab open. Its caveat is the version number.

Use `rsdmx` when you need something on CRAN with a maintenance history, and you
do not mind writing keys.

Write the base R version once, for yourself, when you want to know what the
others are doing.

## Traps worth carrying over

- Totals and breakdowns often share a table. Filter for `_T`, or check whether
  summing gives you exactly double.
- Positional keys fail silently. Count the dots, or use a client that does.
- `read.csv` converts codes that look like values. Read as character.
- Filter in the query, not in R.
- Labels can triple a payload.
- Ask the availability endpoint before downloading data in order to count it.
- Two indicators with similar names may not be comparable. Here, `dep` and
  `dep_sb0` are both "depletion" against different baselines, and merging them
  would be wrong.

## The code

All three scripts, and a README comparing them, are in `examples/`. Each runs
from an empty checkout, caches its responses, and writes SVG and PNG versions of
all three figures.

```
Rscript pdh-stock-assessment-plots.R
Rscript pdh-stock-assessment-plots-tidyverse.R
Rscript pdh-stock-assessment-plots-sdmxdata.R
```

The data is `SPC:DF_SAM_CATCH(2.0)` on the Pacific Data Hub, published under
CC BY 4.0; the examples are released under the same terms. The assessments come
from SPC's Oceanic Fisheries Programme and partners, with the oceanic whitetip
shark assessment by Dragonfly Data Science. The values are each assessment's
reference model and should not be read as the assessed status of a stock, which
rests on a wider set of models.
