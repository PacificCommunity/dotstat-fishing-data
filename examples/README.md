# Plotting Pacific stock assessment data from the API

Three worked examples of reading SPC's tuna, billfish and shark stock
assessment data from the Pacific Data Hub through the SDMx API, and turning it
into the three figures that accompany the Pacific Data Hub news update.

They produce the same charts by three different routes, and are meant to be
read side by side. Pick whichever suits you; the interesting part is what
changes between them.

| | base R | rsdmx | sdmxdata |
| --- | --- | --- | --- |
| File | `pdh-stock-assessment-plots.R` | `...-tidyverse.R` | `...-sdmxdata.R` |
| Packages | none | rsdmx, dplyr, ggplot2, xml2 | sdmxdata, dplyr, ggplot2, xml2 |
| Availability | CRAN | CRAN | r-universe, not yet on CRAN |
| Endpoint | URL by hand | built-in `PDH` provider | `sdmx_endpoint(url)` |
| Query | positional key in a URL | positional key | **named `filter_on` list** |
| Discovery | read the docs | read the docs | `get_dataflow_structure()` |
| Labels | `format=csvfilewithlabels` | codelist join | resolved by the client |
| Language | `Accept-Language` header | `label.en` / `label.fr` | `language =` argument |
| Drawing | base graphics | ggplot2 | ggplot2 |
| Output | `figures/` | `figures-tidyverse/` | `figures-sdmxdata/` |

```
Rscript pdh-stock-assessment-plots.R
Rscript pdh-stock-assessment-plots-tidyverse.R
Rscript pdh-stock-assessment-plots-sdmxdata.R
```

All three cache API responses in `.cache/`; delete it to refresh.

The base R version needs nothing installed, so it runs on a bare R and shows
what the API actually returns. The other two show how much of that the
ecosystem will do for you:

```r
install.packages(c("rsdmx", "dplyr", "ggplot2", "xml2"))
install.packages("sdmxdata",
                 repos = c("https://edwindj.r-universe.dev",
                           "https://cloud.r-project.org"))
```

Not the `tidyverse` metapackage: it imports `ragg`, which needs fontconfig
headers to build and is not used here.

## The one difference that matters

An SDMx key is positional. The catch query is `..A.catch._T._T._T._T._T`, nine
slots separated by dots, and a dot in the wrong place returns plausible, wrong
data rather than an error. Two of these scripts write that string. The third
writes:

```r
filter_on = list(FREQ = "A", INDICATOR = "catch", AREA = "_T",
                 FISHERY = "_T", AGE = "_T", SEX = "_T", STAGE = "_T")
```

which says the same thing and cannot be miscounted. If you are new to SDMx,
start with `sdmxdata` for that reason alone, and read the base R version when
you want to know what it is doing underneath.

## What they demonstrate

**The Pacific Data Hub is a built-in rsdmx provider.** `getSDMXServiceProviders()`
lists it as `PDH`, so a data query names the provider, the dataflow and the key,
and never builds a URL. The provider covers data queries only, so the codelist
in that script is still fetched by URL. sdmxdata does not know the Pacific Data
Hub, but `sdmx_endpoint()` takes any SDMx REST base URL, which is all a .Stat
Suite platform needs.

**Asking the dataflow what it contains.** `get_dataflow_structure()` returns the
dimensions in order and each one's codes as a data frame, so the sdmxdata
version discovers what to filter on instead of taking it from documentation.
That is also where its species names come from.

**Building a key.** SDMx data queries are positional: one slot per dimension,
separated by dots, empty meaning "every value". Each script explains the nine
slots in this dataflow and why the totals matter. This dataflow publishes
totals and their breakdowns in the same table, so a query that leaves the
breakdown dimensions open returns catch by region and by fishery alongside the
stock totals, and anything you then sum is double counted.

**Asking for the slice you need.** The three figures cost about 210 KB in
total. Pulling the whole dataflow to make the same charts would move 46 MB.
Both work; only one is reasonable.

**Counting without downloading.** The coverage chart reports how many
observations each assessment contributes, which cannot be derived from the
slices the line charts use. Rather than download half a million rows to count
them, all three ask the availability endpoint, which returns the codes a key
contains, its time range, and an `obs_count` annotation in roughly 5 KB. This is
the only thing the two line charts do not need: drop the counts from the
coverage chart and the availability helper goes with it, along with the `xml2`
dependency in the two ggplot2 versions.

**Getting labels from the platform.** No species name is hardcoded in any of
the three. The base version asks for `format=csvfilewithlabels`, which returns
each dimension twice, the code and then its name. The rsdmx version reads the
`CL_FISH_SPECIES` codelist, which comes back with `label.en` and `label.fr`
columns. sdmxdata resolves codes itself, controlled by `dim_contents` and
`language`. In all three, changing one constant at the top switches every chart
to French.

**Naming lines instead of using a legend.** Each species is written next to its
own line, at the point where that line has the most room, and offset to whichever
side its nearest neighbour is not. The placement is computed rather than
hand-set, so the labels follow the data if the charts are regenerated. All
three use the same rule, expressed in each idiom: the two ggplot2 versions as a
self join asking, for every year, how far this line sits from the nearest other
one, and the base R version as a loop that widens the same question to the span
the name will cover, which it can do because `strwidth` tells it how wide that
is.

## Traps these examples handle

**`read.csv` corrupts SDMx codes.** The `UNIT_MEASURE` code `T`, meaning tonnes,
becomes the logical `TRUE` under R's automatic type conversion. Any code that
looks like a number, a date or a boolean is at similar risk. The base version
reads everything as text and converts explicitly. With rsdmx and sdmxdata the
problem does not arise, because the client knows codes are codes; sdmxdata goes
further and hands back `tonnes` rather than `T`.

**French responses are semicolon-delimited.** Sending `Accept-Language: fr` to
the CSV endpoint returns French labels and switches the delimiter, following the
local convention, so `read.csv` needs `sep = ";"`. Going through the codelist
instead sidesteps this.

**A log axis changes what "far apart" means.** A gap of 1,000 tonnes is large
among the sharks and invisible among the skipjack, so all three scripts measure
distances after the transformation the axis applies and convert back only to
draw. Staying in that space is also what keeps the base R version free of
device-coordinate arithmetic: user coordinates on a log axis are already log10,
so `strheight` and the computed positions are in the same units without any
conversion.

**Depletion is two indicators.** `dep` measures spawning biomass against a
baseline that moves from year to year with how many young fish survived;
`dep_sb0` measures against a fixed long-term unfished level. The tunas and
swordfish report the first, the oceanic whitetip shark the second. They are kept
apart in the dataflow because they answer different questions, and the figures
draw the shark dashed for the same reason.

## About the data

Dataflow `SPC:DF_SAM_CATCH(2.0)` on the Pacific Data Hub .Stat, covering six
assessments: yellowfin (2023), bigeye (2023), albacore (2024), skipjack (2025),
swordfish (2025) and oceanic whitetip shark (2025).

The assessments are produced by SPC's Oceanic Fisheries Programme and partners
and presented to the WCPFC Scientific Committee; the oceanic whitetip shark
assessment was produced by Dragonfly Data Science with WCPFC funding. The
values published here are the reference model of each assessment. Formal
management advice rests on a wider set of models that explore uncertainty, so
these figures are not a statement of stock status.

Data is CC BY 4.0. These examples are released under the same terms.

Species names in the charts come from the `CL_FISH_SPECIES` codelist, which
names the species. SPC's published version of the albacore chart says "South
Pacific albacore" instead, naming the stock the assessment covers rather than
the species; that is the only label that differs.
