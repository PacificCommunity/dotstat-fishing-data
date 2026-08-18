---
title: "Draft news update for sdd.spc.int"
subtitle: "For review by the assessment authors and communications"
---

Follow-up to *Pacific tuna and billfish stock assessment results now on Pacific
Data Hub* (30 January 2026). Style matched to that piece: short paragraphs,
plain language, wide audience.

Every figure below links to the exact Data Explorer view that produced it, so a
reader can go straight from the chart to the live data. Those links have been
checked against the published dataflow and return the same observations the
charts are drawn from.

---

## Suggested title

**Sharks, skipjack and swordfish join the Pacific Data Hub's stock assessment data**

Alternative: *More species, more detail, and a lot more context for Pacific
stock assessment data*

---

## Body

The Pacific Data Hub's stock assessment dataflow has doubled in size. It now
carries six assessments instead of three, adds the first shark species, and
comes with far more information about where the numbers come from and how they
should be read.

Three new assessments join the existing yellowfin, bigeye and albacore results:
skipjack tuna (2025), swordfish (2025) and oceanic whitetip shark (2025). The
oceanic whitetip is the first shark in the dataflow, and the first species that
is neither a tuna nor a billfish.

Together they bring the dataflow to more than 544,000 individual data points,
spanning 1952 to 2024.

### Comparing species side by side

The clearest gain is comparability. The six assessments were produced with two
different modelling packages, by different teams. Each
counts fish differently: some track age in quarters and others in years, some
split results by sex, and every assessment numbers its own regions and fisheries
in its own way.

Bringing them onto a single shared structure means those differences no longer
get in the way. A researcher can now put all six stocks on one chart, in one
query, without first reconciling six sets of conventions by hand.

![](depletion-by-species.png){width=16cm}

*Figure 1. How much of each stock remains, compared with an unfished stock. The
tuna and swordfish lines compare each stock against what it would be today had
it never been fished, which shifts from year to year with the number of young
fish that actually survived. The dashed shark line compares against a fixed
long-term unfished level instead. The two are close when young fish have
arrived at around average rates and drift apart when they have not, so the shark
line is not exactly like for like. The dataflow records that difference
explicitly, which is the sort of thing that used to live only in a report. The
20% line is the limit reference point used for the tuna stocks, and does not
apply to swordfish or to the shark.
[View and download this data](https://stats.pacificdata.org/vis?df%5Bds%5D=ds%3ASPC2&df%5Bid%5D=DF_SAM_CATCH&df%5Bag%5D=SPC&df%5Bvs%5D=2.0&dq=..A.dep%2Bdep_sb0._T._T._T._T._T&pd=1952,2024&to%5BTIME_PERIOD%5D=true).*

![](catch-by-species.png){width=16cm}

*Figure 2. Model-estimated catch by species since 1952. These are outputs of
the stock assessment models and can differ from the official catch statistics
compiled from logbooks, which are published by the
[WCPFC](https://www.wcpfc.int/scientific-data). The vertical scale is
logarithmic because the species span almost four orders of magnitude, from more
than a million tonnes of skipjack a year to a few hundred tonnes of shark.
[View and download this data](https://stats.pacificdata.org/vis?df%5Bds%5D=ds%3ASPC2&df%5Bid%5D=DF_SAM_CATCH&df%5Bag%5D=SPC&df%5Bvs%5D=2.0&dq=..A.catch._T._T._T._T._T&pd=1952,2024&to%5BTIME_PERIOD%5D=true).*

### More context, not just more numbers

Alongside the data, the dataflow now carries structured documentation: who
produced each assessment, which report it comes from, under what licence the
data may be reused, how the figures were processed, and what caveats apply.

Some of that documentation applies to the whole dataflow and some to a single
species or a single indicator, so a caution about one measure appears exactly
where it is relevant.

This matters because the numbers need context to be read correctly. These are
outputs of each assessment's reference model. Formal management advice rests on
a wider set of models that explore uncertainty, so the figures here should not
be read as the assessed status of a stock. That caution now travels with the
data rather than living in a separate report.

Three new measures also appear, comparing spawning biomass and fishing
mortality against sustainable reference points, along with a new breakdown by
sex for the assessments that estimate it.

![](coverage.png){width=16cm}

*Figure 3. Years covered by each assessment, with the number of data points
behind each. [View and download this data](https://stats.pacificdata.org/vis?df%5Bds%5D=ds%3ASPC2&df%5Bid%5D=DF_SAM_CATCH&df%5Bag%5D=SPC&df%5Bvs%5D=2.0&dq=..A.._T._T._T._T._T&pd=1952,2024&to%5BTIME_PERIOD%5D=true).*

### Getting the data

Everything is available through the Pacific Data Hub's .Stat Explorer, where it
can be browsed, charted and downloaded in everyday formats including Excel and
CSV. Advanced users can query it directly through the API for use in
dashboards, notebooks and applications, and can now retrieve the documentation
alongside the data in the same way.

Everything in the dataflow is an output of a stock assessment model, including
the catch series. Official catch statistics for the region, compiled from
logbooks, are published separately through
[WCPFC scientific data](https://www.wcpfc.int/scientific-data).

The work is a continuing collaboration between SPC's Statistics for Development
and Fisheries, Aquaculture and Marine Ecosystems divisions. The assessments
themselves are produced by SPC's Oceanic Fisheries Programme and partners, and
presented each year to the Western and Central Pacific Fisheries Commission's
Scientific Committee. The oceanic whitetip shark assessment was produced by
Dragonfly Data Science with WCPFC funding.

Further assessments will be added as they are published.

Explore the dataflow here: Pacific Data Hub > .Stat Explorer > Fish stock
assessment of Tuna, Billfish and Sharks in the Pacific Ocean

---

## Notes for the editor, not for publication

- **Deliberate omission.** Individual depletion percentages are not quoted in
  the text. They are visible in Figure 1, which is appropriate for a data
  release, but quoting a figure such as the shark's would read as a stock status
  statement. Status comes from the assessment ensembles, not from the reference
  run published here. The paragraph beginning "This matters because" carries that
  caveat and should not be cut.
- **Figure 1 and the shark.** Verified against the assessment report: the
  oceanic whitetip uses SB/SB0 "with SB0 the unfished spawning biomass at
  equilibrium", a single constant (1,216 t, confirmed constant across all 29
  years of the series). The tunas and swordfish use SB/SB_F=0, a baseline that
  moves year to year; for swordfish it varies by 23% across the series. The two
  answer different questions and are held as separate indicators in the
  dataflow, `dep` and `dep_sb0`. If the figure is cropped or simplified, keep
  the dashed styling and the caption sentence explaining it. The direction is
  not in doubt, the assessment does find a heavily depleted stock, but the
  precise percentage is not comparable with the tuna figures.
- **Review changes applied.** Assessment years are 2023 to 2025, so "over more
  than a decade" was wrong and is removed. "Reported catch" is now
  "model-estimated catch" throughout, including the chart title inside Figure 2,
  since the series comes from the assessment models rather than from logbooks.
  The 20% reference line is scoped to tunas in both the caption and the chart.
  Figure 1 and 2 now label the albacore stock "SP albacore" rather than
  "Albacore". The WCPFC scientific data page is linked twice, at Figure 2 and
  under "Getting the data".
- **Still to do outside this document.** `CL_SAM_INDICATORS` needs the renamed
  `catch` label and the thirteen new descriptions, and the referential metadata
  needs the catch caveat and the WCPFC link. Both are drafted in
  `docs/metadata/indicator-names-and-descriptions.md` and neither is uploaded.
- **Numbers, all verified against the published dataflow on 6 August 2026:**
  544,035 observations in 3,239 series; six species; 13 indicators; 1952 to
  2024. Figure 1 draws on 363 observations (334 under `dep`, 29 under
  `dep_sb0`), Figure 2 on 363. The article says "more than 544,000", which
  stays true as further assessments load.
- **Figure links.** Each caption ends with a link to the Data Explorer view that
  figure was drawn from, on the public dissemination dataspace against version
  2.0 of the dataflow. The data is already public, so the links are live now. The filter in each case is annual frequency at stock level, meaning
  the totals across area, fishery, age, sex and life stage. Readers who clear
  those filters get the full regional, fishery and age breakdowns. The links
  were checked against live data and return the same observation counts as the
  charts.
- **Licence.** The dataflow is published under CC BY 4.0. Attribution should
  name the assessment authors, not only SPC.
- **Figures** are supplied as both SVG and PNG, same filenames. Use the SVG
  unless the CMS needs raster; it scales cleanly and the text stays selectable.
  This document embeds the PNGs.
- **Figure labelling.** The line charts name each species next to its own line
  rather than in a legend, so nothing has to be looked up and the charts stay
  legible when scaled down for mobile. Placement is computed, not hand-set, so
  the labels follow the data if a figure is regenerated. Colours are the
  Okabe-Ito palette, which stays distinguishable to readers with colour vision
  deficiency and in greyscale, but the labels mean the figures do not depend on
  colour being distinguished at all.
