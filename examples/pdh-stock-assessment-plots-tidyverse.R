# Comparing six Pacific stock assessments, the tidyverse way
# ==========================================================
#
# The same three figures as `pdh-stock-assessment-plots.R`, built with rsdmx,
# dplyr and ggplot2 instead of base R. Read them side by side: the base version
# shows what the API actually returns and what you have to handle yourself,
# this one shows how little is left once the ecosystem handles it for you.
#
# Run it with:  Rscript pdh-stock-assessment-plots-tidyverse.R
#
#   install.packages(c("rsdmx", "dplyr", "ggplot2", "xml2"))
#
# The tidyverse metapackage is deliberately not used. It imports ragg, which
# needs fontconfig headers to build and is not needed here, so the member
# packages are loaded individually.
#
# Data: SPC, Pacific Data Hub .Stat, dataflow SPC:DF_SAM_CATCH(2.0), CC BY 4.0.
# The values are the reference model of each assessment and are not a statement
# of stock status; formal advice rests on a wider set of models that explore
# uncertainty.
#
# This script is released under CC BY 4.0. Reuse and adapt it freely.

library(rsdmx)
library(dplyr)
library(ggplot2)


# ---------------------------------------------------------------------------
# 1. Reading from the API
# ---------------------------------------------------------------------------
#
# rsdmx speaks SDMX-ML directly, so there is no `?format=csv` and no CSV to
# parse. Better still, the Pacific Data Hub is one of the service providers
# rsdmx ships with, listed as "PDH" by getSDMXServiceProviders(), so a query
# needs no URL at all: name the provider, the dataflow and the key.
#
# Two problems from the base R version disappear here. Codes arrive as
# character, so the UNIT_MEASURE code `T` for tonnes stays `"T"` instead of
# being helpfully converted to logical TRUE. And there is no delimiter to get
# wrong when you ask for another language.

PROVIDER <- "PDH"
DATAFLOW <- "DF_SAM_CATCH"

# The built-in provider covers data queries only, so the codelist below is
# fetched by URL. That endpoint is the public dissemination host; the provider
# resolves to SPC's stable NSI host. Both serve the same published data.
BASE    <- "https://stats-sdmx-disseminate.pacificdata.org/rest"
AGENCY  <- "SPC"
VERSION <- "2.0"

LANG <- "en"    # "en" or "fr"; every label below follows

# Responses are cached so re-running does not re-query the server. All the
# queries together move about 200 KB, because each one asks for the slice it
# is going to draw. Requesting the whole dataflow would be 46 MB for the same
# three charts.
cache_dir <- ".cache"
dir.create(cache_dir, showWarnings = FALSE)

cached <- function(label, fn) {
  path <- file.path(cache_dir, paste0(label, ".rds"))
  if (file.exists(path)) return(readRDS(path))
  message("fetching ", label)
  x <- fn()
  saveRDS(x, path)
  x
}

# The key is positional: one slot per dimension, dots between, empty meaning
# "every value". This dataflow has nine:
#
#   YEAR_MODEL . SPECIES . FREQ . INDICATOR . AREA . FISHERY . AGE . SEX . STAGE
#
# The trailing `_T` codes matter. Totals and their breakdowns live in the same
# table, so a key that leaves those slots open returns catch by region and by
# fishery alongside the stock totals, and anything you then sum is double
# counted.
sdmx_data <- function(key, label) {
  cached(label, function() {
    readSDMX(providerId = PROVIDER, resource = "data",
             flowRef = DATAFLOW, key = key) |>
      as.data.frame() |>
      as_tibble()
  }) |>
    mutate(year = as.integer(substr(obsTime, 1, 4)),
           value = as.numeric(obsValue)) |>
    filter(!is.na(value))
}

TOTALS <- "_T._T._T._T._T"   # area, fishery, age, sex, life stage

# Depletion is two indicators, not one, and they are not interchangeable.
# `dep` compares spawning biomass against what the stock would be today had it
# never been fished, a baseline that moves year to year with how many young
# fish survived. `dep_sb0` compares against a fixed long-term unfished level.
# The tunas and swordfish report the first, the oceanic whitetip shark the
# second, so the shark line is not exactly like for like.
depletion <- sdmx_data(paste0("..A.dep+dep_sb0.", TOTALS), "depletion")
catch     <- sdmx_data(paste0("..A.catch.", TOTALS),       "catch")

# Codelists come back bilingual, which is the neat part: `as.data.frame()` on
# a codelist gives `id`, `label.en` and `label.fr`, so switching LANG above
# relabels every chart without touching anything else. This is also why no
# species name is hardcoded here.
#
# `resource = "codelist"` through the PDH provider returns "Unsupported SDMX
# service resource for this provider", so this one is requested by URL.
species_labels <- cached("cl_species", function() {
  readSDMX(paste0(BASE, "/codelist/", AGENCY, "/CL_FISH_SPECIES/1.0")) |>
    as.data.frame() |>
    as_tibble()
}) |>
  transmute(SPECIES = id, name = .data[[paste0("label.", LANG)]])

# Only the third chart needs what follows. The two line charts are complete
# with the queries above.
#
# That chart reports how many observations each assessment contributes, and
# that number cannot be derived from the slices already fetched. Downloading
# the whole dataflow to count its rows would cost 46 MB. The availability
# endpoint answers the same question in about 5 KB per call: which codes a key
# contains, its time range, and an `obs_count` annotation. Six calls describe
# half a million observations that never cross the wire.
#
# Drop this and the counts from the coverage chart, and the xml2 dependency
# goes with them.
#
# rsdmx does not model content constraints, so this reads the XML with xml2 and
# a pair of XPath expressions.
availability <- function(species) {
  cached(paste0("avail_", species), function() {
    url <- paste0(BASE, "/availableconstraint/", AGENCY, ",", DATAFLOW, ",",
                  VERSION, "/.", species, ".......?mode=exact&references=none")
    x <- xml2::read_xml(url)
    ns <- xml2::xml_ns(x)
    num <- function(xpath) {
      as.integer(substr(xml2::xml_text(xml2::xml_find_first(x, xpath, ns)), 1, 4))
    }
    tibble(
      SPECIES = species,
      n = as.integer(xml2::xml_text(xml2::xml_find_first(
        x, "//common:Annotation[@id='obs_count']/common:AnnotationTitle", ns))),
      from = num("//common:StartPeriod"),
      to   = num("//common:EndPeriod")
    )
  })
}


# ---------------------------------------------------------------------------
# 2. Presentation
# ---------------------------------------------------------------------------

# Largest stock first, which is roughly the order the lines appear.
species_order <- c("SKJ", "YFT", "BET", "ALB", "SWO", "OCS")

# In-line labels drop a trailing "Tuna" or "Shark", which the chart context
# makes redundant and which costs room where lines run close together.
species_name <- species_labels |>
  filter(SPECIES %in% species_order) |>
  mutate(SPECIES = factor(SPECIES, levels = species_order),
         short = sub(" (Tuna|Shark)$", "", name)) |>
  arrange(SPECIES)

# CL_FISH_SPECIES names the species. This assessment covers the South Pacific
# albacore stock rather than albacore everywhere, and SPC's published figures
# say so, so the chart label is overridden here.
short_of <- setNames(species_name$short, species_name$SPECIES)
short_of["ALB"] <- "SP albacore"
name_of  <- setNames(species_name$name,  species_name$SPECIES)

# Okabe-Ito: distinguishable to readers with colour vision deficiency and in
# greyscale. Since every line is also labelled directly, the figures do not
# depend on telling the colours apart at all.
species_col <- c(SKJ = "#D55E00", YFT = "#E69F00", BET = "#0072B2",
                 ALB = "#009E73", SWO = "#CC79A7", OCS = "#56B4E9")

theme_pdh <- function() {
  theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(colour = "#EEEEEE"),
      axis.text = element_text(colour = "#333333"),
      axis.title = element_text(colour = "#333333", size = 11),
      plot.title = element_text(colour = "#111111", size = 14, hjust = 0),
      plot.title.position = "plot",
      legend.position = "none",
      plot.margin = margin(12, 16, 8, 8)
    )
}

# Where to write each species name.
#
# A legend costs the reader a lookup per series, so each line is named next to
# itself. The question is where, and it is answered from the data: for every
# year, how far is this line from the nearest other line, and where is that gap
# widest. A self join expresses it directly.
#
# `scale` decides what "far apart" means, and `inv` undoes it. On a log axis a
# gap of 1000 tonnes is large down among the sharks and invisible up among the
# skipjack, so distances are measured after the same transformation the axis
# applies, and the answer is converted back only at the end.
#
# The label is then set beside its line rather than on it, on whichever side
# the nearest neighbour is not, because a label centred on its own line hides
# the very line it is naming.
label_points <- function(d, scale = identity, inv = identity,
                         recency = 0.3, offset = 0.035, edge = c(0.03, 0.09)) {
  pos <- d |> transmute(SPECIES, year, v = scale(value))
  step <- diff(range(pos$v)) * offset
  # A label needs room around it, so years too close to either end of the axis
  # are not candidates: a name centred on the last year of a series hangs off
  # the panel. The right margin is the wider of the two because the text is
  # centred and the longest names are the ones most likely to run over.
  span <- range(pos$year)
  keep <- seq(span[1] + diff(span) * edge[1], span[2] - diff(span) * edge[2])
  pos |>
    inner_join(pos, by = "year", relationship = "many-to-many") |>
    filter(year >= min(keep), year <= max(keep)) |>
    filter(SPECIES.x != SPECIES.y) |>
    summarise(gap = min(abs(v.x - v.y)),
              nearest = v.y[which.min(abs(v.x - v.y))],
              v = first(v.x),
              .by = c(SPECIES.x, year)) |>
    rename(SPECIES = SPECIES.x) |>
    # Ties go to the more recent year, which is where readers look first.
    mutate(rank = gap * (1 + recency * (year - min(year)) / diff(range(year)))) |>
    slice_max(rank, n = 1, by = SPECIES) |>
    mutate(label = short_of[SPECIES],
           value = inv(v + if_else(nearest > v, -1, 1) * step))
}

# geom_label rather than geom_text: the white box keeps the name readable where
# it crosses a gridline. label.size = 0 drops the border.
geom_species_label <- function(data) {
  geom_label(data = data, aes(x = year, y = value, label = label, colour = SPECIES),
             fill = "white", linewidth = 0, label.padding = unit(0.12, "lines"),
             size = 3.4, fontface = "bold", show.legend = FALSE)
}

out_dir <- "figures-tidyverse"
dir.create(out_dir, showWarnings = FALSE)

# ggsave twice, because SVG is what gets published and PNG is what you can
# actually look at: Cairo renders SVG text as glyph paths, so an SVG cannot be
# checked by reading it.
save_both <- function(plot, stem, width = 9, height = 5.2) {
  ggsave(file.path(out_dir, paste0(stem, ".svg")), plot,
         width = width, height = height, device = grDevices::svg, bg = "white")
  ggsave(file.path(out_dir, paste0(stem, ".png")), plot,
         width = width, height = height, dpi = 110, bg = "white")
}


# ---------------------------------------------------------------------------
# 3. The figures
# ---------------------------------------------------------------------------

dep <- depletion |> mutate(SPECIES = factor(SPECIES, levels = species_order))

p_dep <- ggplot(dep, aes(year, value, colour = SPECIES)) +
  geom_hline(yintercept = 0.2, colour = "#BBBBBB", linetype = "dotted",
             linewidth = 0.5) +
  annotate("text", x = 1952, y = 0.225, label = "20% limit reference point (tunas)",
           hjust = 0, size = 2.6, colour = "#888888") +
  # The shark is dashed because of the differing baseline described above.
  # Showing the difference is more honest than hiding it.
  geom_line(aes(linetype = SPECIES == "OCS"), linewidth = 0.9) +
  geom_species_label(label_points(dep)) +
  scale_linetype_manual(values = c("solid", "dashed")) +
  scale_colour_manual(values = species_col) +
  scale_y_continuous(labels = function(x) paste0(x * 100, "%"),
                     limits = c(0, 1.05), breaks = seq(0, 1, 0.2)) +
  scale_x_continuous(breaks = seq(1950, 2020, 10), limits = c(1950, 2026)) +
  labs(title = "How much of each stock remains, compared with no fishing",
       x = NULL, y = "Spawning biomass relative to an unfished stock") +
  theme_pdh()

save_both(p_dep, "depletion-by-species")

cat_d <- catch |>
  filter(value > 0) |>
  mutate(SPECIES = factor(SPECIES, levels = species_order))

p_catch <- ggplot(cat_d, aes(year, value, colour = SPECIES)) +
  geom_line(linewidth = 0.9) +
  # Distances measured in log space, matching the axis.
  geom_species_label(label_points(cat_d, scale = log10,
                                  inv = function(x) 10^x)) +
  scale_colour_manual(values = species_col) +
  # The axis runs down to 10 t because swordfish catch starts at 20 t in 1952.
  scale_y_log10(limits = c(1e1, 3e6), breaks = 10^(1:6),
                labels = c("10", "100", "1,000", "10,000", "100,000",
                           "1 million")) +
  scale_x_continuous(breaks = seq(1950, 2020, 10), limits = c(1950, 2026)) +
  labs(title = "Model-estimated catch, from a million tonnes down to a few hundred",
       x = NULL, y = "Catch (tonnes per year, log scale)") +
  theme_pdh()

save_both(p_catch, "catch-by-species")

coverage <- bind_rows(lapply(species_order, availability)) |>
  mutate(SPECIES = factor(SPECIES, levels = rev(species_order)),
         name = name_of[as.character(SPECIES)])

p_cov <- ggplot(coverage, aes(y = SPECIES, colour = SPECIES)) +
  geom_segment(aes(x = from, xend = to, yend = SPECIES), linewidth = 5) +
  geom_text(aes(x = 2029, label = format(n, big.mark = ",")),
            hjust = 1, size = 3.2, colour = "#666666") +
  annotate("text", x = 2029, y = 6.55, label = "observations",
           hjust = 1, size = 2.9, colour = "#999999") +
  scale_colour_manual(values = species_col) +
  scale_y_discrete(labels = function(s) name_of[s]) +
  scale_x_continuous(breaks = c(seq(1950, 2020, 10), 2026),
                     limits = c(1950, 2029)) +
  coord_cartesian(clip = "off") +
  labs(title = "What the dataflow now covers",
       subtitle = "Years modelled by each assessment", x = NULL, y = NULL) +
  theme_pdh() +
  theme(panel.grid.major.y = element_blank(),
        plot.subtitle = element_text(colour = "#666666", size = 10))

save_both(p_cov, "coverage", height = 4.4)

message("wrote ", length(list.files(out_dir)), " files to ", out_dir, "/")
message(format(sum(coverage$n), big.mark = ","), " observations described")
