# Comparing six Pacific stock assessments, with sdmxdata
# ======================================================
#
# The third of three versions of the same three figures. The first uses base R
# and nothing else, the second rsdmx and ggplot2, this one sdmxdata.
#
# The drawing here is the same as in the rsdmx version. Everything interesting
# is in how the data arrives, and the difference is worth seeing: sdmxdata is
# the only one of the three where the positional key disappears entirely.
#
# Run it with:  Rscript pdh-stock-assessment-plots-sdmxdata.R
#
# sdmxdata is not on CRAN yet:
#
#   install.packages("sdmxdata",
#                    repos = c("https://edwindj.r-universe.dev",
#                              "https://cloud.r-project.org"))
#   install.packages(c("dplyr", "ggplot2", "xml2"))
#
# Data: SPC, Pacific Data Hub .Stat, dataflow SPC:DF_SAM_CATCH(2.0), CC BY 4.0.
# The values are the reference model of each assessment and are not a statement
# of stock status; formal advice rests on a wider set of models that explore
# uncertainty.
#
# This script is released under CC BY 4.0. Reuse and adapt it freely.

library(sdmxdata)
library(dplyr)
library(ggplot2)


# ---------------------------------------------------------------------------
# 1. Pointing the client at the Pacific Data Hub
# ---------------------------------------------------------------------------
#
# sdmxdata ships a table of known endpoints, `data(endpoints)`, which currently
# holds nine and does not include the Pacific Data Hub. That is not a problem:
# `sdmx_endpoint()` takes any SDMx REST base URL, which is all a .Stat Suite
# platform needs.

PDH_BASE <- "https://stats-sdmx-disseminate.pacificdata.org/rest"

PDH     <- sdmx_endpoint(PDH_BASE)
AGENCY  <- "SPC"
FLOW    <- "DF_SAM_CATCH"
VERSION <- "2.0"

LANG <- "en"    # "en" or "fr"; every label below follows


# ---------------------------------------------------------------------------
# 2. Finding out what is in there
# ---------------------------------------------------------------------------
#
# Before querying, ask the dataflow what it is made of. This is the step the
# other two versions have to do by reading documentation: which dimensions
# exist, in what order, and which codes each one accepts.
#
# `$codes` on any dimension is a data frame of id and name, so this is also
# where the species names come from. Nothing is hardcoded, and switching LANG
# above relabels every chart.

dsd <- get_dataflow_structure(PDH, agencyID = AGENCY, id = FLOW,
                              version = VERSION, language = LANG)

message("dataflow: ", dsd$name)
message("dimensions: ", paste(names(dsd$dimensions), collapse = ", "))

species_codes <- dsd$dimensions$SPECIES$codes |>
  as_tibble() |>
  select(SPECIES = id, name)


# ---------------------------------------------------------------------------
# 3. Querying without building a key
# ---------------------------------------------------------------------------
#
# This is what sdmxdata is for. An SDMx key is positional, so in the other two
# versions the catch query reads `..A.catch._T._T._T._T._T`, and getting a dot
# in the wrong place returns plausible, wrong data rather than an error. Here
# the same query is a named list, and the package assembles the key.
#
# The `_T` codes still matter, and they are the reason to write them out. This
# dataflow publishes totals and their breakdowns in the same table, so a query
# that omits them returns catch by region and by fishery alongside the stock
# totals, and anything you then sum is double counted. Named filters make that
# choice legible instead of hiding it in a row of dots.

TOTALS <- list(FREQ = "A", AREA = "_T", FISHERY = "_T",
               AGE = "_T", SEX = "_T", STAGE = "_T")

# `dim_contents = "id"` keeps codes in the columns, which is what the joins and
# the colour scale below key on. Use "label" for names, or "both" for
# "YFT: Yellowfin Tuna". The package resolves them either way, so the base R
# version's trap, where read.csv turns the UNIT_MEASURE code `T` for tonnes
# into logical TRUE, cannot happen here.
observations <- function(filters) {
  get_observations(PDH, agencyID = AGENCY, id = FLOW, version = VERSION,
                   filter_on = c(TOTALS, filters),
                   dim_contents = "id",
                   language = LANG) |>
    as_tibble() |>
    mutate(across(where(is.factor), as.character),
           year = as.integer(substr(TIME_PERIOD, 1, 4)),
           value = as.numeric(OBS_VALUE)) |>
    filter(!is.na(value))
}

# Depletion is two indicators, not one, and they are not interchangeable.
# `dep` compares spawning biomass against what the stock would be today had it
# never been fished, a baseline that moves year to year with how many young
# fish survived. `dep_sb0` compares against a fixed long-term unfished level.
# The tunas and swordfish report the first, the oceanic whitetip shark the
# second, so the shark line is not exactly like for like. A vector in
# `filter_on` becomes an OR across codes.
depletion <- observations(list(INDICATOR = c("dep", "dep_sb0")))
catch     <- observations(list(INDICATOR = "catch"))

# Only the third chart needs what follows. The two line charts are complete
# with the two queries above.
#
# That chart reports how many observations each assessment contributes, and
# that cannot be derived from the slices already fetched. Downloading the whole
# dataflow to count its rows would move 46 MB. The availability endpoint
# answers the same question in about 5 KB per call: which codes a key contains,
# its time range, and an `obs_count` annotation.
#
# sdmxdata does not wrap that endpoint, so this is a plain XML read, and the
# one place in this script where a key has to be written positionally after
# all: `.SKJ.......` is species in slot two and everything else open. Drop this
# helper, and the counts from the coverage chart, and the xml2 dependency goes
# with it.
cache_dir <- ".cache"
dir.create(cache_dir, showWarnings = FALSE)

availability <- function(species) {
  path <- file.path(cache_dir, paste0("avail_", species, ".rds"))
  if (file.exists(path)) return(readRDS(path))
  url <- paste0(PDH_BASE, "/availableconstraint/",
                AGENCY, ",", FLOW, ",", VERSION,
                "/.", species, ".......?mode=exact&references=none")
  x <- xml2::read_xml(url)
  ns <- xml2::xml_ns(x)
  text_at <- function(xpath) {
    xml2::xml_text(xml2::xml_find_first(x, xpath, ns))
  }
  out <- tibble(
    SPECIES = species,
    n = as.integer(text_at(
      "//common:Annotation[@id='obs_count']/common:AnnotationTitle")),
    from = as.integer(substr(text_at("//common:StartPeriod"), 1, 4)),
    to   = as.integer(substr(text_at("//common:EndPeriod"), 1, 4))
  )
  saveRDS(out, path)
  out
}


# ---------------------------------------------------------------------------
# 4. Presentation
# ---------------------------------------------------------------------------

# Largest stock first, which is roughly the order the lines appear.
species_order <- c("SKJ", "YFT", "BET", "ALB", "SWO", "OCS")

# In-line labels drop a trailing "Tuna" or "Shark", which the chart context
# makes redundant and which costs room where lines run close together.
species_name <- species_codes |>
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

# Where to write each species name. A legend costs the reader a lookup per
# series, so each line is named next to itself, at the year where its gap to
# the nearest other line is widest. `scale` decides what "far apart" means and
# `inv` undoes it, because on a log axis a gap of 1,000 tonnes is large among
# the sharks and invisible among the skipjack.
label_points <- function(d, scale = identity, inv = identity,
                         recency = 0.3, offset = 0.035, edge = c(0.03, 0.09)) {
  pos <- d |> transmute(SPECIES, year, v = scale(value))
  step <- diff(range(pos$v)) * offset
  span <- range(pos$year)
  keep <- c(span[1] + diff(span) * edge[1], span[2] - diff(span) * edge[2])
  pos |>
    inner_join(pos, by = "year", relationship = "many-to-many") |>
    filter(year >= keep[1], year <= keep[2]) |>
    filter(SPECIES.x != SPECIES.y) |>
    summarise(gap = min(abs(v.x - v.y)),
              nearest = v.y[which.min(abs(v.x - v.y))],
              v = first(v.x),
              .by = c(SPECIES.x, year)) |>
    rename(SPECIES = SPECIES.x) |>
    mutate(rank = gap * (1 + recency * (year - min(year)) / diff(range(year)))) |>
    slice_max(rank, n = 1, by = SPECIES) |>
    mutate(label = short_of[SPECIES],
           value = inv(v + if_else(nearest > v, -1, 1) * step))
}

geom_species_label <- function(data) {
  geom_label(data = data, aes(x = year, y = value, label = label, colour = SPECIES),
             fill = "white", linewidth = 0, label.padding = unit(0.12, "lines"),
             size = 3.4, fontface = "bold", show.legend = FALSE)
}

out_dir <- "figures-sdmxdata"
dir.create(out_dir, showWarnings = FALSE)

save_both <- function(plot, stem, width = 9, height = 5.2) {
  ggsave(file.path(out_dir, paste0(stem, ".svg")), plot,
         width = width, height = height, device = grDevices::svg, bg = "white")
  ggsave(file.path(out_dir, paste0(stem, ".png")), plot,
         width = width, height = height, dpi = 110, bg = "white")
}


# ---------------------------------------------------------------------------
# 5. The figures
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
  mutate(SPECIES = factor(SPECIES, levels = rev(species_order)))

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
