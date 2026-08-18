# Comparing six Pacific stock assessments, straight from the Pacific Data Hub
# ============================================================================
#
# A worked example of reading SPC's stock assessment data through the SDMx API
# and turning it into publication figures. It reproduces the three charts that
# accompany the Pacific Data Hub news update on the tuna, billfish and shark
# stock assessment dataflow.
#
# Run it with:  Rscript pdh-stock-assessment-plots.R
#
# There are no package dependencies. Everything below is base R, so this runs
# on a bare installation and the API calls are visible rather than hidden
# behind a client library. If you would rather use one, `rsdmx` and `readsdmx`
# both read the same endpoint.
#
# Data: SPC, Pacific Data Hub .Stat, dataflow SPC:DF_SAM_CATCH(2.0), CC BY 4.0.
# The assessments are produced by SPC's Oceanic Fisheries Programme and
# partners and presented to the WCPFC Scientific Committee. Values here are the
# reference model of each assessment and are not a statement of stock status;
# formal advice rests on a wider set of models that explore uncertainty.
#
# This script is released under CC BY 4.0. Reuse and adapt it freely.


# ---------------------------------------------------------------------------
# 1. The API
# ---------------------------------------------------------------------------
#
# The public dissemination endpoint serves SDMx 2.1 REST. A data query looks
# like:
#
#   {base}/data/{agency},{dataflow},{version}/{key}?format=csv
#
# The key is positional: one slot per dimension, separated by dots, and an
# empty slot means "every value". Order and meaning come from the data
# structure definition, which you can read at
#
#   https://stats-sdmx-disseminate.pacificdata.org/rest/datastructure/SPC/DSD_SAM_CATCH/2.0?references=all
#
# For this dataflow there are nine dimensions:
#
#   YEAR_MODEL . SPECIES . FREQ . INDICATOR . AREA . FISHERY . AGE . SEX . STAGE
#
# So `..A.catch._T._T._T._T._T` reads as: any assessment year, any species,
# annual frequency, the catch indicator, and the total across area, fishery,
# age, sex and life stage.
#
# Those trailing `_T` codes matter. This dataflow publishes both totals and
# their breakdowns in the same table, so a query that leaves them open returns
# catch by region and by fishery alongside the stock totals, and anything you
# then sum is double counted. Ask for `_T` when you want a stock-wide series.

BASE     <- "https://stats-sdmx-disseminate.pacificdata.org/rest"
AGENCY   <- "SPC"
DATAFLOW <- "DF_SAM_CATCH"
VERSION  <- "2.0"

# Responses are cached so that re-running the script does not re-query the
# server. Delete the directory to refresh.
cache_dir <- ".cache"
dir.create(cache_dir, showWarnings = FALSE)
options(timeout = 600)   # the default 60s is not enough for the full dataflow

# Ask for the slice you are going to plot, and nothing else. Every figure here
# is built from a query that returns tens of kilobytes. Requesting the whole
# dataflow instead would move 46 MB for the same three charts, which is slow
# for you and rude to the server.
#
# Two response formats are used below.
#
#   format=csv                 codes only
#   format=csvfilewithlabels   each dimension twice, the code then its name,
#                              in a column named after the concept: SPECIES
#                              holds "YFT" and Species holds "Yellowfin Tuna"
#
# Labels save a second request to the codelist, and mean no species names need
# hardcoding here: they arrive from the platform and stay correct if SPC
# revises them. They roughly triple the payload, so they are worth asking for
# on a small query and worth skipping on a large one.
#
# Add `Accept-Language: fr` to either and the same query answers in French. Be
# aware that the French response is semicolon-delimited, following the local
# convention, so read.csv would need `sep = ";"`.
sdmx_data <- function(key, label, labels = TRUE) {
  path <- file.path(cache_dir, paste0(label, ".csv"))
  if (!file.exists(path)) {
    url <- paste0(BASE, "/data/", AGENCY, ",", DATAFLOW, ",", VERSION, "/",
                  utils::URLencode(key), "?format=",
                  if (labels) "csvfilewithlabels" else "csv")
    message("fetching ", label)
    utils::download.file(url, path, quiet = TRUE)
  }

  # Every column is read as text on purpose. R's automatic type conversion
  # turns the UNIT_MEASURE code `T`, meaning tonnes, into the logical TRUE,
  # and would do the same to any code that happens to look like a number, a
  # date or a boolean. Convert explicitly instead, once you know which column
  # is which.
  d <- utils::read.csv(path, colClasses = "character", check.names = TRUE)
  d$value <- as.numeric(d$OBS_VALUE)
  # TIME_PERIOD is "1998" for annual series and "1998-Q3" for quarterly ones,
  # so the year is the first four characters either way.
  d$year <- as.integer(substr(d$TIME_PERIOD, 1, 4))
  d[!is.na(d$value), ]
}

# How much data is behind a query, without downloading any of it.
#
# The availability endpoint answers what a key actually contains: which codes
# appear, the time range covered, and an `obs_count` annotation. It is about
# 5 KB per call, so the coverage chart below costs six small requests instead
# of the half-million rows it describes.
#
# The response is SDMX-ML. Three values are pulled out by pattern rather than
# by parsing, to keep this script free of package dependencies. Use a real XML
# parser, `xml2` for instance, for anything beyond a couple of known fields.
sdmx_availability <- function(key, label) {
  path <- file.path(cache_dir, paste0(label, ".xml"))
  if (!file.exists(path)) {
    url <- paste0(BASE, "/availableconstraint/", AGENCY, ",", DATAFLOW, ",",
                  VERSION, "/", utils::URLencode(key),
                  "?mode=exact&references=none")
    message("fetching availability for ", label)
    utils::download.file(url, path, quiet = TRUE)
  }
  x <- paste(readLines(path, warn = FALSE), collapse = " ")
  pick <- function(pattern) {
    m <- regmatches(x, regexec(pattern, x, perl = TRUE))[[1]]
    if (length(m) < 2) NA_integer_ else as.integer(m[2])
  }
  data.frame(
    n    = pick('id="obs_count">\\s*<common:AnnotationTitle>(\\d+)<'),
    from = pick('<common:StartPeriod[^>]*>(\\d{4})'),
    to   = pick('<common:EndPeriod[^>]*>(\\d{4})')
  )
}


# ---------------------------------------------------------------------------
# 2. The queries
# ---------------------------------------------------------------------------

TOTALS <- "_T._T._T._T._T"   # area, fishery, age, sex, life stage

# Depletion is two indicators, not one, and they are not interchangeable.
# `dep` compares spawning biomass against what the stock would be today had it
# never been fished, a baseline that moves from year to year with how many
# young fish actually survived. `dep_sb0` compares against a fixed long-term
# unfished level. The tunas and swordfish report the first, the oceanic
# whitetip shark the second, so the shark line is not exactly like for like.
# The dataflow keeps them apart rather than merging them into one series.
depletion <- sdmx_data(paste0("..A.dep+dep_sb0.", TOTALS), "depletion")
catch     <- sdmx_data(paste0("..A.catch.", TOTALS),       "catch")

# These two keys are the same ones behind the "View and download this data"
# links under the published figures, so what you get here is exactly what a
# reader sees in the Data Explorer.

# Largest stock first, which is also roughly the order the lines appear.
species_order <- c("SKJ", "YFT", "BET", "ALB", "SWO", "OCS")

# The third chart describes the whole dataflow, but it needs only three numbers
# per species: first year, last year, and how many observations there are. Six
# availability calls answer that in about 30 KB, without transferring any of
# the half-million observations being counted.
coverage <- do.call(rbind, lapply(species_order, function(s)
  cbind(sp = s, sdmx_availability(paste0(".", s, "......."), paste0("avail_", s)))))


# ---------------------------------------------------------------------------
# 3. Presentation
# ---------------------------------------------------------------------------

# Full names come from the API. The in-line labels drop the trailing "Tuna" or
# "Shark", which the chart context makes redundant, and which costs horizontal
# room where lines run close together.
species_name <- with(unique(catch[, c("SPECIES", "Species")]),
                     setNames(Species, SPECIES))[species_order]
species_short <- sub(" (Tuna|Shark)$", "", species_name)
# CL_FISH_SPECIES names the species. This assessment covers the South Pacific
# albacore stock rather than albacore everywhere, and SPC's published figures
# say so, so the chart label is overridden here.
species_short["ALB"] <- "SP albacore"

# Okabe-Ito: distinguishable to readers with colour vision deficiency and in
# greyscale. Because every line is also labelled directly, the figures do not
# depend on telling the colours apart at all.
species_col <- c(SKJ = "#D55E00", YFT = "#E69F00", BET = "#0072B2",
                 ALB = "#009E73", SWO = "#CC79A7", OCS = "#56B4E9")

out_dir <- "figures"
dir.create(out_dir, showWarnings = FALSE)

# Each figure is written as SVG for publication and PNG for review. Cairo turns
# SVG text into glyph paths, so an SVG cannot be checked by reading it, and
# having the raster alongside is the quickest way to see what you made.
open_dev <- function(fmt, stem, width = 9, height = 5.2, left = 5.6, right = 1.6) {
  path <- file.path(out_dir, paste0(stem, ".", fmt))
  if (fmt == "svg") {
    svg(path, width = width, height = height, bg = "white", pointsize = 12)
  } else {
    png(path, width = width * 110, height = height * 110, res = 110,
        bg = "white", type = "cairo")
  }
  par(mar = c(3.6, left, 2.8, right), family = "sans", las = 1,
      cex.axis = 0.9, col.axis = "#333333", fg = "#666666", mgp = c(3, 0.7, 0))
}

# With las = 1 the tick labels are wide, so the axis title needs placing by
# hand rather than through plot(ylab = ), which would sit it on top of them.
y_label <- function(text, line = 3.4) {
  mtext(text, side = 2, line = line, las = 0, cex = 0.95, col = "#333333")
}


# ---------------------------------------------------------------------------
# 4. Naming lines in place instead of with a legend
# ---------------------------------------------------------------------------
#
# A legend makes the reader look away from the chart, match a colour, and look
# back, once per series. Writing each name next to its own line removes that,
# and frees the space a legend would occupy.
#
# The question is where to put it, and the data answers it: for every year, ask
# how far this line runs from the nearest other line across the width the name
# will occupy, then write the name where that gap is widest, nudged to the side
# the neighbour is not on.
#
# `scale` says what "far apart" means and `inv` undoes it. On a log axis a gap
# of 1,000 tonnes is large among the sharks and invisible among the skipjack,
# so distances are measured after the transformation the axis applies. Staying
# in that space is also why none of this needs device coordinates: user
# coordinates on a log axis are already log10, which is exactly what `scale`
# produces.

# Every other series' values across the span the name will cover, transformed.
#
# The window matters. Measuring the gap at a single year picks spots where a
# steeply falling line is about to cross the space the name needs: the gap is
# wide at that year and gone two years later. Asking across the label's own
# width avoids that without any notion of a bounding box.
others_near <- function(series, sp, year, halfwidth, scale) {
  v <- unlist(lapply(series[names(series) != sp], function(e)
    scale(e$y[abs(e$x - year) <= halfwidth])))
  v[!is.na(v)]
}

# `edge` keeps names away from the ends of the axis, where a centred label
# would hang off the panel. The right margin is the wider of the two, because
# the longest names are the ones most likely to run over.
label_points <- function(series, scale, halfwidth,
                         offset = 0.035, edge = c(0.03, 0.09)) {
  years <- range(unlist(lapply(series, `[[`, "x")))
  limits <- years + c(1, -1) * diff(years) * edge
  step <- diff(range(scale(unlist(lapply(series, `[[`, "y"))))) * offset

  do.call(rbind, lapply(names(series), function(sp) {
    d <- series[[sp]]
    d <- d[d$x >= limits[1] & d$x <= limits[2], ]
    gap <- vapply(seq_len(nrow(d)), function(i) {
      o <- others_near(series, sp, d$x[i], halfwidth[[sp]], scale)
      if (length(o) == 0) NA_real_ else min(abs(o - scale(d$y[i])))
    }, numeric(1))
    i <- which.max(gap)
    here <- scale(d$y[i])
    near <- others_near(series, sp, d$x[i], halfwidth[[sp]], scale)
    nearest <- near[which.min(abs(near - here))]
    data.frame(sp = sp, x = d$x[i],
               y = here + if (nearest > here) -step else step)
  }))
}

# strwidth and strheight report user coordinates, so on a log axis strheight is
# already in the transformed space the positions were computed in, and only the
# final conversion back needs `inv`.
label_lines <- function(series, scale = identity, inv = identity, cex = 0.82) {
  # Half the width of each name, in years, which is what the search needs to
  # know about the space it has to keep clear.
  halfwidth <- lapply(species_short[names(series)],
                      function(lab) strwidth(lab, cex = cex) / 2)
  pts <- label_points(series, scale, halfwidth)
  for (i in seq_len(nrow(pts))) {
    lab <- species_short[pts$sp[i]]
    w <- strwidth(lab, cex = cex) / 2 + strwidth("n", cex = cex) * 0.6
    h <- strheight(lab, cex = cex) * 0.85
    # Opaque backing so the name stays readable over a gridline.
    rect(pts$x[i] - w, inv(pts$y[i] - h),
         pts$x[i] + w, inv(pts$y[i] + h), col = "white", border = NA)
    text(pts$x[i], inv(pts$y[i]), lab, col = species_col[pts$sp[i]],
         cex = cex, font = 2)
  }
}

# One data frame per species, in the order the lines are drawn.
series_list <- function(d) {
  sp <- intersect(species_order, unique(d$SPECIES))
  setNames(lapply(sp, function(s) {
    e <- d[d$SPECIES == s, ]
    e <- e[order(e$year), ]
    data.frame(x = e$year, y = e$value)
  }), sp)
}


# ---------------------------------------------------------------------------
# 5. The figures
# ---------------------------------------------------------------------------

draw_all <- function(fmt) {

  # -- Depletion ------------------------------------------------------------
  # The shark is drawn dashed because of the differing baseline described
  # above. Showing the difference is more honest than hiding it.
  open_dev(fmt, "depletion-by-species")
  plot(NA, xlim = c(1950, 2025), ylim = c(0, 1.05),
       xlab = "", ylab = "", main = "", axes = FALSE)
  y_label("Spawning biomass relative to an unfished stock")
  abline(h = seq(0, 1, 0.2), col = "#EEEEEE", lwd = 1)
  abline(h = 0.2, col = "#BBBBBB", lwd = 1.4, lty = 3)
  text(1952, 0.225, "20% limit reference point (tunas)", cex = 0.72,
       col = "#888888", adj = 0)
  axis(1, at = seq(1950, 2025, 10), col = "#CCCCCC")
  axis(2, at = seq(0, 1, 0.2), labels = paste0(seq(0, 100, 20), "%"),
       col = "#CCCCCC")
  for (sp in species_order) {
    d <- series_list(depletion)[[sp]]
    if (is.null(d)) next
    lines(d$x, d$y, col = species_col[sp], lwd = 2.4,
          lty = if (sp == "OCS") 2 else 1)
  }
  title(main = "How much of each stock remains, compared with no fishing",
        adj = 0, cex.main = 1.15, font.main = 1, col.main = "#111111",
        line = 1.2)
  label_lines(series_list(depletion))
  dev.off()

  # -- Catch ----------------------------------------------------------------
  # Log scale, because the species span almost four orders of magnitude, which
  # is itself the story. The axis runs down to 10 t: swordfish catch starts at
  # 20 t in 1952 and would otherwise drop off the panel edge.
  open_dev(fmt, "catch-by-species", left = 6.2)
  plot(NA, xlim = c(1950, 2025), ylim = c(1e1, 3e6), log = "y",
       xlab = "", ylab = "", axes = FALSE)
  y_label("Catch (tonnes per year, log scale)", line = 4.4)
  abline(h = 10^(1:6), col = "#EEEEEE", lwd = 1)
  axis(1, at = seq(1950, 2025, 10), col = "#CCCCCC")
  axis(2, at = 10^(1:6),
       labels = c("10", "100", "1,000", "10,000", "100,000", "1 million"),
       col = "#CCCCCC")
  for (sp in species_order) {
    d <- series_list(catch)[[sp]]
    if (is.null(d)) next
    lines(d$x, d$y, col = species_col[sp], lwd = 2.4)
  }
  title(main = "Model-estimated catch, from a million tonnes down to a few hundred",
        adj = 0, cex.main = 1.15, font.main = 1, col.main = "#111111",
        line = 1.2)
  label_lines(series_list(catch), scale = log10, inv = function(x) 10^x)
  dev.off()

  # -- Coverage -------------------------------------------------------------
  cov <- coverage[rev(seq_len(nrow(coverage))), ]

  open_dev(fmt, "coverage", height = 4.4)
  par(mar = c(4.2, 11, 3.4, 5.5))
  plot(NA, xlim = c(1950, 2026.5), ylim = c(0.5, nrow(cov) + 0.5),
       xlab = "", ylab = "", axes = FALSE)
  # Three axis calls: one for an unbroken line across the full range, then the
  # decade ticks, then 2026 on its own so R does not drop its label for
  # crowding against 2020.
  axis(1, at = c(1950, 2026), labels = FALSE, lwd.ticks = 0, col = "#CCCCCC")
  axis(1, at = seq(1950, 2020, 10), lwd = 0, lwd.ticks = 1, col = "#CCCCCC")
  axis(1, at = 2026, lwd = 0, lwd.ticks = 1, col = "#CCCCCC")
  for (i in seq_len(nrow(cov))) {
    sp <- cov$sp[i]
    segments(cov$from[i], i, cov$to[i], i, col = species_col[sp],
             lwd = 11, lend = 1)
    mtext(species_name[sp], side = 2, at = i, las = 1, adj = 1,
          line = 0.6, cex = 0.85, col = "#222222")
    mtext(format(cov$n[i], big.mark = ","), side = 4, at = i, las = 1, adj = 1,
          line = 4.4, cex = 0.8, col = "#666666")
  }
  mtext("observations", side = 4, at = nrow(cov) + 0.9, las = 1, adj = 1,
        line = 4.4, cex = 0.75, col = "#999999")
  title(main = "What the dataflow now covers", adj = 0, cex.main = 1.15,
        font.main = 1, col.main = "#111111", line = 1.6)
  mtext("Years modelled by each assessment", side = 3, adj = 0, line = 0.4,
        cex = 0.85, col = "#666666")
  dev.off()
}

for (format in c("svg", "png")) draw_all(format)

message("wrote ", length(list.files(out_dir)), " files to ", out_dir, "/")
message(format(sum(coverage$n), big.mark = ","), " observations described, ",
        format(sum(file.size(list.files(cache_dir, full.names = TRUE))) / 1024,
               digits = 3), " KB downloaded")
