# Comparative plots for the public release announcement.
#
# Not part of the pipeline. Run separately:  Rscript src/news_plots.R
#
# The point these make is the point of the dataflow: six assessments produced by
# two different software packages, on one axis, directly comparable. That is
# what harmonised dissemination buys over a folder of per-assessment CSVs.

library(readr)
library(dplyr)
library(stringr)

out_dir <- "news"
dir.create(out_dir, showWarnings = FALSE)

species_order <- c("SKJ", "YFT", "BET", "ALB", "SWO", "OCS")
species_label <- c(
  SKJ = "Skipjack tuna", YFT = "Yellowfin tuna", BET = "Bigeye tuna",
  ALB = "South Pacific albacore", SWO = "Swordfish",
  OCS = "Oceanic whitetip shark"
)
# Okabe-Ito, chosen so the series stay distinguishable in greyscale and to
# readers with colour vision deficiency.
species_col <- c(
  SKJ = "#D55E00", YFT = "#E69F00", BET = "#0072B2",
  ALB = "#009E73", SWO = "#CC79A7", OCS = "#56B4E9"
)
# Direct labels replace the legend, so they need to be short enough to sit in
# the right margin without dominating the figure.
species_short <- c(
  SKJ = "Skipjack", YFT = "Yellowfin", BET = "Bigeye",
  ALB = "SP albacore", SWO = "Swordfish", OCS = "Oceanic whitetip"
)

all_data <- list.files("data", pattern = "^DF_FISH_CATCH_.*csv$", full.names = TRUE) |>
  lapply(\(f) read_delim(f, delim = ";", show_col_types = FALSE,
                         col_types = cols(.default = col_character()))) |>
  bind_rows() |>
  mutate(value = as.numeric(OBS_VALUE), year = as.integer(str_sub(TIME_PERIOD, 1, 4)))

# Stock-wide annual series: no area, fishery, age, sex or stage breakdown.
stockwide <- all_data |>
  filter(FREQ == "A", AREA == "_T", FISHERY == "_T",
         AGE == "_T", SEX == "_T", STAGE == "_T")

# Every figure is rendered twice: SVG for publication, PNG so the result can
# actually be looked at (Cairo turns SVG text into glyph paths, so an SVG is not
# greppable and not a useful check).
fmt <- "svg"

open_dev <- function(stem, width = 9, height = 5.2, left = 5.6, right = 1.2) {
  path <- file.path(out_dir, paste0(stem, ".", fmt))
  if (fmt == "svg") {
    svg(path, width = width, height = height, bg = "white", pointsize = 12)
  } else {
    png(path, width = width * 110, height = height * 110, res = 110,
        bg = "white", type = "cairo")
  }
  # Labels sit in the right margin now, so the bottom margin only carries the
  # year axis.
  par(mar = c(3.6, left, 2.8, right), family = "sans", las = 1,
      cex.axis = 0.9, col.axis = "#333333", fg = "#666666", mgp = c(3, 0.7, 0))
}

# The y label has to clear the tick labels, which are wide when las = 1 and the
# values are spelled out. Place it explicitly rather than trusting plot(ylab=).
y_label <- function(text, line = 3.8) {
  mtext(text, side = 2, line = line, las = 0, cex = 0.95, col = "#333333")
}

# Direct labels instead of a legend: less space, and no round trip between key
# and chart. The label goes wherever its own line has the most room, which is
# rarely the end of the series -- on the depletion chart the lines converge at
# the right and fan out in the middle.
#
# All geometry is done in inches inside the plot region, where strwidth and
# strheight are directly comparable and a "gap" means the same thing on both
# axes.
#
# The conversion is done from par("usr") and par("pin") rather than through
# grconvert, which does not return true inches on these devices: a box built
# from strheight and positioned with grconvert comes out the wrong height, and
# wrong by a different factor on a log axis than on a linear one.
#
# On a log axis par("usr") is already log10, so data values are logged going in
# and exponentiated coming out.
in_x <- function(x) {
  u <- par("usr"); v <- if (par("xlog")) log10(x) else x
  (v - u[1]) / (u[2] - u[1]) * par("pin")[1]
}
in_y <- function(y) {
  u <- par("usr"); v <- if (par("ylog")) log10(y) else y
  (v - u[3]) / (u[4] - u[3]) * par("pin")[2]
}
un_x <- function(v) {
  u <- par("usr"); x <- u[1] + v / par("pin")[1] * (u[2] - u[1])
  if (par("xlog")) 10^x else x
}
un_y <- function(v) {
  u <- par("usr"); y <- u[3] + v / par("pin")[2] * (u[4] - u[3])
  if (par("ylog")) 10^y else y
}

label_geometry <- function(series, cex, pad) {
  list(
    x0 = 0, x1 = par("pin")[1], y0 = 0, y1 = par("pin")[2],
    pts = lapply(series, \(d) data.frame(x = in_x(d$x), y = in_y(d$y)))
  )
}

# Every candidate position for one label, scored. Nothing is vetoed outright:
# on the depletion chart the five tuna lines run within a few percentage points
# of each other for decades, so a hard "must not overlap" rule leaves some
# species with no admissible spot at all. Overlap is charged heavily instead,
# which still avoids it wherever avoiding it is possible and degrades to the
# least bad position when it is not.
#
# Candidates are the label centred over any point of its own line, just above
# or just below it. The offsets stay small on purpose: a label has to read as
# belonging to its line by proximity alone. Allowing it further away means
# drawing a leader line to reattach it, and a chart of labels on leaders is a
# legend again, only more cluttered.
label_offsets <- c(0.9, 1.35)

score_positions <- function(sp, g, cex, pad, taken) {
  w <- strwidth(species_short[sp], units = "inches", cex = cex) + pad
  h <- strheight(species_short[sp], units = "inches", cex = cex) + pad
  d <- g$pts[[sp]]
  out <- list()
  for (i in seq_len(nrow(d))) {
    for (side in c(1, -1)) {
      for (k in seq_along(label_offsets)) {
        bx <- c(d$x[i] - w / 2, d$x[i] + w / 2)
        cy <- d$y[i] + side * h * label_offsets[k]
        by <- c(cy - h / 2, cy + h / 2)
        if (bx[1] < g$x0 + pad || bx[2] > g$x1 - pad) next
        if (by[1] < g$y0 + pad || by[2] > g$y1 - pad) next
        hits <- 0
        own <- 0
        clear <- Inf
        for (sq in names(g$pts)) {
          e <- g$pts[[sq]]
          e <- e[e$x >= bx[1] & e$x <= bx[2], ]
          if (nrow(e) == 0) next
          inside <- sum(e$y > by[1] & e$y < by[2]) / nrow(e)
          if (sq == sp) {
            own <- inside
          } else {
            hits <- hits + inside
            clear <- min(clear, min(abs(e$y - by[1]), abs(e$y - by[2])))
          }
        }
        overlap_taken <- sum(vapply(taken, \(b)
          max(0, min(bx[2], b[2]) - max(bx[1], b[1])) *
          max(0, min(by[2], b[4]) - max(by[1], b[3])), numeric(1))) / (w * h)
        # Capped clearance: past half an inch a gap is simply roomy, and extra
        # space should not outweigh the preference for recent years.
        out[[length(out) + 1]] <- list(
          i = i, bx = bx, by = by, cy = cy,
          # Staying next to the line dominates everything else. Clearance is
          # capped low deliberately: a label wants a gap big enough to be
          # legible, not the emptiest corner of the chart. Without that cap
          # every label migrates to the blank quadrant on a long leader, which
          # is a legend again, only worse.
          score = min(clear, 0.22) +
                  0.10 * (d$x[i] - g$x0) / (g$x1 - g$x0) -
                  4.0 * hits - 1.5 * own - 6.0 * overlap_taken -
                  0.45 * (k - 1)
        )
      }
    }
  }
  out
}

# Series with the fewest clean openings pick first, otherwise a well-separated
# species takes the one gap a crowded one needed.
draw_inline_labels <- function(series, cex = 0.82, pad = 0.06) {
  g <- label_geometry(series, cex, pad)
  room <- vapply(names(series), \(sp) {
    sum(vapply(score_positions(sp, g, cex, pad, list()), \(q) q$score > 0, logical(1)))
  }, integer(1))
  taken <- list()
  for (sp in names(series)[order(room)]) {
    cand <- score_positions(sp, g, cex, pad, taken)
    best <- cand[[which.max(vapply(cand, \(q) q$score, numeric(1)))]]
    taken[[length(taken) + 1]] <- c(best$bx, best$by)
    # Opaque backing so the label stays readable over gridlines.
    rect(un_x(best$bx[1]), un_y(best$by[1]), un_x(best$bx[2]), un_y(best$by[2]),
         col = "white", border = NA)
    text(un_x(mean(best$bx)), un_y(best$cy), species_short[sp],
         col = species_col[sp], cex = cex, font = 2)
  }
}

# One tidy data frame per species, in the order they are drawn.
series_list <- function(d) {
  sp <- intersect(species_order, unique(d$SPECIES))
  setNames(lapply(sp, \(s) d |> filter(SPECIES == s, !is.na(value)) |>
                    arrange(year) |> transmute(x = year, y = value) |>
                    as.data.frame()), sp)
}

draw_all <- function() {

# ---------------------------------------------------------------------------
# 1. Depletion: how much of each stock is left, relative to no fishing.
#
# OCS is drawn dashed because its baseline differs: it is measured against the
# static unfished equilibrium, the others against a dynamic unfished trajectory.
# Showing that difference is more honest than hiding it, and it is exactly the
# kind of thing the dataflow's metadata now records.
# ---------------------------------------------------------------------------
dep <- stockwide |> filter(INDICATOR %in% c("dep", "dep_sb0"))

open_dev("depletion-by-species", right = 1.6)
plot(NA, xlim = c(1950, 2025), ylim = c(0, 1.05),
     xlab = "", ylab = "", main = "", axes = FALSE)
y_label("Spawning biomass relative to an unfished stock", line = 3.4)
abline(h = seq(0, 1, 0.2), col = "#EEEEEE", lwd = 1)
abline(h = 0.2, col = "#BBBBBB", lwd = 1.4, lty = 3)
text(1952, 0.225, "20% limit reference point (tunas)", cex = 0.72, col = "#888888", adj = 0)
axis(1, at = seq(1950, 2025, 10), col = "#CCCCCC")
axis(2, at = seq(0, 1, 0.2), labels = paste0(seq(0, 100, 20), "%"), col = "#CCCCCC")

for (sp in species_order) {
  d <- dep |> filter(SPECIES == sp) |> arrange(year)
  if (nrow(d) == 0) next
  lines(d$year, d$value, col = species_col[sp], lwd = 2.4,
        lty = if (sp == "OCS") 2 else 1)
}
title(main = "How much of each stock remains, compared with no fishing",
      adj = 0, cex.main = 1.15, font.main = 1, col.main = "#111111", line = 1.2)
draw_inline_labels(series_list(dep))
dev.off()

# ---------------------------------------------------------------------------
# 2. Catch, log scale. The species span three orders of magnitude, which is
#    itself the story: skipjack dwarfs everything, the shark is a rounding
#    error by weight and still needs assessing.
# ---------------------------------------------------------------------------
catch <- stockwide |> filter(INDICATOR == "catch", value > 0)

open_dev("catch-by-species", left = 6.2, right = 1.6)
plot(NA, xlim = c(1950, 2025), ylim = c(1e1, 3e6), log = "y",
     xlab = "", ylab = "", axes = FALSE)
y_label("Catch (tonnes per year, log scale)", line = 4.4)
abline(h = 10^(1:6), col = "#EEEEEE", lwd = 1)
axis(1, at = seq(1950, 2025, 10), col = "#CCCCCC")
# Swordfish catch starts at 20 t in 1952, so the axis runs a decade lower than
# the tunas need; without it the line drops off the panel edge.
axis(2, at = 10^(1:6),
     labels = c("10", "100", "1,000", "10,000", "100,000", "1 million"),
     col = "#CCCCCC")

for (sp in species_order) {
  d <- catch |> filter(SPECIES == sp) |> arrange(year)
  if (nrow(d) == 0) next
  lines(d$year, d$value, col = species_col[sp], lwd = 2.4)
}
title(main = "Model-estimated catch, from a million tonnes down to a few hundred",
      adj = 0, cex.main = 1.15, font.main = 1, col.main = "#111111", line = 1.2)
draw_inline_labels(series_list(catch))
dev.off()

# ---------------------------------------------------------------------------
# 3. What the dataflow covers: period and observation count per assessment.
# ---------------------------------------------------------------------------
cov <- all_data |>
  summarise(from = min(year), to = max(year), n = n(), .by = SPECIES) |>
  mutate(SPECIES = factor(SPECIES, levels = rev(species_order))) |>
  arrange(SPECIES)

open_dev("coverage", height = 4.4)
par(mar = c(4.2, 11, 3.4, 5.5))
plot(NA, xlim = c(1950, 2026.5), ylim = c(0.5, nrow(cov) + 0.5),
     xlab = "", ylab = "", axes = FALSE)
# Drawn in three calls: one for an unbroken axis line across the full range,
# then the decade ticks, then 2026 on its own so R does not drop the label for
# crowding against 2020.
axis(1, at = c(1950, 2026), labels = FALSE, lwd.ticks = 0, col = "#CCCCCC")
axis(1, at = seq(1950, 2020, 10), lwd = 0, lwd.ticks = 1, col = "#CCCCCC")
axis(1, at = 2026, lwd = 0, lwd.ticks = 1, col = "#CCCCCC")
for (i in seq_len(nrow(cov))) {
  sp <- as.character(cov$SPECIES[i])
  segments(cov$from[i], i, cov$to[i], i, col = species_col[sp], lwd = 11, lend = 1)
  mtext(species_label[sp], side = 2, at = i, las = 1, adj = 1,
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

for (fmt in c("svg", "png")) draw_all()

message("wrote:")
for (f in list.files(out_dir, full.names = TRUE)) {
  message("  ", f, " (", round(file.size(f) / 1024), " KB)")
}
