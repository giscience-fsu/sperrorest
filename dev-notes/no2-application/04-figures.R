# The reference compendium tracks a PNG rather than a numeric result table.
# Read marker centres at the displayed resolution, using the axis ticks 0 and 9.
source("dev-notes/no2-application/common.R")
image_file <- file.path(twcv, "no2_figures", "aqfig3.png")
p <- png::readPNG(image_file)
stopifnot(identical(dim(p)[1:2], c(750L, 1500L)))
published_rows <- data.frame(design = c("spatial", rep("random", 3)),
  solution = c("unweighted", "twcv", "iwcv", "unweighted"), y = c(322, 375, 429, 482))
markers <- do.call(rbind, lapply(seq_len(nrow(published_rows)), function(i) {
  row <- published_rows[i, ]
  x <- 333:984
  y <- row$y + (-16):16
  r <- p[y, x, 1]
  g <- p[y, x, 2]
  b <- p[y, x, 3]
  center <- function(mask) stats::median(x[col(mask)[mask]])
  pixels <- c(rf = center(g > r + .2 & g > b + .12),
    ked = center(r > g + .2 & b > g + .2))
  stopifnot(all(is.finite(pixels)))
  data.frame(design = row$design, solution = row$solution, model = names(pixels),
    figure_rmse = round((pixels - 332) * 9 / (839 - 332), 2L), figure_sha256 = sha(image_file))
}))
comparison <- do.call(rbind, lapply(c("random", "spatial"), function(design) {
  file <- file.path(out, paste0("comparison-", design, ".csv"))
  if (file.exists(file)) {
    x <- subset(read.csv(file), metric == "rmse")
    data.frame(design = design, x)
  }
}))
tab <- merge(markers, comparison[c("model", "solution", "design", "estimate", "kish_ess")],
  by = c("model", "solution", "design"), all.x = TRUE, sort = FALSE)
utils::write.csv(tab, file.path(out, "published-figure-comparison.csv"), row.names = FALSE)
print(tab[setdiff(names(tab), "figure_sha256")])

draw_comparison <- function(tab) {
  methods <- data.frame(design = published_rows$design, solution = published_rows$solution)
  methods$label <- c("Spatial CV", "Random CV, TWCV", "Random CV, IWCV", "Random CV")
  y <- 4:1
  plot(NA, xlim = c(5.5, 12.5), ylim = c(.6, 4.9), yaxt = "n", xlab = expression("Pooled RMSE (" * mu * "g/" * m^3 * ")"),
    ylab = "", bty = "n")
  abline(h = y, col = "grey90")
  axis(2, at = y, labels = methods$label, las = 1, tick = FALSE)
  for (model in c("rf", "ked")) {
    m <- merge(methods, tab[tab$model == model, ], by = c("design", "solution"))
    pos <- y[match(m$label, methods$label)] + if (model == "rf") .11 else -.11
    color <- if (model == "rf") "#13735F" else "#7345A4"
    segments(m$figure_rmse, pos, m$estimate, pos, col = color)
    points(m$figure_rmse, pos, col = color, pch = 1, lwd = 2)
    points(m$estimate, pos, col = color, pch = 19)
  }
  legend("topright", c("Published figure", "Matched-fold replay", "Random forest", "Regression kriging"),
    pch = c(1, 19, 19, 19), col = c("grey30", "grey30", "#13735F", "#7345A4"),
    bty = "n", ncol = 2, cex = .9)
}
grDevices::png(file.path(out, "rmse-reference-comparison.png"), width = 1100, height = 560, res = 125)
par(mar = c(5, 9.5, 1, 1))
draw_comparison(tab)
invisible(grDevices::dev.off())


# Compare distances in a shared unit across design and weight alternatives.
shift <- readRDS(file.path(out, "random-shift.rds"))
nn <- subset(shift, column == "nn_1_m")
buffer <- read.csv(file.path(out, "target-buffer.csv"))
grDevices::png(file.path(out, "geographic-shift.png"), width = 1260, height = 560, res = 125)
par(mfrow = c(1, 2), mar = c(5, 9.0, 3, 1))
labels <- c(base = "Equal mass", calibration = "Calibration", density = "Density ratio")
limits <- c(0, 1.05 * max(nn$wasserstein, buffer$wasserstein_m) / 1000)
barplot(rev(nn$wasserstein) / 1000, names.arg = rev(unname(labels[nn$solution])), horiz = TRUE,
  las = 1, xlim = limits, col = "#13735F", border = NA, main = "Random CV weights",
  xlab = "Wasserstein distance (km)", cex.names = .85)
barplot(rev(buffer$wasserstein_m) / 1000, names.arg =
  rev(c("Ordinary LOO", "Target-informed LOO", "Fixed 10 km buffer")), horiz = TRUE,
  las = 1, xlim = limits, col = "#7345A4", border = NA, main = "LOO designs",
  xlab = "Wasserstein distance (km)", cex.names = .85)
invisible(grDevices::dev.off())
