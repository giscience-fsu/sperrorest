# Run from the package root to regenerate the three tutorial illustrations.
folder <- "vignettes/images"
ink <- "#233D56"
train <- "#3979B5"
test <- "#D97756"
excluded <- "#9B9B9B"
deployment <- "#1655C4"
validation <- "#CF4141"
weighted <- "#26947E"

png(file.path(folder, "concept-buffered-designs.png"), 1200, 570, res = 135)
par(mar = c(2.4, .3, 2, .3), mfrow = c(1, 2), oma = c(2.7, 0, 0, 0),
    xaxs = "i", yaxs = "i", family = "sans")
schematic_split <- function(heading, held_out) {
  sites <- rbind(c(.8, 1.1), c(1.0, 3.2), c(1.3, 5), c(2.0, 3.6), c(2.3, 2.4),
    c(2.65, 3.95), c(3.2, 1.7), c(3.45, 3.1), c(3.7, 5.1), c(4, 2.05),
    c(4.6, 4.65), c(5.5, 1.0), c(5.95, 4.95), c(6.7, 1.3), c(7.7, 4.9),
    c(2.55, 3.2), c(3.3, 2.2), c(6.6, 3.65))
  radius <- 1.04
  inside <- rep(FALSE, nrow(sites))
  plot.new()
  plot.window(c(0, 8.3), c(0, 5.65), asp = 1)
  title(heading, col.main = ink, cex.main = 1.48)
  rect(.25, .48, 8.08, 5.38, col = "#FAFCFE", border = "#DDE6EE")
  theta <- seq(0, 2 * pi, length.out = 181)
  for (i in held_out) {
    inside <- inside | rowSums(sweep(sites, 2, sites[i, ], "-")^2) <= radius^2
    polygon(sites[i, 1] + radius * cos(theta), sites[i, 2] + radius * sin(theta),
      border = "#A14F34", lty = 2, lwd = 1.5)
  }
  points(sites[!inside, ], col = train, pch = 19, cex = 1.35)
  points(sites[inside & !seq_len(nrow(sites)) %in% held_out, ], col = excluded,
    pch = 19, cex = 1.35)
  points(sites[held_out, , drop = FALSE], col = test, pch = 17, cex = 1.6)
  if (length(held_out) > 1) {
    text(6.6, 2.25, "Empty guard", cex = 1.12, col = ink)
  }
}
schematic_split("Buffered leave-one-out", 16)
schematic_split("Buffered leave-many-out", 16:18)
par(fig = c(0, 1, 0, .14), oma = rep(0, 4), mar = rep(0, 4), new = TRUE)
plot.new()
legend("center", c("Training", "Held out", "Excluded", "Guard zone"),
  col = c(train, test, excluded, "#A14F34"), pch = c(19, 17, 19, NA),
  lty = c(NA, NA, NA, 2), horiz = TRUE, bty = "n", x.intersp = .55, cex = 1.18)
dev.off()

png(file.path(folder, "concept-target-weighting.png"), 1150, 660, res = 135)
par(mar = rep(.2, 4), family = "sans", xaxs = "i", yaxs = "i")
plot.new()
plot.window(c(0, 10), c(0, 6.4))
classes <- c("Cropland", "Forest", "Grassland")
class_colour <- c("#A46828", "#287057", "#ACD083")
label_colour <- c("white", "white", "#1C372D")
validation_mass <- c(.60, .30, .10)
deployment_mass <- c(.20, .40, .40)
multiplier <- deployment_mass / validation_mass
weighted_mass <- validation_mass * multiplier
stopifnot(isTRUE(all.equal(weighted_mass, deployment_mass)), sum(weighted_mass) == 1)

draw_mass <- function(mass, y, title, accent) {
  edges <- .5 + 9 * c(0, cumsum(mass))
  text(.5, y + .69, title, adj = 0, cex = 1.55, col = accent, font = 2)
  rect(head(edges, -1), y - .38, tail(edges, -1), y + .38,
       col = class_colour, border = "white")
  text(head(edges, -1) + 4.5 * mass, y, sprintf("%d%%", round(100 * mass)),
       cex = 1.53, col = label_colour, font = 2)
}

legend("top", classes, fill = class_colour, border = NA, horiz = TRUE,
       bty = "n", text.col = ink, cex = 1.4, inset = c(0, .012))
draw_mass(deployment_mass, 4.8, "Deployment population", deployment)
draw_mass(validation_mass, 3.42, "Unweighted validation", validation)
text(.88, 2.64, "Multiply each task's mass by its class factor", adj = 0,
     cex = 1.32, col = ink)
arrows(.58, 2.94, .58, 1.58, length = .09, col = ink, lwd = 1.5)
centres <- c(2.42, 5.3, 8.29)
text(centres, 2.0,
     expression("Cropland" %*% frac(1,3), "Forest" %*% frac(4,3),
                "Grassland" %*% 4), col = c(class_colour[1:2], "#406526"),
     cex = 1.35)
draw_mass(weighted_mass, .62, "Weighted validation", weighted)
dev.off()

png(file.path(folder, "concept-support-adjustment.png"), 1120, 900, res = 135)
par(mar = rep(.25, 4), family = "sans", xaxs = "i", yaxs = "i")
plot.new()
plot.window(c(0, 10), c(0, 8))
rect(.55, 5.35, 2.95, 7.72, border = train, col = "#E8F1FA", lwd = 2)
rect(1.34, 6.03, 1.95, 6.64, border = test, col = "#FEE8DC", lwd = 2)
text(.9, 7.33, expression(italic(B)), col = train, cex = 1.6)
text(1.65, 6.32, expression(italic(A)), col = "#92452C", cex = 1.6)
text(3.35, 7.42, expression(X == Y[B](B) ~ "  Prediction"), adj = 0, col = ink, cex = 1.48)
text(3.35, 6.76, expression(U == Z[B](B) ~ "  Latent block-support value"), adj = 0,
  col = train, cex = 1.48)
text(3.35, 6.10, expression(W == Z[A](A) ~ "  Latent reference-support value"), adj = 0,
  col = ink, cex = 1.48)
text(3.35, 5.44, expression(D == W - U ~ "  Reference-to-block discrepancy"), adj = 0,
  col = ink, cex = 1.48)

text(3.35, 4.88, expression(W + E ~ "  Observed reference value"), adj = 0,
  col = ink, cex = 1.48)
text(.55, 4.53, "Reassess the same predictions", adj = 0, col = ink, font = 2, cex = 1.55)
assessment_box <- function(y, heading, comparison, accent, fill) {
  rect(.55, y - .35, 9.40, y + .35, col = fill, border = NA)
  rect(.55, y - .35, .62, y + .35, col = accent, border = NA)
  text(.81, y, heading, adj = 0, col = accent, font = 2, cex = 1.4)
  text(6.6, y, comparison, adj = 0, col = ink, cex = 1.55)
}
assessment_box(3.96, "Conventional", expression(X ~ "vs" ~ (W + E)),
  validation, "#FDF1F1")
assessment_box(2.40, "Tier 1", expression(X ~ "vs" ~ W), "#92452C", "#FEF4ED")
assessment_box(.64, "Tier 2", expression(X ~ "vs" ~ U), train, "#E8F1FA")

arrows(1, 3.57, 1, 2.81, length = .085, lwd = 1.6, col = "#92452C")
text(1.28, 3.33, expression("Measurement-error variance" ~ Var(E)), adj = 0,
  col = ink, cex = 1.36)
arrows(1, 1.97, 1, 1.06, length = .085, lwd = 1.6, col = train)
text(1.28, 1.63, expression("Support variances" ~ Var(W) ~ "and" ~ Var(U)), adj = 0,
  col = ink, cex = 1.36)
text(1.28, 3.00, "Observed reference variance for correlation and predictive skill",
  adj = 0, col = ink, cex = 1.27)
text(1.28, 1.28, "Additional block-targeted assumptions", adj = 0, col = ink, cex = 1.27)
dev.off()
