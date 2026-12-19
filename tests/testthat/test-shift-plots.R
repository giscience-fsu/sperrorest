plot_input <- function(values, prefix, mass = rep(1, length(values[[1L]]))) {
  ids <- paste0(prefix, seq_along(mass))
  list(values = data.frame(task_id = ids, values),
       columns = data.frame(column = names(values), definition = names(values),
                            unit = "test units", missing = "NA"),
       mass = stats::setNames(mass, ids), definition = "Plot fixture")
}

plot_fixture <- function(scales = NULL) {
  diagnose_shift(plot_input(list(x = c(0, 2), y = c(0, 2)), "v", c(3, 1)),
    plot_input(list(x = c(0, 2), y = c(2, 0)), "d"),
    weights = list(aligned = c(v1 = 1, v2 = 3), zero = c(v1 = 0, v2 = 1)),
    scales = scales)
}

test_that("marginal plots use stored masses and common Gaussian grids", {
  skip_if_not_installed("ggplot2")
  r <- plot_fixture()
  original <- serialize(r, NULL)
  p <- plot_shift(r, "x", solutions = c("base", "aligned"))
  expect_s3_class(p, "ggplot")
  expect_equal(subset(p$data, solution == "base")$value, c(0, .75, 1))
  expect_equal(subset(p$data, solution == "aligned")$value, c(0, .5, 1))
  p <- plot_shift(r, "x", "density", bandwidth = .5, grid_size = 251)
  base <- subset(p$data, solution == "base")
  aligned <- subset(p$data, solution == "aligned")
  expect_identical(base$x, aligned$x)
  expect_equal(base$value, .75 * dnorm(base$x, 0, .5) + .25 * dnorm(base$x, 2, .5))
  expect_equal(sum(diff(base$x) * (base$value[-1] + head(base$value, -1)) / 2),
               1, tolerance = .001)
  expect_equal(attr(p, "shift_plot")$settings$grids$x$bandwidth, .5)
  expect_true(length(ggplot2::ggplot_build(p)$data) > 0)
  expect_identical(unserialize(serialize(p, NULL))$data, p$data)
  expect_identical(serialize(r, NULL), original)
})

test_that("multiple designs share the target and standardized balance requires common scales", {
  skip_if_not_installed("ggplot2")
  a <- plot_fixture(c(x = 2))
  b <- plot_fixture(c(x = 3))
  p <- plot_shift(list(first = a, second = b), "x")
  expect_equal(sum(p$data$domain == "deployment"), 3)
  expect_setequal(stats::na.omit(unique(p$data$design)), c("first", "second"))
  expect_error(plot_balance(list(first = a, second = b), "x"), "identical reference scales")
  p <- plot_balance(list(first = a, second = a), "x", reference = .2)
  expect_equal(p$data$value, rep(subset(a$marginal, column == "x")$abs_smd, 2))
  expect_equal(attr(p, "shift_plot")$settings$reference, .2)
  expect_s3_class(plot_balance(list(first = a, second = b), "x", "ks"), "ggplot")
  b$masses$deployment$eligible[1] <- FALSE
  expect_error(plot_shift(list(first = a, second = b), "x"), "same deployment")
  b <- plot_fixture()
  b$provenance$missing <- "complete"
  expect_error(plot_shift(list(first = a, second = b), "x"), "missingness")
})

test_that("the faceted grid repeats the reference without changing common scales", {
  skip_if_not_installed("ggplot2")
  r <- diagnose_shift(plot_input(list(x = -3:5, y = 1:9), "v"),
    plot_input(list(x = -5:14, y = 1:20), "d"),
    weights = list(aligned = setNames(1:9, paste0("v", 1:9))))
  p <- plot_shift(list(A = r, B = r), c("x", "y"), type = "density",
    by_design = TRUE, labels = c(x = "Horizontal", y = "Vertical"))
  target <- subset(p$data, domain == "deployment")
  expect_identical(levels(p$data$panel),
    c("A\nHorizontal", "A\nVertical", "B\nHorizontal", "B\nVertical"))
  expect_equal(target[target$design == "A", ]$value,
               target[target$design == "B", ]$value)
  built <- ggplot2::ggplot_build(p)
  params <- built$layout$panel_params
  expect_equal(params[[1]]$x.range, params[[3]]$x.range)
  expect_equal(params[[2]]$y.range, params[[4]]$y.range)
  expect_identical(unique(built$data[[2]]$colour), "#1655C4")
  q <- plot_shift(r, "x", "density", solutions = "aligned")
  expected <- .9 * min(sqrt(mean(((-5:14) - 4.5)^2)), 10 / 1.349) * 9^(-1/5)
  expect_equal(attr(q, "shift_plot")$settings$grids$x$bandwidth, expected)
  expect_equal(attr(p, "shift_plot")$settings$grids$x$bandwidth, expected)
})

test_that("constant and near-constant reference densities retain finite common grids", {
  skip_if_not_installed("ggplot2")
  r <- diagnose_shift(plot_input(list(x = c(-8, 0, 1)), "v"),
    plot_input(list(x = rep(0, 3)), "d"),
    weights = list(point = c(v1 = 0, v2 = 1, v3 = 0)))
  bandwidth <- function(p) attr(p, "shift_plot")$settings$grids$x$bandwidth
  expect_equal(bandwidth(plot_shift(r, "x", "density")), .3)
  expect_equal(bandwidth(plot_shift(r, "x", "density", solutions = "point")), .3)
  x <- 1e8 + (0:4) * 1e-6
  p <- plot_shift(diagnose_shift(plot_input(list(x = x), "v"),
    plot_input(list(x = rev(x)), "d")), "x", "density")
  expect_true(all(is.finite(p$data$value)))
  expect_false(anyDuplicated(attr(p, "shift_plot")$settings$grids$x$grid) > 0L)
})

test_that("category plots preserve ordering and stored proportions", {
  skip_if_not_installed("ggplot2")
  order <- c("low", "medium", "high")
  a <- plot_input(list(n = factor(c("wet", "dry")), o = ordered(order[1:2], order)), "v", c(3, 1))
  b <- plot_input(list(n = factor(c("wet", "mixed")), o = ordered(order[2:3], order)), "d")
  r <- diagnose_shift(a, b)
  p <- plot_shift(r, c("o", "n"), "proportion")
  expect_identical(subset(p$data, domain == "validation" & column == "o")$category, order)
  expect_equal(subset(p$data, domain == "validation" & column == "o")$value, c(.75, .25, 0))
  expect_identical(subset(p$data, domain == "deployment" & column == "n")$category,
                   c("dry", "mixed", "wet"))
  expect_equal(plot_balance(r, "n", "total_variation")$data$value, .5)
  expect_true(length(ggplot2::ggplot_build(p)$data) > 0)
})

test_that("paired density is a weighted product kernel on the common grid", {
  skip_if_not_installed("ggplot2")
  r <- plot_fixture()
  p <- plot_shift_bivariate(r, c("x", "y"), bandwidth = c(.5, 1), grid_size = 21)
  a <- subset(p$data, solution == "base")
  expected <- .75 * dnorm(a$x, 0, .5) * dnorm(a$y, 0, 1) +
                     .25 * dnorm(a$x, 2, .5) * dnorm(a$y, 2, 1)
  expect_equal(a$density, expected)
  b <- subset(p$data, solution == "aligned")
  expect_equal(unname(as.matrix(a[c("x", "y")])), unname(as.matrix(b[c("x", "y")])))
  expect_true(length(ggplot2::ggplot_build(p)$data) > 0)
  only <- plot_input(list(x = 1, y = 2), "v")
  constant <- diagnose_shift(only, only)
  expect_error(plot_shift_bivariate(constant, c("x", "y")), "explicit bandwidth")
  expect_error(plot_shift(constant, "x", "density"), "explicit bandwidth")
  expect_match(plot_shift_bivariate(constant, c("x", "y"), bandwidth = 1)$labels$caption, "single")
})

test_that("weights show zeros explicitly and retain mass and ESS metadata", {
  skip_if_not_installed("ggplot2")
  r <- plot_fixture()
  p <- plot_weights(r, "multiplier", solutions = "zero", log_scale = TRUE)
  expect_equal(p$data$x, c(1, 1))
  expect_equal(p$data$probability, c(.5, 1))
  meta <- attr(p, "shift_plot")
  expect_equal(meta$settings$zero_counts$zero, 1)
  expect_identical(meta$mass_summary$Validation, r$mass_summary)
  expect_identical(meta$weight_summary$Validation, r$weight_summary)
  expect_equal(plot_weights(r, "final_mass", "zero")$data$x, c(0, 0, 1))
  a <- plot_input(list(x = c(NA_real_, 1)), "v", c(4, 1))
  b <- plot_input(list(x = c(0, 1)), "d")
  missing <- diagnose_shift(a, b, missing = "complete", weights = list(empty = c(v1 = 1, v2 = 0)))
  p <- plot_shift(missing, "x")
  expect_match(p$labels$caption, "Undefined.*empty")
  expect_equal(attr(p, "shift_plot")$mass_summary$Validation$excluded_mass, c(4, 4, 0))
  expect_error(plot_weights(missing, solutions = "empty", log_scale = TRUE), "No eligible weight")
})

test_that("weight densities show constant and all-zero log-scale solutions", {
  skip_if_not_installed("ggplot2")
  r <- plot_fixture()
  p <- plot_weights(r, solutions = "zero", log_scale = TRUE, distribution = "density")
  expect_equal(attr(p, "shift_plot")$settings$zero_counts$zero, 1)
  expect_equal(nrow(p$data), 0)
  expect_equal(ggplot2::ggplot_build(p)$data[[2]]$xintercept, 0)
  a <- plot_input(list(x = c(NA_real_, 1)), "v")
  b <- plot_input(list(x = c(0, 1)), "d")
  empty <- diagnose_shift(a, b, missing = "complete",
    weights = list(empty = c(v1 = 1, v2 = 0)))
  q <- plot_weights(empty, solutions = "empty", log_scale = TRUE, distribution = "density")
  expect_match(q$labels$caption, "No eligible weights")
  expect_equal(attr(q, "shift_plot")$settings$zero_counts$fraction_zero, 1)
})
