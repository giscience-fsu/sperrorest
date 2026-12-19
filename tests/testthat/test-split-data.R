test_that("split data attaches source values to ordered occurrences", {
  d <- data.frame(id = letters[1:5], x = 1:5, y = 0, value = 10:14)
  folds <- list(first = list(west = list(train = c(3, 3, 1), test = c(2, 4))),
                second = list(east = list(train = c(2, 2, 4), test = c(1, 3))))
  design <- validation_design(d, c("x", "y"), id = "id",
    assessment = "bootstrap", partitions = folds)
  roles <- c("test", "train", "excluded")
  rows <- split_data(design, splits = 2:1, roles = roles,
                     data = d[5:1, ], id = "id")
  expected <- c(1, 3, 2, 2, 4, 5, 2, 4, 3, 3, 1, 5)
  expect_identical(rows$obs_id, d$id[expected])
  expect_identical(rows$value, d$value[expected])
  expect_identical(rows$role, rep(rep(roles, c(2, 3, 1)), 2))
  expect_identical(rows$occurrence, rep(c(1:2, 1:3, 1L), 2))
  expect_identical(rows$split_label, rep(c("east", "west"), each = 6L))
  expect_identical(rows$repetition_label, rep(c("second", "first"), each = 6L))
  test <- split_membership(design, 2:1, "test")
  expect_identical(rows$task_id[rows$role == "test"], test$task_id)
  expect_true(all(is.na(rows$task_id[rows$role != "test"])))
  expect_identical(split_data(design, splits = test$split_id[1])$obs_id, c("a", "c"))
  expect_error(split_data(design, data = d[-2, ], id = "id"), "missing selected")
  expect_error(split_data(design, data = d[c(1, 1, 3:5), ], id = "id"), "unique")
  expect_error(split_data(design, data = transform(d, role = "label"), id = "id"), "reserved")
  local <- validation_design(d, c("x", "y"), partitions = folds, assessment = "bootstrap")
  expect_error(split_data(local, data = d, id = "id"), "explicit observation IDs")
})

test_that("split data preserves sf geometry and a matching observation-ID column", {
  skip_if_not_installed("sf")
  d <- sf::st_as_sf(data.frame(obs_id = letters[1:4], x = 1:4, y = c(0, 1, 0, 2)),
    coords = c("x", "y"), crs = 28992)
  design <- validation_design(d, id = "obs_id",
    partitions = list(list(train = c(1, 4), test = c(3, 2))))
  points <- split_data(design, data = d[c(4, 1, 3, 2), ], id = "obs_id")
  expect_s3_class(points, "sf")
  expect_equal(sf::st_geometry(points), sf::st_geometry(d[c(3, 2), ]))
  expect_identical(points$obs_id, c("c", "b"))
  expect_equal(nrow(split_data(design, roles = "excluded")), 0L)
})

test_that("all four buffered designs expose and draw the selected radii", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  skip_if_not_installed("ggplot2")
  d <- data.frame(site = letters[1:6], x = c(0, 3, 10, 20, 30, 40), y = 0)
  target <- data.frame(distance_m = 15, mass = 1)
  groups <- list(west = c(1, 2), middle = c(3, 4), east = c(5, 6))
  designs <- list(
    fixed_loo = buffered_loo_design(d, c("x", "y"), id = "site", crs = 3857, buffer_m = 2),
    target_loo = target_buffered_loo_design(d, transform(target, distance_m = 9),
      c("x", "y"), id = "site", crs = 3857, target_provenance = "Fixture",
      min_train = 1L),
    fixed_lmo = buffered_lmo_design(d, c("x", "y"), id = "site", crs = 3857,
      groups = groups, buffer_m = c(9, 2, 4)),
    target_lmo = target_buffered_lmo_design(d, target, c("x", "y"),
      id = "site", crs = 3857, groups = groups, target_provenance = "Fixture", min_train = 1L))
  expect_equal(lapply(designs, function(x) split_data(x, 1)$buffer_m),
    list(fixed_loo = 2, target_loo = 3, fixed_lmo = c(9, 9), target_lmo = c(7, 7)))
  expect_equal(nrow(split_data(designs$fixed_loo, 1, "excluded")), 0L)
  expect_identical(split_data(designs$fixed_lmo, 1, "excluded")$obs_id, "c")

  p <- plot_validation_split(designs, guard_zones = TRUE)
  guard <- p$layers[[1]]$data
  expect_equal(guard$buffer_m, c(2, 3, 9, 9, 7, 7))
  centres <- c(0, 0, 0, 3, 0, 3)
  for (i in seq_along(centres)) {
    xy <- sf::st_coordinates(sf::st_geometry(guard)[[i]])
    expect_equal(sqrt((xy[, 1] - centres[i])^2 + xy[, 2]^2),
                 rep(guard$buffer_m[i], nrow(xy)))
  }
  expect_length(ggplot2::ggplot_build(p)$data, 2L)
  expect_length(plot_validation_split(designs)$layers, 1L)
  plain <- validation_design(d, c("x", "y"), partitions = list(list(train = 2:6, test = 1)))
  expect_length(ggplot2::ggplot_build(plot_validation_split(plain, guard_zones = TRUE))$data, 1L)
  expect_true(is.na(split_data(plain)$buffer_m))
})

test_that("guard coordinates follow projected and spherical distance conventions", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  skip_if_not_installed("s2")
  skip_if_not_installed("ggplot2")
  feet <- data.frame(x = c(1000000, 1000100, 1001000), y = 200000)
  design <- buffered_loo_design(feet, c("x", "y"), crs = 2263, buffer_m = 10)
  rings <- plot_validation_split(design, guard_zones = TRUE)$layers[[1]]$data
  xy <- sf::st_coordinates(rings)
  expect_equal(sqrt((xy[, 1] - feet$x[1])^2 + (xy[, 2] - feet$y[1])^2),
    rep(10 / (1200 / 3937), nrow(xy)), tolerance = 1e-6)

  ll <- data.frame(x = c(179.9, 179, 178), y = 40)
  design <- buffered_loo_design(ll, c("x", "y"), crs = "OGC:CRS84", buffer_m = 40000)
  rings <- plot_validation_split(design, guard_zones = TRUE)$layers[[1]]$data
  xy <- sf::st_coordinates(rings)
  expect_true(any(xy[, 1] < -179) && any(xy[, 1] > 179))
  keep <- abs(xy[, 1]) < 179.99999
  distance <- s2::s2_distance(s2::s2_lnglat(179.9, 40),
    s2::s2_lnglat(xy[keep, 1], xy[keep, 2]), radius = 6371010)
  expect_equal(distance, rep(40000, sum(keep)), tolerance = 1e-7)
})
