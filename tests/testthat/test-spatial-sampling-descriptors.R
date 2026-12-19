geometry_target <- function(x, y, training, crs = 3857) {
  d <- data.frame(x = x, y = y, site = letters[seq_along(x)], stringsAsFactors = FALSE)
  deployment_task(d, d[1, ], coords = c("x", "y"), id = "site",
                  newid = "site", crs = crs, training = training)
}

test_that("local density counts inclusive radii, duplicates and coincident points", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  target <- geometry_target(c(0, 0, 3, 6), c(0, 0, 4, 8), c(1, 3, 2, 1, 3, 4))
  result <- characterize_tasks(target, descriptor_local_density,
                               list(radii = c(5, 1, 10), exclude_self = TRUE))
  expect_identical(names(result$values),
                   c("task_id", paste0("count_r", 1:3), paste0("density_r", 1:3, "_m2")))
  expect_equal(as.numeric(result$values[1, 2:4]), c(3, 1, 4))
  expect_equal(as.numeric(result$values[1, 5:7]), c(3, 1, 4) / (pi * c(25, 1, 100)))
  expect_identical(result$columns$unit, rep(c("count", "count/m^2"), each = 3))
  included <- characterize_tasks(target, descriptor_local_density, list(radii = 1))
  expect_identical(included$values$count_r1, 3L)
  empty <- geometry_target(c(0, 3), c(0, 4), 2)
  none <- characterize_tasks(empty, descriptor_local_density, list(radii = 1))
  expect_identical(none$values$count_r1, 0L)
  expect_equal(none$values$density_r1_m2, 0)
  for (r in list(0, c(1, 1), Inf, 1e-300, -1)) {
    expect_error(characterize_tasks(empty, descriptor_local_density, list(radii = r)), "radii|Radii")
  }
})

test_that("angular statistics handle balance, circular wraparound and opposite bearings", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  compass <- geometry_target(c(0, 1, -1, 0, 0), c(0, 0, 0, 1, -1), 2:5)
  a <- characterize_tasks(compass, descriptor_angular_coverage, list(k = c(4, 1, 2)))
  expect_equal(as.numeric(a$values[1, 2:4]), c(90, 360, 180))
  expect_equal(as.numeric(a$values[1, 5:7]), c(0, 1, 0), tolerance = 1e-14)
  expect_identical(a$columns$unit, rep(c("degree", "1"), each = 3))
  wrap <- geometry_target(c(0, -1, 1), c(0, 1, 1), 2:3)
  b <- characterize_tasks(wrap, descriptor_angular_coverage, list(k = 2))
  expect_equal(b$values$max_gap_k2_deg, 270)
  expect_equal(b$values$resultant_k2, sqrt(2) / 2)
  same <- geometry_target(c(0, 2), c(0, 2), c(2, 2))
  c <- characterize_tasks(same, descriptor_angular_coverage, list(k = 2))
  expect_equal(c$values$max_gap_k2_deg, 360)
  expect_equal(c$values$resultant_k2, 1)
})

test_that("undefined bearings are not replaced by farther neighbours", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  target <- geometry_target(c(0, 0, 1, -1), c(0, 0, 0, 0), c(1, 2, 3, 4))
  result <- characterize_tasks(target, descriptor_angular_coverage,
                               list(k = c(1, 2, 4, 5), exclude_self = TRUE))
  expect_true(all(is.na(result$values[-1])))
  distinct <- geometry_target(c(0, 1, -1), c(0, 0, 0), c(1, 2, 3))
  excluded <- characterize_tasks(distinct, descriptor_angular_coverage,
                                 list(k = 2:3, exclude_self = TRUE))
  expect_equal(excluded$values$max_gap_k2_deg, 180)
  expect_true(is.na(excluded$values$max_gap_k3_deg))
  expect_true(is.na(excluded$values$resultant_k3))
  expect_error(characterize_tasks(distinct, descriptor_angular_coverage, list(k = 1.5)),
               "positive integer")
})

test_that("spherical cap density and bearings work across the antimeridian", {
  skip_if_not_installed("sf")
  skip_if_not_installed("s2")
  earth_radius <- 6371010
  r <- earth_radius * pi / 60
  target <- geometry_target(c(179, -179, 179), c(0, 0, 2), 2:3, crs = 4326)
  x <- characterize_tasks(target, descriptor_local_density, list(radii = r))
  expect_identical(x$values$count_r1, 2L)
  expect_equal(x$values$density_r1_m2, 2 / (2 * pi * earth_radius^2 * (1 - cos(pi / 60))),
               tolerance = 1e-10)
  expect_error(characterize_tasks(target, descriptor_local_density,
                                 list(radii = pi * earth_radius + 1)), "circumference")
  a <- characterize_tasks(target, descriptor_angular_coverage, list(k = 2))
  expect_equal(a$values$max_gap_k2_deg, 270)
  expect_equal(a$values$resultant_k2, sqrt(2) / 2)
  antipodal <- geometry_target(c(0, 180), c(0, 0), 2, crs = 4326)
  polar <- geometry_target(c(0, 180), c(90, 0), 2, crs = 4326)
  for (o in list(antipodal, polar)) {
    expect_true(all(is.na(characterize_tasks(o, descriptor_angular_coverage,
                                             list(k = 1))$values[-1])))
  }
})

test_that("spatial geometry descriptor values match across task domains and round trips", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- data.frame(x = c(0, 3, 0, -3), y = c(0, 4, 3, 4))
  v <- validation_design(d, c("x", "y"), crs = 3857,
                         partitions = list(A = list(train = 2:4, test = 1)))
  p <- deployment_task(d, d[1, ], c("x", "y"), crs = 3857, training = 2:4)
  funs <- list(descriptor_local_density, descriptor_angular_coverage)
  args <- list(list(radii = c(1, 5)), list(k = c(1, 3)))
  for (i in seq_along(funs)) {
    a <- characterize_tasks(v, funs[[i]], args[[i]])
    b <- characterize_tasks(p, funs[[i]], args[[i]])
    expect_identical(a$values[-1], b$values[-1])
    expect_identical(a$columns, b$columns)
    expect_identical(a$provenance$verified$descriptor_id, b$provenance$verified$descriptor_id)
    expect_identical(a$provenance$recorded$definition$implementation$kind, "builtin")
    restored <- unserialize(serialize(a, NULL))
    expect_identical(attach_task_descriptors(v, "geometry", restored)$descriptors$geometry, a)
  }
  changed <- characterize_tasks(p, descriptor_local_density, list(radii = c(2, 6)))
  original <- characterize_tasks(p, descriptor_local_density, args[[1]])
  expect_false(identical(changed$provenance$verified$descriptor_id,
                         original$provenance$verified$descriptor_id))
})
