registry_example <- function() {
  data.frame(e = c(0, 0, 3, -3), n = c(0, 0, 4, 4),
             site = c("A", "B", "C", "D"), response = c(9, NA, 4, 7),
             group = factor(c("wet", "dry", "dry", "wet")), fid = 101:104,
             stringsAsFactors = FALSE)
}

test_that("observation IDs and geometry stay outside the attribute view", {
  d <- registry_example()
  r <- observation_registry(d, c("e", "n"), id = "site")
  expect_identical(r$obs_id, d$site)
  expect_identical(r$attributes, d[c("response", "group", "fid")])
  expect_identical(registry_native(r), d)
  s <- subset_registry(subset_registry(r, c(3, 1, 3, 2)), c(4, 1, 1))
  expect_identical(s$obs_id, c("B", "C", "C"))
  expect_equal(s$xy, r$xy[c(2, 3, 3), , drop = FALSE])
  expect_identical(s$attributes$fid, c(102L, 103L, 103L))
  expect_identical(registry_native(s)$site, s$obs_id)
  expect_identical(observation_registry(d[4:1, ], c("e", "n"), "site")$obs_id,
                   rev(r$obs_id))
  auto <- observation_registry(d, c("e", "n"))
  expect_identical(subset_registry(auto, c(2, 1, 2))$obs_id, c("2", "1", "2"))
  expect_identical(subset_registry(auto, integer())$obs_id, character())
  expect_identical(names(auto$attributes), c("site", "response", "group", "fid"))
})

test_that("malformed coordinates, IDs and row selections fail explicitly", {
  d <- registry_example()
  r <- observation_registry(d, c("e", "n"))
  for (index in list(NA_real_, 1.5, 0, -1, 5, TRUE)) {
    expect_error(subset_registry(r, index), "positions")
  }
  for (column in list(c("e", "e"), "e", c("e", "missing"))) {
    expect_error(observation_registry(d, column), "coordinate column")
  }
  for (bad in list(c("A", "A", "C", "D"), c("", "B", "C", "D"),
                   c(NA, "B", "C", "D"))) {
    d$site <- bad
    expect_error(observation_registry(d, c("e", "n"), id = "site"), "IDs")
  }
  d$e[1] <- Inf
  expect_error(observation_registry(d, c("e", "n")), "finite XY")
})

test_that("ordered point views agree across all four representations", {
  for (pkg in c("sf", "terra", "sp", "units")) {
    skip_if_not_installed(pkg)
  }
  d <- registry_example()
  p <- sf::st_as_sf(d, coords = c("e", "n"), crs = 3857)
  base <- observation_registry(d, c("e", "n"), "site", 3857)
  native_inputs <- list(p, terra::vect(p), as(p, "Spatial"))
  for (input in native_inputs) {
    r <- observation_registry(input, id = "site")
    index <- c(4L, 2L, 4L)
    s <- subset_registry(r, index)
    expect_true(inherits(registry_native(s), class(input)[1]))
    expect_true(sf::st_crs(sf::st_as_sf(registry_native(s))) == base$crs)
    expect_identical(as.character(registry_native(s)$site), d$site[index])
    expect_identical(s$obs_id, d$site[index])
    expect_equal(s$xy, base$xy[index, , drop = FALSE])
    expect_equal(s$attributes$response, d$response[index])
    expect_identical(s$attributes$group, d$group[index])
    expect_identical(names(s$attributes), names(base$attributes))
    expect_equal(registry_neighbours(s, base, 1:3, TRUE),
                 registry_neighbours(subset_registry(base, index), r, 1:3, TRUE))
    expect_equal(nrow(registry_native(subset_registry(r, integer()))), 0L)
  }
})

test_that("geometry adapters reject unsupported, ambiguous and empty points", {
  skip_if_not_installed("sf")
  for (g in list(sf::st_point(), sf::st_multipoint(matrix(1:4, ncol = 2)),
                 sf::st_linestring(matrix(1:4, ncol = 2)), sf::st_point(1:3))) {
    p <- sf::st_sf(geometry = sf::st_sfc(g))
    expect_error(observation_registry(p), "POINT|finite XY")
  }
  p <- sf::st_as_sf(registry_example(), coords = c("e", "n"), crs = 3857)
  expect_error(observation_registry(p, crs = 4326), "supply coordinates and CRS")
  p$second_geometry <- sf::st_geometry(p)
  expect_false(any(vapply(observation_registry(p)$attributes, inherits, logical(1), "sfc")))
})

test_that("distance units, paired ordering and higher ranks have numeric references", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- registry_example()
  r <- observation_registry(d, c("e", "n"), "site", 3857)
  pair <- pair_metres(distance_context(r, r), c(1, 4, 2), c(3, 3, 1))
  expect_equal(pair, c(5, 6, 0))
  feet <- observation_registry(d, c("e", "n"), "site", 2263)
  expect_equal(as.numeric(pair_metres(distance_context(feet, feet), 1, 3)),
               5 * 1200 / 3937)
  # All occurrences of A are excluded. B is coincident and eligible. Tied
  # occurrences D, C, C follow their positions in the reference view.
  q <- subset_registry(r, c(1, 1))
  ref <- subset_registry(r, c(1, 4, 2, 3, 1, 3))
  nn <- registry_neighbours(q, ref, c(4, 1, 2, 3, 5), TRUE)
  expect_equal(nn$reference_pos, rep(c(6, 3, 2, 4, NA), 2))
  expect_equal(nn$distance_m, rep(c(5, 0, 5, 5, NA), 2))
  expect_equal(nn$query_pos, rep(1:2, each = 5))
  expect_identical(nn$reference_id, rep(c("C", "B", "D", "C", NA), 2))
  expect_equal(registry_neighbours(q, ref)$reference_pos, c(1, 1))
  empty <- subset_registry(r, integer())
  expect_equal(nrow(registry_neighbours(empty, r, 1:2)), 0)
  expect_true(all(is.na(registry_neighbours(q, empty)$distance_m)))
  expect_error(registry_neighbours(r, feet), "Incompatible CRS")
  expect_error(registry_neighbours(r, r, c(0, 1)), "integer ranks")
})

test_that("distances require explicit compatible location and identity metadata", {
  d <- registry_example()
  plain <- observation_registry(d, c("e", "n"))
  expect_error(registry_neighbours(plain, plain), "known CRS")
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  a <- observation_registry(d, c("e", "n"), crs = 3857)
  b <- observation_registry(d, c("e", "n"), crs = 3857)
  expect_error(registry_neighbours(a, b, exclude_self = TRUE), "Identity exclusion")
  expect_identical(registry_neighbours(subset_registry(a, 1), a,
                                       exclude_self = TRUE)$reference_id, "2")
})

test_that("geographic distances in metres cross the antimeridian correctly", {
  for (pkg in c("sf", "s2", "units")) {
    skip_if_not_installed(pkg)
  }
  d <- data.frame(lon = c(179, -179, 179), lat = c(0, 0, 1))
  r <- observation_registry(d, c("lon", "lat"), crs = 4326)
  arc <- 6371010 * pi / 180
  expect_equal(pair_metres(distance_context(r, r), c(1, 1), c(2, 3)),
               arc * c(2, 1), tolerance = 1e-10)
  nn <- registry_neighbours(subset_registry(r, 1), r, 1:2, TRUE)
  expect_equal(nn$distance_m, arc * 1:2)
  expect_equal(nn$reference_pos, c(3, 2))
})

test_that("geometry-only terra inputs retain a row for each observation", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")
  v <- terra::vect(matrix(c(0, 0, 1, 1), ncol = 2, byrow = TRUE),
                   type = "points", crs = "EPSG:3857")
  r <- observation_registry(v)
  expect_equal(dim(r$attributes), c(2, 0))
  expect_equal(dim(subset_registry(r, c(2, 2, 1))$attributes), c(3, 0))
  multi <- terra::vect("MULTIPOINT ((0 0), (1 1))")
  expect_error(observation_registry(multi), "POINT")
})

test_that("multisession preserves native views, IDs and ranked distances", {
  for (pkg in c("sf", "terra", "sp", "units")) {
    skip_if_not_installed(pkg)
  }
  verify_workers <- function() {
    old_plan <- future::plan("list")
    on.exit(future::plan(old_plan), add = TRUE)
    future::plan(future::multisession, workers = 2L)

    d <- registry_example()
    p <- sf::st_as_sf(d, coords = c("e", "n"), crs = 3857)
    registries <- list(observation_registry(d, c("e", "n"), "site", 3857),
                       observation_registry(p, id = "site"),
                       observation_registry(terra::vect(p), id = "site"),
                       observation_registry(as(p, "Spatial"), id = "site"))
    expect_true(inherits(registries[[3]]$native, "PackedSpatVector"))
    # In a development session the installed namespace may predate M1b.
    # Archive checks exercise the installed package in the check library.
    package_path <- getNamespaceInfo(asNamespace("sperrorest"), "path")
    source_path <- NULL
    if (file.exists(file.path(package_path, "R", "observation_registry.R"))) {
      source_path <- package_path
    }
    compare <- function(index, registries, subset_fixture, source_path = NULL) {
      if (!is.null(source_path)) {
        pkgload::load_all(source_path, quiet = TRUE)
      }
      ns <- asNamespace("sperrorest")
      environment(subset_fixture) <- ns
      lapply(registries, function(registry) {
        s <- subset_fixture(registry, index)
        native <- ns$registry_native(s)
        list(id = s$obs_id, native_id = as.character(native$site),
             native_class = class(native)[1], xy = s$xy, response = s$attributes$response,
             neighbours = ns$registry_neighbours(s, registry, 1:2, TRUE))
      })
    }
    index <- c(3L, 1L, 3L)
    # Serialize the fixture code without its source-loaded test environment.
    subset_fixture <- subset_registry
    environment(subset_fixture) <- baseenv()
    expected <- compare(index, registries, subset_fixture)
    results <- future.apply::future_lapply(1:2, function(worker) {
      list(pid = Sys.getpid(), views = compare(index, registries, subset_fixture, source_path))
    }, future.seed = TRUE, future.globals = list(compare = compare, index = index, registries = registries,
                             subset_fixture = subset_fixture, source_path = source_path))
    pids <- vapply(results, function(x) x$pid, integer(1))
    expect_equal(length(unique(pids)), 2L)
    expect_false(Sys.getpid() %in% pids)
    for (result in results) {
      expect_equal(result$views, expected)
    }
  }
  verify_workers()
})
