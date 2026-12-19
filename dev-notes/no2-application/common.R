# Run from the sperrorest checkout root. Shared experiment setup.
root <- normalizePath("dev-notes/no2-application", mustWork = TRUE)
out <- Sys.getenv("NO2_OUTPUT", file.path(root, "output"))
dir.create(out, recursive = TRUE, showWarnings = FALSE)
out <- normalizePath(out, winslash = "/")
twcv_revision <- "81ae3097fdf6fde5355d5b170d7f332138b76be6"
twcv <- normalizePath(Sys.getenv("TWCV_REPO"), winslash = "/", mustWork = TRUE)
revision <- system2("git", c("-C", shQuote(twcv), "rev-parse", "HEAD"), stdout = TRUE)
stopifnot(identical(revision, twcv_revision),
  !length(system2("git", c("-C", shQuote(twcv), "diff", "--name-only", "HEAD",
    "--", "R", "inst/extdata", "no2_figures"), stdout = TRUE)))
if (!isNamespaceLoaded("sperrorest")) {
  pkgload::load_all(".", quiet = TRUE, helpers = FALSE)
}
ref <- new.env()
for (file in c("utils", "loss_metrics", "cv_generic", "task_descriptors",
    "cv_designs_simstudy", "weighting_twcv", "no2_data_models", "no2_estimation")) {
  sys.source(file.path(twcv, "R", paste0(file, ".R")), envir = ref)
}
vars <- ref$make_no2_case_spec()$predictor_vars
crs <- 32632L
seed <- 417L
sha <- function(file) digest::digest(file, "sha256", file = TRUE, serialize = FALSE)
inputs <- file.path(twcv, "inst/extdata", c("no2_2018.gpkg", "no2_grids.tif"))
hashes <- setNames(vapply(inputs, sha, character(1)), basename(inputs))
app_hashes <- setNames(vapply(sort(list.files(root, pattern = "[.]R$", full.names = TRUE)),
  sha, character(1)), sort(list.files(root, pattern = "[.]R$")))
software <- vapply(c("sperrorest", "ranger", "gstat", "sf", "terra", "FNN"),
  function(p) as.character(utils::packageVersion(p)), character(1))
provenance <- list(
  monitoring = list(title = "German annual mean NO2 and monitoring stations, 2018",
    provider = "Umweltbundesamt", licence = "DL-DE-BY 2.0",
    version = twcv_revision, checksum = hashes[[1L]],
    url = "https://github.com/alexanderbrenning/TWCVpaper"),
  target = list(title = "TWCV archived 2 km grid", version = twcv_revision,
    checksum = hashes[[2L]], identifier = "https://doi.org/10.5281/zenodo.20090837",
    preprocessing = "Pinned prepare_no2_case_study/prepare_no2_model_data",
    licence = "See TWCV inst/data_preparation/Readme.md for individual products"))
cache <- function(label, inputs, compute) {
  key <- digest::digest(inputs, algo = "sha256")
  path <- file.path(out, paste0(label, "-", substr(key, 1, 16), ".rds"))
  if (file.exists(path)) {
    return(readRDS(path))
  }
  start <- proc.time()[["elapsed"]]
  value <- compute()
  cat(label, "seconds", proc.time()[["elapsed"]] - start, "\n")
  saveRDS(value, path)
  value
}
prepared <- function() cache("prepared", list(hashes, twcv_revision, software), function() {
  result <- ref$prepare_no2_case_study(inputs[1], inputs[2])
  raw <- sf::st_read(inputs[1], quiet = TRUE)
  original_grid <- terra::rast(inputs[2])
  rows <- match(row.names(result$sample_sf), row.names(raw))
  stopifnot(!anyNA(rows), !anyDuplicated(raw$station_code[rows]),
    identical(as.integer(sf::st_crs(result$sample_sf)$epsg), crs),
    identical(as.integer(sf::st_crs(result$grid_sf)$epsg), crs),
    all(terra::res(original_grid) == 2000))
  dat <- ref$prepare_no2_model_data(result$sample_sf, result$grid_sf)
  stopifnot(identical(names(dat$sample)[3:7], vars),
    identical(names(dat$grid)[2:6], vars), !anyNA(dat$sample), !anyNA(dat$grid),
    nrow(dat$sample) == 503L, nrow(dat$grid) == 88447L)
  dat$audit <- list(input_stations = nrow(raw), excluded_stations = setdiff(raw$station_code, raw$station_code[rows]),
    station_ids = data.frame(id = dat$sample$id, station_code = raw$station_code[rows]),
    raster_cells = terra::ncell(original_grid), valid_elevation_cells = sum(!is.na(terra::values(original_grid$elevation))),
    observations = nrow(dat$sample), target_cells = nrow(dat$grid),
    duplicate_station_coordinates = sum(duplicated(dat$sample[c("x", "y")])),
    exceedances = sum(dat$sample$z > 40), epsg = crs, predictors = vars, files = hashes,
    software = software, r = R.version.string)
  dat
})
attach_descriptors <- function(x) {
  x <- attach_task_descriptors(x, "geography", characterize_tasks(x, descriptor_neighbours))
  attach_task_descriptors(x, "environment", characterize_tasks(x, descriptor_predictors,
    list(columns = vars), predictors = vars))
}
deployment <- function(d) deployment_task(d$sample, d$grid, c("x", "y"), id = "id",
  newid = "id", crs = crs, predictors = vars, source_provenance = provenance)
original_models <- function() {
  fit <- function(data, kind) {
    if (kind == "rf") ref$fit_rf_no2(data, seed = seed) else ref$fit_ked_no2(data)
  }
  predict <- function(object, newdata) ref$predict_no2_model(object, newdata)
  evidence <- function(model, data, tasks) list(effective = seq_len(nrow(tasks)))
  lapply(setNames(c("rf", "ked"), c("rf", "ked")), function(kind) {
    model_spec(fit, model_args = list(kind = kind), pred_fun = predict,
      response = "z", predictors = c("x", "y", vars), fit_evidence = evidence,
      packages = c("ranger", "gstat", "sf"), provenance = list(reference = twcv_revision))
  })
}
