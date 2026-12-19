# Run from the sperrorest checkout: Rscript data-raw/prepare-no2-tutorial.R
# <path to pinned TWCVpaper/R/no2_data_models.R>
# Local preparation only; do not redistribute until rights have been confirmed.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L, file.exists(args[1L]))
input <- file.path("inst", "extdata", c("no2_2018.gpkg", "no2_grids.tif"))
stopifnot(all(file.exists(input)))
expected <- c(
  "b0911f25f5b90737be14b4a01e869981155c820a6e6a937e3b74768ea596d295",
  "0464ee7ec59157d409699a9aaa915c4f9f2c1c8988fee999bc8d058e3bb95599"
)
stopifnot(identical(unname(vapply(input, digest::digest, character(1),
  algo = "sha256", file = TRUE)), expected))
# Verify the upstream source against Git blob 03a4bbf8ea923b29feb55fa420233b2afccfa5c0
# at commit 81ae3097fdf6fde5355d5b170d7f332138b76be6 before running this script.
upstream <- new.env(parent = globalenv())
sys.source(args[1L], envir = upstream)
prepared <- upstream$prepare_no2_case_study(input[1L], input[2L])
fields <- c("elevation", "distcoast", "pop_dens_local", "TRI", "TPI")
all_sites <- prepared$sample_sf
raw_sites <- sf::st_read(input[1L], quiet = TRUE)
# Match coordinates exactly; these archived locations are distinct.
xy_key <- function(x) {
  xy <- sf::st_coordinates(x)
  paste(sprintf("%.17g", xy[, 1]), sprintf("%.17g", xy[, 2]), sep = ":")
}
stopifnot(!anyDuplicated(xy_key(raw_sites)))
row <- match(xy_key(all_sites), xy_key(raw_sites))
stopifnot(!anyNA(row), nrow(all_sites) == 503L)
all_sites$site <- as.character(raw_sites$station_code[row])
stopifnot(!anyNA(all_sites$site), !anyDuplicated(all_sites$site))
# Sample only after the authoritative complete-case filtering.
set.seed(417, kind = "Mersenne-Twister", sample.kind = "Rejection")
stations <- all_sites[sort(sample.int(nrow(all_sites), 200L)), ]
# Preserve the exact grid_sf mask, including upstream auxiliary-layer exclusions.
grid <- prepared$grid_raster[[fields]]
cells <- terra::cellFromXY(grid, sf::st_coordinates(prepared$grid_sf))
stopifnot(length(cells) == 88447L, !anyNA(cells), !anyDuplicated(cells))
mask <- grid[[1L]]
terra::values(mask) <- NA_real_
mask[cells] <- 1
grid <- terra::mask(grid, mask)
# Compare every retained raster value to the upstream point representation.
check <- terra::extract(grid, sf::st_coordinates(prepared$grid_sf))
stopifnot(isTRUE(all.equal(as.matrix(check[, fields]),
  as.matrix(sf::st_drop_geometry(prepared$grid_sf)[, fields]),
  check.attributes = FALSE)))
# Explicitly local output (must remain excluded from Git and source builds).
out <- file.path("dev-notes", "no2-tutorial-data")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
sf::st_write(stations, file.path(out, "no2_stations.gpkg"),
             delete_dsn = TRUE, quiet = TRUE)
terra::writeRaster(grid, file.path(out, "no2_grid.tif"), overwrite = TRUE,
                   datatype = "FLT8S", gdal = "COMPRESS=DEFLATE")
write.csv(data.frame(site = stations$site), file.path(out, "sample.csv"),
          row.names = FALSE)
message("Prepared local tutorial data: ", normalizePath(out))
