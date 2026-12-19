# Retained preparation record for the NO₂ tutorials

This developer record documents how the teaching files were produced.
The 4.0.0 tutorials use packaged teaching files and need no local data
preparation. Consult the [data attribution and reuse notice](../inst/extdata/DATA-LICENSES.md) for the bundled files.

Use a sperrorest source checkout with the two processed TWCVpaper derivatives
at `inst/extdata/no2_2018.gpkg` and `inst/extdata/no2_grids.tif`. Obtain
these inputs through the authoritative compendium, subject to the source
terms. The tutorials use German Environment Agency (Umweltbundesamt) station
observations and predictor inputs from USGS, Copernicus CORINE and EU
GISCO/JRC. Consult the pinned data-preparation notes for specific sources,
preprocessing and licensing. Keep raw inputs and intermediate files local.
[Compendium preparation and attribution](https://github.com/alexanderbrenning/TWCVpaper/tree/81ae3097fdf6fde5355d5b170d7f332138b76be6/inst/data_preparation)

Install the package and the optional packages sf, terra, ggplot2 and units.
Use ranger for the model comparison and CAST 1.0.3 or later for the gallery's
NNDM designs. The preparation script also uses digest to verify input hashes.
TWCVpaper itself need not be installed.

From the sperrorest checkout root, verify that the upstream file
`R/no2_data_models.R` has Git blob hash
`03a4bbf8ea923b29feb55fa420233b2afccfa5c0` at revision
`81ae3097fdf6fde5355d5b170d7f332138b76be6`, then run:

```sh
Rscript --vanilla data-raw/prepare-no2-tutorial.R <path-to-pinned-no2_data_models.R>
```

The script calls `prepare_no2_case_study()`, selects 200 stations from the
503 eligible observations with seed 417, and retains the original grid and
88,447 eligible cells. The resulting station GeoPackage, GeoTIFF and station-ID
ledger are retained in `dev-notes/no2-tutorial-data/` as local preparation evidence.

## Packaging the verified teaching files

The 4.0.0 candidate already contains the prepared files. If documenting or
repeating the packaging step from the accepted local outputs, use version-2
R serialization with xz compression for the complete station object and copy
the DEFLATE-compressed GeoTIFF byte for byte. Explicitly mark the valid UTF-8
CRS WKT before saving so that its bytes and degree signs are retained. Run this from the checkout root
when the two destinations are absent.

```r
prepared <- file.path("dev-notes", "no2-tutorial-data")
station_file <- file.path("data", "no2_stations.rda")
grid_file <- file.path("inst", "extdata", "no2_grid.tif")
stopifnot(!file.exists(station_file), !file.exists(grid_file))
no2_stations <- sf::st_read(file.path(prepared, "no2_stations.gpkg"), quiet = TRUE)
station_attributes <- attributes(no2_stations)
# Keep the original compact automatic row names and attribute order.
station_attributes$row.names <- .row_names_info(no2_stations, 0L)
geometry <- attr(no2_stations, "sf_column")
crs <- attr(no2_stations[[geometry]], "crs")
stopifnot(validUTF8(crs$wkt))
Encoding(crs$wkt) <- "UTF-8"
attr(no2_stations[[geometry]], "crs") <- crs
attributes(no2_stations) <- station_attributes
save(no2_stations, file = station_file, version = 2, compress = "xz")
stopifnot(file.copy(file.path(prepared, "no2_grid.tif"), grid_file))
```

The package tutorials use `data("no2_stations", package = "sperrorest")` and
open `system.file("extdata", "no2_grid.tif", package = "sperrorest")` with
`terra::rast()`. Keep the upstream inputs and local preparation outputs
outside the source archive. See the [data attribution and reuse notice](../inst/extdata/DATA-LICENSES.md).
