# Package and dataset help. Document the package datasets and their scientific
# use.

# Describe the data set:

#' J. Muenchow's Ecuador landslide data set
#'
#' Data set created by Jannes Muenchow, University of Erlangen-Nuremberg,
#' Germany.
#' These data should be cited as Muenchow et al. (2012) (see reference below).
#' This publication also contains additional information on data collection and
#' the geomorphology of the area. The data set provided here is (a subset of) the
#' one from the 'natural' part of the RBSF area and corresponds to landslide
#' distribution in the year 2000.
#' @name ecuador
#'
#' @keywords datasets
#' @keywords internal
#'
#' @docType data
#'
#' @format a `data.frame` with point samples of landslide and
#' non-landslide locations in a study area in the Andes of southern Ecuador.
#'
#' @references Muenchow, J., Brenning, A., Richter, M., 2012. Geomorphic process
#' rates of landslides along a humidity gradient in the tropical Andes.
#' *Geomorphology*, 139-140: 271-284. \doi{10.1016/j.geomorph.2011.10.029}
#'
#' Brenning, A., 2005. Spatial prediction models for landslide hazards:
#' review, comparison and evaluation.
#' *Natural Hazards and Earth System Sciences*, 5(6): 853-862.
#' \doi{10.5194/nhess-5-853-2005}
#'
#' @examples
#' data(ecuador)
#' str(ecuador)
#' if (requireNamespace("rpart", quietly = TRUE)) {
#'   ctrl <- rpart::rpart.control(cp = 0.02)
#'   fit <- rpart::rpart(slides ~ dem + slope + hcurv + vcurv +
#'     log.carea + cslope, data = ecuador, control = ctrl)
#'   plot(fit, compress = TRUE, main = "Muenchow's landslide data set")
#'   text(fit, use.n = TRUE, xpd = TRUE)
#' }
NULL

#' Fruit-tree crop classification: the Maipo dataset
#'
#' This dataset is from a case study on fruit-tree crop classification
#' using a satellite image time series. The dataset should be
#' cited as Peña & Brenning (2015), reference below. There are
#' 7713 grid cells from 400 fields in this dataset, which makes it
#' necessary to apply spatial cross-validation at the field level
#' for model assessment (see [partition_factor_cv()]).
#'
#' @name maipo
#' @docType data
#'
#' @keywords datasets
#' @keywords internal
#'
#' @format a `data.frame` with point samples (grid cells) of crop type
#' and Landsat-derived remote sensing features (spectral bands
#' and vegetation indices). In addition, UTM x/y coordinates and
#' a factor variable indicating which field a grid cell belongs to.
#' Spectral bands are coded as `bij` where `i` represents the image
#' date (early to late season, dates see paper), and `j` is the band
#' number.
#'
#' @references Peña, M. A. and Brenning, A. (2015). Assessing fruit-tree
#' crop classification from Landsat-8 time series for the Maipo Valley,
#' Chile. *Remote Sensing of Environment*, 171: 234-244.
#' \doi{10.1016/j.rse.2015.10.029}
#'
NULL

#' German monitoring stations for annual NO2 in 2018
#'
#' A reproducible teaching sample of 200 monitoring stations across Germany.
#' The response is annual mean nitrogen dioxide concentration in 2018 at
#' each station. Measurements refer to the station locations. The companion
#' [no2_grid] represents the prediction domain at 2 km cell support and
#' contains predictors only.
#'
#' @name no2_stations
#' @docType data
#' @keywords datasets
#' @format An \pkg{sf} data frame with 200 rows in WGS 84 / UTM zone 32N
#'   (EPSG:32632). The variables are:
#'   \describe{
#'     \item{\code{site}}{Unique original monitoring station identifier.}
#'     \item{\code{z}}{Annual mean NO2 concentration in micrograms per cubic metre.}
#'     \item{\code{elevation}}{Elevation in metres.}
#'     \item{\code{distcoast}}{Distance in metres to CORINE marine land-cover classes 42--44.}
#'     \item{\code{pop_dens_local}}{Locally smoothed population count for 2018
#'       on the 2 km grid. This is a count rather than people per square
#'       kilometre. Some tutorials use \code{log1p()} of this variable.}
#'     \item{\code{TRI}}{Mean absolute elevation difference from adjacent
#'       cells in a 3 by 3 window, in metres and capped at 100 m.}
#'     \item{\code{TPI}}{Central elevation minus the mean of adjacent cells
#'       in a 3 by 3 window, in metres and truncated to the interval
#'       from -100 to 100 m.}
#'     \item{\code{geom}}{Point geometry of the station with coordinates in metres.}
#'   }
#' @details
#' The archived parent contains 521 station records. The authoritative TWCV
#' preprocessing retained 503 eligible stations after complete-case
#' filtering. A simple random sample without replacement used seed 417
#' with Mersenne-Twister and the Rejection sampler. The original order of
#' the selected rows, station IDs, response, predictors and point geometry
#' are retained.
#'
#' Use \code{data("no2_stations", package = "sperrorest")} to load the
#' dataset. Spatial operations on the geometry use the optional \pkg{sf}
#' package. For the scientific workflows, see "Spatial prediction of air
#' pollution" and the linked NO2 tutorials in
#' \code{browseVignettes("sperrorest")}.
#'
#' @source
#' The Umweltbundesamt (UBA) annual air-quality statistics and archived
#' station metadata provide observations and locations. Predictors derive
#' from USGS GTOPO30, Copernicus CORINE Land Cover 2018 and JRC-GEOSTAT 2018.
#' The \doi{10.5281/zenodo.20090837} research compendium provides the parent
#' inputs. The
#' \href{https://github.com/alexanderbrenning/TWCVpaper/tree/81ae3097fdf6fde5355d5b170d7f332138b76be6/inst/data_preparation}{pinned TWCV preparation notes}
#' document the upstream processing.
#'
#' @section Data licensing:
#' Population data are derived from JRC-GEOSTAT 2018 and
#' provided for non-commercial use only.
#'
#' Source: European Commission (Eurostat, Joint Research Centre
#' and DG Regional Policy - REGIO-GIS).
#'
#' See `extdata/DATA-LICENSES.md` in the installed package
#' for detailed source attribution and data reuse conditions.
#' @seealso [no2_grid]
#' @examples
#' data("no2_stations", package = "sperrorest")
#' nrow(no2_stations)
NULL

#' Predictor grid for the German 2018 NO2 teaching case
#'
#' The GeoTIFF represents the German prediction domain of the 2018
#' annual mean NO2 case study. Each eligible 2 km cell supplies one
#' prediction location at its centre. The grid contains no measured
#' or modelled NO2 response.
#'
#' @name no2_grid
#' @keywords datasets
#' @format \code{extdata/no2_grid.tif} is a losslessly compressed
#'   five-band GeoTIFF with 432 rows, 320 columns and a 2,000 m cell
#'   spacing in WGS 84 / UTM zone 32N (EPSG:32632). The layers are
#'   \code{elevation}, \code{distcoast}, \code{pop_dens_local},
#'   \code{TRI}, and \code{TPI}, in that order. See [no2_stations]
#'   for their units and definitions.
#' @details
#' There are 88,447 eligible cells. The mask is the one returned by
#' the original TWCV preparation, including exclusions based on
#' auxiliary variables. It is not constructed by interpolating between
#' the teaching stations. All excluded cells remain missing. The file
#' retains the original grid extent, cell ordering and predictor values.
#'
#' Open the file with \pkg{terra} using \code{system.file()} as shown
#' below. In the NO2 tutorials, eligible cells have equal deployment
#' mass. "A gallery of spatial validation designs" and "Target-oriented
#' weighting of spatial validation" compare prediction conditions at
#' these cells with held-out station tasks. See
#' \code{browseVignettes("sperrorest")} for the article list.
#'
#' @source
#' Layers were derived from USGS GTOPO30, Copernicus CORINE Land Cover 2018
#' and European Commission JRC-GEOSTAT 2018. See the TWCV research compendium
#' \doi{10.5281/zenodo.20090837}, [no2_stations] and the installed
#' \code{extdata/DATA-LICENSES.md} for source, boundary and reuse details.
#'
#' @section Data licensing:
#' Population data are derived from JRC-GEOSTAT 2018 and
#' provided for non-commercial use only.
#'
#' Source: European Commission (Eurostat, Joint Research Centre
#' and DG Regional Policy - REGIO-GIS).
#'
#' See `extdata/DATA-LICENSES.md` in the installed package
#' for detailed source attribution and data reuse conditions.
#' @seealso [no2_stations]
#' @examples
#' if (requireNamespace("terra", quietly = TRUE)) {
#'   path <- system.file("extdata", "no2_grid.tif", package = "sperrorest",
#'                       mustWork = TRUE)
#'   grid <- terra::rast(path)
#'   names(grid)
#' }
NULL
