# Data sources, attribution and reuse — German NO₂ tutorial

The sperrorest software is licensed under GPL-3. The bundled teaching datasets incorporate material from several third-party sources and are subject to the respective data reuse conditions documented below. In particular, the GISCO-derived population predictor is provided for non-commercial use only.

## Data and processing

The teaching files are `data/no2_stations.rda` (an sf point dataset) and `inst/extdata/no2_grid.tif` (the lossless five-band predictor grid). They contain a reproducibly selected subset of 200 monitoring stations and 88,447 eligible prediction cells on a 2 km grid (WGS 84 / UTM zone 32N, EPSG:32632). The parent analysis contains 503 complete monitoring records. The response is annual mean NO₂ concentration in 2018 (µg/m³). The station sample was drawn after complete-case filtering using seed 417 and kept in original order. The grid retains the original eligible-cell mask, including exclusions based on auxiliary layers. Original third-party downloads and intermediate products remain outside the package.

Source and preparation history: [TWCV research compendium](https://doi.org/10.5281/zenodo.20090837), [pinned preparation documentation](https://github.com/alexanderbrenning/TWCVpaper/tree/81ae3097fdf6fde5355d5b170d7f332138b76be6/inst/data_preparation). The sperrorest source repository retains the preparation script under `data-raw/prepare-no2-tutorial.R` and documentation under `dev-notes/`. Load the stations with `data("no2_stations", package = "sperrorest")` and locate the raster with `system.file("extdata", "no2_grid.tif", package = "sperrorest")`. Use `help("no2_stations")` and `help("no2_grid")` for fields, units and sources.

## Air quality and station locations

Source: Umweltbundesamt (UBA), archived annual NO₂ statistics for 2018 (`no2_2018.xlsx` in the compendium), and historical station metadata `Bericht_EU_Meta_Stationen.csv` (downloaded 10 December 2018 according to the source documentation). Annual statistics were joined to station metadata by station code, projected, supplemented with raster predictors and filtered for complete cases.

- [Current annual statistics API (alternative access route)](https://luftdaten.umweltbundesamt.de/api-proxy/annualbalances/csv?component=5&year=2018&lang=de)
- [Official air data catalogue](https://data.gov.de/suche/daten/luftdaten-deutschland-api-air-data-germany-api?ids=9af90d3c-5cfa-41b9-af4e-c0a6000a83a0)
- [Datenlizenz Deutschland – Namensnennung – Version 2.0](https://www.govdata.de/dl-de/by-2-0)

Attribution: Umweltbundesamt (UBA), Luftdaten Deutschland, annual NO₂ statistics 2018 and monitoring-station metadata; dl-de/by-2-0. Modified by the sperrorest/TWCV authors as described above. The current API catalogue confirms the licence; the historical metadata export is identified as having the same licence in the supplied source documentation, but its original notice has not been independently recovered.

## Elevation and terrain

U.S. Geological Survey (USGS), EROS, Global Topographic 30 Arc-Second Digital Elevation Model (GTOPO30), 1996. [DOI](https://doi.org/10.5066/F7DF6PQS). [USGS public-domain record](https://data.usgs.gov/datacatalog/data/USGS%3AEROS5e83a205d69371bb).

Source tile `gt30w020n90.tif` was resampled by bilinear interpolation. Derived layers include elevation, mean absolute elevation difference in a 3 × 3 window (TRI, capped at 100 m), and central elevation minus neighbourhood mean (TPI, truncated to ±100 m). Attribution: USGS EROS, GTOPO30; modified. Public domain source.

## Land cover and distance to coast

CORINE Land Cover 2018, 100 m raster, V2020_20u1, European Union Copernicus Land Monitoring Service / European Environment Agency. [Dataset](https://land.copernicus.eu/en/products/corine-land-cover/clc2018), [DOI](https://doi.org/10.2909/960998c1-1870-4e82-8051-6485205ebbac), [data policy](https://land.copernicus.eu/en/data-policy).

Land cover was resampled by nearest-neighbour interpolation; distance to coast is raster distance to classes 42, 43 and 44 in the current preparation code. Generated using European Union's Copernicus Land Monitoring Service information; https://doi.org/10.2909/960998c1-1870-4e82-8051-6485205ebbac. Modified by the authors. No EU endorsement is implied. The upstream documentation also identifies CC BY 4.0; the provider's open-data policy and attribution terms are retained here.

## Population data (JRC-GEOSTAT 2018)

**Source:** European Commission (Eurostat, Joint Research Centre and DG Regional Policy – REGIO-GIS).

- [GISCO reference grids](https://ec.europa.eu/eurostat/web/gisco/geodata/grids)
- [Grid metadata](https://gisco-services.ec.europa.eu/grid/GISCO_grid_metadata.pdf)
- [2018 technical fiche, 29 March 2021](https://gisco-services.ec.europa.eu/pub/population-grid/2018/v2021.02.10/JRC-GEOSTAT_2018_TechnicalFactsheet.pdf)
- [Dataset-specific terms](https://ec.europa.eu/eurostat/web/gisco/geodata/population-distribution)
- [Eurostat general reuse policy](https://ec.europa.eu/eurostat/help/copyright-notice)
- [Commission Decision 2011/833/EU](https://eur-lex.europa.eu/eli/dec/2011/833/oj/eng)

The population predictor (`pop_dens_local`) is derived from the JRC-GEOSTAT 2018 population estimates distributed through the GISCO 2 km reference grid. The data were reprojected, rasterized and spatially smoothed using a weighted 3 × 3 moving window.

The source attribute is `TOT_P_2018`. The underlying 1 km product is version 2021.02.10. The exact historical 2 km download revision is unconfirmed. The German 2018 estimates were derived partly from GEOSTAT 2011. The preparation transformed the 2 km grid centroids to EPSG:32632 and used the kernel (1,2,1; 2,4,2; 1,2,1)/16. The resulting predictor represents a locally smoothed population count. Some tutorials use its log1p transformation.

The original population grid is not redistributed with sperrorest.

The GISCO-derived population data included in `no2_stations` and `no2_grid.tif` are provided for non-commercial use only. The original source must be acknowledged.

This restriction applies to the GISCO-derived population data, not to the sperrorest software, which is licensed under GPL-3.

The European Commission and Eurostat are not responsible for the modifications or subsequent use of these data.

## National boundary / spatial mask

Historical script `01_prepare.R` reads `Germany_polygon/Germany.shp` from the saved `Germany_polygon.zip`. Its German feature matches the TM World Borders 0.3 attributes and bounds, but its generalized geometry has 1,456 coordinate rows compared with 2,157 in the registered 0.3 example. The exact upstream release and generalization procedure remain unverified. TM World Borders 0.3 is attributed to Bjørn Sandvik, Schuyler Erle and Sean Gilles under [CC BY-SA 3.0](https://creativecommons.org/licenses/by-sa/3.0/); see [prevR dataset documentation](https://search.r-project.org/CRAN/refmans/prevR/html/TMWorldBorders.html). The package does not contain the original polygon. The retained raster mask derives from the boundary. The attribution and any ShareAlike obligations for the mask remain to be confirmed.

Ecuador and Maipo are inherited datasets with separate provenance and reuse questions.
