## ----meuse-data----
library(sperrorest)
data("meuse", "meuse.grid", package = "sp", envir = environment())
meuse$site <- rownames(meuse)
meuse.grid$cell <- sprintf("cell-%04d", seq_len(nrow(meuse.grid)))

as_meuse_points <- function(d) {
  d$x45 <- (d$x - d$y) / sqrt(2)
  d$y45 <- (d$x + d$y) / sqrt(2)
  sf::st_as_sf(d, coords = c("x", "y"), crs = 28992, remove = FALSE)
}
observations <- as_meuse_points(meuse)
locations <- as_meuse_points(meuse.grid)
features <- c("dist", "ffreq", "x", "y", "x45", "y45")

## ----meuse-design----
sp_version <- as.character(utils::packageVersion("sp"))
sources <- list(
  samples = list(title = "Meuse river data set", provider = "R package sp",
    identifier = "sp::meuse", version = sp_version,
    url = "https://rsbivand.github.io/sp/reference/meuse.html",
    preprocessing = "Original sample IDs, RD New (EPSG:28992), 45-degree coordinate rotation"),
  grid = list(title = "Prediction grid for Meuse data set", provider = "R package sp",
    identifier = "sp::meuse.grid", version = sp_version,
    url = "https://rsbivand.github.io/sp/reference/meuse.grid.html",
    preprocessing = "All 40 m cells, RD New (EPSG:28992), same coordinate rotation")
)

target <- deployment_task(observations, locations, id = "site", newid = "cell",
                          source_provenance = sources)
buffered <- target_buffered_lmo_design(observations, target, id = "site",
  group_size = 10L, min_train = 100L, group_seed = 41L, seed = 41L,
  matching = "quantile_closest")
membership <- split_membership(buffered)
partitions <- lapply(split(membership, membership$split_id), function(rows) {
  list(train = rows$registry_row[rows$role == "train"],
       test = rows$registry_row[rows$role == "test"])
})
design <- validation_design(observations, id = "site", partitions = partitions,
                            source_provenance = sources)

## ----meuse-forest----
forest_prediction <- function(object, newdata) {
  stats::predict(object, data = newdata, num.threads = 1L)$predictions
}
forest <- model_spec(ranger::ranger, formula = reformulate(features, "zinc"),
  model_args = list(num.trees = 60L, num.threads = 1L), pred_fun = forest_prediction,
  packages = "ranger")
