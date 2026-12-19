# Plots. Draw training, held-out and excluded observations for one split,
# optionally using the assigned guard radii rather than observed neighbour
# distances.

#' Map training, held-out and excluded observations
#'
#' @param design A [validation_design()] object or a named list of designs
#'   with coordinates and a common coordinate reference system.
#' @param split One split ID or one-based position per design. A single
#'   position can be used for all designs. By default show their first splits.
#' @param guard_zones Draw positive assigned buffer radii around held-out
#'   observations in buffered designs.
#' @return A ggplot object. The plot uses sf and ggplot2.
#' @details The map uses the original observations and three split roles.
#'   In buffered leave-many-out designs, a common radius is drawn around
#'   every test point. An observation can be excluded by any test point's
#'   buffer. A positive fixed radius is drawn even when no other point
#'   falls in it. Zero radii have no visible ring.
#'
#'   The outlines approximate the assigned thresholds with line segments.
#'   Projected designs use Euclidean grid distance in the CRS units.
#'   Geographic designs use the same spherical convention as the design
#'   generators. The outlines show the assigned exclusion radii, while
#'   point colours come from the actual split membership.
#' @seealso [split_data()], [buffered_loo_design()], [buffered_lmo_design()],
#'   [target_buffered_loo_design()], [target_buffered_lmo_design()]
#' @examples
#' if (requireNamespace("sf", quietly = TRUE) &&
#'     requireNamespace("units", quietly = TRUE) &&
#'     requireNamespace("ggplot2", quietly = TRUE)) {
#'   sites <- data.frame(x = c(0, 3, 10, 20), y = c(0, 2, 0, 6))
#'   design <- buffered_loo_design(sites, c("x", "y"), crs = 3857, buffer_m = 5)
#'   plot_validation_split(design, guard_zones = TRUE)
#' }
#' @export
plot_validation_split <- function(design, split = 1L, guard_zones = FALSE) {
  if (!identical(guard_zones, TRUE) && !identical(guard_zones, FALSE)) {
    stop("guard_zones must be TRUE or FALSE.")
  }
  designs <- if (inherits(design, "sperrorestdesign")) list(Split = design) else design
  if (!is.list(designs) || !length(designs) ||
      !all(vapply(designs, inherits, logical(1), "sperrorestdesign")) ||
      length(names(designs)) != length(designs) || anyNA(names(designs)) ||
      any(!nzchar(names(designs))) || anyDuplicated(names(designs))) {
    stop("Supply a validation design or a list of designs with unique names.")
  }
  if (!(is.numeric(split) || is.character(split)) || !is.null(dim(split)) ||
      !length(split) %in% c(1L, length(designs))) {
    stop("Select one split position or ID per design.")
  }
  for (item in designs) {
    require_spatial_geometry(item$registry, "A validation split map")
  }
  if (!requireNamespace("sf", quietly = TRUE) || !requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Plotting validation splits requires sf and ggplot2.")
  }
  crs <- lapply(designs, function(x) sf::st_crs(x$registry$crs))
  if (!all(vapply(crs, function(x) x == crs[[1L]], logical(1)))) {
    stop("Use a common coordinate reference system for all designs.")
  }
  groups <- Map(validation_split_geometry, designs, rep_len(split, length(designs)),
                names(designs), MoreArgs = list(guard_zones = guard_zones))
  points <- do.call(rbind, lapply(groups, "[[", "points"))
  points$design <- factor(points$design, levels = names(designs))
  guards <- Filter(Negate(is.null), lapply(groups, "[[", "guards"))
  plot <- ggplot2::ggplot()
  if (length(guards)) {
    guards <- do.call(rbind, guards)
    guards$design <- factor(guards$design, levels = names(designs))
    plot <- plot + ggplot2::geom_sf(data = guards, colour = "#A14F34",
      linewidth = .48, linetype = "dashed", show.legend = FALSE)
  }
  roles <- c(train = "Training", test = "Held out", excluded = "Excluded")
  plot <- plot + ggplot2::geom_sf(data = points,
    ggplot2::aes(colour = .data$role, shape = .data$role), size = 1.45) +
    ggplot2::scale_colour_manual(
      values = c(train = "#3979B5", test = "#D97756", excluded = "grey65"),
      breaks = names(roles), labels = roles) +
    ggplot2::scale_shape_manual(values = c(train = 16, test = 17, excluded = 16),
      breaks = names(roles), labels = roles) +
    ggplot2::coord_sf(datum = NA) +
    ggplot2::labs(x = NULL, y = NULL, colour = NULL, shape = NULL) +
    ggplot2::theme_minimal() + ggplot2::theme(legend.position = "bottom")
  if (length(designs) > 1L) {
    plot <- plot + ggplot2::facet_wrap(~ design)
  }
  plot
}

# Combine role-labelled ordered membership with registry geometry and assigned
# radii for one split plot panel.
validation_split_geometry <- function(design, split, label, guard_zones) {
  rows <- split_membership_rows(design, split, c("excluded", "train", "test"))
  rows$design <- label
  registry <- design$registry
  xy <- registry$xy[rows$registry_row, , drop = FALSE]
  crs <- sf::st_crs(registry$crs)
  points <- sf::st_as_sf(cbind(rows, xy), coords = c("x", "y"), crs = crs)
  guards <- NULL
  if (guard_zones) {
    rows$buffer_m <- split_buffer_m(design, rows)
    positive <- which(rows$buffer_m > 0)
    if (length(positive)) {
      guards <- validation_guard_geometry(points[positive, ], rows[positive, ])
    }
  }
  list(points = points, guards = guards)
}

# Trace the assigned guard circles in projected units or as spherical offsets
# so metre radii are meaningful on geographic plots.
validation_guard_geometry <- function(points, rows) {
  crs <- sf::st_crs(points)
  spec <- spatial_distance_spec(crs, crs)
  angle <- seq(0, 2 * pi, length.out = 181L)
  if (spec$geographic) {
    xy <- sf::st_coordinates(sf::st_transform(points, "OGC:CRS84"))
    lines <- lapply(seq_len(nrow(rows)), function(i) {
      lon <- xy[i, 1] * pi / 180
      lat <- xy[i, 2] * pi / 180
      radial <- c(cos(lat) * cos(lon), cos(lat) * sin(lon), sin(lat))
      east <- c(-sin(lon), cos(lon), 0)
      north <- c(-sin(lat) * cos(lon), -sin(lat) * sin(lon), cos(lat))
      arc <- rows$buffer_m[i] / earth_radius_metres
      xyz <- matrix(cos(arc) * radial, 3L, length(angle)) +
        sin(arc) * (outer(north, cos(angle)) + outer(east, sin(angle)))
      sf::st_linestring(180 / pi * cbind(atan2(xyz[2, ], xyz[1, ]),
        atan2(xyz[3, ], sqrt(xyz[1, ]^2 + xyz[2, ]^2))))
    })
    guards <- sf::st_sf(rows, geometry = sf::st_sfc(lines, crs = "OGC:CRS84"))
    return(sf::st_transform(sf::st_wrap_dateline(guards), crs))
  }
  xy <- sf::st_coordinates(points)
  unit_circle <- cbind(cos(angle), sin(angle))
  lines <- lapply(seq_len(nrow(rows)), function(i) {
    radius <- rows$buffer_m[i] / spec$metres_per_unit
    sf::st_linestring(sweep(unit_circle * radius, 2L, xy[i, ], "+"))
  })
  sf::st_sf(rows, geometry = sf::st_sfc(lines, crs = crs))
}
