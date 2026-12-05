#' Clip features to a polygon, not to its bounding box
#'
#' `sf::st_crop()` clips to the bounding box of its second argument, so on an irregular area it
#' keeps the features in the corners of the box, outside the area itself. This clips to the
#' polygon. It keeps `x`'s columns, its geometry column and CRS, and its geometry dimension:
#' polygons stay polygons, lines stay lines and points stay points. Where a feature only touches
#' the polygon's edge, the intersection is of lower dimension (a line or a point where a polygon
#' was), and it is dropped.
#'
#' Invalid polygons in `polygon` are repaired first, because GEOS cannot intersect them, and so
#' are invalid features of `x`. A `SpatVector` is clipped with [terra::crop()], which clips to the
#' polygon (unlike `sf::st_crop()`), and an `sf` object with [sf::st_intersection()], spherically
#' when it is in geographic coordinates and `sf::sf_use_s2()` is `TRUE`.
#'
#' @param x `sf` or `SpatVector` features of one geometry dimension.
#' @param polygon `sf`, `sfc` or `SpatVector` polygon(s), in any CRS; they are transformed to
#'   `x`'s and dissolved.
#'
#' @returns `x` clipped to `polygon`, of `x`'s class.
#'
#' @export
#' @examples
#' ## a U-shaped area: a 3 x 3 square with a 1-wide notch cut down from its top edge
#' box <- function(x0, y0, x1, y1) {
#'   sf::st_polygon(list(rbind(c(x0, y0), c(x1, y0), c(x1, y1), c(x0, y1), c(x0, y0))))
#' }
#' area <- sf::st_sfc(sf::st_difference(box(0, 0, 3, 3), box(1, 1, 2, 3)), crs = 3005)
#' features <- sf::st_sf(
#'   id = 1:2,
#'   geometry = sf::st_sfc(box(0.1, 0.1, 0.9, 0.9), box(1.2, 1.5, 1.8, 2.5), crs = 3005)
#' )
#' nrow(suppressWarnings(sf::st_crop(features, area))) ## 2: the notch is inside the box
#' nrow(clip_to_polygon(features, area)) ## 1
clip_to_polygon <- function(x, polygon) {
  if (inherits(x, "SpatVector")) {
    clip <- if (inherits(polygon, "SpatVector")) polygon else terra::vect(sf::st_as_sf(polygon))
    clip <- terra::project(clip, terra::crs(x))
    clip <- terra::aggregate(repair_geoms(clip))
    return(terra::crop(repair_geoms(x), clip))
  }
  if (!inherits(x, "sf")) {
    stop("clip_to_polygon() needs `x` as an sf or SpatVector object.", call. = FALSE)
  }
  if (inherits(polygon, "SpatVector")) {
    polygon <- sf::st_as_sf(polygon)
  }
  clip <- sf::st_geometry(polygon) |>
    sf::st_transform(sf::st_crs(x)) |>
    sf::st_make_valid() |>
    sf::st_union()
  dims <- unique(stats::na.omit(sf::st_dimension(x)))
  if (length(dims) > 1L) {
    stop("clip_to_polygon() needs `x` of one geometry dimension.", call. = FALSE)
  }
  invalid <- !sf::st_is_valid(x)
  invalid[is.na(invalid)] <- TRUE
  if (any(invalid)) {
    sf::st_geometry(x)[invalid] <- sf::st_make_valid(sf::st_geometry(x)[invalid])
  }
  out <- sf::st_intersection(sf::st_set_agr(x, "constant"), clip)
  if (length(dims) == 1L && nrow(out) > 0L) {
    type <- c("POINT", "LINESTRING", "POLYGON")[[dims + 1L]]
    if (any(sf::st_is(out, "GEOMETRYCOLLECTION"))) {
      out <- suppressWarnings(sf::st_collection_extract(out, type))
    }
    out <- out[sf::st_dimension(out) %in% dims, ]
  }
  out[!sf::st_is_empty(out), ]
}
