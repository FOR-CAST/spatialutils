## A U-shaped area in BC Albers: a 3 km square with a 1 km wide notch cut down from its top edge.
## The notch is inside the bounding box but outside the polygon, the case sf::st_crop() gets wrong.
.at <- function(xy) sweep(xy, 2L, c(800000, 1200000), "+")

.box <- function(x0, y0, x1, y1) {
  sf::st_polygon(list(.at(rbind(c(x0, y0), c(x1, y0), c(x1, y1), c(x0, y1), c(x0, y0)))))
}

.area <- function() {
  sf::st_sf(
    name = "an attribute of the area",
    geometry = sf::st_sfc(
      sf::st_difference(.box(0, 0, 3000, 3000), .box(1000, 1000, 2000, 3000)),
      crs = 3005
    )
  )
}

.polys <- function() {
  sf::st_sf(
    lab = c("inside", "notch", "straddle", "wall"),
    geom = sf::st_sfc(
      .box(100, 100, 900, 900), ## whole, inside
      .box(1200, 1500, 1800, 2500), ## in the notch: inside the box, outside the polygon
      .box(2500, 2500, 3500, 3500), ## crosses the outer edge: 500 x 500 inside
      .box(800, 1500, 1200, 1800), ## crosses the notch wall: 200 x 300 inside
      crs = 3005
    )
  )
}

.m2 <- function(x) as.numeric(sf::st_area(x))

test_that("the fixture puts a feature inside the bounding box but outside the polygon", {
  expect_true("notch" %in% suppressWarnings(sf::st_crop(.polys(), .area()))$lab)
})

test_that("polygons are clipped to the polygon, not its bounding box", {
  out <- clip_to_polygon(.polys(), .area())
  expect_identical(out$lab, c("inside", "straddle", "wall"))
  expect_equal(.m2(out), c(800 * 800, 500 * 500, 200 * 300))
})

test_that("the result keeps x's columns, geometry column and CRS, whatever polygon's CRS", {
  out <- clip_to_polygon(.polys(), sf::st_transform(.area(), 26909))
  expect_identical(names(out), c("lab", "geom"))
  expect_identical(attr(out, "sf_column"), "geom")
  expect_true(sf::st_crs(out) == sf::st_crs(3005))
  expect_equal(.m2(out), c(800 * 800, 500 * 500, 200 * 300), tolerance = 1e-6)
  ## an sfc and a SpatVector polygon give the same clip
  expect_identical(clip_to_polygon(.polys(), sf::st_geometry(.area()))$lab, out$lab)
  expect_identical(clip_to_polygon(.polys(), terra::vect(.area()))$lab, out$lab)
})

test_that("a polygon that only touches the edge is dropped, and the result is all polygons", {
  x <- sf::st_sf(
    lab = c("touch", "inside"),
    geometry = sf::st_sfc(.box(-500, 0, 0, 500), .box(100, 100, 200, 200), crs = 3005)
  )
  out <- clip_to_polygon(x, .area())
  expect_identical(out$lab, "inside")
  expect_true(all(sf::st_is(out, c("POLYGON", "MULTIPOLYGON"))))
})

test_that("lines stay lines, clipped to the polygon", {
  line <- function(...) sf::st_linestring(.at(rbind(...)))
  x <- sf::st_sf(
    lab = c("across", "notch", "edge"),
    geometry = sf::st_sfc(
      line(c(-500, 500), c(3500, 500)), ## crosses the base: 3000 m inside
      line(c(1500, 1200), c(1500, 2800)), ## in the notch only
      line(c(-500, 0), c(0, 0), c(0, -500)), ## touches the corner at one point
      crs = 3005
    )
  )
  out <- clip_to_polygon(x, .area())
  expect_identical(out$lab, "across")
  expect_true(all(sf::st_is(out, c("LINESTRING", "MULTILINESTRING"))))
  expect_equal(as.numeric(sf::st_length(out)), 3000)
})

test_that("points outside the polygon but inside its bounding box are dropped", {
  x <- sf::st_sf(
    lab = c("in", "notch"),
    geometry = sf::st_sfc(
      sf::st_point(.at(rbind(c(500, 500)))),
      sf::st_point(.at(rbind(c(1500, 2000)))),
      crs = 3005
    )
  )
  expect_identical(clip_to_polygon(x, .area())$lab, "in")
})

test_that("a SpatVector comes back a SpatVector, clipped to the polygon", {
  out <- clip_to_polygon(terra::vect(.polys()), .area())
  expect_s4_class(out, "SpatVector")
  expect_setequal(out$lab, c("inside", "straddle", "wall"))
  expect_equal(
    sort(terra::expanse(out, transform = FALSE)),
    sort(c(800 * 800, 500 * 500, 200 * 300))
  )
})

test_that("invalid features and an invalid area are repaired before the clip", {
  ## a bow-tie: invalid, with two triangles inside the area
  bow <- sf::st_polygon(list(.at(rbind(
    c(100, 100),
    c(900, 900),
    c(900, 100),
    c(100, 900),
    c(100, 100)
  ))))
  x <- sf::st_sf(lab = "bow", geometry = sf::st_sfc(bow, crs = 3005))
  expect_false(sf::st_is_valid(x))
  out <- clip_to_polygon(x, .area())
  expect_equal(sum(.m2(out)), 2 * 0.5 * 800 * 400)
})

test_that("x of mixed dimension, or of another class, is refused", {
  mixed <- sf::st_sf(
    lab = 1:2,
    geometry = sf::st_sfc(.box(0, 0, 10, 10), sf::st_point(.at(rbind(c(1, 1)))), crs = 3005)
  )
  expect_error(clip_to_polygon(mixed, .area()), "one geometry dimension")
  expect_error(clip_to_polygon(data.frame(a = 1), .area()), "sf or SpatVector")
})
