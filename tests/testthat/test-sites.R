test_that("coordinates are read in all the usual ways", {
  p <- mp_sites(c(-6.2113, -77.9564))$points
  expect_equal(c(p$lat, p$lon), c(-6.2113, -77.9564))
  expect_equal(mp_sites("-6.2113, -77.9564")$points[1:2], p[1:2])
  expect_equal(mp_sites("(-6.2113; -77.9564)")$points[1:2], p[1:2])
  q <- mp_sites("6\u00b012'40.7\"S, 77\u00b057'23\"W, Station")$points
  expect_equal(q$lat, -6.21131, tolerance = 1e-5)
  expect_equal(q$lon, -77.95639, tolerance = 1e-5)
  expect_equal(q$label, "Station")
  u <- mp_sites("18 south 172800 9312500")$points
  expect_equal(c(u$lat, u$lon), c(-6.2115, -77.9564), tolerance = 1e-4)
  many <- mp_sites("-6.2, -77.9, A\n-6.3, -77.8")$points
  expect_equal(many$label, c("A", ""))
  expect_equal(mp_sites(c(lon = 36.8, lat = -1.28))$points$lat, -1.28)
})

test_that("wrong coordinates are explained", {
  expect_error(mp_sites("hello"), "latitude, longitude")
  expect_error(mp_sites(c(-100, -6)), "swapped")
  expect_error(mp_sites(c(95, 200)), "decimal degrees")
  expect_error(mp_sites("18S 172800 9312500"), "hemisphere")
  expect_error(mp_sites(data.frame(a = 1, b = 2)), "lat")
  expect_error(mp_sites(data.frame(lat = NA, lon = 2)), "empty")
})

test_that("files are read", {
  f <- tempfile(fileext = ".csv")
  writeLines(c("nombre;latitud;longitud", "Campo \u00d1;-6,2;-77,9"), f, useBytes = TRUE)
  p <- mp_sites(f)$points
  expect_equal(c(p$lat, p$lon), c(-6.2, -77.9))
  g <- tempfile(fileext = ".geojson")
  sf::st_write(sf::st_sf(name = "Plot", geometry = sf::st_sfc(fake_square(-78, -6.5, 0.01), crs = 4326)), g, quiet = TRUE)
  s <- mp_sites(g)
  expect_length(s$shape, 1)
  expect_equal(s$points$label, "Plot")
})

test_that("countries at both sides of the 180 degrees meridian stay in one piece", {
  two <- sf::st_multipolygon(list(unclass(fake_square(178, -18, 1)), unclass(fake_square(-179.5, -17, 1))))
  z <- sf::st_sf(name = "Island", geometry = sf::st_sfc(two, crs = 4326))
  b <- sf::st_bbox(mp_turn(z, 179)); expect_equal(unname(b[c(1, 3)]), c(178, 181.5))
  b <- sf::st_bbox(mp_turn(z, -179)); expect_equal(unname(b[c(1, 3)]), c(-182, -178.5))
  expect_equal(mp_turn_lon(c(179, -179), 179), c(179, 181))
  expect_identical(mp_turn(fake_layer(2, 1, "a"), -78), fake_layer(2, 1, "a"))
})

test_that("units without a name are left without text", {
  z <- mp_unnamed(data.frame(name = c("n.a. (88)", "NA", "Unknown", "Luya", "Nama", NA, "n.a.")))
  expect_equal(z$name, c("", "", "", "Luya", "Nama", "", ""))
})
