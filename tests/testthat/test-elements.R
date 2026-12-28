test_that("degrees are written with the letter of each language", {
  expect_equal(mp_degrees(-77.5, "x", 1 / 60), "77\u00b030'W")
  expect_equal(mp_degrees(-77.5, "x", 1 / 60, "es"), "77\u00b030'O")
  expect_equal(mp_degrees(c(-6, 0, 6), "y", 1), c("6\u00b0S", "0\u00b0", "6\u00b0N"))
  expect_equal(mp_degrees(c(180, 190), "x", 10), c("180\u00b0", "170\u00b0W"))
})

test_that("the scale bar is always a round number", {
  expect_equal(mp_round_scale(c(7.9)), 5)
  expect_equal(mp_round_scale(23), 20)
  expect_equal(mp_round_scale(0.13), 0.1)
  p <- list(rect = c(0, 0, 100, 50), ext = c(-78, -77, -6.5, -6))
  km <- mp_round_scale(30 * mp_km_per_mm(p))
  expect_true(km %in% c(1, 2, 5, 10, 20, 50, 100))
  # The length in millimetres is the real distance.
  mm <- km / mp_km_per_mm(p)
  real <- as.numeric(sf::st_distance(sf::st_sfc(sf::st_point(c(-78, -6.25)), crs = 4326), sf::st_sfc(sf::st_point(c(-78 + mm / 100, -6.25)), crs = 4326))) / 1000
  expect_equal(real, km, tolerance = 0.01)
})

test_that("panels keep the shape of the ground", {
  e <- mp_extent(c(10, 59, 12, 61), 100, 80, 0)
  expect_equal((e[2] - e[1]) * cos(mean(e[3:4]) * pi / 180) / (e[4] - e[3]), 100 / 80, tolerance = 1e-3)
  expect_true(e[1] <= 10 && e[2] >= 12 && e[3] <= 59 && e[4] >= 61)
})

test_that("unit names follow the language", {
  expect_equal(mp_unit_label("Luya", "Province"), "Luya Province")
  expect_equal(mp_unit_label("Luya", "Province", "es"), "Provincia de Luya")
  expect_equal(mp_unit_label("Peru", "Country"), "Peru")
  expect_setequal(names(mp_words$en), names(mp_words$es))
  expect_setequal(names(mp_words$en), names(mp_words$pt))
})

test_that("web tiles cover the extent", {
  t <- mp_tile_range(c(-78, -77.9, -6.3, -6.2), 1000, 256, 18, 70)
  expect_lte(nrow(t$grid), 70)
  expect_lte(t$x[1] / t$n * 360 - 180, -78)
  expect_gte((t$x[2] + 1) / t$n * 360 - 180, -77.9)
})

test_that("hill shading is lighter on the slopes that look north west", {
  m <- outer(1:20, 1:20, function(i, j) 100 * (j + i))
  expect_gt(mean(mp_shade(m, c(0, 0.1, 0, 0.1))), mean(mp_shade(-m, c(0, 0.1, 0, 0.1))))
})
