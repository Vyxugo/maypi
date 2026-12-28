# A small country made of squares, so the tests work without internet.
fake_square <- function(x, y, s) sf::st_polygon(list(rbind(c(x, y), c(x + s, y), c(x + s, y + s), c(x, y + s), c(x, y))))
fake_layer <- function(n, s, prefix) {
  g <- expand.grid(i = seq_len(n) - 1, j = seq_len(n) - 1)
  sf::st_sf(name = paste(prefix, seq_len(nrow(g))), geometry = sf::st_sfc(lapply(seq_len(nrow(g)), function(k) fake_square(-79 + g$i[k] * s, -8 + g$j[k] * s, s)), crs = 4326))
}
fake_country <- function() list(fake_layer(2, 1.2, "Region"), fake_layer(4, 0.6, "Province"), fake_layer(8, 0.3, "District"))

# The base boundary comes from GADM: without internet Natural Earth is used.
fake_map <- function(site = c(-6.5, -78), ..., style = "simple", background = "none") {
  testthat::local_mocked_bindings(maypi_boundaries = function(...) stop("offline"), .package = "maypi")
  maypi(site, style = style, background = background, boundaries = fake_country(), ...)
}
