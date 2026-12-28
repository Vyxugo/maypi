test_that("every style draws a figure", {
  for (s in c("cascade", "relief", "landcover", "terrain", "plot", "inset", "simple", "sheet", "sites")) {
    m <- suppressWarnings(fake_map(style = s, name = "Station"))
    f <- tempfile(fileext = ".png")
    maypi_save(m, f, dpi = 60)
    expect_gt(file.size(f), 5000)
    k <- maypi_pieces(m)
    # The simple style is a single map, without the map of the country.
    expect_true(all(c("main", if (s != "simple") "country", "north", "scale", "legend") %in% k$piece), info = s)
    expect_true(all(k$width > 0 & k$height > 0), info = s)
  }
})

test_that("the figure has the exact size", {
  m <- fake_map(name = "Station")
  f <- tempfile(fileext = ".png")
  maypi_save(m, f, width = 85, dpi = 300)
  d <- dim(png::readPNG(f))
  expect_equal(d[2], 85 / 25.4 * 300, tolerance = 0.002)
  for (e in c("tiff", "jpg", "pdf", "svg")) {
    f <- tempfile(fileext = paste0(".", e)); maypi_save(m, f, dpi = 60)
    expect_gt(file.size(f), 1000)
  }
  expect_error(maypi_save(m, "figure.docx"), "must end in")
})

test_that("pieces can be moved, resized, rewritten and removed", {
  testthat::local_mocked_bindings(maypi_boundaries = function(...) stop("offline"))
  m <- fake_map(name = "Station"); a <- maypi_pieces(m)
  at <- function(k, id) k[k$piece == id, ]
  b <- maypi_pieces(maypi_edit(m, "north", dx = -10, dy = -5))
  expect_equal(at(b, "north")$x, at(a, "north")$x - 10, tolerance = 0.02)
  expect_equal(at(b, "north")$y, at(a, "north")$y - 5, tolerance = 0.02)
  expect_equal(at(b, "legend"), at(a, "legend"), ignore_attr = TRUE)
  n <- maypi_edit(m, "legend", w = 1.5)
  expect_equal(at(maypi_pieces(n), "legend")$width, 1.5 * at(a, "legend")$width, tolerance = 0.01)
  expect_equal(at(maypi_pieces(n), "legend")$height, 1.5 * at(a, "legend")$height, tolerance = 0.01)
  expect_false("legend" %in% maypi_pieces(maypi_edit(m, "legend", hide = TRUE))$piece)
  w <- maypi_edit(m, "site1", text = "Field"); expect_equal(unname(w$options$words["Station"]), "Field")
  expect_false("site1" %in% maypi_pieces(maypi_edit(m, "site1", text = ""))$piece)
  expect_error(maypi_edit(m, "nothing", dx = 1), "There is no piece")
  expect_equal(update(m, north = "chakana")$options$north, "chakana")
})

test_that("photos, texts and several sites work", {
  f <- tempfile(fileext = ".png"); png::writePNG(array(runif(300 * 200 * 3), c(200, 300, 3)), f)
  m <- suppressWarnings(fake_map(style = "cascade", photos = c(f, f), texts = data.frame(text = "Note", x = 20, y = 60)))
  expect_true(all(c("photo1", "photo2", "text1") %in% maypi_pieces(m)$piece))
  s <- fake_map(data.frame(lat = c(-6.5, -6.6), lon = c(-78, -77.4), name = c("A", "B"), group = c("x", "y")), photos = f)
  expect_true(all(c("site1", "site2", "photo1") %in% maypi_pieces(s)$piece))
  expect_length(s$data$groups, 2)
  expect_error(fake_map(photos = "none.jpg"), "Photo not found")
})

test_that("the caption and the code describe the map", {
  m <- fake_map(name = "Station", lang = "es")
  expect_match(maypi_caption(m, 2), "^Figura 2\\. Ubicaci\u00f3n")
  expect_match(maypi_caption(m), "Station")
  expect_equal(mp_credit("Boundaries: GADM 4.1", "es"), "L\u00edmites: GADM 4.1")
  expect_equal(mp_credit("Rivers: OpenStreetMap contributors", "pt"), "Rios: colaboradores do OpenStreetMap")
  expect_match(mp_code(list(site = c(-6, -78), style = "simple", rivers = FALSE)), "style = \"simple\"")
  expect_false(grepl("rivers", mp_code(list(site = c(-6, -78), rivers = FALSE))))
})

test_that("wrong options are explained", {
  expect_error(maypi_options(north = "up"), "must be one of")
  expect_error(maypi_options(colors = c(zone = "red")), "must have names")
  expect_error(maypi_options(zoom = 0), "positive")
  expect_error(maypi_options(texts = data.frame(a = 1)), "texts")
})

test_that("a site in the middle of the sea is explained", {
  expect_error(fake_map(c(14.4, -44.3)), "in the sea")
})

test_that("layers are exported for a geographic information system", {
  m <- fake_map(name = "Station"); f <- tempfile(fileext = ".gpkg"); maypi_save(m, f)
  expect_true(all(c("country", "region", "province", "district", "sites") %in% sf::st_layers(f)$name))
})

# Two study sites in different provinces, with a photo that takes no download.
fake_photo <- function() { f <- tempfile(fileext = ".png"); png::writePNG(array(runif(60 * 90 * 3), c(60, 90, 3)), f); f }
two_sites <- function() data.frame(lat = c(-6.5, -6.7), lon = c(-78.1, -77.1), name = c("Lamud", "Molinopampa"))

test_that("every site keeps its own photos", {
  f <- c(fake_photo(), fake_photo(), fake_photo())
  m <- fake_map(two_sites(), style = "sites", photos = list(Lamud = f[1:2], Molinopampa = f[3]))
  expect_equal(m$options$photo_site, c(1L, 1L, 2L))
  k <- maypi_pieces(m); expect_true(all(c("photo1", "photo2", "photo3", "site1", "site2") %in% k$piece))
  # No photo is on top of another one, and all are inside the figure.
  p <- k[grepl("^photo", k$piece), ]
  for (i in 1:2) for (j in (i + 1):3) expect_false(p$x[i] < p$x[j] + p$width[j] - 0.1 && p$x[j] < p$x[i] + p$width[i] - 0.1 && p$y[i] < p$y[j] + p$height[j] - 0.1 && p$y[j] < p$y[i] + p$height[i] - 0.1)
  expect_true(all(p$x >= -0.1 & p$x + p$width <= m$width + 0.1))
  # The same photos can be written in other ways.
  expect_equal(fake_map(two_sites(), style = "sites", photos = stats::setNames(f, c("Lamud", "Lamud", "Molinopampa")))$options$photo_site, c(1L, 1L, 2L))
  expect_equal(fake_map(cbind(two_sites(), photo = f[1:2]), style = "sites")$options$photo_site, 1:2)
  expect_error(fake_map(two_sites(), style = "sites", photos = c(Leymebamba = f[1])), "no site")
})

test_that("free images are placed where they are asked", {
  f <- fake_photo()
  m <- fake_map(name = "Station", images = data.frame(file = f, x = 12, y = 20, width = 30)); k <- maypi_pieces(m); k <- k[k$piece == "image1", ]
  expect_equal(c(k$x, k$y, k$width), c(12, 20, 30), tolerance = 0.02)
  expect_error(fake_map(images = data.frame(file = f, x = 1)), "images")
})

test_that("the view of the main map moves without moving its frame", {
  a <- fake_map(name = "Station"); b <- update(a, shift = c(0.1, 0)); at <- function(m, id) { k <- maypi_pieces(m); unlist(k[k$piece == id, c("x", "y", "width", "height")]) }
  expect_equal(at(a, "main"), at(b, "main"), tolerance = 0.01)
  expect_lt(at(b, "site1")[["x"]], at(a, "site1")[["x"]])
})

test_that("the caption names the sites and where they are", {
  k <- maypi_caption(fake_map(two_sites(), style = "sites", lang = "es", photos = rep(fake_photo(), 2)))
  expect_match(k, "Lamud"); expect_match(k, "Molinopampa"); expect_match(k, "sitios de estudio")
})

test_that("several maps are saved together", {
  m <- fake_map(name = "Station"); f <- tempfile(fileext = ".pdf"); maypi_save(list(m, m), f, dpi = 60)
  g <- tempfile(fileext = ".pdf"); maypi_save(m, g, dpi = 60); expect_gt(file.size(f), file.size(g))
  f <- tempfile(fileext = ".zip"); mp_save_all(list(m, m), f, "png", dpi = 60)
  expect_equal(nrow(zip::zip_list(f)), 2)
})

test_that("a background with holes is never drawn", {
  old <- maypi_cache(); on.exit(maypi_cache(old)); d <- tempfile(); dir.create(d); maypi_cache(d); n <- 0
  testthat::local_mocked_bindings(Sys.sleep = function(...) NULL, .package = "base")
  testthat::local_mocked_bindings(mp_download = function(urls, dest) { n <<- n + 1; k <- if (n < 3) c(200L, NA)[seq_along(urls)] else 200L; if (n == 2) k <- NA_integer_; for (i in which(k %in% 200L)) writeLines("x", dest[i]); k })
  expect_equal(basename(mp_get_many(c("https://a.org/1", "https://a.org/2"), c("one", "two"))), c("one", "two")); expect_equal(n, 3)
  testthat::local_mocked_bindings(mp_download = function(urls, dest) rep(NA_integer_, length(urls)))
  expect_error(mp_get_many("https://a.org/3", "three"), "No connection")
  # What does not exist in the server is only left out.
  testthat::local_mocked_bindings(mp_download = function(urls, dest) rep(404L, length(urls)))
  expect_equal(mp_get_many("https://a.org/4", "four"), NA_character_)
})

test_that("photos, close views and small maps have three shapes", {
  f <- fake_photo(); m <- fake_map(two_sites(), style = "sites", photos = c(f, f)); a <- maypi_pieces(m)
  at <- function(k, id) unlist(k[k$piece == id, c("x", "y", "width", "height")])
  for (s in c("rounded", "round")) for (id in c("photo1", "country")) {
    k <- maypi_edit(m, id, shape = s); g <- tempfile(fileext = ".png"); maypi_save(k, g, dpi = 60); b <- at(maypi_pieces(k), id)
    if (s == "round") { expect_equal(b[["width"]], b[["height"]], tolerance = 0.02); expect_equal(b[["width"]], min(at(a, id)[3:4]), tolerance = 0.02) } else expect_equal(b, at(a, id))
    # The corner of the piece shows what is behind it.
    p <- png::readPNG(g); H <- mp_height(k); x <- round((b[["x"]] + 0.3) / k$width * ncol(p)); y <- round((1 - (b[["y"]] + 0.3 + (H - k$height - k$low)) / H) * nrow(p))
    if (id == "photo1") expect_equal(p[y, x, 1:3], c(1, 1, 1), info = s)
  }
  expect_error(maypi_edit(m, "photo1", shape = "star"), "must be one of"); expect_error(maypi_edit(m, "legend", shape = "round"), "photos, close views")
})

test_that("a map with its own boundaries takes nothing from internet", {
  testthat::local_mocked_bindings(maypi_boundaries = function(...) stop("GADM was used"), mp_get = function(...) stop("internet was used"), .package = "maypi")
  n <- sf::st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)
  m <- maypi(c(35.6, -79.8), name = "Station", style = "simple", background = "none", boundaries = n)
  f <- tempfile(fileext = ".png"); maypi_save(m, f, dpi = 60); expect_gt(file.size(f), 1000)
  expect_match(maypi_caption(m), "in Randolph, United States of America. Map made", fixed = TRUE); expect_false(any(grepl("GADM", m$data$book$credit)))
  # The own first level makes the country when it covers all of it.
  w <- rnaturalearthdata::countries50; w <- sf::st_transform(w[w$iso_a3 == "BOL", "name"], 4326); w <- w[!is.na(w$name), ]
  b <- maypi(c(-17, -65), style = "simple", background = "none", boundaries = list(w))
  expect_equal(as.numeric(sf::st_bbox(b$data$levels[[1]])), as.numeric(sf::st_bbox(w)), tolerance = 1e-6)
})

test_that("a map can be drawn in the basic devices of R", {
  m <- fake_map(name = "Station"); f <- tempfile(fileext = ".pdf")
  grDevices::pdf(f); expect_no_warning(plot(m)); grDevices::dev.off(); expect_gt(file.size(f), 1000)
  g <- maypi_grob(m); expect_s3_class(g, "gTree")
  k <- tempfile(fileext = ".png"); ragg::agg_png(k); expect_no_warning(grid::grid.draw(g)); grDevices::dev.off(); expect_gt(file.size(k), 1000)
  expect_equal(mp_font("Arial", "pdf"), "sans"); expect_equal(mp_font("Helvetica", "pdf"), "Helvetica")
})
