mp_esri <- function(s) paste0("https://services.arcgisonline.com/ArcGIS/rest/services/", s, "/MapServer/tile/{z}/{y}/{x}")

mp_providers <- list(
  satellite   = list(url = mp_esri("World_Imagery"), max = 18, credit = "Imagery: Esri, Maxar, Earthstar Geographics"),
  topographic = list(url = mp_esri("World_Topo_Map"), max = 18, credit = "Base map: Esri World Topographic Map"),
  relief      = list(url = mp_esri("World_Shaded_Relief"), max = 13, credit = "Relief: Esri World Shaded Relief"),
  streets     = list(url = mp_esri("World_Street_Map"), max = 18, credit = "Base map: Esri World Street Map"),
  ocean       = list(url = mp_esri("Ocean/World_Ocean_Base"), max = 10, credit = "Base map: Esri World Ocean Base"),
  gray        = list(url = mp_esri("Canvas/World_Light_Gray_Base"), max = 16, credit = "Base map: Esri Light Gray Canvas"))

mp_nd <- function(x) (x[[1]] - x[[2]]) / (x[[1]] + x[[2]])

mp_index <- list(
  ndvi  = list(b = c("nir", "red"), f = mp_nd, lim = c(0, 0.9), pal = "veg", title = "NDVI"),
  ndre  = list(b = c("nir08", "rededge1"), f = mp_nd, lim = c(0, 0.7), pal = "veg", title = "NDRE"),
  gndvi = list(b = c("nir", "green"), f = mp_nd, lim = c(0, 0.85), pal = "veg", title = "GNDVI"),
  evi   = list(b = c("nir", "red", "blue"), f = function(x) 2.5 * (x[[1]] - x[[2]]) / (x[[1]] + 6 * x[[2]] - 7.5 * x[[3]] + 1), lim = c(0, 0.9), pal = "veg", title = "EVI"),
  savi  = list(b = c("nir", "red"), f = function(x) 1.5 * (x[[1]] - x[[2]]) / (x[[1]] + x[[2]] + 0.5), lim = c(0, 0.8), pal = "veg", title = "SAVI"),
  ndmi  = list(b = c("nir08", "swir16"), f = mp_nd, lim = c(-0.3, 0.6), pal = "wet", title = "NDMI"),
  ndwi  = list(b = c("green", "nir"), f = mp_nd, lim = c(-0.8, 0.5), pal = "wet", title = "NDWI"),
  sentinel    = list(b = c("red", "green", "blue"), lim = c(0.01, 0.22)),
  agriculture = list(b = c("swir16", "nir", "blue"), lim = c(0.02, 0.40)),
  infrared    = list(b = c("nir", "red", "green"), lim = c(0.02, 0.40)))

mp_ramps <- list(
  veg = c("#A50026", "#D73027", "#F46D43", "#FDAE61", "#FEE08B", "#D9EF8B", "#A6D96A", "#66BD63", "#1A9850", "#006837"),
  wet = c("#8C510A", "#BF812D", "#DFC27D", "#F6E8C3", "#C7EAE5", "#80CDC1", "#35978F", "#01665E"),
  elevation = c("#1B6B3A", "#5E9E4A", "#B7C96B", "#F1E3A0", "#D8A35D", "#A8642F", "#7A3B1E", "#B9A79B", "#FFFFFF"),
  slope = c("#1A9641", "#77C35C", "#C4E687", "#FFFFC0", "#FEC981", "#F07C4A", "#D7191C", "#7B0A12"))

#' Styles, backgrounds and symbols available
#'
#' @param what `"styles"`, `"backgrounds"`, `"north"` or `"frames"`.
#' @return A data frame with the name to use in [maypi()] and a description.
#' @export
#' @examples
#' maypi_catalog("styles")
maypi_catalog <- function(what = c("styles", "backgrounds", "north", "frames")) {
  what <- match.arg(what)
  m <- switch(what,
    styles = c(cascade = "Country, province and district joined with zoom lines, with photos below",
      sites = "Several sites, each one with its photo or its satellite view",
      relief = "Elevation of the study area with the country and the region on the side",
      landcover = "Land cover of the region with the site in a circle and the legend on the side",
      terrain = "Topographic base with the panels and the photos over the map",
      plot = "Close satellite view of the experimental plot",
      inset = "One large map with the country in a corner",
      simple = "One map without extra panels",
      sheet = "Full A4 sheet with title block"),
    backgrounds = c(none = "Plain colours", satellite = "Satellite imagery", topographic = "Topographic map", relief = "Shaded relief",
      ocean = "Ocean floor and land relief", streets = "Streets and places", gray = "Light gray map", elevation = "Elevation with hill shading", slope = "Slope in eight classes",
      landcover = "Land cover (ESA WorldCover, 10 m)", sentinel = "Recent natural colour (Sentinel-2)", ndvi = "Vegetation vigour",
      ndre = "Chlorophyll", gndvi = "Chlorophyll and nitrogen", evi = "Vigour in dense crops", savi = "Vigour with visible soil",
      ndmi = "Vegetation moisture", ndwi = "Water and waterlogging", vhi = "Drought (NOAA, 4 km)",
      agriculture = "False colour for agriculture", infrared = "Colour infrared"),
    north = c(arrow = "Arrow", rose = "Compass rose", cross = "Cross with N-S-E-W", circle = "Circle", chakana = "Andean cross"),
    frames = c(simple = "One line", double = "Two lines", zebra = "Black and white segments", antique = "Three lines with corners", corners = "Only the corners"))
  data.frame(name = names(m), description = unname(m))
}

mp_size <- function(ext, px) {
  k <- cos(mean(ext[3:4]) * pi / 180)
  c(px, max(20L, round(px * (ext[4] - ext[3]) / ((ext[2] - ext[1]) * k))))
}

mp_merc <- function(lat) log(tan(pi / 4 + pmin(pmax(lat, -85), 85) * pi / 360))

# Web map tiles that cover an extent.
mp_tile_range <- function(ext, px, tile, zmax, most) {
  z <- min(zmax, max(1, ceiling(log2(360 * px / (tile * (ext[2] - ext[1]))) - 0.25)))
  repeat {
    n <- 2^z
    x <- floor((c(ext[1], ext[2] - 1e-9) + 180) / 360 * n)
    y <- pmin(pmax(floor((1 - mp_merc(c(ext[4], ext[3])) / pi) / 2 * n), 0), n - 1)
    if ((diff(x) + 1) * (diff(y) + 1) <= most || z <= 1) break
    z <- z - 1
  }
  list(z = z, n = n, x = x, y = y, grid = expand.grid(x = x[1]:x[2], y = y[1]:y[2]))
}

# Tiles only need their rows moved to go from Mercator to degrees.
mp_no_tile <- "f27d9de7f80c13501f470595e327aa6d"
mp_tiles <- function(ext, type, px = 1200) {
  p <- mp_providers[[type]]
  zmax <- p$max
  repeat {
    t <- mp_tile_range(ext, px, 256, zmax, 70)
    g <- t$grid
    fill <- function(x, y) sub("{x}", x, sub("{y}", y, sub("{z}", t$z, p$url, fixed = TRUE), fixed = TRUE), fixed = TRUE)
    f <- mp_get_many(mapply(fill, g$x %% t$n, g$y), sprintf("%s_%d_%d_%d.tile", type, t$z, g$x %% t$n, g$y))
    if (all(is.na(f))) mp_stop("the image server did not answer")
    # Esri answers with a gray notice where it has no image that close.
    if (t$z <= 10 || !any(tools::md5sum(f[!is.na(f)]) == mp_no_tile)) break
    zmax <- t$z - 1
  }
  im <- array(1, c((diff(t$y) + 1) * 256, (diff(t$x) + 1) * 256, 3))
  for (i in seq_along(f)) if (!is.na(f[i])) {
    a <- tryCatch(mp_read_image(f[i]), error = function(e) NULL)
    if (is.null(a) || !all(dim(a)[1:2] == 256)) next
    im[(g$y[i] - t$y[1]) * 256 + 1:256, (g$x[i] - t$x[1]) * 256 + 1:256, ] <- a[, , 1:3]
  }
  d <- mp_size(ext, px)
  lat <- ext[4] - (seq_len(d[2]) - 0.5) / d[2] * (ext[4] - ext[3])
  lon <- ext[1] + (seq_len(d[1]) - 0.5) / d[1] * (ext[2] - ext[1])
  mp_bilinear(im, ((1 - mp_merc(lat) / pi) / 2 * t$n - t$y[1]) * 256 + 0.5, ((lon + 180) / 360 * t$n - t$x[1]) * 256 + 0.5)
}

mp_bilinear <- function(im, r, k) {
  H <- dim(im)[1]; W <- dim(im)[2]
  r <- pmin(pmax(r, 1), H); k <- pmin(pmax(k, 1), W)
  r0 <- pmin(floor(r), H - 1); k0 <- pmin(floor(k), W - 1); a <- r - r0; b <- rep(k - k0, each = length(r))
  out <- array(0, c(length(r), length(k), dim(im)[3]))
  for (i in seq_len(dim(im)[3])) {
    m <- im[, , i]
    out[, , i] <- ((1 - a) * m[r0, k0] + a * m[r0 + 1, k0]) * (1 - b) + ((1 - a) * m[r0, k0 + 1] + a * m[r0 + 1, k0 + 1]) * b
  }
  out
}

mp_read_image <- function(f) {
  a <- if (readBin(f, "raw", 1) == as.raw(0x89)) png::readPNG(f) else jpeg::readJPEG(f)
  if (length(dim(a)) == 2L) a <- array(a, c(dim(a), 3L))
  if (dim(a)[3] == 2L) a <- array(a[, , 1], c(dim(a)[1:2], 3L))
  a
}

mp_grid <- function(ext, px) {
  d <- mp_size(ext, px)
  terra::rast(nrows = d[2], ncols = d[1], xmin = ext[1], xmax = ext[2], ymin = ext[3], ymax = ext[4], crs = "EPSG:4326")
}

mp_matrix <- function(r) matrix(terra::values(r), nrow = terra::nrow(r), byrow = TRUE)

# Elevation from the open Terrain Tiles.
mp_dem <- function(ext, px = 1200) {
  # Areas at both sides of the 180 degrees meridian are read in two parts.
  if (ext[1] < -180 || ext[2] > 180) {
    k <- if (ext[2] > 180) c(ext[1], 180, -180, ext[2] - 360) else c(ext[1] + 360, 180, -180, ext[2])
    if (k[1] >= 180) k[1:2] <- NA; if (k[4] <= -180) k[3:4] <- NA
    r <- lapply(list(c(k[1:2], if (ext[2] > 180) 0 else -360), c(k[3:4], if (ext[2] > 180) 360 else 0)), function(q) if (!anyNA(q)) {
      e <- c(q[1:2], ext[3:4]); z <- mp_dem(e, max(50, round(px * (e[2] - e[1]) / (ext[2] - ext[1])))); terra::ext(z) <- terra::ext(e[1] + q[3], e[2] + q[3], e[3], e[4])
      terra::resample(z, mp_grid(ext, px), method = "bilinear") })
    r <- r[lengths(r) > 0]; return(if (length(r) == 2L) terra::cover(r[[1]], r[[2]]) else r[[1]])
  }
  t <- mp_tile_range(ext, px, 512, 14, 30)
  g <- t$grid[t$grid$x >= 0 & t$grid$x < t$n, ]
  f <- mp_get_many(sprintf("https://s3.amazonaws.com/elevation-tiles-prod/geotiff/%d/%d/%d.tif", t$z, g$x, g$y), sprintf("dem_%d_%d_%d.tif", t$z, g$x, g$y))
  f <- f[!is.na(f)]
  if (!length(f)) mp_stop("the elevation server did not answer")
  r <- if (length(f) == 1L) terra::rast(f) else terra::vrt(f)
  terra::project(r, mp_grid(ext, px), method = "bilinear")
}

# Light from the north west over the terrain.
mp_shade <- function(m, ext, z = 1) {
  h <- nrow(m); w <- ncol(m)
  x <- z * (m[, c(2:w, w)] - m[, c(1, 1:(w - 1))]) / (2 * (ext[2] - ext[1]) / w * 111320 * cos(mean(ext[3:4]) * pi / 180))
  y <- z * (m[c(1, 1:(h - 1)), ] - m[c(2:h, h), ]) / (2 * (ext[4] - ext[3]) / h * 110540)
  (0.5 * x - 0.5 * y + sqrt(0.5)) / sqrt(1 + x^2 + y^2)
}

mp_colorize <- function(m, cols, lim) {
  i <- 1 + round((pmin(pmax(m, lim[1]), lim[2]) - lim[1]) / diff(lim) * 255)
  rgb <- grDevices::col2rgb(grDevices::colorRampPalette(cols)(256)) / 255
  a <- array(1, c(dim(m), 4))
  for (k in 1:3) a[, , k] <- rgb[k, ][i]
  a[, , 4] <- ifelse(is.na(m), 0, 1)
  a[is.na(a)] <- 1
  a
}

mp_paint <- function(i, cols) {
  rgb <- grDevices::col2rgb(cols) / 255
  a <- array(1, c(dim(i), 3))
  for (k in 1:3) a[, , k] <- rgb[k, ][i]
  a[is.na(a)] <- 1
  a
}

mp_blend <- function(a, shade, strength = 0.55) {
  shade[is.na(shade)] <- stats::median(shade, na.rm = TRUE)
  f <- 1 - strength + strength * pmin(pmax(shade, 0), 1) / max(0.3, stats::quantile(shade, 0.9))
  for (k in 1:3) a[, , k] <- pmin(1, a[, , k] * f)
  a
}

# Read only the window that is needed from cloud files.
mp_warp <- function(urls, ext, px, method = "near") {
  d <- mp_size(ext, px)
  out <- tempfile("maypi_", fileext = ".tif")
  num <- function(v) format(v, digits = 12, trim = TRUE, scientific = FALSE)
  suppressWarnings(sf::gdal_utils("warp", paste0("/vsicurl/", urls), out, quiet = TRUE,
    options = c("-t_srs", "EPSG:4326", "-te", num(ext[1]), num(ext[3]), num(ext[2]), num(ext[4]), "-ts", d[1], d[2], "-r", method,
                "-overwrite", "-multi", "-wo", "NUM_THREADS=ALL_CPUS"),
    config_options = c(GDAL_DISABLE_READDIR_ON_OPEN = "EMPTY_DIR", GDAL_HTTP_TIMEOUT = "30", GDAL_HTTP_MULTIPLEX = "YES", VSI_CACHE = "TRUE")))
  if (!file.exists(out)) mp_stop("the image could not be read")
  terra::rast(out)
}

mp_landcover <- function(ext, px = 1200) {
  keep <- file.path(maypi_cache(), paste0("cover_", px, "_", paste(round(ext, 5), collapse = "_"), ".rds"))
  if (file.exists(keep)) return(readRDS(keep))
  g <- expand.grid(lo = seq(floor(ext[1] / 3) * 3, ext[2] - 1e-9, 3), la = seq(floor(ext[3] / 3) * 3, ext[4] - 1e-9, 3))
  if (nrow(g) > 36) mp_stop("the area is too large for land cover, use `background = \"elevation\"`")
  id <- sprintf("%s%02d%s%03d", ifelse(g$la < 0, "S", "N"), as.integer(abs(g$la)), ifelse(g$lo < 0, "W", "E"), as.integer(abs(g$lo)))
  u <- sprintf("https://esa-worldcover.s3.eu-central-1.amazonaws.com/v200/2021/map/ESA_WorldCover_10m_2021_v200_%s_Map.tif", id)
  ok <- mp_exists(u)
  if (!any(ok)) mp_stop("there is no land cover for this area")
  m <- mp_matrix(mp_warp(u[ok], ext, px))
  saveRDS(m, keep)
  m
}

mp_exists <- function(u) {
  pool <- curl::new_pool()
  ok <- rep(FALSE, length(u))
  lapply(seq_along(u), function(j) {
    h <- mp_handle(30)
    curl::handle_setopt(h, nobody = TRUE)
    curl::curl_fetch_multi(u[j], done = function(r) ok[j] <<- r$status_code == 200, fail = function(e) NULL, pool = pool, handle = h)
  })
  curl::multi_run(pool = pool)
  ok
}

mp_sentinel <- function(ext, type, px = 1000, dates = NULL, cloud = 20) {
  ix <- mp_index[[type]]
  if (ext[2] - ext[1] > 2 || ext[4] - ext[3] > 2) mp_stop("the area is too large for Sentinel-2, choose a smaller one (up to 2 degrees)")
  dates <- format(as.Date(dates %||% c(Sys.Date() - 365, Sys.Date())))
  body <- jsonlite::toJSON(list(collections = list("sentinel-2-l2a"), bbox = unname(ext[c(1, 3, 2, 4)]), limit = 100,
    datetime = paste0(dates[1], "T00:00:00Z/", dates[2], "T23:59:59Z"), query = list(`eo:cloud_cover` = list(lt = cloud)),
    sortby = list(list(field = "properties.eo:cloud_cover", direction = "asc"))), auto_unbox = TRUE, digits = 8)
  s <- mp_json("https://earth-search.aws.element84.com/v1/search", as.character(body))$features
  if (!length(s)) mp_stop("there is no clear Sentinel-2 image in those dates")
  s <- s[!duplicated(vapply(s, function(f) f$properties$`grid:code` %||% substr(f$id, 5, 9), ""))]
  s <- rev(s[seq_len(min(length(s), 6L))])
  href <- function(b) vapply(s, function(f) f$assets[[b]]$href, "")
  fixed <- all(vapply(s, function(f) isTRUE(f$properties$`earthsearch:boa_offset_applied`), NA))
  x <- lapply(ix$b, function(b) {
    m <- mp_matrix(mp_warp(href(b), ext, px, "bilinear"))
    m[m <= 0] <- NA
    (m - if (fixed) 0 else 1000) / 10000
  })
  day <- range(substr(vapply(s, function(f) f$properties$datetime, ""), 1, 10))
  credit <- paste0("Copernicus Sentinel-2 L2A, ", paste(unique(day), collapse = " to "))
  if (is.null(ix$f)) {
    a <- array(1, c(dim(x[[1]]), 4))
    for (k in 1:3) a[, , k] <- pmin(pmax((x[[k]] - ix$lim[1]) / diff(ix$lim), 0), 1)^0.8
    a[, , 4] <- ifelse(is.na(x[[1]]), 0, 1)
    a[is.na(a)] <- 1
    return(list(img = a, legend = NULL, credit = credit))
  }
  v <- ix$f(x)
  scl <- tryCatch(mp_matrix(mp_warp(href("scl"), ext, px)), error = function(e) NULL)
  if (!is.null(scl)) v[scl %in% c(3, 8, 9, 10)] <- NA
  cols <- mp_ramps[[ix$pal]]
  list(img = mp_colorize(v, cols, ix$lim), legend = list(kind = "ramp", title = ix$title, cols = cols, lo = ix$lim[1], hi = ix$lim[2]), credit = credit)
}

mp_vhi <- function(ext, px = 800) {
  base <- "https://www.star.nesdis.noaa.gov/data/pub0018/VHPdata4users/data/Blended_VH_4km/geo_TIFF/"
  page <- rawToChar(curl::curl_fetch_memory(base, handle = mp_handle(40))$content)
  f <- regmatches(page, gregexpr("VHP[A-Za-z0-9.]*VH\\.VHI\\.tif", page))[[1]]
  if (!length(f)) mp_stop("NOAA did not answer")
  f <- max(f)
  week <- sub(".*\\.P([0-9]{4})0?([0-9]{2})\\..*", "\\1 week \\2", f)
  m <- mp_matrix(mp_warp(paste0(base, f), ext, px, "bilinear"))
  m[m < 0] <- NA
  list(img = mp_colorize(m, mp_ramps$veg, c(0, 100)), legend = list(kind = "ramp", title = "VHI", cols = mp_ramps$veg, lo = 0, hi = 100),
       credit = paste("NOAA STAR VHI,", week))
}

# One entry point: image, legend and credit for any background.
mp_background <- function(type, ext, px = 1200, lang = "en", dates = NULL, within = NULL, as = "native") {
  if (is.null(type) || type == "none") return(NULL)
  mp_memo(list("bg", type, round(ext, 7), px, lang, dates, if (!is.null(within)) round(mp_bbox(within), 5), as), {
    b <- mp_background_now(type, ext, px, lang, dates, within)
    b$img <- mp_as(b$img, as)
    b
  })
}
mp_background_now <- function(type, ext, px, lang, dates, within) {
  mp_say("Background: ", type)
  if (type %in% names(mp_providers)) return(list(img = mp_tiles(ext, type, px), legend = NULL, credit = mp_providers[[type]]$credit))
  if (type %in% names(mp_index)) return(mp_sentinel(ext, type, min(px, 1200), dates))
  if (type == "vhi") return(mp_vhi(ext, px))
  if (type == "landcover") {
    m <- mp_landcover(ext, px)
    m[is.na(m) | m == 0] <- 80
    i <- matrix(match(m, mp_classes$value), nrow(m))
    keep <- which(tabulate(i, nrow(mp_classes)) / length(i) >= 0.004)
    return(list(img = mp_paint(i, mp_classes$col), credit = "Land cover: ESA WorldCover 2021",
                legend = list(kind = "classes", title = mp_t("landcover", lang), labels = mp_classes[[lang]][keep], cols = mp_classes$col[keep])))
  }
  if (!type %in% c("elevation", "slope")) mp_stop("`background` must be one of: ", paste(maypi_catalog("backgrounds")$name, collapse = ", "), ".")
  dem <- mp_dem(ext, px)
  m <- mp_matrix(dem)
  credit <- "Elevation: Terrain Tiles (AWS, Mapzen)"
  if (type == "slope") {
    s <- 100 * tan(mp_matrix(terra::terrain(dem, "slope", unit = "radians")))
    i <- matrix(findInterval(s, c(0, 2, 4, 8, 15, 25, 50, 75, Inf), all.inside = TRUE), nrow(s))
    i[is.na(s)] <- NA
    return(list(img = mp_blend(mp_paint(i, mp_ramps$slope), mp_shade(m, ext), 0.35), credit = credit,
                legend = list(kind = "classes", title = mp_t("slope", lang), cols = mp_ramps$slope,
                              labels = c("0-2", "2-4", "4-8", "8-15", "15-25", "25-50", "50-75", "> 75"))))
  }
  v <- m
  if (!is.null(within)) v[is.na(mp_matrix(terra::rasterize(terra::vect(within), mp_grid(ext, px))))] <- NA
  v <- v[!is.na(v) & v > 0]
  if (length(v) < 10) v <- m[!is.na(m)]
  lim <- unname(stats::quantile(v, c(0.002, 0.998)))
  if (diff(lim) < 1) lim <- lim + c(-1, 1)
  a <- mp_blend(mp_colorize(m, mp_ramps$elevation, lim), mp_shade(m, ext, if (diff(ext[1:2]) > 3) 4 else 1.6))
  sea <- !is.na(m) & m <= 0 & lim[1] >= 0
  if (mean(sea) > 0.002) for (k in 1:3) { z <- a[, , k]; z[sea] <- c(0.80, 0.90, 0.96)[k]; a[, , k] <- z }
  list(img = a, credit = credit, legend = list(kind = "ramp", title = mp_t("elevation", lang), cols = mp_ramps$elevation, lo = round(lim[1]), hi = round(lim[2])))
}

# Main rivers of the world (Natural Earth), for regions and countries.
mp_big_rivers <- function(ext, scale) {
  n <- sprintf("ne_%dm_rivers_lake_centerlines", scale)
  f <- mp_get(sprintf("https://naciscdn.org/naturalearth/%dm/physical/%s.zip", scale, n), paste0(n, ".zip"))
  g <- sf::st_geometry(sf::st_transform(sf::st_read(paste0("/vsizip/", f, "/", n, ".shp"), quiet = TRUE), 4326))
  box <- sf::st_as_sfc(sf::st_bbox(c(xmin = unname(ext[1]), ymin = unname(ext[3]), xmax = unname(ext[2]), ymax = unname(ext[4])), crs = 4326))
  mp_planar(structure(g[lengths(sf::st_intersects(g, box)) > 0], credit = "Rivers: Natural Earth"))
}

# Rivers and roads from OpenStreetMap.
mp_osm <- function(ext, what = c("rivers", "roads")) {
  what <- match.arg(what)
  wide <- max(ext[2] - ext[1], ext[4] - ext[3])
  if (what == "rivers" && wide > 2.5) return(mp_big_rivers(ext, if (wide > 25) 50 else 10))
  if (wide > 2.5) mp_stop("the area is too large for OpenStreetMap roads")
  kind <- if (what == "rivers") c("waterway", if (wide > 0.6) "river" else "river|stream") else
    c("highway", if (wide > 1) "motorway|trunk|primary" else if (wide > 0.25) "motorway|trunk|primary|secondary|tertiary" else
      "motorway|trunk|primary|secondary|tertiary|unclassified|residential|track")
  key <- file.path(maypi_cache(), paste0("osm_", what, "_", paste(round(ext, 4), collapse = "_"), ".rds"))
  if (file.exists(key)) return(readRDS(key))
  q <- sprintf("[out:json][timeout:40];way[\"%s\"~\"^(%s)$\"](%.5f,%.5f,%.5f,%.5f);out geom 6000;", kind[1], kind[2], ext[3], ext[1], ext[4], ext[2])
  j <- NULL
  for (srv in c("https://overpass-api.de/api/interpreter", "https://overpass.kumi.systems/api/interpreter")) {
    j <- tryCatch(mp_json(srv, paste0("data=", curl::curl_escape(q)), 45), error = function(e) NULL)
    if (!is.null(j)) break
  }
  if (is.null(j)) mp_stop("OpenStreetMap did not answer")
  l <- lapply(j$elements, function(e) if (length(e$geometry) > 1) sf::st_linestring(t(vapply(e$geometry, function(p) c(p$lon, p$lat), c(0, 0)))))
  g <- sf::st_sfc(l[!vapply(l, is.null, NA)], crs = 4326)
  saveRDS(g, key)
  g
}
