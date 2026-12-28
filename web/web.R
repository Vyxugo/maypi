# maypi inside a web page. R runs in the browser of the visitor (WebAssembly), so
# only what a browser does in another way is changed here: the downloads, the
# source of the boundaries, the images from the cloud and the letters. Everything
# else is the same package.

web <- new.env()
web$credit <- list()
web$own <- asNamespace("maypi")
# `first` is the function of the package.
swap <- function(name, f) {
  environment(f) <- list2env(list(web = web, first = get(name, web$own)), parent = web$own)
  unlockBinding(name, web$own); assign(name, f, web$own); lockBinding(name, web$own)
}

# Downloads ----------------------------------------------------------------

# Address of this page, where the boundaries of Peru are.
web$base <- getOption("maypi.base")
if (is.null(web$base)) web$base <- sub("shinylive/.*$", "", webr::eval_js("self.location.href"))

# Several files. The helper of the page (helper.js) brings them at the same time,
# and without it they come one by one. Status of each one, NA without an answer.
web$files <- function(urls, dest, body = NULL) {
  if (!length(urls)) return(integer())
  js <- "(function(u, f, b, base) {
    var type = b === null ? '' : b[0] === '{' ? 'application/json' : 'application/x-www-form-urlencoded';
    function ask(url, data, kind) { var x = new XMLHttpRequest(); x.open(data === null ? 'GET' : 'POST', url, false); x.responseType = 'arraybuffer'; if (kind) x.setRequestHeader('Content-Type', kind); x.send(data); return x; }
    if (u.length > 1 && b === null && self.maypiHelper !== false) try {
      var x = ask(base + 'maypi-files', JSON.stringify(u), 'application/json');
      if (x.status !== 200 || !x.getResponseHeader('x-maypi')) throw 0;
      var n = new DataView(x.response).getUint32(0), k = JSON.parse(new TextDecoder().decode(new Uint8Array(x.response, 4, n))), at = 4 + n;
      k.forEach(function(z, i) { if (z[0] && z[0] < 400) Module.FS.writeFile(f[i], new Uint8Array(x.response, at, z[1])); at += z[1]; });
      return k.map(function(z) { return z[0]; }).join(' ');
    } catch (e) { self.maypiHelper = false; }
    return u.map(function(url, i) {
      try { var x = ask(url, b, type); if (x.status && x.status < 400) Module.FS.writeFile(f[i], new Uint8Array(x.response)); return x.status; } catch (e) { return 0; }
    }).join(' ');
  })(%s, %s, %s, %s)"
  one <- function(v) if (is.null(v)) "null" else as.character(jsonlite::toJSON(v, auto_unbox = TRUE)); all <- function(v) as.character(jsonlite::toJSON(unname(v)))
  s <- as.integer(strsplit(webr::eval_js(sprintf(js, all(urls), all(dest), one(body), one(web$base))), " ")[[1]])
  ifelse(s == 0L, NA_integer_, s)
}

swap("mp_download", function(urls, dest) web$files(urls, dest))

swap("mp_get", function(url, file = NULL, timeout = 90, missing_ok = FALSE) {
  if (is.null(file)) file <- gsub("[^A-Za-z0-9._-]+", "_", sub("^https?://", "", url))
  if (nchar(file) > 120) file <- substr(file, nchar(file) - 119, nchar(file))
  dest <- file.path(maypi_cache(), file)
  if (file.exists(dest) && file.size(dest) > 0) return(dest)
  s <- web$files(url, dest)
  if (is.na(s)) mp_stop("No connection with ", mp_host(url), ".")
  if (s >= 400) { if (missing_ok && s %in% c(403L, 404L)) return(NULL); mp_stop("The server answered ", s, " for ", mp_host(url), ".") }
  dest
})

swap("mp_json", function(url, body = NULL, timeout = 40) {
  f <- tempfile(); on.exit(unlink(f)); s <- web$files(url, f, body)
  if (is.na(s)) mp_stop("No connection with ", mp_host(url), ".")
  if (s >= 400) mp_stop("The server answered ", s, ".")
  jsonlite::fromJSON(f, simplifyVector = FALSE)
})

# Leaves in a file of limits only what touches a box, and writes it as GeoJSON. The
# browser reads it much faster than R. A TopoJSON has each border only once, so it is
# much smaller: here its borders are joined again.
web$near <- function(f, box = NULL) {
  webr::eval_js(sprintf("(function(f, b) {
    var j = JSON.parse(new TextDecoder().decode(Module.FS.readFile(f)));
    if (j.type === 'Topology') {
      var t = j.transform || { scale: [1, 1], translate: [0, 0] }, sum = !!j.transform, near = function(v) { return Math.round(v * 1e6) / 1e6; };
      var arcs = j.arcs.map(function(a) { var x = 0, y = 0; return a.map(function(p) { if (sum) { x += p[0]; y += p[1]; } else { x = p[0]; y = p[1]; } return [near(x * t.scale[0] + t.translate[0]), near(y * t.scale[1] + t.translate[1])]; }); });
      var ring = function(r) { var o = []; r.forEach(function(i) { var a = i < 0 ? arcs[~i].slice().reverse() : arcs[i]; o = o.concat(o.length ? a.slice(1) : a); }); return o; };
      var poly = function(p) { var o = p.map(ring); return o[0].length < 4 ? null : o.filter(function(r) { return r.length > 3; }); };
      var all = []; Object.keys(j.objects).forEach(function(k) { all = all.concat(j.objects[k].geometries || []); });
      j = { type: 'FeatureCollection', features: all.map(function(g) {
        var c = (g.type === 'Polygon' ? [g.arcs] : g.type === 'MultiPolygon' ? g.arcs : []).map(poly).filter(Boolean);
        return { type: 'Feature', properties: g.properties || {}, geometry: c.length ? { type: 'MultiPolygon', coordinates: c } : null };
      }).filter(function(k) { return k.geometry; }) };
    }
    if (b) j.features = j.features.filter(function(k) {
      var e = [999, 999, -999, -999];
      (function go(c) { if (typeof c[0] === 'number') { e[0] = Math.min(e[0], c[0]); e[1] = Math.min(e[1], c[1]); e[2] = Math.max(e[2], c[0]); e[3] = Math.max(e[3], c[1]); } else c.forEach(go); })(k.geometry ? k.geometry.coordinates : []);
      return e[0] <= b[2] && e[2] >= b[0] && e[1] <= b[3] && e[3] >= b[1];
    });
    j.features.forEach(function(k) { var q = {}; for (var n in k.properties) if (/^shape|^name$/.test(n)) q[n] = k.properties[n]; k.properties = q; });
    Module.FS.writeFile(f, new TextEncoder().encode(JSON.stringify(j))); return j.features.length;
  })(%s, %s)", jsonlite::toJSON(f, auto_unbox = TRUE), if (is.null(box)) "null" else jsonlite::toJSON(unname(box))))
}

# Boundaries ---------------------------------------------------------------

# GADM does not let a web page read its files. Peru comes from its official
# limits (IGN and OCHA) and the other countries from geoBoundaries.
web$types <- list(
  ARG = c("Province", "Department"), BOL = c("Department", "Province", "Municipality"), BRA = c("State", "Municipality"), CHL = c("Region", "Province", "Commune"),
  COL = c("Department", "Municipality"), CRI = c("Province", "Canton", "District"), ECU = c("Province", "Canton"), ESP = c("Autonomous Community", "Province", "Municipality"),
  FRA = c("Region", "Department"), GTM = c("Department", "Municipality"), HND = c("Department", "Municipality"), IND = c("State", "District"), ITA = c("Region", "Province"),
  MEX = c("State", "Municipality"), NIC = c("Department", "Municipality"), PAN = c("Province", "District"), PRT = c("District", "Municipality"), PRY = c("Department", "District"),
  SLV = c("Department", "Municipality"), URY = c("Department", "Municipality"), USA = c("State", "County"), VEN = c("State", "Municipality"))

swap("mp_admin", function(pts, ...) { web$pts <- pts; first(pts, ...) })

# Some countries come with the accents written twice (an o with accent comes as two letters).
web$accents <- function(x) {
  x <- as.character(x); k <- grepl("\u00c3[\u0080-\u00bf]|\u00c2[\u0080-\u00bf]", x)
  if (any(k)) { y <- iconv(x[k], "UTF-8", "latin1"); Encoding(y) <- "UTF-8"; ok <- !is.na(y) & validUTF8(y); x[k][ok] <- enc2utf8(y[ok]) }
  x
}
# The upper unit of each one. Some countries have different provinces with the same
# name written as only one: they are separated by region.
web$split <- function(g, up) {
  ns <- web$own; id <- seq_along(g); inner <- function(z) ns$mp_planar(ns$mp_which(sf::st_sf(geometry = sf::st_point_on_surface(z)), up)); size <- function(z) as.numeric(ns$mp_planar(sf::st_area(sf::st_set_crs(z, NA))))
  main <- inner(g); more <- list()
  for (i in which(lengths(g) > 1L & vapply(g, inherits, NA, "MULTIPOLYGON"))) {
    p <- sf::st_cast(g[i], "POLYGON"); a <- size(p); big <- which(a > 0.001 * sum(a)); if (length(big) < 2L) next
    w <- inner(p[big]); if (length(unique(w)) < 2L) next
    # A small part counts only if it is far from the region: near it, the border may be just a bit different.
    s <- tapply(a[big], w, sum); first <- as.integer(names(s)[which.max(s)]); k <- which(w != first & a[big] <= 0.05 * sum(a))
    if (length(k)) w[k][as.numeric(sf::st_distance(sf::st_set_crs(p[big[k]], NA), sf::st_set_crs(sf::st_geometry(up)[first], NA))) < 0.05] <- first
    of <- rep(first, length(p)); of[big] <- w
    for (k in setdiff(unique(w), first)) more <- c(more, list(list(id = i, up = k, g = sf::st_combine(p[of == k]))))
    g[i] <- sf::st_combine(p[of == first]); main[i] <- first
  }
  list(geometry = if (length(more)) c(g, do.call(c, lapply(more, `[[`, "g"))) else g, id = c(id, vapply(more, function(m) m$id, 0L)), up = c(main, vapply(more, function(m) as.integer(m$up), 0L)))
}

swap("maypi_boundaries", function(country, level = 1, detail = c("low", "high")) {
  detail <- match.arg(detail); iso <- toupper(country)
  if (iso == "PER") {
    web$credit$PER <- "IGN and OCHA (CC BY-IGO)"
    if (level > 3) return(NULL)
    f <- sprintf("PER_%d_%s.rds", as.integer(level), detail)
    return(readRDS(mp_get(paste0(web$base, "limits/", f), f)))
  }
  if (level > 3) return(NULL)
  if (level == 0) {
    a <- maypi_boundaries(iso, 1); if (is.null(a)) return(NULL)
    g <- mp_planar(sf::st_union(sf::st_set_crs(sf::st_geometry(a), NA)))
    return(sf::st_sf(gid = iso, name = iso, type = "Country", geometry = sf::st_set_crs(g, 4326), g0 = NA_character_, g1 = NA_character_, g2 = NA_character_))
  }
  up <- if (level > 1) lapply(seq_len(level - 1L), function(k) maypi_boundaries(iso, k))
  if (length(up) && any(vapply(up, is.null, NA))) return(NULL)
  # The provinces and districts of a large country: only those near the sites.
  box <- NULL
  if (level > 1) {
    p <- mp_points(web$pts); r <- up[[1]][unique(mp_which(p, up[[1]])), ]; b <- unname(sf::st_bbox(r)); m <- 0.4 * c(b[3] - b[1], b[4] - b[2])
    box <- round(c(b[1] - m[1], b[2] - m[2], b[3] + m[1], b[4] + m[2]), 2)
  }
  ready <- file.path(maypi_cache(), sprintf("gb_%s_%d_%s.rds", iso, as.integer(level), paste(box, collapse = "_")))
  if (file.exists(ready)) return(readRDS(ready))
  f <- tempfile(fileext = ".json"); s <- web$files(sprintf("https://www.geoboundaries.org/api/current/gbOpen/%s/ADM%d/", iso, as.integer(level)), f)
  if (is.na(s)) mp_stop("No connection with www.geoboundaries.org.")
  if (s == 404L) return(NULL)
  if (s >= 400L) mp_stop("The server answered ", s, " for www.geoboundaries.org.")
  j <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  open <- grepl("Open D", j$boundaryLicense %||% "") || grepl("OpenStreetMap", j$boundarySource %||% "")
  web$credit[[iso]] <- if (open || grepl("OpenStreetMap", web$credit[[iso]] %||% "")) "geoBoundaries (CC BY 4.0) and OpenStreetMap contributors (ODbL)" else "geoBoundaries (CC BY 4.0)"
  g <- tempfile(fileext = ".geojson")
  s <- web$files(sub("geojson$", "topojson", j$simplifiedGeometryGeoJSON), g)
  if (identical(s, 404L)) s <- web$files(j$simplifiedGeometryGeoJSON, g)
  if (!identical(s, 200L)) mp_stop("No connection with www.geoboundaries.org.")
  web$near(g, box)
  z <- sf::st_read(g, quiet = TRUE, stringsAsFactors = FALSE); unlink(c(f, g))
  t <- web$types[[iso]]; g <- mp_planar(sf::st_make_valid(sf::st_geometry(z))); id <- seq_len(nrow(z))
  if (level > 1) {
    k <- web$split(g, up[[level - 1L]]); g <- k$geometry; id <- k$id; last <- up[[level - 1L]][k$up, ]
    if (!is.null(box)) { q <- vapply(g, function(e) unclass(sf::st_bbox(e)), numeric(4)); k <- q[1, ] <= box[3] & q[3, ] >= box[1] & q[2, ] <= box[4] & q[4, ] >= box[2]; g <- g[k]; id <- id[k]; last <- last[k, ] }
  }
  out <- sf::st_sf(gid = paste0(iso, ".", level, ".", seq_along(id)), name = web$accents(z$shapeName)[id], type = if (level <= length(t)) t[level] else NA_character_,
                   geometry = g, g0 = iso, g1 = if (level == 2) last$gid else if (level == 3) last$g1 else NA_character_, g2 = if (level == 3) last$gid else NA_character_)
  out <- mp_unnamed(out); saveRDS(out, ready, compress = FALSE)
  out
})

# Only the boundaries of Peru have a version with more detail.
swap("mp_light", function(iso, k, most = 0) identical(iso, "PER"))

swap("mp_credit", function(x, lang = "en") {
  if (identical(x, "Boundaries: GADM 4.1")) {
    iso <- parent.frame()$a$iso; k <- unlist(web$credit[iso])
    x <- paste("Boundaries:", if (length(iso) == 1L && length(k)) k else "Natural Earth")
    if (lang != "en") x <- sub("OpenStreetMap contributors", if (lang == "es") "colaboradores de OpenStreetMap" else "colaboradores do OpenStreetMap", sub(" and ", if (lang == "es") " y " else " e ", x))
  }
  first(x, lang)
})

# Elevation ----------------------------------------------------------------

# The package terra takes half a minute to open in a browser, so what it does is
# written here with R only.
#
# The same Terrain Tiles as PNG, where the colour is the height. They are in
# Mercator: as with the images, only their rows are moved.
web$height <- function(ext, px) {
  ns <- web$own; t <- ns$mp_tile_range(ext, px, 256, 15, 70); g <- t$grid; x <- g$x %% t$n
  f <- ns$mp_get_many(sprintf("https://s3.amazonaws.com/elevation-tiles-prod/terrarium/%d/%d/%d.png", t$z, x, g$y), sprintf("dem_%d_%d_%d.png", t$z, x, g$y))
  if (all(is.na(f))) ns$mp_stop("the elevation server did not answer")
  m <- array(NA_real_, c((diff(t$y) + 1) * 256, (diff(t$x) + 1) * 256, 1))
  for (i in which(!is.na(f))) { z <- png::readPNG(f[i]) * 255; m[(g$y[i] - t$y[1]) * 256 + 1:256, (g$x[i] - t$x[1]) * 256 + 1:256, 1] <- z[, , 1] * 256 + z[, , 2] + z[, , 3] / 256 - 32768 }
  k <- web$cells(ext, px)
  ns$mp_bilinear(m, ((1 - ns$mp_merc(k$lat) / pi) / 2 * t$n - t$y[1]) * 256 + 0.5, ((k$lon + 180) / 360 * t$n - t$x[1]) * 256 + 0.5)[, , 1]
}
# Centre of the rows and the columns.
web$cells <- function(ext, px) {
  d <- web$own$mp_size(ext, px); ext <- unname(ext)
  list(lat = ext[4] - (seq_len(d[2]) - 0.5) / d[2] * (ext[4] - ext[3]), lon = ext[1] + (seq_len(d[1]) - 0.5) / d[1] * (ext[2] - ext[1]))
}
# Slope with the eight cells around (Horn), as a fraction. The border has no value.
web$slope <- function(m, ext, px) {
  k <- web$cells(ext, px); h <- nrow(m); w <- ncol(m); out <- matrix(NA_real_, h, w); if (h < 3 || w < 3) return(out)
  r <- 2:(h - 1); j <- 2:(w - 1); dy <- 110574 * abs(k$lat[1] - k$lat[2]); dx <- 111320 * cos(k$lat[r] * pi / 180) * (k$lon[2] - k$lon[1])
  gx <- ((m[r - 1, j + 1] + 2 * m[r, j + 1] + m[r + 1, j + 1]) - (m[r - 1, j - 1] + 2 * m[r, j - 1] + m[r + 1, j - 1])) / (8 * dx)
  gy <- ((m[r + 1, j - 1] + 2 * m[r + 1, j] + m[r + 1, j + 1]) - (m[r - 1, j - 1] + 2 * m[r - 1, j] + m[r - 1, j + 1])) / (8 * dy)
  out[r, j] <- sqrt(gx^2 + gy^2); out
}
# Cells inside some polygons: each border changes the side of the cells at its right.
web$inside <- function(z, ext, px) {
  k <- web$cells(ext, px); h <- length(k$lat); w <- length(k$lon); hit <- matrix(0L, h, w)
  p <- sf::st_coordinates(sf::st_cast(sf::st_geometry(z), "MULTIPOLYGON")); id <- do.call(paste, as.data.frame(p[, -(1:2), drop = FALSE])); n <- nrow(p); s <- which(id[-1] == id[-n])
  row <- (ext[4] - p[, 2]) / (ext[4] - ext[3]) * h + 0.5; col <- (p[, 1] - ext[1]) / (ext[2] - ext[1]) * w + 0.5
  a <- pmin(row[s], row[s + 1]); b <- pmax(row[s], row[s + 1]); from <- pmax(1, ceiling(a)); to <- pmin(h, ceiling(b) - 1); u <- which(to >= from); s <- s[u]; many <- to[u] - from[u] + 1
  e <- rep(s, many); r <- sequence(many, from[u]); x <- pmax(1, ceiling(col[e] + (r - row[e]) / (row[e + 1] - row[e]) * (col[e + 1] - col[e]))); ok <- x <= w
  c1 <- tabulate((x[ok] - 1) * h + r[ok], h * w); hit[] <- c1
  for (j in seq_len(w)[-1]) hit[, j] <- hit[, j] + hit[, j - 1]
  hit %% 2L == 1L
}
swap("mp_background_now", function(type, ext, px, lang, dates, within) {
  if (!type %in% c("elevation", "slope")) return(first(type, ext, px, lang, dates, within))
  mp_say("Background: ", type); m <- web$height(ext, px); credit <- "Elevation: Terrain Tiles (AWS, Mapzen)"
  if (type == "slope") {
    s <- 100 * web$slope(m, ext, px); i <- matrix(findInterval(s, c(0, 2, 4, 8, 15, 25, 50, 75, Inf), all.inside = TRUE), nrow(s)); i[is.na(s)] <- NA
    return(list(img = mp_blend(mp_paint(i, mp_ramps$slope), mp_shade(m, ext), 0.35), credit = credit,
                legend = list(kind = "classes", title = mp_t("slope", lang), cols = mp_ramps$slope, labels = c("0-2", "2-4", "4-8", "8-15", "15-25", "25-50", "50-75", "> 75"))))
  }
  v <- if (is.null(within)) m else m[web$inside(within, ext, px)]; v <- v[!is.na(v) & v > 0]
  if (length(v) < 10) v <- m[!is.na(m)]
  lim <- unname(stats::quantile(v, c(0.002, 0.998))); if (diff(lim) < 1) lim <- lim + c(-1, 1)
  a <- mp_blend(mp_colorize(m, mp_ramps$elevation, lim), mp_shade(m, ext, if (diff(ext[1:2]) > 3) 4 else 1.6))
  sea <- !is.na(m) & m <= 0 & lim[1] >= 0
  if (mean(sea) > 0.002) for (k in 1:3) { z <- a[, , k]; z[sea] <- c(0.80, 0.90, 0.96)[k]; a[, , k] <- z }
  list(img = a, credit = credit, legend = list(kind = "ramp", title = mp_t("elevation", lang), cols = mp_ramps$elevation, lo = round(lim[1]), hi = round(lim[2])))
})

# Images from the cloud ----------------------------------------------------

# The Planetary Computer cuts the window, because GDAL cannot read a cloud file here.
# It gives a PNG with the same numbers as the image, of 8 or 16 bits. A PNG has one
# or three bands, so the last band is repeated when there are two.
web$crop <- function(collection, items, assets, ext, px, method = "nearest") {
  ns <- web$own; d <- ns$mp_size(ext, px); f <- vapply(items, function(i) tempfile(fileext = ".png"), ""); n <- length(assets); if (n == 2L) assets <- assets[c(1, 2, 2)]
  u <- sprintf("https://planetarycomputer.microsoft.com/api/data/v1/item/bbox/%s/%dx%d.png?collection=%s&item=%s&%s&nodata=0&resampling=%s&reproject=%s",
               paste(format(unname(ext[c(1, 3, 2, 4)]), digits = 12, trim = TRUE, scientific = FALSE), collapse = ","), as.integer(d[1]), as.integer(d[2]), collection, items, paste0("assets=", assets, collapse = "&"), method, method)
  s <- web$files(u, f); todo <- which(is.na(s) | s == 429L | s >= 500L)
  if (length(todo)) { Sys.sleep(1); s[todo] <- web$files(u[todo], f[todo]) }
  if (all(is.na(s))) ns$mp_stop("No connection with planetarycomputer.microsoft.com.")
  out <- NULL
  for (i in which(!is.na(s) & s < 400L)) {
    m <- round(png::readPNG(f[i])[, , seq_len(n), drop = FALSE] * (2^as.integer(readBin(f[i], "raw", 25)[25]) - 1)); m[m == 0] <- NA
    out <- if (is.null(out)) m else { k <- is.na(out); out[k] <- m[k]; out }
  }
  unlink(f); out
}

swap("mp_landcover", function(ext, px = 1200) {
  keep <- file.path(maypi_cache(), paste0("cover_", px, "_", paste(round(ext, 5), collapse = "_"), ".rds"))
  if (file.exists(keep)) return(readRDS(keep))
  g <- expand.grid(lo = seq(floor(ext[1] / 3) * 3, ext[2] - 1e-9, 3), la = seq(floor(ext[3] / 3) * 3, ext[4] - 1e-9, 3))
  if (nrow(g) > 36) mp_stop("the area is too large for land cover, use `background = \"elevation\"`")
  id <- sprintf("ESA_WorldCover_10m_2021_v200_%s%02d%s%03d", ifelse(g$la < 0, "S", "N"), as.integer(abs(g$la)), ifelse(g$lo < 0, "W", "E"), as.integer(abs(g$lo)))
  m <- web$crop("esa-worldcover", id, "map", ext, px)
  if (is.null(m)) mp_stop("there is no land cover for this area")
  m <- m[, , 1]; saveRDS(m, keep)
  m
})

swap("mp_sentinel", function(ext, type, px = 1000, dates = NULL, cloud = 20) {
  ix <- mp_index[[type]]
  if (ext[2] - ext[1] > 2 || ext[4] - ext[3] > 2) mp_stop("the area is too large for Sentinel-2, choose a smaller one (up to 2 degrees)")
  dates <- format(as.Date(dates %||% c(Sys.Date() - 365, Sys.Date())))
  body <- jsonlite::toJSON(list(collections = list("sentinel-2-l2a"), bbox = unname(ext[c(1, 3, 2, 4)]), limit = 100,
    datetime = paste0(dates[1], "T00:00:00Z/", dates[2], "T23:59:59Z"), query = list(`eo:cloud_cover` = list(lt = cloud)),
    sortby = list(list(field = "properties.eo:cloud_cover", direction = "asc"))), auto_unbox = TRUE, digits = 8)
  s <- mp_json("https://planetarycomputer.microsoft.com/api/stac/v1/search", as.character(body))$features
  if (!length(s)) mp_stop("there is no clear Sentinel-2 image in those dates")
  s <- s[!duplicated(vapply(s, function(f) f$properties$`s2:mgrs_tile` %||% substr(f$id, 39, 44), ""))]
  s <- s[seq_len(min(length(s), 6L))]; id <- vapply(s, function(f) f$id, "")
  band <- c(blue = "B02", green = "B03", red = "B04", rededge1 = "B05", nir = "B08", nir08 = "B8A", swir16 = "B11")[ix$b]
  # Images since 2022 have 1000 more in each band.
  new <- vapply(s, function(f) isTRUE(as.numeric(f$properties$`s2:processing_baseline`) >= 4), NA); a <- NULL
  for (n in unique(new)) { m <- web$crop("sentinel-2-l2a", id[new == n], band, ext, px, "bilinear"); if (!is.null(m)) { m <- (m - if (n) 1000 else 0) / 10000; a <- if (is.null(a)) m else { k <- is.na(a); a[k] <- m[k]; a } } }
  if (is.null(a)) mp_stop("there is no clear Sentinel-2 image in those dates")
  x <- lapply(seq_along(band), function(k) a[, , k])
  day <- range(substr(vapply(s, function(f) f$properties$datetime, ""), 1, 10))
  credit <- paste0("Copernicus Sentinel-2 L2A, ", paste(unique(day), collapse = " to "))
  if (is.null(ix$f)) {
    a <- array(1, c(dim(x[[1]]), 4))
    for (k in 1:3) a[, , k] <- pmin(pmax((x[[k]] - ix$lim[1]) / diff(ix$lim), 0), 1)^0.8
    a[, , 4] <- ifelse(is.na(x[[1]]), 0, 1)
    a[is.na(a)] <- 1
    return(list(img = a, legend = NULL, credit = credit))
  }
  v <- ix$f(x); scl <- tryCatch(web$crop("sentinel-2-l2a", id, "SCL", ext, px), error = function(e) NULL)
  if (!is.null(scl)) v[scl[, , 1] %in% c(3, 8, 9, 10)] <- NA
  cols <- mp_ramps[[ix$pal]]
  list(img = mp_colorize(v, cols, ix$lim), legend = list(kind = "ramp", title = ix$title, cols = cols, lo = ix$lim[1], hi = ix$lim[2]), credit = credit)
})

swap("mp_vhi", function(ext, px = 800) {
  base <- "https://www.star.nesdis.noaa.gov/data/pub0018/VHPdata4users/data/Blended_VH_4km/geo_TIFF/"
  h <- tempfile(); s <- web$files(base, h); if (is.na(s) || s >= 400) mp_stop("NOAA did not answer")
  page <- paste(readLines(h, warn = FALSE), collapse = "\n"); f <- regmatches(page, gregexpr("VHP[A-Za-z0-9.]*VH\\.VHI\\.tif", page))[[1]]
  if (!length(f)) mp_stop("NOAA did not answer")
  f <- max(f); week <- sub(".*\\.P([0-9]{4})0?([0-9]{2})\\..*", "\\1 week \\2", f)
  # The window is copied to a plain file of numbers (cells of 0.036 degrees).
  f <- mp_get(paste0(base, f), f); o <- tempfile(); e <- unname(ext) + c(-0.2, 0.2, -0.2, 0.2); e <- c(max(e[1], -180), min(e[2], 180), max(e[3], -55), min(e[4], 75))
  suppressWarnings(sf::gdal_utils("translate", f, o, quiet = TRUE, options = c("-of", "ENVI", "-ot", "Float32", "-projwin", format(e[c(1, 4, 2, 3)], digits = 10, trim = TRUE))))
  h <- readLines(paste0(o, ".hdr"), warn = FALSE); size <- function(k) as.integer(sub(".*= *", "", grep(paste0("^", k, " *="), h, value = TRUE)[1])); w <- size("samples"); n <- size("lines")
  at <- as.numeric(strsplit(gsub(".*\\{|\\}.*", "", grep("^map info", h, value = TRUE)[1]), ",")[[1]][4:7])
  k <- matrix(readBin(o, "numeric", w * n, 4), n, w, byrow = TRUE); k[k < 0] <- NA; q <- web$cells(ext, px)
  m <- mp_bilinear(array(k, c(n, w, 1)), (at[2] - q$lat) / at[4] + 0.5, (q$lon - at[1]) / at[3] + 0.5)[, , 1]
  list(img = mp_colorize(m, mp_ramps$veg, c(0, 100)), legend = list(kind = "ramp", title = "VHI", cols = mp_ramps$veg, lo = 0, hi = 100), credit = paste("NOAA STAR VHI,", week))
})

swap("mp_big_rivers", function(ext, scale) {
  n <- sprintf("ne_%dm_rivers_lake_centerlines.geojson", scale)
  f <- mp_get(paste0("https://raw.githubusercontent.com/nvkelso/natural-earth-vector/master/geojson/", n), n)
  box <- unname(ext); o <- tempfile(fileext = ".geojson"); file.copy(f, o); on.exit(unlink(o)); if (!web$near(o, box[c(1, 3, 2, 4)])) return(structure(sf::st_sfc(crs = 4326), credit = "Rivers: Natural Earth"))
  g <- sf::st_geometry(sf::st_read(o, quiet = TRUE)); box <- sf::st_as_sfc(sf::st_bbox(c(xmin = box[1], ymin = box[3], xmax = box[2], ymax = box[4]), crs = 4326))
  mp_planar(structure(g[lengths(sf::st_intersects(g, box)) > 0], credit = "Rivers: Natural Earth"))
})

# Letters ------------------------------------------------------------------

# Arial and Times New Roman are not free. The Liberation letters have the same
# size and almost the same shape.
web$letters <- function(dir) {
  home <- "/home/web_user/fonts"; dir.create(home, recursive = TRUE, showWarnings = FALSE); file.copy(list.files(dir, "\\.ttf$", full.names = TRUE), home, overwrite = TRUE)
  for (k in list(c("Arial", "LiberationSans"), c("Helvetica", "LiberationSans"), c("Times New Roman", "LiberationSerif"), c("Times", "LiberationSerif"))) {
    f <- file.path(home, paste0(k[2], c("-Regular", "-Bold", "-Italic", "-BoldItalic"), ".ttf"))
    if (all(file.exists(f))) systemfonts::register_font(k[1], plain = f[1], bold = f[2], italic = f[3], bolditalic = f[4])
  }
  # The PDF has to use its letters once before magick opens. If not, R stops.
  f <- tempfile(); grDevices::cairo_pdf(f, 1, 1, family = "Liberation Sans"); grid::grid.newpage(); grid::grid.text("a"); grDevices::dev.off(); unlink(f)
}
swap("mp_font", function(font, device = names(grDevices::dev.cur())) {
  # The PDF looks for the letters by their real name.
  if (grepl("cairo", device)) return(switch(tolower(font), arial = , helvetica = "Liberation Sans", times = , `times new roman` = "Liberation Serif", font))
  first(font, device)
})
