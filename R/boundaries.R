mp_countries <- function() {
  w <- rnaturalearthdata::countries50
  names(w) <- tolower(names(w))
  w$iso <- ifelse(w$iso_a3_eh %in% c("-99", NA), w$adm0_a3, w$iso_a3_eh)
  w$iso[w$adm0_a3 == "KOS"] <- "XKO"
  sf::st_transform(w, 4326)
}

mp_country_name <- function(w, lang) {
  k <- paste0("name_", lang)
  as.character(if (k %in% names(w)) ifelse(is.na(w[[k]]), w$name, w[[k]]) else w$name)
}

mp_points <- function(d) sf::st_as_sf(d[, c("lon", "lat")], coords = c("lon", "lat"), crs = 4326)

# Unit that contains each point, or the nearest one when it is on the coast.
mp_which <- function(p, z) {
  mp_planar({
    i <- vapply(sf::st_intersects(p, z), function(k) if (length(k)) k[1] else NA_integer_, 1L)
    if (anyNA(i)) i[is.na(i)] <- sf::st_nearest_feature(p[is.na(i), ], z)
    i
  })
}

#' Administrative boundaries of any country
#'
#' Downloads the boundaries of a country from GADM 4.1, which is free for
#' academic use, including maps in papers.
#'
#' @param country Three letter ISO code, such as `"PER"`.
#' @param level `0` country, `1` region, `2` province, `3` district. Some
#'   countries also have the level `4`.
#' @param detail `"low"` is light and enough for figures. `"high"` keeps all the vertices.
#' @return An 'sf' object with the columns `gid`, `name`, `type` and the codes
#'   of the upper levels, or `NULL` when the country does not have that level.
#' @export
#' @examples
#' # The boundaries are downloaded from GADM
#' if (interactive()) {
#'   maypi_boundaries("PER", 1)
#' }
maypi_boundaries <- function(country, level = 1, detail = c("low", "high")) {
  detail <- match.arg(detail)
  country <- toupper(country)
  if (!grepl("^[A-Z]{3}$", country)) mp_stop("`country` must be a three letter code, such as \"PER\".")
  if (!level %in% 0:4) mp_stop("`level` must be 0, 1, 2, 3 or 4.")
  f <- sprintf("gadm41_%s_%d_pk%s.rds", country, as.integer(level), if (detail == "low") "_low" else "")
  ready <- file.path(maypi_cache(), sub("_pk", "_ready", f))
  if (file.exists(ready)) return(mp_unnamed(readRDS(ready)))
  path <- mp_get(paste0("https://geodata.ucdavis.edu/gadm/gadm4.1/pck/", f), f, 180, missing_ok = TRUE)
  if (is.null(path)) return(NULL)
  v <- readRDS(path)
  if (inherits(v, "PackedSpatVector")) v <- terra::unwrap(v)
  v <- sf::st_as_sf(v)
  sf::st_crs(v) <- 4326
  pick <- function(n) if (n %in% names(v)) as.character(v[[n]]) else rep(NA_character_, nrow(v))
  out <- sf::st_sf(gid = pick(paste0("GID_", level)),
                   name = if (level == 0) pick("COUNTRY") else pick(paste0("NAME_", level)),
                   type = if (level == 0) "Country" else pick(paste0("ENGTYPE_", level)),
                   geometry = sf::st_geometry(v))
  for (k in 0:2) out[[paste0("g", k)]] <- if (k < level) pick(paste0("GID_", k)) else NA_character_
  saveRDS(out, ready)
  mp_unnamed(out)
}

# Units without a name are written as "n.a. (88)" in some countries.
mp_unnamed <- function(z) {
  z$name[is.na(z$name) | grepl("^(n\\.?a\\.?|unknown|\\?)( *\\(.*\\))?( *[0-9]+)?$", trimws(z$name), ignore.case = TRUE)] <- ""
  z
}

# Countries at both sides of the 180 degrees meridian, such as Fiji, are drawn
# in one piece: the far parts are moved next to the site.
mp_turn <- function(z, lon) {
  if (is.null(z)) return(z)
  g <- sf::st_geometry(z)
  side <- function(q) { v <- rapply(list(unclass(q)), function(m) range(m[, 1]), classes = "matrix", how = "unlist"); if (length(v)) range(v) else c(NA, NA) }
  b <- vapply(g, side, numeric(2)); out <- lapply(seq_along(g), function(i) g[[i]])
  mp_planar({
    for (i in which(!is.na(b[1, ]) & !(b[2, ] <= lon + 180 & b[1, ] >= lon - 180 & b[2, ] - b[1, ] < 180))) {
      # The parts of the country: a list of polygons, each one with its rings.
      q <- if (inherits(g[[i]], "MULTIPOLYGON")) unclass(g[[i]]) else if (inherits(g[[i]], "POLYGON")) list(unclass(g[[i]])) else next
      s <- vapply(q, function(k) { e <- side(k); if (anyNA(e)) 0 else if (e[2] < lon - 180 + 1e-6) 360 else if (e[1] > lon + 180 - 1e-6) -360 else 0 }, 0)
      if (!any(s != 0)) next
      m <- sf::st_multipolygon(lapply(seq_along(q), function(k) lapply(q[[k]], function(r) { r[, 1] <- r[, 1] + s[k]; r })))
      # Without the line where the data were cut.
      out[[i]] <- if (all(s == s[1])) m else tryCatch(sf::st_union(sf::st_make_valid(sf::st_sfc(m)))[[1]], error = function(e) m)
    }
  })
  g <- sf::st_sfc(out, crs = sf::st_crs(g))
  if (inherits(z, "sf")) sf::st_geometry(z) <- g else z <- g
  z
}
mp_turn_lon <- function(x, lon) x + 360 * (x < lon - 180) - 360 * (x > lon + 180)

# Own layers from the general to the detailed one, for example official limits.
mp_own_boundaries <- function(b) {
  if (inherits(b, "sf") || is.character(b)) b <- if (is.character(b)) as.list(b) else list(b)
  lv <- lapply(seq_along(b), function(k) {
    s <- if (is.character(b[[k]])) mp_read_file(b[[k]]) else sf::st_zm(sf::st_transform(b[[k]], 4326))
    n <- mp_column(sf::st_drop_geometry(s), c("name", "nombre", "distrito", "provincia", "departamento",
                                              "adm3_name", "adm2_name", "adm1_name", "adm3_es", "adm2_es", "adm1_es"))
    sf::st_sf(gid = paste0("L", k, "_", seq_len(nrow(s))), name = as.character(n %||% seq_len(nrow(s))), type = NA_character_,
              geometry = mp_planar(sf::st_make_valid(sf::st_geometry(s))))
  })
  for (k in seq_along(lv)) {
    lv[[k]]$g0 <- NA_character_
    for (j in 1:2) lv[[k]][[paste0("g", j)]] <- if (j < k)
      lv[[j]]$gid[mp_which(mp_planar(sf::st_sf(geometry = sf::st_point_on_surface(sf::st_geometry(lv[[k]])))), lv[[j]])] else NA_character_
  }
  lv
}

# All the levels around the sites and the unit that contains each site.
mp_admin <- function(pts, own = NULL, detail = "low", lang = "en") {
  w <- mp_countries()
  w$label <- mp_country_name(w, lang)
  p <- mp_points(pts)
  i <- mp_which(p, w); iso <- w$iso[i]
  far <- mp_planar(suppressWarnings(as.numeric(sf::st_distance(sf::st_set_crs(p, NA), sf::st_set_crs(w[i, ], NA), by_element = TRUE))))
  if (any(far > 1)) mp_stop("The site is in the sea, far from any country. Check the latitude and the longitude.")
  if (length(unique(iso)) > 1L) {
    z <- w[w$iso %in% iso, ]
    base <- sf::st_sf(gid = z$iso, name = z$label, type = "Country", geometry = sf::st_geometry(z), g0 = NA_character_, g1 = NA_character_, g2 = NA_character_)
    return(list(world = w, iso = unique(iso), levels = list(base), hit = list(match(iso, base$gid))))
  }
  iso <- iso[1]
  if (!is.null(own)) {
    lv <- mp_own_boundaries(own)
  } else {
    mp_say("Boundaries of ", w$label[match(iso, w$iso)])
    lv <- lapply(1:3, function(k) maypi_boundaries(iso, k, detail))
    lv <- lv[!vapply(lv, is.null, NA)]
  }
  code <- seq_along(lv)
  base <- if (is.null(own)) tryCatch(maypi_boundaries(iso, 0), error = function(e) NULL)
  if (is.null(base)) {
    z <- w[w$iso == iso, ]
    # The own first level makes the country when it covers all of it.
    if (!is.null(own)) {
      u <- mp_planar(sf::st_union(sf::st_geometry(lv[[1]]))); area <- function(g) sum(as.numeric(mp_planar(sf::st_area(sf::st_set_crs(g, NA)))))
      if (area(u) > 0.8 * area(sf::st_geometry(z))) sf::st_geometry(z) <- sf::st_sfc(u, crs = sf::st_crs(z))
    }
    base <- sf::st_sf(gid = iso, name = z$label, type = "Country", geometry = sf::st_geometry(z), g0 = NA_character_, g1 = NA_character_, g2 = NA_character_)
  }
  base$name <- w$label[match(iso, w$iso)] %|na|% base$name
  lv <- c(list(base), lv); code <- c(0L, code); b <- sf::st_bbox(base); turn <- NULL
  if (b[["xmax"]] - b[["xmin"]] > 180) {
    turn <- pts$lon[1]; w <- mp_turn(w, turn); lv <- lapply(lv, mp_turn, turn)
    pts$lon <- mp_turn_lon(pts$lon, turn); p <- mp_points(pts)
  }
  hit <- lapply(lv, function(z) mp_which(p, z))
  # A last level without names is changed for the next one, or left out.
  if (is.null(own)) for (try in 1:2) {
    n <- length(lv); if (n < 2L || all(nzchar(lv[[n]]$name[hit[[n]]]))) break
    z <- if (code[n] == 3L) mp_turn_if(tryCatch(maypi_boundaries(iso, 4, detail), error = function(e) NULL), turn)
    if (is.null(z)) { lv <- lv[-n]; hit <- hit[-n]; code <- code[-n] } else { lv[[n]] <- z; hit[[n]] <- mp_which(p, z); code[n] <- 4L }
  }
  list(world = w, iso = iso, levels = lv, hit = hit, code = code, turn = turn)
}
mp_turn_if <- function(z, lon) if (length(lon)) mp_turn(z, lon) else z

# Drop far away parts (islands, overseas areas) so the country fills its panel.
mp_main_part <- function(g, pts = NULL, keep = 0.97) {
  mp_planar({
    p <- sf::st_cast(sf::st_cast(sf::st_geometry(g), "MULTIPOLYGON"), "POLYGON")
    if (length(p) < 2L) return(p)
    a <- as.numeric(sf::st_area(sf::st_set_crs(p, NA)))
    o <- order(a, decreasing = TRUE)
    b <- sf::st_bbox(p[o[1]])
    box <- sf::st_buffer(sf::st_as_sfc(b), 0.12 * max(b[3] - b[1], b[4] - b[2]))
    near <- which(lengths(sf::st_intersects(p, box)) > 0)
    big <- o[a[o] >= 0.12 * sum(a)]
    has <- if (is.null(pts)) integer() else unlist(sf::st_intersects(mp_points(pts), p))
    p[sort(unique(c(big, near, has)))]
  })
}
