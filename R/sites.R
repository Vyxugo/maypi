# Turn whatever the user has into points with a label (and shapes when given).
mp_sites <- function(x, name = NULL) {
  shape <- NULL; pic <- NULL
  if (is.character(x) && length(x) == 1L && file.exists(x)) x <- mp_read_file(x)
  if (is.character(x)) x <- mp_read_text(x)
  if (is.numeric(x) && is.null(dim(x))) {
    if (length(x) != 2L) mp_stop("Give one latitude and one longitude, for example c(-6.2113, -77.9564).")
    x <- if (!is.null(names(x)) && all(nzchar(names(x)))) as.data.frame(as.list(x)) else data.frame(lat = x[[1]], lon = x[[2]])
  }
  if (inherits(x, "sfc")) x <- sf::st_sf(geometry = x)
  if (inherits(x, "sf")) {
    if (is.na(sf::st_crs(x))) mp_stop("The layer has no coordinate system.")
    x <- sf::st_zm(sf::st_transform(x, 4326))
    if (any(sf::st_dimension(x) > 0)) shape <- sf::st_geometry(x)[sf::st_dimension(x) > 0]
    xy <- mp_planar(sf::st_coordinates(sf::st_point_on_surface(sf::st_geometry(x))))
    d <- sf::st_drop_geometry(x)
    lab <- mp_column(d, c("name", "label", "nombre", "sitio", "site", "id"))
    grp <- mp_column(d, c("group", "grupo", "type", "tipo")); pic <- mp_column(d, c("photo", "foto"))
    d <- data.frame(lat = xy[, 2], lon = xy[, 1])
  } else {
    if (is.matrix(x)) x <- as.data.frame(x)
    if (!is.data.frame(x)) mp_stop("`site` must be coordinates, a data frame, an 'sf' object or a file.")
    la <- mp_column(x, c("lat", "latitude", "latitud", "y"))
    lo <- mp_column(x, c("lon", "long", "lng", "longitude", "longitud", "x"))
    if (is.null(la) || is.null(lo)) mp_stop("The data needs the columns `lat` and `lon`.")
    lab <- mp_column(x, c("name", "label", "nombre", "sitio", "site", "id"))
    grp <- mp_column(x, c("group", "grupo", "type", "tipo")); pic <- mp_column(x, c("photo", "foto"))
    d <- data.frame(lat = suppressWarnings(as.numeric(la)), lon = suppressWarnings(as.numeric(lo)))
  }
  if (!nrow(d) || anyNA(d$lat) || anyNA(d$lon)) mp_stop("Some coordinates are empty or are not numbers.")
  if (any(abs(d$lat) > 90) && all(abs(d$lon) <= 90)) mp_stop("Latitude and longitude look swapped. Write the latitude first.")
  if (any(abs(d$lat) > 90) || any(abs(d$lon) > 180)) mp_stop("Coordinates must be decimal degrees (latitude -90 to 90, longitude -180 to 180).")
  d$label <- as.character(name %||% lab %||% rep("", nrow(d)))
  d$label[is.na(d$label)] <- ""
  d$group <- as.character(grp %||% rep("", nrow(d)))
  d$group[is.na(d$group)] <- ""
  if (!is.null(pic)) { k <- !is.na(pic) & nzchar(as.character(pic)); pic <- if (any(k)) stats::setNames(as.character(pic)[k], which(k)) }
  list(points = d, shape = shape, photos = pic)
}

# Files of the photos and the site of each one (0 when it has none).
mp_site_photos <- function(x, label) {
  if (is.list(x)) x <- unlist(lapply(seq_along(x), function(i) stats::setNames(as.character(x[[i]]), rep((names(x) %||% rep("", length(x)))[i], length(x[[i]])))))
  if (!length(x)) return(list(file = NULL, site = integer()))
  k <- names(x) %||% rep("", length(x)); n <- length(label)
  at <- match(k, label); at[!nzchar(k)] <- NA
  num <- suppressWarnings(as.integer(k)); num[!is.na(num) & (num < 1L | num > n)] <- NA; at[is.na(at)] <- num[is.na(at)]
  if (any(nzchar(k) & is.na(at))) mp_stop("There is no site \"", k[nzchar(k) & is.na(at)][1], "\" for one of the photos.")
  if (!any(nzchar(k)) && (length(x) == n || n == 1L)) at <- rep_len(seq_len(n), length(x))
  at[is.na(at)] <- 0L
  list(file = unname(x), site = as.integer(at))
}

mp_column <- function(d, options) {
  i <- match(options, tolower(names(d)))
  i <- i[!is.na(i)]
  if (length(i)) d[[i[1]]] else NULL
}

mp_read_file <- function(f) {
  ext <- tolower(tools::file_ext(f))
  if (ext %in% c("csv", "txt", "tsv")) {
    top <- readLines(f, 5L, warn = FALSE)
    sep <- if (grepl("\t", top[1])) "\t" else if (grepl(";", top[1])) ";" else ","
    dec <- if (sep == ";" && any(grepl("[0-9],[0-9]", top))) "," else "."
    return(utils::read.csv(f, sep = sep, dec = dec, check.names = FALSE, fileEncoding = "UTF-8-BOM"))
  }
  if (ext %in% c("zip", "kmz")) {
    d <- tempfile("maypi_layer")
    utils::unzip(f, exdir = d)
    f <- list.files(d, "\\.(shp|kml|gpkg|geojson)$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)[1]
    if (is.na(f)) mp_stop("The compressed file has no map layer (shp, kml, gpkg or geojson).")
  }
  out <- tryCatch(sf::st_read(f, quiet = TRUE), error = function(e) mp_stop("The file could not be read as a map layer."))
  if (is.na(sf::st_crs(out))) sf::st_crs(out) <- 4326
  sf::st_zm(sf::st_transform(out, 4326))
}

# One site per line: "latitude, longitude, name". Degrees with minutes and
# seconds and UTM ("18 south 164000 9312000") are also understood.
mp_read_text <- function(x) {
  x <- trimws(unlist(strsplit(x, "\n", fixed = TRUE)))
  x <- x[nzchar(x)]
  if (!length(x)) mp_stop("Write the coordinates of the site.")
  do.call(rbind, lapply(x, mp_read_line))
}
mp_read_line <- function(s) {
  bad <- function() mp_stop("Write the coordinates as \"latitude, longitude\", for example \"-6.2113, -77.9564\".")
  num <- "[0-9]+(?:[.][0-9]+)?"
  utm <- regmatches(s, regexec(paste0("^(?:utm)?\\s*([0-9]{1,2})\\s*([a-z]+)[ ,;]+(", num, ")\\s*[a-z]*[ ,;]+(", num, ")\\s*[a-z]*\\s*[,;]?\\s*(.*)$"), s, ignore.case = TRUE, perl = TRUE))[[1]]
  if (length(utm)) {
    side <- tolower(utm[3])
    if (!side %in% c("south", "sur", "sul", "north", "norte")) mp_stop("Write the UTM zone with its hemisphere, for example \"18 south 164000 9312000\".")
    zone <- as.integer(utm[2]); if (!zone %in% 1:60) bad()
    p <- sf::st_sfc(sf::st_point(as.numeric(utm[4:5])), crs = (if (side %in% c("north", "norte")) 32600 else 32700) + zone)
    xy <- sf::st_coordinates(sf::st_transform(p, 4326))
    return(data.frame(lat = xy[2], lon = xy[1], name = utm[6]))
  }
  if (grepl("\u00b0", s)) {
    one <- paste0("(-?)\\s*(", num, ")\\s*\u00b0\\s*(?:(", num, ")\\s*['\u2019\u2032]\\s*)?(?:(", num, ")\\s*(?:\"|\u201d|\u2033|'')\\s*)?([NSEWOL]?)")
    m <- regmatches(s, gregexpr(one, s, perl = TRUE, ignore.case = TRUE))[[1]]
    if (length(m) != 2L) bad()
    v <- vapply(m, function(k) {
      q <- regmatches(k, regexec(one, k, perl = TRUE, ignore.case = TRUE))[[1]]
      d <- sum(as.numeric(ifelse(nzchar(q[3:5]), q[3:5], 0)) / c(1, 60, 3600))
      if (nzchar(q[2]) || toupper(q[6]) %in% c("S", "W", "O")) -d else d
    }, 0)
    end <- regexpr(m[2], s, fixed = TRUE) + nchar(m[2])
    return(data.frame(lat = v[[1]], lon = v[[2]], name = trimws(gsub("^[ ,;]+", "", substring(s, end)))))
  }
  q <- regmatches(s, regexec(paste0("^\\(?\\s*(-?", num, ")\\s*[,; \t]\\s*(-?", num, ")\\s*\\)?\\s*(?:[,;]\\s*(.*))?$"), s, perl = TRUE))[[1]]
  if (!length(q)) bad()
  data.frame(lat = as.numeric(q[2]), lon = as.numeric(q[3]), name = trimws(q[4]))
}
