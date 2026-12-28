#' Location map of a study area
#'
#' Give the coordinates and choose a style. The administrative units, the zoom
#' lines, the coordinates, the north arrow, the scale bar and the legend are
#' placed automatically for any country.
#'
#' @param site Coordinates as `c(latitude, longitude)` or `"latitude, longitude"`,
#'   a data frame with the columns `lat` and `lon` (and optionally `name`,
#'   `group` and `photo`), an 'sf' object, or a file (csv, kml, kmz, gpkg,
#'   geojson or a zip with a shapefile). Polygons are drawn as the study area.
#' @param name Name of the site or sites.
#' @param style One of `"cascade"`, `"sites"`, `"relief"`, `"landcover"`,
#'   `"terrain"`, `"plot"`, `"inset"`, `"simple"` or `"sheet"`. `"sites"` is made
#'   for studies in several places. See [maypi_catalog()].
#' @param photos Photos of the experiment (files). With several sites, write the
#'   name of the site of each photo, for example `c(Lamud = "a.jpg", Luya = "b.jpg")`,
#'   and a line joins them. Without names, and with one photo for each site, the
#'   photos follow the order of the sites.
#' @param background Background of the main map. Each style has its own; see
#'   `maypi_catalog("backgrounds")`.
#' @param lang Language of the figure: `"en"`, `"es"` or `"pt"`.
#' @param ... Other options, see [maypi_options()].
#' @return An object of class `maypi`. Print it to draw the figure, save it with
#'   [maypi_save()] and get the text for the paper with [maypi_caption()].
#' @export
#' @examples
#' # Boundaries that come with the package 'sf', so no internet is needed
#' counties <- sf::st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)
#' m <- maypi(c(35.6, -79.8), name = "Station", style = "simple", background = "none",
#'            boundaries = counties)
#' m
#' maypi_caption(m)
#'
#' # With internet: any country, with satellite images
#' if (interactive()) {
#'   maypi(c(-6.2113, -77.9564), name = "Experimental station")
#'
#'   # A study in several places
#'   places <- data.frame(name = c("Lamud", "Molinopampa"),
#'                        lat = c(-6.13, -6.21), lon = c(-77.95, -77.67))
#'   maypi(places, style = "sites")
#' }
maypi <- function(site, name = NULL, style = "cascade", photos = NULL, background = NULL, lang = c("en", "es", "pt"), ...) {
  lang <- match.arg(lang)
  given <- c(list(site = site, name = name, style = style, photos = photos, background = background, lang = lang), list(...))
  style <- match.arg(style, maypi_catalog("styles")$name)
  if (!is.null(background)) background <- match.arg(background, maypi_catalog("backgrounds")$name)
  o <- maypi_options(...)
  o$lang <- lang; o$background <- background
  o$connector <- o$connector %||% if (style == "terrain") "curve" else "lines"
  o$north <- o$north %||% if (style == "landcover") "rose" else "arrow"
  o$radius <- o$radius %||% 250
  o$context <- o$context %||% if (style == "terrain") "ocean" else "none"
  mp_say("Reading the site")
  s <- mp_sites(site, name)
  k <- mp_site_photos(photos %||% s$photos, s$points$label); o$photos <- k$file; o$photo_site <- k$site
  if (length(o$photos) && any(!file.exists(o$photos))) mp_stop("Photo not found: ", o$photos[!file.exists(o$photos)][1])
  if (NROW(o$images) && any(!file.exists(as.character(o$images$file)))) mp_stop("Photo not found: ", as.character(o$images$file)[!file.exists(as.character(o$images$file))][1])
  d <- mp_context(s, o, style)
  o$book <- d$book
  r <- d$fun(d, o)
  mp_say("Ready")
  structure(list(width = r$W, height = r$H + (r$low %||% 0), low = r$low %||% 0, draw = r$draw, foot = !isFALSE(r$foot), style = style, options = o, data = d, given = given), class = "maypi")
}

#' Change a map without starting again
#'
#' @param object A map made with [maypi()].
#' @param ... Arguments of [maypi()] or [maypi_options()] to change.
#' @return The new map.
#' @importFrom stats update
#' @export
#' @examples
#' # Boundaries that come with the package 'sf', so no internet is needed
#' counties <- sf::st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)
#' m <- maypi(c(35.6, -79.8), name = "Station", style = "simple", background = "none",
#'            boundaries = counties)
#' update(m, north = "chakana", lang = "es")
update.maypi <- function(object, ...) {
  a <- list(...); g <- object$given
  if (is.null(names(a)) || any(!nzchar(names(a)))) mp_stop("Write the name of each argument to change.")
  for (n in names(a)) g[n] <- list(a[[n]])
  do.call(maypi, g)
}

#' Options of the maps
#'
#' All of them are optional: the figure is complete without changing any.
#'
#' @param focus Unit shown in the main map: `"country"`, `"region"`,
#'   `"province"` or `"district"` (the first, second and third administrative
#'   levels of the country).
#' @param names Names to show instead of the official ones, for example
#'   `c(district = "Lonya Chico", country = "Peru")`. The boundaries do not change.
#' @param boundaries Your own boundaries, from the general to the detailed level:
#'   a list of 'sf' objects or files. `NULL` uses GADM. With your own boundaries
#'   nothing is taken from GADM.
#' @param detail `"auto"` uses detailed boundaries only in the main map, `"low"`
#'   is faster and `"high"` uses them everywhere.
#' @param palette `"inkaverse"`, `"andes"` or `"gray"`.
#' @param colors Colours to change in the palette, for example
#'   `c(focus = "yellow", site = "blue")`. The names are `country`, `parent`,
#'   `highlight`, `focus`, `site`, `first`, `second`, `land`, `near`, `sea`,
#'   `river`, `road`, `own` and `unit1` to `unit8` (the units of `"sites"`).
#' @param symbol Symbol of the site: `"pin"`, `"circle"`, `"star"`,
#'   `"triangle"`, `"square"` or `"chakana"`.
#' @param north North arrow: `"arrow"`, `"rose"`, `"cross"`, `"circle"`,
#'   `"chakana"` or `"none"`.
#' @param frame Frame of the main map: `"simple"`, `"double"`, `"zebra"`,
#'   `"antique"` or `"corners"`.
#' @param connector What joins the panels: `"lines"`, `"curve"`, `"arrow"` or `"none"`.
#' @param font Font family. When it is not installed it is taken from Google Fonts.
#' @param size Scale of the texts, `1` is the normal size.
#' @param mask Show the background only inside the study unit.
#' @param radius Radius in metres of the close views.
#' @param rivers,roads Add rivers and roads from OpenStreetMap.
#' @param layers Your own layers: a named list of 'sf' objects or files.
#' @param notes Data frame with `lat`, `lon` and `text`.
#' @param lens Data frame with `lat`, `lon`, `radius` (metres) and `title` for
#'   the round windows of the style `"landcover"` and `"terrain"`.
#' @param dates First and last date for the 'Sentinel-2' backgrounds.
#' @param title Title of the style `"sheet"`.
#' @param block List with `project`, `institution`, `author`, `advisor`, `date`
#'   and `sheet` for the title block of the style `"sheet"`.
#' @param trial Trial plan for the style `"sheet"`: a data frame with the
#'   column `treatment` and the position (`row`, `col`), such as a field book
#'   of the package 'inti', or `list(treatments = 4, reps = 3)`.
#' @param qr Text or link for a QR code in the style `"sheet"`.
#' @param credits Write the data sources under the figure.
#' @param dpi Resolution used for the images.
#' @param zoom Scale of the main map: `1.5` is closer and `0.8` shows more around.
#' @param shift Movement of the view of the main map, as a fraction of its width
#'   and height: `c(0.1, 0)` looks further east and `c(0, 0.1)` further north.
#' @param images Data frame with more images placed anywhere: `file`, `x` and `y`
#'   in millimetres from the lower left corner and `width`, and optionally `site`
#'   (the name or number of a site) to join it with a line.
#' @param context Background of the country panel: `"none"`, `"satellite"`,
#'   `"relief"`, `"ocean"` or `"gray"`.
#' @param texts Data frame with your own texts: `text`, `x` and `y` in
#'   millimetres from the lower left corner, and optionally `size` and `color`.
#' @param words Texts to replace in the whole figure, for example
#'   `c("Legend" = "Key", "Luya" = "Luya (Amazonas)")`. An empty text removes it.
#' @param edit Changes of each piece, normally made with [maypi_edit()].
#' @return A list of options.
#' @export
#' @examples
#' str(maypi_options(north = "chakana", frame = "zebra"))
maypi_options <- function(focus = NULL, names = NULL, boundaries = NULL, detail = "auto", palette = "inkaverse", colors = NULL,
                          symbol = "pin", north = NULL, frame = "simple", connector = NULL, font = "Arial", size = 1, mask = NULL,
                          radius = NULL, rivers = FALSE, roads = FALSE, layers = NULL, notes = NULL, lens = NULL, dates = NULL,
                          title = NULL, block = list(), trial = NULL, qr = NULL, credits = TRUE, dpi = 300,
                          zoom = 1, shift = c(0, 0), context = NULL, texts = NULL, images = NULL, words = NULL, edit = list()) {
  one <- function(v, ok, what) if (!is.null(v) && (length(v) != 1L || !v %in% ok)) mp_stop("`", what, "` must be one of: ", paste(ok, collapse = ", "), ".")
  one(focus, c("country", "region", "province", "district"), "focus")
  one(palette, names(mp_palettes), "palette"); one(detail, c("auto", "low", "high"), "detail")
  one(symbol, c("pin", "circle", "star", "triangle", "square", "chakana"), "symbol")
  one(north, c("arrow", "rose", "cross", "circle", "chakana", "none"), "north")
  one(frame, c("simple", "double", "zebra", "antique", "corners"), "frame")
  one(context, c("none", "satellite", "relief", "ocean", "gray"), "context")
  if (!is.numeric(zoom) || length(zoom) != 1L || is.na(zoom) || zoom <= 0) mp_stop("`zoom` must be a positive number.")
  if (!is.numeric(shift) || length(shift) != 2L || anyNA(shift)) mp_stop("`shift` needs two numbers, for example c(0.1, 0).")
  if (!is.null(images) && !all(c("file", "x", "y", "width") %in% base::names(images))) mp_stop("`images` needs the columns file, x, y and width.")
  if (!is.null(words) && is.null(base::names(words))) mp_stop("`words` needs names, for example c(\"Legend\" = \"Key\").")
  if (!is.null(texts) && !all(c("text", "x", "y") %in% base::names(texts))) mp_stop("`texts` needs the columns text, x and y.")
  one(connector, c("lines", "curve", "arrow", "none"), "connector")
  if (!is.null(notes) && !all(c("lat", "lon", "text") %in% base::names(notes))) mp_stop("`notes` needs the columns lat, lon and text.")
  if (!is.null(lens)) {
    if (!all(c("lat", "lon") %in% base::names(lens))) mp_stop("`lens` needs the columns lat and lon.")
    if (is.null(lens$radius)) lens$radius <- NA_real_
    if (is.null(lens$title)) lens$title <- ""
  }
  if (!is.null(colors)) {
    bad <- setdiff(base::names(colors), base::names(mp_palettes$inkaverse))
    if (length(bad) || is.null(base::names(colors))) mp_stop("`colors` must have names: ", paste(base::names(mp_palettes$inkaverse), collapse = ", "), ".")
  }
  as.list(environment())[base::names(formals(maypi_options))]
}

# Detailed boundaries around the study unit, only where they can be seen.
mp_sharp <- function(a, units, f, o) {
  if (!is.null(o$boundaries) || o$detail != "auto" || length(a$iso) != 1L || f < 2L) return(a)
  z <- units[[f + 1]]; b <- mp_bbox(z); m <- c(b[3] - b[1], b[4] - b[2])
  box <- sf::st_as_sfc(sf::st_bbox(c(xmin = b[1] - 1.5 * m[1], ymin = b[2] - 1.5 * m[2], xmax = b[3] + 1.5 * m[1], ymax = b[4] + 1.5 * m[2]), crs = 4326))
  for (k in f:min(f + 1L, length(a$levels) - 1L)) {
    kk <- a$code[k + 1]; keep <- file.path(maypi_cache(), sprintf("near_%d_%s.rds", kk, if (nrow(z) > 3L) rlang::hash(z$gid) else gsub("[^A-Za-z0-9]+", "_", paste(z$gid, collapse = "_"))))
    h <- mp_memo(list("sharp", keep), if (file.exists(keep)) readRDS(keep) else tryCatch({
      if (!mp_light(a$iso, kk)) stop("large file")
      mp_say("Detailed boundaries, only the first time")
      h <- maypi_boundaries(a$iso, kk, "high"); h <- mp_planar(h[lengths(sf::st_intersects(mp_turn_if(h, a$turn), box)) > 0, ])
      saveRDS(h, keep); h
    }, error = function(e) NULL))
    if (!is.null(h) && all(units[[k + 1]]$gid %in% h$gid)) a$levels[[k + 1]] <- mp_turn_if(mp_unnamed(h), a$turn)
  }
  a
}
# Some countries have very large files: the light ones are used there.
mp_light <- function(iso, k, most = 3e7) {
  f <- sprintf("gadm41_%s_%d_pk.rds", iso, as.integer(k))
  if (file.exists(file.path(maypi_cache(), f))) return(TRUE)
  h <- mp_handle(20); curl::handle_setopt(h, nobody = TRUE)
  r <- curl::curl_fetch_memory(paste0("https://geodata.ucdavis.edu/gadm/gadm4.1/pck/", f), handle = h)
  n <- suppressWarnings(as.numeric(curl::parse_headers_list(r$headers)[["content-length"]]))
  r$status_code == 200 && length(n) == 1L && n < most
}

mp_level_names <- c("country", "region", "province", "district")

# Everything a style needs to know about the place.
mp_context <- function(s, o, style) {
  a <- mp_memo(list("admin", s$points[c("lat", "lon")], o$boundaries, o$detail == "high", o$lang), mp_admin(s$points, o$boundaries, if (o$detail == "high") "high" else "low", o$lang))
  if (length(a$turn)) { s$points$lon <- mp_turn_lon(s$points$lon, a$turn); if (!is.null(s$shape) && all(sf::st_dimension(s$shape) %in% 2)) s$shape <- mp_turn(s$shape, a$turn) }
  n <- length(a$levels) - 1L
  units <- lapply(seq_along(a$levels), function(k) a$levels[[k]][unique(a$hit[[k]]), ])
  alone <- which(vapply(units, nrow, 0L) == 1L) - 1L
  deep <- if (length(alone)) max(alone) else 0L
  # With sites in several regions the country is the main map.
  f <- switch(style, relief = max(min(1L, deep), deep - 1L), landcover = , inset = min(1L, deep), terrain = min(2L, deep), sites = min(n, deep + 1L), plot = deep, deep)
  if (!is.null(o$focus)) f <- min(n, match(o$focus, mp_level_names) - 1L)
  sharp <- mp_sharp(a, units, f, o)
  own <- as.list(o$names)
  if (!is.null(own)) for (k in seq_along(units)) { v <- own[[mp_level_names[k]]]; if (length(v) && !is.na(v) && nzchar(v) && nrow(units[[k]]) == 1L) for (w in list("a", "sharp")) {
    z <- get(w)$levels; z[[k]]$name[z[[k]]$gid %in% units[[k]]$gid] <- v; if (w == "a") a$levels <- z else sharp$levels <- z; units[[k]]$name <- v } }
  col <- mp_palettes[[o$palette]]; if (o$palette == "inkaverse") col <- utils::modifyList(col, mp_style_colors[[style]] %||% list()); col[names(o$colors)] <- as.list(o$colors)
  book <- new.env(); book$credit <- if (is.null(o$boundaries)) mp_credit("Boundaries: GADM 4.1", o$lang) else character()
  pts <- s$points; groups <- unique(pts$group[nzchar(pts$group)]); gc <- c(col$site, "#1F78B4", "#33A02C", "#FF9F1C", "#6A3D9A", "#00A6A6", "#B15928", "#E377C2")
  d <- list(pts = pts, shape = s$shape, world = a$world, iso = a$iso, turn = a$turn, levels = a$levels, unit = units, near = sharp$levels, fine = lapply(seq_along(units), function(k) sharp$levels[[k]][sharp$levels[[k]]$gid %in% units[[k]]$gid, ]), deep = deep, focus = f, col = col, symbol = o$symbol,
            groups = groups, group_col = gc[(seq_along(groups) - 1) %% length(gc) + 1], book = book)
  # Unit of each site in the level where the sites are apart.
  d$apart <- min(n, deep + 1L); d$where <- a$levels[[d$apart + 1]]$gid[a$hit[[d$apart + 1]]]; d$place <- a$levels[[d$apart + 1]]$name[a$hit[[d$apart + 1]]]
  d$tint <- if (length(groups)) d$group_col[match(pts$group, groups)] else rep(col$site, nrow(pts))
  d$tint[is.na(d$tint)] <- col$site
  d$credit <- function(x) book$credit <- unique(c(book$credit, mp_credit(x, o$lang)))
  d$name <- function(k) paste(units[[k + 1]]$name, collapse = ", ")
  d$full <- function(k) { u <- units[[k + 1]]; if (nrow(u) > 1L) paste(u$name, collapse = ", ") else mp_unit_label(u$name, if (k == 0) NA else u$type, o$lang) }
  d$type <- function(k) { t <- stats::na.omit(a$levels[[k + 1]]$type); t <- if (length(t)) names(sort(table(t), decreasing = TRUE))[1] else tools::toTitleCase(mp_level_names[k + 1]); if (o$lang == "en") t else unname(mp_types[[o$lang]][t]) %|na|% t }
  # Several countries, or sites in many regions, have their own style, with the
  # background of the one that was chosen.
  far <- if (nrow(pts) > 1L) function(d, o) {
    d$focus <- if (length(d$iso) > 1L) 0L else d$apart
    # The land cover of a whole country takes too long.
    b <- mp_bbox(mp_main_part(d$fine[[d$focus + 1]], pts)); wide <- (b[3] - b[1]) * (b[4] - b[2]) > 60
    o$background <- o$background %||% switch(style, relief = "elevation", landcover = if (wide) "elevation" else "landcover", terrain = "topographic", plot = , inset = , sheet = , cascade = "satellite")
    mp_style_sites(d, o)
  } else mp_style_simple
  d$fun <- if (f == 0L && !style %in% c("simple", "landcover", "sites")) far else switch(style, sites = mp_style_sites, cascade = mp_style_cascade, relief = mp_style_relief, landcover = if (n >= 1L && deep >= 1L) mp_style_landcover else far,
    terrain = mp_style_terrain, plot = mp_style_plot, inset = mp_style_inset, simple = mp_style_simple, sheet = mp_style_sheet)
  d
}

# Drawing ----------------------------------------------------------------------

# The basic devices of R only know their own families: there "sans" is used.
mp_font <- function(font, device = names(grDevices::dev.cur())) {
  if (device %in% c("pdf", "postscript", "xfig")) return(if (font %in% names(grDevices::pdfFonts())) font else "sans")
  if (.Platform$OS.type == "windows" && font == "Arial" && device %in% c("windows", "png", "jpeg", "tiff", "bmp", "win.metafile")) return("sans")
  mp_memo(list("font", font), mp_font_now(font))
}
mp_font_now <- function(font) {
  have <- tolower(unique(systemfonts::system_fonts()$family))
  if (tolower(font) %in% have || tolower(font) %in% tolower(systemfonts::registry_fonts()$family)) return(font)
  ok <- tryCatch(systemfonts::require_font(font, error = FALSE, verbose = FALSE), error = function(e) FALSE)
  if (isTRUE(ok)) font else "sans"
}

mp_foot <- function(x) isTRUE(x$options$credits) && isTRUE(x$foot) && length(x$data$book$credit) > 0
mp_height <- function(x) x$height + if (mp_foot(x)) 3.6 else 0

mp_draw <- function(x, scale = 1) {
  o <- x$options; W <- x$width; H <- mp_height(x); extra <- H - x$height; low <- x$low
  o$book$box <- list(); o$book$lines <- NULL; old <- mp_state$words; mp_state$words <- unlist(o$words)
  grid::pushViewport(grid::viewport(width = grid::unit(W * scale, "mm"), height = grid::unit(H * scale, "mm"), xscale = c(0, W), yscale = c(-low - extra, x$height - low),
                                    gp = mp_gp(cex = scale, lex = scale, fontfamily = mp_font(o$font))))
  on.exit({ grid::popViewport(); mp_state$words <- old })
  x$draw()
  mp_draw_images(o, low)
  t <- o$texts
  for (i in seq_len(NROW(t))) mp_label(o, paste0("text", i), t$x[i], t$y[i] - low, as.character(t$text[i]), (t$size[i] %||% 8) %|na|% 8, (t$color[i] %||% "black") %|na|% "black", "bold", h = 0, v = 0, halo = "white")
  if (extra > 0) { t <- paste(x$data$book$credit, collapse = " | "); mp_text(W - 1, -low - extra + 0.4, t, mp_fit(t, 4.6, W - 4), "#777777", h = 1, v = 0) }
  invisible(x)
}

#' @export
print.maypi <- function(x, ...) { plot(x, ...); invisible(x) }

#' @importFrom graphics plot
#' @export
plot.maypi <- function(x, newpage = TRUE, ...) {
  if (newpage) grid::grid.newpage()
  s <- grDevices::dev.size("in") * 25.4
  mp_draw(x, min(s[1] / x$width, s[2] / mp_height(x)))
  invisible(x)
}

#' Use the map inside other figures
#'
#' @param x A map made with [maypi()].
#' @return A grob for 'grid', 'cowplot', 'patchwork' or 'huito'. To draw it with
#'   [grDevices::pdf()] make the map with `font = "sans"`, or use
#'   [grDevices::cairo_pdf()].
#' @export
#' @examples
#' # Boundaries that come with the package 'sf', so no internet is needed
#' counties <- sf::st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)
#' m <- maypi(c(35.6, -79.8), name = "Station", style = "simple", background = "none",
#'            boundaries = counties)
#' g <- maypi_grob(m)
#' class(g)
maypi_grob <- function(x) {
  stopifnot(inherits(x, "maypi"))
  # Text is measured with the fonts of the system.
  grid::grid.grabExpr(mp_draw(x), width = x$width / 25.4, height = mp_height(x) / 25.4,
                      device = function(width, height) ragg::agg_capture(width = width, height = height, units = "in", res = 100))
}

#' Save the map
#'
#' @param x A map made with [maypi()], or a list of maps.
#' @param file File to write. With a list of maps, `pdf` makes one file with a page
#'   for each map and the other formats make numbered files. The extension sets the format: `png`, `tiff`,
#'   `jpg`, `pdf` or `svg`. With `gpkg` the layers are saved to open them in a
#'   geographic information system.
#' @param width Width of the figure in millimetres. The proportions are kept.
#'   Journals usually ask for 85 mm (one column) or 170 to 190 mm (two columns).
#' @param dpi Resolution of the image formats.
#' @return The file, invisibly.
#' @export
#' @examples
#' # Boundaries that come with the package 'sf', so no internet is needed
#' counties <- sf::st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)
#' m <- maypi(c(35.6, -79.8), name = "Station", style = "simple", background = "none",
#'            boundaries = counties)
#' maypi_save(m, file.path(tempdir(), "figure1.png"), dpi = 100)
maypi_save <- function(x, file, width = NULL, dpi = 300) {
  ext <- tolower(tools::file_ext(file))
  if (is.list(x) && !inherits(x, "maypi")) {
    stopifnot(length(x) > 0L, all(vapply(x, inherits, NA, "maypi")))
    if (ext != "pdf") return(invisible(vapply(seq_along(x), function(i) { f <- sprintf("%s_%d.%s", tools::file_path_sans_ext(file), i, ext); maypi_save(x[[i]], f, width, dpi); f }, "")))
    s <- if (is.null(width)) rep(1, length(x)) else width / vapply(x, `[[`, 0, "width")
    grDevices::cairo_pdf(file, max(s * vapply(x, `[[`, 0, "width")) / 25.4, max(s * vapply(x, mp_height, 0)) / 25.4, onefile = TRUE)
    on.exit(grDevices::dev.off())
    for (i in seq_along(x)) { grid::grid.newpage(); mp_draw(x[[i]], s[i]) }
    return(invisible(file))
  }
  stopifnot(inherits(x, "maypi"))
  if (ext == "gpkg") return(mp_write_layers(x, file))
  s <- if (is.null(width)) 1 else width / x$width
  w <- x$width * s / 25.4; h <- mp_height(x) * s / 25.4
  switch(ext,
    png = ragg::agg_png(file, w, h, units = "in", res = dpi, background = "white"),
    tif = , tiff = ragg::agg_tiff(file, w, h, units = "in", res = dpi, compression = "lzw", background = "white"),
    jpg = , jpeg = ragg::agg_jpeg(file, w, h, units = "in", res = dpi, quality = 95, background = "white"),
    pdf = grDevices::cairo_pdf(file, w, h),
    svg = svglite::svglite(file, w, h),
    mp_stop("The file must end in png, tiff, jpg, pdf, svg or gpkg."))
  on.exit(grDevices::dev.off())
  mp_draw(x, s)
  invisible(file)
}

mp_write_layers <- function(x, file) {
  d <- x$data; unlink(file)
  for (k in seq_along(d$levels)) sf::st_write(d$fine[[k]], file, mp_level_names[k], quiet = TRUE, append = FALSE)
  p <- mp_points(d$pts); p$name <- d$pts$label; p$group <- d$pts$group
  sf::st_write(p, file, "sites", quiet = TRUE, append = FALSE)
  if (!is.null(d$shape)) sf::st_write(sf::st_sf(id = seq_along(d$shape), geometry = d$shape), file, "study_area", quiet = TRUE, append = FALSE)
  invisible(file)
}

#' Figure caption with the data sources
#'
#' @param x A map made with [maypi()].
#' @param number Number of the figure.
#' @return A sentence ready for the paper.
#' @export
#' @examples
#' # Boundaries that come with the package 'sf', so no internet is needed
#' counties <- sf::st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)
#' m <- maypi(c(35.6, -79.8), name = "Station", style = "simple", background = "none",
#'            boundaries = counties)
#' maypi_caption(m)
#' maypi_caption(update(m, lang = "es"))
maypi_caption <- function(x, number = 1) {
  stopifnot(inherits(x, "maypi"))
  d <- x$data; l <- x$options$lang; k <- d$deep; many <- nrow(d$pts) > 1L
  place <- rev(vapply(0:k, d$full, "")); place <- place[nzchar(place)]
  # "distrito de Lonya Chico" inside the sentence.
  if (l != "en") place <- vapply(place, function(t) if (any(startsWith(t, paste0(mp_types[[l]], " de ")))) paste0(tolower(substr(t, 1, 1)), substring(t, 2)) else t, "")
  # Several countries are already named with each site.
  if (many && k == 0L && length(d$iso) > 1L) place <- character()
  site <- d$pts$label; one <- !many && nzchar(site[1])
  if (many) {
    same <- d$apart == k; site <- if (same) site else ifelse(nzchar(site), paste0(site, " (", d$place, ")"), d$place); site <- unique(site[nzchar(site)])
    if (length(site) > 12L) site <- if (same) character() else unique(d$place)
    if (length(site) > 12L) site <- character()
  } else site <- site[nzchar(site)]
  and <- switch(l, en = " and ", es = " y ", pt = " e ")
  site <- if (length(site) > 1L) paste0(paste(site[-length(site)], collapse = ", "), and, site[length(site)]) else site
  where <- if (many) paste0(if (length(site)) ": " else ", ", paste(c(site, place), collapse = ", ")) else if (l == "en") paste0(if (one) paste0(" (", site, ")"), " in ", paste(place, collapse = ", ")) else paste0(if (one) paste0(" (", site, ")"), ", ", paste(place, collapse = ", "))
  src <- paste(d$book$credit, collapse = "; ")
  out <- switch(l,
    en = sprintf("Figure %s. Location of the study %s%s. %s. Map made with the R package maypi.", number, if (many) "sites" else "area", where, src),
    es = sprintf("Figura %s. Ubicaci\u00f3n %s%s. %s. Mapa elaborado con el paquete de R maypi.", number, if (many) "de los sitios de estudio" else "del \u00e1rea de estudio", where, src),
    pt = sprintf("Figura %s. Localiza\u00e7\u00e3o %s%s. %s. Mapa elaborado com o pacote de R maypi.", number, if (many) "dos locais de estudo" else "da \u00e1rea de estudo", where, src))
  if (nzchar(src)) out else sub(". . ", ". ", out, fixed = TRUE)
}
