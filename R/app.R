#' Application to make maps without writing code
#'
#' Opens the application in the browser. Write the coordinates, choose a style
#' and create the map. Then every part can be dragged, resized, recoloured,
#' rewritten, replaced or removed with the mouse, and the figure is downloaded
#' as PNG, TIFF, PDF, SVG or JPG. The application also shows the R code that
#' makes the same map.
#'
#' @param cache Folder where the downloaded boundaries and images are kept, so
#'   the next maps are faster. Use [maypi_cache()] to change it.
#' @param launch.browser Open the browser.
#' @param ... Arguments for [shiny::runApp()], such as `port`.
#' @return No value, it runs the application.
#' @export
#' @examples
#' if (interactive()) {
#'   maypi_app()
#' }
maypi_app <- function(cache = getOption("maypi.cache", tools::R_user_dir("maypi", "cache")), launch.browser = TRUE, ...) {
  maypi_cache(cache)
  shiny::runApp(shiny::shinyAppDir(system.file("app", package = "maypi")), launch.browser = launch.browser, ...)
}

# What the editor needs to know about a map: size, options and pieces.
mp_canvas <- function(x) {
  H <- mp_height(x); o <- x$options; foot <- H - x$height; b <- x$data$book$box; words <- unlist(o$words)
  site <- x$data$pts$label; site[!nzchar(site)] <- paste(mp_t("study", o$lang), which(!nzchar(site)))
  now <- function(k) { v <- words[k]; if (length(v) && !is.na(v)) unname(v) else k }
  pieces <- lapply(names(b), function(id) {
    p <- b[[id]]; r <- p$rect; e <- o$edit[[id]]
    q <- list(id = id, kind = p$kind, label = p$label, text = now(p$label), x = r[1] / x$width, y = 1 - (r[2] + r[4] + x$low + foot) / H, w = r[3] / x$width, h = r[4] / H,
              scale = e$w %||% 1, edited = length(e) > 0, colors = as.list(p$colors))
    if (!is.null(p$shape)) q$shape <- p$shape
    k <- e$color %||% p$color
    if (!is.null(k) && !is.na(k)) q$color <- mp_hex(k)
    if (length(p$color_names)) q$names <- as.list(vapply(p$color_names, now, ""))
    if (grepl("^(photo|image)", id) || isTRUE(x$data$book$views) && grepl("^window", id)) q$link <- mp_site_of(o, id)
    if (length(p$items)) q$items <- lapply(p$items, function(k) list(key = k, text = now(k)))
    q
  })
  list(width = x$width, height = H, pieces = pieces, sites = as.list(site),
       options = list(style = x$style, focus = o$focus %||% "", rivers = o$rivers, roads = o$roads, font = o$font, title = o$title %||% "", lang = o$lang, symbol = o$symbol, connector = o$connector, palette = o$palette, north = o$north, background = o$background %||% "", zoom = o$zoom, frame = o$frame, context = o$context, radius = o$radius, colors = x$data$col))
}

# R code that makes the same map.
mp_code <- function(a) {
  a <- a[!vapply(a, function(v) is.null(v) || identical(v, FALSE) || (is.list(v) && !length(v)), NA)]
  short <- function(v) if (is.data.frame(v)) { v[] <- lapply(v, short); v } else if (is.character(v)) { k <- file.exists(v); v[k] <- basename(v[k]); v } else if (is.list(v) && !is.data.frame(v)) lapply(v, short) else if (is.numeric(v)) round(v, 5) else v
  write <- function(v) if (is.data.frame(v)) sprintf("data.frame(%s)", paste(vapply(names(v), function(n) paste(n, "=", paste(deparse(v[[n]], width.cutoff = 500L), collapse = "")), ""), collapse = ",\n    ")) else paste(deparse(v, width.cutoff = 100L), collapse = "\n    ")
  part <- vapply(names(a), function(n) paste0("  ", n, " = ", write(short(a[[n]]))), "")
  paste0("library(maypi)\n\nm <- maypi(\n", paste(part, collapse = ",\n"), "\n)\nmaypi_save(m, \"figure1.png\", dpi = 300)\nmaypi_caption(m)")
}

# The colour picker of the browser only understands #RRGGBB.
mp_hex <- function(x) { v <- grDevices::col2rgb(x); grDevices::rgb(v[1], v[2], v[3], maxColorValue = 255) }

# Look of the application and the planet where the sites are chosen.
mp_theme <- function() bslib::bs_theme(version = 5, primary = "#286A8A")
mp_world <- function() {
  m <- leaflet::leaflet(options = leaflet::leafletOptions(zoomControl = FALSE, minZoom = 2, maxZoom = 18, worldCopyJump = TRUE, zoomSnap = 0.25))
  m <- leaflet::addProviderTiles(m, "Esri.WorldImagery")
  m <- leaflet::addTiles(m, "https://services.arcgisonline.com/ArcGIS/rest/services/Reference/World_Boundaries_and_Places/MapServer/tile/{z}/{y}/{x}")
  leaflet::setView(m, -52, 2, 3)
}

# All the pages of the application: one PDF or a zip with one file for each page.
mp_save_all <- function(maps, file, format, width = NULL, dpi = 300) {
  if (format == "pdf") { f <- tempfile(fileext = ".pdf"); maypi_save(maps, f, width, dpi); return(invisible(file.copy(f, file, overwrite = TRUE))) }
  d <- tempfile("maypi_pages"); dir.create(d); on.exit(unlink(d, recursive = TRUE))
  f <- maypi_save(maps, file.path(d, paste0("maypi.", format)), width, dpi)
  zip::zip(file, basename(f), root = d); invisible(TRUE)
}
