# Every part of the figure is a piece with a name, so it can be moved, resized,
# recoloured, rewritten or removed without touching the rest.
mp_state <- new.env(parent = emptyenv())
mp_state$memo <- new.env(parent = emptyenv())

# Keep results in memory: moving a piece must not download or compute again.
mp_memo <- function(key, expr) {
  k <- rlang::hash(key)
  if (!is.null(mp_state$memo[[k]])) return(mp_state$memo[[k]])
  if (length(ls(mp_state$memo)) > 150L) mp_state$memo <- new.env(parent = emptyenv())
  v <- expr
  if (!is.null(v)) assign(k, v, envir = mp_state$memo)
  v
}

mp_edit_of <- function(o, id) {
  e <- o$edit[[id]]
  list(dx = e$dx %||% 0, dy = e$dy %||% 0, w = e$w %||% 1, h = e$h %||% e$w %||% 1, color = e$color)
}
mp_off <- function(o, id) isTRUE(o$edit[[id]]$hide)

# Shape of a photo, a close view or a small map. It travels with the rectangle.
mp_shapes <- c("square", "rounded", "round")
mp_shape_of <- function(o, id, default = "square") o$edit[[id]]$shape %||% default
mp_shape <- function(r) attr(r, "shape") %||% "square"

# Position of a piece after the changes of the user. The top left corner is fixed.
# A round piece starts as a circle in the middle of its place.
mp_place <- function(o, id, r) {
  e <- mp_edit_of(o, id); s <- mp_shape_of(o, id)
  if (s == "round") { m <- min(r[3:4]); r <- c(r[1] + (r[3] - m) / 2, r[2] + (r[4] - m) / 2, m, m) }
  h <- r[4] * e$h
  q <- c(r[1] + e$dx, r[2] + r[4] + e$dy - h, r[3] * e$w, h)
  if (s != "square") attr(q, "shape") <- s
  q
}

# Outline of a rectangle with its shape, `grow` millimetres larger.
mp_shape_xy <- function(r, grow = 0) {
  x <- r[1] - grow; y <- r[2] - grow; w <- r[3] + 2 * grow; h <- r[4] + 2 * grow
  if (mp_shape(r) == "round") { t <- seq(0, 2 * pi, length.out = 121)[-121]; return(cbind(x + w / 2 * (1 + cos(t)), y + h / 2 * (1 + sin(t)))) }
  if (mp_shape(r) == "square") return(cbind(x + c(0, w, w, 0), y + c(0, 0, h, h)))
  k <- mp_curve(r) + grow; t <- seq(0, pi / 2, length.out = 12)
  arc <- function(cx, cy, from) cbind(cx + k * cos(from + t), cy + k * sin(from + t))
  rbind(arc(x + w - k, y + h - k, 0), arc(x + k, y + h - k, pi / 2), arc(x + k, y + k, pi), arc(x + w - k, y + k, 3 * pi / 2))
}
mp_curve <- function(r) 0.12 * min(r[3:4])
mp_outline <- function(r, fill = NA, col = "black", lwd = 0.7, grow = 0) { k <- mp_shape_xy(r, grow); mp_poly(k[, 1], k[, 2], fill, col, lwd) }
# Clipping of a viewport placed on the rectangle.
mp_clip_to <- function(r) {
  if (mp_shape(r) == "square") return("on")
  k <- mp_shape_xy(r); grid::polygonGrob((k[, 1] - r[1]) / r[3], (k[, 2] - r[2]) / r[4], gp = grid::gpar(fill = "black", col = NA))
}

mp_seen <- function(o, id, r, kind, label = "", items = NULL, colors = NULL, color = NULL, color_names = NULL, shape = NULL) {
  if (!is.null(id)) o$book$box[[id]] <- list(rect = as.numeric(r), kind = kind, label = label, items = items, colors = colors, color = color, color_names = color_names, shape = shape)
  invisible()
}

# Texts rewritten by the user. An empty text removes it.
mp_word <- function(x) {
  w <- mp_state$words
  if (is.null(w) || !length(x)) return(x)
  i <- match(x, names(w))
  ifelse(is.na(i), x, unname(w)[i])
}

mp_label <- function(o, id, x, y, label, size, col = "black", face = "plain", h = 0.5, v = 0.5, halo = NULL, hw = 0.32, room = NULL) {
  txt <- mp_word(label)
  if (mp_off(o, id) || !length(txt) || is.na(txt) || !nzchar(txt)) return(invisible())
  if (!is.null(room)) size <- mp_fit(txt, size, room, face)
  ln <- strsplit(txt, "\n", fixed = TRUE)[[1]]
  w <- max(mp_wide(ln, size, face)); t <- size * 0.36 * (1 + 1.12 * (length(ln) - 1))
  e <- mp_edit_of(o, id); r <- mp_place(o, id, c(x - h * w, y - v * t, w, t))
  mp_text(r[1] + r[3] / 2, r[2] + r[4] / 2, txt, size * e$w, e$color %||% col, face, halo = halo, hw = hw)
  mp_seen(o, id, r + c(-0.5, -0.5, 1, 1), "text", label, color = e$color %||% col)
  invisible(r)
}

mp_put_north <- function(o, x, y, s, halo = NULL) {
  if (is.null(o$north) || o$north == "none" || mp_off(o, "north")) return(invisible())
  e <- mp_edit_of(o, "north"); r <- mp_place(o, "north", c(x - s / 2, y - s * 0.56, s, s * 1.12))
  mp_north(r[1] + r[3] / 2, r[2] + r[4] / 2, s * min(e$w, e$h), o$north, o$lang, e$color %||% "black", halo)
  mp_seen(o, "north", r, "north")
}

mp_put_scale <- function(o, p, x, y, room, size) {
  if (mp_off(o, "scale")) return(invisible())
  e <- mp_edit_of(o, "scale"); r <- mp_place(o, "scale", c(x - 1, y - 0.5, mp_scale_width(p, room), 5.4))
  mp_scale(p, r[1] + 1, r[2] + 0.5, room * e$w, size * sqrt(e$w), e$color %||% "black")
  mp_seen(o, "scale", c(r[1], r[2], mp_scale_width(p, room * e$w), r[4]), "scale")
}

mp_legend_words <- function(blocks) {
  b <- lapply(blocks, function(k) {
    k <- lapply(k, function(i) { if (i$type == "ramp") i$title <- mp_word(i$title) else i$label <- mp_word(i$label); i })
    k[vapply(k, function(i) i$type == "ramp" || (!is.na(i$label) && nzchar(i$label)), NA)]
  })
  b[lengths(b) > 0]
}
mp_put_legend <- function(o, x, top, blocks, size, width = NULL) {
  items <- c(mp_t("legend", o$lang), unlist(lapply(blocks, function(b) vapply(b, function(i) if (i$type == "ramp") i$title else i$label, ""))))
  blocks <- mp_legend_words(blocks)
  if (mp_off(o, "legend") || !length(blocks)) return(invisible())
  e <- mp_edit_of(o, "legend"); title <- mp_word(mp_t("legend", o$lang)); if (!nzchar(title)) title <- NULL
  x <- x + e$dx; top <- top + e$dy
  z <- mp_legend(x, top, blocks, size * e$w, title, fill = e$color %||% "white", width = if (is.null(width)) NULL else width * e$w)
  mp_seen(o, "legend", c(x, top - z[2], z[1], z[2]), "legend", items = unique(items))
}
mp_legend_room <- function(o, blocks, size) {
  b <- mp_legend_words(blocks); if (!length(b) || mp_off(o, "legend")) return(NULL)
  mp_legend_size(b, size, mp_word(mp_t("legend", o$lang)))
}

# Photos ------------------------------------------------------------------------

# Photos side by side, `most` in each line. `which` are the photos to place.
mp_photo_row <- function(o, r, gap = 1.2, which = seq_along(o$photos), most = 4) {
  m <- length(which); if (!m) return(list())
  k <- mp_photo_grid(m, most); h <- (r[4] - gap * (k[1] - 1)) / k[1]; w <- min((r[3] - gap * (k[2] - 1)) / k[2], 1.75 * h)
  out <- lapply(seq_len(m), function(i) {
    line <- (i - 1) %/% k[2]; j <- (i - 1) %% k[2]; here <- min(k[2], m - line * k[2]); x <- r[1] + (r[3] - here * w - gap * (here - 1)) / 2
    id <- paste0("photo", which[i]); q <- mp_place(o, id, c(x + j * (w + gap), r[2] + r[4] - (line + 1) * h - line * gap, w, h))
    if (!mp_off(o, id)) list(id = id, rect = q, img = mp_photo(o$photos[which[i]], q[3] / q[4]), line = line)
  })
  out[lengths(out) > 0]
}
mp_photo_grid <- function(n, most = 4) { k <- ceiling(n / most); c(k, ceiling(n / k)) }

# Site joined to an image: the one of the photo or the one the user chose.
mp_site_of <- function(o, id) {
  k <- o$edit[[id]]$link; i <- suppressWarnings(as.integer(sub("^[a-z]+", "", id))); at <- o$book$at
  if (is.null(k) && NROW(at) > 1L) k <- if (startsWith(id, "photo")) o$photo_site[i] else if (startsWith(id, "window")) i
  if (is.null(k) && startsWith(id, "image")) k <- mp_image_site(o, i)
  if (length(k) != 1L || is.na(k) || k < 1L || k > NROW(at)) 0L else as.integer(k)
}
mp_image_site <- function(o, i) { v <- o$images$site[i]; if (is.null(v) || is.na(v)) return(0L); k <- match(as.character(v), o$book$label); if (is.na(k)) suppressWarnings(as.integer(v)) else k }

# One line for each site: the closest of its images, or the ones the user joined.
mp_tied <- function(o, row) {
  k <- vapply(row, function(q) mp_site_of(o, q$id), 0L); own <- vapply(row, function(q) !is.null(o$edit[[q$id]]$link), NA)
  far <- vapply(seq_along(row), function(i) if (k[i]) { r <- row[[i]]$rect; a <- o$book$at[k[i], ]; sqrt(sum((c(r[1] + r[3] / 2, r[2] + r[4] / 2) - a)^2)) } else Inf, 0)
  row[k > 0L & (own | vapply(seq_along(row), function(i) i == which(k == k[i] & far == min(far[k == k[i]]))[1], NA))]
}

# Line from a site to its image, drawn under the image.
mp_tie <- function(o, id, r, round = FALSE) {
  k <- mp_site_of(o, id); if (!k || o$connector == "none") return(invisible())
  a <- o$book$at[k, ]; m <- c(r[1] + r[3] / 2, r[2] + r[4] / 2)
  if (a[1] > r[1] && a[1] < r[1] + r[3] && a[2] > r[2] && a[2] < r[2] + r[4]) return(invisible())
  b <- if (round) { v <- a - m; m + v / sqrt(sum(v^2)) * min(r[3:4]) / 2 } else mp_side(r, a)
  col <- o$book$tint[k]
  if (o$connector == "lines") { mp_line(c(a[1], b[1]), c(a[2], b[2]), "white", 2.8); mp_line(c(a[1], b[1]), c(a[2], b[2]), col, 1.3) } else mp_join(a, b, o$connector, col, 1.3)
}

# Small boxes along the lines, so the names are not written over them.
mp_tie_boxes <- function(o, row) {
  if (o$connector == "none") return(NULL)
  do.call(rbind, lapply(mp_tied(o, row), function(q) {
    k <- mp_site_of(o, q$id)
    a <- o$book$at[k, ]; b <- mp_side(q$rect, a); t <- seq(0, 1, length.out = max(2, ceiling(sqrt(sum((b - a)^2)) / 1.5)))
    x <- a[1] + t * (b[1] - a[1]); y <- a[2] + t * (b[2] - a[2]); cbind(x - 0.8, y - 0.8, x + 0.8, y + 0.8)
  }))
}

# Images placed anywhere by the user.
mp_draw_images <- function(o, low = 0) {
  z <- o$images
  for (i in seq_len(NROW(z))) {
    id <- paste0("image", i); if (mp_off(o, id)) next
    f <- as.character(z$file[i]); w <- as.numeric(z$width[i])
    r <- mp_place(o, id, c(as.numeric(z$x[i]), as.numeric(z$y[i]) - low, w, w / mp_ratio(f)))
    mp_tie(o, id, r); mp_image(mp_photo(f, r[3] / r[4]), r); mp_outline(r); mp_seen(o, id, r, "photo", shape = mp_shape(r))
  }
}
mp_ratio <- function(f) mp_memo(list("ratio", f, file.mtime(f)), {
  i <- tryCatch(magick::image_info(magick::image_orient(magick::image_read(f)[1])), error = function(e) mp_stop("The photo could not be read: ", basename(f)))
  i$width / i$height
})

mp_draw_photos <- function(o, row, border = 0) {
  for (q in mp_tied(o, row)) mp_tie(o, q$id, q$rect)
  if (border > 0) for (q in row) mp_outline(q$rect, "white", "black", 0.5, border)
  for (q in row) { mp_image(q$img, q$rect); mp_outline(q$rect); mp_seen(o, q$id, q$rect, "photo", shape = mp_shape(q$rect)) }
}
mp_round <- function(o, id, img, x, y, r, kind = "photo", col = "black", lwd = 1.5) {
  if (is.null(img) || mp_off(o, id)) return(NULL)
  q <- mp_place(o, id, c(x - r, y - r, 2 * r, 2 * r)); r <- min(q[3:4]) / 2; x <- q[1] + q[3] / 2; y <- q[2] + q[4] / 2
  list(id = id, img = img, x = x, y = y, r = r, kind = kind, col = col, lwd = lwd, shape = mp_shape_of(o, id, "round"))
}
mp_draw_round <- function(o, w) {
  if (is.null(w)) return(invisible())
  if (w$shape != "round") {
    q <- mp_window_rect(w); if (w$col == "white") mp_outline(q, "white", "black", 1, 0.5)
    mp_image(w$img, q); mp_outline(q, NA, w$col, w$lwd); return(mp_seen(o, w$id, q, w$kind, shape = w$shape))
  }
  if (w$col == "white") mp_circle(w$x, w$y, w$r + 0.5, "white", NA)
  mp_image(w$img, c(w$x - w$r, w$y - w$r, 2 * w$r, 2 * w$r)); mp_circle(w$x, w$y, w$r, NA, w$col, w$lwd)
  if (w$col == "white") mp_circle(w$x, w$y, w$r + 0.5, NA, "black", 1)
  mp_seen(o, w$id, c(w$x - w$r, w$y - w$r, 2 * w$r, 2 * w$r), w$kind, shape = "round")
}
mp_window_rect <- function(w) structure(c(w$x - w$r, w$y - w$r, 2 * w$r, 2 * w$r), shape = w$shape)

# Photos in a row under the map, for the styles without their own place for them.
mp_with_photos <- function(m, o, which = seq_along(o$photos)) {
  n <- length(which)
  if (!n) return(m)
  k <- mp_photo_grid(n); h <- min(42, 0.68 * (m$W - 1.5 * (k[2] - 1) - 2) / k[2]); all <- k[1] * h + 1.5 * (k[1] - 1)
  row <- mp_photo_row(o, c(1, -all - 1.5, m$W - 2, all), 1.5, which)
  first <- m$draw
  m$draw <- function() { first(); mp_draw_photos(o, row) }
  m$low <- all + 2.5
  m
}

#' Pieces of a map and how to change them
#'
#' Every part of the figure (panels, legend, north arrow, scale bar, photos,
#' names and titles) is a piece. `maypi_pieces()` lists them with their position
#' in millimetres and `maypi_edit()` moves, resizes, recolours, rewrites or
#' removes one of them. The application uses the same functions when a piece is
#' dragged with the mouse.
#'
#' @param x A map made with [maypi()].
#' @param piece Name of the piece, see `maypi_pieces()`.
#' @param dx,dy Movement in millimetres, to the right and up.
#' @param w,h Change of size: `1` keeps it, `1.5` is 50% larger. `h` is only
#'   used by panels and photos.
#' @param color New colour.
#' @param text New text of a name or title.
#' @param shape Shape of a photo, a close view or a small map: `"square"`,
#'   `"rounded"` or `"round"`.
#' @param hide `TRUE` removes the piece and `FALSE` brings it back.
#' @return `maypi_pieces()` gives a data frame and `maypi_edit()` a new map.
#' @export
#' @examples
#' # Boundaries that come with the package 'sf', so no internet is needed
#' counties <- sf::st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)
#' m <- maypi(c(35.6, -79.8), name = "Station", style = "simple", background = "none",
#'            boundaries = counties)
#' maypi_pieces(m)
#' m <- maypi_edit(m, "north", dx = -5, dy = -5, w = 1.3)
#' maypi_edit(m, "legend", hide = TRUE)
maypi_edit <- function(x, piece, dx = NULL, dy = NULL, w = NULL, h = NULL, color = NULL, text = NULL, hide = NULL, shape = NULL) {
  stopifnot(inherits(x, "maypi"))
  ed <- x$options$edit; words <- x$options$words
  known <- maypi_pieces(x)
  if (!piece %in% c(known$piece, names(ed))) mp_stop("There is no piece \"", piece, "\". Pieces: ", paste(known$piece, collapse = ", "), ".")
  if (!is.null(text)) words[known$label[match(piece, known$piece)]] <- text
  if (!is.null(shape)) {
    shape <- rlang::arg_match0(shape, mp_shapes)
    if (is.null(x$data$book$box[[piece]]$shape)) mp_stop("The shape can be changed in photos, close views and small maps.")
  }
  new <- list(dx = dx, dy = dy, w = w, h = h, color = color, hide = hide, shape = shape)
  ed[[piece]] <- utils::modifyList(ed[[piece]] %||% list(), new[!vapply(new, is.null, NA)])
  stats::update(x, edit = ed, words = words)
}

#' @rdname maypi_edit
#' @export
maypi_pieces <- function(x) {
  stopifnot(inherits(x, "maypi"))
  if (!length(x$data$book$box)) { f <- tempfile(fileext = ".png"); on.exit(unlink(f)); maypi_save(x, f, dpi = 50) }
  b <- x$data$book$box
  r <- vapply(b, function(k) k$rect, numeric(4))
  data.frame(piece = names(b), kind = vapply(b, `[[`, "", "kind"), label = vapply(b, `[[`, "", "label"),
             x = round(r[1, ], 1), y = round(r[2, ] + x$low, 1), width = round(r[3, ], 1), height = round(r[4, ], 1), row.names = NULL)
}
