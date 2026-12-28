mp_x <- function(p, lon) p$rect[1] + (lon - p$ext[1]) / (p$ext[2] - p$ext[1]) * p$rect[3]
mp_y <- function(p, lat) p$rect[2] + (lat - p$ext[3]) / (p$ext[4] - p$ext[3]) * p$rect[4]

# Geometry in millimetres of the canvas.
mp_on_page <- function(p, g) {
  s <- c(p$rect[3] / (p$ext[2] - p$ext[1]), p$rect[4] / (p$ext[4] - p$ext[3]))
  g <- sf::st_set_crs(sf::st_geometry(g), NA)
  (g - c(p$ext[1], p$ext[3])) * matrix(c(s[1], 0, 0, s[2]), 2) + c(p$rect[1], p$rect[2])
}

# Extent with the shape of the panel that holds a box. `pad` is bottom, left, top, right.
mp_extent <- function(box, w, h, pad = 0.06) {
  pad <- rep(pad, length.out = 4); box <- as.numeric(box)
  k <- cos((box[2] + box[4]) / 2 * pi / 180)
  W <- w * (1 - pad[2] - pad[4]); H <- h * (1 - pad[1] - pad[3])
  s <- max((box[3] - box[1]) * k / W, (box[4] - box[2]) / H, 1e-7)
  cx <- (box[1] + box[3]) / 2 + (pad[4] - pad[2]) / 2 * w * s / k; cy <- (box[2] + box[4]) / 2 + (pad[3] - pad[1]) / 2 * h * s
  e <- c(cx - w * s / k / 2, cx + w * s / k / 2, cy - h * s / 2, cy + h * s / 2)
  if (e[3] < -89) e[3:4] <- e[3:4] + (-89 - e[3])
  if (e[4] > 89) e[3:4] <- e[3:4] - (e[4] - 89)
  e
}
mp_box_around <- function(lon, lat, m) {
  d <- m / 111320
  c(min(lon) - d / cos(mean(lat) * pi / 180), min(lat) - d, max(lon) + d / cos(mean(lat) * pi / 180), max(lat) + d)
}

# Keep only what falls in the panel and remove vertices nobody can see.
mp_clip <- function(g, p, simplify = TRUE) {
  g <- sf::st_geometry(g)
  if (!length(g)) return(g)
  mp_memo(list("clip", g, p$ext, p$rect[3], simplify), mp_clip_now(g, p, simplify))
}
mp_clip_now <- function(g, p, simplify) {
  e <- p$ext; dx <- 0.04 * (e[2] - e[1]); dy <- 0.04 * (e[4] - e[3])
  mp_planar({
    b <- sf::st_as_sfc(sf::st_bbox(c(xmin = e[1] - dx, ymin = e[3] - dy, xmax = e[2] + dx, ymax = e[4] + dy), crs = sf::st_crs(g)))
    g <- g[lengths(sf::st_intersects(g, b)) > 0]
    if (!length(g)) return(g)
    if (simplify) { q <- sf::st_simplify(g, dTolerance = (e[2] - e[1]) / p$rect[3] * 0.05); q[sf::st_is_empty(q)] <- g[sf::st_is_empty(q)]; g <- q }
    out <- tryCatch(sf::st_intersection(g, b), error = function(x) tryCatch(sf::st_intersection(sf::st_make_valid(g), b), error = function(y) g))
    out[!sf::st_is_empty(out)]
  })
}

mp_draw_area <- function(g, fill = NA, col = "black", lwd = 0.5, lty = 1) {
  if (!length(g)) return(invisible())
  g <- sf::st_geometry(g); g <- g[sf::st_dimension(g) == 2]
  if (!length(g)) return(invisible())
  g <- mp_planar(sf::st_collection_extract(g, "POLYGON"))
  xy <- sf::st_coordinates(sf::st_cast(g, "MULTIPOLYGON"))
  ring <- interaction(xy[, "L3"], xy[, "L2"], xy[, "L1"], drop = TRUE, lex.order = TRUE)
  grid::grid.path(mm(xy[, 1]), mm(xy[, 2]), id = as.integer(ring), pathId = as.integer(factor(xy[, "L3"])), rule = "evenodd",
                  gp = mp_gp(fill = fill, col = col, lwd = lwd, lty = lty, linejoin = "round"))
}
mp_draw_line <- function(g, col = "#3B8BD0", lwd = 0.7, lty = 1) {
  g <- sf::st_geometry(g); g <- g[!sf::st_is_empty(g) & sf::st_dimension(g) == 1]
  if (!length(g)) return(invisible())
  xy <- sf::st_coordinates(sf::st_cast(g, "MULTILINESTRING"))
  grid::grid.polyline(mm(xy[, 1]), mm(xy[, 2]), id = as.integer(interaction(xy[, "L2"], xy[, "L1"], drop = TRUE)), gp = mp_gp(col = col, lwd = lwd, lty = lty, linejoin = "round"))
}

# White everywhere except inside a shape.
mp_draw_mask <- function(g, e, fill = "white") {
  xy <- sf::st_coordinates(sf::st_cast(sf::st_geometry(g), "MULTIPOLYGON"))
  id <- as.integer(interaction(xy[, "L3"], xy[, "L2"], xy[, "L1"], drop = TRUE))
  dx <- e[2] - e[1]; dy <- e[4] - e[3]
  bx <- c(e[1] - dx, e[2] + dx, e[2] + dx, e[1] - dx); by <- c(e[3] - dy, e[3] - dy, e[4] + dy, e[4] + dy)
  grid::grid.path(mm(c(bx, xy[, 1])), mm(c(by, xy[, 2])), id = c(rep(1L, 4), id + 1L), rule = "evenodd", gp = mp_gp(fill = fill, col = NA))
}

# Draw a map panel. `layers` are drawn in order over the background.
mp_panel <- function(p, o) {
  if (is.null(p) || isTRUE(p$hide)) return(invisible())
  mp_seen(o, p$id, p$rect, "panel", colors = p$colors, color_names = p$color_names, shape = if (p$id %in% c("country", "region")) mp_shape(p$rect))
  r <- p$rect; e <- p$ext
  size <- (p$tick_size %||% 5) * o$size
  grid::pushViewport(grid::viewport(mm(r[1]), mm(r[2]), mm(r[3]), mm(r[4]), just = c("left", "bottom"), xscale = e[1:2], yscale = e[3:4], clip = mp_clip_to(r)))
  grid::grid.rect(gp = mp_gp(fill = p$fill %||% "white", col = NA))
  under <- vapply(p$layers, function(l) isTRUE(l$under), NA)
  paint <- function(l) if (identical(l$kind, "line")) mp_draw_line(l$g, l$col, l$lwd %||% 0.6, l$lty %||% 1) else mp_draw_area(l$g, l$fill %||% NA, l$col %||% NA, l$lwd %||% 0.5, l$lty %||% 1)
  for (l in p$layers[under]) paint(l)
  if (!is.null(p$bg)) grid::grid.raster(p$bg, mm(mean(e[1:2])), mm(mean(e[3:4])), mm(e[2] - e[1]), mm(e[4] - e[3]), interpolate = TRUE)
  if (!is.null(p$mask)) mp_draw_mask(p$mask, e)
  grid::popViewport()
  if (isTRUE(p$grid)) {
    bx <- mp_breaks(e[1], e[2], r[3], "x", size, o$lang)$at; by <- mp_breaks(e[3], e[4], r[4], "y", size, o$lang)$at
    for (v in mp_x(p, bx)) mp_line(c(v, v), r[2] + c(0, r[4]), p$grid_col %||% "#00000022", 0.45)
    for (v in mp_y(p, by)) mp_line(r[1] + c(0, r[3]), c(v, v), p$grid_col %||% "#00000022", 0.45)
  }
  grid::pushViewport(grid::viewport(mm(r[1]), mm(r[2]), mm(r[3]), mm(r[4]), just = c("left", "bottom"), xscale = e[1:2], yscale = e[3:4], clip = mp_clip_to(r)))
  for (l in p$layers[!under]) paint(l)
  grid::popViewport()
  t <- if (length(p$ticks) && mp_shape(r) != "round") mp_ticks(p, size, o$lang) else list()
  mp_frame(r, p$frame %||% "simple", t$x, t$y, lwd = p$lwd %||% 0.8)
  invisible(p)
}

# Names of the units that have room for them.
mp_names <- function(p, z, size = 5.5, col = "black", halo = "white", face = "plain", upper = FALSE, avoid = NULL, o = list(), tight = 1) {
  if (is.null(z) || !nrow(z) || isTRUE(p$hide)) return(invisible(avoid))
  g <- mp_planar({
    b <- sf::st_as_sfc(sf::st_bbox(c(xmin = unname(p$ext[1]), ymin = unname(p$ext[3]), xmax = unname(p$ext[2]), ymax = unname(p$ext[4])), crs = 4326))
    k <- lengths(sf::st_intersects(z, b)) > 0; z <- z[k, ]
    if (!nrow(z)) return(invisible(avoid))
    tryCatch(sf::st_intersection(sf::st_geometry(z), b), error = function(e) sf::st_geometry(z))
  })
  if (length(g) != nrow(z)) g <- sf::st_geometry(z)
  g <- mp_on_page(p, g); lab <- if (upper) toupper(z$name) else z$name
  big <- order(as.numeric(sf::st_area(g)), decreasing = TRUE); used <- avoid %||% matrix(numeric(), 0, 4)
  for (i in big) {
    if (is.na(lab[i]) || !nzchar(lab[i]) || sf::st_is_empty(g[i])) next
    q <- tryCatch(mp_planar(sf::st_cast(sf::st_cast(g[i], "MULTIPOLYGON"), "POLYGON")), error = function(e) NULL)
    if (is.null(q)) next
    q <- q[which.max(as.numeric(sf::st_area(q)))]
    in_r <- mp_planar(sf::st_inscribed_circle(q, dTolerance = 0.3)); in_r <- in_r[!sf::st_is_empty(in_r)]; if (!length(in_r)) next
    b <- sf::st_bbox(in_r[1]); cc <- c((b[1] + b[3]) / 2, (b[2] + b[4]) / 2); rad <- (b[3] - b[1]) / 2
    key <- lab[i]; txt <- mp_word(key); if (!nzchar(txt)) next
    w <- mp_wide(txt, size, face); h <- size * 0.36
    if (w > 2.6 * rad * tight && grepl(" ", txt)) { ln <- mp_wrap(txt, size, 2.2 * rad, face); txt <- paste(ln, collapse = "\n"); w <- max(mp_wide(ln, size, face)); h <- h * length(ln) * 1.1 }
    if (w > 2.9 * rad * tight || h > 2 * rad * tight) next
    bx <- mp_free(q, cc, w, h, used, p$rect); if (is.null(bx)) next
    if (bx[1] < p$rect[1] + 0.5 || bx[3] > p$rect[1] + p$rect[3] - 0.5 || bx[2] < p$rect[2] + 0.5 || bx[4] > p$rect[2] + p$rect[4] - 0.5) next
    used <- rbind(used, bx + c(-0.6, -0.4, 0.6, 0.4))
    id <- paste0("name-", p$id, "-", z$gid[i]); if (mp_off(o, id)) next
    e <- mp_edit_of(o, id); r <- mp_place(o, id, c(bx[1:2], w, h))
    mp_text(r[1] + r[3] / 2, r[2] + r[4] / 2, txt, size * e$w, e$color %||% col, face, halo = halo)
    mp_seen(o, id, r + c(-0.5, -0.5, 1, 1), "text", key, color = e$color %||% col)
  }
  invisible(used)
}

# Place for a name: the centre of the unit or, when it is taken, the closest
# free place inside the unit.
mp_free <- function(q, cc, w, h, used, rect) {
  box <- function(a) cbind(a[, 1] - w / 2, a[, 2] - h / 2, a[, 1] + w / 2, a[, 2] + h / 2)
  taken <- function(b) if (nrow(used)) vapply(seq_len(nrow(b)), function(i) any(used[, 1] < b[i, 3] + 0.8 & used[, 3] > b[i, 1] - 0.8 & used[, 2] < b[i, 4] + 0.4 & used[, 4] > b[i, 2] - 0.4), NA) else rep(FALSE, nrow(b))
  b <- box(matrix(cc, 1)); if (!taken(b)) return(b[1, ])
  e <- as.numeric(sf::st_bbox(q)); g <- as.matrix(expand.grid(seq(e[1], e[3], length.out = 25), seq(e[2], e[4], length.out = 25)))
  b <- box(g); k <- b[, 1] > rect[1] + 1 & b[, 3] < rect[1] + rect[3] - 1 & b[, 2] > rect[2] + 1 & b[, 4] < rect[2] + rect[4] - 1; b <- b[k, , drop = FALSE]
  b <- b[!taken(b), , drop = FALSE]; if (!nrow(b)) return(NULL)
  b <- b[order((b[, 1] + w / 2 - cc[1])^2 + (b[, 2] + h / 2 - cc[2])^2), , drop = FALSE]
  s <- sf::st_sfc(lapply(seq_len(nrow(b)), function(i) sf::st_polygon(list(cbind(b[i, c(1, 3, 3, 1, 1)], b[i, c(2, 2, 4, 4, 2)])))))
  k <- which(lengths(sf::st_covered_by(s, sf::st_set_crs(sf::st_geometry(q), NA))) > 0); if (length(k)) unname(b[k[1], ]) else NULL
}

# Best corner for a box: the one that covers less of the study area.
mp_corner <- function(p, w, h, g = NULL, used = NULL, pts = NULL, from = c("bl", "tl", "br", "tr"), gap = 1.6) {
  r <- p$rect
  at <- list(bl = c(r[1] + gap, r[2] + gap), br = c(r[1] + r[3] - gap - w, r[2] + gap), tl = c(r[1] + gap, r[2] + r[4] - gap - h), tr = c(r[1] + r[3] - gap - w, r[2] + r[4] - gap - h))[from]
  pen <- seq_along(at) * 1e-4
  # When the corners are taken, look next to the pieces that are already there.
  for (u in used) {
    ys <- if (u[2] - r[2] < r[2] + r[4] - u[4]) r[2] + gap else r[2] + r[4] - gap - h
    xs <- if (u[1] - r[1] < r[1] + r[3] - u[3]) r[1] + gap else r[1] + r[3] - gap - w
    more <- list(c(u[1] - gap - w, ys), c(u[3] + gap, ys), c(xs, u[4] + gap), c(xs, u[2] - gap - h))
    ok <- vapply(more, function(a) a[1] >= r[1] + 1 && a[2] >= r[2] + 1 && a[1] + w <= r[1] + r[3] - 1 && a[2] + h <= r[2] + r[4] - 1, NA)
    at <- c(at, more[ok]); pen <- c(pen, rep(0.08, sum(ok)))
  }
  cost <- vapply(at, function(a) {
    b <- c(a, a + c(w, h)); k <- 0
    if (!is.null(g)) k <- k + mp_planar({ q <- sf::st_intersection(sf::st_union(g), sf::st_as_sfc(sf::st_bbox(c(xmin = b[1], ymin = b[2], xmax = b[3], ymax = b[4])))); if (length(q)) sum(as.numeric(sf::st_area(q))) else 0 }) / (w * h)
    if (!is.null(pts)) k <- k + 3 * sum(pts[, 1] > b[1] - 2 & pts[, 1] < b[3] + 2 & pts[, 2] > b[2] - 4 & pts[, 2] < b[4] + 2)
    for (u in used) if (u[1] < b[3] && u[3] > b[1] && u[2] < b[4] && u[4] > b[2]) k <- k + 10
    k
  }, 0)
  a <- at[[which.min(cost + pen)]]
  c(a, a + c(w, h))
}
