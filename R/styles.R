# Colours ------------------------------------------------------------------------

mp_palettes <- list(
  inkaverse = list(country = "#A3A3A3", parent = "#7FDBF2", highlight = "#B3261E", focus = "#9BE215", site = "#D7301F",
                   first = "#A50F15", second = "#1F5FBF", land = "#FBF8EC", near = "#DEDCD6", sea = "#CFE6F5", river = "#3B8BD0", road = "#6B5B4B", own = "#6A3D9A",
                   unit1 = "#8CCFB0", unit2 = "#F7C46C", unit3 = "#93BFE6", unit4 = "#E79FB3", unit5 = "#C3B1E8", unit6 = "#D3D66F", unit7 = "#F29F7E", unit8 = "#9FCBD0"),
  andes = list(country = "#EFE3B5", parent = "#6FA54B", highlight = "#E0892B", focus = "#7A3B1E", site = "#A32929",
               first = "#801B36", second = "#286A8A", land = "#FFFBE9", near = "#DCD8CE", sea = "#A9DDF3", river = "#286A8A", road = "#7A6A58", own = "#801B36",
               unit1 = "#C9B458", unit2 = "#7FB3A2", unit3 = "#E0892B", unit4 = "#9CB7D9", unit5 = "#C98A8A", unit6 = "#A3B96B", unit7 = "#D9B48F", unit8 = "#8FA9A9"),
  gray = list(country = "#D0D0D0", parent = "#B8B8B8", highlight = "#2B2B2B", focus = "#111111", site = "#111111",
              first = "#333333", second = "#333333", land = "#F5F5F5", near = "#E6E6E6", sea = "#F0F0F0", river = "#8C8C8C", road = "#555555", own = "#444444",
              unit1 = "#C9C9C9", unit2 = "#9E9E9E", unit3 = "#DCDCDC", unit4 = "#B4B4B4", unit5 = "#8A8A8A", unit6 = "#D2D2D2", unit7 = "#A8A8A8", unit8 = "#BFBFBF"))

# What each style changes in the main palette.
mp_style_colors <- list(
  sites = list(country = "#FBF8EC", highlight = "#F39A1F", land = "#F7F3E6"),
  relief = list(country = "#FBF8EC", parent = "#6FA31B", highlight = "#F39A1F", focus = "#000000"),
  landcover = list(country = "#FFFFFF", highlight = "#000000", focus = "#B3261E"),
  terrain = list(country = "#C9C6BD", parent = "#A9A9A9", focus = "#333333"),
  plot = list(country = "#FBF8EC", parent = "#F9B04A", highlight = "#F39A1F"),
  inset = list(country = "#FBF8EC", parent = "#8CC98A", highlight = "#3E9B46"),
  sheet = list(country = "#FBF8EC"))

mp_px <- function(rect, o, most = 1700) as.integer(min(most, max(300, round(rect[3] / 25.4 * o$dpi))))

# Rows of the next level that belong to a unit.
mp_kids <- function(levels, k, gid) {
  if (k + 2 > length(levels)) return(NULL)
  z <- levels[[k + 2]]
  z <- if (k == 0) z else z[z[[paste0("g", k)]] %in% gid, ]
  if (nrow(z)) z else NULL
}
mp_bbox <- function(g) as.numeric(sf::st_bbox(g))
mp_others <- function(d) { z <- d$world[!d$world$iso %in% d$iso, ]; z$name <- z$label; z$gid <- z$iso; z }

# Locator panels -------------------------------------------------------------------

mp_new_panel <- function(o, id, rect, colors, ...) {
  c(list(id = id, rect = rect, hide = mp_off(o, id), frame = "simple", tick_size = 4.4, lwd = 0.7, layers = list(), colors = colors), list(...))
}

# A circle needs more room around the country than a rectangle.
mp_round_pad <- function(r) if (mp_shape(r) == "round") 0.09 else 0

# Country panel with the study unit highlighted.
mp_country_panel <- function(d, o, rect, hi = 1, neighbours = FALSE, mark = d$col$highlight, line = "#444444", ticks = NULL) {
  rect <- mp_place(o, "country", rect)
  z <- d$levels[[1]]; bg <- o$context; plain <- is.null(bg) || bg == "none"
  p <- mp_new_panel(o, "country", rect, c("country", "highlight"), ticks = ticks, fill = if (neighbours) d$col$sea else "white")
  p$ext <- mp_extent(mp_bbox(mp_main_part(z, d$pts)), rect[3], rect[4], (if (neighbours) 0.07 else 0.05) + mp_round_pad(rect))
  if (p$hide) return(p)
  if (!plain) p$bg <- mp_try(mp_background(bg, p$ext, 520, o$lang)$img, "The background of the country")
  if (neighbours && plain) p <- mp_add(p, mp_others(d), fill = d$col$near, col = "#8A8A8A", lwd = 0.35)
  parts <- if (length(d$levels) > 1) d$levels[[2]] else z
  p <- mp_add(p, parts, fill = if (plain) d$col$country else "#33333355", col = line, lwd = 0.35)
  u <- if (hi > 0) d$unit[[hi + 1]] else z
  if (hi > 0) p <- mp_add(p, u, fill = mark, col = "black", lwd = 0.35)
  p <- mp_add(p, z, fill = NA, col = "black", lwd = 0.6)
  p$mark <- mp_mark(p, u)
  p
}

# Unit of any level with its parts and the study unit highlighted.
mp_unit_panel <- function(d, o, rect, k, hi = k + 1, mark = d$col$highlight, plain = TRUE, ticks = NULL, pad = 0.05) {
  rect <- mp_place(o, "region", rect)
  z <- d$unit[[k + 1]]; kids <- mp_kids(d$levels, k, z$gid)
  p <- mp_new_panel(o, "region", rect, c("parent", "highlight"), ticks = ticks, fill = if (plain) "white" else d$col$sea)
  p$ext <- mp_extent(mp_bbox(z), rect[3], rect[4], pad + mp_round_pad(rect))
  if (p$hide) return(p)
  if (!plain) p <- mp_add(mp_add(p, d$world, fill = d$col$near, col = NA), d$levels[[k + 1]], fill = d$col$land, col = "#777777", lwd = 0.4)
  p <- mp_add(p, kids %||% z, fill = d$col$parent, col = "#222222", lwd = 0.4)
  u <- d$unit[[min(hi, length(d$unit) - 1) + 1]]
  if (hi > k) p <- mp_add(p, u, fill = mark, col = "black", lwd = 0.4)
  p <- mp_add(p, z, fill = NA, col = "black", lwd = 0.8)
  p$mark <- mp_mark(p, u)
  p
}

# Circle around a unit, in millimetres.
mp_mark <- function(p, g) {
  b <- mp_bbox(mp_on_page(p, g)); m <- min(p$rect[3:4])
  x <- (b[1] + b[3]) / 2; y <- (b[2] + b[4]) / 2; q <- p$rect
  # The circle stays inside the panel, or almost.
  edge <- min(x - q[1], q[1] + q[3] - x, y - q[2], q[2] + q[4] - y) + 1.2
  c(x, y, min(0.45 * m, max(0.055 * m, 0.62 * sqrt((b[3] - b[1])^2 + (b[4] - b[2])^2) + 0.5), max(edge, 0.1 * m)))
}

# Main map ---------------------------------------------------------------------------

mp_main <- function(d, o, rect, box, pad, background, mask = NULL, ticks = c("left", "bottom"), within = NULL, soft = FALSE) {
  ext <- mp_extent(box, rect[3], rect[4], pad)
  if (any(o$shift != 0)) ext <- ext + rep(o$shift * c(diff(ext[1:2]), diff(ext[3:4])), each = 2)
  if (!is.null(o$zoom) && o$zoom != 1) ext <- c(mean(ext[1:2]) + c(-1, 1) * diff(ext[1:2]) / 2 / o$zoom, mean(ext[3:4]) + c(-1, 1) * diff(ext[3:4]) / 2 / o$zoom)
  d$book$at <- cbind(rect[1] + (d$pts$lon - ext[1]) / diff(ext[1:2]) * rect[3], rect[2] + (d$pts$lat - ext[3]) / diff(ext[3:4]) * rect[4]); d$book$tint <- d$tint; d$book$label <- d$pts$label
  b <- mp_try(mp_background(background, ext, mp_px(rect, o), o$lang, o$dates, within, if (soft) "soft" else "native"), paste0("The background '", background, "'"))
  p <- list(id = "main", rect = rect, ext = ext, frame = o$frame, ticks = ticks, layers = list(), key = list(), fill = "white",
            colors = c("focus", if (is.null(b)) "land"))
  if (!is.null(b)) { p$bg <- b$img; p$ramp <- b$legend; d$credit(b$credit) }
  p$dark <- !is.null(b) && background %in% c("satellite", "sentinel", "agriculture", "infrared")
  p$ink <- if (p$dark) "white" else "black"; p$halo <- if (p$dark) "#222222" else "white"
  p$mask <- mask
  p
}
# Gray and light version of a base map, so the study area stands out.
mp_soften <- function(a) {
  g <- 0.3 * a[, , 1] + 0.59 * a[, , 2] + 0.11 * a[, , 3]
  for (i in 1:3) a[, , i] <- 1 - (1 - (0.72 * g + 0.28 * a[, , i])) * 0.8
  a
}
mp_add <- function(p, g, ...) {
  if (is.null(g)) return(p)
  g <- mp_clip(g, p)
  if (length(g)) p$layers[[length(p$layers) + 1L]] <- list(g = g, ...)
  p
}

# Countries next door, with borders that match the ones of the study country.
mp_abroad <- function(p, d, fill = NA, col = "black", lwd = 0.5) {
  z <- mp_others(d)
  e <- p$ext
  box <- sf::st_as_sfc(sf::st_bbox(c(xmin = unname(e[1]), ymin = unname(e[3]), xmax = unname(e[2]), ymax = unname(e[4])), crs = 4326))
  z <- z[mp_planar(lengths(sf::st_intersects(z, box)) > 0), ]
  if (!nrow(z)) return(p)
  g <- sf::st_geometry(z)
  if (nrow(z) <= 6) for (i in seq_len(nrow(z))) {
    b <- tryCatch(mp_memo(list("abroad", z$iso[i]), maypi_boundaries(z$iso[i], 0)), error = function(e) NULL)
    if (!is.null(b)) g[i] <- mp_planar(sf::st_union(sf::st_geometry(mp_turn_if(b, d$turn))))
  }
  if (!is.na(fill)) p <- mp_add(p, g, fill = fill, col = NA)
  l <- mp_planar({
    own <- sf::st_buffer(sf::st_union(mp_clip(d$levels[[1]], p)), 0.012 * (e[2] - e[1]))
    l <- sf::st_boundary(mp_clip(g, p))
    if (length(own)) l <- sf::st_difference(l, own)
    l <- sf::st_intersection(l, box)
    l[sf::st_dimension(l) %in% 1]
  })
  if (length(l)) p$layers[[length(p$layers) + 1L]] <- list(g = mp_planar(sf::st_collection_extract(l, "LINESTRING")), kind = "line", col = col, lwd = lwd)
  p$abroad <- z
  p
}

mp_extras <- function(p, d, o) {
  put <- function(g, kind, col, label, lwd = 0.8, fill = NA) {
    g <- mp_clip(g, p, FALSE)
    if (!is.null(p$mask) && length(g)) g <- mp_planar({ q <- sf::st_intersection(g, sf::st_union(sf::st_geometry(p$mask))); q[!sf::st_is_empty(q)] })
    if (!length(g)) return(invisible())
    if (kind == "line" && any(sf::st_dimension(g) == 1)) p$layers[[length(p$layers) + 1L]] <<- list(g = mp_planar(sf::st_collection_extract(g, "LINESTRING")), kind = "line", col = col, lwd = lwd)
    if (kind == "area") p$layers[[length(p$layers) + 1L]] <<- list(g = g, fill = fill, col = col, lwd = lwd)
    p$key[[length(p$key) + 1L]] <<- if (kind == "line") list(type = "line", col = col, lwd = max(1, lwd), label = label) else list(type = "fill", fill = fill, col = col, lwd = max(0.8, lwd), label = label)
  }
  if (isTRUE(o$rivers)) { g <- mp_try(mp_osm(p$ext, "rivers"), "The rivers"); if (!is.null(g)) { put(g, "line", d$col$river, mp_t("rivers", o$lang), 0.8); d$credit(attr(g, "credit") %||% "Rivers: OpenStreetMap contributors") } }
  if (isTRUE(o$roads)) { g <- mp_try(mp_osm(p$ext, "roads"), "The roads"); if (!is.null(g)) { put(g, "line", d$col$road, mp_t("roads", o$lang), 0.6); d$credit("Roads: OpenStreetMap contributors") } }
  own <- o$layers; if (inherits(own, c("sf", "sfc"))) own <- list(own) else if (is.character(own)) own <- as.list(own)
  tone <- c(d$col$own, "#1C9A77", "#E08A1E", "#C2185B")
  for (i in seq_along(own)) {
    g <- mp_try(if (is.character(own[[i]])) sf::st_geometry(mp_read_file(own[[i]])) else sf::st_transform(sf::st_geometry(own[[i]]), 4326), "One of the layers")
    if (is.null(g)) next
    n <- if (is.null(names(own))) "" else names(own)[i]
    if (!nzchar(n)) n <- if (is.character(own[[i]])) tools::file_path_sans_ext(basename(own[[i]])) else paste("Layer", i)
    put(g, if (all(sf::st_dimension(g) == 2)) "area" else "line", tone[(i - 1) %% 4 + 1], n, 1)
  }
  if (!is.null(d$shape)) put(d$shape, "area", d$col$site, mp_t("area", o$lang), 1.3, "#FFD54A55")
  p
}

# Sites --------------------------------------------------------------------------------

mp_page_points <- function(p, d) cbind(mp_x(p, d$pts$lon), mp_y(p, d$pts$lat))
mp_site_size <- function(d, o, size) size * o$size * if (nrow(d$pts) > 12) 0.62 else if (nrow(d$pts) > 4) 0.8 else 1

# Position of the labels: around the site, the first one that is free of other
# sites, labels and lines.
mp_site_labels <- function(p, d, o, size = 4.6) {
  q <- d$pts; s <- mp_site_size(d, o, size); xy <- mp_page_points(p, d); pin <- d$symbol == "pin"
  sym <- cbind(xy[, 1] - 0.35 * s, xy[, 2] - if (pin) 0 else 0.4 * s, xy[, 1] + 0.35 * s, xy[, 2] + if (pin) 1.05 * s else 0.4 * s)
  if (!any(nzchar(q$label)) || nrow(q) > 15) return(list(at = NULL, boxes = sym))
  z <- 6.4 * o$size; txt <- mp_word(q$label); w <- mp_wide(txt, z, "bold"); h <- z * 0.36
  at <- matrix(NA_real_, nrow(q), 2); used <- sym
  for (i in which(nzchar(txt))) {
    up <- if (pin) 1.15 * s + 1 + h / 2 else 0.5 * s + 1.1 + h / 2; side <- 0.4 * s + 0.9 + w[i] / 2; my <- if (pin) 0.7 * s else 0; low <- -h / 2 - 1.2 - if (pin) 0 else 0.4 * s
    c4 <- rbind(c(0, up), c(side, my), c(-side, my), c(0, low), c(side, up), c(-side, up), c(side, low), c(-side, low))
    c4[, 1] <- pmin(pmax(xy[i, 1] + c4[, 1], p$rect[1] + w[i] / 2 + 1), p$rect[1] + p$rect[3] - w[i] / 2 - 1); c4[, 2] <- xy[i, 2] + c4[, 2]
    over <- function(a, b) sum(b[, 1] < a[1] + w[i] / 2 & b[, 3] > a[1] - w[i] / 2 & b[, 2] < a[2] + h / 2 & b[, 4] > a[2] - h / 2)
    hit <- apply(c4, 1, function(a) over(a, used) + (if (length(d$book$lines)) 0.3 * min(3, over(a, d$book$lines)) else 0) + (a[2] + h / 2 > p$rect[2] + p$rect[4] - 0.5) + (a[2] - h / 2 < p$rect[2] + 0.5)) + seq_len(nrow(c4)) * 1e-3
    a <- c4[which.min(hit), ]; at[i, ] <- a; used <- rbind(used, c(a - c(w[i], h) / 2, a + c(w[i], h) / 2))
  }
  list(at = at, boxes = used, size = z)
}
mp_draw_sites <- function(p, d, o, size = 4.6) {
  L <- mp_site_labels(p, d, o, size); xy <- mp_page_points(p, d); s <- mp_site_size(d, o, size)
  mp_site(xy[, 1], xy[, 2], s, d$symbol, d$tint)
  if (!is.null(L$at)) for (i in which(!is.na(L$at[, 1]))) mp_label(o, paste0("site", i), L$at[i, 1], L$at[i, 2], d$pts$label[i], L$size, "black", "bold", halo = "white", hw = 0.42)
  n <- o$notes
  if (!is.null(n)) {
    x <- mp_x(p, n$lon); y <- mp_y(p, n$lat); r <- p$rect
    for (i in which(x > r[1] & x < r[1] + r[3] & y > r[2] & y < r[2] + r[4])) {
      mp_circle(x[i], y[i], 0.7, "white", "black", 0.7); mp_label(o, paste0("note", i), x[i] + 1.4, y[i], as.character(n$text[i]), 5.6 * o$size, h = 0, halo = "white")
    }
  }
}
mp_site_key <- function(d, o) {
  if (length(d$groups)) return(lapply(seq_along(d$groups), function(i) list(type = "site", symbol = d$symbol, fill = d$group_col[i], label = d$groups[i])))
  one <- unique(d$pts$label)
  list(list(type = "site", symbol = d$symbol, fill = d$col$site, label = if (length(one) == 1L && nzchar(one)) one else mp_t("study", o$lang)))
}

# Legend, scale and north ----------------------------------------------------------------

mp_ramp_block <- function(r) {
  if (is.null(r)) return(NULL)
  if (r$kind == "ramp") return(list(list(type = "ramp", title = r$title, cols = r$cols, lo = r$lo, hi = r$hi)))
  c(list(list(type = "head", label = r$title)), lapply(seq_along(r$cols), function(i) list(type = "fill", fill = r$cols[i], col = "#555555", lwd = 0.3, label = r$labels[i])))
}
mp_blocks <- function(...) { b <- list(...); b[lengths(b) > 0] }
mp_key <- function(label, fill = NA, col = "black", lwd = 0.4) list(list(type = "fill", fill = fill, col = col, lwd = lwd, label = label))
mp_clip_page <- function(p, g) { q <- mp_clip(g, p); if (length(q)) mp_on_page(p, q) else NULL }

# Choose a free corner for each piece before writing any name.
mp_plan <- function(p, d, o, blocks = NULL, g = NULL, used = list(), north = 9, room = 32, legend_at = c("bl", "br", "tl", "tr"), north_at = c("tr", "tl", "br", "bl"), site = 4.6) {
  L <- list(z = 5.8 * o$size, room = room, s = north, blocks = blocks); g <- if (is.null(g)) NULL else mp_clip_page(p, g)
  marks <- mp_site_labels(p, d, o, site)$boxes; pts <- rbind(marks, d$book$lines); pts <- cbind((pts[, 1] + pts[, 3]) / 2, (pts[, 2] + pts[, 4]) / 2)
  box <- list()
  take <- function(id, w, h, from) { k <- mp_corner(p, w, h, g, used, pts, from); used <<- c(used, list(k)); r <- mp_place(o, id, c(k[1:2], w, h)); if (!mp_off(o, id)) box[[length(box) + 1L]] <<- c(r[1:2], r[1:2] + r[3:4]); k }
  if (o$north != "none") L$north <- take("north", north, north * 1.12, north_at)
  q <- mp_legend_room(o, blocks, L$z); if (!is.null(q)) L$legend <- take("legend", q$total, q$height, legend_at)
  L$scale <- take("scale", mp_scale_width(p, room), 5.4, c("br", "bl", "tr", "tl"))
  L$avoid <- rbind(marks, do.call(rbind, box), do.call(rbind, used))
  L
}
mp_finish <- function(p, d, o, L) {
  if (!is.null(L$north)) mp_put_north(o, (L$north[1] + L$north[3]) / 2, (L$north[2] + L$north[4]) / 2, L$s, if (is.null(p$bg) || !is.null(p$mask)) NULL else "white")
  if (!is.null(L$legend)) mp_put_legend(o, L$legend[1], L$legend[4], L$blocks, L$z)
  mp_put_scale(o, p, L$scale[1] + 1.4, L$scale[2] + 0.5, L$room, 5.6 * o$size)
}

# Round views and lines between panels -------------------------------------------------------

# Round views are cut in the image itself, the others when they are drawn.
mp_cut <- function(o, id) if (mp_shape_of(o, id, "round") == "round") "disc" else "native"

mp_windows <- function(d, o, n = 1) {
  L <- o$lens %||% data.frame(lat = d$pts$lat[1], lon = d$pts$lon[1], radius = o$radius, title = "")
  L <- L[seq_len(min(n, nrow(L))), , drop = FALSE]
  lapply(seq_len(nrow(L)), function(i) {
    e <- mp_extent(mp_box_around(L$lon[i], L$lat[i], L$radius[i] %|na|% o$radius), 1, 1, 0)
    id <- paste0("window", i); own <- o$edit[[id]]$image; as <- mp_cut(o, id)
    a <- mp_try(if (is.null(own)) mp_background("satellite", e, 620, as = as)$img else mp_photo(own, 1, 620, as), "The close view")
    if (!is.null(a) && is.null(own)) d$credit(mp_providers$satellite$credit)
    list(img = a, title = as.character(L$title[i] %|na|% ""), map = is.null(own))
  })
}
# Two lines that touch a circle from a point.
mp_cone <- function(a, w, col, lwd = 1.1) {
  if (w$shape != "round") { for (k in mp_wide_corners(c(a, 0), mp_window_rect(w))) mp_line(c(a[1], k[1]), c(a[2], k[2]), col, lwd); return(invisible()) }
  dx <- a[1] - w$x; dy <- a[2] - w$y; D <- sqrt(dx^2 + dy^2); if (D <= w$r * 1.05) return(invisible())
  for (k in atan2(dy, dx) + c(-1, 1) * acos(w$r / D)) mp_line(c(a[1], w$x + w$r * cos(k)), c(a[2], w$y + w$r * sin(k)), col, lwd)
}
mp_link <- function(mark, corners, target, o, col) {
  if (o$connector == "none" || is.null(mark)) return(invisible())
  if (o$connector == "lines") for (k in corners) {
    v <- k - mark[1:2]; v <- v / sqrt(sum(v^2)); mp_join(mark[1:2] + v * mark[3], k, "lines", col, 1.1)
  } else { v <- target - mark[1:2]; v <- v / sqrt(sum(v^2)); mp_join(mark[1:2] + v * mark[3], target, o$connector, col, 1.3) }
}
mp_ring <- function(mark, col, lwd = 1.3) if (!is.null(mark)) mp_circle(mark[1], mark[2], mark[3], NA, col, lwd)
mp_corners <- function(r) list(tl = c(r[1], r[2] + r[4]), tr = c(r[1] + r[3], r[2] + r[4]), bl = r[1:2], br = c(r[1] + r[3], r[2]))
# Middle of the side of a panel that looks at a point.
mp_side <- function(r, a) {
  m <- c(r[1] + r[3] / 2, r[2] + r[4] / 2); v <- a - m
  if (mp_shape(r) == "round") return(m + v / max(sqrt(sum((v / (r[3:4] / 2))^2)), 1e-6))
  m + v * min(r[3] / 2 / max(abs(v[1]), 1e-6), r[4] / 2 / max(abs(v[2]), 1e-6), 1)
}
# Corners of the side of a panel that is closest to a circle.
mp_wide_corners <- function(mark, r) {
  if (is.null(mark)) return(list())
  # The lines to a round piece touch both circles from outside.
  if (mp_shape(r) == "round") {
    m <- r[1:2] + r[3:4] / 2; v <- m - mark[1:2]; k <- acos(max(-1, min(1, (mark[3] - min(r[3:4]) / 2) / max(sqrt(sum(v^2)), 1e-6))))
    return(lapply(atan2(v[2], v[1]) + c(-1, 1) * k, function(t) m + r[3:4] / 2 * c(cos(t), sin(t))))
  }
  if (mp_shape(r) == "rounded") r <- unname(c(r[1:2] + 0.29 * mp_curve(r), r[3:4] - 0.58 * mp_curve(r)))
  k <- if (mark[1] > r[1] + r[3]) c("tr", "br") else if (mark[1] < r[1]) c("tl", "bl") else if (mark[2] > r[2]) c("tl", "tr") else c("bl", "br")
  unname(mp_corners(r)[k])
}
mp_zoom_to <- function(from, rect, o, col) {
  if (is.null(from) || isTRUE(from$hide)) return(invisible())
  mp_ring(from$mark, col); mp_link(from$mark, mp_wide_corners(from$mark, rect), mp_side(rect, from$mark[1:2]), o, col)
}

# Styles ------------------------------------------------------------------------------------
# Each one prepares its data and returns the size and a drawing function.

mp_style_cascade <- function(d, o) {
  f <- d$focus; k <- length(o$photos); W <- 190; pr <- mp_photo_grid(max(1L, k))[1]; ph <- if (!k) 0 else if (pr == 1) 40 else 30 * pr; H <- if (k) 95 + ph else 100; two <- f >= 2 && !mp_off(o, "region")
  rw <- 53; rx <- W - rw - 1; tl <- 5.4; tb <- 4; my <- 1 + tb + if (k) ph + 2.2 else 0
  main <- c(tl + 0.6, my, rx - tl - 4 - tl - 0.6, H - 1.5 - my); half <- (H - 1.5 - 2 * tb - 1 - 4) / 2
  row <- mp_photo_row(o, c(main[1], 1, main[3], ph)); main <- mp_place(o, "main", main)
  fu <- d$fine[[f + 1]]; bg <- o$background %||% "satellite"; cut <- o$mask %||% TRUE
  p <- mp_main(d, o, main, mp_bbox(fu), if (cut) c(if (f >= 2) 0.27 else 0.06, 0.05, 0.09, 0.05) else 0.08, bg, if (cut) fu, within = fu)
  p$grid <- TRUE; p$grid_col <- if (cut) "#0000001E" else "#FFFFFF66"
  if (bg == "none") p <- mp_add(p, mp_kids(d$near, f, fu$gid) %||% fu, fill = d$col$land, col = "#888888", lwd = 0.4)
  p <- mp_extras(p, d, o); p <- mp_add(p, fu, fill = NA, col = d$col$focus, lwd = 2.2)
  a <- mp_country_panel(d, o, if (two) c(rx, H - 1.5 - half, rw, half) else c(rx, H * 0.36, rw, H * 0.64 - 1.5), if (two) f - 1 else f, ticks = c("left", "bottom"))
  b <- if (two) mp_unit_panel(d, o, c(rx, 1 + tb, rw, half), f - 1, f, ticks = c("left", "bottom"))
  draw <- function() {
    if (nrow(d$pts) > 1L) d$book$lines <- mp_tie_boxes(o, row)
    mp_panel(a, o); mp_panel(b, o); mp_panel(p, o); mp_draw_photos(o, row); s <- mp_page_points(p, d)
    if (two) { mp_zoom_to(a, b$rect, o, d$col$first); mp_zoom_to(b, p$rect, o, d$col$second); mp_ring(b$mark, d$col$first) } else mp_zoom_to(a, p$rect, o, d$col$second)
    if (length(row) && row[[1]]$line == 0 && o$connector != "none" && nrow(d$pts) == 1L) {
      up <- row[vapply(row, function(k) k$line == 0, NA)]; r <- up[[1]]$rect; q <- up[[length(up)]]$rect
      for (e in list(c(r[1], r[2] + r[4]), c(q[1] + q[3], q[2] + q[4]))) mp_join(s[1, ], e, "lines", d$col$second, 1.1)
    }
    key <- c(mp_key(d$name(0), d$col$country), if (two) mp_key(d$full(f - 1), d$col$parent), mp_key(d$full(f), NA, d$col$focus, 1.8), mp_site_key(d, o), p$key)
    L <- mp_plan(p, d, o, mp_blocks(key, mp_ramp_block(p$ramp)), fu)
    mp_names(p, fu, 8 * o$size, p$ink, p$halo, avoid = rbind(L$avoid, d$book$lines), o = o); mp_draw_sites(p, d, o); mp_finish(p, d, o, L)
  }
  list(W = W, H = H, draw = draw)
}

mp_style_relief <- function(d, o) {
  f <- d$focus; W <- 180; H <- 132; rw <- 46; two <- f >= 2 && !mp_off(o, "region"); tl <- 5.4; tb <- 4; cp <- 4.6
  rx <- W - rw - 1; main <- mp_place(o, "main", c(tl + 0.6, 1 + tb + cp, rx - tl - 5.4 - tl, H - 1.5 - (1 + tb + cp))); half <- (H - 1.5 - 1 - 2 * (tb + cp) - 1) / 2
  fu <- d$fine[[f + 1]]; cut <- o$mask %||% TRUE; around <- d$near[[f + 1]]
  p <- mp_main(d, o, main, mp_bbox(fu), 0.06, o$background %||% "elevation", if (cut) fu, within = fu)
  if (cut) p <- mp_abroad(mp_add(p, around, fill = NA, col = "black", lwd = 0.7), d, col = "black", lwd = 0.7)
  p <- mp_add(p, mp_kids(d$near, f, fu$gid), fill = NA, col = "#33333399", lwd = 0.5)
  p <- mp_extras(p, d, o); p <- mp_add(p, fu, fill = NA, col = d$col$focus, lwd = 1.3)
  a <- mp_country_panel(d, o, c(rx, H - 1.5 - half, rw, half), if (two) 1 else f, neighbours = TRUE, mark = if (two) d$col$parent else d$col$highlight, ticks = c("left", "bottom"))
  b <- if (two) mp_unit_panel(d, o, c(rx, 1 + tb + cp, rw, half), 1, f, plain = FALSE, ticks = c("left", "bottom"))
  draw <- function() {
    mp_panel(a, o); mp_panel(b, o); mp_panel(p, o); mp_names(a, mp_others(d), 5 * o$size, "#444444", NULL, o = o)
    under <- function(q, t) if (!is.null(q) && !isTRUE(q$hide)) mp_label(o, paste0("title-", q$id), q$rect[1] + q$rect[3] / 2, q$rect[2] - tb - 2.1, toupper(t), 7 * o$size, room = q$rect[3] + 4)
    under(p, d$full(f)); under(a, d$name(0)); if (two) under(b, d$full(1))
    if (two) { mp_zoom_to(b, p$rect, o, d$col$second); mp_zoom_to(a, b$rect, o, d$col$first) } else mp_zoom_to(a, p$rect, o, d$col$second)
    blocks <- mp_blocks(c(mp_site_key(d, o), p$key), mp_ramp_block(p$ramp)); L <- mp_plan(p, d, o, blocks, fu)
    if (cut) { u <- mp_names(p, around[!around$gid %in% fu$gid, ], 6 * o$size, "#333333", "white", upper = TRUE, avoid = rbind(L$avoid, mp_shape_box(p, fu)), o = o); mp_names(p, p$abroad, 6 * o$size, "#333333", "white", upper = TRUE, avoid = u, o = o) }
    mp_draw_sites(p, d, o); mp_finish(p, d, o, L)
  }
  mp_with_photos(list(W = W, H = H, draw = draw), o)
}
# Small boxes that cover a shape, to keep the names of the neighbours outside.
mp_shape_box <- function(p, g) {
  b <- mp_planar({ s <- sf::st_union(mp_clip_page(p, g)); q <- sf::st_make_grid(s, n = c(24, 24)); q[lengths(sf::st_intersects(q, s)) > 0] })
  t(vapply(b, function(k) as.numeric(sf::st_bbox(k)), numeric(4)))
}

mp_style_landcover <- function(d, o) {
  W <- 182; H <- 128; tl <- 5.4; tb <- 4; cw <- 52; f <- max(1, d$focus); deep <- d$deep
  main <- mp_place(o, "main", c(tl + 0.6, 1 + tb, W - cw - 3 - tl - 0.6, H - 2 - 1 - tb)); cx <- W - cw / 2 - 0.5
  ru <- d$fine[[f + 1]]
  p <- mp_main(d, o, main, mp_bbox(mp_main_part(ru, d$pts)), 0.05, o$background %||% "landcover")
  kids <- mp_kids(d$near, f, ru$gid)
  p <- mp_add(p, kids, fill = NA, col = "#12306B", lwd = 0.7); p <- mp_extras(p, d, o); p <- mp_add(p, d$near[[f + 1]], fill = NA, col = "black", lwd = 1.2); p <- mp_abroad(p, d, col = "black", lwd = 0.9)
  if (deep > f) p <- mp_add(p, d$fine[[deep + 1]], fill = NA, col = d$col$focus, lwd = 1.7)
  k <- min(2L, length(o$photos)); mine <- unique(c(which(o$photo_site > 0L & !duplicated(o$photo_site)), seq_along(o$photos)))[seq_len(k)]
  win <- if (k) lapply(mine, function(j) list(img = mp_photo(o$photos[j], 1, 620, mp_cut(o, paste0("photo", j))), title = "")) else mp_windows(d, o, 2)
  n <- length(win); R <- if (n == 1) 17.5 else 12.3; top <- H - 5.4; cy <- if (n == 1) top - R - 0.6 else top - R - 0.6 - c(0, 2 * R + 1.2)
  rounds <- lapply(seq_len(n), function(i) mp_round(o, if (k) paste0("photo", mine[i]) else paste0("window", i), win[[i]]$img, cx, cy[i], R, if (k) "photo" else "window"))
  bh <- if (n == 1) 36 else 32; ly <- min(cy) - R - 5; lb <- c(cx - 17, ly - bh, 34, bh)
  a <- mp_country_panel(d, o, lb, f, line = "#333333")
  draw <- function() {
    mp_panel(p, o); s <- mp_page_points(p, d); L <- mp_plan(p, d, o, NULL, d$fine[[deep + 1]], north = 13, room = 40, north_at = c("tl", "tr", "bl", "br"))
    u <- mp_names(p, d$near[[f + 1]], 7 * o$size, "black", "white", "bold", TRUE, L$avoid, o)
    u <- mp_names(p, p$abroad, 7 * o$size, "black", "white", "bold", TRUE, u, o); mp_names(p, kids, 5 * o$size, "#12306B", "white", "bold", FALSE, u, o)
    col <- if (o$connector == "lines") "black" else d$col$second
    for (i in seq_len(n)) if (!is.null(rounds[[i]]) && o$connector != "none") {
      q <- s[if (k && nrow(s) > 1L) max(1L, mp_site_of(o, rounds[[i]]$id)) else min(i, nrow(s)), ]; w <- rounds[[i]]
      if (n == 1 && o$connector == "lines") mp_cone(q, w, col) else { v <- q - c(w$x, w$y); mp_join(q, c(w$x, w$y) + v / sqrt(sum(v^2)) * w$r, o$connector, col, 1.1) }
    }
    mp_label(o, "title-site", cx, H - 3, toupper(mp_t("study", o$lang)), 6.8 * o$size, face = "bold", halo = "white", room = cw - 2)
    for (i in seq_len(n)) if (!is.null(rounds[[i]])) {
      w <- rounds[[i]]; mp_draw_round(o, w)
      if (!k) { if (nzchar(win[[i]]$title)) mp_label(o, paste0("title-window", i), w$x, w$y - w$r * 0.72, win[[i]]$title, 6 * o$size, "white", "bold", halo = "#222222"); if (win[[i]]$map) mp_site(w$x, w$y, 3.6, d$symbol, d$col$site) }
    }
    if (!a$hide) mp_label(o, "title-country", cx, ly + 2.2, toupper(mp_t("location", o$lang)), 6.8 * o$size, face = "bold", halo = "white", room = cw - 2)
    mp_panel(a, o); mp_draw_sites(p, d, o)
    lim <- c(list(list(type = "line", col = "black", lwd = 1.6, label = d$type(f))), if (!is.null(kids)) list(list(type = "line", col = "#12306B", lwd = 1.1, label = d$type(f + 1))),
             if (deep > f) mp_key(d$name(deep), NA, d$col$focus, 1.5), mp_site_key(d, o), p$key)
    bl <- mp_blocks(lim, mp_ramp_block(p$ramp)); z <- 5.6 * o$size; room <- lb[2] - 2.4
    repeat { q <- mp_legend_room(o, bl, z); if (is.null(q) || (q$total <= cw && q$height <= room) || z < 3.6) break; z <- z * 0.96 }
    if (!is.null(q)) mp_put_legend(o, cx - max(q$total, 34) / 2, lb[2] - 1.6, bl, z, max(q$total, 34))
    mp_finish(p, d, o, L)
  }
  mp_with_photos(list(W = W, H = H, draw = draw), o, setdiff(seq_along(o$photos), mine))
}

mp_style_terrain <- function(d, o) {
  f <- d$focus; W <- 185; H <- 128; tl <- 5.4; tb <- 4; k <- length(o$photos); two <- f >= 2 && !mp_off(o, "region")
  full <- c(tl + 0.6, 1 + tb, W - tl - 1.6, H - 2 - 1 - tb); main <- mp_place(o, "main", full); fu <- d$fine[[f + 1]]
  p <- mp_main(d, o, main, mp_bbox(fu), c(if (k) 0.30 else 0.12, 0.27, 0.10, 0.20), o$background %||% "topographic", soft = is.null(o$background))
  p <- mp_add(p, mp_kids(d$near, f, fu$gid) %||% fu, fill = "#8C8C8C66", col = "#55555599", lwd = 0.5)
  p <- mp_extras(p, d, o); p <- mp_add(p, fu, fill = NA, col = d$col$focus, lwd = 1.4)
  r0 <- c(full[1] + 2, full[2] + full[4] - 46, 34, 44); rr <- 17.5; cc <- c(full[1] + 2 + rr, r0[2] - rr - 3)
  a <- mp_country_panel(d, o, r0, if (two) f - 1 else f, neighbours = TRUE); a$frame <- "double"
  bare <- mp_shape_of(o, "region", "round") == "round"
  b <- if (two && bare) { q <- mp_unit_panel(d, o, c(cc - rr * 0.80, 1.6 * rr, 1.6 * rr), f - 1, f, pad = 0); cc <- q$rect[1:2] + q$rect[3:4] / 2; rr <- min(q$rect[3:4]) / 1.6; q
  } else if (two) { q <- mp_unit_panel(d, o, c(cc - rr, 2 * rr, 2 * rr), f - 1, f); cc <- q$rect[1:2] + q$rect[3:4] / 2; rr <- min(q$rect[3:4]) / 2; q }
  win <- mp_windows(d, o, 1)[[1]]; R <- 16.5; w <- mp_round(o, "window1", win$img, full[1] + full[3] - R - 3, full[2] + full[4] - R - 3, R, "window", "white", 1)
  pw <- min(76, 40 * k); row <- mp_photo_row(o, c(full[1] + full[3] - 2.6 - pw, full[2] + 2.6, pw, 31), 1.6)
  draw <- function() {
    mp_panel(p, o); s <- mp_page_points(p, d); ink <- "#1B1B1B"; box <- function(r) c(r[1:2], r[1:2] + r[3:4])
    lab <- mp_site_labels(p, d, o)$boxes; used <- c(if (!a$hide) list(box(a$rect)), if (two) list(c(cc - rr, cc + rr)), if (!is.null(w)) list(c(w$x - w$r, w$y - w$r, w$x + w$r, w$y + w$r)), lapply(row, function(q) box(q$rect)))
    mp_names(p, fu, 8.5 * o$size, "black", "white", "plain", TRUE, rbind(lab, do.call(rbind, used)), o)
    if (!is.null(w) && o$connector != "none") {
      up <- s[1, ] + c(0, if (d$symbol == "pin") 3.4 else 0)
      if (o$connector == "lines") mp_cone(s[1, ], w, ink) else { v <- up - c(w$x, w$y); v <- v / sqrt(sum(v^2)); mp_join(up, c(w$x, w$y) + v * (w$r + 0.8), o$connector, ink, 1.5, -0.2) }
    }
    mp_panel(a, o); if (!a$hide) { mp_ring(a$mark, d$col$first); if (is.null(a$bg)) mp_names(a, mp_others(d), 4.4 * o$size, "#444444", NULL, o = o) }
    e <- mp_bbox(mp_on_page(p, mp_clip(fu, p))); goal <- mp_left_side(p, fu, (e[2] + e[4]) / 2); ty <- if (o$connector == "lines") "arrow" else o$connector
    if (two) {
      if (bare) { mp_circle(cc[1], cc[2], rr, "#FFFFFFF2", "black", 1.2); mp_panel_bare(b); mp_seen(o, "region", c(cc - rr, 2 * rr, 2 * rr), "panel", colors = b$colors, shape = "round") } else mp_panel(b, o); mp_names(b, d$unit[[f + 1]], 4.6 * o$size, "black", "white", o = o)
      if (ty != "none") { if (!a$hide) mp_join(c(a$mark[1] - 0.2, a$mark[2] - a$mark[3]), c(cc[1] - 2, cc[2] + rr + 0.4), ty, ink, 1.5, 0.15); mp_join(c(cc[1] + rr, cc[2]), goal, ty, ink, 1.5, -0.2) }
    } else if (ty != "none" && !a$hide) mp_join(c(a$rect[1] + a$rect[3], a$rect[2] + 14), goal, ty, ink, 1.5, -0.2)
    if (!is.null(w)) { mp_draw_round(o, w); if (win$map) mp_site(w$x, w$y, 3.6, d$symbol, d$col$site) }
    mp_draw_photos(o, row, 0.8); mp_draw_sites(p, d, o)
    key <- c(mp_site_key(d, o), mp_key(d$full(f), if (two) d$col$highlight else "#A9A9A9"), if (two) mp_key(d$full(f - 1), d$col$parent), p$key); bl <- mp_blocks(key, mp_ramp_block(p$ramp))
    z <- 5.8 * o$size; q <- mp_legend_room(o, bl, z); lx <- full[1] + 2
    if (!is.null(q)) mp_put_legend(o, lx, full[2] + 2 + q$height, bl, z)
    mp_put_scale(o, p, lx + (if (is.null(q)) 0 else q$total) + 5, full[2] + 2, 28, 5.8 * o$size)
    mp_put_north(o, full[1] + full[3] - 2 * R - 11, full[2] + full[4] - 8, 10, "white")
  }
  list(W = W, H = H, draw = draw)
}
# Point of the left border of a unit at a given height.
mp_left_side <- function(p, g, y) {
  mp_planar({
    q <- sf::st_union(mp_clip_page(p, g)); b <- mp_bbox(q)
    k <- sf::st_intersection(q, sf::st_sfc(sf::st_linestring(cbind(b[c(1, 3)], c(y, y)))))
    c(if (length(k) && !all(sf::st_is_empty(k))) mp_bbox(k)[1] - 1 else b[1] - 1, y)
  })
}
mp_panel_bare <- function(p) {
  grid::pushViewport(grid::viewport(mm(p$rect[1]), mm(p$rect[2]), mm(p$rect[3]), mm(p$rect[4]), just = c("left", "bottom"), xscale = p$ext[1:2], yscale = p$ext[3:4]))
  for (l in p$layers) mp_draw_area(l$g, l$fill %||% NA, l$col %||% NA, l$lwd %||% 0.5)
  grid::popViewport()
}

mp_style_plot <- function(d, o) {
  W <- 175; H <- 112; tl <- 5.4; tb <- 4; lw <- 48; two <- d$deep >= 1 && !mp_off(o, "region"); half <- (H - 1.5 - 1 - 2 * tb - 3) / 2
  main <- mp_place(o, "main", c(2 * tl + 0.6 + lw + 5, 1 + tb, W - 2 * tl - lw - 5 - 1.6, H - 2.5 - tb))
  box <- if (!is.null(d$shape)) mp_bbox(d$shape) else mp_box_around(d$pts$lon, d$pts$lat, if (nrow(d$pts) > 1) 0.25 * o$radius else o$radius)
  p <- mp_main(d, o, main, box, if (is.null(d$shape)) 0 else 0.22, o$background %||% "satellite"); p <- mp_extras(p, d, o)
  a <- mp_country_panel(d, o, c(tl + 0.6, H - 1.5 - half, lw, half), min(1, d$deep), neighbours = TRUE, ticks = c("left", "bottom"))
  b <- if (two) { q <- mp_unit_panel(d, o, c(tl + 0.6, 1 + tb, lw, half), 1, 1, plain = FALSE, ticks = c("left", "bottom")); q$mark <- c(mp_x(q, d$pts$lon[1]), mp_y(q, d$pts$lat[1]), 1.2); q }
  draw <- function() {
    mp_panel(a, o); mp_panel(b, o); mp_panel(p, o); mp_names(a, mp_others(d), 4.6 * o$size, "#444444", NULL, o = o); m <- if (two) b$mark else if (!a$hide) a$mark
    if (two) { mp_zoom_to(a, b$rect, o, d$col$first); mp_names(b, mp_kids(d$levels, 1, d$unit[[2]]$gid), 4.6 * o$size, "black", "white", avoid = rbind(c(m[1] - 1.5, m[2] - 1.5, m[1] + 1.5, m[2] + 1.5)), o = o); mp_circle(m[1], m[2], 1, d$col$second, "white", 0.8) } else if (!is.null(m)) mp_ring(a$mark, d$col$first)
    if (o$connector == "lines" && !is.null(m)) for (e in mp_wide_corners(m, p$rect)) mp_line(c(m[1], e[1]), c(m[2], e[2]), "black", 0.9, 2) else if (o$connector != "none" && !is.null(m)) mp_join(m[1:2] + c(1.5, 0), mp_side(p$rect, m[1:2]), o$connector, d$col$second, 1.4)
    key <- c(mp_site_key(d, o), p$key, if (d$deep >= 1) mp_key(d$full(1), if (two) d$col$parent else d$col$highlight)); L <- mp_plan(p, d, o, mp_blocks(key, mp_ramp_block(p$ramp)), d$shape, north = 10, legend_at = c("br", "bl", "tr", "tl"), site = 5.5)
    mp_draw_sites(p, d, o, 5.5); mp_finish(p, d, o, L)
  }
  mp_with_photos(list(W = W, H = H, draw = draw), o)
}

mp_style_inset <- function(d, o) {
  f <- d$focus; W <- 160; H <- 112; tl <- 5.4; tb <- 4; main <- mp_place(o, "main", c(tl + 0.6, 1 + tb, W - tl - 1.6, H - 2.5 - tb)); fu <- d$fine[[f + 1]]
  p <- mp_main(d, o, main, mp_bbox(mp_main_part(fu, d$pts)), c(0.06, 0.2, 0.06, 0.08), o$background %||% "satellite"); plain <- is.null(p$bg)
  if (plain) p$fill <- d$col$sea
  p <- mp_abroad(p, d, fill = if (plain) d$col$near else NA, col = p$ink, lwd = 0.7)
  if (plain) p <- mp_add(p, d$near[[f + 1]], fill = d$col$land, col = "#777777", lwd = 0.5)
  kids <- mp_kids(d$near, f, fu$gid) %||% fu; soft <- if (plain) d$col$parent else grDevices::adjustcolor(d$col$parent, 0.35)
  p <- mp_add(p, kids, fill = soft, col = if (p$dark) "#FFFFFFAA" else "#444444", lwd = 0.6); p$colors <- "parent"
  p <- mp_extras(p, d, o); p <- mp_add(p, fu, fill = NA, col = p$ink, lwd = 1.4); if (!plain) p <- mp_add(p, d$levels[[1]], fill = NA, col = p$ink, lwd = 0.7)
  bb <- mp_bbox(mp_main_part(d$levels[[1]], d$pts)); asp <- (bb[3] - bb[1]) * cos(mean(bb[c(2, 4)]) * pi / 180) / (bb[4] - bb[2]); ih <- if (asp > 1) max(22, 36 / asp) else 36; iw <- min(38, max(22, ih * asp))
  s <- mp_page_points(p, d); at <- mp_corner(p, iw, ih, mp_clip_page(p, fu), NULL, s, c("tl", "bl", "br", "tr"), 0)
  a <- mp_country_panel(d, o, c(at[1:2], iw, ih), f, neighbours = TRUE); a$lwd <- 1
  draw <- function() {
    mp_panel(p, o); key <- c(mp_site_key(d, o), mp_key(d$full(f), d$col$parent), p$key); L <- mp_plan(p, d, o, mp_blocks(key, mp_ramp_block(p$ramp)), fu, used = list(at))
    av <- rbind(L$avoid, c(a$rect[1:2], a$rect[1:2] + a$rect[3:4])); u <- mp_names(p, kids, 6 * o$size, p$ink, p$halo, avoid = av, o = o); mp_names(p, p$abroad, 7 * o$size, p$ink, p$halo, avoid = u, o = o)
    mp_panel(a, o); mp_draw_sites(p, d, o); mp_finish(p, d, o, L)
  }
  mp_with_photos(list(W = W, H = H, draw = draw), o)
}

mp_style_simple <- function(d, o) {
  f <- d$focus; W <- 140; H <- 105; tl <- 5.4; tb <- 4; main <- mp_place(o, "main", c(tl + 0.6, 1 + tb, W - tl - 1.6, H - 2.5 - tb)); fu <- d$fine[[f + 1]]
  p <- mp_main(d, o, main, mp_bbox(if (f == 0) mp_main_part(fu, d$pts) else fu), 0.09, o$background %||% "none"); plain <- is.null(p$bg)
  if (plain) p$fill <- d$col$sea
  if (f > 0 || length(d$iso) == 1L) p <- mp_abroad(p, d, fill = if (plain) d$col$near else NA, col = if (p$dark) "white" else "#888888") else if (plain) p <- mp_add(p, mp_others(d), fill = d$col$near, col = "#999999", lwd = 0.4)
  if (plain && f > 0) p <- mp_add(p, d$near[[f + 1]], fill = d$col$near, col = "#999999", lwd = 0.4)
  kids <- mp_kids(d$near, f, fu$gid) %||% fu; p <- mp_add(p, kids, fill = if (plain) d$col$land else NA, col = if (p$dark) "#FFFFFFAA" else "#777777", lwd = 0.5)
  p <- mp_extras(p, d, o); edge <- if (plain) "black" else d$col$focus; p <- mp_add(p, fu, fill = NA, col = edge, lwd = 1.5)
  draw <- function() {
    mp_panel(p, o); L <- mp_plan(p, d, o, mp_blocks(c(mp_site_key(d, o), mp_key(d$full(f), if (plain) d$col$land else NA, edge, 1), p$key), mp_ramp_block(p$ramp)), fu)
    u <- mp_names(p, kids, 6 * o$size, if (p$dark) "white" else "#222222", p$halo, avoid = L$avoid, o = o)
    if (f > 0) { z <- d$near[[f + 1]]; u <- mp_names(p, z[!z$gid %in% fu$gid, ], 5.2 * o$size, if (p$dark) "white" else "#6E6E6E", if (p$dark) p$halo, avoid = u, o = o) }
    mp_names(p, p$abroad, 5.6 * o$size, if (p$dark) "white" else "#6E6E6E", if (p$dark) p$halo, avoid = u, o = o); mp_draw_sites(p, d, o); mp_finish(p, d, o, L)
  }
  mp_with_photos(list(W = W, H = H, draw = draw), o)
}

# Studies in several places: each site has its image, joined with a line. The
# image is the photo of the site or, without a photo, its satellite view.
mp_style_sites <- function(d, o) {
  d$book$views <- TRUE
  n <- nrow(d$pts); f <- d$focus; many <- length(d$iso) > 1L; W <- 190; cw <- 46; tl <- 5.4; tb <- 4; gap <- 1.6
  hu <- d$fine[[f + 1]]; box <- mp_bbox(mp_main_part(hu, d$pts))
  if (f == 0L && !many) box <- mp_bbox(mp_main_part(d$levels[[1]], d$pts))
  item <- do.call(c, lapply(seq_len(n), function(i) { k <- which(o$photo_site == i); if (length(k)) lapply(k, function(j) list(id = paste0("photo", j), site = i, file = o$photos[j])) else if (n <= 12L) list(list(id = paste0("window", i), site = i)) }))
  item <- c(item, lapply(which(o$photo_site == 0L), function(j) list(id = paste0("photo", j), site = 0L, file = o$photos[j])))
  m <- length(item); two <- m > 5L; ncol <- if (two) ceiling(m / 2) else m
  iw <- if (m) min(46, (W - 2 - gap * (ncol - 1)) / ncol) else 0; ih <- if (m) min(33, iw * 0.74) else 0; band <- if (m) ih + 5.4 else 0
  mw <- W - cw - 3 - tl - 0.6; asp <- (box[3] - box[1]) * cos(mean(box[c(2, 4)]) * pi / 180) / max(1e-9, box[4] - box[2]); mh <- min(118, max(78, mw / asp))
  full <- c(tl + 0.6, 1 + band + tb, mw, mh); H <- full[2] + mh + (if (two) band else 0) + 1.5; main <- mp_place(o, "main", full); cx <- W - cw / 2 - 0.5
  p <- mp_main(d, o, main, box, c(0.09, 0.07, 0.10, 0.07), o$background %||% "none"); plain <- is.null(p$bg)
  if (plain) p$fill <- d$col$sea
  # Colour of each unit with sites.
  hue <- nrow(hu) <= 8L && f > 0L || many && nrow(hu) <= 8L; tone <- if (hue) unlist(d$col[paste0("unit", seq_len(nrow(hu)))]) else rep(d$col$parent, nrow(hu))
  p$colors <- c(if (plain) c("land", "sea"), if (hue) paste0("unit", seq_len(nrow(hu))) else "parent"); p$color_names <- if (hue) stats::setNames(hu$name, paste0("unit", seq_len(nrow(hu))))
  p <- if (many) mp_add(p, mp_others(d), fill = if (plain) d$col$near else NA, col = if (p$dark) "#FFFFFFAA" else "#999999", lwd = 0.4) else mp_abroad(p, d, fill = if (plain) d$col$near else NA, col = if (p$dark) "white" else "#777777", lwd = 0.7)
  if (f > 0L) p <- mp_add(p, d$near[[f + 1]], fill = if (plain) d$col$land else NA, col = if (p$dark) "#FFFFFF88" else "#9A958A", lwd = 0.45)
  for (i in seq_len(nrow(hu))) p <- mp_add(p, hu[i, ], fill = if (plain) tone[i] else grDevices::adjustcolor(tone[i], if (p$dark) 0.35 else 0.5), col = if (p$dark) "white" else "#3D3A34", lwd = 0.8)
  for (k in rev(seq_len(max(0L, f - 1L)))) p <- mp_add(p, d$near[[k + 1]], fill = NA, col = if (p$dark) "white" else "#4A463F", lwd = if (k == 1L) 1.2 else 0.8)
  p <- mp_extras(p, d, o); if (!many) p <- mp_add(p, d$levels[[1]], fill = NA, col = p$ink, lwd = 1.1)
  # Images in one row, or two when there are many, in the order of the map.
  row <- list()
  if (m) {
    at <- d$book$at; where <- vapply(item, `[[`, 0L, "site"); x <- ifelse(where > 0L, at[pmax(where, 1L), 1], Inf); y <- ifelse(where > 0L, at[pmax(where, 1L), 2], -Inf)
    up <- if (two) rank(-y, ties.method = "first") <= floor(m / 2) else rep(FALSE, m)
    for (side in c(FALSE, TRUE)) {
      k <- which(up == side); k <- k[order(x[k])]; long <- length(k) * iw + (length(k) - 1) * gap; x0 <- if (long <= mw) full[1] + (mw - long) / 2 else (W - long) / 2
      for (j in seq_along(k)) {
        q <- item[[k[j]]]; if (mp_off(o, q$id)) next
        q$rect <- mp_place(o, q$id, c(x0 + (j - 1) * (iw + gap), if (side) H - 1.2 - ih else 5.2, iw, ih)); r <- q$rect[3] / q$rect[4]
        q$img <- if (is.null(q$file)) mp_close(d, o, q$site, r) else mp_photo(q$file, r)
        q$name <- if (q$site) { v <- d$pts$label[q$site]; if (nzchar(v)) v else d$place[q$site] } else ""
        row[[length(row) + 1L]] <- q
      }
    }
  }
  ph <- if (many) cw * 0.55 else min(52, mh * 0.56); lb <- c(W - cw - 0.5, full[2] + mh - ph - 4.4, cw, ph)
  a <- if (many) mp_world_panel(d, o, lb) else mp_country_panel(d, o, lb, min(1L, f), neighbours = TRUE)
  draw <- function() {
    mp_panel(p, o); d$book$lines <- mp_tie_boxes(o, row); L <- mp_plan(p, d, o, NULL, hu, north = 10, room = 34)
    for (q in mp_tied(o, row)) if (!is.null(q$img)) mp_tie(o, q$id, q$rect)
    u <- mp_names(p, hu, 7 * o$size, if (p$dark) "white" else "#1E1C18", if (plain) NULL else p$halo, "bold", avoid = rbind(L$avoid, d$book$lines), o = o)
    if (f > 0L) { z <- d$near[[f + 1]]; u <- mp_names(p, z[!z$gid %in% hu$gid, ], 5 * o$size, if (p$dark) "white" else "#8B8578", if (p$dark) p$halo, avoid = u, o = o) }
    mp_names(p, if (many) mp_others(d) else p$abroad, 5.8 * o$size, if (p$dark) "white" else "#6E6E6E", if (p$dark) p$halo, avoid = u, o = o)
    mp_draw_sites(p, d, o)
    for (q in row) if (!is.null(q$img)) {
      r <- q$rect; mp_image(q$img, r); mp_outline(r, NA, if (q$site) d$tint[q$site] else "black", 1.4)
      if (is.null(q$file) && is.null(o$edit[[q$id]]$image)) mp_site(r[1] + r[3] / 2, r[2] + r[4] / 2, 3.2, d$symbol, d$tint[q$site])
      mp_seen(o, q$id, r, if (is.null(q$file)) "window" else "photo", shape = mp_shape(r))
      if (nzchar(q$name)) mp_label(o, paste0("title-", q$id), r[1] + r[3] / 2, r[2] - 2, q$name, 6.8 * o$size, face = "bold", room = r[3] + 1)
    }
    if (!is.null(a) && !a$hide) mp_label(o, "title-country", lb[1] + cw / 2, full[2] + mh - 2, toupper(mp_t("location", o$lang)), 6.6 * o$size, face = "bold", room = cw)
    mp_panel(a, o); if (!is.null(a) && !a$hide) mp_view_box(a, p$ext, d$col$first)
    one <- nrow(hu) > 1L && !hue
    key <- c(mp_site_key(d, o), if (f == 0L && !many) NULL else if (one) mp_key(d$type(f), tone[1]) else do.call(c, lapply(seq_len(nrow(hu)), function(i) mp_key(if (nrow(hu) == 1L) d$full(f) else hu$name[i], tone[i]))), p$key)
    bl <- mp_blocks(key, mp_ramp_block(p$ramp)); z <- 6.2 * o$size; top <- if (is.null(a) || a$hide) full[2] + mh - 1 else lb[2] - 2.4; room <- top - full[2]
    repeat { q <- mp_legend_room(o, bl, z); if (is.null(q) || (q$total <= cw && q$height <= room) || z < 3.6) break; z <- z * 0.96 }
    if (!is.null(q)) mp_put_legend(o, cx - max(q$total, cw) / 2, top, bl, z, max(q$total, cw))
    mp_finish(p, d, o, L)
  }
  list(W = W, H = H, draw = draw)
}
# Satellite view of one site, or the image the user placed there.
mp_close <- function(d, o, i, ratio) {
  own <- o$edit[[paste0("window", i)]]$image
  if (!is.null(own)) return(mp_photo(own, ratio))
  e <- mp_extent(mp_box_around(d$pts$lon[i], d$pts$lat[i], o$radius), ratio, 1, 0)
  a <- mp_try(mp_background("satellite", e, 700)$img, "The close view"); if (!is.null(a)) d$credit(mp_providers$satellite$credit)
  a
}
# World with the countries of the study.
mp_world_panel <- function(d, o, rect) {
  p <- mp_new_panel(o, "country", mp_place(o, "country", rect), c("sea", "highlight"), fill = d$col$sea); p$ext <- c(-180, 180, -60, 84)
  k <- p$rect[3] / p$rect[4] * 0.8; if (k > 360 / 144) { m <- 360 / k; p$ext[3:4] <- 12 + c(-m, m) / 2 }
  if (p$hide) return(p)
  p <- mp_add(p, mp_others(d), fill = d$col$near, col = "#A5A29A", lwd = 0.2)
  mp_add(p, d$levels[[1]], fill = d$col$highlight, col = "black", lwd = 0.3)
}
# Rectangle of the main map inside a small panel.
mp_view_box <- function(a, e, col) {
  x <- mp_x(a, e[1:2]); y <- mp_y(a, e[3:4]); r <- a$rect
  x <- pmin(pmax(x, r[1] + 0.5), r[1] + r[3] - 0.5); y <- pmin(pmax(y, r[2] + 0.5), r[2] + r[4] - 0.5)
  if (diff(x) < 3 || diff(y) < 3) mp_circle(mean(x), mean(y), 2.6, NA, col, 1.3) else if (diff(x) * diff(y) < 0.6 * r[3] * r[4]) mp_rect(x[1], y[1], diff(x), diff(y), NA, col, 1.3)
}

mp_style_sheet <- function(d, o) {
  f <- d$focus; W <- 297; H <- 210; m <- 7; cw <- 84; two <- f >= 2 && !mp_off(o, "region"); fu <- d$fine[[f + 1]]; k <- min(8L, length(o$photos))
  cx <- W - m - cw - 2; full <- c(m + 8, m + 8, cx - m - 13, H - 2 * m - 22); main <- mp_place(o, "main", full); rx <- cx + 2; bw <- cw - 4
  p <- mp_main(d, o, main, mp_bbox(fu), 0.08, o$background %||% "satellite", ticks = c("left", "bottom", "top", "right"), within = fu)
  p$grid <- TRUE; p$grid_col <- if (p$dark) "#FFFFFF55" else "#00000033"
  if (is.null(p$bg)) p <- mp_add(p, mp_kids(d$near, f, fu$gid) %||% fu, fill = d$col$land, col = "#888888", lwd = 0.5)
  p <- mp_extras(p, d, o); p <- mp_add(p, d$near[[f + 1]], fill = NA, col = if (p$dark) "#FFFFFFAA" else "#555555", lwd = 0.7); p <- mp_add(p, fu, fill = NA, col = d$col$focus, lwd = 2.4)
  top <- H - m - 6; ph <- if (is.null(o$trial)) 56 else 47; pw <- if (two) 38 else bw
  a <- mp_country_panel(d, o, c(rx, top - ph, pw, ph), if (two) f - 1 else f, neighbours = TRUE, mark = if (two) d$col$parent else d$col$highlight); b <- if (two) mp_unit_panel(d, o, c(rx + pw + 4, top - ph, pw, ph), f - 1, f)
  y <- top - ph - 3; row <- list(); v <- o$block; tr <- NULL
  rows <- list(c("project", v$project), c("institution", v$institution), c("author", v$author), c("advisor", v$advisor), c("date", v$date %||% format(Sys.Date(), "%d/%m/%Y")), c("sheet", v$sheet %||% "L-01")); rows <- rows[lengths(rows) == 2L]
  bh <- 7.4 * (length(rows) + 1); if (k) { most <- if (k <= 4L) 2 else 3; hh <- if (k <= 2L) { if (is.null(o$trial)) 38 else 30 } else mp_photo_grid(k, most)[1] * (if (is.null(o$trial)) 24 else 17); row <- mp_photo_row(o, c(rx, y - hh, bw, hh), if (k > 2L) 1.4 else 4, seq_len(k), most); y <- y - hh - 3 }
  if (!is.null(o$trial)) { tr <- mp_place(o, "trial", c(rx, y - 32, bw, 26)); y <- y - 35 }
  blk <- mp_place(o, "block", c(rx, m, bw, bh)); qr <- if (!is.null(o$qr)) { q <- unclass(qrcode::qr_code(o$qr)); array(1 - rep(matrix(as.numeric(q), nrow(q)), 3), c(dim(q), 3)) }
  draw <- function() {
    mp_rect(m - 3, m - 3, W - 2 * m + 6, H - 2 * m + 6, NA, "black", 2); mp_rect(m - 1.6, m - 1.6, W - 2 * m + 3.2, H - 2 * m + 3.2, NA, "black", 0.6); mp_line(c(cx, cx), c(m - 1.6, H - m + 1.6), "black", 0.6)
    mp_label(o, "title", full[1] + full[3] / 2, H - m - 4.5, toupper(o$title %||% paste0(mp_t("location", o$lang), " - ", d$full(f))), 14, face = "bold", room = full[3])
    mp_panel(p, o); mp_panel(a, o); mp_panel(b, o)
    cap <- function(q, t) if (!is.null(q) && !q$hide) mp_label(o, paste0("title-", q$id), q$rect[1] + q$rect[3] / 2, q$rect[2] + q$rect[4] + 2.2, toupper(t), 6.5, face = "bold", room = q$rect[3]); cap(a, d$name(0)); if (two) cap(b, d$full(f - 1))
    if (two) { mp_zoom_to(a, b$rect, o, d$col$first); mp_ring(b$mark, d$col$first) } else if (!a$hide) mp_ring(a$mark, d$col$first)
    L <- mp_plan(p, d, o, NULL, fu, north = 17, room = 50, site = 7); mp_names(p, fu, 11 * o$size, p$ink, p$halo, avoid = L$avoid, o = o); mp_draw_sites(p, d, o, 7); mp_draw_photos(o, row)
    if (!is.null(tr) && !mp_off(o, "trial")) { mp_label(o, "title-trial", tr[1] + tr[3] / 2, tr[2] + tr[4] + 2, toupper(mp_t("trial", o$lang)), 6.5, face = "bold"); mp_draw_trial(o$trial, tr); mp_seen(o, "trial", tr, "panel") }
    key <- c(if (two) mp_key(d$full(f - 1), d$col$parent), mp_key(d$full(f), NA, d$col$focus, 2), mp_site_key(d, o), p$key); bl <- mp_blocks(key, mp_ramp_block(p$ramp)); z <- 8 * o$size; room <- y - (m + bh + 3)
    repeat { q <- mp_legend_room(o, bl, z); if (is.null(q) || (q$total <= bw && q$height <= room) || z < 4) break; z <- z * 0.95 }
    mp_put_legend(o, rx, y, bl, z, bw); mp_finish(p, d, o, L)
    if (!mp_off(o, "block")) mp_draw_block(o, rows, blk, qr)
    t <- paste(d$book$credit, collapse = " | "); if (isTRUE(o$credits)) mp_text(full[1], m - 0.9, t, mp_fit(t, 4.6, full[3]), "#666666", h = 0, v = 0)
  }
  list(W = W, H = H, draw = draw, foot = FALSE)
}
mp_draw_block <- function(o, rows, r, qr) {
  do.call(mp_rect, c(as.list(r), list("white", "black", 0.8))); n <- length(rows) + 1; rh <- r[4] / n; qw <- if (is.null(qr)) 0 else min(21, r[4] * 0.75)
  for (i in seq_along(rows)) {
    y <- r[2] + r[4] - i * rh; room <- r[3] - if (y < r[2] + qw) qw else 0; t <- rows[[i]][2]
    mp_line(c(r[1], r[1] + room), c(y, y), "black", 0.4); mp_text(r[1] + 1.5, y + rh / 2, mp_word(mp_t(rows[[i]][1], o$lang)), 6, "#555555", h = 0)
    mp_text(r[1] + 20, y + rh / 2, t, mp_fit(t, 7.5, room - 22, "bold"), face = "bold", h = 0)
  }
  mp_text(r[1] + 1.5, r[2] + rh / 2, mp_t("datum", o$lang), 6, "#555555", h = 0)
  if (qw) { x <- r[1] + r[3] - qw; mp_rect(x, r[2], qw, qw, "white", "black", 0.4); grid::grid.raster(qr, mm(x + qw / 2), mm(r[2] + qw / 2), mm(qw - 2.4), mm(qw - 2.4), interpolate = FALSE) }
  mp_seen(o, "block", r, "panel")
}

# Small plan of the trial: a data frame (for example a field book from 'inti')
# or a list with the number of treatments and repetitions.
mp_draw_trial <- function(t, r) {
  if (is.data.frame(t)) {
    tr <- mp_column(t, c("treatment", "tratamiento", "treat", "trat", "ntreat", "genotype", "genotipo")); if (is.null(tr)) mp_stop("The trial needs a column `treatment`.")
    a <- mp_column(t, c("rows", "row", "fila", "rep", "reps", "block", "bloque")) %||% rep(1, nrow(t)); b <- mp_column(t, c("cols", "col", "columna"))
    a <- as.integer(factor(a)); b <- if (is.null(b)) stats::ave(a, a, FUN = seq_along) else as.integer(factor(b))
  } else { n <- t$treatments; k <- t$reps; g <- expand.grid(b = seq_len(n), a = seq_len(k)); a <- g$a; b <- g$b; tr <- paste0("T", (b + (a - 1) * 2 - 1) %% n + 1) }
  lv <- unique(as.character(tr)); lv <- lv[order(nchar(lv), lv)]; col <- grDevices::hcl.colors(length(lv), "Set 3"); w <- r[3] / max(b); h <- r[4] / max(a)
  for (i in seq_along(a)) { x <- r[1] + (b[i] - 1) * w; y <- r[2] + r[4] - a[i] * h; mp_rect(x, y, w * 0.94, h * 0.9, col[match(tr[i], lv)], "#333333", 0.4); if (w > 3) mp_text(x + w * 0.47, y + h * 0.45, as.character(tr[i]), mp_fit(as.character(tr[i]), 6, w * 0.85)) }
}
