# Everything is drawn in millimetres on a canvas of the size of the figure.
mm <- function(x) grid::unit(x, "native")
mp_gp <- function(...) grid::gpar(...)

mp_rect <- function(x, y, w, h, fill = NA, col = "black", lwd = 0.6, lty = 1) {
  grid::grid.rect(mm(x), mm(y), mm(w), mm(h), just = c("left", "bottom"), gp = mp_gp(fill = fill, col = col, lwd = lwd, lty = lty, linejoin = "mitre"))
}
mp_line <- function(x, y, col = "black", lwd = 0.6, lty = 1) {
  grid::grid.lines(mm(x), mm(y), gp = mp_gp(col = col, lwd = lwd, lty = lty, lineend = "butt"))
}
mp_poly <- function(x, y, fill = "black", col = NA, lwd = 0.4) {
  grid::grid.polygon(mm(x), mm(y), gp = mp_gp(fill = fill, col = col, lwd = lwd, linejoin = "mitre"))
}
mp_circle <- function(x, y, r, fill = NA, col = "black", lwd = 0.8, lty = 1) {
  t <- seq(0, 2 * pi, length.out = 121)
  grid::grid.polygon(mm(x + r * cos(t)), mm(y + r * sin(t)), gp = mp_gp(fill = fill, col = col, lwd = lwd, lty = lty))
}
mp_text <- function(x, y, label, size = 7, col = "black", face = "plain", h = 0.5, v = 0.5, rot = 0, halo = NULL, hw = 0.32) {
  if (!length(label) || !any(nzchar(label))) return(invisible())
  put <- function(dx, dy, col) grid::grid.text(label, mm(x + dx), mm(y + dy), hjust = h, vjust = v, rot = rot, gp = mp_gp(fontsize = size, col = col, fontface = face, lineheight = 0.95))
  if (!is.null(halo)) for (a in seq(0, 2 * pi, length.out = 13)[-13]) put(hw * cos(a), hw * sin(a), halo)
  put(0, 0, col)
}
# Width of a text in millimetres of the canvas.
mp_wide <- function(label, size = 7, face = "plain") {
  vapply(as.character(label), function(l) if (!nzchar(l)) 0 else
    grid::convertWidth(grid::grobWidth(grid::textGrob(l, gp = mp_gp(fontsize = size, fontface = face))), "native", valueOnly = TRUE), 0, USE.NAMES = FALSE)
}
mp_fit <- function(label, size, room, face = "plain", least = 3.5) max(least, min(size, size * room / max(0.1, max(mp_wide(label, size, face)))))
mp_wrap <- function(label, size, room, face = "plain") {
  w <- strsplit(label, " ", fixed = TRUE)[[1]]; out <- character(); now <- ""
  for (k in w) { try <- if (nzchar(now)) paste(now, k) else k
    if (mp_wide(try, size, face) > room && nzchar(now)) { out <- c(out, now); now <- k } else now <- try }
  c(out, now)
}

# Coordinates ---------------------------------------------------------------

mp_steps <- c(60, 30, 20, 15, 10, 5, 2, 1, 1/2, 1/3, 1/6, 1/12, 1/30, 1/60, 1/120, 1/180, 1/360, 1/720, 1/1800, 1/3600, 1/7200)

mp_degrees <- function(v, axis, step, lang = "en") {
  v <- if (axis == "x") ((v + 180) %% 360) - 180 else v
  s <- round(abs(v) * 3600, 1); d <- s %/% 3600; m <- (s %% 3600) %/% 60; q <- round(s %% 60, 1)
  txt <- if (step >= 1) paste0(d, "\u00b0") else if (step >= 1 / 60 - 1e-9) ifelse(m == 0, paste0(d, "\u00b0"), sprintf("%d\u00b0%02d'", as.integer(d), as.integer(m))) else
    sprintf("%d\u00b0%02d'%s\"", as.integer(d), as.integer(m), formatC(q, width = if (step < 1 / 3600) 4 else 2, flag = "0", format = "f", digits = if (step < 1 / 3600) 1 else 0))
  side <- if (axis == "x") mp_t(ifelse(v < 0, "W", "E"), lang) else mp_t(ifelse(v < 0, "S", "N"), lang)
  paste0(txt, ifelse(s == 0 | (axis == "x" & s == 648000), "", side))
}

mp_breaks <- function(lo, hi, room, axis, size, lang) {
  best <- NULL
  for (s in mp_steps) {
    first <- ceiling(lo / s - 1e-9) * s
    if (first > hi) next
    b <- seq(first, hi + 1e-9, by = s)
    w <- max(mp_wide(mp_degrees(b, axis, s, lang), size)) + 2.2
    if (length(b) > 1L && room * s / (hi - lo) < w) break
    best <- list(at = b, step = s)
    if (length(b) >= 6L) break
  }
  best %||% list(at = numeric(), step = 1)
}

# Frame around a map, in the five designs.
mp_frame <- function(r, type = "simple", tx = NULL, ty = NULL, col = "black", lwd = 0.8) {
  if (mp_shape(r) != "square") { mp_outline(r, NA, col, lwd); if (type == "double") mp_outline(r, NA, col, lwd, 0.9); return(invisible()) }
  x <- r[1]; y <- r[2]; w <- r[3]; h <- r[4]
  if (type == "corners") {
    k <- min(w, h) * 0.12
    for (i in 0:1) for (j in 0:1) { cx <- x + i * w; cy <- y + j * h; sx <- 1 - 2 * i; sy <- 1 - 2 * j
      mp_line(c(cx + sx * k, cx, cx), c(cy, cy, cy + sy * k), col, lwd * 2) }
    return(invisible())
  }
  if (type == "zebra") {
    b <- 1
    cut <- function(t, lo, len) { t <- sort(unique(c(lo, t, lo + len))); if (length(t) < 5) t <- seq(lo, lo + len, length.out = 9); t }
    px <- cut(tx, x, w); py <- cut(ty, y, h)
    for (i in seq_len(length(px) - 1)) for (s in 0:1) mp_rect(px[i], if (s) y + h else y - b, px[i + 1] - px[i], b, if ((i + s) %% 2) "black" else "white", col, 0.35)
    for (i in seq_len(length(py) - 1)) for (s in 0:1) mp_rect(if (s) x + w else x - b, py[i], b, py[i + 1] - py[i], if ((i + s) %% 2) "black" else "white", col, 0.35)
    mp_rect(x - b, y - b, w + 2 * b, h + 2 * b, NA, col, 0.7)
    return(mp_rect(x, y, w, h, NA, col, 0.5))
  }
  if (type %in% c("double", "antique")) mp_rect(x - 0.9, y - 0.9, w + 1.8, h + 1.8, NA, col, lwd * 1.3)
  if (type == "antique") {
    mp_rect(x + 0.7, y + 0.7, w - 1.4, h - 1.4, NA, col, 0.3)
    for (i in 0:1) for (j in 0:1) mp_rect(x + i * w - 1.3, y + j * h - 1.3, 2.6, 2.6, "white", col, 0.7)
    for (i in 0:1) for (j in 0:1) mp_chakana(x + i * w, y + j * h, 0.95, col)
  }
  mp_rect(x, y, w, h, NA, col, lwd * if (type == "simple") 1 else 0.6)
}

mp_ticks <- function(p, size, lang, col = "black") {
  r <- p$rect; e <- p$ext; sides <- p$ticks %||% c("left", "bottom")
  bx <- mp_breaks(e[1], e[2], r[3], "x", size, lang); by <- mp_breaks(e[3], e[4], r[4], "y", size, lang)
  tx <- mp_x(p, bx$at); ty <- mp_y(p, by$at)
  off <- switch(p$frame %||% "simple", zebra = 1, double = 0.9, antique = 0.9, 0); L <- 0.9
  lx <- mp_degrees(bx$at, "x", bx$step, lang); ly <- mp_degrees(by$at, "y", by$step, lang)
  in_x <- function(w) tx - w / 2 > r[1] - 3 & tx + w / 2 < r[1] + r[3] + 3
  in_y <- function(w) ty - w / 2 > r[2] - 1.5 & ty + w / 2 < r[2] + r[4] + 1.5
  if (length(tx)) { ok <- in_x(mp_wide(lx, size))
    for (i in which(ok)) {
      if ("bottom" %in% sides) { mp_line(rep(tx[i], 2), r[2] - off - c(0, L), col, 0.5); mp_text(tx[i], r[2] - off - L - 0.4, lx[i], size, col, v = 1) }
      if ("top" %in% sides) { mp_line(rep(tx[i], 2), r[2] + r[4] + off + c(0, L), col, 0.5); mp_text(tx[i], r[2] + r[4] + off + L + 0.4, lx[i], size, col, v = 0) }
    } }
  if (length(ty)) { ok <- in_y(mp_wide(ly, size))
    for (i in which(ok)) {
      if ("left" %in% sides) { mp_line(r[1] - off - c(0, L), rep(ty[i], 2), col, 0.5); mp_text(r[1] - off - L - 0.4, ty[i], ly[i], size, col, v = 0, rot = 90) }
      if ("right" %in% sides) { mp_line(r[1] + r[3] + off + c(0, L), rep(ty[i], 2), col, 0.5); mp_text(r[1] + r[3] + off + L + 0.4, ty[i], ly[i], size, col, v = 1, rot = 90) }
    } }
  list(x = tx, y = ty)
}

# Scale bar ------------------------------------------------------------------

mp_round_scale <- function(km) {
  k <- 10^floor(log10(km)); f <- c(5, 2, 1)
  k * f[f * k <= km][1]
}
mp_km_per_mm <- function(p) (p$ext[2] - p$ext[1]) / p$rect[3] * 111.32 * cos(mean(p$ext[3:4]) * pi / 180)

mp_scale <- function(p, x, y, room = 34, size = 6, col = "black", halo = "white") {
  full <- mp_round_scale(room * mp_km_per_mm(p)); len <- full / mp_km_per_mm(p)
  m <- full < 1; val <- c(0, full / 2, full) * if (m) 1000 else 1
  n <- 4; h <- 1.15
  mp_rect(x - 0.35, y - 0.35, len + 0.7, h + 0.7, halo, NA)
  for (i in seq_len(n)) mp_rect(x + (i - 1) * len / n, y, len / n, h, if (i %% 2) col else "white", col, 0.4)
  mp_text(x + c(0, len / 2, len), rep(y + h + 0.7, 3), format(val, trim = TRUE, drop0trailing = TRUE, big.mark = ""), size, col, v = 0, halo = halo)
  mp_text(x + len + mp_wide(format(val[3], trim = TRUE), size) / 2 + 0.8, y + h + 0.7, if (m) "m" else "km", size, col, h = 0, v = 0, halo = halo)
  invisible(len)
}
mp_scale_width <- function(p, room) mp_round_scale(room * mp_km_per_mm(p)) / mp_km_per_mm(p) + 7

# North ----------------------------------------------------------------------

mp_chakana <- function(x, y, r, fill = "black", col = NA, hole = "white", lwd = 0.4) {
  a <- c(-1, 1, 1, 2, 2, 3, 3, 2, 2, 1, 1, -1, -1, -2, -2, -3, -3, -2, -2, -1)
  b <- c(3, 3, 2, 2, 1, 1, -1, -1, -2, -2, -3, -3, -2, -2, -1, -1, 1, 1, 2, 2)
  mp_poly(x + a * r / 3, y + b * r / 3, fill, col, lwd)
  if (!is.na(hole)) mp_circle(x, y, r * 0.24, hole, col, lwd)
}

mp_north <- function(x, y, s = 9, type = "arrow", lang = "en", col = "black", halo = NULL) {
  L <- function(dx, dy, k, z = 7) mp_text(x + dx, y + dy, mp_t(k, lang), z * s / 9, col, "bold", halo = halo)
  spike <- function(ang, len, wid) {
    r <- function(u, v) c(x + u * cos(ang) - v * sin(ang), y + u * sin(ang) + v * cos(ang))
    t <- r(len, 0); a <- r(wid, wid); b <- r(wid, -wid)
    mp_poly(c(x, t[1], a[1]), c(y, t[2], a[2]), "white", col, 0.35); mp_poly(c(x, t[1], b[1]), c(y, t[2], b[2]), col, col, 0.35)
  }
  if (type == "arrow") {
    w <- 0.21 * s; b <- y - 0.5 * s; t <- y + 0.28 * s; m <- b + 0.16 * s
    if (!is.null(halo)) mp_poly(c(x - w, x, x + w, x), c(b, t, b, m), halo, halo, 2)
    mp_poly(c(x - w, x, x), c(b, t, m), "white", col, 0.6); mp_poly(c(x + w, x, x), c(b, t, m), col, col, 0.6)
    L(0, 0.43 * s, "N", 8)
  } else if (type == "rose") {
    r <- 0.34 * s
    for (a in pi / 4 + 0:3 * pi / 2) spike(a, r * 0.62, r * 0.13)
    for (a in 0:3 * pi / 2) spike(a, r, r * 0.17)
    L(0, 0.46 * s, "N", 5.5); L(0, -0.46 * s, "S", 5.5); L(0.46 * s, 0, "E", 5.5); L(-0.46 * s, 0, "W", 5.5)
  } else if (type == "cross") {
    r <- 0.33 * s; mp_line(c(x - r, x + r), c(y, y), col, 0.8); mp_line(c(x, x), c(y - r, y + r * 0.7), col, 0.8)
    mp_poly(c(x - 0.09 * s, x, x + 0.09 * s), c(y + 0.12 * s, y + r, y + 0.12 * s), col); mp_circle(x, y, 0.05 * s, "white", col)
    L(0, 0.46 * s, "N", 5.5); L(0, -0.44 * s, "S", 5.5); L(0.44 * s, 0, "E", 5.5); L(-0.44 * s, 0, "W", 5.5)
  } else if (type == "circle") {
    r <- 0.34 * s; cy <- y - 0.1 * s
    mp_circle(x, cy, r, "white", col, 0.9); w <- 0.62 * r
    mp_poly(c(x - w, x, x), c(cy - 0.55 * r, cy + 0.9 * r, cy - 0.2 * r), "white", col, 0.5); mp_poly(c(x + w, x, x), c(cy - 0.55 * r, cy + 0.9 * r, cy - 0.2 * r), col, col, 0.5)
    L(0, 0.39 * s, "N", 7)
  } else {
    r <- 0.33 * s; cy <- y - 0.1 * s
    if (!is.null(halo)) mp_chakana(x, cy, r * 1.12, halo, halo, halo, 1.5)
    mp_chakana(x, cy, r, col, NA, "white")
    mp_poly(c(x - 0.1 * s, x, x + 0.1 * s), c(cy + r + 0.03 * s, cy + r + 0.17 * s, cy + r + 0.03 * s), "#C0392B")
    L(0, 0.52 * s, "N", 6.5)
  }
}

# Site symbols ---------------------------------------------------------------

mp_site <- function(x, y, s = 4, type = "pin", fill = "#D7301F", col = "white") {
  for (i in seq_along(x)) {
    f <- rep(fill, length.out = length(x))[i]; a <- x[i]; b <- y[i]
    if (type == "pin") {
      r <- 0.32 * s; cy <- b + 0.72 * s; t <- seq(-0.62, pi + 0.62, length.out = 40)
      mp_poly(c(a, a + r * cos(t)), c(b, cy + r * sin(t)), f, "#3A0D08", 0.45); mp_circle(a, cy, r * 0.42, "white", NA)
    } else if (type == "star") {
      t <- pi / 2 + 0:9 * pi / 5; r <- rep(c(0.5, 0.21), 5) * s; mp_poly(a + r * cos(t), b + r * sin(t), f, "black", 0.45)
    } else if (type == "triangle") {
      mp_poly(a + s * c(-0.4, 0, 0.4), b + s * c(-0.32, 0.42, -0.32), f, "black", 0.45)
    } else if (type == "square") {
      mp_rect(a - 0.32 * s, b - 0.32 * s, 0.64 * s, 0.64 * s, f, "black", 0.45)
    } else if (type == "chakana") {
      mp_chakana(a, b, 0.5 * s, f, "black", "white", 0.45)
    } else { mp_circle(a, b, 0.33 * s, f, "white", 1.6); mp_circle(a, b, 0.33 * s, f, "black", 0.45) }
  }
}

# Legend ---------------------------------------------------------------------

mp_legend_size <- function(blocks, size, title = NULL) {
  rh <- size * 0.56; key <- size * 0.95; u <- size / 6
  one <- lapply(blocks, function(b) {
    w <- vapply(b, function(i) switch(i$type, head = mp_wide(i$label, size, "bold"), ramp = max(mp_wide(i$title, size, "bold"), key + 1.2 * u + mp_wide(i$hi, size)),
                                      key + 1.2 * u + mp_wide(i$label, size)), 0)
    h <- sum(vapply(b, function(i) if (i$type == "ramp") 4.4 * rh else rh, 0))
    c(max(w), h)
  })
  w <- vapply(one, `[`, 0, 1); h <- vapply(one, `[`, 0, 2)
  list(w = w, total = sum(w) + 2.6 * u * (length(w) - 1) + 3 * u, height = max(h) + (if (length(title)) rh * 1.35 else 0) + 2.4 * u, rh = rh, key = key, u = u)
}

mp_legend <- function(x, top, blocks, size = 6, title = NULL, fill = "white", col = "black", width = NULL) {
  z <- mp_legend_size(blocks, size, title); W <- width %||% z$total
  mp_rect(x, top - z$height, W, z$height, fill, col, 0.5)
  y0 <- top - 1.2 * z$u
  if (length(title)) { mp_text(x + W / 2, y0 - z$rh * 0.6, title, size * 1.12, face = "bold"); y0 <- y0 - z$rh * 1.35 }
  cx <- x + 1.5 * z$u + max(0, (W - z$total) / 2) * (length(blocks) > 1)
  for (j in seq_along(blocks)) {
    y <- y0
    for (i in blocks[[j]]) {
      k <- z$key; m <- y - z$rh / 2
      if (i$type == "ramp") {
        mp_text(cx, m, i$title, size, face = "bold", h = 0); n <- 40; hh <- 3.1 * z$rh; b <- y - z$rh - hh - 0.1
        g <- grDevices::colorRampPalette(i$cols)(n)
        for (q in seq_len(n)) mp_rect(cx, b + (q - 1) * hh / n, k * 0.75, hh / n * 1.2, g[q], NA)
        mp_rect(cx, b, k * 0.75, hh, NA, "black", 0.35)
        mp_text(cx + k + 0.4, b + hh, format(i$hi, big.mark = ""), size, h = 0, v = 1); mp_text(cx + k + 0.4, b, format(i$lo, big.mark = ""), size, h = 0, v = 0)
        y <- y - 4.4 * z$rh; next
      }
      if (i$type == "head") mp_text(cx, m, i$label, size, face = "bold", h = 0)
      if (i$type == "fill") mp_rect(cx, m - z$rh * 0.31, k * 0.9, z$rh * 0.62, i$fill, i$col %||% "black", i$lwd %||% 0.4)
      if (i$type == "line") mp_line(cx + c(0, 0.9 * k), c(m, m), i$col, i$lwd %||% 1, i$lty %||% 1)
      if (i$type == "site") mp_site(cx + 0.45 * k, if (i$symbol == "pin") m - z$rh * 0.46 else m, z$rh * 0.95, i$symbol, i$fill)
      if (i$type != "head") mp_text(cx + k + 1.2 * z$u, m, i$label, size, h = 0)
      y <- y - z$rh
    }
    cx <- cx + z$w[j] + 2.6 * z$u
  }
  invisible(c(W, z$height))
}

# Photos and round windows ----------------------------------------------------

mp_photo <- function(path, ratio, px = 1000, as = "native") {
  mp_memo(list("photo", path, file.mtime(path), round(ratio, 3), px, as), {
    im <- tryCatch(magick::image_orient(magick::image_read(path)[1]), error = function(e) mp_stop("The photo could not be read: ", basename(as.character(path))))
    w <- if (ratio >= 1) px else round(px * ratio); h <- round(w / ratio)
    im <- magick::image_crop(magick::image_resize(im, sprintf("%dx%d^", w, h)), sprintf("%dx%d+0+0", w, h), gravity = "center")
    mp_as(as.integer(magick::image_data(im, "rgb")) / 255, as)
  })
}
mp_as <- function(a, as) switch(as, native = mp_native(a), disc = mp_disc(a), soft = mp_native(mp_soften(a)), a)
# Image ready for the device, so it is not converted again in every drawing.
mp_native <- function(a) {
  if (inherits(a, "nativeRaster") || is.null(a)) return(a)
  a[a < 0] <- 0; a[a > 1] <- 1; a <- round(a * 255)
  v <- function(k) a[, , k]
  al <- if (dim(a)[3] >= 4L) v(4) else 255
  n <- v(1) + 256 * v(2) + 65536 * v(3) + 16777216 * al
  n <- n - 4294967296 * (n >= 2147483648)
  structure(as.integer(t(n)), dim = dim(a)[1:2], class = "nativeRaster", channels = 4L)
}
mp_image <- function(a, r) {
  if (mp_shape(r) == "square") return(grid::grid.raster(a, mm(r[1]), mm(r[2]), mm(r[3]), mm(r[4]), just = c("left", "bottom"), interpolate = TRUE))
  grid::pushViewport(grid::viewport(mm(r[1]), mm(r[2]), mm(r[3]), mm(r[4]), just = c("left", "bottom"), clip = mp_clip_to(r)))
  grid::grid.raster(a, width = 1, height = 1, interpolate = TRUE); grid::popViewport()
}

mp_disc <- function(a) {
  n <- min(dim(a)[1:2]); i <- floor((dim(a)[1] - n) / 2) + seq_len(n); j <- floor((dim(a)[2] - n) / 2) + seq_len(n)
  d <- sqrt(outer((seq_len(n) - (n + 1) / 2)^2, (seq_len(n) - (n + 1) / 2)^2, "+")) / (n / 2)
  b <- array(1, c(n, n, 4)); b[, , 1:3] <- a[i, j, 1:3]; b[, , 4] <- (d <= 0.995) * if (dim(a)[3] == 4L) a[i, j, 4] else 1
  mp_native(b)
}

# Lines and arrows between panels ---------------------------------------------

mp_join <- function(a, b, type = "lines", col = "#1F5FBF", lwd = 1.1, bend = 0.22) {
  if (type == "none") return(invisible())
  if (type == "lines") return(mp_line(c(a[1], b[1]), c(a[2], b[2]), col, lwd))
  d <- b - a; m <- (a + b) / 2 + bend * c(-d[2], d[1]) * if (type == "curve") 1 else 0
  t <- seq(0, 1, length.out = 60); x <- (1 - t)^2 * a[1] + 2 * t * (1 - t) * m[1] + t^2 * b[1]; y <- (1 - t)^2 * a[2] + 2 * t * (1 - t) * m[2] + t^2 * b[2]
  n <- 57; mp_line(x[1:n], y[1:n], "white", lwd + 1.4); mp_line(x[1:n], y[1:n], col, lwd, if (type == "curve") "22" else 1)
  u <- c(x[60] - x[52], y[60] - y[52]); u <- u / sqrt(sum(u^2)); s <- 2
  mp_poly(b[1] - s * u[1] + c(0, -0.42 * s * u[2], 0.42 * s * u[2]) + c(s * u[1], 0, 0), b[2] - s * u[2] + c(0, 0.42 * s * u[1], -0.42 * s * u[1]) + c(s * u[2], 0, 0), col, "white", 0.4)
}
