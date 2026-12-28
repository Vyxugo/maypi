library(shiny)

# Addresses of the project. Without an address the button says that it is not ready.
address <- c(github = "https://github.com/Vyxugo/maypi", ideas = "https://github.com/Vyxugo/maypi/issues")

styles <- maypi::maypi_catalog("styles")$name
word <- function(key, tag = tags$span, ...) tag(`data-t` = key, ...)
sign <- function(icon) tags$i(`data-i` = icon)
# The browser takes the new files as soon as they change.
asset <- function(f) paste0(f, "?", as.integer(file.mtime(file.path("www", f))))
icon_button <- function(icon, key, ..., class = "ico") tags$button(type = "button", class = class, `data-i` = icon, `data-h` = key, ...)
choice <- function(key, label = key) div(class = "field", tags$label(`for` = paste0("o-", key), `data-t` = label), tags$select(id = paste0("o-", key), `data-opt` = key))
write <- function(key, label = key, ...) div(class = "field", tags$label(`for` = paste0("o-", key), `data-t` = label), tags$input(id = paste0("o-", key), type = "text", `data-opt` = key, ...))
tick <- function(key) tags$label(tags$input(type = "checkbox", `data-opt` = key), word(key))
picker <- function(id, accept, multiple = FALSE) fileInput(id, NULL, accept = accept, multiple = multiple)
pin <- function(x, y, name, class = "spot") div(class = class, style = sprintf("left:%s%%;top:%s%%", x, y), tags$img(src = "pin.svg", alt = ""), span(name))
images <- c("image/png", "image/jpeg", "image/webp", "image/tiff", ".heic")
layers <- c(".csv", ".txt", ".kml", ".kmz", ".gpkg", ".geojson", ".zip")

ui <- bootstrapPage(
  theme = maypi:::mp_theme(), title = "maypi",
  tags$head(tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"), tags$link(rel = "icon", href = "logo.png"),
            tags$link(rel = "stylesheet", href = asset("style.css")), tags$script(src = asset("text.js")), tags$script(src = asset("editor.js"))),
  tags$nav(class = "nav",
    tags$a(class = "wordmark", href = "#home", tags$img(src = "logo.png", alt = "", width = 36, height = 42), "maypi", tags$small(as.character(utils::packageVersion("maypi")))),
    div(class = "menu", lapply(c("home", "map", "examples", "guide"), function(k) tags$a(href = paste0("#", k), sign(k), word(if (k == "map") "make" else k)))),
    div(class = "tools end",
      div(class = "langs", role = "group", lapply(c(es = "ES", en = "EN", pt = "PT"), function(x) tags$button(type = "button", value = tolower(x), x))),
      lapply(names(address), function(k) icon_button(k, k, `data-link` = address[[k]])))),

  tags$section(class = "page home", id = "v-home",
    div(class = "hero",
      div(class = "say", tags$img(class = "logo", src = "logo.png", alt = ""), word("hero", tags$h1), word("heroMore", p),
        div(class = "cta", tags$a(class = "go", href = "#map", sign("map"), word("make")), tags$a(class = "link", href = "#examples", sign("examples"), word("seeExamples")))),
      tags$figure(tags$img(src = "home/cover.jpg", alt = "", width = 1173, height = 837),
        tags$figcaption(word("heroFig"), tags$a(href = "https://doi.org/10.3390/agronomy16242557", target = "_blank", rel = "noopener", "Cerda-Tenorio et al. (2026), Agronomy 16, 2557"), "CC BY 4.0"))),
    div(class = "how", word("how", h2),
      tags$ol(
        tags$li(div(class = "shot", tags$img(src = "home/mark.jpg", alt = ""), pin(19, 25, "Ja\u00e9n"), pin(51, 66, "Ku\u00e9lap"), pin(82, 42, "Moyobamba", "spot left")), word("h1", tags$h3), word("h1b", p)),
        tags$li(div(class = "shot four", lapply(c("cascade", "relief", "landcover", "sites"), function(k) tags$img(src = paste0("styles/", k, "-mini.jpg"), alt = ""))), word("h2", tags$h3), word("h2b", p)),
        tags$li(div(class = "shot", tags$img(src = "home/move.jpg", alt = ""), div(class = "held", span(class = "tip", tags$i(`data-i` = "image"), word("replace")), tags$i())), word("h3", tags$h3), word("h3b", p))))),

  tags$section(class = "page", id = "v-examples", div(class = "in",
    word("examples", tags$h1), word("exMore", p),
    div(class = "shelf", lapply(styles, function(s) tags$article(tags$img(src = paste0("styles/", s, ".jpg"), alt = "", loading = "lazy"),
      div(word(if (s == "sheet") "sheetStyle" else s, h2), word(paste0("d_", s), p), tags$button(type = "button", class = "tool wide", `data-use` = s, sign("map"), word("use")))))))),

  tags$section(class = "page", id = "v-guide", div(class = "in read",
    word("guide", tags$h1), lapply(1:9, function(i) div(word(paste0("q", i), h2), word(paste0("a", i), p))))),

  div(class = "app", `data-mode` = "world",
    div(class = "sky", leaflet::leafletOutput("world", height = "100%")), div(class = "veil"),
    div(class = "lens", role = "group", icon_button("plus", "zoomIn", `data-lens` = "in"), icon_button("minus", "zoomOut", `data-lens` = "out"), icon_button("extent", "seeAllSites", `data-lens` = "all")),
    div(class = "begin", word("start", p), word("startMore", tags$small)),

    tags$header(class = "top", `data-map` = NA, hidden = NA,
      div(class = "tools",
        icon_button("undo", "undo", `data-act` = "undo", disabled = NA), icon_button("redo", "redo", `data-act` = "redo", disabled = NA),
        tags$button(type = "button", class = "tool", id = "addtext", tags$i(`data-i` = "text"), word("addText")),
        tags$button(type = "button", class = "tool", id = "addimage", tags$i(`data-i` = "image"), word("addImage"))),
      div(class = "tools", id = "inmap", role = "group", hidden = NA),
      div(class = "tools end", icon_button("options", "whole", id = "whole"),
        div(class = "down", tags$button(id = "down", type = "button", class = "tool main", tags$i(`data-i` = "down"), word("download")),
          div(class = "pop", hidden = NA,
            div(class = "field", id = "whichbox", tags$label(`for` = "which", `data-t` = "which"), tags$select(id = "which", tags$option(value = "one", `data-t` = "thisPage"), tags$option(value = "all", `data-t` = "allPages"))),
            div(class = "field", tags$label(`for` = "fmt", `data-t` = "format"), tags$select(id = "fmt", tags$option(value = "png", "PNG"), tags$option(value = "tiff", "TIFF"), tags$option(value = "pdf", "PDF"), tags$option(value = "svg", "SVG"), tags$option(value = "jpg", "JPG"), tags$option(value = "gpkg", `data-t` = "vector"))),
            div(class = "field", tags$label(`for` = "wide", `data-t` = "width"), tags$select(id = "wide", tags$option(value = "", `data-t` = "full"), tags$option(value = "180", `data-t` = "column2"), tags$option(value = "85", `data-t` = "column1"))),
            div(class = "field", tags$label(`for` = "dpi", `data-t` = "quality"), tags$select(id = "dpi", tags$option(value = "300", "300 dpi"), tags$option(value = "600", "600 dpi"))),
            tags$button(id = "save", type = "button", class = "go", sign("down"), word("save")))))),

    tags$aside(class = "dock",
      div(class = "scroll",
        div(class = "head", word("where", h2), tags$button(type = "button", class = "link", id = "planet", `data-map` = NA, hidden = NA, sign("planet"), word("planet"))),
        div(id = "places"),
        div(class = "row-mp", tags$button(id = "another", type = "button", class = "link", tags$i(`data-i` = "plus"), word("another")), tags$button(type = "button", class = "link", `data-file` = "sitefile", tags$i(`data-i` = "file"), word("file"))),
        word("pickStyle", h2),
        div(class = "styles", role = "group", lapply(styles, function(s) tags$button(type = "button", value = s, class = if (s == "cascade") "on", tags$img(src = paste0("styles/", s, "-mini.jpg"), alt = ""), word(if (s == "sheet") "sheetStyle" else s)))),
        tags$details(class = "more", tags$summary(sign("options"), word("more")),
          choice("background"), div(class = "checks", tick("rivers"), tick("roads")), choice("focus"), write("font", placeholder = "Arial"),
          div(class = "field", tags$button(type = "button", class = "drop", `data-file` = "layers", sign("layers"), word("layers")), div(class = "thumbs", id = "layer-names")),
          tags$details(tags$summary(sign("file"), word("sheet")), write("title"), write("project"), write("institution"), div(class = "pair", write("author"), write("advisor")),
            div(class = "field", tags$label(`data-t` = "trial"), div(class = "pair", tags$input(type = "number", min = 1, max = 60, `data-opt` = "treatments", `aria-label` = "treatments"), tags$input(type = "number", min = 1, max = 20, `data-opt` = "reps", `aria-label` = "repetitions"))),
            write("qr", placeholder = "https://")))),
      tags$button(type = "button", class = "go", id = "create", sign("map"), word("create"))),

    tags$main(class = "stage", div(class = "sheet", div(class = "paper", tags$img(alt = "")))),
    div(class = "busy", role = "status"),
    div(class = "foot", `data-map` = NA, hidden = NA,
      div(class = "strip", role = "group"),
      div(class = "zoom", icon_button("minus", "zoomOut", id = "zout"), tags$button(type = "button", class = "tool", id = "zfit", `data-h` = "fitIt", "100%"), icon_button("plus", "zoomIn", id = "zin"))),
    tags$aside(class = "right", `aria-live` = "polite", hidden = NA),
    div(class = "brand", tags$img(src = "logo.png", alt = ""), div(tags$b("maypi"), word("tagline")))),
  div(class = "peek", hidden = NA, tags$img(alt = "")),
  tags$dialog(tags$pre(tags$code(id = "code")), tags$button(id = "copycode", type = "button", class = "tool main", sign("copy"), word("copy"))),
  div(class = "toast-mp", role = "alert"),
  div(class = "hidden-in", `aria-hidden` = "true", picker("sitefile", layers), picker("photos", images, TRUE), picker("layers", layers, TRUE), picker("swap", images), picker("extra", images, TRUE), downloadLink("get", "")))

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a
blank <- function(v) is.null(v) || identical(v, "") || (length(v) == 1L && is.na(v))

server <- function(input, output, session) {
  dir <- tempfile("maypi_app"); dir.create(dir); prefix <- paste0("map", session$token); addResourcePath(prefix, dir)
  onSessionEnded(function() unlink(dir, recursive = TRUE))
  st <- new.env(); st$pages <- list(); st$at <- 1L; st$n <- 0L; st$pics <- list(); st$file <- NULL; st$layers <- NULL; st$target <- NULL; st$gone <- NULL; st$trial <- list()
  tell <- function(type, x = list()) session$sendCustomMessage(type, x)
  say <- function(type, ...) tell(type, list(...))
  tag <- function() { st$n <- st$n + 1L; st$n }

  # Pages: each one keeps its own map, sites, photos and changes.
  new_page <- function(style, from = NULL) {
    p <- new.env(); p$id <- tag(); p$style <- style; p$args <- p$map <- p$src <- p$mini <- NULL; p$past <- p$future <- list(); p$rows <- from$rows; p$file <- from$file
    p
  }
  page <- function() if (length(st$pages)) st$pages[[st$at]]
  strip <- function() tell("pages", list(at = st$at, items = lapply(st$pages, function(p) list(id = p$id, style = p$style, ready = !is.null(p$map), src = p$mini %||% paste0("styles/", p$style, "-mini.jpg")))))
  link_to <- function(f) paste0(prefix, "/", f)
  show <- function(p = page(), rows = FALSE) {
    if (rows || is.null(p$src) || !identical(p$drawn, p$args)) {
      unlink(list.files(dir, paste0("^p", p$id, "_"), full.names = TRUE)); f <- paste0("p", p$id, "_", tag())
      maypi::maypi_save(p$map, file.path(dir, paste0(f, ".png")), dpi = 150)
      magick::image_write(magick::image_resize(magick::image_read(file.path(dir, paste0(f, ".png"))), "260x"), file.path(dir, paste0(f, "_mini.jpg")), "jpg", quality = 84)
      p$src <- link_to(paste0(f, ".png")); p$mini <- link_to(paste0(f, "_mini.jpg")); p$drawn <- p$args
    }
    b <- p$args$block %||% list()
    tell("map", c(maypi:::mp_canvas(p$map), list(src = p$src, page = p$id, caption = maypi::maypi_caption(p$map), code = maypi:::mp_code(p$args), undo = length(p$past) > 0, redo = length(p$future) > 0,
                  block = lapply(stats::setNames(nm = c("project", "institution", "author", "advisor")), function(k) b[[k]] %||% ""), qr = p$args$qr %||% "")))
    if (rows) send_rows(p)
    strip()
  }
  send_rows <- function(p) tell("rows", list(file = if (is.null(p$file)) "" else basename(p$file$name), rows = lapply(p$rows, function(r) { r$photos <- lapply(r$photos, function(k) list(id = k, url = st$pics[[k]]$url)); r })))

  # Draw with new arguments. The last good map stays when something fails.
  build <- function(args, p = page(), keep = TRUE, rows = FALSE) {
    old <- options(maypi.progress = function(x) say("step", text = x)); on.exit(options(old)); alert <- NULL
    m <- tryCatch(withCallingHandlers(do.call(maypi::maypi, args), warning = function(w) { alert <<- c(alert, conditionMessage(w)); invokeRestart("muffleWarning") }), error = identity)
    back <- p$map; last <- p$args
    if (!inherits(m, "error")) { p$map <- m; p$args <- args; p$style <- args$style; e <- tryCatch({ show(p, rows); NULL }, error = identity); if (!is.null(e)) { m <- e; p$map <- back; p$args <- last } }
    if (inherits(m, "error")) { say("fail", text = conditionMessage(m)); return(FALSE) }
    # The rows go with the map, so that undo brings back the photos of each site too.
    if (keep && !is.null(last)) { p$past <- utils::tail(c(p$past, list(list(args = last, rows = p$kept))), 40); p$future <- list(); tell("history", list(undo = TRUE, redo = FALSE)) }
    p$kept <- p$rows
    if (length(alert)) say("alert", text = alert[1])
    TRUE
  }
  option <- function(a, name, value) {
    if (name %in% c("project", "institution", "author", "advisor")) { b <- a$block %||% list(); b[[name]] <- if (!blank(value)) value; a["block"] <- list(b); return(a) }
    if (name %in% c("treatments", "reps")) {
      st$trial[[name]] <- suppressWarnings(as.integer(value)); t <- st$trial; ok <- isTRUE(t$treatments > 0) && isTRUE(t$reps > 0)
      a["trial"] <- list(if (ok) list(treatments = min(t$treatments, 60L), reps = min(t$reps, 20L))); return(a)
    }
    if (name == "font" && blank(value)) value <- "Arial"
    a[name] <- list(if (!blank(value)) value); a
  }
  step_to <- function(b, p) { now <- p$rows; p$rows <- b$rows; if (build(b$args, p, FALSE)) send_rows(p) else p$rows <- now }
  change <- function(id, f) { a <- page()$args; e <- a$edit %||% list(); e[[id]] <- f(e[[id]] %||% list()); a$edit <- e; build(a) }

  # Sites and photos from the rows of the page.
  from_rows <- function(rows) {
    d <- do.call(rbind, lapply(rows, function(r) { k <- maypi:::mp_read_line(trimws(r$coords)); n <- trimws(r$name %||% ""); data.frame(name = if (nzchar(n)) n else k$name, lat = round(k$lat, 6), lon = round(k$lon, 6), group = r$group %||% "") }))
    who <- if (nrow(d) == 1L) "" else if (anyDuplicated(d$name) || any(!nzchar(d$name))) as.character(seq_len(nrow(d))) else d$name
    f <- unlist(lapply(seq_along(rows), function(i) stats::setNames(vapply(rows[[i]]$photos, function(k) st$pics[[k]]$path, ""), rep(who[i], length(rows[[i]]$photos)))))
    if (nrow(d) == 1L) return(list(site = c(d$lat, d$lon), name = if (nzchar(d$name)) d$name, photos = unname(f)))
    if (!any(nzchar(d$group))) d$group <- NULL
    list(site = d, name = NULL, photos = f)
  }
  # With another style the pieces go back to their place, but keep their look.
  looks <- function(edit) {
    k <- names(edit); out <- lapply(stats::setNames(nm = k), function(n) if (grepl("^(text|image)", n)) edit[[n]] else if (grepl("^(photo|window|country|region)", n)) edit[[n]][intersect(names(edit[[n]]), c("shape", "image", "link"))])
    out[lengths(out) > 0]
  }
  # The changes of a photo follow its file when the order changes.
  follow <- function(edit, old, new) {
    k <- grepl("^(title-)?photo[0-9]+$", names(edit)); out <- edit[!k]
    for (n in names(edit)[k]) { j <- match(old[as.integer(sub("^\\D+", "", n))], new); if (!is.na(j)) out[[paste0(sub("[0-9]+$", "", n), j)]] <- edit[[n]] }
    out
  }
  stamp <- function(path, name = "") {
    id <- paste0("f", tag()); f <- paste0(id, ".jpg")
    ok <- tryCatch({ magick::image_write(magick::image_resize(magick::image_orient(magick::image_read(path)[1]), "220x"), file.path(dir, f), "jpg", quality = 84); TRUE }, error = function(e) FALSE)
    if (!ok) { say("alert", text = "photo"); return(NULL) }
    st$pics[[id]] <- list(path = path, url = link_to(f)); id
  }

  observeEvent(input$sitefile, {
    f <- input$sitefile$datapath; s <- tryCatch(maypi:::mp_sites(f), error = identity)
    if (inherits(s, "error")) return(say("alert", text = "file"))
    if (is.null(s$shape) && nrow(s$points) <= 40L) {
      st$file <- NULL; d <- s$points; say("rows", file = "", rows = lapply(seq_len(nrow(d)), function(i) list(name = d$label[i], coords = sprintf("%s, %s", round(d$lat[i], 6), round(d$lon[i], 6)), group = d$group[i], photos = list())))
    } else { st$file <- list(path = f, name = input$sitefile$name); say("rows", file = input$sitefile$name, rows = list(), box = as.list(c(range(s$points$lat), range(s$points$lon)))) }
  })
  observeEvent(input$photos, {
    ids <- Filter(Negate(is.null), lapply(input$photos$datapath, stamp))
    if (length(ids)) say("photo", row = st$target$row, photos = lapply(ids, function(k) list(id = k, url = st$pics[[k]]$url)))
  })
  observeEvent(input$layers, {
    st$layers <- stats::setNames(as.list(input$layers$datapath), tools::file_path_sans_ext(input$layers$name)); say("files", id = "layer-names", names = as.list(input$layers$name))
    if (!is.null(page()$args)) { a <- page()$args; a["layers"] <- list(st$layers); build(a) }
  })
  # Change the image of a photo, of a close view or of a free image.
  observeEvent(input$swap, {
    p <- page(); a <- p$args; id <- st$target$id; f <- input$swap$datapath; if (is.null(a) || is.null(id)) return()
    k <- stamp(f); if (is.null(k)) return(say("idle")); i <- as.integer(sub("^\\D+", "", id))
    if (grepl("^photo", id)) {
      old <- a$photos[[i]]; a$photos[[i]] <- f
      p$rows <- lapply(p$rows, function(r) { r$photos <- lapply(r$photos, function(q) if (identical(st$pics[[q]]$path, old)) k else q); r })
    } else if (grepl("^image", id)) a$images$file[i] <- f else { e <- a$edit %||% list(); e[[id]] <- utils::modifyList(e[[id]] %||% list(), list(image = f)); a$edit <- e }
    if (build(a)) send_rows(p)
  })
  # More images, placed where they were dropped.
  observeEvent(input$extra, {
    p <- page(); a <- p$args; if (is.null(a)) return()
    ok <- vapply(input$extra$datapath, function(f) !is.null(stamp(f)), NA); f <- input$extra$datapath[ok]; if (!length(f)) return(say("idle"))
    # Side by side, with the same height, around the place where they were dropped.
    w <- p$map$width; H <- p$map$height; tall <- min(33, w * 0.2, H / 3); per <- vapply(f, function(k) maypi:::mp_ratio(k), 0, USE.NAMES = FALSE); wide <- pmin(tall * per, 0.4 * w)
    k <- min(1, (w - 2) / (sum(wide) + 1.5 * (length(f) - 1))); wide <- wide * k; all <- sum(wide) + 1.5 * (length(f) - 1)
    x <- min(max(as.numeric(st$target$x %||% 0.5) * w - all / 2, 1), w - all - 1); y <- min(max((1 - as.numeric(st$target$y %||% 0.5)) * H - tall / 2, 1), H - tall - 1)
    a$images <- rbind(a$images, data.frame(file = f, x = round(x + cumsum(c(0, wide[-length(wide)] + 1.5)), 1), y = round(y, 1), width = round(wide, 1)))
    build(a)
  })

  observeEvent(input$act, {
    v <- input$act; p <- page(); a <- p$args; id <- v$id
    if (v$type == "target") { st$target <- v; return() }
    if (v$type == "parse") { k <- tryCatch(maypi:::mp_read_line(trimws(v$coords)), error = identity); return(if (inherits(k, "error")) say("parsed", row = v$row, error = conditionMessage(k)) else say("parsed", row = v$row, coords = sprintf("%s, %s", round(k$lat, 6), round(k$lon, 6)), name = k$name)) }
    if (v$type == "create") {
      n <- if (length(v$rows)) tryCatch(from_rows(v$rows), error = identity) else list(site = st$file$path, name = NULL, photos = a$photos)
      if (inherits(n, "error")) return(say("fail", text = conditionMessage(n)))
      n$style <- v$style; n$layers <- st$layers; first <- !length(st$pages)
      for (k in names(v$options)) n <- option(n, k, v$options[[k]])
      for (k in c("lang", "symbol", "palette", "connector")) if (!is.null(a[[k]])) n[[k]] <- a[[k]]
      if (is.null(a)) n$lang <- v$lang
      if (!is.null(a) && identical(a$style, n$style)) {
        same <- identical(a$site, n$site); keep <- c("words", "texts", "images", "colors", "north", "frame", "context", "radius", if (same) c("zoom", "shift")); n[keep] <- a[keep]
        n$edit <- follow(a$edit, a$photos, n$photos); if (!same) n$edit <- n$edit[grepl("^(north|scale|legend|text|image)", names(n$edit))]
      }
      if (first) { st$pages <- list(new_page(v$style)); st$at <- 1L; p <- page() }
      was <- list(p$rows, p$file); p$rows <- v$rows; p$file <- if (!length(v$rows)) st$file
      ok <- build(n[!vapply(n, is.null, NA)], p)
      if (!ok) { p$rows <- was[[1]]; p$file <- was[[2]]; if (first) { st$pages <- list(); tell("pages", list(at = 0, items = list())) }; return() }
      # Two more pages with other styles, drawn only when they are opened.
      if (first) { more <- setdiff(if (length(v$rows) > 1L) c("sites", "landcover", "cascade") else c("cascade", "landcover", "inset"), v$style)[1:2]; st$pages <- c(st$pages, lapply(more, new_page)); strip() }
      return()
    }
    if (v$type == "page") {
      i <- as.integer(v$i); if (is.na(i) || i < 1L || i > length(st$pages)) return(say("idle")); q <- st$pages[[i]]; from <- st$at; st$at <- i
      if (!is.null(q$map)) return(show(q, TRUE))
      b <- a %||% Filter(function(k) !is.null(k$args), st$pages)[[1]]$args; src <- p$rows %||% Filter(function(k) !is.null(k$args), st$pages)[[1]]$rows
      n <- b[intersect(names(b), c("site", "name", "photos", "layers", "lang", "symbol", "palette", "font", "names", "colors"))]; n$style <- q$style; q$rows <- src; q$file <- p$file; strip()
      if (!build(n, q, rows = TRUE)) { st$at <- from; strip() }
      return()
    }
    if (v$type == "backpage") { if (!is.null(st$gone)) { st$pages <- append(st$pages, list(st$gone$page), st$gone$at - 1L); st$at <- st$gone$at; st$gone <- NULL; show(rows = TRUE) }; return() }
    if (is.null(a)) return(say("idle"))
    num <- function(x) as.numeric(x)
    switch(v$type,
      addpage = {
        q <- new_page(p$style, p); q$args <- a; q$map <- p$map; q$kept <- p$rows; st$pages <- append(st$pages, list(q), st$at); st$at <- st$at + 1L; show(q, TRUE)
      },
      delpage = {
        i <- as.integer(v$i); if (sum(vapply(st$pages[-i], function(k) !is.null(k$map), NA)) < 1L) return(say("idle"))
        st$gone <- list(page = st$pages[[i]], at = i); st$pages <- st$pages[-i]; if (i < st$at || st$at > length(st$pages)) st$at <- st$at - 1L
        if (is.null(page()$map)) st$at <- which(vapply(st$pages, function(k) !is.null(k$map), NA))[1]
        if (i == v$at || !identical(page(), p)) show(rows = TRUE) else strip()
        say("gone")
      },
      sharp = { f <- sub("\\.png$", "_big.png", basename(p$src)); if (!file.exists(file.path(dir, f))) maypi::maypi_save(p$map, file.path(dir, f), dpi = 320); say("sharp", page = p$id, was = p$src, src = link_to(f)) },
      style = { a$style <- v$style; a$edit <- looks(a$edit); if (!length(a$edit)) a$edit <- NULL; a[c("context", "north", "zoom", "shift", "background")] <- NULL; build(a) },
      option = build(option(a, v$name, v$value)),
      view = { if (!is.null(v$zoom)) a$zoom <- round(min(6, max(0.3, num(v$zoom))), 2); if (!is.null(v$x)) a$shift <- round((a$shift %||% c(0, 0)) + c(num(v$x), num(v$y)) / (a$zoom %||% 1), 4); build(a) },
      move = change(id, function(e) { e$dx <- round((e$dx %||% 0) + num(v$dx), 2); e$dy <- round((e$dy %||% 0) + num(v$dy), 2); e }),
      size = change(id, function(e) { h <- e$h %||% e$w %||% 1; e$w <- round(min(8, max(0.15, (e$w %||% 1) * num(v$w))), 3); e$h <- round(min(8, max(0.15, h * num(v$h))), 3); e }),
      scale = change(id, function(e) { e$w <- num(v$value); e$h <- num(v$value); e }),
      color = change(id, function(e) { e$color <- v$value; e }),
      shape = change(id, function(e) { e$shape <- v$value; e }),
      shapeall = { e <- a$edit %||% list(); b <- p$map$data$book$box; for (k in names(b)) if (b[[k]]$kind %in% c("photo", "window")) { q <- e[[k]] %||% list(); q$shape <- v$value; e[[k]] <- q }; a$edit <- e; build(a) },
      link = change(id, function(e) { e$link <- as.integer(v$value); e }),
      remove = if (grepl("^photo", id) && a$style != "sites") {
        old <- a$photos; i <- as.integer(sub("photo", "", id)); a["photos"] <- list(if (length(old) > 1L) old[-i]); a$edit <- follow(a$edit, old, a$photos)
        p$rows <- lapply(p$rows, function(r) { r$photos <- Filter(function(k) !identical(st$pics[[k]]$path, old[[i]]), r$photos); r }); if (build(a)) send_rows(p)
      } else change(id, function(e) { e$hide <- TRUE; e }),
      restore = { a$edit[[id]] <- NULL; build(a) },
      text = { w <- as.list(a$words); w[[v$key]] <- v$value; if (identical(v$key, v$value)) w[[v$key]] <- NULL; a["words"] <- list(if (length(w)) unlist(w)); build(a) },
      palette = { k <- as.list(a$colors); k[[v$name]] <- v$value; a$colors <- unlist(k); build(a) },
      addtext = { a$texts <- rbind(a$texts, data.frame(text = v$text, x = round(p$map$width / 2 - 8, 1), y = round(p$map$height / 2, 1), size = 9, color = "#211F1C")); build(a) },
      undo = if (length(p$past)) { b <- p$past[[length(p$past)]]; p$past <- p$past[-length(p$past)]; p$future <- c(p$future, list(list(args = a, rows = p$rows))); step_to(b, p) } else say("idle"),
      redo = if (length(p$future)) { b <- p$future[[length(p$future)]]; p$future <- p$future[-length(p$future)]; p$past <- c(p$past, list(list(args = a, rows = p$rows))); step_to(b, p) } else say("idle"))
  })

  output$world <- leaflet::renderLeaflet(maypi:::mp_world())
  output$get <- downloadHandler(
    filename = function() if (identical(input$save$which, "all")) paste0("maypi.", if (input$save$format == "pdf") "pdf" else "zip") else paste0("maypi_", page()$style, ".", input$save$format),
    content = function(file) {
      k <- input$save; w <- suppressWarnings(as.numeric(k$width)); w <- if (isTRUE(w > 0)) w; dpi <- as.numeric(k$dpi)
      if (identical(k$which, "all")) return(maypi:::mp_save_all(Filter(Negate(is.null), lapply(st$pages, function(p) p$map)), file, k$format, w, dpi))
      f <- paste0(tempfile(), ".", k$format); maypi::maypi_save(page()$map, f, width = w, dpi = dpi); file.copy(f, file, overwrite = TRUE)
    })
  outputOptions(output, "get", suspendWhenHidden = FALSE)
}

options(shiny.maxRequestSize = 100 * 1024^2)
shinyApp(ui, server)
