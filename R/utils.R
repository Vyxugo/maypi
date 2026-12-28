`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a
`%|na|%` <- function(a, b) if (length(a) == 0L || is.na(a[1])) b else a

mp_stop <- function(...) stop(..., call. = FALSE)

# Report progress to the console or to the application.
mp_say <- function(...) {
  f <- getOption("maypi.progress")
  if (is.function(f)) f(paste0(...)) else if (isTRUE(getOption("maypi.verbose", interactive()))) message(paste0(...))
  invisible(NULL)
}

# Run an optional step: the map is still drawn when a free service is down.
mp_try <- function(expr, what) {
  tryCatch(expr, error = function(e) {
    warning(what, " could not be added: ", conditionMessage(e), call. = FALSE)
    NULL
  })
}

#' Folder used to keep downloaded map data
#'
#' Boundaries, tiles and rasters are downloaded once and reused. By default they
#' are kept in the temporary folder of the session. Give a folder to keep them
#' between sessions. The application keeps them in the folder given by
#' `tools::R_user_dir("maypi", "cache")`; delete that folder to free the space.
#'
#' @param path Folder. `NULL` returns the current one.
#' @return The folder in use, invisibly when it is changed.
#' @export
#' @examples
#' maypi_cache()
maypi_cache <- function(path = NULL) {
  if (!is.null(path)) {
    dir.create(path, recursive = TRUE, showWarnings = FALSE)
    if (!dir.exists(path)) mp_stop("The folder could not be created: ", path)
    options(maypi.cache = normalizePath(path, winslash = "/"))
    return(invisible(getOption("maypi.cache")))
  }
  d <- getOption("maypi.cache") %||% file.path(tempdir(), "maypi")
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  d
}

mp_handle <- function(timeout = 60) {
  curl::new_handle(useragent = "R map client", timeout = timeout,
                   connecttimeout = 15, followlocation = TRUE)
}

mp_host <- function(url) sub("^https?://([^/]+).*", "\\1", url)

# Download a file once. Returns NULL when the server does not have it.
mp_get <- function(url, file = NULL, timeout = 90, missing_ok = FALSE) {
  if (is.null(file)) file <- gsub("[^A-Za-z0-9._-]+", "_", sub("^https?://", "", url))
  if (nchar(file) > 120) file <- substr(file, nchar(file) - 119, nchar(file))
  dest <- file.path(maypi_cache(), file)
  if (file.exists(dest) && file.size(dest) > 0) return(dest)
  tmp <- paste0(dest, ".part")
  on.exit(unlink(tmp), add = TRUE)
  res <- tryCatch(curl::curl_fetch_disk(url, tmp, handle = mp_handle(timeout)), error = identity)
  if (inherits(res, "error")) mp_stop("No connection with ", mp_host(url), ".")
  if (res$status_code >= 400) {
    if (missing_ok && res$status_code %in% c(403L, 404L)) return(NULL)
    mp_stop("The server answered ", res$status_code, " for ", mp_host(url), ".")
  }
  file.rename(tmp, dest)
  dest
}

# Download many small files at the same time.
mp_get_many <- function(urls, files) {
  dest <- file.path(maypi_cache(), files)
  todo <- which(!(file.exists(dest) & file.size(dest) > 0))
  # What does not arrive is asked again. A background with holes is never drawn.
  for (wait in c(0, 1, 3)) {
    if (!length(todo)) break
    Sys.sleep(wait)
    r <- mp_download(urls[todo], dest[todo])
    unlink(dest[todo][is.na(r) | r >= 400])
    todo <- todo[is.na(r) | r == 429 | r >= 500]
  }
  if (length(todo)) mp_stop("No connection with ", mp_host(urls[todo[1]]), ".")
  ifelse(file.exists(dest) & file.size(dest) > 0, dest, NA_character_)
}

# Status of each file, NA when there was no answer.
mp_download <- function(urls, dest) {
  r <- curl::multi_download(urls, dest, progress = FALSE, resume = FALSE, useragent = "R map client", timeout = 60, connecttimeout = 10)
  ifelse(r$success %in% TRUE, r$status_code, NA_integer_)
}

mp_json <- function(url, body = NULL, timeout = 40) {
  h <- mp_handle(timeout)
  if (!is.null(body)) {
    curl::handle_setopt(h, copypostfields = body)
    if (startsWith(body, "{")) curl::handle_setheaders(h, "Content-Type" = "application/json")
  }
  r <- tryCatch(curl::curl_fetch_memory(url, handle = h), error = identity)
  if (inherits(r, "error")) mp_stop("No connection with ", mp_host(url), ".")
  if (r$status_code >= 400) mp_stop("The server answered ", r$status_code, ".")
  txt <- rawToChar(r$content); Encoding(txt) <- "UTF-8"
  jsonlite::fromJSON(txt, simplifyVector = FALSE)
}

# Planar geometry is enough for drawing and avoids invalid edges.
mp_planar <- function(expr) {
  old <- suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(old)), add = TRUE)
  suppressWarnings(suppressMessages(force(expr)))
}
