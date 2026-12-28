test_that("the application has its three languages complete", {
  f <- system.file("app", "www", "text.js", package = "maypi")
  x <- readLines(f, encoding = "UTF-8", warn = FALSE)
  at <- grep("^  (es|en|pt): \\{", x); expect_length(at, 3)
  keys <- lapply(seq_along(at), function(i) {
    b <- paste(x[at[i]:min(c(at, length(x) + 1)[i + 1] - 1, length(x))], collapse = "\n")
    b <- gsub("\"[^\"]*\"", "\"\"", b); sort(unique(gsub("[ ,:{\"]", "", regmatches(b, gregexpr("[A-Za-z0-9_]+: \"", b))[[1]])))
  })
  expect_equal(keys[[1]], keys[[2]]); expect_equal(keys[[1]], keys[[3]])
  used <- readLines(system.file("app", "app.R", package = "maypi"), warn = FALSE)
  k <- unique(gsub(".*\"", "", sub("\"$", "", unlist(regmatches(used, gregexpr("`data-t` = \"[A-Za-z0-9_]+\"", used))))))
  expect_true(all(k %in% keys[[1]]), info = paste(setdiff(k, keys[[1]]), collapse = ", "))
})

test_that("the editor receives every piece inside the figure", {
  m <- fake_map(name = "Station"); invisible(maypi_pieces(m)); k <- mp_canvas(m)
  xy <- vapply(k$pieces, function(p) c(p$x, p$y, p$x + p$w, p$y + p$h), numeric(4))
  expect_true(all(xy > -0.02 & xy < 1.02))
  expect_true(all(vapply(maypi_catalog("styles")$name, function(s) file.exists(system.file("app", "www", "styles", paste0(s, ".jpg"), package = "maypi")), NA)))
})

test_that("the application starts", {
  a <- shiny::shinyAppDir(system.file("app", package = "maypi"))
  expect_s3_class(a, "shiny.appobj")
  expect_s3_class(mp_world(), "leaflet")
  expect_equal(mp_hex("white"), "#FFFFFF")
})

test_that("the pages of the application are complete", {
  www <- function(...) system.file("app", "www", ..., package = "maypi")
  x <- readLines(system.file("app", "app.R", package = "maypi"), encoding = "UTF-8", warn = FALSE)
  src <- unlist(regmatches(x, gregexpr("src = \"[a-z/]+[.][a-z]+\"", x))); src <- gsub("src = |\"", "", src)
  expect_true(all(nzchar(vapply(src, function(f) www(f), ""))), info = paste(src, collapse = ", "))
  text <- paste(readLines(www("text.js"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
  for (k in c(paste0("d_", maypi_catalog("styles")$name), paste0("q", 1:9), paste0("a", 1:9))) expect_length(gregexpr(paste0("[ {]", k, ": \""), text)[[1]], 3)
  # The cover is a published figure, so its source is always written.
  expect_true(any(grepl("doi.org/10.3390/agronomy16242557", x, fixed = TRUE)))
})
