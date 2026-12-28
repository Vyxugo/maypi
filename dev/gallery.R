# Examples of the styles for the application and the documentation.
# Rscript dev/gallery.R <photo1> <photo2> <styles...>
pkgload::load_all(".", quiet = TRUE)
if (nzchar(Sys.getenv("MAYPI_CACHE"))) maypi_cache(Sys.getenv("MAYPI_CACHE"))
a <- commandArgs(TRUE); out <- "inst/app/www/styles"; dir.create(out, showWarnings = FALSE)
for (s in a[-(1:2)]) {
  if (s == "sites") {
    p <- data.frame(name = c("Chachapoyas", "Huamanga", "Puno", "Piura"), lat = c(-6.2317, -13.1588, -15.8402, -5.1945), lon = c(-77.8690, -74.2239, -70.0219, -80.6328))
    m <- maypi(p, style = s, photos = stats::setNames(a[1:2], p$name[1:2]))
  } else m <- maypi(c(-6.2113, -77.9564), name = "Experimental station", style = s, photos = if (s %in% c("cascade", "terrain", "sheet")) a[1:2],
             rivers = s == "terrain", trial = if (s == "sheet") list(treatments = 6, reps = 4), qr = if (s == "sheet") "https://inkaverse.com",
             block = if (s == "sheet") list(project = "Quinoa germplasm evaluation", institution = "Research institute", author = "Your name") else list())
  f <- tempfile(fileext = ".png"); maypi_save(m, f, dpi = 220); i <- magick::image_read(f)
  magick::image_write(magick::image_resize(i, "1300x"), file.path(out, paste0(s, ".jpg")), "jpg", quality = 82)
  magick::image_write(magick::image_resize(i, "320x"), file.path(out, paste0(s, "-mini.jpg")), "jpg", quality = 82)
  cat(s, "\n")
}
