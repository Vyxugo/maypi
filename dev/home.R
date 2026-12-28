# Images of the steps in the home page of the application. The cover, home/cover.jpg, is
# figure 1 of doi.org/10.3390/agronomy16242557 (CC BY 4.0), see inst/COPYRIGHTS.
# Rscript dev/home.R
pkgload::load_all(".", quiet = TRUE)
if (nzchar(Sys.getenv("MAYPI_CACHE"))) maypi_cache(Sys.getenv("MAYPI_CACHE"))
out <- "inst/app/www/home"; dir.create(out, showWarnings = FALSE)
# The place of the pins in inst/app/app.R follows this box.
b <- mp_background("satellite", c(-79.35, -76.55, -7.05, -5.3), px = 900)
f <- tempfile(fileext = ".png"); grDevices::png(f, 960, 600); grid::grid.raster(b$img, width = 1, height = 1); grDevices::dev.off()
magick::image_write(magick::image_read(f), file.path(out, "mark.jpg"), "jpg", quality = 82)
# A corner of the cascade example, with its second photo.
i <- magick::image_read("inst/app/www/styles/cascade.jpg"); k <- magick::image_info(i)$width / 600
magick::image_write(magick::image_crop(i, sprintf("%.0fx%.0f+%.0f+%.0f", 380 * k, 237.5 * k, 40 * k, 194 * k)), file.path(out, "move.jpg"), "jpg", quality = 84)
