# Pictures of the north arrows for the application. Rscript dev/north.R
pkgload::load_all(".", quiet = TRUE); out <- "inst/app/www/north"; dir.create(out, showWarnings = FALSE)
for (k in c("arrow", "rose", "cross", "circle", "chakana")) {
  ragg::agg_png(file.path(out, paste0(k, ".png")), 14 / 25.4, 14 / 25.4, units = "in", res = 200, background = "transparent")
  grid::grid.newpage(); mp_north(7, if (k == "arrow") 7.4 else 6.8, 11, k); grDevices::dev.off()
}
