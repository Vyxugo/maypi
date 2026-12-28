# Changelog

## maypi 0.4.0

- First version: nine styles of study area maps for any country.
- Studies in several sites, regions or countries, each site with its own
  photos (`style = "sites"`, `photos = list(...)`).
- Photos, close views and small maps can be square, rounded or round
  (`maypi_edit(m, "photo1", shape = "round")`).
- `images` places more pictures anywhere and `shift` moves the view of
  the main map.
- [`maypi_save()`](https://vyxugo.github.io/maypi/reference/maypi_save.md)
  takes a list of maps: one PDF with a page per map, or one file per
  map.
- [`maypi_app()`](https://vyxugo.github.io/maypi/reference/maypi_app.md):
  application for computer, tablet and phone, with several pages, where
  every part of the map can be moved, resized, recoloured, rewritten,
  replaced or removed, and the north arrow, the scale and the legend go
  to a corner of the map with one click.
- On the planet of the application every click puts the pin and comes
  closer, with buttons to zoom and a scale bar.
- With your own `boundaries` nothing is taken from GADM.
- Export to PNG, TIFF, JPG, PDF, SVG and GeoPackage, with caption and
  sources.
