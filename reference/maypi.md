# Location map of a study area

Give the coordinates and choose a style. The administrative units, the
zoom lines, the coordinates, the north arrow, the scale bar and the
legend are placed automatically for any country.

## Usage

``` r
maypi(
  site,
  name = NULL,
  style = "cascade",
  photos = NULL,
  background = NULL,
  lang = c("en", "es", "pt"),
  ...
)
```

## Arguments

- site:

  Coordinates as `c(latitude, longitude)` or `"latitude, longitude"`, a
  data frame with the columns `lat` and `lon` (and optionally `name`,
  `group` and `photo`), an 'sf' object, or a file (csv, kml, kmz, gpkg,
  geojson or a zip with a shapefile). Polygons are drawn as the study
  area.

- name:

  Name of the site or sites.

- style:

  One of `"cascade"`, `"sites"`, `"relief"`, `"landcover"`, `"terrain"`,
  `"plot"`, `"inset"`, `"simple"` or `"sheet"`. `"sites"` is made for
  studies in several places. See
  [`maypi_catalog()`](https://vyxugo.github.io/maypi/reference/maypi_catalog.md).

- photos:

  Photos of the experiment (files). With several sites, write the name
  of the site of each photo, for example
  `c(Lamud = "a.jpg", Luya = "b.jpg")`, and a line joins them. Without
  names, and with one photo for each site, the photos follow the order
  of the sites.

- background:

  Background of the main map. Each style has its own; see
  `maypi_catalog("backgrounds")`.

- lang:

  Language of the figure: `"en"`, `"es"` or `"pt"`.

- ...:

  Other options, see
  [`maypi_options()`](https://vyxugo.github.io/maypi/reference/maypi_options.md).

## Value

An object of class `maypi`. Print it to draw the figure, save it with
[`maypi_save()`](https://vyxugo.github.io/maypi/reference/maypi_save.md)
and get the text for the paper with
[`maypi_caption()`](https://vyxugo.github.io/maypi/reference/maypi_caption.md).

## Examples

``` r
# Boundaries that come with the package 'sf', so no internet is needed
counties <- sf::st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)
m <- maypi(c(35.6, -79.8), name = "Station", style = "simple", background = "none",
           boundaries = counties)
m

maypi_caption(m)
#> [1] "Figure 1. Location of the study area (Station) in Randolph, United States of America. Map made with the R package maypi."

# With internet: any country, with satellite images
if (interactive()) {
  maypi(c(-6.2113, -77.9564), name = "Experimental station")

  # A study in several places
  places <- data.frame(name = c("Lamud", "Molinopampa"),
                       lat = c(-6.13, -6.21), lon = c(-77.95, -77.67))
  maypi(places, style = "sites")
}
```
