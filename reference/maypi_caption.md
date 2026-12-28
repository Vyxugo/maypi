# Figure caption with the data sources

Figure caption with the data sources

## Usage

``` r
maypi_caption(x, number = 1)
```

## Arguments

- x:

  A map made with
  [`maypi()`](https://vyxugo.github.io/maypi/reference/maypi.md).

- number:

  Number of the figure.

## Value

A sentence ready for the paper.

## Examples

``` r
# Boundaries that come with the package 'sf', so no internet is needed
counties <- sf::st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)
m <- maypi(c(35.6, -79.8), name = "Station", style = "simple", background = "none",
           boundaries = counties)
maypi_caption(m)
#> [1] "Figure 1. Location of the study area (Station) in Randolph, United States of America. Map made with the R package maypi."
maypi_caption(update(m, lang = "es"))
#> [1] "Figura 1. Ubicación del área de estudio (Station), Randolph, Estados Unidos. Mapa elaborado con el paquete de R maypi."
```
