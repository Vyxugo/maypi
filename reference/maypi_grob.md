# Use the map inside other figures

Use the map inside other figures

## Usage

``` r
maypi_grob(x)
```

## Arguments

- x:

  A map made with
  [`maypi()`](https://vyxugo.github.io/maypi/reference/maypi.md).

## Value

A grob for 'grid', 'cowplot', 'patchwork' or 'huito'. To draw it with
[`grDevices::pdf()`](https://rdrr.io/r/grDevices/pdf.html) make the map
with `font = "sans"`, or use
[`grDevices::cairo_pdf()`](https://rdrr.io/r/grDevices/cairo.html).

## Examples

``` r
# Boundaries that come with the package 'sf', so no internet is needed
counties <- sf::st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)
m <- maypi(c(35.6, -79.8), name = "Station", style = "simple", background = "none",
           boundaries = counties)
g <- maypi_grob(m)
class(g)
#> [1] "gTree" "grob"  "gDesc"
```
