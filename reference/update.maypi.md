# Change a map without starting again

Change a map without starting again

## Usage

``` r
# S3 method for class 'maypi'
update(object, ...)
```

## Arguments

- object:

  A map made with
  [`maypi()`](https://vyxugo.github.io/maypi/reference/maypi.md).

- ...:

  Arguments of
  [`maypi()`](https://vyxugo.github.io/maypi/reference/maypi.md) or
  [`maypi_options()`](https://vyxugo.github.io/maypi/reference/maypi_options.md)
  to change.

## Value

The new map.

## Examples

``` r
# Boundaries that come with the package 'sf', so no internet is needed
counties <- sf::st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)
m <- maypi(c(35.6, -79.8), name = "Station", style = "simple", background = "none",
           boundaries = counties)
update(m, north = "chakana", lang = "es")
```
