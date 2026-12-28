# Styles, backgrounds and symbols available

Styles, backgrounds and symbols available

## Usage

``` r
maypi_catalog(what = c("styles", "backgrounds", "north", "frames"))
```

## Arguments

- what:

  `"styles"`, `"backgrounds"`, `"north"` or `"frames"`.

## Value

A data frame with the name to use in
[`maypi()`](https://vyxugo.github.io/maypi/reference/maypi.md) and a
description.

## Examples

``` r
maypi_catalog("styles")
#>        name
#> 1   cascade
#> 2     sites
#> 3    relief
#> 4 landcover
#> 5   terrain
#> 6      plot
#> 7     inset
#> 8    simple
#> 9     sheet
#>                                                                     description
#> 1      Country, province and district joined with zoom lines, with photos below
#> 2                  Several sites, each one with its photo or its satellite view
#> 3       Elevation of the study area with the country and the region on the side
#> 4 Land cover of the region with the site in a circle and the legend on the side
#> 5                  Topographic base with the panels and the photos over the map
#> 6                                 Close satellite view of the experimental plot
#> 7                                    One large map with the country in a corner
#> 8                                                  One map without extra panels
#> 9                                                Full A4 sheet with title block
```
