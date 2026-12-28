# Save the map

Save the map

## Usage

``` r
maypi_save(x, file, width = NULL, dpi = 300)
```

## Arguments

- x:

  A map made with
  [`maypi()`](https://vyxugo.github.io/maypi/reference/maypi.md), or a
  list of maps.

- file:

  File to write. With a list of maps, `pdf` makes one file with a page
  for each map and the other formats make numbered files. The extension
  sets the format: `png`, `tiff`, `jpg`, `pdf` or `svg`. With `gpkg` the
  layers are saved to open them in a geographic information system.

- width:

  Width of the figure in millimetres. The proportions are kept. Journals
  usually ask for 85 mm (one column) or 170 to 190 mm (two columns).

- dpi:

  Resolution of the image formats.

## Value

The file, invisibly.

## Examples

``` r
# Boundaries that come with the package 'sf', so no internet is needed
counties <- sf::st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)
m <- maypi(c(35.6, -79.8), name = "Station", style = "simple", background = "none",
           boundaries = counties)
maypi_save(m, file.path(tempdir(), "figure1.png"), dpi = 100)
```
