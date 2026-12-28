# Pieces of a map and how to change them

Every part of the figure (panels, legend, north arrow, scale bar,
photos, names and titles) is a piece. `maypi_pieces()` lists them with
their position in millimetres and `maypi_edit()` moves, resizes,
recolours, rewrites or removes one of them. The application uses the
same functions when a piece is dragged with the mouse.

## Usage

``` r
maypi_edit(
  x,
  piece,
  dx = NULL,
  dy = NULL,
  w = NULL,
  h = NULL,
  color = NULL,
  text = NULL,
  hide = NULL,
  shape = NULL
)

maypi_pieces(x)
```

## Arguments

- x:

  A map made with
  [`maypi()`](https://vyxugo.github.io/maypi/reference/maypi.md).

- piece:

  Name of the piece, see `maypi_pieces()`.

- dx, dy:

  Movement in millimetres, to the right and up.

- w, h:

  Change of size: `1` keeps it, `1.5` is 50% larger. `h` is only used by
  panels and photos.

- color:

  New colour.

- text:

  New text of a name or title.

- hide:

  `TRUE` removes the piece and `FALSE` brings it back.

- shape:

  Shape of a photo, a close view or a small map: `"square"`, `"rounded"`
  or `"round"`.

## Value

`maypi_pieces()` gives a data frame and `maypi_edit()` a new map.

## Examples

``` r
# Boundaries that come with the package 'sf', so no internet is needed
counties <- sf::st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)
m <- maypi(c(35.6, -79.8), name = "Station", style = "simple", background = "none",
           boundaries = counties)
maypi_pieces(m)
#>              piece   kind      label     x    y width height
#> 1             main  panel              6.0  5.0 133.0   98.5
#> 2  name-main-L1_47   text   Randolph  65.9 51.5  11.0    3.2
#> 3  name-main-L1_42   text   Davidson  15.1 86.3   9.5    2.9
#> 4  name-main-L1_48   text    Chatham 120.9 27.1   9.4    2.9
#> 5  name-main-L1_26   text   Guilford 103.7 95.3   8.2    2.9
#> 6  name-main-L1_27   text   Alamance 121.5 88.8  10.1    2.9
#> 7  name-main-L1_67   text      Moore 105.3  8.7   6.7    2.9
#> 8  name-main-L1_70   text Montgomery  39.6  8.0  12.6    2.9
#> 9            site1   text    Station  67.5 38.2  10.2    3.3
#> 10           north  north            128.4 91.8   9.0   10.1
#> 11          legend legend              7.6  6.6  19.2   13.2
#> 12           scale  scale            113.2  6.6  24.6    5.4
m <- maypi_edit(m, "north", dx = -5, dy = -5, w = 1.3)
maypi_edit(m, "legend", hide = TRUE)
```
