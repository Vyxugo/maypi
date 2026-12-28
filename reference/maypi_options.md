# Options of the maps

All of them are optional: the figure is complete without changing any.

## Usage

``` r
maypi_options(
  focus = NULL,
  names = NULL,
  boundaries = NULL,
  detail = "auto",
  palette = "inkaverse",
  colors = NULL,
  symbol = "pin",
  north = NULL,
  frame = "simple",
  connector = NULL,
  font = "Arial",
  size = 1,
  mask = NULL,
  radius = NULL,
  rivers = FALSE,
  roads = FALSE,
  layers = NULL,
  notes = NULL,
  lens = NULL,
  dates = NULL,
  title = NULL,
  block = list(),
  trial = NULL,
  qr = NULL,
  credits = TRUE,
  dpi = 300,
  zoom = 1,
  shift = c(0, 0),
  context = NULL,
  texts = NULL,
  images = NULL,
  words = NULL,
  edit = list()
)
```

## Arguments

- focus:

  Unit shown in the main map: `"country"`, `"region"`, `"province"` or
  `"district"` (the first, second and third administrative levels of the
  country).

- names:

  Names to show instead of the official ones, for example
  `c(district = "Lonya Chico", country = "Peru")`. The boundaries do not
  change.

- boundaries:

  Your own boundaries, from the general to the detailed level: a list of
  'sf' objects or files. `NULL` uses GADM. With your own boundaries
  nothing is taken from GADM.

- detail:

  `"auto"` uses detailed boundaries only in the main map, `"low"` is
  faster and `"high"` uses them everywhere.

- palette:

  `"inkaverse"`, `"andes"` or `"gray"`.

- colors:

  Colours to change in the palette, for example
  `c(focus = "yellow", site = "blue")`. The names are `country`,
  `parent`, `highlight`, `focus`, `site`, `first`, `second`, `land`,
  `near`, `sea`, `river`, `road`, `own` and `unit1` to `unit8` (the
  units of `"sites"`).

- symbol:

  Symbol of the site: `"pin"`, `"circle"`, `"star"`, `"triangle"`,
  `"square"` or `"chakana"`.

- north:

  North arrow: `"arrow"`, `"rose"`, `"cross"`, `"circle"`, `"chakana"`
  or `"none"`.

- frame:

  Frame of the main map: `"simple"`, `"double"`, `"zebra"`, `"antique"`
  or `"corners"`.

- connector:

  What joins the panels: `"lines"`, `"curve"`, `"arrow"` or `"none"`.

- font:

  Font family. When it is not installed it is taken from Google Fonts.

- size:

  Scale of the texts, `1` is the normal size.

- mask:

  Show the background only inside the study unit.

- radius:

  Radius in metres of the close views.

- rivers, roads:

  Add rivers and roads from OpenStreetMap.

- layers:

  Your own layers: a named list of 'sf' objects or files.

- notes:

  Data frame with `lat`, `lon` and `text`.

- lens:

  Data frame with `lat`, `lon`, `radius` (metres) and `title` for the
  round windows of the style `"landcover"` and `"terrain"`.

- dates:

  First and last date for the 'Sentinel-2' backgrounds.

- title:

  Title of the style `"sheet"`.

- block:

  List with `project`, `institution`, `author`, `advisor`, `date` and
  `sheet` for the title block of the style `"sheet"`.

- trial:

  Trial plan for the style `"sheet"`: a data frame with the column
  `treatment` and the position (`row`, `col`), such as a field book of
  the package 'inti', or `list(treatments = 4, reps = 3)`.

- qr:

  Text or link for a QR code in the style `"sheet"`.

- credits:

  Write the data sources under the figure.

- dpi:

  Resolution used for the images.

- zoom:

  Scale of the main map: `1.5` is closer and `0.8` shows more around.

- shift:

  Movement of the view of the main map, as a fraction of its width and
  height: `c(0.1, 0)` looks further east and `c(0, 0.1)` further north.

- context:

  Background of the country panel: `"none"`, `"satellite"`, `"relief"`,
  `"ocean"` or `"gray"`.

- texts:

  Data frame with your own texts: `text`, `x` and `y` in millimetres
  from the lower left corner, and optionally `size` and `color`.

- images:

  Data frame with more images placed anywhere: `file`, `x` and `y` in
  millimetres from the lower left corner and `width`, and optionally
  `site` (the name or number of a site) to join it with a line.

- words:

  Texts to replace in the whole figure, for example
  `c("Legend" = "Key", "Luya" = "Luya (Amazonas)")`. An empty text
  removes it.

- edit:

  Changes of each piece, normally made with
  [`maypi_edit()`](https://vyxugo.github.io/maypi/reference/maypi_edit.md).

## Value

A list of options.

## Examples

``` r
str(maypi_options(north = "chakana", frame = "zebra"))
#> List of 33
#>  $ focus     : NULL
#>  $ names     : NULL
#>  $ boundaries: NULL
#>  $ detail    : chr "auto"
#>  $ palette   : chr "inkaverse"
#>  $ colors    : NULL
#>  $ symbol    : chr "pin"
#>  $ north     : chr "chakana"
#>  $ frame     : chr "zebra"
#>  $ connector : NULL
#>  $ font      : chr "Arial"
#>  $ size      : num 1
#>  $ mask      : NULL
#>  $ radius    : NULL
#>  $ rivers    : logi FALSE
#>  $ roads     : logi FALSE
#>  $ layers    : NULL
#>  $ notes     : NULL
#>  $ lens      : NULL
#>  $ dates     : NULL
#>  $ title     : NULL
#>  $ block     : list()
#>  $ trial     : NULL
#>  $ qr        : NULL
#>  $ credits   : logi TRUE
#>  $ dpi       : num 300
#>  $ zoom      : num 1
#>  $ shift     : num [1:2] 0 0
#>  $ context   : NULL
#>  $ texts     : NULL
#>  $ images    : NULL
#>  $ words     : NULL
#>  $ edit      : list()
```
