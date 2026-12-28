# Application to make maps without writing code

Opens the application in the browser. Write the coordinates, choose a
style and create the map. Then every part can be dragged, resized,
recoloured, rewritten, replaced or removed with the mouse, and the
figure is downloaded as PNG, TIFF, PDF, SVG or JPG. The application also
shows the R code that makes the same map.

## Usage

``` r
maypi_app(
  cache = getOption("maypi.cache", tools::R_user_dir("maypi", "cache")),
  launch.browser = TRUE,
  ...
)
```

## Arguments

- cache:

  Folder where the downloaded boundaries and images are kept, so the
  next maps are faster. Use
  [`maypi_cache()`](https://vyxugo.github.io/maypi/reference/maypi_cache.md)
  to change it.

- launch.browser:

  Open the browser.

- ...:

  Arguments for
  [`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html), such
  as `port`.

## Value

No value, it runs the application.

## Examples

``` r
if (interactive()) {
  maypi_app()
}
```
