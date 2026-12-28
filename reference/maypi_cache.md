# Folder used to keep downloaded map data

Boundaries, tiles and rasters are downloaded once and reused. By default
they are kept in the temporary folder of the session. Give a folder to
keep them between sessions. The application keeps them in the folder
given by `tools::R_user_dir("maypi", "cache")`; delete that folder to
free the space.

## Usage

``` r
maypi_cache(path = NULL)
```

## Arguments

- path:

  Folder. `NULL` returns the current one.

## Value

The folder in use, invisibly when it is changed.

## Examples

``` r
maypi_cache()
#> [1] "/tmp/RtmpLSjCX0/maypi"
```
