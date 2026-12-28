# Administrative boundaries of any country

Downloads the boundaries of a country from GADM 4.1, which is free for
academic use, including maps in papers.

## Usage

``` r
maypi_boundaries(country, level = 1, detail = c("low", "high"))
```

## Arguments

- country:

  Three letter ISO code, such as `"PER"`.

- level:

  `0` country, `1` region, `2` province, `3` district. Some countries
  also have the level `4`.

- detail:

  `"low"` is light and enough for figures. `"high"` keeps all the
  vertices.

## Value

An 'sf' object with the columns `gid`, `name`, `type` and the codes of
the upper levels, or `NULL` when the country does not have that level.

## Examples

``` r
# The boundaries are downloaded from GADM
if (interactive()) {
  maypi_boundaries("PER", 1)
}
```
