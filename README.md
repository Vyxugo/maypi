# maypi <img src="man/figures/logo.png" align="right" height="150" alt="maypi logo" />

*maypi* means "where?" in Quechua. It makes the **location map of a study** in R: write the coordinates, choose a style and the figure comes out complete, with the country, the region, the legend, the north arrow, the scale, the coordinates and your photos. It works for any country and needs no key or account.

## Try it now

[**Open the app**](https://vyxugo.github.io/maypi/app/) in your browser, without installing anything. The first time it takes a minute or two to open.

## Install

```r
# install.packages("pak")
pak::pak("Vyxugo/maypi")

# or with the git address
remotes::install_git("https://github.com/Vyxugo/maypi.git")
```

## Use

The same app, faster, on your computer:

```r
maypi::maypi_app()
```

With code:

```r
library(maypi)

m <- maypi(c(-6.2113, -77.9564), name = "Experimental station", style = "cascade")
m

maypi_save(m, "figure_1.png", dpi = 300)
maypi_caption(m)
```

There are nine styles, see `maypi_catalog("styles")`:

![The nine styles of maypi](man/figures/styles.jpg)

## Data

Boundaries come from [GADM](https://gadm.org) (free for academic use, not for commercial use; `boundaries =` takes your own), images from Esri, and other layers from Copernicus, ESA, NOAA and OpenStreetMap. The app of the web page takes the boundaries from [geoBoundaries](https://www.geoboundaries.org), and those of Peru from IGN and OCHA. The sources are written under each map: keep them in your figure.

## Authors

- Victor-Hugo Baldera-Chapoñan
- Flavio Lozano-Isla

Part of [Inkaverse](https://inkaverse.com/).

## License

maypi is free: anyone can use it, change it and share it under the [GPL-3](LICENSE.md) license.
