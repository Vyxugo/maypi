# The application of the web page

`build.R` makes https://vyxugo.github.io/maypi/app/ from the installed package. R runs in the browser of the visitor, so there is no server.

- `app.R` opens the application of the package.
- `web.R` changes what a browser does in another way: downloads, boundaries, elevation and cloud images.
- `helper.js` brings many files at the same time.
- `page.js` saves the files that are downloaded.
- `wait.html` is what is seen while it opens.

## Data of other authors

- `limits/`: districts, provinces, regions and country of Peru. Instituto Geográfico Nacional (IGN) and OCHA, [Peru administrative boundaries](https://data.humdata.org/dataset/cod-ab-per), CC BY-IGO, copy of [fieldmaps.io](https://fieldmaps.io). Simplified for maypi (`low`: 0.004 degrees, `high`: 0.0006 degrees), with the accents of the names from Wikidata (CC0). The lakes inside the country are filled, and the country includes its part of the lake Titicaca, with the line of [Natural Earth](https://www.naturalearthdata.com) (public domain).
- `fonts/`: [Liberation Fonts 2.1.5](https://github.com/liberationfonts/liberation-fonts), SIL Open Font License, see `fonts/LICENSE`.
- The boundaries of the other countries are read from [geoBoundaries](https://www.geoboundaries.org) (gbOpen, CC BY 4.0). Cite: Runfola et al. (2020), PLoS ONE 15(4), e0231866.
- Land cover and Sentinel-2 are read from the [Planetary Computer](https://planetarycomputer.microsoft.com).
