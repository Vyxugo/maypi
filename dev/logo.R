# Logo of maypi, made with huito.
# Drawing: "Mapa Mundi de las Indias", Felipe Guaman Poma de Ayala, Nueva
# coronica y buen gobierno (1615), Royal Danish Library, via Wikimedia Commons.
library(huito)
library(magick)

pkgload::load_all(".", quiet = TRUE)

# Location pin with a chakana: maypi means "where?" in Quechua.
file <- function() gsub("\\", "/", tempfile(fileext = ".png"), fixed = TRUE)
pin <- file()
ragg::agg_png(pin, 600, 840, background = "transparent")
grid::pushViewport(grid::viewport(xscale = c(0, 10), yscale = c(0, 14)))
t <- seq(-0.62, pi + 0.62, length.out = 200)
draw <- function(k, fill) maypi:::mp_poly(c(5, 5 + 4.3 * k * cos(t)), c(0.4 - 0.9 * (k - 1), 9.2 + 4.3 * k * sin(t)), fill)
draw(1.12, "white"); draw(1.03, "black"); draw(0.94, "#A32929")
maypi:::mp_circle(5, 9.2, 3.05, "#F2EFE6", "black", 5)
maypi:::mp_chakana(5, 9.2, 2.5, "#D6A52C", "black", "#A32929", 5)
grid::popViewport()
invisible(dev.off())

# The old map in black and white, like huito and QuipuDocs: only the letters and
# the pin have colour.
map <- file()
image_read("dev/mapamundi.jpg") |> image_crop("440x440+146+34") |> image_resize("1400x1400!") |>
  image_convert(colorspace = "gray") |> image_level(black_point = 22, white_point = 66, mid_point = 1.15) |>
  image_colorize(12, "white") |> image_write(map)

font <- "Permanent Marker"
huito_fonts(font)

label <- label_layout(size = c(5.08, 5.08), border_width = 0) %>%
  include_image(value = map, size = c(5.6, 5.6), position = c(2.54, 2.54)) %>%
  include_image(value = pin, size = c(1.42, 1.99), position = c(2.54, 3.42)) %>%
  include_text(value = "M", size = 32, position = c(1.17, 1.78), color = "#A32929", font = font) %>%
  include_text(value = "A", size = 32, position = c(1.94, 1.78), color = "#286A8A", font = font) %>%
  include_text(value = "Y", size = 32, position = c(2.62, 1.78), color = "#211F1C", font = font) %>%
  include_text(value = "P", size = 32, position = c(3.27, 1.78), color = "#B6861D", font = font) %>%
  include_text(value = "I", size = 32, position = c(3.86, 1.78), color = "#801B36", font = font) %>%
  include_shape(size = 5.08, border_width = 3, border_color = "black", position = c(2.54, 2.54), panel_color = "blue") %>%
  include_text(value = "inkaverse.com", size = 6, position = c(3.6, 0.72), angle = 30, color = "white", font = font)

logo <- label %>% label_print(filename = tempfile(), margin = 0, paper = c(5.5, 5.5), mode = "complete")
out <- logo %>% image_read_pdf(density = 600) %>% image_trim()
image_write(out, file.path(tempdir(), "raw.png"))
out <- out %>% image_transparent("blue", fuzz = 12) %>% image_trim() %>% image_resize("960x")
image_write(out, "man/figures/logo.png")
image_write(image_resize(out, "480x"), "inst/app/www/logo.png")
print(image_info(out))
