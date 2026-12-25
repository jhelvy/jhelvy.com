# Arranges the hex logos in this folder into hex_logos.png, the honeycomb
# image shown on about.qmd.
#
# Re-run from the project root after adding or changing a logo:
# source(file.path('images', 'hex', 'make_hex_logos.R'))

library(magick)

# Each row is offset by half a hex, so the bottom row should have one fewer
# logo than the top row
rows <- list(
  c("logitr", "surveydown", "oica", "vehicletrends", "p4a", "eda"),
  c("cbcTools", "renderthis", "ovs", "distillery", "madd")
)

# All sizes are in pixels
hex_width <- 390
hex_height <- round(hex_width * 2 / sqrt(3)) # Regular hexagon, point up
gap <- 16

step_x <- hex_width + gap
step_y <- step_x * sqrt(3) / 2 # Same gap on the diagonal edges

# Trim the transparent padding, which differs by logo, so every hex ends up
# exactly the same size
read_hex <- function(name) {
  image_read(file.path("images", "hex", paste0(name, ".png"))) |>
    image_trim() |>
    image_resize(paste0(hex_width, "x", hex_height, "!"))
}

canvas <- image_blank(
  width = length(rows[[1]]) * step_x - gap,
  height = ceiling((length(rows) - 1) * step_y + hex_height),
  color = "none"
)

for (i in seq_along(rows)) {
  for (j in seq_along(rows[[i]])) {
    x <- round((j - 1) * step_x + (i - 1) * step_x / 2)
    y <- round((i - 1) * step_y)
    canvas <- image_composite(
      canvas,
      read_hex(rows[[i]][j]),
      operator = "over", # The default, "atop", keeps the canvas transparent
      offset = geometry_point(x, y)
    )
  }
}

image_write(canvas, file.path("images", "hex", "hex_logos.png"))
