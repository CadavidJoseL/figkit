# Figure 1: assembled from panels made by panels.R.
# Run from this directory:  Rscript panels.R && Rscript fig1.R
#
# Every element is one call with literal mm numbers and a stable id, so a
# canvas app can later rewrite single numbers in this file.

library(figkit)
source("style.R")
fig_use_cache(".figcache", gitignore = FALSE)

fig <- figure(width = 183, height = 120, style = my_style) |>
  add_panel("panels/scatter.rds", id = "scatter", x = 3,   y = 3,  w = 88, h = 55, align = "top") |>
  add_panel("panels/box.rds",     id = "box",     x = 95,  y = 3,  w = 38, h = 55, align = "top") |>
  # heatmap.rds is a pheatmap object (non-ggplot); figkit converts it via
  # ggplotify at render time — no special handling needed here.
  # Requires pheatmap + ggplotify; skip this line if neither is installed.
  add_panel("panels/heatmap.rds", id = "heatmap", x = 137, y = 3,  w = 44, h = 55) |>
  add_panel("panels/ozone.rds",   id = "ozone",   x = 82,  y = 60, w = 74, h = 52) |>
  add_image("images/volcano.png", id = "volcano", x = 11, y = 65, w = 59, tag = TRUE, tag_offset = c(-4, 0)) |>
  # volcano is an 87 x 61 grid of 10 m cells drawn 900 px wide: 0.967 m per pixel
  add_scalebar(on = "volcano", id = "volcano_scale", length = 200, pixel_size = 0.967, unit = "m") |>
  add_text("Volcano (Maunga Whau)", id = "img_label", x = 58.9, y = 107, size = 6, face = "italic") |>
  add_arrow(id = "arrow", x = 64, y = 38.5, xend = 52, yend = 30.5, linetype = "dashed", colour = "indianred")

fig_check(fig, script = "fig1.R")
fig_export(fig, "fig1.pdf")
fig_export(fig, "fig1.png", dpi = 300)
fig_export(fig, "fig1.svg")
