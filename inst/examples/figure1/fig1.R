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
  add_panel("panels/box.rds",     id = "box",     x = 95,  y = 3,  w = 85, h = 55, align = "top") |>
  add_panel("panels/ozone.rds",   id = "ozone",   x = 3,   y = 62, w = 110, h = 52) |>
  add_image("images/volcano.png", id = "volcano", x = 121, y = 66, w = 59, tag = TRUE, tag_offset = c(-4, 0)) |>
  add_text("Volcano (Maunga Whau)", id = "img_label", x = 150, y = 112, size = 6, face = "italic")

fig_check(fig, script = "fig1.R")
fig_export(fig, "fig1.pdf")
fig_export(fig, "fig1.png", dpi = 300)
fig_export(fig, "fig1.svg")
