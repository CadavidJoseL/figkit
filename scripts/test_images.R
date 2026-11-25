# Assemble the dummy microscopy images (and a plot) with figkit.
# Run make_test_images.R (and make_test_panels.R) first, from the repo root.
#
# The dummy images are 1200 x 800 px and, say, 0.325 um per pixel.

library(figkit)  # or devtools::load_all()

img <- file.path("scripts", "output", "images")
panels <- file.path("scripts", "output", "panels")
out <- file.path("scripts", "output")
um_per_px <- 0.325

style <- fig_style("nature", colours = c(WT = "grey40", KO = "#D55E00", Rescue = "#0072B2"))

fig <- figure(width = 183, height = 112, style = style) |>
  # Row 1: give only w, so h follows the 3:2 aspect ratio (40 mm high)
  add_image(file.path(img, "merge.tif"),        id = "merge",  x = 4,   y = 4, w = 60, tag = TRUE, tag_colour = "white", tag_offset = c(1, 1)) |>
  add_scalebar(on = "merge", id = "merge_scale", length = 50, pixel_size = um_per_px) |>
  # Square box from the 2-page stack: "cover" crops the sides to fill it
  add_image(file.path(img, "stack.tif"),        id = "nuclei", x = 68,  y = 4, w = 40, h = 40, fit = "cover", page = 1, tag = TRUE, tag_colour = "white", tag_offset = c(1, 1)) |>
  add_image(file.path(img, "stack.tif"),        id = "spots",  x = 110, y = 4, w = 40, h = 40, fit = "cover", page = 2, tag = FALSE) |>
  add_text("Nuclei", id = "nuclei_label", x = 88,  y = 46, size = 6) |>
  add_text("Spots",  id = "spots_label",  x = 130, y = 46, size = 6) |>
  # A crop (zoom) of the 16-bit image, 300 x 300 px, placed by height
  add_image(file.path(img, "nuclei_16bit.tif"), id = "zoom",   x = 154, y = 4, h = 25, crop = c(450, 250, 450, 250), tag = TRUE, tag_colour = "white", tag_offset = c(1, 1)) |>
  add_rect(id = "zoom_frame", x = 154, y = 4, w = 25, h = 25, colour = "#E69F00", linewidth = 0.5) |>
  # Row 2: a wide box with "contain" keeps the whole image, centred
  add_image(file.path(img, "merge.png"),        id = "wide",   x = 4,   y = 52, w = 90, h = 56, fit = "contain", tag = TRUE, tag_colour = "white", tag_offset = c(1, 1)) |>
  add_panel(file.path(panels, "line.rds"),      id = "line",   x = 98,  y = 52, w = 82, h = 56)

print(fig_check(fig, script = file.path("scripts", "test_images.R")))
print(fig_info(fig)[, c("id", "type", "x", "y", "w", "h", "dpi")])

for (ext in c("png", "pdf")) {
  fig_export(fig, file.path(out, paste0("test_images.", ext)))
}
message("Exported to ", normalizePath(out))
