# figkit

figkit assembles multi-panel scientific figures from ggplot objects, with
exact physical sizing, in plain and reproducible R scripts.

A figure is an R script that places each element in **millimetres from the
top-left corner**. Each element is one call with literal numbers and a
stable `id`. Panels are your own ggplot objects (saved `.rds` files,
in-memory plots, or `targets` results), or other plots such as pheatmap
via ggplotify. figkit redraws them at their exact
final size, so **a 7 pt font stays 7 pt and a 0.25 mm line stays 0.25 mm**
however a panel is resized.

figkit is inspired by [Fignimble](https://github.com/pachterlab/Fignimble)
(Python/matplotlib).

> **Status:** early development (0.0.0.9000). The code engine and the
> interactive canvas (`fig_app()`) work; feedback and bug reports are
> welcome in the issues. Design notes are in `DESIGN.md`.

## Installation

```r
# install.packages("remotes")
remotes::install_local(".")   # from a clone of this repository
```

Requires R >= 4.1 and ggplot2 >= 4.0. Placing images needs `magick`
(plus `pdftools` for PDFs).

## Example

```r
library(figkit)

my_style <- fig_style("nature",
  family = "Arial", base_size = 7, small_size = 6, linewidth = 0.25,
  colours = c(WT = "grey40", KO = "#D55E00", Rescue = "#0072B2"))

fig <- figure(width = 183, height = 120, style = my_style) |>
  add_panel("panels/volcano.rds", id = "volcano", x = 4,  y = 4, w = 85, h = 55, align = "row1") |>
  add_panel("panels/umap.rds",    id = "umap",    x = 94, y = 4, w = 85, h = 55, align = "row1") |>
  add_legend(from = "umap",       id = "legend",  x = 150, y = 64, hide = TRUE) |>
  add_image("images/cells.tif",   id = "cells",   x = 4,  y = 64, w = 60, tag = TRUE) |>
  add_scalebar(on = "cells", id = "cells_scale", length = 50, pixel_size = 0.325) |>
  add_arrow(id = "arrow", x = 70, y = 80, xend = 60, yend = 90) |>
  add_text("Treated", id = "lab", x = 30, y = 112, size = 7, face = "bold")

fig_check(fig)                 # fonts, DPI, bounds, overlaps, colours, journal widths
fig_export(fig, "fig1.pdf")    # also .png / .tiff / .jpg (ragg) and .svg (svglite)
```

## Canvas

```r
fig_app("fig1.R")   # needs shiny
```

opens the figure on an interactive canvas. On it you can:

- drag, resize (snapping to a 1 mm grid, other elements' edges and the
  journal's column widths), nudge with the arrow keys, or type numbers;
- select several, then move, align, distribute, or line up their plot
  areas;
- add panels (`.rds`), images, text, arrows, lines, boxes, placeholders
  and legends, and delete elements; edit text and line properties and the
  drawing order;
- resize the page, and export.

Each edit rewrites only what it must in `fig1.R` (a number, an argument,
or one `add_*()` call), and the figure is redrawn from the script. The
script stays the source of truth: comments and formatting are untouched,
edits in your editor show up on the canvas, and undo/redo restore earlier
versions of the file. `fig_patch()` does the number rewriting from code.

## Features

- **Exact sizing.** Each panel is converted to a grob and drawn into a
  viewport of its exact mm size. PDF, PNG/TIFF/JPEG and SVG output is
  exactly `width` × `height` mm.
- **Shared style without side effects.** Theme text and line sizes plus geom
  defaults (via ggplot2 4.0 `element_geom()`) are applied to copies of your
  plots. Line widths are true mm. Single elements can get their own size
  (`text_sizes = c(legend.title = 6)`), and `theme = theme_classic` gives
  every panel the same look (or keep each panel's own).
- **Consistent colours.** A named colour map gives each group the same
  colour in every panel, keeping each scale's title, breaks and labels.
  Continuous scales are never replaced.
- **Panel tags.** Automatic lettering in reading order (`a`/`A`/`1`), which
  you can override per panel.
- **Alignment groups.** `align_row` / `align_col` line up plot areas across
  panels.
- **Shared legends.** `add_legend(from = "umap", ...)` draws one panel's
  legend once, as its own element, and removes it from the panels.
- **Annotations.** `add_line()`, `add_arrow()`, `add_rect()`, and
  `add_scalebar()` for images (its length follows the pixel size).
- **Non-ggplot panels and placeholders.** pheatmap, base-graphics
  recordings, lattice and grid plots become panels via ggplotify (install
  it separately); `add_placeholder()` reserves space for a panel that is
  not made yet.
- **Images.** PNG, JPEG and TIFF (8/16-bit, multi-page with `page =`)
  keep their aspect ratio: give `w` or `h`, or both with `fit = "contain"`
  or `"cover"`. `crop =` trims pixels; `tag_colour = "white"` for dark
  micrographs. Rasters and rasterised PDFs are placed at true size, with the
  effective DPI reported.
- **Provenance.** `fig_save_panel()` records the producing script. figkit
  warns when a panel is stale.
- **Caching.** Built panels are cached (in memory, or on disk with
  `fig_use_cache()`).
- **Checks.** `fig_check()`, `fig_info()`, `fig_snapshot()`, and journal
  presets (`fig_journals()`; verify against current guidelines).

A complete example project is in `inst/examples/figure1/`
(`panels.R` → `fig1.R`). The vignette walks through the workflow:
`vignette("figkit")`.

## Licence

MIT
