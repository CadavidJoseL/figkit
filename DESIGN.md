# figkit — design (Stage 1: code engine)

figkit puts ggplot objects together into a multi-panel figure with exact
physical dimensions. A figure is a plain R script. Each element is placed in
**millimetres from the top-left corner** (y points down), with literal
numbers and a stable `id`. figkit only handles layout: the panels come from
the user's own analysis scripts.

Status markers: **[decided]** means my choice, noted here as the brief asks.
**[decided, user-approved]** means the user confirmed it.

---

## 1. Name

* CRAN (checked 2026-11-24): `figkit` is **not taken**. Related packages
  already on CRAN: `patchwork`, `cowplot`, `multipanelfigure`, `figpatch`,
  `scifigure`, `ggfigdone`.
* GitHub: about 8 repos called `figkit`. All are Python/JS/HTML (figure
  helpers, a Figma tool) and none is an R package. That leaves no CRAN
  conflict, though a web search may get mixed up with them.
* Alternatives if we want something unique: `figmm` (CRAN free; it
  signals the mm-exact idea), `figcraft` (free on CRAN, but busy on GitHub),
  `panelsmith`.
* **[decided]** Keep `figkit` unless the user objects.

## 2. Package layout

```
DESCRIPTION  NAMESPACE  LICENSE(.md)  README.Rmd/.md  DESIGN.md  CLAUDE.md
R/
  figure.R        figure(), add_panel(), add_image(), add_text(), print/format
  elements.R      element constructors + validation (new_fig_element())
  sources.R       resolving panel sources (rds / ggplot / targets)
  style.R         fig_style(), style -> theme / element_geom translation
  palette.R       named colour map + theme palette defaults
  tags.R          reading-order lettering
  align.R         alignment groups (gtable padding)
  render.R        fig_grob(), fig_draw() - the core pipeline
  export.R        fig_export(), device selection
  images.R        raster / PDF loading, effective DPI
  provenance.R    fig_save_panel(), staleness checks
  cache.R         .figcache/ read/write, keys
  check.R         fig_check()
  info.R          fig_info(), fig_snapshot()
  journals.R      fig_journals(), journal lookup
  locate.R        fig_locate(): parse-data map of ids -> literal tokens (for Stage 2)
  units.R         pt / mm / ggplot-unit conversions (single source of truth)
  utils.R
inst/extdata/journals.csv
inst/examples/figure1/{panels.R, style.R, fig1.R}
tests/testthat/...
vignettes/figkit.Rmd
```

**Imports** (all but the first four already come in through ggplot2):
`ggplot2 (>= 4.0.0)`, `ragg`, `svglite`, `systemfonts`, `grid`, `grDevices`,
`utils`, `tools`, `rlang`, `cli`, `gtable`. Hashing uses `rlang::hash()` /
`rlang::hash_file()`, so there is **no digest dependency**.
**Suggests**: `magick` (images, PDF), `targets`, `testthat (>= 3.0.0)`,
`vdiffr`, `xml2` (SVG measurement tests), `withr`, `knitr`, `rmarkdown`, `png`.

---

## 3. Object model (S3)

```r
fig <- structure(list(
  width = 183, height = 120,          # mm
  style = <fig_style>,
  journal = NULL | "nature",          # used by fig_check()
  background = "white",
  elements = list(<fig_element>, ...) # z-order = insertion order
), class = "figkit_figure")
```

Every element is a `fig_element` with shared fields plus fields for its type:

| field | panel | image | text |
|---|---|---|---|
| `id` (unique, required except text*) | ✓ | ✓ | ✓ |
| `x`, `y` (mm, top-left of box) | ✓ | ✓ | anchor point |
| `w`, `h` (mm) | required | one of them may be `NA` → aspect ratio | `NA` (measured) |
| `source` | path / ggplot / `fig_target("name")` | path | — |
| `tag` | `NULL` = auto, `NA`/`FALSE` = none, `"B"` = literal | same (default none) | — |
| `align_row`, `align_col` | group names or `NULL` | — | — |
| `tag_offset` | `c(dx, dy)` or `NULL` (style default) | same | — |
| `colours` | `"apply"` (default) / `"keep"` | — | — |
| `priority` | `"style"` / `"panel"` (overrides the figure default) | — | — |
| other | — | `density` (PDF), `interpolate` | `label, size, face, colour, family, hjust, vjust, angle` |

\* **[decided]** Text gets an auto id (`text_1`, ...) when the user gives
none. `fig_check()` notes that the Stage 2 app cannot patch an element
without an explicit id.

The `add_*()` functions are pure. They return a new figure and never touch
the source objects. A duplicate id is an error.

**Sources.** `add_panel()` accepts:
1. A path to an `.rds` file. It is read lazily at render time, so the script
   stays declarative and the cache can key on the file.
2. An in-memory ggplot, for example `targets::tar_read(volcano)`. It is
   stored as given.
3. `fig_target("volcano", store = NULL)`. This is a lazy targets reference.
   It reads with `tar_read_raw()`, and its cache key comes from the target's
   metadata hash. It is optional sugar that makes caching more precise than
   (2).

---

## 4. Units: what "physically true" means

Everything goes through `R/units.R`:

* **Fonts.** Theme text sizes are in pt and grid draws `fontsize` in
  1/72-inch points, so a theme size of 7 is drawn at 7 pt. Geom text
  (`size`) is in ggplot "mm" units: `size = pt / .pt`.
* **Lines: a known ggplot2 quirk.** ggplot computes `lwd = linewidth * .pt`
  (≈ 2.845), but R draws `lwd = 1` as 1/96 inch. So `linewidth = 0.25` comes
  out as **0.188 mm**, not 0.25 mm. In figkit, `fig_style(linewidth = 0.25)`
  means a **true 0.25 mm stroke**. figkit converts it:
  `ggplot_linewidth = mm * (96 / 25.4) / .pt` (≈ mm × 1.328).
  **[decided]** This is documented clearly. `fig_style(linewidth_units =
  "ggplot")` restores the raw ggplot convention.
* **Points.** `pointsize` keeps ggplot's own convention (size in "mm" ≈
  diameter). It is documented as-is.
* **Resizing.** A grob from `ggplotGrob()` only uses absolute units (pt/mm)
  for text and lines. Its `null` units take up the rest of the space. So when
  the same plot is drawn into an 85×55 mm viewport and a 40×30 mm one, only
  the panel area changes. The tests check this on rendered SVG: the
  `font-size` and `stroke-width` attributes must be the same at both sizes
  and must equal the expected pt values.

---

## 5. Render pipeline

```
fig_grob(fig)
  for each element:
    resolve source      -> ggplot / raster / text spec     (sources.R, images.R)
    provenance check    -> warnings collected, not thrown mid-render
    [panel] apply style -> p2 <- p + style_theme(style, priority)
    [panel] apply palette -> p3 <- recolour(p2, style$colours)
    [panel] cache lookup  key(source, w, h, style, palette, versions)
    [panel] build       -> gt <- ggplotGrob(p3)   (inside a size-correct null device)
  alignment pass        -> pad gtables in each align group   (align.R)
  wrap each grob in viewport(x = mm(x), y = mm(H - y), w = mm(w), h = mm(h),
                             just = c("left","top"), clip = "off")
  tags                  -> textGrobs placed at each tagged panel's corner
  gTree(children = ..., vp = page viewport W×H mm)
fig_draw(fig)  -> grid.newpage(); grid.draw(fig_grob(fig))
fig_export(fig, file, dpi = 300, ...) -> open device sized W×H mm, fig_draw, close
```

* **Devices** (chosen from the file extension):
  `png`/`tiff`/`jpg` → `ragg::agg_*` (the `units = "mm"` option is
  accepted); `pdf` → `grDevices::cairo_pdf` (embeds fonts);
  `svg` → `svglite::svglite` (text kept as text, with an option for system
  fonts as web fonts).
* **Fonts.** `fig_style(family =)` is checked with
  `systemfonts::match_fonts()`. If the match comes back as a different family
  (a silent fallback), figkit warns. ragg and svglite use systemfonts
  directly. cairo_pdf on Windows finds fonts by system family name, so a font
  only registered through `systemfonts::register_font()` may not reach the
  PDF. `fig_check()` flags this.
* **Grob building needs a device.** ggplot measures text while building the
  grob. figkit builds inside a temporary `ragg` device opened at the target
  size, so the font metrics match the output.
* **Print method.** **[decided]** `print(fig)` renders a snapshot PNG
  (cached) and shows it scaled to fit the current device. A direct draw would
  clip, or need scaling, whenever the device is smaller than the figure.
  `fig_draw()` stays available for drawing directly at true size.

---

## 6. Style

```r
fig_style(base = "nature" | NULL, family, base_size, small_size, linewidth,
          pointsize, colours = NULL, palettes = list(),
          tag = fig_tag_style(type = "a" | "A" | "1" | "none", size, face,
                              family, offset = c(0, 0)),
          priority = "style")
```

`base = "nature"` fills in any unspecified fields from the journal table.

**How it is applied, without mutating anything.** `p + theme(...)` returns a
copy, so the user's object is never changed. The figure-level theme, called
`style_theme`, sets:

* `text = element_text(family, size = base_size)`. It also sets
  `axis.text`, `legend.text`, `strip.text` (sizes `small_size`) and
  `axis.title`, `legend.title`, `plot.title` (sizes `base_size`).
* `line` / `rect` linewidths, plus `axis.ticks.length` scaled to match.
* **Geom defaults through ggplot2 4.0's `theme(geom = element_geom(family,
  fontsize, linewidth, pointsize))`.** In 4.0, `GeomText$default_aes$size`,
  `GeomLine$default_aes$linewidth` and `GeomPoint$default_aes$size` are
  `from_theme(...)` (confirmed in 4.0.2). So geom defaults follow the theme
  **with no global state touched at all**. Sizes the user set on a layer
  (`geom_text(size = 2)`) are explicit choices and are kept.
* **Fallback for extension geoms** that do not use `from_theme()`:
  `fig_style(geom_defaults = "global")` calls `update_geom_defaults()` for the
  listed geoms while the grob is being built and restores them with
  `on.exit()`. It is off by default.
* **Priority.** Panel A can keep its own theme while panel B takes the
  shared style:
  * `"style"` (default): `p + style_theme`. The style wins wherever it says
    something.
  * `"panel"`: `p` with its theme replaced by `style_theme + p_theme_parts`.
    The panel's explicitly set elements win and the style only fills gaps.
    This uses `p@theme` (S7 in ggplot2 4.0) through ggplot2's accessors.

The theme also sets `plot.tag = element_blank()`, because figkit draws the
tags itself.

**[decided] Spacing follows the style's base size.** ggplot2 4.0 complete
themes derive margins, tick lengths and legend spacing from their own
`spacing`/`margins` roots, which are set from *their* base size. A panel
built with `theme_bw(base_size = 11)` would otherwise keep 11-pt-sized
legends and margins around its 7 pt text. The root theme therefore also sets
`spacing = base_size / 2` pt, `margins = margin_auto(base_size / 2)` and
`legend.key.size = 1.44 * base_size` pt. These are the values
`theme_grey(base_size)` gives. With priority `"panel"`, the panel's own
theme overrides them.

**Leaf overrides (priority "style").** Every element of the panel's
effective theme that sets an explicit `size` is reset to `base_size` or
`small_size`. The small group is `axis.text*`, `legend.text`,
`strip.text*` and `plot.caption`. Absolute line and rect widths are reset to
`linewidth`, while relative widths such as `rel(0.5)` are kept. Blank
elements are never touched, so nothing hidden becomes visible.

---

## 7. Palettes

**(a) Theme-level defaults.** `fig_style(palettes = list(colour.discrete =
..., fill.continuous = ...))` maps onto ggplot2 4.0's
`theme(palette.colour.discrete = ...)` etc. These only affect *default*
scales, so a plot that already sets a scale (for example a diverging
`scale_fill_gradient2`) is never changed by them.

**(b) The named colour map** (`colours = c(WT = "grey40", KO = ...)`) keeps
one group the same colour in every panel. For each panel where
`colours != "keep"`:

1. `b <- ggplot_build(p)`. For each scale in `b$plot$scales` with aesthetic
   `colour` or `fill` that is **discrete**, take `levels <- scale$get_limits()`.
2. If any level appears in the map:
   * **existing scale**: `sc <- scale$clone()`, then
     `sc$palette <- function(n) map_values(levels, map, fallback)`. This keeps
     name, breaks, labels, limits, guide, `na.value` and `drop`. Only the
     values change. (`ScaleDiscrete$map()` already matches named palette
     output to limits.)
   * **default scale** (none set by the user): add
     `scale_<aes>_manual(values = map, ...)` with the default name.
3. Levels that are not in the map get colours from the scale's original
   palette, chosen so they never clash with a mapped colour. They are
   recorded for `fig_check()`.
4. Continuous / binned scales are **never touched** by the named map.
5. The result is a modified *copy* (`p + sc`), and the replace message is
   silenced.

The same build also records `level → colour` per panel. `fig_check()` uses
that record to find a level drawn with different colours in different
panels.

---

## 8. Panel tags

* Panels whose `tag` is `NULL` are tagged in reading order. Rows are grouped
  by `y` with a tolerance (`tag_tolerance`, default 5 mm): sort by y, and
  start a new row when `y - row_y0 > tol`. Within a row, sort by x.
* The tag sequence follows `type`: `a b c` / `A B C` / `1 2 3`, or none.
  Explicit `tag = "B"` values are kept, and auto letters skip the letters
  already used. Images only get a tag when they ask for one (`tag = TRUE` or
  a literal).
* Each tag is drawn as a `textGrob` at the panel's top-left plus `offset` mm,
  using the tag style. It is placed outside the ggplot grob, so the tag
  position does not change the plot layout.
* **[decided]** A per-element `tag_offset = c(dx, dy)` on
  `add_panel()`/`add_image()` overrides the style's offset. A negative `dx`
  puts the tag outside the box, which is useful for images, where a tag
  inside the box would be drawn on top of the picture.

---

## 9. Images

* Raster (png/jpg/tiff) is read with **magick** (Suggests;
  `rlang::check_installed()` runs when it is needed). The pixel size is read
  once at `add_image()` time, so a missing `w` or `h` can be filled from the
  aspect ratio. A file that is missing at that point fills in at render time
  instead.
* A PDF is rasterised with `magick::image_read_pdf(density = )` (default
  300). Vector import comes in a later stage. The element keeps a `kind =
  "pdf_raster"` flag, so vector import can replace it later without an API
  change.
* Drawn with `rasterGrob(interpolate = FALSE)`. Effective DPI is
  `px_w / (w / 25.4)`; both axes are reported, and `fig_info()` shows the
  minimum.
* **[decided, user-approved]** magick is required for all images. There is
  one code path and no png fallback. PDFs also need `pdftools` (a magick
  backend).
* **[decided] The aspect ratio is never changed silently.** With both `w`
  and `h` given, `fit` decides: `"contain"` (default) draws the whole image
  inside the box, placed by `hjust`/`vjust`; `"cover"` fills the box and
  crops the overflowing axis (which part is kept also follows
  `hjust`/`vjust`); `"stretch"` distorts, and `fig_check()` warns
  (`image_aspect`) when the ratio is off by more than 1%. The item's box (used
  for tags, bounds, overlap, scale bars and `fig_info()`) is the **drawn**
  image, not the requested frame; the frame is kept as `item$frame`.
* `crop = c(left, top, right, bottom)` in pixels is applied first, so the
  aspect ratio and effective DPI are those of the cropped image. `page`
  picks a page of a multi-page TIFF/PDF. Both are part of the image cache
  key. Bad crops or pages fail at `add_image()` time when the file exists.
* 8/16-bit greyscale and colour TIFFs, PNG and JPEG read through magick.
  32-bit float TIFFs cannot be read by ImageMagick; figkit gives an error
  that says how to convert them rather than adding a dependency (the `tiff`
  package) for a rare case.
* **[decided] figkit never changes pixel values** (no contrast stretching or
  LUTs): intensity adjustments belong in the image-processing step where
  they can be documented, as journals require.
* Tags on dark images: `tag_colour` per element (and `fig_tag_style(colour
  = )` for the default), usually with `tag_offset = c(1, 1)` to sit inside.

---

## 10. Provenance

`fig_save_panel(p, path, script = NULL)` saves `p` with
`attr(p, "figkit.provenance") <- list(script, script_mtime, created,
ggplot2_version, figkit_version, r_version)`. Attributes survive
`saveRDS`/`readRDS` on ggplot2 4.0 S7 objects (confirmed). `readRDS()`
still returns a normal ggplot.

The script path is detected best-effort, in this order: the explicit
`script`; `knitr::current_input()`; the `ofile` of the `source()` frame;
`--file=` in `commandArgs()`; otherwise `NA`. rstudioapi was dropped, to
avoid another Suggests entry; editor-run code can pass `script =`.

At render time, figkit warns (collected, then de-duplicated) if:
* the script's current mtime is newer than `created` (a stale panel), or
* the `ggplot2` **major** version differs between when the panel was saved
  and now, as the brief asks.

---

## 11. Caching

* **[decided] The disk cache is opt-in.** It turns on with
  `fig_use_cache(".figcache")` or `options(figkit.cache = dir)`; the memory
  cache is always on. R packages must not write into the working directory
  unasked (CRAN policy; tests and examples would otherwise leave
  `.figcache/` behind). The example project calls `fig_use_cache()`.
* **What is cached:** the built `gtable` from `ggplotGrob()`, saved as
  `<key>.rds`. Building is the expensive step; drawing is cheap. A
  session-level memory cache sits in front of the disk.
* **Key** = `rlang::hash(list(source_key, style_hash, colour_map,
  priority, device_type, figkit_version, ggplot2_version))`.
  **[decided] Panel size is *not* in the key.** The built gtable is
  size-independent: plot areas are `null` units, and text and lines are
  absolute. Resizing a panel therefore only redraws it, which keeps the
  Stage 2 canvas fast. `device_type` (`systemfonts` for ragg/svglite,
  `cairo` for PDF) is included because text metrics can differ slightly
  between font back-ends. `source_key` is:
  * rds: normalised path + `file.mtime` + `file.size`
  * targets ref: the target's metadata `data` hash
  * in-memory ggplot: a hash of its properties and layer fields, skipping
    `plot_env`, the layer fields that `ggplot_build()` mutates in place
    (`computed_*`, `super`), and the environments of quosures and formulas
    (`aes()` mappings and `formula = y ~ x` capture the calling environment,
    whose serialised content changes whenever any local variable does).
    Expressions are hashed instead. Limitation: changes that only live
    inside closure environments are not seen. `fig_cache_clear()` exists for
    that case.
* Alignment padding is applied *after* the cached build, as a cheap gtable
  edit, so one panel joining an align group does not invalidate its cache.
* `.figcache/` is added to `.gitignore` and `.Rbuildignore` by
  `fig_use_cache()`.

---

## 12. Alignment groups

`align = "row1"`: all panels with the same group name are padded so their
plot (panel) areas line up.

* For each gtable, measure the absolute extent of the non-panel space
  `left`, `right`, `top` and `bottom` in mm. This uses
  `convertWidth(sum(widths[cols_left_of_panel]), "mm")` inside a measuring
  viewport. With facets, the span runs from the first panel column/row to
  the last.
* Page-level alignment: the plot area's top edge on the page is
  `y_i + top_i`. Set the target `T = max(y_i + top_i)` and pad panel i's top
  by `T - y_i - top_i`. Do the same for bottom (`y_i + h_i - bottom_i`, min),
  and for left/right in column groups. Padding is added as extra rows or
  columns of absolute height, so panels at different `y` still line up.
* **[decided, user-approved] Direction** comes from separate arguments:
  `align_row =` aligns top and bottom edges and `align_col =` aligns left
  and right edges, so one panel can belong to a row group and a column group
  at once. `align =` is shorthand for `align_row`.
* Documented limitations: it aligns the outer panel area only, not
  individual facet panels; legends on the aligned side add to the margin, so
  plot areas line up but the content shrinks; and it does not equalise
  aspect-ratio-constrained (`coord_fixed`) panels.

---

## 13. Checks and introspection

`fig_check(fig, journal = fig$journal)` returns a data frame (`id, check,
severity, message`) with class `figkit_check`, and prints it with cli.

| check | how |
|---|---|
| text < minimum font | walk the built gtable for `titleGrob` / `text` grobs and read their `gp$fontsize`; geom text comes from the built layer data `size * .pt` |
| image DPI < journal DPI | effective DPI from §9 |
| out of bounds | element box outside `[0,W]×[0,H]` |
| overlap | pairwise box intersection > 0.5 mm² (tags excluded) |
| width ≠ journal column | `W` compared with the journal's column widths (±1 mm) |
| inconsistent colours | the same level drawn with different colours across panels (from the §7 record) |
| unmapped levels | levels that are missing from the colour map |
| font not found | systemfonts fallback, or a cairo_pdf font that is registered only |
| missing / non-literal id | `fig_locate()` cannot map the element |
| provenance | stale panel, ggplot2 version change |

`fig_info(fig)` returns a data frame: `id, type, x, y, w, h, tag, align,
source, dpi, warnings`. `fig_snapshot(fig, file = tempfile(fileext =
".png"), dpi = 150)` renders a PNG and returns its path.

---

## 14. Journal presets

`inst/extdata/journals.csv`, one row per journal: `journal, single_mm,
onehalf_mm, double_mm, max_height_mm, min_font_pt, max_font_pt, font,
tag_type, tag_size_pt, tag_face, dpi_photo, dpi_line, source_url,
accessed`. Starting set: Nature, Cell Press, Science, PLOS, eLife. Every
value is taken from the journal's current author guidelines page; the URL
and access date are recorded. Where a guideline says nothing, the cell is
left `NA` rather than guessed. The docs carry a "verify against current
guidelines" note. `fig_journals()` returns the table.

---

## 15. Future stages: how the app will patch scripts

The script convention is what makes Stage 2 possible:

```r
add_panel("panels/umap.rds", id = "umap", x = 94, y = 4, w = 85, h = 55)
```

`fig_locate(file)` (shipped in Stage 1 so the convention is tested now)
does this:
1. `getParseData(parse(file, keep.source = TRUE))`.
2. Finds each `SYMBOL_SUB == "id"`, takes the `STR_CONST` after `EQ_SUB`,
   and walks up to the enclosing `expr` call (`add_panel` / `add_image` /
   `add_text`).
3. Collects the sibling `SYMBOL_SUB` x/y/w/h and their `NUM_CONST` tokens
   with `line1, col1, line2, col2`.
4. Returns `id, fun, arg, value, line1, col1, line2, col2`.

Stage 2 rewrites only those character ranges, so comments, formatting and
everything else in the script stay byte-identical. An argument that is
missing (for example no `h` on an image) is inserted after the last
geometry argument. `fig_check()` warns when a geometry argument is not a
literal number (for example `x = 4 + 2`), because the app will refuse to
patch it.

Other points for later stages:
* The figure object keeps everything the canvas needs (`fig_info()`, plus a
  cheap low-dpi snapshot for each panel).
* Stage 3 watches `.rds` files and the script. The cache keys already
  include mtime.
* Vector import fits as a new image `kind`. base/lattice plots fit as new
  source resolvers (`ggplotify::as.ggplot`) in `sources.R`.

---

## 16. Testing strategy

* Unit tests for each module (constructors, validation, tag ordering,
  palette rebuild, cache keys, locate).
* **Physical-size tests:** render one ggplot at two panel sizes to SVG,
  parse it with xml2, and check that `font-size` = 7 pt and stroke-width =
  0.25 mm (0.7087 pt) at both sizes.
* **Palette tests:** the colours from `ggplot_build()` match the map; the
  name, breaks and labels are preserved; a diverging continuous scale is
  untouched.
* **Visual snapshots:** `vdiffr::expect_doppelganger()` on `fig_grob()`
  for a few layouts. Fonts are set to a bundled-safe family to avoid
  differences between machines, and the test is skipped on CRAN.
* **Non-mutation:** the user's ggplot is `identical()` before and after
  rendering, and geom defaults and theme are unchanged after rendering.

---

## 17. Layout elements and look (Stage 1.5)

These were added so a whole figure can be laid out from code before the
canvas exists. Each is again one `add_*()` call with literal mm numbers and
an `id`, and `fig_locate()` finds them (it now also reports `xend`/`yend`).

**[decided] Per-element font sizes.** `fig_style(text_sizes = c(...))` takes
ggplot2 theme element names. A name covers its more specific children
(`axis.text` covers `axis.text.x.bottom`), and the most specific name wins.
Elements named there are set even when the panel's theme leaves their size
inherited; everything else keeps the `base_size` / `small_size` rule.
`geom` sets the default `geom_text()` size. Names are checked against
`ggplot2::get_element_tree()`, so typos fail early.

**[decided] Uniform or panel-specific look.** `fig_style(theme = )`:
* `NULL` (default): every panel keeps its own look (grid, borders, axis
  lines). Only fonts, line widths, spacing and colours are made consistent.
* a **complete** theme or theme function (`theme_classic`): it replaces each
  panel's theme. Called as a function, it gets `base_size`. Layout choices
  of the panel are kept: `legend.position`, `legend.direction`,
  `legend.justification`, `legend.position.inside`, `legend.location`,
  `legend.box`, `aspect.ratio`. Other per-panel tweaks (e.g. rotated tick
  labels) are lost; use `add_panel(theme = "own")` for such a panel.
* a **partial** theme: added to each panel's theme (ggplot2's own `+`
  semantics).
The theme is applied before the size overrides, so sizes always come from
the style. Point size is whatever the effective theme's `element_geom`
says unless `pointsize` is set, so a uniform theme also unifies point sizes.

**[decided] Shared legends.** `add_legend(from, id, x, y, w, h, hide,
direction)` builds the `from` panel once more (styled and recoloured, cached
under its own key) with `legend.position` right or bottom and zero legend
margin, and takes its `guide-box-*` grob. Its natural size (the absolute
parts of the guide-box widths/heights) is the default box size, so
`fig_info()` / `fig_check()` see the real extent. A larger box places the
legend by `hjust`/`vjust`. Panels in `hide` (default only `from`, `TRUE` for
all) are built with `legend.position = "none"`, which is part of their
cache key; their plot area grows into the freed space. Legends are never
tagged and take part in overlap checks.

**[decided] Shapes.** `add_line`, `add_arrow`, `add_rect` draw in page mm
(top-left origin, converted to grid in `render.R::shape_grob()`), with
`linewidth` in true mm (`mm_to_lwd()` in `units.R`). Shapes are annotations,
so they are excluded from overlap checks but not from bounds checks.

**[decided] Scale bars are anchored to an image.** `add_scalebar(on, length,
pixel_size, corner, inset)` computes the bar length from the image's pixel
width and its placed width, so it stays correct when the image is resized or
moved on the canvas and needs no coordinates of its own. Scale bars are
built after all other elements. A bar longer than the image gives a render
warning.

---

## 18. Stage 2: the canvas app

`fig_app("fig1.R")` opens a Shiny app (shiny is in Suggests) showing the
figure at true proportions. Elements can be selected, dragged, resized and
nudged; each edit rewrites **only the numbers** of that element's call in the
script, and the figure is re-rendered from the script. **The script stays the
single source of truth**: the app holds no layout state of its own, so the
script can be edited in an editor at the same time (the app reloads when the
file changes).

**[decided] Evaluating the script.** The app evaluates the script's
top-level expressions in a fresh environment (parent: the global env) with
the working directory `wd` (default: the current one, the same place you
would run `Rscript` from). While it does, `options(figkit.app_mode = TRUE)`
makes `fig_export()` a no-op, so opening or editing in the app never
overwrites exported files; printed output is discarded. The figure shown is
the object named by `object`, or the only `figkit_figure` the script
creates. If evaluation fails, the app shows the error and keeps the last
good render.

**[decided] Patching is a plain function, usable without the app.**
`fig_patch(file, id, x =, y =, w =, h =, xend =, yend =, object =)`:
* `fig_locate(file, object =)` only looks inside top-level assignments to
  `object`, so a script building two figures with the same ids (e.g. a
  double- and a single-column version) is patched in the right place. An id
  that still matches more than one call is an error.
* Values are rounded to 0.1 mm and written as plain numbers. Existing
  literal arguments are replaced in place; a missing argument (e.g. `h` on an
  image placed by width) is inserted after the call's last geometry
  argument; a non-literal argument (`x = 2 + 2`) is an error, and the app
  shows such elements as locked.
* Parse-data columns expand tabs to multiples of 8; `fig_patch()` maps them
  back to character positions. Line endings (LF/CRLF) and the final newline
  are preserved. Edits are applied right to left so positions stay valid.

**Canvas behaviour.**
* The page is drawn from per-element PNG layers (see "Stage 2.1" below;
  the first version used one PNG of the whole page). Elements are
  transparent overlays positioned by their *script* geometry.
* Snapping (toggle): a 1 mm grid, plus edges and centres of other elements
  and the page within 1.5 mm, with guide lines. Arrow keys nudge 0.5 mm
  (Shift: 5 mm). Several nudges are batched into one edit.
* Images placed by only `w` or only `h` keep their aspect ratio when resized
  and only that argument is written. Text, legends and lines move; lines
  also have endpoint handles. Scale bars follow their image and are not
  draggable.
* Undo/redo keep the script's previous texts (in the session only).
* A side panel shows the selected element's numbers (editable) and the
  `fig_check()` results; clicking a result selects its element.
* The canvas is vanilla JavaScript in `inst/app/` (no npm, no CDN), talking
  to the server through `Shiny.setInputValue()` and custom messages.

**Performance (measured on the 10-element test figure with four
1200x800 px images).** A canvas edit re-runs the script and re-renders, so
both must be quick:
* the app builds the figure **once** per edit (`render_to_file()` returns
  the build, which `check_built()` and the element description reuse);
* in app mode `fig_check()` and `fig_info()` calls *inside the script*
  return at once (their printed output is discarded anyway); otherwise they
  rebuilt the whole figure twice per edit;
* image rasters (`as.raster()` of the shown pixel window) are cached
  next to the decoded images.
Result: about 0.7 s from drop to new render once warm (first load a few
seconds, mostly reading images and building plots). The image cache is
in-memory and unbounded for the session.

**Verified by hand in a browser** (see the Stage 2 commit): rendering,
selection, move, aspect-locked image resize (only `w` written, scale bar
follows), arrow-key nudge (four presses become one edit), line endpoint
drag (`xend`/`yend` only), undo restoring the file byte for byte, external
edits reloading the canvas, and `fig_check()` results updating live.
Automated tests cover the server (`shiny::testServer`), patching and script
loading; the JavaScript has no automated tests yet.

## 19. Stage 2.1: a canvas you can lay a figure out with

Goal: a minimal version labmates can use for a whole figure without
touching coordinates by hand. Same principle as Stage 2: every action is a
small text edit of the script, then a re-run.

**[decided] Per-element layers instead of one page render.**
`render_layers()` (R/layers.R) draws each element, and each tag, into its
own transparent PNG covering its box plus a bleed (2 mm; 3 mm for lines so
arrow heads fit), rounded up to whole pixels at the canvas DPI. The file is
named by a hash of everything that determines its pixels **except its
position on the page**:
* panels: the styled gtable's cache key plus the alignment padding;
* images: file (path, mtime, size), page, crop, density, shown pixel window;
* text and lines: content, style and the anchor relative to the box; rects:
  style (size is in every key); legends: the legend grob;
* scale bars: their absolute geometry (they follow their image anyway);
* every key also has the box size, DPI, pixel size and figkit version.
So a move redraws nothing: the server sends a state whose layer files are
unchanged, and the browser only moves `<img>` elements. A resize redraws
that one element (and panels in its alignment group, whose padding
changes). Layers are drawn by pushing a page-sized viewport offset so the
layer's corner is the device's corner, which reuses the page grobs of
`assemble_grob()` (now split into `element_grobs()` / `tag_grobs()`).
Old layer files are pruned once there are more than 400.

**[decided] Edits are shown before the server answers.** The canvas moves
or stretches the element's layers (and its tag and scale bars) while
dragging, and on drop keeps that geometry in its local copy of the state
until the server's state arrives, so a second edit starts from the dropped
position and nothing jumps back. A failed edit is reported and the server
re-sends the true state.

**[decided] Structural script edits** (R/script_edit.R, internal):
* `script_calls()` replaces the per-call parsing of `fig_locate()`: every
  `figure()` / `add_*()` call with **all** its arguments matched to the
  function's formals the way R does (exact name, unique prefix, then
  position; a piped call's first formal is the pipe's left-hand side). So
  `add_text("A", 5, 6, id = "t")` and `figure(183, 120)` are now
  patchable. Parsing uses an index of the parse data (about 0.1 s for the
  test scripts, was 0.4 s).
* `script_set_args()` replaces, inserts (after the call's last argument) or
  removes (with its comma) any literal argument: labels, text size,
  `align_row` / `align_col`, and `figure(width, height)` for page resizing.
* `script_add_call()` appends ` |>` and the new call (on its own line,
  indented like the chain) to the **last** top-level assignment to the
  figure object. A trailing comment stays on its line after the new `|>`.
* `script_delete_call()` only deletes links of a pipe chain. If the call
  has lines of its own they are removed (with the pipe leading to it when
  it is the last link); otherwise the text from the end of the pipe's
  left-hand side to the end of the call is removed. The canvas also deletes
  scale bars on a deleted image and legends from a deleted panel, after a
  confirmation listing them.
* New ids come from the file name (`umap.rds` -> `umap`) or the type
  (`label`, `arrow`, `box`, ...), with `_2`, `_3` suffixes when taken. New
  elements are placed at the page centre and selected.
* Every change runs as one undo step; if it fails part-way the script is
  restored before the error is shown.

**Multi-selection, align and distribute.** Shift-click toggles, dragging on
empty page draws a selection box (intersecting elements are selected).
Moving or nudging a selection sends one `fk_edits` message, patched as one
undo step. Align uses the selection's bounding box (left / centre / right,
top / middle / bottom); distribute (3+) keeps the outermost elements and
makes the gaps equal. Both use the canvas boxes (the drawn box for text,
the line's bounding box for lines). Locked elements stay put. "Line up plot
areas" writes a shared `align_row` / `align_col` (reusing a group one of
them already has, else `row1`, `row2`, ...; `align = ` is removed so it
cannot shadow `align_row`).

**Page, guides, plot areas.** The page's right/bottom edge and corner
resize `figure(width, height)` (only when both are literal), snapping to
the grid and to the journal's column widths. "Guides" shows the journal's
column widths (from `fig_journals()`, so only when the figure has a
journal) and a margin; the margin is a canvas setting only, not written to
the script. Both are snap targets while shown. "Plot areas" outlines each
panel's block of panel cells after alignment padding (from
`panel_margins()`), coloured by alignment group, so it is visible whether
plot areas really line up.

**Export.** The canvas never exports on its own (see Stage 2). The Export
menu either runs the script outside app mode, so its own `fig_export()`
calls write their files (`fig_export()` records them in `export_log`, and
the app lists them), or exports the current figure to a path you type
(relative to `wd`; format from the extension) without changing the script.

**Measured** (the image test figure, warm): a move re-renders no layer and
the state comes back in about 0.35 s (re-running the script about 0.25 s,
building with the caches about 0.4 s, parsing 0.1 s, checks 0.2 s, partly
overlapping); the canvas shows the moved element immediately either way.

**Verified in a browser** (Stage 2.1 commit): move without jump, undo,
shift-click and box selection, align top, distribute (wrote `x = 67`),
Add > Text and label editing, Delete with confirmation (the script returns
to its previous text), Add > Panel with the file picker, Guides and Plot
areas, "As a row" (wrote `align_row = "row1"` to both and the plot areas
lined up), page corner drag (wrote `figure(width = 177, height = 100)`),
Export (script exports listed) and Export as (SVG of the new size), group
nudge (one edit for two images), panel resize (stretched preview, then the
new layer).

**Scale bars from canvas.** Add > Scale bar… opens a dialog: choose the
image, enter bar length (physical units), pixel size (units/px), unit label,
and corner. The call is written as `add_scalebar(on = …, length = …,
pixel_size = …)` in the script.

**Copy/paste.** Ctrl+C copies the selection (scalebars excluded; panels and
images need a file path). Ctrl+V pastes all copied elements offset by 2 mm,
all in one undo step (`fk_paste` sends the full array; R generates fresh ids
and appends the calls).

**Editing non-geometry arguments.** The side panel now shows:
* **fit** (images): dropdown — contain / cover / stretch.
* **colours** (panels): dropdown — apply style / keep own.
* **tag** (panels and images): text field. Empty = auto; "none" or "false" =
  no tag; a letter = literal tag. Written as `tag = FALSE` or `tag = "B"`.
These use the existing `fk_set` / `script_set_args` path; `canvas_element`
now exposes `fit`, `colours`, and `tag_arg` (the script-level value).

**Staleness notification.** `fig_app()` runs the script once before launching
to detect stale panels (provenance check on each `.rds` file) and prints a
warning to the R console. On first canvas load, if the checks contain stale
warnings, a toast appears pointing to the Checks panel.

**Z-order control.** "▲ Forward / ▼ Back" buttons in the single-element side
panel swap the selected element with its neighbour in the pipe chain
(`script_move_call()` in `script_edit.R`). Only single-line calls are
supported; multi-line calls must be reordered in the script. The swap
exchanges call bodies while keeping each line's trailing content (pipe
operator, comment) in place, so pipes stay correct and comments stay with
their call. `z_index` and `z_max` are added to the canvas element state so
the JS knows when a button should be disabled.

**Placeholder elements.** `add_placeholder(fig, id, x, y, w, h, label =
"placeholder")` renders a dashed gray rectangle with centred text, as a
stand-in for a panel that has not been made yet. It is movable and resizable
on the canvas, and can be added from Add > Placeholder. Replace it with
`add_panel()` when the data is ready.

**Non-ggplot panels** (base R, pheatmap, lattice, ComplexHeatmap, grobs):
`add_panel()` now accepts any S3/S4 object (not atomic, not a data frame) as
its `source`, and an `.rds` file that does not contain a ggplot is handled
the same way. At render time, `ggplotify::as.ggplot()` (Suggests) converts
the object; if `ggplotify` is not installed, a clear error is raised.
`recordPlot()` output also goes through this path.

**Not yet:** keyboard shortcuts for align/distribute, editing tag offsets
(`tag_offset`) and scale-bar appearance (corner, inset, thickness, colour)
from the canvas, and automated tests of the JavaScript.
