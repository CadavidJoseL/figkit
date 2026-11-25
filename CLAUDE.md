# CLAUDE.md — figkit conventions

R package that puts ggplot objects together into multi-panel figures with
exact mm sizing. Read `DESIGN.md` before changing architecture; record any new
design decision there.

## Environment (this machine)
- R: `"/c/Program Files/R/R-4.5.3/bin/Rscript.exe"` (not on PATH). Rtools45 at `C:/rtools45`.
- Pandoc: set `RSTUDIO_PANDOC="C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools"` for vignettes / check.
- Common commands (run from repo root):
  - `Rscript -e "devtools::document()"`
  - `Rscript -e "devtools::test()"` (single file: `devtools::test(filter = 'palette')`)
  - `Rscript -e "devtools::check(document = FALSE)"`; aim for 0 errors / 0 warnings / 0 notes

## Code conventions
- tidyverse style, snake_case, 2-space indent, `|>` native pipe (R >= 4.1).
- Exported user-facing functions are prefixed `fig_` or are the builders `figure()` / `add_*()`.
- Messages, warnings and errors use `cli::cli_abort()` / `cli_warn()` / `cli_inform()` with `{.arg}`/`{.file}` markup; no `stop()`/`warning()`.
- Never mutate user objects or global state. Style and palette are applied to copies (`p + ...`). Any temporary global change (e.g. `update_geom_defaults`) must be restored with `on.exit(add = TRUE)`.
- All unit conversions live in `R/units.R`; never write `.pt` or `25.4` inline anywhere else.
- Geometry is mm, origin top-left, y down. Conversion to grid (origin bottom-left) happens in one place (`render.R`).
- Keep hard dependencies minimal: no new Imports without updating DESIGN.md. Hash with `rlang::hash()`, not digest.
- ggplot2 >= 4.0 is S7: use accessors / `p + x`, avoid `p$...` slot poking where an API exists.
- Internal helpers are not exported; document them with `@noRd`.

## Tests
- testthat 3e, one test file per R file (`test-<file>.R`).
- Physical-size claims are tested by rendering SVG and parsing it with xml2, not by eye.
- Visual snapshots use vdiffr; `skip_on_cran()` and use a stable font.
- Each test that writes files uses `withr::local_tempdir()` or `tempfile()`; never write into the repo.

## Git
- Work on `dev`; commit after each working milestone with a clear message.
- Never commit `.figcache/`, rendered example outputs, or `*.Rcheck/`.
