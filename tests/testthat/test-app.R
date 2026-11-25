# A small project: a panel saved as .rds and a figure script using it.
app_project <- function(env = parent.frame(), extra = character()) {
  dir <- withr::local_tempdir(.local_envir = env)
  p <- ggplot(toy_data(), aes(x, y, colour = g)) + geom_point()
  saveRDS(p, file.path(dir, "p.rds"))
  writeLines(c(
    "library(figkit)",
    "fig <- figure(width = 120, height = 60) |>",
    "  add_panel('p.rds', id = 'a', x = 2, y = 2, w = 55, h = 55) |>",
    "  add_panel('p.rds', id = 'b', x = 60, y = 2, w = 40, h = 55) |>",
    "  add_text('Label', id = 'lab', x = 110, y = 30)",
    extra,
    "fig_export(fig, 'out.png')"
  ), file.path(dir, "fig.R"))
  dir
}

test_that("load_script_figure() runs the script without exporting", {
  dir <- app_project()
  res <- figkit:::load_script_figure(file.path(dir, "fig.R"), wd = dir)
  expect_null(res$error)
  expect_equal(res$object, "fig")
  expect_s3_class(res$fig, "figkit_figure")
  expect_false(file.exists(file.path(dir, "out.png")))
  expect_null(getOption("figkit.app_mode"))
})

test_that("load_script_figure() reports errors and ambiguous figures", {
  dir <- app_project(extra = "fig2 <- figure(10, 10)")
  f <- file.path(dir, "fig.R")
  expect_match(figkit:::load_script_figure(f, wd = dir)$error, "several figures")
  expect_equal(figkit:::load_script_figure(f, object = "fig2", wd = dir)$object, "fig2")
  expect_match(figkit:::load_script_figure(f, object = "nope", wd = dir)$error,
               "does not create")
  bad <- file.path(dir, "bad.R")
  writeLines("stop('boom')", bad)
  expect_match(figkit:::load_script_figure(bad, wd = dir)$error, "boom")
})

test_that("canvas_state() describes elements and their editable numbers", {
  dir <- app_project(extra = c(
    "w0 <- 30",
    "fig <- fig |> add_rect(id = 'r', x = 1, y = 1, w = w0, h = 5)"
  ))
  f <- file.path(dir, "fig.R")
  res <- figkit:::load_script_figure(f, wd = dir)
  layers <- withr::local_tempdir()
  st <- figkit:::canvas_state(res$fig, f, "fig", layers, dpi = 100, wd = dir)
  expect_equal(c(st$width, st$height), c(120, 60))
  expect_true(st$page_editable)
  # one layer per element plus one per tag, all rendered
  ids <- vapply(st$layers, `[[`, "", "id")
  expect_setequal(ids, c("a", "b", "lab", "r", "tag:a", "tag:b"))
  expect_true(all(file.exists(file.path(layers, vapply(st$layers, `[[`, "", "file")))))
  ids <- vapply(st$elements, `[[`, "", "id")
  expect_equal(ids, c("a", "b", "lab", "r"))
  a <- st$elements[[1]]
  expect_equal(unlist(a$geom), c(x = 2, y = 2, w = 55, h = 55))
  expect_true(a$movable)
  expect_true(a$resizable)
  expect_equal(a$tag, "A")
  lab <- st$elements[[3]]
  expect_true(lab$movable)
  expect_false(lab$resizable)
  r <- st$elements[[4]]
  expect_true(r$movable)
  expect_false(r$resizable)
  expect_equal(r$args$w, "locked")
  expect_equal(lab$args$label, "literal")
  expect_true(a$deletable)
  expect_named(a$area, c("x", "y", "w", "h"))
  expect_gt(a$area$x, 2)
})

test_that("moving an element reuses its layer; resizing redraws it", {
  dir <- app_project()
  f <- file.path(dir, "fig.R")
  fig <- figkit:::load_script_figure(f, wd = dir)$fig
  layers <- withr::local_tempdir()
  state <- function(fig) {
    st <- figkit:::canvas_state(fig, f, "fig", layers, dpi = 100, wd = dir)
    stats::setNames(st$layers, vapply(st$layers, `[[`, "", "id"))
  }
  l0 <- state(fig)
  moved <- fig
  moved$elements$b$x <- 65
  moved$elements$lab$y <- 40
  l1 <- state(moved)
  expect_equal(l1$b$file, l0$b$file)
  expect_equal(l1$b$x - l0$b$x, 5)
  expect_equal(l1$lab$file, l0$lab$file)
  expect_equal(l1$`tag:b`$file, l0$`tag:b`$file)
  resized <- fig
  resized$elements$b$w <- 30
  l2 <- state(resized)
  expect_false(l2$b$file == l0$b$file)
  expect_equal(l2$a$file, l0$a$file)
})

test_that("the app server patches the script, re-renders and undoes", {
  skip_if_not_installed("shiny")
  dir <- app_project()
  f <- file.path(dir, "fig.R")
  original <- readLines(f)
  shiny::testServer(figkit:::app_server(normalizePath(f, winslash = "/"), NULL, dir), {
    session$flushReact()
    session$setInputs(fk_edit = list(id = "b", values = list(x = 62.04, w = 45)))
    expect_match(readLines(f)[4], "id = 'b', x = 62, y = 2, w = 45, h = 55", fixed = TRUE)
    expect_length(rv$undo, 1)
    session$setInputs(fk_undo = 1)
    expect_equal(readLines(f), original)
    session$setInputs(fk_redo = 1)
    expect_match(readLines(f)[4], "w = 45", fixed = TRUE)
    # an edit that cannot be applied leaves the script alone
    before <- readLines(f)
    session$setInputs(fk_edit = list(id = "nope", values = list(x = 1)))
    expect_equal(readLines(f), before)
    session$setInputs(fk_view = list(ppm = 8))
    expect_equal(rv$dpi, 200)
  })
  expect_false(file.exists(file.path(dir, "out.png")))
})

test_that("the app server adds, edits, groups and deletes elements", {
  skip_if_not_installed("shiny")
  dir <- app_project()
  f <- file.path(dir, "fig.R")
  original <- readLines(f)
  shiny::testServer(figkit:::app_server(normalizePath(f, winslash = "/"), NULL, dir), {
    session$flushReact()
    # add a text and an arrow; each gets a fresh id and is selected
    session$setInputs(fk_add = list(type = "text", x = 10, y = 20, label = "New"))
    expect_true(any(grepl("add_text(\"New\", id = \"label\", x = 10, y = 20)", readLines(f), fixed = TRUE)))
    session$setInputs(fk_add = list(type = "arrow", x = 1, y = 2, xend = 3, yend = 4))
    expect_true(any(grepl("add_arrow(id = \"arrow\", x = 1, y = 2, xend = 3, yend = 4)", readLines(f), fixed = TRUE)))
    expect_true("arrow" %in% names(rv$fig$elements))
    # several elements in one undo step
    n_undo <- length(rv$undo)
    session$setInputs(fk_edits = list(edits = list(
      list(id = "a", values = list(y = 3)), list(id = "b", values = list(y = 3))
    )))
    expect_equal(length(rv$undo), n_undo + 1)
    expect_equal(c(rv$fig$elements$a$y, rv$fig$elements$b$y), c(3, 3))
    # other arguments, the alignment group and the page size
    session$setInputs(fk_set = list(ids = list("label"), values = list(label = "Renamed", size = 6)))
    expect_equal(rv$fig$elements$label$label, "Renamed")
    expect_equal(rv$fig$elements$label$size, 6)
    session$setInputs(fk_set = list(ids = list("a", "b"), values = list(align_row = "row1")))
    expect_equal(rv$fig$elements$b$align_row, "row1")
    session$setInputs(fk_set = list(ids = list("a"), values = list(), remove = list("align_row")))
    expect_null(rv$fig$elements$a$align_row)
    session$setInputs(fk_set = list(page = TRUE, values = list(width = 130.04)))
    expect_equal(rv$fig$width, 130)
    # delete; an error leaves the script as it was
    session$setInputs(fk_delete = list(ids = list("arrow", "label")))
    expect_false(any(c("arrow", "label") %in% names(rv$fig$elements)))
    before <- readLines(f)
    session$setInputs(fk_delete = list(ids = list("nope")))
    expect_equal(readLines(f), before)
    # undo everything
    while (length(rv$undo)) session$setInputs(fk_undo = runif(1))
    expect_equal(readLines(f), original)
  })
})

test_that("canvas_state() exposes fit, colours and tag_arg for editing", {
  dir <- app_project(extra = c(
    "img <- magick::image_blank(100, 100)",
    "magick::image_write(img, file.path(dir, 'img.png'))"
  ))
  # Simpler: use a figure with explicit fit / colours / tag args in the script
  f2 <- withr::local_tempfile(fileext = ".R")
  p <- ggplot(toy_data(), aes(x, y)) + geom_point()
  saveRDS(p, file.path(dir, "p2.rds"))
  writeLines(c(
    "library(figkit)",
    "fig <- figure(120, 60) |>",
    "  add_panel('p2.rds', id = 'a', x = 2, y = 2, w = 55, h = 55, colours = \"keep\", tag = \"X\") |>",
    "  add_panel('p2.rds', id = 'b', x = 60, y = 2, w = 40, h = 55)"
  ), f2)
  res <- figkit:::load_script_figure(f2, wd = dir)
  layers <- withr::local_tempdir()
  st <- figkit:::canvas_state(res$fig, f2, "fig", layers, dpi = 100, wd = dir)
  a <- st$elements[[1]]
  expect_equal(a$colours, "keep")
  expect_equal(a$tag_arg, "X")
  expect_equal(a$args$colours, "literal")
  expect_equal(a$args$tag, "literal")
  b <- st$elements[[2]]
  expect_equal(b$colours, "apply")
  expect_equal(b$tag_arg, "auto")
})

test_that("the app server pastes copies of elements in one undo step", {
  skip_if_not_installed("shiny")
  dir <- app_project()
  f <- file.path(dir, "fig.R")
  original <- readLines(f)
  shiny::testServer(figkit:::app_server(normalizePath(f, winslash = "/"), NULL, dir), {
    session$flushReact()
    # paste two specs at once: a panel copy and a text copy
    session$setInputs(fk_paste = list(specs = list(
      list(type = "panel", path = "p.rds", x = 10, y = 10, w = 55, h = 55),
      list(type = "text",  label = "Copy",  x = 50, y = 50)
    )))
    lines <- readLines(f)
    expect_true(any(grepl("add_panel", lines)))
    expect_true(any(grepl("add_text.*Copy", lines)))
    # both adds are one undo step
    expect_length(rv$undo, 1)
    session$setInputs(fk_undo = 1)
    expect_equal(readLines(f), original)
  })
})

test_that("the Export button runs the script's exports or writes a chosen file", {
  dir <- app_project()
  f <- file.path(dir, "fig.R")
  res <- figkit:::run_script_exports(f, wd = dir)
  expect_null(res$error)
  expect_equal(res$files, "out.png")
  expect_true(file.exists(file.path(dir, "out.png")))
  expect_null(figkit:::export_log$files)
  fig <- figkit:::load_script_figure(f, wd = dir)$fig
  res <- figkit:::export_from_app(fig, "sub/fig.svg", 300, dir)
  expect_null(res$error)
  expect_true(file.exists(file.path(dir, "sub", "fig.svg")))
  expect_match(figkit:::export_from_app(fig, "fig.bmp", 300, dir)$error, "Unsupported")
  expect_equal(figkit:::default_export_path(f, dir), "fig.pdf")
})

test_that("project_files() lists panels and images under the working directory", {
  dir <- app_project()
  dir.create(file.path(dir, "img"))
  file.create(file.path(dir, "img", c("a.png", "b.TIF", "c.txt")))
  dir.create(file.path(dir, ".git"))
  file.create(file.path(dir, ".git", "x.rds"))
  expect_equal(figkit:::project_files(dir, "panel"), "p.rds")
  expect_equal(figkit:::project_files(dir, "image"), c("img/a.png", "img/b.TIF"))
})

test_that("fig_export() writes nothing in app mode", {
  withr::local_options(figkit.app_mode = TRUE)
  f <- withr::local_tempfile(fileext = ".png")
  fig_export(figure(20, 20), f)
  expect_false(file.exists(f))
  expect_true(file.exists(fig_snapshot(figure(20, 20))))
})

test_that("fig_check() and fig_info() return at once in app mode", {
  withr::local_options(figkit.app_mode = TRUE)
  fig <- figure(50, 50) |> add_text("a", id = "t", x = 1, y = 2)
  chk <- fig_check(fig)
  expect_s3_class(chk, "figkit_check")
  expect_equal(nrow(chk), 0)
  info <- fig_info(fig)
  expect_equal(info$id, "t")
  expect_equal(c(info$x, info$y), c(1, 2))
})
