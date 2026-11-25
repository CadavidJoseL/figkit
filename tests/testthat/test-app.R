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
  png <- file.path(dir, "render.png")
  st <- figkit:::canvas_state(res$fig, f, "fig", png, dpi = 100, wd = dir)
  expect_true(file.exists(png))
  expect_equal(c(st$width, st$height), c(120, 60))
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
