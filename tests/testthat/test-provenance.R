test_that("fig_save_panel() records provenance and readRDS gives a ggplot", {
  dir <- withr::local_tempdir()
  script <- file.path(dir, "make.R")
  writeLines("# panel script", script)
  p <- ggplot(toy_data(), aes(x, y)) + geom_point()
  f <- file.path(dir, "sub", "p.rds")
  fig_save_panel(p, f, script = script)
  q <- readRDS(f)
  expect_true(ggplot2::is_ggplot(q))
  prov <- fig_provenance(f)
  expect_equal(basename(prov$script), "make.R")
  expect_equal(prov$ggplot2_version, as.character(packageVersion("ggplot2")))
  expect_length(figkit:::provenance_warnings(q, "p"), 0)
})

test_that("stale panels and ggplot2 major version changes warn", {
  dir <- withr::local_tempdir()
  script <- file.path(dir, "make.R")
  writeLines("# panel script", script)
  f <- file.path(dir, "p.rds")
  fig_save_panel(ggplot(toy_data(), aes(x, y)) + geom_point(), f, script = script)
  Sys.setFileTime(script, Sys.time() + 60)
  fig <- figure(60, 60) |> add_panel(f, id = "p", x = 0, y = 0, w = 60, h = 60)
  expect_warning(fig_grob(fig), "stale")
  q <- readRDS(f)
  prov <- attr(q, "figkit.provenance")
  prov$ggplot2_version <- "3.5.1"
  attr(q, "figkit.provenance") <- prov
  expect_match(figkit:::provenance_warnings(q, "p"), "3.5.1", all = FALSE)
})

test_that("script detection finds source()d files", {
  dir <- withr::local_tempdir()
  script <- file.path(dir, "s.R")
  out <- file.path(dir, "p.rds")
  writeLines(c(
    "library(ggplot2)",
    sprintf("figkit::fig_save_panel(ggplot(), '%s')", gsub("\\\\", "/", out))
  ), script)
  source(script, local = new.env())
  expect_equal(basename(fig_provenance(out)$script), "s.R")
})
