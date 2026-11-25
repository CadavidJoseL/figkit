test_that("ggplot cache keys are stable across builds and sensitive to change", {
  p <- ggplot(toy_data(), aes(x, y)) + geom_point() +
    geom_smooth(method = "lm", formula = y ~ x)
  k1 <- figkit:::ggplot_key(p)
  invisible(ggplot_build(p))
  expect_equal(figkit:::ggplot_key(p), k1)
  expect_false(figkit:::ggplot_key(p + labs(x = "other")) == k1)
})

test_that("built panels are cached in memory and on disk", {
  dir <- withr::local_tempdir()
  withr::local_options(figkit.cache = dir)
  fig_cache_clear()
  p <- ggplot(toy_data(), aes(x, y)) + geom_point()
  fig <- figure(60, 60) |> add_panel(p, id = "p", x = 0, y = 0, w = 60, h = 60)
  it1 <- build_items(fig)$items$p
  expect_length(list.files(dir, "\\.rds$"), 1)
  # resizing a panel does not change its key
  fig$elements$p$w <- 30
  it2 <- build_items(fig)$items$p
  expect_equal(it1$cache_key, it2$cache_key)
  # a different style does
  fig$style <- fig_style(base_size = 9)
  it3 <- build_items(fig)$items$p
  expect_false(it3$cache_key == it1$cache_key)
  fig_cache_clear(dir)
  expect_length(list.files(dir, "\\.rds$"), 0)
})

test_that("rds panels are keyed by file mtime", {
  dir <- withr::local_tempdir()
  f <- file.path(dir, "p.rds")
  fig_save_panel(ggplot(toy_data(), aes(x, y)) + geom_point(), f, script = NA)
  fig <- figure(60, 60) |> add_panel(f, id = "p", x = 0, y = 0, w = 60, h = 60)
  k1 <- build_items(fig)$items$p$cache_key
  Sys.setFileTime(f, Sys.time() + 120)
  k2 <- build_items(fig)$items$p$cache_key
  expect_false(k1 == k2)
})

test_that("fig_use_cache() sets the option and ignore files", {
  dir <- withr::local_tempdir()
  withr::local_dir(dir)
  withr::local_options(figkit.cache = FALSE)
  writeLines("x", ".gitignore")
  fig_use_cache()
  expect_equal(getOption("figkit.cache"), ".figcache")
  expect_true(".figcache/" %in% readLines(".gitignore"))
})
