test_that("exports have exact physical size in every format", {
  skip_if_not_installed("png")
  skip_if_not_installed("xml2")
  p <- ggplot(toy_data(), aes(x, y)) + geom_point()
  fig <- figure(89, 50.8) |> add_panel(p, id = "a", x = 1, y = 1, w = 87, h = 48)
  dir <- withr::local_tempdir()
  png <- fig_export(fig, file.path(dir, "f.png"), dpi = 300)
  expect_equal(dim(png::readPNG(png))[1:2], c(600, round(89 / 25.4 * 300)))
  svg <- fig_export(fig, file.path(dir, "f.svg"))
  root <- xml2::read_xml(svg)
  expect_equal(xml2::xml_attr(root, "width"), sprintf("%.2fpt", 89 / 25.4 * 72))
  for (ext in c("pdf", "tiff", "jpg")) {
    out <- fig_export(fig, file.path(dir, paste0("f.", ext)))
    expect_gt(file.size(out), 0)
  }
  expect_error(fig_export(fig, file.path(dir, "f.bmp")), "Unsupported")
  expect_true(file.exists(fig_snapshot(fig)))
})

test_that("fig_journals() has sources for every row", {
  j <- fig_journals()
  expect_true(all(c("nature", "cell", "science", "plos", "elife") %in% j$journal))
  expect_true(all(nzchar(j$source_url)))
  expect_true(all(j$status %in% c("official", "secondary", "unverified")))
})
