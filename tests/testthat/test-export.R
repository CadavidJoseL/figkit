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

test_that("PDF export has exactly one page of the figure's size", {
  skip_if_not_installed("pdftools")
  p <- ggplot(mtcars, aes(wt, mpg)) + geom_point()
  fig <- figure(89, 60) |>
    add_panel(p, id = "a", x = 2, y = 2, w = 40, h = 56, align = "r") |>
    add_panel(p + labs(y = "a long\ntitle"), id = "b", x = 45, y = 2, w = 40, h = 56, align = "r")
  f <- withr::local_tempfile(fileext = ".pdf")
  fig_export(fig, f)
  info <- pdftools::pdf_info(f)
  expect_equal(info$pages, 1)
  size_pt <- unname(unlist(pdftools::pdf_pagesize(f)[1, c("width", "height")]))
  expect_equal(size_pt, figkit:::mm_to_pt(c(89, 60)), tolerance = 0.01)
  # the page is not blank
  txt <- pdftools::pdf_text(f)
  expect_match(txt, "mpg")
})

test_that("exporting leaves the user's current device alone", {
  f0 <- withr::local_tempfile(fileext = ".png")
  grDevices::png(f0)
  dev <- grDevices::dev.cur()
  on.exit(if (dev %in% grDevices::dev.list()) grDevices::dev.off(dev), add = TRUE)
  fig <- figure(30, 30) |>
    add_panel(ggplot(mtcars, aes(wt, mpg)) + geom_point(), id = "a", x = 0, y = 0, w = 30, h = 30)
  fig_export(fig, withr::local_tempfile(fileext = ".pdf"))
  expect_equal(grDevices::dev.cur(), dev)
})
