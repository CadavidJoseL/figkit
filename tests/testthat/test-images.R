make_png <- function(w_px, h_px, env = parent.frame()) {
  f <- withr::local_tempfile(fileext = ".png", .local_envir = env)
  ragg::agg_png(f, width = w_px, height = h_px, units = "px")
  grid::grid.rect(gp = grid::gpar(fill = "steelblue"))
  grDevices::dev.off()
  f
}

test_that("images keep aspect ratio and report effective dpi", {
  skip_if_not_installed("magick")
  f <- make_png(600, 300)
  fig <- figure(100, 100) |> add_image(f, id = "img", x = 0, y = 0, w = 50.8)
  expect_equal(fig$elements$img$h, 25.4)
  expect_equal(build_items(fig)$items$img$dpi, 300)
  fig2 <- figure(100, 100) |> add_image(f, id = "img", x = 0, y = 0, h = 25.4)
  expect_equal(fig2$elements$img$w, 50.8)
  low <- figure(183, 120, journal = "nature") |>
    add_image(f, id = "img", x = 0, y = 0, w = 100)
  expect_true("image_dpi" %in% fig_check(low)$check)
})

test_that("add_image() validates input", {
  fig <- figure(100, 100)
  expect_error(add_image(fig, "a.png", id = "i", x = 0, y = 0), "at least one")
  expect_error(add_image(fig, "a.bmp", id = "i", x = 0, y = 0, w = 1), "Unsupported")
})

test_that("PDFs are rasterised at the requested density", {
  skip_if_not_installed("magick")
  skip_if_not_installed("pdftools")
  f <- withr::local_tempfile(fileext = ".pdf")
  grDevices::pdf(f, width = 2, height = 1)
  grid::grid.rect(gp = grid::gpar(fill = "tomato"))
  grDevices::dev.off()
  fig <- figure(100, 100) |>
    add_image(f, id = "pdf", x = 0, y = 0, w = 50.8, density = 150)
  expect_equal(fig$elements$pdf$h, 25.4)
  it <- build_items(fig)$items$pdf
  expect_equal(it$kind, "pdf_raster")
  expect_equal(it$dpi, 150)
})
