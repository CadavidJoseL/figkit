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
  expect_error(add_image(fig, "a.png", id = "i", x = 0, y = 0, w = 1, fit = "fill"),
               "fit")
  expect_error(add_image(fig, "a.png", id = "i", x = 0, y = 0, w = 1, crop = c(1, 2)),
               "crop")
})

# A 2:1 image whose left half is red and right half blue.
make_halves <- function(env = parent.frame()) {
  f <- withr::local_tempfile(fileext = ".png", .local_envir = env)
  ragg::agg_png(f, width = 200, height = 100, units = "px")
  grid::grid.rect(x = 0.25, width = 0.5, gp = grid::gpar(fill = "red", col = NA))
  grid::grid.rect(x = 0.75, width = 0.5, gp = grid::gpar(fill = "blue", col = NA))
  grDevices::dev.off()
  f
}

raster_colours <- function(item) unique(toupper(substr(as.vector(item$grob$raster), 1, 7)))

test_that("fit = 'contain' keeps the aspect ratio inside the box", {
  skip_if_not_installed("magick")
  f <- make_halves()
  fig <- figure(100, 100) |>
    add_image(f, id = "c", x = 10, y = 10, w = 40, h = 40)
  it <- build_items(fig)$items$c
  expect_equal(unname(it$box), c(10, 20, 40, 20))  # centred vertically
  expect_equal(it$distortion, 0)
  fig2 <- figure(100, 100) |>
    add_image(f, id = "c", x = 10, y = 10, w = 40, h = 40, vjust = 0)
  expect_equal(unname(build_items(fig2)$items$c$box), c(10, 10, 40, 20))
  expect_false("image_aspect" %in% fig_check(fig)$check)
})

test_that("fit = 'cover' fills the box and crops by hjust", {
  skip_if_not_installed("magick")
  f <- make_halves()
  fig <- figure(100, 100) |>
    add_image(f, id = "c", x = 0, y = 0, w = 20, h = 20, fit = "cover", hjust = 0)
  it <- build_items(fig)$items$c
  expect_equal(unname(it$box), c(0, 0, 20, 20))
  expect_equal(unname(it$px), c(100, 100))
  expect_equal(raster_colours(it), "#FF0000")
  fig2 <- figure(100, 100) |>
    add_image(f, id = "c", x = 0, y = 0, w = 20, h = 20, fit = "cover", hjust = 1)
  expect_equal(raster_colours(build_items(fig2)$items$c), "#0000FF")
})

test_that("fit = 'stretch' distorts and fig_check() reports it", {
  skip_if_not_installed("magick")
  f <- make_halves()
  fig <- figure(100, 100) |>
    add_image(f, id = "s", x = 0, y = 0, w = 40, h = 40, fit = "stretch")
  it <- build_items(fig)$items$s
  expect_equal(unname(it$box), c(0, 0, 40, 40))
  expect_equal(it$distortion, 1)
  expect_true("image_aspect" %in% fig_check(fig)$check)
})

test_that("crop removes pixels before sizing and sets the DPI", {
  skip_if_not_installed("magick")
  f <- make_halves()
  # keep only the blue right half: 100 x 100 px
  fig <- figure(100, 100) |>
    add_image(f, id = "c", x = 0, y = 0, w = 25.4, crop = c(100, 0, 0, 0))
  expect_equal(fig$elements$c$h, 25.4)
  it <- build_items(fig)$items$c
  expect_equal(it$dpi, 100)
  expect_equal(raster_colours(it), "#0000FF")
  expect_error(figure(100, 100) |>
    add_image(f, id = "c", x = 0, y = 0, w = 10, crop = c(100, 0, 100, 0)),
  "removes the whole")
})

test_that("16-bit and multi-page TIFFs are read; page selects a page", {
  skip_if_not_installed("magick")
  d <- withr::local_tempdir()
  m <- matrix(rep(seq(0, 1, length.out = 300), each = 150), 150, 300)
  g <- magick::image_convert(magick::image_read(array(m, c(150, 300, 1))),
                             colorspace = "gray", depth = 16)
  f16 <- file.path(d, "g16.tif")
  magick::image_write(g, f16, format = "tiff", depth = 16)
  expect_equal(magick::image_info(magick::image_read(f16))$format, "TIFF")
  fig <- figure(100, 100) |> add_image(f16, id = "t", x = 0, y = 0, w = 50)
  expect_equal(fig$elements$t$h, 25)
  stack <- file.path(d, "stack.tif")
  small <- magick::image_scale(g, "150x75!")
  magick::image_write(c(g, small), stack, format = "tiff")
  p2 <- figure(100, 100) |> add_image(stack, id = "s", x = 0, y = 0, w = 50, page = 2)
  expect_equal(unname(build_items(p2)$items$s$px), c(150, 75))
  expect_error(figure(100, 100) |> add_image(stack, id = "s", x = 0, y = 0, w = 50, page = 3),
               "2 pages")
})

test_that("float TIFFs give a clear error", {
  skip_if_not_installed("magick")
  f <- withr::local_tempfile(fileext = ".tif")
  magick::image_write(magick::image_read(array(runif(100), c(10, 10, 1))), f,
                      format = "tiff")
  ok <- tryCatch({
    magick::image_read(f)
    TRUE
  }, error = function(e) FALSE)
  skip_if(ok, "this ImageMagick build reads float TIFFs")
  expect_error(figure(50, 50) |> add_image(f, id = "f", x = 0, y = 0, w = 10),
               "floating-point")
})

test_that("tags take tag_colour or the tag style's colour", {
  skip_if_not_installed("magick")
  f <- make_png(100, 100)
  fig <- figure(50, 50, style = fig_style(tag = fig_tag_style(colour = "grey50"))) |>
    add_image(f, id = "a", x = 0, y = 0, w = 20, tag = TRUE, tag_colour = "white") |>
    add_image(f, id = "b", x = 25, y = 0, w = 20, tag = TRUE)
  g <- fig_grob(fig)
  expect_equal(grid::getGrob(g, "tag_a")$gp$col, "white")
  expect_equal(grid::getGrob(g, "tag_b")$gp$col, "grey50")
})

test_that("scale bars follow the drawn (contained or covered) image", {
  skip_if_not_installed("magick")
  f <- make_halves()  # 200 x 100 px
  fig <- figure(100, 100) |>
    add_image(f, id = "i", x = 0, y = 0, w = 40, h = 40, fit = "cover") |>
    add_scalebar(on = "i", id = "sb", length = 50, pixel_size = 1, label = FALSE)
  # cover keeps 100 px across 40 mm, so 50 px = 20 mm
  expect_equal(build_items(fig)$items$sb$bar_mm, 20)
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
