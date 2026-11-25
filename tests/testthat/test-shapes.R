test_that("line, arrow and rect have true mm stroke widths", {
  skip_if_not_installed("xml2")
  f <- withr::local_tempfile(fileext = ".svg")
  fig <- figure(60, 40, background = NA) |>
    add_line(id = "l", x = 5, y = 5, xend = 55, yend = 5, linewidth = 0.5) |>
    add_rect(id = "r", x = 5, y = 10, w = 20, h = 10, linewidth = 1) |>
    add_arrow(id = "a", x = 30, y = 30, xend = 50, yend = 35)
  fig_export(fig, f)
  w <- round(svg_stroke_widths(f), 2)
  # 0.5 mm = 1.42 pt, 1 mm = 2.83 pt, style default 0.25 mm = 0.71 pt
  expect_true(all(c(0.71, 1.42, 2.83) %in% w))
})

test_that("shape geometry is placed from the top-left in mm", {
  skip_if_not_installed("xml2")
  f <- withr::local_tempfile(fileext = ".svg")
  fig <- figure(60, 40, background = NA) |>
    add_line(id = "l", x = 10, y = 5, xend = 50, yend = 30)
  fig_export(fig, f)
  doc <- xml2::read_xml(f)
  xml2::xml_ns_strip(doc)
  ln <- xml2::xml_find_first(doc, "//line")
  got <- as.numeric(vapply(c("x1", "y1", "x2", "y2"),
                           function(a) xml2::xml_attr(ln, a), ""))
  # svglite coordinates are pt from the top-left
  expect_equal(got, figkit:::mm_to_pt(c(10, 5, 50, 30)), tolerance = 0.01)
})

test_that("shapes have boxes for fig_info and bounds checks", {
  fig <- figure(60, 40) |>
    add_line(id = "l", x = 50, y = 30, xend = 10, yend = 5) |>
    add_rect(id = "r", x = 50, y = 30, w = 20, h = 20)
  info <- fig_info(fig)
  expect_equal(unlist(info[info$id == "l", c("x", "y", "w", "h")]),
               c(x = 10, y = 5, w = 40, h = 25))
  chk <- fig_check(fig)
  expect_true(any(chk$check == "bounds" & chk$id == "r"))
  expect_false(any(chk$check == "overlap"))
})

test_that("shape arguments are validated", {
  expect_error(
    figure(10, 10) |> add_line(id = "l", x = 1, y = 1, xend = "a", yend = 1),
    "xend"
  )
  expect_error(
    figure(10, 10) |>
      add_arrow(id = "a", x = 1, y = 1, xend = 2, yend = 2, ends = "middle"),
    "ends"
  )
  expect_error(figure(10, 10) |> add_rect(id = "r", x = 1, y = 1, w = 2), "h")
})

test_that("scale bar length follows the image's pixel size", {
  skip_if_not_installed("magick")
  img <- make_png(1000, 500)
  fig <- figure(120, 80) |>
    add_image(img, id = "img", x = 10, y = 10, w = 100) |>
    add_scalebar(on = "img", id = "sb", length = 50, pixel_size = 0.5,
                 corner = "bottomright", inset = 3)
  it <- build_items(fig)$items
  # 50 um / 0.5 um per px = 100 px; 1000 px over 100 mm, so 10 mm
  expect_equal(it$sb$bar_mm, 10)
  b <- it$sb$box
  expect_equal(b[["x"]] + b[["w"]], 10 + 100 - 3)
  expect_equal(b[["y"]] + b[["h"]], 10 + 50 - 3)
  # resizing the image rescales the bar
  fig2 <- figure(120, 80) |>
    add_image(img, id = "img", x = 10, y = 10, w = 50) |>
    add_scalebar(on = "img", id = "sb", length = 50, pixel_size = 0.5,
                 corner = "topleft", label = FALSE)
  it2 <- build_items(fig2)$items$sb
  expect_equal(it2$bar_mm, 5)
  expect_equal(unname(it2$box[c("x", "y")]), c(12, 12))
  expect_equal(it2$box[["h"]], 0.8)
})

test_that("scale bars warn when too long and need an image", {
  skip_if_not_installed("magick")
  img <- make_png(100, 100)
  fig <- figure(60, 60) |>
    add_image(img, id = "img", x = 0, y = 0, w = 20) |>
    add_scalebar(on = "img", id = "sb", length = 200, pixel_size = 1)
  expect_true(any(fig_check(fig)$check == "render"))
  bad <- figure(60, 60) |>
    add_text("x", id = "t", x = 1, y = 1) |>
    add_scalebar(on = "t", id = "sb", length = 1, pixel_size = 1)
  expect_error(build_items(bad), "not an image id")
  expect_error(
    figure(60, 60) |>
      add_scalebar(on = "img", id = "sb", length = -1, pixel_size = 1),
    "positive"
  )
})
