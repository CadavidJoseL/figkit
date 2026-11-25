test_that("fig_locate() maps ids to literal argument positions", {
  f <- withr::local_tempfile(fileext = ".R")
  writeLines(c(
    "fig <- figure(width = 183, height = 120) |>",
    "  # a comment",
    "  add_panel(\"panels/volcano.rds\", id = \"volcano\", x = 4,  y = 4, w = 85, h = 55) |>",
    "  add_image(\"img.tif\", id = \"cells\", x = -2, y = 64, w = 60) |>",
    "  add_text(\"Treated\", x = 30 * 2, y = 112, id = 'lab')"
  ), f)
  loc <- fig_locate(f)
  v <- loc[loc$id == "volcano", ]
  expect_equal(v$arg, c("id", "x", "y", "w", "h"))
  expect_equal(v$value[v$arg == "w"], "85")
  expect_equal(v$line1[v$arg == "w"], 3)
  line <- readLines(f)[3]
  expect_equal(substr(line, v$col1[v$arg == "w"], v$col2[v$arg == "w"]), "85")
  expect_true(loc$literal[loc$id == "cells" & loc$arg == "x"])
  expect_false("h" %in% loc$arg[loc$id == "cells"])
  expect_false(loc$literal[loc$id == "lab" & loc$arg == "x"])
})

test_that("fig_locate() finds legend and shape geometry, including xend/yend", {
  f <- withr::local_tempfile(fileext = ".R")
  writeLines(c(
    "fig <- fig |>",
    "  add_legend(from = 'b', id = 'leg', x = 160, y = 20) |>",
    "  add_arrow(id = 'arr', x = 1, y = 2, xend = 30, yend = 40) |>",
    "  add_rect(id = 'box', x = 5, y = 6, w = 7, h = 8)"
  ), f)
  loc <- fig_locate(f)
  expect_equal(loc$arg[loc$id == "arr"], c("id", "x", "y", "xend", "yend"))
  expect_equal(loc$value[loc$id == "arr" & loc$arg == "yend"], "40")
  expect_equal(loc$fun[loc$id == "leg"][1], "add_legend")
  expect_equal(nrow(loc[loc$id == "box", ]), 5)
})
