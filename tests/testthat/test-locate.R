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
