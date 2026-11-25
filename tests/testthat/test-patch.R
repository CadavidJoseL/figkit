script <- function(lines, env = parent.frame(), crlf = FALSE) {
  f <- withr::local_tempfile(fileext = ".R", .local_envir = env)
  txt <- paste0(paste(lines, collapse = if (crlf) "\r\n" else "\n"),
                if (crlf) "\r\n" else "\n")
  writeBin(charToRaw(enc2utf8(txt)), f)
  f
}

test_that("fig_patch() replaces only the given numbers", {
  f <- script(c(
    "# Figure 1",
    "fig <- figure(width = 183, height = 120) |>",
    "  add_panel(\"a.rds\", id = \"a\", x = 4,  y = 4, w = 85, h = 55) |> # keep",
    "  add_panel(\"b.rds\", id = \"b\", x = 94, y = 4, w = 85, h = 55)"
  ))
  before <- readLines(f)
  fig_patch(f, "a", x = 6.04, w = 80)
  after <- readLines(f)
  expect_equal(after[3],
               "  add_panel(\"a.rds\", id = \"a\", x = 6,  y = 4, w = 80, h = 55) |> # keep")
  expect_equal(after[-3], before[-3])
  fig_patch(f, "b", y = 10.25, h = 50)
  expect_match(readLines(f)[4], "y = 10.2, w = 85, h = 50)", fixed = TRUE)
})

test_that("unchanged values leave the file untouched", {
  f <- script(c("fig <- figure(10, 10) |> add_text('t', id = 't', x = 1, y = 2)"))
  m <- file.mtime(f)
  raw <- readBin(f, "raw", 1e4)
  fig_patch(f, "t", x = 1, y = 2)
  expect_identical(readBin(f, "raw", 1e4), raw)
})

test_that("missing arguments are inserted after the last geometry argument", {
  f <- script(c(
    "fig <- figure(100, 100) |>",
    "  add_image('img.png', id = 'img', x = 2, y = 3, w = 40, tag = TRUE)"
  ))
  fig_patch(f, "img", h = 30, w = 41)
  expect_equal(readLines(f)[2],
               "  add_image('img.png', id = 'img', x = 2, y = 3, w = 41, h = 30, tag = TRUE)")
})

test_that("multi-line calls, negative numbers and lines are handled", {
  f <- script(c(
    "fig <- figure(100, 100) |>",
    "  add_arrow(",
    "    id = 'arr',",
    "    x = -2, y = 5,",
    "    xend = 30, yend = 40",
    "  )"
  ))
  fig_patch(f, "arr", x = 1, xend = 31.5, yend = -3)
  l <- readLines(f)
  expect_equal(l[4], "    x = 1, y = 5,")
  expect_equal(l[5], "    xend = 31.5, yend = -3")
})

test_that("tabs, non-ASCII text and CRLF line endings survive", {
  mu <- intToUtf8(181)
  ete <- intToUtf8(c(233, 116, 233))
  f <- script(c(
    "fig <- figure(100, 100) |>",
    paste0("\tadd_text(\"", mu, "m ", ete, "\", id = \"t\", x = 10, y = 20) # ", mu)
  ), crlf = TRUE)
  fig_patch(f, "t", x = 12, y = 22.5)
  raw <- readBin(f, "raw", 1e4)
  txt <- rawToChar(raw)
  Encoding(txt) <- "UTF-8"
  expect_match(txt, "\r\n", fixed = TRUE)
  expect_true(endsWith(txt, paste0(
    "\tadd_text(\"", mu, "m ", ete, "\", id = \"t\", x = 12, y = 22.5) # ", mu, "\r\n"
  )))
})

test_that("non-literal or ambiguous geometry is refused", {
  f <- script(c(
    "w0 <- 40",
    "fig <- figure(100, 100) |> add_panel('a.rds', id = 'a', x = 1, y = 1, w = w0, h = 40)",
    "fig_small <- figure(50, 100) |> add_panel('a.rds', id = 'a', x = 1, y = 1, w = 20, h = 40)"
  ))
  expect_error(fig_patch(f, "a", x = 2), "2 calls")
  expect_error(fig_patch(f, "a", w = 30, object = "fig"), "not a literal")
  fig_patch(f, "a", w = 30, object = "fig_small")
  expect_match(readLines(f)[3], "w = 30", fixed = TRUE)
  fig_patch(f, "a", x = 3, object = "fig")
  expect_match(readLines(f)[2], "x = 3, y = 1, w = w0", fixed = TRUE)
  expect_error(fig_patch(f, "nope", x = 1), "No")
  expect_error(fig_patch(f, "a", x = "1", object = "fig"), "single number")
})

test_that("fig_locate(object =) only looks inside that object's assignments", {
  f <- script(c(
    "fig <- figure(100, 100) |> add_panel('a.rds', id = 'a', x = 1, y = 1, w = 2, h = 2)",
    "fig = fig |> add_text('t', id = 't', x = 5, y = 5)",
    "figure(100, 100) |> add_text('t', id = 'u', x = 5, y = 5) -> other",
    "add_text(fig, 'z', id = 'loose', x = 1, y = 1)"
  ))
  expect_setequal(unique(fig_locate(f, object = "fig")$id), c("a", "t"))
  expect_equal(unique(fig_locate(f, object = "other")$id), "u")
  expect_setequal(unique(fig_locate(f)$id), c("a", "t", "u", "loose"))
})

test_that("format_mm() writes plain short numbers", {
  expect_equal(figkit:::format_mm(12), "12")
  expect_equal(figkit:::format_mm(12.04), "12")
  expect_equal(figkit:::format_mm(12.06), "12.1")
  expect_equal(figkit:::format_mm(-0.01), "0")
  expect_equal(figkit:::format_mm(1234.5), "1234.5")
})
