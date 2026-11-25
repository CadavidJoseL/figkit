map <- c(WT = "grey40", KO = "#D55E00", Rescue = "#0072B2")

level_colours <- function(p, aes = "colour") {
  b <- ggplot_build(p)
  sc <- b$plot$scales$get_scales(aes)
  lv <- sc$get_limits()
  stats::setNames(as.character(sc$map(lv)), lv)
}

test_that("colour map applies to default discrete scales", {
  p <- ggplot(toy_data(), aes(x, y, colour = g)) + geom_point()
  res <- figkit:::apply_colour_map(p, map)
  expect_equal(level_colours(res$plot)[names(map)], map)
  expect_true(all(res$record$mapped))
})

test_that("existing scales keep name, labels, breaks and limits", {
  p <- ggplot(toy_data(), aes(g, y, fill = g)) + geom_col() +
    scale_fill_brewer(
      name = "Genotype", breaks = c("WT", "KO"),
      labels = c(KO = "knockout", WT = "wild"), palette = "Set1"
    )
  res <- figkit:::apply_colour_map(p, map)
  sc <- ggplot_build(res$plot)$plot$scales$get_scales("fill")
  expect_equal(sc$name, "Genotype")
  expect_equal(sc$get_breaks(), c("WT", "KO"), ignore_attr = TRUE)
  expect_equal(unname(sc$get_labels()), c("wild", "knockout"), ignore_attr = TRUE)
  expect_equal(level_colours(res$plot, "fill")[names(map)], map)
  # the user's own scale object keeps its palette
  expect_equal(level_colours(p, "fill")[["KO"]], "#E41A1C")
})

test_that("continuous (including diverging) scales are never replaced", {
  df <- data.frame(x = 1:3, y = 1:3, z = c(-1, 0, 1))
  p <- ggplot(df, aes(x, y, colour = z)) + geom_point() +
    scale_colour_gradient2(low = "blue", mid = "white", high = "red")
  res <- figkit:::apply_colour_map(p, c(WT = "black"))
  expect_identical(ggplot_build(res$plot)$data[[1]]$colour,
                   ggplot_build(p)$data[[1]]$colour)
  expect_equal(nrow(res$record), 0)
})

test_that("unmapped levels get non-clashing fallbacks and are recorded", {
  df <- data.frame(x = 1:3, y = 1:3, g = c("WT", "KO", "Other"))
  p <- ggplot(df, aes(x, y, colour = g)) + geom_point() +
    scale_colour_manual(values = c(WT = "red", KO = "blue", Other = "#D55E00"))
  res <- figkit:::apply_colour_map(p, c(WT = "grey40", KO = "#D55E00"))
  cols <- level_colours(res$plot)
  expect_equal(unname(cols[c("WT", "KO")]), c("grey40", "#D55E00"))
  expect_false(toupper(cols[["Other"]]) %in% c("GREY40", "#D55E00"))
  expect_false(res$record$mapped[res$record$level == "Other"])
})

test_that("colours = 'keep' opts a panel out", {
  p <- ggplot(toy_data(), aes(x, y, colour = g)) + geom_point()
  fig <- figure(100, 50, style = fig_style(colours = map)) |>
    add_panel(p, id = "a", x = 0, y = 0, w = 50, h = 50) |>
    add_panel(p, id = "b", x = 50, y = 0, w = 50, h = 50, colours = "keep")
  it <- build_items(fig)$items
  expect_true(all(it$a$record$mapped))
  expect_false(any(it$b$record$mapped))
  chk <- fig_check(fig)
  expect_true("colour_consistency" %in% chk$check)
})
