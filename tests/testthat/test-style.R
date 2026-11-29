render_svg <- function(p, w, h, style) {
  f <- tempfile(fileext = ".svg")
  on.exit(unlink(f))
  fig <- figure(w + 2, h + 2, style = style) |>
    add_panel(p, id = "p", x = 1, y = 1, w = w, h = h, tag = FALSE)
  fig_export(fig, f)
  svg_sizes(f)
}

test_that("fonts stay 7/6 pt and lines stay 0.25 mm when a panel is resized", {
  skip_if_not_installed("xml2")
  df <- data.frame(x = 1:5, y = c(1, 3, 2, 5, 4))
  p <- ggplot(df, aes(x, y)) + geom_line() +
    labs(x = "XTITLE", y = "YTITLE") + theme_classic(base_size = 11) +
    theme(axis.text = element_text(size = 13))
  st <- fig_style(family = "Arial", base_size = 7, small_size = 6, linewidth = 0.25)
  big <- render_svg(p, 120, 80, st)
  small <- render_svg(p, 40, 30, st)
  for (s in list(big, small)) {
    expect_equal(unname(s$font[c("XTITLE", "YTITLE")]), c(7, 7))
    ticks <- s$font[!names(s$font) %in% c("XTITLE", "YTITLE")]
    expect_gt(length(ticks), 0)
    expect_true(all(abs(ticks - 6) < 0.01))
    # 0.25 mm = 0.7087 pt; svglite rounds to 2 decimals
    expect_gt(length(s$line_stroke), 0)
    expect_true(all(abs(s$line_stroke - 0.71) < 0.006))
  }
})

test_that("priority = 'panel' keeps the panel's explicit sizes", {
  skip_if_not_installed("xml2")
  p <- ggplot(data.frame(x = 1, y = 1), aes(x, y)) + geom_point() +
    labs(x = "XTITLE") + theme(axis.title.x = element_text(size = 10))
  s <- render_svg(p, 60, 40, fig_style(priority = "panel"))
  expect_equal(unname(s$font["XTITLE"]), 10)
  s <- render_svg(p, 60, 40, fig_style(priority = "style"))
  expect_equal(unname(s$font["XTITLE"]), 7)
})

test_that("blank theme elements are not revived", {
  p <- ggplot(toy_data(), aes(x, y)) + geom_point() +
    theme(axis.text.x = element_blank())
  p2 <- figkit:::apply_style(p, fig_style())
  th <- ggplot2::complete_theme(p2@theme)
  expect_true(inherits(th$axis.text.x, "element_blank"))
})

test_that("blank root elements (theme_void, as used by ggplotify) stay blank", {
  p <- ggplot(toy_data(), aes(x, y)) + geom_point() + theme_void()
  for (priority in c("style", "panel")) {
    p2 <- figkit:::apply_style(p, fig_style(), priority = priority)
    th <- ggplot2::complete_theme(p2@theme)
    expect_true(inherits(th$line, "element_blank"))
    expect_true(inherits(ggplot2::calc_element("panel.grid.major", th),
                         "element_blank"))
  }
  # the text root is not blank in theme_void(), so the style still sets it
  p2 <- figkit:::apply_style(p, fig_style(family = "Arial"))
  expect_identical(ggplot2::complete_theme(p2@theme)$text@family, "Arial")
})

test_that("geom defaults come from the theme and global defaults are untouched", {
  before <- ggplot2::GeomText$default_aes
  df <- data.frame(x = 1:2, y = 1:2, l = "a")
  p <- ggplot(df, aes(x, y, label = l)) + geom_text() + geom_line()
  b <- ggplot_build(figkit:::apply_style(p, fig_style(small_size = 6, geom_linewidth = 0.5)))
  expect_equal(b$data[[1]]$size[1], 6 / .pt)
  expect_equal(figkit:::gg_linewidth_to_mm(b$data[[2]]$linewidth[1]), 0.5)
  expect_identical(ggplot2::GeomText$default_aes, before)
})

test_that("global_geoms are restored after building", {
  before <- ggplot2::GeomLine$default_aes
  st <- fig_style(global_geoms = list(ggplot2::GeomLine), geom_linewidth = 1)
  got <- figkit:::with_global_geoms(st, ggplot2::GeomLine$default_aes$linewidth)
  expect_equal(figkit:::gg_linewidth_to_mm(got), 1)
  expect_identical(ggplot2::GeomLine$default_aes, before)
})

test_that("fig_style() uses journal defaults and validates", {
  st <- fig_style("nature")
  expect_equal(st$family, "Arial")
  expect_equal(st$tag$type, "a")
  expect_equal(st$tag$size, 8)
  expect_error(fig_style(colours = c("red")), "named")
  expect_error(fig_style(palettes = list(foo = "x")), "Palette names")
  expect_snapshot(print(fig_style("nature", colours = c(WT = "grey40"))))
})

test_that("theme palettes apply only to default scales", {
  pal <- c("#111111", "#222222", "#333333")
  st <- fig_style(palettes = list(colour.discrete = pal))
  p <- ggplot(toy_data(), aes(x, y, colour = g)) + geom_point()
  b <- ggplot_build(figkit:::apply_style(p, st))
  expect_setequal(unique(b$data[[1]]$colour), pal)
  p2 <- p + scale_colour_manual(values = c(WT = "red", KO = "blue", Rescue = "green"))
  b2 <- ggplot_build(figkit:::apply_style(p2, st))
  expect_setequal(unique(b2$data[[1]]$colour), c("red", "blue", "green"))
})

test_that("text_sizes sets single elements; the most specific name wins", {
  skip_if_not_installed("xml2")
  p <- ggplot(toy_data(), aes(x, y, colour = g)) + geom_point() +
    labs(x = "XTITLE", y = "YTITLE", colour = "LEGTITLE") + theme_bw(12)
  st <- fig_style(base_size = 7, small_size = 6,
                  text_sizes = c(axis.title = 8, axis.title.y = 5,
                                 legend.title = 6.5, legend.text = 5.5))
  s <- render_svg(p, 80, 50, st)
  expect_equal(unname(s$font["XTITLE"]), 8)
  expect_equal(unname(s$font["YTITLE"]), 5)
  expect_equal(unname(s$font["LEGTITLE"]), 6.5)
  expect_equal(unname(s$font[c("WT", "KO", "Rescue")]), rep(5.5, 3))
})

test_that("text_sizes is validated", {
  expect_error(fig_style(text_sizes = c(axis.titel = 7)), "Unknown theme element")
  expect_error(fig_style(text_sizes = c(7)), "named vector")
  expect_no_error(fig_style(text_sizes = c(geom = 5)))
})

test_that("text_sizes['geom'] sets the default geom_text size", {
  df <- data.frame(x = 1, y = 1, l = "a")
  p <- ggplot(df, aes(x, y, label = l)) + geom_text()
  b <- ggplot_build(figkit:::apply_style(p, fig_style(text_sizes = c(geom = 5))))
  expect_equal(b$data[[1]]$size, 5 / .pt)
})

test_that("a complete style theme replaces each panel's look but keeps layout", {
  p <- ggplot(toy_data(), aes(x, y, colour = g)) + geom_point() + theme_bw() +
    theme(legend.position = "bottom")
  st <- fig_style(theme = theme_classic)
  th <- ggplot2::complete_theme(figkit:::apply_style(p, st)@theme)
  # theme_bw has a panel border and grid lines; theme_classic has neither
  expect_true(inherits(th$panel.border, "element_blank"))
  expect_true(inherits(calc_element("panel.grid.major", th), "element_blank"))
  expect_false(inherits(th$axis.line, "element_blank"))
  expect_equal(th$legend.position, "bottom")
  # theme = "own" keeps the panel's look
  own <- figkit:::apply_style(p, st, theme = "own")
  expect_false(inherits(ggplot2::complete_theme(own@theme)$panel.border,
                        "element_blank"))
  # the user's plot is untouched
  expect_false(inherits(ggplot2::complete_theme(p@theme)$panel.border,
                        "element_blank"))
})

test_that("a partial style theme is added to each panel's theme", {
  p <- ggplot(toy_data(), aes(x, y)) + geom_point() + theme_bw()
  st <- fig_style(theme = theme(panel.grid = element_blank()))
  th <- ggplot2::complete_theme(figkit:::apply_style(p, st)@theme)
  expect_true(inherits(calc_element("panel.grid.major", th), "element_blank"))
  expect_false(inherits(th$panel.border, "element_blank"))
  expect_error(fig_style(theme = "classic"), "ggplot2 theme")
})

test_that("the style theme is part of the cache key", {
  expect_false(identical(
    figkit:::style_key(fig_style()),
    figkit:::style_key(fig_style(theme = theme_classic()))
  ))
  expect_identical(
    figkit:::style_key(fig_style(theme = theme_classic())),
    figkit:::style_key(fig_style(theme = theme_classic()))
  )
})
