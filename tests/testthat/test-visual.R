test_that("figure layout renders consistently", {
  skip_on_cran()
  skip_if_not_installed("vdiffr")
  df <- data.frame(x = 1:10, y = (1:10)^1.5, g = rep(c("WT", "KO"), 5))
  p1 <- ggplot(df, aes(x, y, colour = g)) + geom_line()
  p2 <- ggplot(df, aes(g, y, fill = g)) + geom_col()
  st <- fig_style(family = "sans", colours = c(WT = "grey40", KO = "#D55E00"))
  fig <- figure(160, 60, style = st) |>
    add_panel(p1, id = "line", x = 2, y = 2, w = 78, h = 56, align = "r") |>
    add_panel(p2, id = "bar", x = 82, y = 6, w = 76, h = 52, align = "r") |>
    add_text("Treated", x = 80, y = 59, id = "lab", size = 7)
  vdiffr::expect_doppelganger("two-panel figure", fig_grob(fig))
})
