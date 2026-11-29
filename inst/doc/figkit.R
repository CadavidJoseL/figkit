## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")
options(figkit.cache = FALSE)

## ----panels-------------------------------------------------------------------
library(ggplot2)
library(figkit)

dir <- file.path(tempdir(), "figkit-vignette")
dir.create(file.path(dir, "panels"), recursive = TRUE, showWarnings = FALSE)

p_scatter <- ggplot(iris, aes(Petal.Length, Petal.Width, colour = Species)) +
  geom_point() +
  labs(x = "Petal length (cm)", y = "Petal width (cm)") +
  theme_bw(base_size = 12)

p_box <- ggplot(iris, aes(Species, Sepal.Length, fill = Species)) +
  geom_boxplot(show.legend = FALSE) +
  scale_fill_brewer(palette = "Pastel1") +
  labs(x = NULL, y = "Sepal length (cm)") +
  theme_classic()

fig_save_panel(p_scatter, file.path(dir, "panels", "scatter.rds"), script = NA)
fig_save_panel(p_box, file.path(dir, "panels", "box.rds"), script = NA)

## ----style--------------------------------------------------------------------
my_style <- fig_style(
  "nature",
  family = "Arial", base_size = 7, small_size = 6, linewidth = 0.25,
  text_sizes = c(legend.title = 6),
  theme = theme_classic,
  colours = c(setosa = "grey40", versicolor = "#D55E00", virginica = "#0072B2")
)
my_style

## ----figure-------------------------------------------------------------------
fig <- figure(width = 183, height = 70, style = my_style) |>
  add_panel(file.path(dir, "panels", "scatter.rds"), id = "scatter",
            x = 2, y = 2, w = 80, h = 64, align = "row1") |>
  add_panel(file.path(dir, "panels", "box.rds"), id = "box",
            x = 86, y = 6, w = 72, h = 60, align = "row1") |>
  add_legend(from = "scatter", id = "legend", x = 161, y = 20) |>
  add_arrow(id = "arrow", x = 50, y = 12, xend = 40, yend = 20) |>
  add_text("Iris measurements", id = "title", x = 92, y = 68, size = 6,
           face = "italic")

## ----placeholder, eval = FALSE------------------------------------------------
# fig |> add_placeholder(id = "western", x = 2, y = 72, w = 80, h = 50,
#                        label = "western blot")

## ----check--------------------------------------------------------------------
fig_check(fig)
info <- fig_info(fig)[, c("id", "type", "x", "y", "w", "h", "tag")]
info[c("x", "y", "w", "h")] <- round(info[c("x", "y", "w", "h")], 1)
info

## ----export, out.width = "100%"-----------------------------------------------
png <- fig_export(fig, file.path(dir, "fig1.png"), dpi = 200)
knitr::include_graphics(png)

## ----eval = FALSE-------------------------------------------------------------
# fig_app("fig1.R")

## ----locate-------------------------------------------------------------------
script <- file.path(dir, "fig1.R")
writeLines(c(
  "fig <- figure(width = 183, height = 70, style = my_style) |>",
  "  add_panel('panels/scatter.rds', id = 'scatter', x = 2, y = 2, w = 100, h = 64) # a"
), script)
fig_patch(script, "scatter", x = 4, w = 95.5)
readLines(script)

## ----journals-----------------------------------------------------------------
fig_journals()[, c("journal", "single_mm", "double_mm", "min_font_pt", "status")]

