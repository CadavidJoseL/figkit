# Assemble the random-data test panels with figkit and export them.
# Run make_test_panels.R first (from the repository root).

library(ggplot2)
library(figkit)  # or devtools::load_all()

panels <- file.path("scripts", "output", "panels")
out <- file.path("scripts", "output")
genotype_colours <- c(WT = "grey40", KO = "#D55E00", Rescue = "#0072B2")

# 1. Panel-specific look: each panel keeps its own theme (the scatter is
#    theme_bw, the line plot theme_classic); only fonts, line widths and
#    colours are made consistent.
style_own <- fig_style("nature", colours = genotype_colours)

fig_own <- figure(width = 183, height = 70, style = style_own) |>
  add_panel(file.path(panels, "scatter.rds"), id = "scatter", x = 2,  y = 2, w = 88, h = 64, align = "row1") |>
  add_panel(file.path(panels, "line.rds"),    id = "line",    x = 93, y = 2, w = 88, h = 64, align = "row1")

# 2. Uniform look: one theme for every panel, a single shared legend, slightly
#    larger axis titles, and an annotation arrow.
style <- fig_style(
  "nature",
  theme = theme_classic,
  text_sizes = c(axis.title = 7, axis.text = 6, legend.title = 7),
  colours = genotype_colours
)

fig <- figure(width = 183, height = 70, style = style) |>
  add_panel(file.path(panels, "scatter.rds"), id = "scatter", x = 2,  y = 2, w = 80, h = 64, align = "row1") |>
  add_panel(file.path(panels, "line.rds"),    id = "line",    x = 85, y = 2, w = 80, h = 64, align = "row1") |>
  add_legend(from = "line", id = "legend", x = 167, y = 8, hide = TRUE) |>
  add_arrow(id = "ko_arrow", x = 140, y = 8, xend = 152, yend = 16, colour = "#D55E00") |>
  add_text("KO diverges", id = "ko_label", x = 139, y = 8, size = 6, hjust = 1, colour = "#D55E00")

print(fig_check(fig, script = file.path("scripts", "test_figure.R")))
print(fig_info(fig)[, c("id", "type", "x", "y", "w", "h", "tag")])

# 3. Single-column variant of the uniform figure: panels are redrawn at the
#    new size (fonts stay 7/6 pt, lines 0.25 mm) and the shared legend runs
#    horizontally underneath.
fig_small <- figure(width = 89, height = 125, style = style) |>
  add_panel(file.path(panels, "scatter.rds"), id = "scatter", x = 1, y = 2,  w = 87, h = 57, align_col = "c1") |>
  add_panel(file.path(panels, "line.rds"),    id = "line",    x = 1, y = 61, w = 87, h = 57, align_col = "c1") |>
  add_legend(from = "line", id = "legend", x = 1, y = 119, w = 87, hjust = 0.5, direction = "horizontal", hide = TRUE)

for (ext in c("png", "pdf", "svg")) {
  fig_export(fig_own, file.path(out, paste0("test_figure_own_theme.", ext)))
  fig_export(fig, file.path(out, paste0("test_figure.", ext)))
  fig_export(fig_small, file.path(out, paste0("test_figure_single.", ext)))
}
message("Exported to ", normalizePath(out))
