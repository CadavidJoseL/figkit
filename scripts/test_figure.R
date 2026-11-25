# Assemble the random-data test panels with figkit and export them.
# Run make_test_panels.R first (from the repository root).

library(figkit)  # or devtools::load_all()

panels <- file.path("scripts", "output", "panels")
out <- file.path("scripts", "output")

style <- fig_style(
  "nature",
  colours = c(WT = "grey40", KO = "#D55E00", Rescue = "#0072B2")
)

# Nature double column (183 mm). The two panels share an alignment group, so
# their plot areas line up even though their legends/labels differ.
fig <- figure(width = 183, height = 70, style = style) |>
  add_panel(file.path(panels, "scatter.rds"), id = "scatter", x = 2,  y = 2, w = 88, h = 64, align = "row1") |>
  add_panel(file.path(panels, "line.rds"),    id = "line",    x = 93, y = 2, w = 88, h = 64, align = "row1")

print(fig_check(fig, script = file.path("scripts", "test_figure.R")))
print(fig_info(fig)[, c("id", "x", "y", "w", "h", "tag")])

# Same figure, single-column variant: the panels are redrawn at the new size;
# fonts stay 7/6 pt and lines 0.25 mm.
fig_small <- figure(width = 89, height = 120, style = style) |>
  add_panel(file.path(panels, "scatter.rds"), id = "scatter", x = 1, y = 2,  w = 87, h = 57, align_col = "c1") |>
  add_panel(file.path(panels, "line.rds"),    id = "line",    x = 1, y = 61, w = 87, h = 57, align_col = "c1")

for (ext in c("png", "pdf", "svg")) {
  fig_export(fig, file.path(out, paste0("test_figure.", ext)))
  fig_export(fig_small, file.path(out, paste0("test_figure_single.", ext)))
}
message("Exported to ", normalizePath(out))
