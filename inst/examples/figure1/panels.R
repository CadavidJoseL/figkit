# Panel script: the "analysis" side. It makes ggplot panels from built-in
# datasets and saves them as .rds files with provenance. figkit only
# assembles them (see fig1.R).
#
# Run from this directory:  Rscript panels.R

library(ggplot2)
library(figkit)
if (requireNamespace("pheatmap", quietly = TRUE)) library(pheatmap)

dir.create("panels", showWarnings = FALSE)
dir.create("images", showWarnings = FALSE)

# a: scatter of iris petals, coloured by species
p_scatter <- ggplot(iris, aes(Petal.Length, Petal.Width, colour = Species)) +
  geom_point(alpha = 0.8) +
  labs(x = "Petal length (cm)", y = "Petal width (cm)") +
  theme_classic()
fig_save_panel(p_scatter, "panels/scatter.rds")

# b: sepal length distribution; the user picked their own fill scale, and
# figkit swaps only its colours (keeping the legend title)
p_box <- ggplot(iris, aes(Species, Sepal.Length, fill = Species)) +
  geom_boxplot(outlier.size = 0.5, show.legend = FALSE) +
  scale_fill_brewer(palette = "Pastel1") +
  labs(x = NULL, y = "Sepal length (cm)") +
  theme_classic()
fig_save_panel(p_box, "panels/box.rds")

# c: a time series with a diverging continuous colour scale, which figkit
# never replaces
aq <- airquality[!is.na(airquality$Ozone), ]
aq$Day <- seq_len(nrow(aq))
p_line <- ggplot(aq, aes(Day, Ozone)) +
  geom_line(colour = "grey60") +
  geom_point(aes(colour = Temp - mean(Temp)), size = 0.8) +
  scale_colour_gradient2(name = "Temp\nanomaly", low = "#2166AC",
                         mid = "grey90", high = "#B2182B") +
  labs(x = "Day", y = "Ozone (ppb)") +
  theme_classic()
fig_save_panel(p_line, "panels/ozone.rds")

# d: iris trait correlation heatmap — a pheatmap object (non-ggplot).
# figkit converts it via ggplotify::as.ggplot() at render time, so plain
# saveRDS() is enough; fig_save_panel() is only needed for ggplots.
if (requireNamespace("pheatmap", quietly = TRUE)) {
  cm <- cor(iris[, 1:4])
  colnames(cm) <- rownames(cm) <- c("PL", "PW", "SL", "SW")
  grDevices::pdf(NULL)
  ph <- pheatmap::pheatmap(cm, display_numbers = TRUE, number_format = "%.2f",
                           color = hcl.colors(50, "RdBu", rev = TRUE),
                           breaks = seq(-1, 1, length.out = 51),
                           treeheight_row = 8, treeheight_col = 8,
                           fontsize = 7, silent = TRUE)
  grDevices::dev.off()
  saveRDS(ph, "panels/heatmap.rds")
}

# e: a raster image (stand-in for a micrograph), 900 x 600 px
ragg::agg_png("images/volcano.png", width = 900, height = 600, units = "px")
par(mar = c(0, 0, 0, 0))
image(datasets::volcano, col = hcl.colors(100, "Inferno"), axes = FALSE)
invisible(dev.off())
