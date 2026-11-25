# Make test panels from random data: one scatter plot and one line plot,
# saved as .rds files (with provenance) for figkit to assemble.
#
# Run from the repository root:
#   Rscript scripts/make_test_panels.R
#   Rscript scripts/test_figure.R
# Output goes to scripts/output/ (git-ignored).

library(ggplot2)
library(figkit)  # or devtools::load_all() during development

out <- file.path("scripts", "output", "panels")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
set.seed(42)

groups <- c("WT", "KO", "Rescue")

# Scatter: two correlated measurements per cell, three genotypes
n <- 150
scatter_df <- data.frame(
  genotype = factor(rep(groups, each = n / 3), levels = groups),
  expression = rnorm(n)
)
shift <- c(WT = 0, KO = 1.2, Rescue = 0.4)[as.character(scatter_df$genotype)]
scatter_df$expression <- scatter_df$expression + shift
scatter_df$response <- 0.8 * scatter_df$expression + rnorm(n, sd = 0.6)

p_scatter <- ggplot(scatter_df, aes(expression, response, colour = genotype)) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE) +
  labs(x = "Expression (a.u.)", y = "Response (a.u.)", colour = "Genotype") +
  theme_bw(base_size = 11)   # big fonts on purpose: figkit restyles them
fig_save_panel(p_scatter, file.path(out, "scatter.rds"))

# Line: a random-walk time course, mean +/- SE per genotype
t <- 0:24
line_df <- do.call(rbind, lapply(groups, function(g) {
  reps <- replicate(5, cumsum(rnorm(length(t), mean = c(WT = 0.1, KO = 0.4, Rescue = 0.2)[[g]])))
  data.frame(genotype = g, time = t, mean = rowMeans(reps),
             se = apply(reps, 1, sd) / sqrt(ncol(reps)))
}))
line_df$genotype <- factor(line_df$genotype, levels = groups)

p_line <- ggplot(line_df, aes(time, mean, colour = genotype, fill = genotype)) +
  geom_ribbon(aes(ymin = mean - se, ymax = mean + se), alpha = 0.2, colour = NA) +
  geom_line() +
  scale_colour_brewer(palette = "Dark2", name = "Genotype") +  # figkit swaps only values
  scale_fill_brewer(palette = "Dark2", name = "Genotype") +
  labs(x = "Time (h)", y = "Signal (a.u.)") +
  theme_classic()
fig_save_panel(p_line, file.path(out, "line.rds"))

message("Wrote ", paste(list.files(out, full.names = TRUE), collapse = ", "))
