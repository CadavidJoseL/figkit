# Single source of truth for physical unit conversions. Never write `.pt` or
# 25.4 inline elsewhere in the package.
#
# Conventions:
# * "pt" means a typographic (PostScript / big) point, 1/72 inch. This is the
#   unit R devices use for `fontsize`, and the unit journals mean.
# * R's `lwd = 1` is 1/96 inch on all devices used here.
# * ggplot2 converts `linewidth` with `lwd = linewidth * .pt`, which treats
#   lwd as 1/72.27 inch. So a ggplot linewidth of 0.25 draws a 0.188 mm line.
#   figkit's `linewidth` arguments are *true* mm and get converted here.

mm_per_in <- 25.4
pt_per_in <- 72
lwd_per_in <- 96

mm_to_in <- function(mm) mm / mm_per_in
in_to_mm <- function(inch) inch * mm_per_in
mm_to_pt <- function(mm) mm / mm_per_in * pt_per_in
pt_to_mm <- function(pt) pt / pt_per_in * mm_per_in

# A true stroke width in mm -> ggplot2 `linewidth` value.
mm_to_gg_linewidth <- function(mm) mm * (lwd_per_in / mm_per_in) / ggplot2::.pt
# ggplot2 `linewidth` value -> true stroke width in mm.
gg_linewidth_to_mm <- function(lw) lw * ggplot2::.pt / (lwd_per_in / mm_per_in)

# Font size in pt -> ggplot2 geom `size` (for geom_text and friends).
pt_to_gg_size <- function(pt) pt / ggplot2::.pt
gg_size_to_pt <- function(size) size * ggplot2::.pt

# Effective resolution of `px` pixels spread over `mm` millimetres.
effective_dpi <- function(px, mm) px / mm_to_in(mm)

mm <- function(x) grid::unit(x, "mm")

# A true stroke width in mm -> grid `lwd` (1/96 inch).
mm_to_lwd <- function(mm) mm / mm_per_in * lwd_per_in
