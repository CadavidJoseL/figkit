# Make dummy microscopy images for testing figkit's image placement:
# an 8-bit RGB PNG and TIFF, a 16-bit greyscale TIFF, and a 2-page 16-bit
# TIFF stack (two "channels"). All are 1200 x 800 px.
#
# Run from the repository root:
#   Rscript scripts/make_test_images.R
#   Rscript scripts/test_images.R
# Output goes to scripts/output/images/ (git-ignored). Needs magick.

library(magick)

out <- file.path("scripts", "output", "images")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
set.seed(7)

# Blurry blobs ("nuclei") on a dark background, values in [0, 1].
blobs <- function(n, w = 1200, h = 800, r = c(10, 40)) {
  xx <- matrix(seq_len(w), h, w, byrow = TRUE)
  yy <- matrix(seq_len(h), h, w)
  m <- matrix(0, h, w)
  for (i in seq_len(n)) {
    cx <- runif(1, 1, w)
    cy <- runif(1, 1, h)
    s <- runif(1, r[1], r[2])
    m <- m + exp(-((xx - cx)^2 + (yy - cy)^2) / (2 * s^2))
  }
  m / max(m)
}

nuclei <- blobs(60)
spots <- blobs(150, r = c(3, 8))

# Merge: nuclei in blue, spots in magenta (an 8-bit RGB image)
rgb <- array(0, c(800, 1200, 3))
rgb[, , 1] <- spots
rgb[, , 2] <- 0.1 * nuclei
rgb[, , 3] <- pmin(1, nuclei + spots)
merge <- image_convert(image_read(rgb), depth = 8)
image_write(merge, file.path(out, "merge.png"), format = "png")
image_write(merge, file.path(out, "merge.tif"), format = "tiff",
            compression = "LZW")

# Single channel, 16-bit greyscale TIFF
grey16 <- function(m) {
  image_convert(image_read(array(m, c(dim(m), 1))), colorspace = "gray",
                depth = 16)
}
image_write(grey16(nuclei), file.path(out, "nuclei_16bit.tif"),
            format = "tiff", depth = 16)

# Two-channel stack: page 1 = nuclei, page 2 = spots
image_write(c(grey16(nuclei), grey16(spots)), file.path(out, "stack.tif"),
            format = "tiff", depth = 16)

print(image_info(image_read(file.path(out, "stack.tif"))))
message("Wrote ", paste(list.files(out), collapse = ", "))
