# Raster images (and PDFs rasterised with magick) placed at true size.
# Vector PDF/SVG import is planned for a later stage; it will be added as a
# new `kind` without changing add_image().

image_cache <- new.env(parent = emptyenv())

read_image <- function(path, density = 300) {
  rlang::check_installed("magick", "to place images")
  if (!file.exists(path)) {
    cli::cli_abort("Image file {.file {path}} does not exist.")
  }
  info <- file.info(path)
  key <- rlang::hash(list(normalizePath(path, winslash = "/"),
                          as.numeric(info$mtime), info$size, density))
  hit <- image_cache[[key]]
  if (!is.null(hit)) return(hit)
  img <- if (file_ext(path) == "pdf") {
    rlang::check_installed("pdftools", "to rasterise PDF images")
    magick::image_read_pdf(path, density = density)
  } else {
    magick::image_read(path)
  }
  img <- img[1]
  inf <- magick::image_info(img)
  res <- list(image = img, px_w = inf$width, px_h = inf$height,
              kind = if (file_ext(path) == "pdf") "pdf_raster" else "raster")
  assign(key, res, envir = image_cache)
  res
}

# Fill a missing w or h from the aspect ratio.
resolve_image_size <- function(el) {
  im <- read_image(el$path, el$density)
  asp <- im$px_h / im$px_w
  if (is.na(el$w_given)) el$w <- el$h_given / asp
  if (is.na(el$h_given)) el$h <- el$w_given * asp
  el$px <- c(w = im$px_w, h = im$px_h)
  el
}

build_image <- function(el) {
  el <- resolve_image_size(el)
  im <- read_image(el$path, el$density)
  dpi <- min(effective_dpi(im$px_w, el$w), effective_dpi(im$px_h, el$h))
  grob <- grid::rasterGrob(
    grDevices::as.raster(im$image), width = grid::unit(1, "npc"),
    height = grid::unit(1, "npc"), interpolate = el$interpolate
  )
  list(type = "image", id = el$id, box = el_box(el), grob = grob, dpi = dpi,
       px = el$px, kind = im$kind, source = el$path, warnings = character())
}
