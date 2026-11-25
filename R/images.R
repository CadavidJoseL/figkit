# Raster images (and PDFs rasterised with magick) placed at true size.
# Vector PDF/SVG import is planned for a later stage; it will be added as a
# new `kind` without changing add_image().

image_cache <- new.env(parent = emptyenv())

# Read (and cache) one page of an image file, cropped. Returns the magick
# image and its pixel size after cropping.
read_image <- function(path, density = 300, page = 1, crop = NULL) {
  rlang::check_installed("magick", "to place images")
  if (!file.exists(path)) {
    cli::cli_abort("Image file {.file {path}} does not exist.")
  }
  info <- file.info(path)
  key <- rlang::hash(list(normalizePath(path, winslash = "/"),
                          as.numeric(info$mtime), info$size, density, page,
                          crop))
  hit <- image_cache[[key]]
  if (!is.null(hit)) return(hit)
  img <- tryCatch(
    if (file_ext(path) == "pdf") {
      rlang::check_installed("pdftools", "to rasterise PDF images")
      magick::image_read_pdf(path, density = density)
    } else {
      magick::image_read(path)
    },
    error = function(e) {
      if (grepl("UnsupportedBitsPerPixel|SampleFormat", conditionMessage(e))) {
        cli::cli_abort(c(
          "Cannot read {.file {path}}: 32-bit floating-point TIFFs are not supported.",
          "i" = "Save it as 8- or 16-bit (in Fiji: Image > Type > 16-bit), or as PNG."
        ), call = NULL)
      }
      cli::cli_abort("Cannot read image {.file {path}}.", parent = e, call = NULL)
    }
  )
  n <- length(img)
  if (page > n) {
    cli::cli_abort("{.file {path}} has {n} page{?s}; {.arg page} = {page} does not exist.",
                   call = NULL)
  }
  img <- img[page]
  inf <- magick::image_info(img)
  if (!is.null(crop)) {
    left <- crop[1]
    top <- crop[2]
    cw <- inf$width - crop[1] - crop[3]
    ch <- inf$height - crop[2] - crop[4]
    if (cw < 1 || ch < 1) {
      cli::cli_abort(
        "{.arg crop} removes the whole {inf$width} x {inf$height} px image {.file {path}}.",
        call = NULL
      )
    }
    img <- magick::image_crop(img, magick::geometry_area(cw, ch, left, top))
    img <- magick::image_repage(img)
    inf <- magick::image_info(img)
  }
  res <- list(image = img, px_w = inf$width, px_h = inf$height, pages = n,
              kind = if (file_ext(path) == "pdf") "pdf_raster" else "raster")
  assign(key, res, envir = image_cache)
  res
}

read_element_image <- function(el) {
  read_image(el$path, el$density, el$page %||% 1, el$crop)
}

# Fill a missing w or h from the aspect ratio (after cropping).
resolve_image_size <- function(el) {
  im <- read_element_image(el)
  asp <- im$px_h / im$px_w
  if (is.na(el$w_given)) el$w <- el$h_given / asp
  if (is.na(el$h_given)) el$h <- el$w_given * asp
  el$px <- c(w = im$px_w, h = im$px_h)
  el
}

# Where the image is drawn inside its box (x, y, w, h in mm) and which part
# of it (pixel window) is shown, for each fit mode. Only matters when both w
# and h were given; otherwise the box already has the image's aspect ratio.
image_placement <- function(box, px_w, px_h, fit, hjust, vjust) {
  win <- c(x = 0, y = 0, w = px_w, h = px_h)
  asp <- px_h / px_w
  box_asp <- box[["h"]] / box[["w"]]
  if (fit == "stretch" || abs(box_asp / asp - 1) < 1e-9) {
    return(list(draw = box, window = win))
  }
  if (fit == "contain") {
    if (box_asp > asp) {
      dw <- box[["w"]]
      dh <- dw * asp
    } else {
      dh <- box[["h"]]
      dw <- dh / asp
    }
    draw <- c(x = box[["x"]] + hjust * (box[["w"]] - dw),
              y = box[["y"]] + vjust * (box[["h"]] - dh), w = dw, h = dh)
    return(list(draw = draw, window = win))
  }
  # cover: fill the box, cropping the image on the overflowing axis
  if (box_asp > asp) {
    keep <- px_h / box_asp
    win[["x"]] <- hjust * (px_w - keep)
    win[["w"]] <- keep
  } else {
    keep <- px_w * box_asp
    win[["y"]] <- vjust * (px_h - keep)
    win[["h"]] <- keep
  }
  list(draw = box, window = win)
}

build_image <- function(el) {
  el <- resolve_image_size(el)
  im <- read_element_image(el)
  fit <- el$fit %||% "contain"
  pl <- image_placement(el_box(el), im$px_w, im$px_h, fit,
                        el$hjust %||% 0.5, el$vjust %||% 0.5)
  win <- round(pl$window)
  d <- pl$draw
  dpi <- min(effective_dpi(win[["w"]], d[["w"]]), effective_dpi(win[["h"]], d[["h"]]))
  distortion <- (d[["h"]] / d[["w"]]) / (win[["h"]] / win[["w"]]) - 1
  grob <- grid::rasterGrob(
    image_raster(el, im, win), width = grid::unit(1, "npc"),
    height = grid::unit(1, "npc"), interpolate = el$interpolate
  )
  list(type = "image", id = el$id, box = d, frame = el_box(el), grob = grob,
       dpi = dpi, px = c(w = win[["w"]], h = win[["h"]]), window = win, fit = fit,
       distortion = distortion, kind = im$kind, source = el$path,
       warnings = character())
}

# The shown pixel window of an image as an R raster, cached (converting a
# large image takes a noticeable fraction of a second, and the canvas app
# re-renders on every edit).
image_raster <- function(el, im, win) {
  info <- file.info(el$path)
  key <- rlang::hash(list("raster", normalizePath(el$path, winslash = "/"),
                          as.numeric(info$mtime), info$size, el$density,
                          el$page %||% 1, el$crop, unname(win)))
  hit <- image_cache[[key]]
  if (!is.null(hit)) return(hit)
  img <- im$image
  if (win[["w"]] < im$px_w || win[["h"]] < im$px_h) {
    img <- magick::image_repage(magick::image_crop(
      img, magick::geometry_area(win[["w"]], win[["h"]], win[["x"]], win[["y"]])
    ))
  }
  r <- grDevices::as.raster(img)
  assign(key, r, envir = image_cache)
  r
}
