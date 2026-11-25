library(ggplot2)

toy_data <- function(n = 30, seed = 1) {
  withr::with_seed(seed, data.frame(
    x = stats::rnorm(n), y = stats::rnorm(n),
    g = rep(c("WT", "KO", "Rescue"), length.out = n)
  ))
}

# Parse an svglite file into font sizes and line stroke widths (both in pt).
svg_sizes <- function(file) {
  doc <- xml2::read_xml(file)
  xml2::xml_ns_strip(doc)
  num <- function(s, prop) {
    m <- regmatches(s, regexpr(paste0(prop, ": *[0-9.]+"), s))
    as.numeric(sub(".*: *", "", m))
  }
  text <- xml2::xml_find_all(doc, "//text")
  lines <- xml2::xml_find_all(doc, "//line | //polyline")
  list(
    font = stats::setNames(num(xml2::xml_attr(text, "style"), "font-size"),
                           xml2::xml_text(text)),
    line_stroke = num(xml2::xml_attr(lines, "style"), "stroke-width")
  )
}

build_items <- function(fig) {
  figkit:::with_measure_device(figkit:::build_figure(fig), fig$width, fig$height)
}

make_png <- function(w_px, h_px, env = parent.frame()) {
  f <- withr::local_tempfile(fileext = ".png", .local_envir = env)
  ragg::agg_png(f, width = w_px, height = h_px, units = "px")
  grid::grid.rect(gp = grid::gpar(fill = "steelblue"))
  grDevices::dev.off()
  f
}

# Stroke widths (pt) of the drawn shapes in an svglite file.
svg_stroke_widths <- function(file) {
  doc <- xml2::read_xml(file)
  xml2::xml_ns_strip(doc)
  nodes <- xml2::xml_find_all(
    doc, "//line | //polyline | //path | //rect | //polygon"
  )
  st <- xml2::xml_attr(nodes, "style")
  st <- st[!is.na(st) & grepl("stroke-width", st)]
  as.numeric(sub(".*stroke-width: *([0-9.]+).*", "\\1", st))
}
