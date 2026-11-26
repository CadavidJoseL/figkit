#' Lazily reference a targets target
#'
#' Use as the `source` of [add_panel()]. The target is read with
#' `targets::tar_read_raw()` at render time, and its metadata hash is the
#' cache key, so the panel is only rebuilt when the target changes.
#'
#' @param name Target name.
#' @param store Path to the targets data store (default: the project's).
#' @return An object of class `fig_target`.
#' @export
fig_target <- function(name, store = NULL) {
  check_string(name)
  structure(list(name = name, store = store), class = "fig_target")
}

check_panel_source <- function(source, call = rlang::caller_env()) {
  if (is_gg(source) || inherits(source, "fig_target")) return(source)
  if (is.character(source) && length(source) == 1) {
    if (!file_ext(source) %in% c("rds")) {
      cli::cli_abort("Panel files must be {.file .rds}; got {.file {source}}.",
                     call = call)
    }
    return(source)
  }
  # Non-ggplot S3/S4 objects (recordedplot, grob, trellis, pheatmap, etc.):
  # accepted and converted via ggplotify::as.ggplot() at render time.
  if (is.object(source) && !is.atomic(source) && !is.data.frame(source)) {
    return(source)
  }
  cli::cli_abort(
    "{.arg source} must be a ggplot, a path to an {.file .rds} file, {.fn fig_target}, or a plot object (e.g. from {.code recordPlot()}, pheatmap, or lattice; requires {.pkg ggplotify}).",
    call = call
  )
}

# Resolve a panel element's source to a ggplot plus a cache key.
# Returns list(plot, key, label, warnings).
resolve_panel <- function(el) {
  src <- el$source
  if (is_gg(src)) {
    return(list(plot = src, key = ggplot_key(src), label = "<ggplot>",
                warnings = character()))
  }
  if (inherits(src, "fig_target")) {
    rlang::check_installed("targets", "to read panels from targets")
    store <- src$store %||% targets::tar_config_get("store")
    p <- targets::tar_read_raw(src$name, store = store)
    meta <- targets::tar_meta(fields = "data", store = store)
    meta <- meta[meta$name == src$name, , drop = FALSE]
    if (!is_gg(p)) {
      cli::cli_abort("Target {.val {src$name}} is not a ggplot.")
    }
    return(list(plot = p, key = list("target", src$name, meta$data),
                label = paste0("target:", src$name),
                warnings = provenance_warnings(p, el$id)))
  }
  if (!is.character(src)) {
    return(resolve_foreign_plot(src, el$id, label = "<foreign plot>"))
  }
  path <- src
  if (!file.exists(path)) {
    cli::cli_abort("Panel file {.file {path}} for {.val {el$id}} does not exist.")
  }
  p <- readRDS(path)
  if (!is_gg(p)) {
    info <- file.info(path)
    res <- resolve_foreign_plot(p, el$id, label = path)
    res$key <- list("rds_foreign", normalizePath(path, winslash = "/"),
                    as.numeric(info$mtime), info$size)
    return(res)
  }
  info <- file.info(path)
  list(
    plot = p,
    key = list("rds", normalizePath(path, winslash = "/"),
               as.numeric(info$mtime), info$size),
    label = path,
    warnings = provenance_warnings(p, el$id)
  )
}

# Convert a non-ggplot object to a ggplot via ggplotify::as.ggplot().
resolve_foreign_plot <- function(x, id, label) {
  rlang::check_installed(
    "ggplotify",
    reason = paste0("to use non-ggplot objects as panels (panel '", id, "')")
  )
  p <- tryCatch(
    ggplotify::as.ggplot(x),
    error = function(e) cli::cli_abort(
      "Could not convert panel {.val {id}} to a ggplot: {conditionMessage(e)}"
    )
  )
  list(plot = p, key = rlang::hash(x), label = label, warnings = character())
}

# A hash of a ggplot that ignores fields ggplot_build() mutates in place
# (layer `computed_*` fields) and the plot environment, which can be huge
# and unstable.
ggplot_key <- function(p) {
  props <- c("data", "scales", "guides", "mapping", "theme", "coordinates",
             "facet", "layout", "labels", "meta")
  parts <- lapply(props, function(nm) tryCatch(hashable(ggplot_prop(p, nm)),
                                               error = function(e) NULL))
  names(parts) <- props
  parts$scales <- lapply(ggplot_prop(p, "scales")$scales, ggproto_fields)
  parts$layers <- lapply(ggplot_prop(p, "layers"), ggproto_fields)
  rlang::hash(parts)
}

ggproto_fields <- function(obj) {
  nms <- ls(obj, all.names = TRUE)
  nms <- nms[!nms %in% "super" & !startsWith(nms, "computed_")]
  lapply(mget(nms, envir = obj), hashable)
}

# Make a value safe to hash: quosures (aes mappings) capture their calling
# environment, which would be serialised by value and change whenever any
# local variable changes. Keep expressions, drop environments.
hashable <- function(x, depth = 0) {
  if (depth > 20) return("<deep>")
  if (rlang::is_quosure(x)) return(paste(deparse(rlang::quo_get_expr(x)), collapse = ""))
  if (inherits(x, "formula")) return(paste(deparse(x), collapse = ""))
  if (inherits(x, "ggproto")) return(class(x))
  if (is.function(x)) return(paste(deparse(x), collapse = "\n"))
  if (is.environment(x)) return("<env>")
  if (is.data.frame(x)) return(x)
  if (typeof(x) == "list") {
    return(list(class(x), names(x),
                lapply(seq_along(x), function(i) hashable(x[[i]], depth + 1))))
  }
  x
}

ggplot_prop <- function(p, name) {
  # ggplot2 >= 4.0 plots are S7 objects; `$` still dispatches to properties.
  p[[name]]
}
