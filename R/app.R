#' Edit a figure script on an interactive canvas
#'
#' Opens a Shiny app that shows the figure built by `file`. Elements can be
#' selected (Shift-click or drag a box to select several), dragged, resized
#' (corner and edge handles), nudged with the arrow keys (0.5 mm; Shift for
#' 5 mm), aligned and distributed, added (panels from `.rds` files, images,
#' text, lines, arrows, boxes, legends) and deleted. The page can be resized
#' by dragging its corner. Every edit rewrites only the text it must in the
#' script, and the figure is re-rendered from the script, so **the script
#' stays the source of truth**: you can keep it open in your editor, and the
#' canvas reloads when the file changes.
#'
#' The script is run in a fresh environment with the working directory
#' `wd`. While the app runs it, [fig_export()] writes nothing, so exported
#' files are only updated when you press **Export** (which runs the script's
#' own `fig_export()` calls, or exports to a file you name) or run the
#' script yourself.
#'
#' Snapping (toggle in the toolbar) uses a 1 mm grid and the edges and
#' centres of the page and other elements, plus the column and margin guides
#' when they are shown. Undo/redo (also Ctrl+Z / Ctrl+Y) restore earlier
#' versions of the script. Images placed by only `w` or `h` keep their aspect
#' ratio. Elements whose geometry is not literal numbers, and scale bars
#' (which follow their image), are locked.
#'
#' @param file Path to the figure script.
#' @param object Name of the figure object in the script. Needed only when
#'   the script creates more than one figure.
#' @param wd Working directory to run the script in (where you would run
#'   `Rscript` from). Paths in the script are relative to it.
#' @param port,launch.browser Passed to [shiny::runApp()].
#' @return Called for its side effect; returns when the app is closed.
#' @export
#' @examples
#' \dontrun{
#' fig_app("figures/fig1.R")
#' }
fig_app <- function(file, object = NULL, wd = getwd(), port = NULL,
                    launch.browser = interactive()) {
  rlang::check_installed("shiny", "to run the canvas app")
  check_stale_panels(file, object, wd)
  app <- fig_app_object(file, object = object, wd = wd)
  shiny::runApp(app, port = port, launch.browser = launch.browser)
}

# Emit a console warning before the app opens if any panel .rds files are stale.
check_stale_panels <- function(file, object, wd) {
  loaded <- tryCatch(
    load_script_figure(file, object = object, wd = wd),
    error = function(e) NULL
  )
  if (is.null(loaded) || !is.null(loaded$error) || is.null(loaded$fig)) return()
  owd <- setwd(wd)
  on.exit(setwd(owd))
  stale <- unlist(lapply(loaded$fig$elements, function(el) {
    if (el$type != "panel" || !is.character(el$source)) return(character())
    if (!file.exists(el$source)) return(character())
    p <- tryCatch(readRDS(el$source), error = function(e) NULL)
    if (is.null(p)) return(character())
    provenance_warnings(p, el$id)
  }))
  if (length(stale)) {
    cli::cli_warn(c("One or more panels may need to be regenerated:",
                    stats::setNames(stale, rep("*", length(stale)))))
  }
}

# The Shiny app object (separate from fig_app() so it can be tested).
fig_app_object <- function(file, object = NULL, wd = getwd()) {
  check_string(file)
  check_string(object, allow_null = TRUE)
  if (!file.exists(file)) cli::cli_abort("Script {.file {file}} does not exist.")
  file <- normalizePath(file, winslash = "/")
  wd <- normalizePath(wd, winslash = "/")
  shiny::shinyApp(ui = app_ui(file), server = app_server(file, object, wd))
}

app_ui <- function(file) {
  www <- system.file("app", package = "figkit")
  shiny::fluidPage(
    title = paste("figkit:", basename(file)),
    shiny::tags$head(
      shiny::includeCSS(file.path(www, "canvas.css")),
      shiny::includeScript(file.path(www, "canvas.js"))
    ),
    shiny::tags$div(id = "fk-root")
  )
}

app_server <- function(file, object, wd) {
  force(file)
  force(object)
  force(wd)
  function(input, output, session) {
    render_dir <- tempfile("figkit-app-")
    dir.create(render_dir)
    prefix <- basename(render_dir)
    shiny::addResourcePath(prefix, render_dir)
    session$onSessionEnded(function() {
      shiny::removeResourcePath(prefix)
      unlink(render_dir, recursive = TRUE)
    })
    rv <- shiny::reactiveValues(
      undo = list(), redo = list(), last_text = NULL, n = 0L, dpi = 150,
      object = object, fig = NULL, select = NULL
    )
    notify <- function(message, type = "info") {
      session$sendCustomMessage("fk_notice", list(message = message, type = type))
    }
    fail <- function(message) {
      session$sendCustomMessage("fk_error", list(message = message, busy = FALSE))
    }

    refresh <- function() {
      text <- read_script(file)
      shiny::isolate({
        rv$last_text <- text$lines
        rv$n <- rv$n + 1L
        n <- rv$n
        dpi <- rv$dpi
        undo_n <- length(rv$undo)
        redo_n <- length(rv$redo)
        select <- rv$select
        rv$select <- NULL
      })
      session$sendCustomMessage("fk_busy", list(busy = TRUE))
      loaded <- load_script_figure(file, object = object, wd = wd)
      if (!is.null(loaded$error)) return(fail(loaded$error))
      shiny::isolate({
        rv$object <- loaded$object
        rv$fig <- loaded$fig
      })
      state <- tryCatch(
        canvas_state(loaded$fig, file, loaded$object, render_dir, dpi, wd = wd,
                     prefix = prefix),
        error = function(e) e
      )
      if (inherits(state, "error")) return(fail(conditionMessage(state)))
      prune_layers(render_dir, vapply(state$layers, `[[`, "", "file"))
      state$file <- basename(file)
      state$object <- loaded$object
      state$can_undo <- undo_n > 0
      state$can_redo <- redo_n > 0
      state$output <- as.list(loaded$output)
      state$export_default <- default_export_path(file, wd)
      state$select <- select
      state$n <- n
      session$sendCustomMessage("fk_state", state)
    }

    # Apply a change to the script as one undo step, then re-render.
    change <- function(fun) {
      before <- read_script(file)
      res <- tryCatch({
        fun()
        NULL
      }, error = function(err) err)
      if (inherits(res, "error")) {
        write_script(file, before$lines, before)
        fail(conditionMessage(res))
        refresh()
        return(invisible(FALSE))
      }
      if (!identical(read_script(file)$lines, before$lines)) {
        rv$undo <- c(rv$undo, list(before))
        if (length(rv$undo) > 100) rv$undo <- utils::tail(rv$undo, 100)
        rv$redo <- list()
      }
      refresh()
      invisible(TRUE)
    }

    # Reload when the script changes on disk (edits made in an editor).
    script_text <- shiny::reactivePoll(
      500, session,
      checkFunc = function() {
        i <- file.info(file)
        paste(i$mtime, i$size)
      },
      valueFunc = function() read_script(file)$lines
    )
    shiny::observe({
      txt <- script_text()
      if (!identical(txt, shiny::isolate(rv$last_text))) refresh()
    })

    shiny::observeEvent(input$fk_view, {
      ppm <- as.numeric(input$fk_view$ppm)
      dpi <- max(96, min(300, round(ppm * mm_per_in / 25) * 25))
      if (!identical(dpi, rv$dpi)) {
        rv$dpi <- dpi
        refresh()
      }
    })

    patch_one <- function(e) {
      values <- lapply(e$values, as.numeric)
      do.call(fig_patch, c(list(file = file, id = e$id, object = rv$object), values))
    }
    # One element's geometry.
    shiny::observeEvent(input$fk_edit, change(function() patch_one(input$fk_edit)))
    # Several elements at once (group move, align, distribute): one undo step.
    shiny::observeEvent(input$fk_edits, {
      edits <- input$fk_edits$edits
      change(function() for (e in edits) patch_one(e))
    })

    # Other arguments of an element (label, size, alignment group) or of
    # figure() (page width and height). A NULL value removes the argument.
    shiny::observeEvent(input$fk_set, {
      s <- input$fk_set
      values <- as.list(s$values)
      for (nm in unlist(s$remove)) values[nm] <- list(NULL)
      targets <- if (isTRUE(s$page)) list(NULL) else as.list(unlist(s$ids))
      change(function() {
        for (id in targets) {
          script_set_args(file, values, id = id,
                          fun = if (is.null(id)) "figure" else NULL,
                          digits = if (is.null(id)) 1 else 2,
                          object = rv$object)
        }
      })
    })

    shiny::observeEvent(input$fk_add, {
      spec <- input$fk_add
      fig <- rv$fig
      if (is.null(fig)) return(fail("The figure has not loaded yet."))
      base <- switch(spec$type,
        panel = , image = tools::file_path_sans_ext(basename(spec$path %||% "")),
        text = "label", rect = "box", placeholder = "ph", spec$type
      )
      id <- next_element_id(base, names(fig$elements))
      code <- tryCatch(new_call_code(spec, id), error = function(e) e)
      if (inherits(code, "error")) return(fail(conditionMessage(code)))
      rv$select <- id
      if (!change(function() script_add_call(file, code, rv$object))) {
        rv$select <- NULL
      }
    })

    shiny::observeEvent(input$fk_delete, {
      ids <- unlist(input$fk_delete$ids)
      change(function() for (id in ids) script_delete_call(file, id, rv$object))
    })

    shiny::observeEvent(input$fk_move_z, {
      m <- input$fk_move_z
      change(function() script_move_call(file, m$id, m$direction, rv$object))
    })

    shiny::observeEvent(input$fk_paste, {
      specs <- input$fk_paste$specs
      fig <- rv$fig
      if (is.null(fig)) return(fail("The figure has not loaded yet."))
      taken <- names(fig$elements)
      ids <- character()
      codes <- list()
      for (spec in specs) {
        base <- switch(spec$type %||% "",
          panel = , image = tools::file_path_sans_ext(basename(spec$path %||% "")),
          text = "label", rect = "box", placeholder = "ph", spec$type %||% "element"
        )
        id <- next_element_id(base, c(taken, ids))
        ids <- c(ids, id)
        code <- tryCatch(new_call_code(spec, id), error = function(e) e)
        if (inherits(code, "error")) return(fail(conditionMessage(code)))
        codes <- c(codes, list(code))
      }
      if (!length(codes)) return()
      rv$select <- ids[length(ids)]
      if (!change(function() {
        for (code in codes) script_add_call(file, code, rv$object)
      })) rv$select <- NULL
    })

    shiny::observeEvent(input$fk_files, {
      session$sendCustomMessage("fk_files", list(
        kind = input$fk_files$kind, files = as.list(project_files(wd, input$fk_files$kind))
      ))
    })

    shiny::observeEvent(input$fk_export, {
      ex <- input$fk_export
      session$sendCustomMessage("fk_busy", list(busy = TRUE))
      res <- if (identical(ex$mode, "file")) {
        export_from_app(rv$fig, ex$path, as.numeric(ex$dpi %||% 300), wd)
      } else {
        run_script_exports(file, object = rv$object, wd = wd)
      }
      session$sendCustomMessage("fk_busy", list(busy = FALSE))
      if (!is.null(res$error)) return(fail(res$error))
      notify(res$message, if (length(res$files)) "success" else "info")
    })

    restore <- function(from, to) {
      stack <- rv[[from]]
      if (!length(stack)) return()
      target <- stack[[length(stack)]]
      rv[[from]] <- stack[-length(stack)]
      rv[[to]] <- c(rv[[to]], list(read_script(file)))
      write_script(file, target$lines, target)
      refresh()
    }
    shiny::observeEvent(input$fk_undo, restore("undo", "redo"))
    shiny::observeEvent(input$fk_redo, restore("redo", "undo"))
    shiny::observeEvent(input$fk_reload, refresh())
  }
}

# Keep the layer PNGs the canvas shows now; drop old ones once there are
# many (recent ones stay so undo and quick back-and-forth edits reuse them).
prune_layers <- function(dir, keep, max_files = 400) {
  files <- list.files(dir, pattern = "[.]png$", full.names = TRUE)
  if (length(files) <= max_files) return(invisible())
  old <- files[!basename(files) %in% keep]
  old <- old[order(file.info(old)$mtime)]
  unlink(utils::head(old, length(files) - max_files))
  invisible()
}

# Files under `wd` that can be added as panels (.rds) or images.
project_files <- function(wd, kind = c("panel", "image"), max = 2000) {
  kind <- match.arg(kind)
  pattern <- if (kind == "panel") "[.]rds$" else "[.](png|jpe?g|tiff?|pdf)$"
  files <- list.files(wd, pattern = pattern, recursive = TRUE,
                      ignore.case = TRUE)
  skip <- "(^|/)([.]git|[.]figcache|renv|node_modules|[^/]*[.]Rcheck|[.]Rproj[.]user)(/|$)"
  files <- files[!grepl(skip, files)]
  utils::head(sort(files), max)
}

# Run a figure script and return the figure it builds. With `app_mode`
# (the default), exports are switched off (see fig_export()). Printed
# output is captured.
load_script_figure <- function(file, object = NULL, wd = getwd(),
                               app_mode = TRUE) {
  old <- options(figkit.app_mode = app_mode)
  on.exit(options(old), add = TRUE)
  owd <- setwd(wd)
  on.exit(setwd(owd), add = TRUE)
  env <- new.env(parent = globalenv())
  notes <- character()
  err <- NULL
  output <- utils::capture.output({
    err <- tryCatch(
      withCallingHandlers(
        {
          exprs <- parse(file, keep.source = FALSE, encoding = "UTF-8")
          for (e in exprs) eval(e, env)
          NULL
        },
        message = function(m) {
          notes <<- c(notes, conditionMessage(m))
          invokeRestart("muffleMessage")
        },
        warning = function(w) {
          notes <<- c(notes, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      ),
      error = function(e) conditionMessage(e)
    )
  })
  if (!is.null(err)) {
    return(list(error = paste("Error running the script:", err)))
  }
  figs <- Filter(function(nm) is_figure(env[[nm]]), ls(env))
  if (!is.null(object)) {
    if (!object %in% figs) {
      return(list(error = sprintf(
        "The script does not create a figure called '%s' (figures: %s).",
        object, if (length(figs)) paste(figs, collapse = ", ") else "none"
      )))
    }
  } else if (length(figs) == 1) {
    object <- figs
  } else {
    return(list(error = if (length(figs)) {
      sprintf("The script creates several figures (%s); choose one with `object`.",
              paste(figs, collapse = ", "))
    } else {
      "The script does not create a figkit figure."
    }))
  }
  list(fig = env[[object]], object = object, error = NULL,
       output = trimws(c(output, notes)))
}

# Files written by fig_export() while `export_log$files` is not NULL.
export_log <- new.env(parent = emptyenv())

# The canvas "Export" button: run the script for real, so its own
# fig_export() calls write their files.
run_script_exports <- function(file, object = NULL, wd = getwd()) {
  export_log$files <- character()
  on.exit(export_log$files <- NULL, add = TRUE)
  res <- load_script_figure(file, object = object, wd = wd, app_mode = FALSE)
  files <- unique(export_log$files)
  if (!is.null(res$error)) return(list(error = res$error, files = files))
  msg <- if (length(files)) {
    paste0("Exported ", paste(files, collapse = ", "), ".")
  } else {
    "The script has no fig_export() call. Add one (e.g. fig_export(fig, \"fig1.pdf\")) or use Export as."
  }
  list(error = NULL, files = files, message = msg)
}

# The canvas "Export as" dialog: export the current figure to `path`
# (relative to `wd`).
export_from_app <- function(fig, path, dpi, wd) {
  if (is.null(fig)) return(list(error = "The figure has not loaded yet."))
  if (!is.character(path) || length(path) != 1 || !nzchar(trimws(path))) {
    return(list(error = "Give a file name, for example figures/fig1.pdf."))
  }
  owd <- setwd(wd)
  on.exit(setwd(owd), add = TRUE)
  path <- trimws(path)
  res <- tryCatch({
    suppressWarnings(render_to_file(fig, path, dpi = dpi))
    NULL
  }, error = function(e) conditionMessage(e))
  if (!is.null(res)) return(list(error = paste("Export failed:", res)))
  list(error = NULL, files = path, message = paste0("Exported ", path, "."))
}

# Everything the canvas needs: one PNG layer per element and tag (see
# layers.R) and, per element, its script geometry, drawn box and which
# arguments can be edited.
canvas_state <- function(fig, file, object, dir, dpi = 150, wd = getwd(),
                         prefix = "") {
  owd <- setwd(wd)
  on.exit(setwd(owd), add = TRUE)
  warnings <- character()
  built <- withCallingHandlers(
    with_measure_device({
      b <- build_figure(fig)
      b$layers <- render_layers(fig, b, dir, dpi)
      b$areas <- plot_areas(b)
      b
    }, fig$width, fig$height, type = "ragg"),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  sc <- script_calls(file, object = object)
  loc <- sc$args[sc$args$fun != "figure", , drop = FALSE]
  chk <- check_built(fig, built)
  n_elems <- length(fig$elements)
  elements <- lapply(seq_along(fig$elements), function(i) {
    el <- fig$elements[[i]]
    canvas_element(el, built$items[[el$id]], built$tags[el$id], loc,
                   built$areas[[el$id]], z_index = i, z_max = n_elems)
  })
  page_args <- sc$args[sc$args$fun == "figure", , drop = FALSE]
  page_editable <- length(unique(page_args$call)) == 1 &&
    all(c("width", "height") %in% page_args$arg) &&
    all(page_args$literal[page_args$arg %in% c("width", "height")])
  layers <- lapply(built$layers, function(l) {
    l$src <- paste0(prefix, if (nzchar(prefix)) "/", l$file)
    l
  })
  list(
    width = fig$width, height = fig$height, background = fig$background,
    page_editable = page_editable,
    journal = journal_guides(fig$journal),
    elements = elements, layers = layers,
    checks = lapply(seq_len(nrow(chk)), function(i) {
      list(id = if (is.na(chk$id[i])) NULL else chk$id[i],
           severity = chk$severity[i], message = chk$message[i])
    }),
    warnings = as.list(unique(setdiff(warnings, built$warnings)))
  )
}

journal_guides <- function(journal) {
  if (is.null(journal)) return(NULL)
  j <- journal_row(journal)
  cols <- list(single = j$single_mm, "1.5" = j$onehalf_mm, double = j$double_mm)
  cols <- cols[!vapply(cols, is.na, TRUE)]
  list(name = j$name, columns = cols,
       max_height = if (is.na(j$max_height_mm)) NULL else j$max_height_mm)
}

canvas_element <- function(el, item, tag, loc, area = NULL, z_index = NULL, z_max = NULL) {
  rows <- loc[!is.na(loc$id) & loc$id == el$id, , drop = FALSE]
  located <- nrow(rows) > 0 && length(unique(rows$call)) == 1
  arg_state <- function(a) {
    r <- rows[rows$arg == a, , drop = FALSE]
    if (!located) "locked" else if (!nrow(r)) "absent" else if (r$literal[1]) "literal" else "locked"
  }
  arg_value <- function(a) {
    r <- rows[rows$arg == a & rows$literal, , drop = FALSE]
    if (!nrow(r)) return(NULL)
    unquote(r$value[1])
  }
  args <- c("x", "y", "w", "h", "xend", "yend", "label", "size", "angle",
            "face", "colour", "linewidth", "linetype", "align_row",
            "align_col", "align", "fit", "colours", "tag")
  st <- stats::setNames(lapply(args, arg_state), args)
  b <- item$box
  drawn <- list(x = b[["x"]], y = b[["y"]], w = b[["w"]], h = b[["h"]])
  geom <- switch(el$type,
    line = list(x = el$x, y = el$y, xend = el$xend, yend = el$yend),
    text = list(x = el$x, y = el$y),
    scalebar = drawn,
    legend = list(x = el$x, y = el$y, w = b[["w"]], h = b[["h"]]),
    list(x = el$x, y = el$y, w = el$w, h = el$h)
  )
  movable <- located && el$type != "scalebar" &&
    st$x == "literal" && st$y == "literal" &&
    (el$type != "line" || (st$xend == "literal" && st$yend == "literal"))
  resizable <- located && el$type %in% c("panel", "image", "rect", "legend", "placeholder") &&
    st$w != "locked" && st$h != "locked"
  lock <- NULL
  if (el$type == "image") {
    wg <- !is.na(el$w_given)
    hg <- !is.na(el$h_given)
    if (wg && !hg) lock <- "w"
    if (hg && !wg) lock <- "h"
  }
  tag_arg_val <- if (el$type %in% c("panel", "image")) {
    r <- rows[rows$arg == "tag", , drop = FALSE]
    if (!nrow(r)) "auto"
    else if (!r$literal[1]) "locked"
    else {
      v <- unquote(r$value[1])
      if (v %in% c("NA", "FALSE")) "none" else if (v == "TRUE") "auto" else v
    }
  } else NULL
  list(
    id = el$id, type = el$type, geom = geom, drawn = drawn,
    tag = if (length(tag) && !is.na(tag)) unname(tag) else NULL,
    movable = movable, resizable = resizable, aspect = lock,
    deletable = located, args = st,
    label = if (el$type == "text") el$label else NULL,
    size = if (el$type == "text") el$size else NULL,
    angle = if (el$type == "text") el$angle %||% 0 else NULL,
    face = if (el$type == "text") el$face %||% "plain" else NULL,
    text_colour = if (el$type == "text") el$colour %||% "black" else NULL,
    linewidth = if (el$type %in% c("line", "arrow", "rect")) el$linewidth else NULL,
    linetype = if (el$type %in% c("line", "arrow", "rect")) el$linetype %||% "solid" else NULL,
    line_colour = if (el$type %in% c("line", "arrow", "rect")) el$colour %||% "black" else NULL,
    fit = if (el$type == "image") arg_value("fit") %||% "contain" else NULL,
    colours = if (el$type == "panel") arg_value("colours") %||% "apply" else NULL,
    tag_arg = tag_arg_val,
    source = item$source %||% NULL,
    on = el$on %||% NULL, from = el$from %||% NULL,
    align_row = el$align_row %||% NULL, align_col = el$align_col %||% NULL,
    area = area, z_index = z_index, z_max = z_max
  )
}

# Suggested file for "Export as": the script's path relative to `wd`, as
# a PDF.
default_export_path <- function(file, wd) {
  rel <- if (startsWith(file, paste0(wd, "/"))) substring(file, nchar(wd) + 2) else basename(file)
  paste0(tools::file_path_sans_ext(rel), ".pdf")
}
