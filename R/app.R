#' Edit a figure script on an interactive canvas
#'
#' Opens a Shiny app that shows the figure built by `file`. Elements can be
#' selected, dragged, resized (corner and edge handles) and nudged with the
#' arrow keys (0.5 mm; Shift for 5 mm). Every edit rewrites only that
#' element's numbers in the script with [fig_patch()], and the figure is
#' re-rendered from the script, so **the script stays the source of truth**:
#' you can keep it open in your editor, and the canvas reloads when the file
#' changes.
#'
#' The script is run in a fresh environment with the working directory
#' `wd`. While the app runs it, [fig_export()] writes nothing, so exported
#' files are only updated when you run the script yourself.
#'
#' Snapping (toggle in the toolbar) uses a 1 mm grid and the edges and
#' centres of the page and other elements. Undo/redo (also Ctrl+Z / Ctrl+Y)
#' restore earlier versions of the script. Images placed by only `w` or `h`
#' keep their aspect ratio. Elements whose geometry is not literal numbers,
#' and scale bars (which follow their image), are locked.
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
  app <- fig_app_object(file, object = object, wd = wd)
  shiny::runApp(app, port = port, launch.browser = launch.browser)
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
      object = object
    )

    refresh <- function() {
      text <- read_script(file)
      shiny::isolate({
        rv$last_text <- text$lines
        rv$n <- rv$n + 1L
        n <- rv$n
        dpi <- rv$dpi
        undo_n <- length(rv$undo)
        redo_n <- length(rv$redo)
      })
      session$sendCustomMessage("fk_busy", list(busy = TRUE))
      loaded <- load_script_figure(file, object = object, wd = wd)
      if (!is.null(loaded$error)) {
        session$sendCustomMessage("fk_error", list(
          message = loaded$error, busy = FALSE
        ))
        return(invisible())
      }
      shiny::isolate(rv$object <- loaded$object)
      png <- file.path(render_dir, sprintf("render-%d.png", n))
      state <- tryCatch(
        canvas_state(loaded$fig, file, loaded$object, png, dpi, wd = wd),
        error = function(e) e
      )
      if (inherits(state, "error")) {
        session$sendCustomMessage("fk_error", list(
          message = conditionMessage(state), busy = FALSE
        ))
        return(invisible())
      }
      old <- list.files(render_dir, full.names = TRUE)
      unlink(setdiff(old, png))
      state$png <- paste0(prefix, "/", basename(png), "?v=", n)
      state$file <- basename(file)
      state$object <- loaded$object
      state$can_undo <- undo_n > 0
      state$can_redo <- redo_n > 0
      state$output <- loaded$output
      session$sendCustomMessage("fk_state", state)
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

    shiny::observeEvent(input$fk_edit, {
      e <- input$fk_edit
      values <- lapply(e$values, as.numeric)
      before <- read_script(file)
      res <- tryCatch(
        do.call(fig_patch, c(list(file = file, id = e$id, object = rv$object),
                             values)),
        error = function(err) err
      )
      if (inherits(res, "error")) {
        session$sendCustomMessage("fk_error", list(
          message = conditionMessage(res), busy = FALSE
        ))
        refresh()
        return()
      }
      if (!identical(res, before$lines)) {
        rv$undo <- c(rv$undo, list(before))
        if (length(rv$undo) > 100) rv$undo <- utils::tail(rv$undo, 100)
        rv$redo <- list()
      }
      refresh()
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

# Run a figure script and return the figure it builds. Exports are
# switched off (see fig_export()) and printed output is captured.
load_script_figure <- function(file, object = NULL, wd = getwd()) {
  old <- options(figkit.app_mode = TRUE)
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

# Everything the canvas needs: a PNG of the page and, per element, its
# script geometry, drawn box and which numbers can be edited.
canvas_state <- function(fig, file, object, png, dpi = 150, wd = getwd()) {
  owd <- setwd(wd)
  on.exit(setwd(owd), add = TRUE)
  warnings <- character()
  built <- withCallingHandlers(
    render_to_file(fig, png, dpi = dpi),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  loc <- fig_locate(file, object = object)
  chk <- check_built(fig, built)
  warnings <- setdiff(warnings, built$warnings)  # already in the checks
  elements <- lapply(unname(fig$elements), function(el) {
    canvas_element(el, built$items[[el$id]], built$tags[el$id], loc)
  })
  list(
    width = fig$width, height = fig$height, background = fig$background,
    elements = elements,
    checks = lapply(seq_len(nrow(chk)), function(i) {
      list(id = if (is.na(chk$id[i])) NULL else chk$id[i],
           severity = chk$severity[i], message = chk$message[i])
    }),
    warnings = unique(warnings)
  )
}

canvas_element <- function(el, item, tag, loc) {
  rows <- loc[!is.na(loc$id) & loc$id == el$id, , drop = FALSE]
  located <- nrow(rows) > 0 && length(unique(rows$call)) == 1
  arg_state <- function(a) {
    r <- rows[rows$arg == a, , drop = FALSE]
    if (!located) "locked" else if (!nrow(r)) "absent" else if (r$literal) "literal" else "locked"
  }
  args <- c("x", "y", "w", "h", "xend", "yend")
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
  resizable <- located && el$type %in% c("panel", "image", "rect", "legend") &&
    st$w != "locked" && st$h != "locked"
  lock <- NULL
  if (el$type == "image") {
    wg <- !is.na(el$w_given)
    hg <- !is.na(el$h_given)
    if (wg && !hg) lock <- "w"
    if (hg && !wg) lock <- "h"
  }
  list(
    id = el$id, type = el$type, geom = geom, drawn = drawn,
    tag = if (length(tag) && !is.na(tag)) unname(tag) else NULL,
    movable = movable, resizable = resizable, aspect = lock,
    args = st, label = if (el$type == "text") el$label else NULL,
    source = item$source %||% NULL
  )
}
