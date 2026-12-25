# =============================================================================
# app.R  --  Phase 6: a point-and-click GUI over the package.
#
#   sv_app()            launch the Shiny front-end (ships in inst/shiny/)
#
# The GUI is a THIN layer: it only collects a serializable sv_config(), calls the
# existing sv_* functions, and renders what they return. All logic stays in the
# package; a GUI session is reproducible as a plain R script (the "Script" panel).
# Non-trivial, Shiny-independent logic lives in app_helpers.R and is unit-tested.
#
# Local-only: the app needs the gfortran executable, so it cannot run on a hosting
# service that lacks the build. shiny + bslib are Suggests (the non-GUI surface
# must not require them).
# =============================================================================

#' Launch the SAVANNA point-and-click GUI
#'
#' Opens a Shiny app that drives the model and browses results without writing R
#' or touching the parameter deck: inspect a project and its herd table, build a
#' run or a small scenario grid with widgets (resolution, horizon, seed, per-herd
#' density/`ipopfix`, a management-action regime, climate deltas, generated
#' inputs), launch runs asynchronously, browse the outputs
#' (tidy tables, `sv_plot*()` time series, `sv_geotiff_*()`/`sv_zonal()` maps),
#' re-open past runs from a run library, and ask the [sv_chat()] assistant.
#'
#' The GUI is a thin layer over the `sv_*` API: every action maps to a function
#' call, and the **Script** panel shows the equivalent reproducible R script.
#'
#' The app is **local-only** -- it launches the model executable as a child
#' process, so it must run on a machine that has the gfortran build.
#'
#' @param project_dir The per-project / per-analysis root directory holding this
#'   deck (`parm/`, `gis/`, `bin/`, `statesv/`). If `NULL` (default) it is
#'   auto-detected the same way as [sv_config()] (`SAVANNA_HOME` /
#'   `options(savanna.home=)`, else a flat bundle in the working directory, else
#'   the repository tree). The Project tab confirms `parm/`/`gis/` are present.
#' @param exe Path to the model executable (default resolved from `project_dir`:
#'   `<project_dir>/bin/sav6.exe`, else `<project_dir>/build/sav6.exe`).
#' @param gis_dir Path to the GIS raster directory (default resolved from
#'   `project_dir`: a child `gis/`, or a legacy `gis_final/` child/sibling).
#' @param runs_dir Directory under which run folders are created and the run
#'   library is scanned (default `<project_dir>/runs`). `exe` is kept for every
#'   project opened in the app; `gis_dir` and `runs_dir` belong to `project_dir`
#'   and are dropped when another project is opened there.
#' @param launch.browser Open a browser window (default `TRUE` interactively).
#' @param ... Passed to [shiny::runApp()] (e.g. `port`, `host`).
#' @return The value of [shiny::runApp()] (invisibly); called for its side effect.
#' @seealso [sv_config()], [sv_run()], [sv_load()], [sv_chat()]
#' @export
sv_app <- function(project_dir = NULL, exe = NULL, gis_dir = NULL,
                   runs_dir = NULL, launch.browser = interactive(), ...) {
  for (p in c("shiny", "bslib")) {
    if (!requireNamespace(p, quietly = TRUE))
      stop("sv_app() needs the '", p, "' package. Install it with ",
           "install.packages('", p, "').", call. = FALSE)
  }
  settings <- .sv_app_settings(project = project_dir, exe = exe,
                               gis_dir = gis_dir, runs_dir = runs_dir)
  app_dir <- system.file("shiny", package = "SAVANNA")
  if (!nzchar(app_dir) || !file.exists(file.path(app_dir, "app.R")))
    stop("Could not locate the bundled Shiny app (inst/shiny/). Is the package ",
         "installed or loaded with devtools::load_all()?", call. = FALSE)

  old <- options(SAVANNA.app_settings = settings)
  on.exit(options(old), add = TRUE)
  shiny::runApp(app_dir, launch.browser = launch.browser, ...)
}
