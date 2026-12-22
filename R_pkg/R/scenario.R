# =============================================================================
# scenario.R  --  L2 scenario layer: declarative scenarios, factor-grid
# expansion, and running a grid x replicate ensemble.
#
#   sv_scenario()        one named scenario = a set of overrides on a base config
#   sv_scenario_grid()   cross named axes -> a list of scenarios
#   sv_run_scenarios()   run scenarios (x shared seeds) -> combined tidy results
#
# A scenario's overrides are sv_config() arguments (params, mgmt, resolution,
# horizon, random_weather, spinup, ...), so anything a single run can express, a
# scenario can sweep: cull regimes (mgmt), self-regulation (params ipopfix),
# climate (params climchg/weather), fire (params ifiref), horizons, resolutions.
# Built on the run engine; analysis-facing glue => tidyverse.
# =============================================================================

# Deep-merge two override lists: `params` is merged at the file+key level (so two
# axes can each tweak a different key of the same deck file); everything else is
# replaced by `b`.
.sv_merge_ov <- function(a, b) {
  out <- utils::modifyList(a, b)
  if (!is.null(a$params) || !is.null(b$params)) {
    p <- a$params %||% list()
    for (f in names(b$params %||% list()))
      p[[f]] <- utils::modifyList(p[[f]] %||% list(), b$params[[f]])
    out$params <- p
  }
  # `writers` is an UNNAMED list of functions: modifyList() recurses into it and
  # silently drops it (no names to copy), so combine the two lists explicitly.
  if (!is.null(a$writers) || !is.null(b$writers))
    out$writers <- c(a$writers %||% list(), b$writers %||% list())
  out
}

# Rebuild a config by applying a scenario's overrides to a base config.
.sv_apply_scenario <- function(base, sc) {
  args <- .sv_merge_ov(unclass(base), sc$overrides)
  # A-BLK review round: a scenario that clears weather_block clears the base's
  # weather_pool with it (the pool means nothing without the block), unless
  # the scenario sets a pool itself
  ov_names <- names(sc$overrides)
  if ("weather_block" %in% ov_names && is.null(sc$overrides$weather_block) &&
      ! "weather_pool" %in% ov_names)
    args$weather_pool <- NULL
  args$scenario <- sc$name
  attr(args, "class") <- NULL
  # Derived fields (the pinning posture) are recomputed by sv_config(); they
  # are not arguments, and passing them back errors on "unused argument".
  args$posture <- NULL
  do.call(sv_config, args)
}

#' Define a scenario
#'
#' A scenario is a named bundle of overrides applied to a base [sv_config()].
#' The `...` are any `sv_config()` arguments that should differ for this
#' scenario -- e.g. `mgmt =` (a cull regime), `params = list("simcon.prm" =
#' list(ipopfix = ...))` (self-regulation), `params = list("climchg.prm" = ...)`
#' (climate), `horizon =`, `resolution =`.
#'
#' @param name Scenario label (stamped on outputs, used in the run-id).
#' @param ... Overrides (named `sv_config()` arguments).
#' @return An `sv_scenario` object.
#' @seealso [sv_scenario_grid()], [sv_run_scenarios()]
#' @examples
#' sv_scenario("no_cull", mgmt = NULL)
#' sv_scenario("long", horizon = 240)
#' @export
sv_scenario <- function(name, ...) {
  structure(list(name = name, overrides = list(...)), class = "sv_scenario")
}

#' @export
print.sv_scenario <- function(x, ...) {
  cat(sprintf("<sv_scenario> %s\n", x$name))
  cat(sprintf("  overrides: %s\n",
              if (length(x$overrides)) paste(names(x$overrides), collapse = ", ")
              else "(none)"))
  invisible(x)
}

#' Build a grid of scenarios by crossing axes
#'
#' Crosses one or more named axes into the full factorial of scenarios. Each axis
#' is a **named list** mapping a level label to that level's overrides (a list of
#' [sv_scenario()]-style arguments). The scenario name is the level labels joined
#' by `.sep`; overrides from each chosen level are merged (`params` deep-merged).
#'
#' @param ... Named axes; each a named list `level_label = list(<overrides>)`.
#' @param .sep Separator joining level labels into the scenario name (default
#'   `"_"`).
#' @return A list of `sv_scenario` objects.
#' @seealso [sv_scenario()], [sv_run_scenarios()]
#' @examples
#' \dontrun{
#' sv_scenario_grid(
#'   cull    = list(none = list(mgmt = NULL),
#'                  mvp  = list(mgmt = mvp_actions)),
#'   horizon = list(`10yr` = list(horizon = 120),
#'                  `20yr` = list(horizon = 240)))
#' }
#' @export
sv_scenario_grid <- function(..., .sep = "_") {
  axes <- list(...)
  if (!length(axes) || is.null(names(axes)) || any(!nzchar(names(axes))))
    stop("supply one or more *named* axes", call. = FALSE)
  if (any(vapply(axes, function(a) is.null(names(a)), logical(1))))
    stop("each axis must be a named list (level label -> overrides)", call. = FALSE)

  grid <- expand.grid(lapply(axes, names), stringsAsFactors = FALSE,
                      KEEP.OUT.ATTRS = FALSE)
  lapply(seq_len(nrow(grid)), function(i) {
    ov <- list()
    for (a in names(axes)) ov <- .sv_merge_ov(ov, axes[[a]][[grid[i, a]]])
    nm <- paste(unlist(grid[i, , drop = FALSE], use.names = FALSE), collapse = .sep)
    do.call(sv_scenario, c(list(name = nm), ov))
  })
}

#' Run a set of scenarios (optionally as seed ensembles)
#'
#' Applies each scenario to `base` and runs it. With `seeds`, every scenario is
#' run across the **same** seed set (paired comparison: scenario A seed 7 and
#' scenario B seed 7 see identical weather); without `seeds`, each scenario is a
#' single run using the base/scenario seed. Returns one row per run; the combined
#' tidy outputs (row-bound across scenarios and seeds via the `scenario`/`seed`
#' columns) are attached as `attr(, "data")` when `tidy = TRUE`.
#'
#' @param base A base [sv_config()].
#' @param scenarios An `sv_scenario` or a list of them (e.g. from
#'   [sv_scenario_grid()]).
#' @param seeds Optional integer seed vector for replicate ensembles.
#' @param workers Max concurrent model processes (passed to [sv_run_ensemble()]).
#' @param tidy Load and attach the combined tidy outputs (default `TRUE`).
#' @param overwrite Overwrite existing run directories.
#' @param quiet Suppress per-run messages.
#' @param geotiffs If `TRUE`, also build per-variable GeoTIFFs for each run
#'   (needs `terra`; default `FALSE` -- use [sv_extract_geotiffs()] later).
#' @param progress If `TRUE` (default when interactive), show a finished-run
#'   count + elapsed spinner (capture-free). Suppressed by `quiet`.
#' @return A tibble (one row per run): `scenario`, `seed`, `run_id`, `status`
#'   (the model's exit code), `complete` (`TRUE` only if the run passed the same
#'   completion check as [sv_run()]: exit 0, a `Done!` line in `run.log`, and the
#'   final requested month reached), `reason` (why an incomplete run failed; `""`
#'   when complete), `elapsed`, `run_dir`, `out_dir` (each complete run's
#'   `native/` folder); with `attr(, "data")` the combined long table of the
#'   complete runs when `tidy = TRUE`. A bare Fortran `stop` exits 0, so read
#'   `complete`, not `status`. Each complete run is post-processed into the same
#'   structured folder as [sv_run()]; an incomplete run keeps the raw layout.
#' @seealso [sv_scenario_grid()], [sv_run_ensemble()], [sv_extract_geotiffs()]
#' @export
sv_run_scenarios <- function(base, scenarios, seeds = NULL, workers = NULL,
                             tidy = TRUE, overwrite = FALSE, quiet = FALSE,
                             geotiffs = FALSE, progress = interactive()) {
  stopifnot(inherits(base, "sv_config"))
  if (inherits(scenarios, "sv_scenario")) scenarios <- list(scenarios)
  if (!is.null(seeds)) .sv_check_seed(seeds)

  # one spec per run (scenario x seed); all run together in the shared pool
  specs <- list()
  for (sc in scenarios) {
    cfg0 <- .sv_apply_scenario(base, sc)
    if (is.null(seeds)) {
      specs[[length(specs) + 1L]] <- list(cfg = cfg0, scenario = sc$name,
                                          seed = cfg0$seed %||% NA_integer_)
    } else {
      for (s in seeds) {
        cfg <- cfg0; cfg$seed <- s
        specs[[length(specs) + 1L]] <- list(cfg = cfg, scenario = sc$name, seed = s)
      }
    }
  }
  r <- .sv_run_many(lapply(specs, `[[`, "cfg"), workers = workers,
                    quiet = quiet, overwrite = overwrite,
                    postprocess = TRUE, geotiffs = geotiffs, progress = progress)
  res <- tibble::tibble(
    scenario = vapply(specs, `[[`, character(1), "scenario"),
    seed     = vapply(specs, function(s) as.numeric(s$seed), numeric(1)),
    run_id   = vapply(r, `[[`, character(1), "run_id"),
    status   = vapply(r, `[[`, integer(1),   "status"),
    # A-2: exit status alone cannot tell an aborted run from a finished one (a
    # bare Fortran `stop` exits 0); report the D-187 verdict beside it, as
    # sv_run_ensemble() does
    complete = vapply(r, function(x) isTRUE(x$verdict$ok), logical(1)),
    reason   = vapply(r, function(x) x$verdict$reason %||% "no verdict", character(1)),
    elapsed  = vapply(r, `[[`, numeric(1),   "elapsed"),
    run_dir  = vapply(r, `[[`, character(1), "run_dir"),
    out_dir  = vapply(r, `[[`, character(1), "out_dir"))
  if (tidy)
    attr(res, "data") <- purrr::list_rbind(lapply(seq_along(r), function(i)
      .sv_load_result(r[[i]], specs[[i]]$scenario, specs[[i]]$seed)))
  res
}
