# =============================================================================
# calibrate.R  --  the calibration / sensitivity engine.
#
#   sv_response()    build a response extractor from a tidy frame
#   sv_pattern()     build a POM acceptance criterion (output within a range)
#   sv_sensitivity() one-at-a-time sensitivity: relative-sensitivity index
#                    (dR/R0)/(dP/P0) for a perturbed parameter (Weisberg &
#                    Coughenour 2003)
#   sv_calibrate()   pattern-oriented calibration: sample parameter sets, run,
#                    keep the "behavioural" sets that pass all patterns
#
# One core: perturb parameter(s) via sv_config `params` overrides -> run ->
# extract/score the tidy outputs. Each parameter spec is
# `list(file=, key=, ...)` naming a namelist deck file + key. The model run is
# pluggable via `runner` (default = sv_run + sv_load) so the scoring logic is
# testable and a surrogate/cache can be substituted. Runs are sequential
# (the model is slow -- use the 500 m grid; parallel sweeps are a future add).
#
# Analysis-facing => tidyverse.
# =============================================================================

# Evaluate a list of configs -> a list of tidy frames (NULL for failed runs).
# Default: run them in parallel via the shared pool (.sv_run_many). A supplied
# `runner` (function(config)->tidy) overrides this -- used for tests/surrogates.
.sv_eval_configs <- function(configs, runner = NULL, workers = NULL,
                             quiet = FALSE) {
  if (!is.null(runner)) return(lapply(configs, runner))
  r <- .sv_run_many(configs, workers = workers, quiet = quiet)
  lapply(seq_along(configs), function(i)
    .sv_load_result(r[[i]], configs[[i]]$scenario,
                    configs[[i]]$seed %||% NA_integer_))
}

# Relative sensitivity index (dR/R0)/(dP/P0).
.sv_rel_sensitivity <- function(R, R0, P, P0) {
  if (is.na(R) || is.na(R0) || R0 == 0 || P0 == 0 || P == P0) return(NA_real_)
  ((R - R0) / R0) / ((P - P0) / P0)
}

# Latin-hypercube sample in [0,1]^k (n strata per dimension).
.sv_lhs <- function(n, k) {
  m <- matrix(0, n, k)
  for (j in seq_len(k)) m[, j] <- (sample.int(n) - stats::runif(n)) / n
  m
}

# Sample a named list of param specs (each list(min=, max=)) -> data frame n x k.
.sv_sample_params <- function(params, n, design) {
  k <- length(params)
  u <- switch(design,
              random = matrix(stats::runif(n * k), n, k),
              lhs    = .sv_lhs(n, k))
  df <- as.data.frame(lapply(seq_len(k), function(j)
    params[[j]]$min + u[, j] * (params[[j]]$max - params[[j]]$min)))
  names(df) <- names(params)
  df
}

# Apply a (file,key)->value override to a base config.
.sv_set_param <- function(config, file, key, value) {
  config$params[[file]] <- utils::modifyList(config$params[[file]] %||% list(),
                                             stats::setNames(list(value), key))
  config
}

#' Build a response extractor
#'
#' Returns a `function(data)` that pulls a single summary number out of a tidy
#' [sv_load()] frame -- the response variable for [sv_sensitivity()].
#'
#' @param variable The `variable` label to summarise.
#' @param stat Summary function name (default `"max"`; e.g. `"mean"`, `"min"`).
#' @param block Optional `block` filter (e.g. `"North"`).
#' @return A function of a tidy frame returning a numeric scalar.
#' @seealso [sv_sensitivity()], [sv_pattern()]
#' @export
sv_response <- function(variable, stat = "max", block = NULL) {
  force(variable); force(stat); force(block)
  function(data) {
    if (is.null(data)) return(NA_real_)
    d <- data[data$variable == variable, , drop = FALSE]
    if (!is.null(block)) d <- d[d$block == block, , drop = FALSE]
    if (!nrow(d)) return(NA_real_)
    match.fun(stat)(d$value, na.rm = TRUE)
  }
}

#' Build a pattern-oriented acceptance criterion
#'
#' Returns a `function(data)` that tests whether a summary of a tidy [sv_load()]
#' frame falls within `[lower, upper]` -- a POM "pattern" filter for
#' [sv_calibrate()] (Grimm & Railsback). Combine several weak patterns.
#'
#' @param variable The `variable` label to test.
#' @param lower,upper Acceptance bounds on the summary (default unbounded).
#' @param stat Summary function name (default `"mean"`).
#' @param block Optional `block` filter.
#' @return A function of a tidy frame returning `TRUE`/`FALSE`.
#' @seealso [sv_calibrate()], [sv_response()]
#' @export
sv_pattern <- function(variable, lower = -Inf, upper = Inf, stat = "mean",
                       block = NULL) {
  force(variable); force(lower); force(upper); force(stat); force(block)
  function(data) {
    if (is.null(data)) return(FALSE)
    d <- data[data$variable == variable, , drop = FALSE]
    if (!is.null(block)) d <- d[d$block == block, , drop = FALSE]
    if (!nrow(d)) return(FALSE)
    s <- match.fun(stat)(d$value, na.rm = TRUE)
    !is.na(s) && s >= lower && s <= upper
  }
}

#' One-at-a-time parameter sensitivity
#'
#' Perturbs a single deck parameter and reports the **relative sensitivity index**
#' `(dR/R0)/(dP/P0)` of a chosen response: the fractional response change per
#' fractional parameter change (Weisberg & Coughenour 2003). Runs a baseline plus
#' one run per perturbed level.
#'
#' @param base A base [sv_config()].
#' @param file,key The deck file and namelist key to perturb (via `params`).
#' @param response A `function(data)` returning the response scalar (see
#'   [sv_response()]).
#' @param values Explicit parameter levels to test; if `NULL`, uses
#'   `base_value * (1 +/- delta)`.
#' @param delta Fractional perturbation when `values` is `NULL` (default `0.1`).
#' @param base_value The unperturbed parameter value; if `NULL`, read from the
#'   deck.
#' @param runner Advanced/testing: a `function(config)` returning a tidy frame
#'   (default runs the model in parallel via the shared pool + [sv_load()]).
#' @param workers Max concurrent model processes (default: physical core count).
#' @param quiet Suppress per-run messages.
#' @return A tibble: `parameter`, `value`, `response`, `rel_sensitivity`; with the
#'   baseline value/response in attributes.
#' @seealso [sv_response()], [sv_calibrate()]
#' @export
sv_sensitivity <- function(base, file, key, response, values = NULL, delta = 0.1,
                           base_value = NULL, runner = NULL, workers = NULL,
                           quiet = FALSE) {
  stopifnot(inherits(base, "sv_config"), is.function(response))
  p0 <- base_value %||% sv_get_parm(sv_read_parm(file.path(base$parm_dir, file)), key)[1]
  if (is.null(values)) values <- p0 * c(1 - delta, 1 + delta)

  base_cfg <- base; base_cfg$scenario <- sprintf("sens-%s-base", key)
  pert <- lapply(values, function(v) {
    cfg <- .sv_set_param(base, file, key, v)
    cfg$scenario <- sprintf("sens-%s-%s", key, signif(v, 6)); cfg
  })
  datas <- .sv_eval_configs(c(list(base_cfg), pert), runner, workers, quiet)
  R0 <- response(datas[[1L]])
  rows <- lapply(seq_along(values), function(i) {
    R <- response(datas[[i + 1L]])
    tibble::tibble(parameter = key, value = values[i], response = R,
                   rel_sensitivity = .sv_rel_sensitivity(R, R0, values[i], p0))
  })
  out <- dplyr::bind_rows(rows)
  attr(out, "base_value") <- p0
  attr(out, "base_response") <- R0
  out
}

#' Build a weighted multi-target calibration objective
#'
#' Returns a `function(data)->loss` that scores a tidy [sv_load()] frame against a
#' set of observed targets -- the weighted sum of squared (optionally relative)
#' errors. Pass it to [sv_calibrate()] for objective-function calibration
#' (minimise the loss) alongside, or instead of, POM patterns.
#'
#' @param targets A named list of target specs, each `list(response=, observed=,
#'   weight=, scale=)`: `response` a `function(data)->scalar` (see [sv_response()]),
#'   `observed` the field value to match, `weight` its relative importance
#'   (default 1), and `scale` the error denominator (default: `abs(observed)` when
#'   `relative`, else 1).
#' @param relative If `TRUE` (default) errors are relative (`(pred-obs)/|obs|`), so
#'   targets on different scales are comparable; if `FALSE`, absolute.
#' @return A `function(data)` returning the scalar loss (`NA` if any target's
#'   prediction is missing).
#' @seealso [sv_calibrate()], [sv_response()]
#' @export
sv_objective <- function(targets, relative = TRUE) {
  force(targets); force(relative)
  function(data) {
    if (is.null(data)) return(NA_real_)
    terms <- vapply(targets, function(t) {
      pred <- t$response(data)
      if (!is.finite(pred) || !is.finite(t$observed)) return(NA_real_)
      denom <- t$scale %||% (if (relative && t$observed != 0) abs(t$observed) else 1)
      (t$weight %||% 1) * ((pred - t$observed) / denom)^2
    }, numeric(1))
    if (anyNA(terms)) NA_real_ else sum(terms)
  }
}

#' Pattern-oriented and/or objective-function calibration
#'
#' Samples parameter sets over their ranges (LHS / random), runs the model for
#' each, and scores them: keeps the **behavioural** sets that satisfy every POM
#' `pattern` (Monte-Carlo filtering, Grimm & Railsback) and/or ranks them by an
#' `objective` loss ([sv_objective()]). Each parameter is a *spec* applied via the
#' positional/namelist/writer dispatch, so it perturbs any deck file (not just the
#' namelist `simcon.prm`). Memory-safe: one model output frame is scored and
#' discarded at a time. Sampling uses R's RNG (`set.seed()` for reproducibility).
#'
#' @param base A base [sv_config()].
#' @param params A named list of parameter specs, each `list(file=, min=, max=,
#'   ...)` with a locator (`tag`/`element` for positional, `key` for namelist) --
#'   e.g. from the calibration registry.
#' @param patterns A named list of acceptance criteria (`function(data)->logical`,
#'   see [sv_pattern()]); optional if an `objective` is given.
#' @param objective Optional loss function (see [sv_objective()]); results gain a
#'   `loss` column and are sorted ascending.
#' @param n Number of parameter sets to sample (default 30).
#' @param design `"lhs"` (default) or `"random"`.
#' @param workers Max concurrent model processes (default: physical core count).
#' @param runner Advanced/testing: a `function(config)` returning a tidy frame
#'   (default runs the model sets in parallel via the shared pool).
#' @param quiet Suppress per-run messages.
#' @return A tibble: one row per sampled set with the sampled parameter columns,
#'   plus (if `patterns`) a logical column per pattern + `n_passed` + `behavioural`,
#'   plus (if `objective`) a `loss` column (sorted by it).
#' @seealso [sv_objective()], [sv_pattern()], [sv_sensitivity()]
#' @export
sv_calibrate <- function(base, params, patterns = list(), objective = NULL, n = 30,
                         design = c("lhs", "random"), workers = NULL,
                         runner = NULL, quiet = FALSE) {
  stopifnot(inherits(base, "sv_config"), length(params) > 0L)
  if (length(patterns) == 0L && is.null(objective))
    stop("supply `patterns` and/or an `objective`", call. = FALSE)
  design <- match.arg(design)
  if (length(patterns) && is.null(names(patterns)))
    names(patterns) <- paste0("pattern", seq_along(patterns))

  samp <- .sv_sample_params(params, n, design)
  configs <- lapply(seq_len(n), function(i) {
    cfg <- base
    for (pn in names(params)) cfg <- .sv_apply_param(cfg, params[[pn]], samp[[pn]][i])
    cfg$scenario <- sprintf("calib-%03d", i); cfg
  })
  if (is.null(runner)) res <- .sv_run_many(configs, workers = workers, quiet = quiet)
  get_data <- function(i) if (!is.null(runner)) runner(configs[[i]])
              else .sv_load_result(res[[i]], configs[[i]]$scenario, NA_integer_)

  rows <- lapply(seq_len(n), function(i) {
    d <- get_data(i)
    row <- samp[i, , drop = FALSE]
    if (length(patterns)) {
      passes <- vapply(patterns, function(f) isTRUE(f(d)), logical(1))
      row <- cbind(row, as.data.frame(as.list(passes)),
                   n_passed = sum(passes), behavioural = all(passes))
    }
    if (!is.null(objective)) row$loss <- objective(d)
    rm(d); row
  })
  out <- tibble::as_tibble(dplyr::bind_rows(rows))
  if (!is.null(objective)) out <- out[order(out$loss), ]
  out
}
