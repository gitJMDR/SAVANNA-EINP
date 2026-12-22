# =============================================================================
# sensitivity_global.R  --  global sensitivity analysis over the science deck.
#
#   sv_morris()  Morris elementary-effects screening (mu*, sigma) -- a cheap
#                first pass that ranks which parameters matter (Morris 1991;
#                Campolongo et al. 2007).
#   sv_sobol()   Sobol variance-based first-order + total indices (Saltelli 2010
#                sampling; Jansen total-effect estimator) -- quantifies main vs
#                interaction effects for the screened-in survivors.
#
# Both perturb ANY deck parameter -- not just the namelist `simcon.prm`. Each
# parameter is a *spec* that says where it lives and how to set it:
#
#   list(file=, type=c("positional","namelist","writer"), min=, max=, ...)
#     positional: tag=, block=, occurrence=, element=   (-> sv_pos_override)
#     namelist:   key=                                  (-> config$params)
#     writer:     fn=function(value)->writer-closure     (custom, e.g. a global
#                 curve-number multiplier across the soil.prm table)
#
# This is the piece the OAT-only sv_sensitivity() could not do (it edits namelist
# keys; every science file is positional -- see parm_pos.R). The design/evaluate
# split (an `evaluate=` hook) keeps the index math unit-testable with a surrogate
# function, exactly as calibrate.R's `runner=` does for the model run.
#
# Analysis-facing => tidyverse for the summaries; the run plumbing reuses
# calibrate.R's .sv_eval_configs (the shared parallel pool) + sv_load.
# =============================================================================


# ---- parameter-spec dispatch ------------------------------------------------

# Read a spec's current (baseline) value from a parm directory.
.sv_param_baseline <- function(parm_dir, spec) {
  type <- spec$type %||% "namelist"
  switch(type,
    positional = sv_get_pos(file.path(parm_dir, spec$file), spec$tag,
                            spec$block, spec$occurrence %||% 1L, spec$element)[1],
    namelist   = sv_get_parm(sv_read_parm(file.path(parm_dir, spec$file)),
                             spec$key)[spec$element %||% 1L],
    writer     = spec$baseline %||% NA_real_,
    stop("unknown spec type: ", type, call. = FALSE))
}

# Apply a spec=value perturbation to a config (returns the updated config).
# Namelist edits ride config$params; positional/writer edits ride config$writers
# (run.R step 8) -- so the validated run engine is untouched.
.sv_apply_param <- function(config, spec, value) {
  type <- spec$type %||% "namelist"
  if (type == "namelist") {
    config$params[[spec$file]] <- utils::modifyList(
      config$params[[spec$file]] %||% list(),
      stats::setNames(list(value), spec$key))
    return(config)
  }
  w <- switch(type,
    positional = sv_pos_override(spec$file, spec$tag, value, spec$block,
                                 spec$occurrence %||% 1L, spec$element),
    writer     = spec$fn(value),
    stop("unknown spec type: ", type, call. = FALSE))
  config$writers <- c(config$writers %||% list(), list(w))
  config
}

# Run a design matrix (rows = parameter sets) through the model and return an
# (nrow x nresp) matrix of response values -- computed ONE run at a time so only a
# single tidy frame is in memory at once (an unattended 150-400-run sweep at a
# decadal horizon would otherwise hold many GB of frames). `responses` is a named
# list of function(tidy_frame)->scalar; all are extracted from the same runs.
.sv_run_design_responses <- function(base, params, values, responses,
                                     label = "ga", workers = NULL, quiet = FALSE) {
  configs <- lapply(seq_len(nrow(values)), function(i) {
    cfg <- base
    for (pn in names(params)) cfg <- .sv_apply_param(cfg, params[[pn]], values[i, pn])
    cfg$scenario <- sprintf("%s-%04d", label, i)
    cfg
  })
  res <- .sv_run_many(configs, workers = workers, quiet = quiet)
  ymat <- matrix(NA_real_, nrow(values), length(responses),
                 dimnames = list(NULL, names(responses)))
  for (i in seq_along(configs)) {
    d <- .sv_load_result(res[[i]], configs[[i]]$scenario, NA_integer_)
    for (rn in names(responses)) ymat[i, rn] <- responses[[rn]](d)
    rm(d)
  }
  ymat
}

# Map a unit [0,1]^k design to actual values per spec (min/max linear).
.sv_unit_to_values <- function(unit, params) {
  v <- vapply(seq_along(params), function(j)
    params[[j]]$min + unit[, j] * (params[[j]]$max - params[[j]]$min),
    numeric(nrow(unit)))
  colnames(v) <- names(params)
  v
}


# ---- Morris elementary effects ----------------------------------------------

# One Morris trajectory in unit space: a (k+1) x k matrix where consecutive rows
# differ in exactly one coordinate by +/-delta, plus the order coords changed.
.sv_morris_traj <- function(k, levels) {
  delta <- levels / (2 * (levels - 1))
  grid  <- seq(0, 1 - delta, by = 1 / (levels - 1))   # feasible base values
  x <- matrix(0, k + 1L, k)
  x[1, ] <- sample(grid, k, replace = TRUE)
  perm <- sample.int(k)
  dir  <- sample(c(-1, 1), k, replace = TRUE)
  for (j in seq_len(k)) {
    x[j + 1L, ] <- x[j, ]
    d <- perm[j]
    step <- dir[d] * delta
    if (x[j, d] + step > 1 || x[j, d] + step < 0) step <- -step
    x[j + 1L, d] <- x[j, d] + step
  }
  list(x = x, perm = perm)
}

# Elementary-effects summary for one response vector `y` over the stacked
# trajectories (returns a tibble parameter/mu_star/mu/sigma + the EE matrix).
.sv_morris_summary <- function(y, trajs, unit, params) {
  k <- length(params); r <- length(trajs)
  ee <- matrix(NA_real_, r, k, dimnames = list(NULL, names(params)))
  row0 <- 0L
  for (t in seq_len(r)) {
    tr <- trajs[[t]]; rows <- row0 + seq_len(k + 1L)
    yt <- y[rows]; xt <- unit[rows, , drop = FALSE]
    for (j in seq_len(k)) {
      d <- tr$perm[j]
      du <- xt[j + 1L, d] - xt[j, d]                 # +/-delta in unit space
      ee[t, d] <- (yt[j + 1L] - yt[j]) / du
    }
    row0 <- row0 + (k + 1L)
  }
  out <- tibble::tibble(
    parameter = names(params),
    mu_star = colMeans(abs(ee), na.rm = TRUE),
    mu      = colMeans(ee, na.rm = TRUE),
    sigma   = apply(ee, 2, stats::sd, na.rm = TRUE))
  attr(out, "ee") <- ee
  out
}

#' Morris elementary-effects sensitivity screening
#'
#' A cheap global screening that ranks parameters by influence using `r`
#' randomised one-step trajectories through the parameter grid (Morris 1991;
#' Campolongo et al. 2007). Reports, per parameter, `mu_star` (mean absolute
#' elementary effect -- overall influence), `mu` (mean signed effect -- direction)
#' and `sigma` (sd of effects -- nonlinearity/interaction). Total model runs =
#' `r*(k+1)`, shared across all responses. Perturbs any deck parameter via its
#' spec (positional/namelist/writer).
#'
#' @param base A base [sv_config()].
#' @param params Named list of parameter specs; each must carry `min`/`max` plus
#'   its locator (see file header). Names label the output.
#' @param response Either a single `function(tidy_frame)->scalar` (see
#'   [sv_response()]) or a **named list** of such functions -- in the list case
#'   every response is computed from the SAME model runs and the result gains a
#'   `response` column. Ignored when `evaluate` is supplied.
#' @param r Number of trajectories (default 10; 8-20 typical).
#' @param levels Number of grid levels `p` (default 4; even is conventional).
#' @param evaluate Advanced/testing: a `function(value_matrix)->numeric` mapping a
#'   design (rows = sets, named cols = params, ACTUAL values) to responses,
#'   bypassing the model. Default runs the model in parallel + applies `response`.
#' @param workers,quiet Passed to the run pool.
#' @return A tibble: `parameter`, `mu_star`, `mu`, `sigma` (and `response` when
#'   `response` is a named list), ranked by `mu_star` within response. The raw
#'   elementary-effects matrix is in `attr(, "ee")` (single-response case).
#' @seealso [sv_sobol()], [sv_sensitivity()]
#' @export
sv_morris <- function(base, params, response = NULL, r = 10, levels = 4,
                      evaluate = NULL, workers = NULL, quiet = FALSE) {
  stopifnot(length(params) >= 1L, levels >= 2L, r >= 1L)
  k <- length(params)
  trajs <- lapply(seq_len(r), function(i) .sv_morris_traj(k, levels))
  unit <- do.call(rbind, lapply(trajs, `[[`, "x"))
  values <- .sv_unit_to_values(unit, params)

  # surrogate path: evaluate() returns the response vector directly
  if (!is.null(evaluate)) {
    s <- .sv_morris_summary(evaluate(values), trajs, unit, params)
    return(s[order(-s$mu_star), ])
  }

  # model path: run the design ONCE (memory-safe), extract each response
  single <- is.function(response)
  resp_list <- if (single) list(value = response) else response
  stopifnot(is.list(resp_list), length(resp_list) > 0L, !is.null(names(resp_list)))
  ymat <- .sv_run_design_responses(base, params, values, resp_list, "morris",
                                   workers, quiet)
  parts <- lapply(colnames(ymat), function(rn) {
    s <- .sv_morris_summary(ymat[, rn], trajs, unit, params)
    s <- s[order(-s$mu_star), ]
    if (!single) s$response <- rn
    s
  })
  dplyr::bind_rows(parts)
}


# ---- Sobol indices (Saltelli 2010 / Jansen) ---------------------------------

#' Sobol variance-based sensitivity indices
#'
#' First-order (`S`) and total-effect (`S_total`) Sobol indices via Saltelli
#' (2010) cross-sampling and the Jansen (1999) total-effect estimator. Quantifies
#' each parameter's share of output variance acting alone (`S`) versus including
#' all its interactions (`S_total`); a large `S_total - S` flags interaction.
#' Total model runs = `n * (k + 2)`. Best run on the handful of parameters that
#' survive [sv_morris()] screening.
#'
#' @param base A base [sv_config()].
#' @param params Named list of parameter specs with `min`/`max` + locator.
#' @param response A single `function(tidy_frame)->scalar` or a **named list** of
#'   such functions (all computed from the same runs, adding a `response` column);
#'   ignored when `evaluate` set.
#' @param n Base sample size (default 64); cost is `n*(k+2)` runs.
#' @param design `"lhs"` (default) or `"random"` for the A/B matrices.
#' @param evaluate Advanced/testing surrogate (see [sv_morris()]).
#' @param workers,quiet Passed to the run pool.
#' @return A tibble (one row per parameter, per response): `parameter`, `S` (first
#'   order), `S_total` (and `response` for a named list), ranked by `S_total`.
#' @seealso [sv_morris()], [sv_calibrate()]
#' @export
sv_sobol <- function(base, params, response = NULL, n = 64,
                     design = c("lhs", "random"), evaluate = NULL,
                     workers = NULL, quiet = FALSE) {
  stopifnot(length(params) >= 1L, n >= 2L)
  design <- match.arg(design)
  k <- length(params)
  smp <- function() switch(design, lhs = .sv_lhs(n, k),
                           random = matrix(stats::runif(n * k), n, k))
  A <- smp(); B <- smp()

  # AB_i = A with column i replaced by B's column i
  mats <- c(list(A = A, B = B),
            stats::setNames(lapply(seq_len(k), function(i) {
              M <- A; M[, i] <- B[, i]; M }), paste0("AB", seq_len(k))))
  unit <- do.call(rbind, mats)
  values <- .sv_unit_to_values(unit, params)

  single <- is.null(evaluate) && is.function(response)
  ymat <- if (!is.null(evaluate)) matrix(evaluate(values), ncol = 1,
                                         dimnames = list(NULL, "value"))
          else .sv_run_design_responses(
            base, params, values,
            if (single) list(value = response) else response, "sobol", workers, quiet)

  blkidx <- function(name) {
    off <- switch(name, A = 0L, B = n,
                  n + as.integer(sub("AB", "", name)) * n)
    off + seq_len(n)
  }
  iA <- blkidx("A"); iB <- blkidx("B")
  one_response <- function(y) {
    fA <- y[iA]; fB <- y[iB]; vtot <- stats::var(c(fA, fB))
    s <- dplyr::bind_rows(lapply(seq_len(k), function(i) {
      fABi <- y[blkidx(paste0("AB", i))]
      tibble::tibble(parameter = names(params)[i],
                     S = mean(fB * (fABi - fA)) / vtot,        # Saltelli 2010
                     S_total = mean((fA - fABi)^2) / (2 * vtot)) # Jansen 1999
    }))
    s <- s[order(-s$S_total), ]; attr(s, "var") <- vtot; s
  }
  if (ncol(ymat) == 1L) return(one_response(ymat[, 1]))
  dplyr::bind_rows(lapply(colnames(ymat), function(rn) {
    s <- one_response(ymat[, rn]); s$response <- rn; s
  }))
}
