# =============================================================================
# workflows.R  --  L4 scientific workflows (the analyses ecologists run).
#
#   sv_carrying_capacity() closed no-removal stochastic ensemble -> equilibrium
#                          population distribution per herd (ECC)
#   sv_harvest_scenarios() run removal regimes (sv_mgmt_*) -> equilibrium pop
#                          per scenario x herd
#   sv_climate_change()    run climate deltas (climchg.prm) -> veg-community
#                          summary per scenario (+ data for ECC etc.)
#   sv_validate()          observed-vs-predicted panel (paired t, regression
#                          R2/slope-CI, modelling efficiency) + y=x plot
#
# The run-based workflows accept a precomputed `data` (a combined tidy frame) to
# re-summarise without re-running -- which also makes their summary logic
# testable without the model. Built on the run/scenario/ensemble engine and the
# tidy bridge. Analysis-facing => tidyverse.
# =============================================================================

# Trailing-window equilibrium: annual peak per seed -> distribution per
# scenario x variable over the last `years`.
.sv_equilibrium <- function(data, var_prefix, years, file = "pop.out") {
  d <- data[grepl(paste0("^", var_prefix), data$variable), , drop = FALSE]
  if (!is.null(file) && "file" %in% names(d)) d <- d[d$file == file, , drop = FALSE]
  d <- d[!is.na(d$year), , drop = FALSE]
  if (!nrow(d)) return(tibble::tibble())
  win <- d[d$year > max(d$year) - years, , drop = FALSE]
  by1 <- intersect(c("scenario", "seed", "variable", "year"), names(win))
  annual <- sv_summarise(win, by = by1, stats = "max")
  annual$peak <- annual$max
  by2 <- intersect(c("scenario", "variable"), names(annual))
  dplyr::summarise(annual,
                   mean = mean(.data$peak, na.rm = TRUE),
                   sd   = stats::sd(.data$peak, na.rm = TRUE),
                   min  = min(.data$peak, na.rm = TRUE),
                   max  = max(.data$peak, na.rm = TRUE),
                   .by = dplyr::all_of(by2)) |>
    .sv_carry_run_is(annual, by2)
}

# The herds a workflow frees when the user does not say: those `base` leaves free,
# by its own params or else by its deck (I-7). In v7 the deck frees the two bison
# herds and holds the elk at the counts (KF-27), as every other run does unless
# the user chooses.
.sv_base_free <- function(base) {
  ipopfix <- base$params[["simcon.prm"]]$ipopfix %||% .sv_deck_ipopfix(base$parm_dir)
  if (! length(ipopfix))
    stop("the deck of `base` does not say which herds are free (ipopfix in simcon.prm, ",
         base$parm_dir, "). Name them with `simulate`.", call. = FALSE)
  free <- which(ipopfix == 0L)
  if (! length(free))
    stop("no herd is free in `base`: every number would be the input. Choose herds with ",
         "`simulate`, for example 1:2 for the two bison herds (sv_herds() lists them).", call. = FALSE)
  free
}

# ... and `ipopfix` for the user's choice, or for those: 0 free, 1 held
.sv_free_these <- function(simulate, base) {
  if (! is.null(simulate) && ! (is.numeric(simulate) && length(simulate) && all(simulate %in% 1:10)))
    stop("`simulate` must be herd numbers from 1 to 10 (sv_herds() lists them), or NULL for the herds that `base` leaves free.", call. = FALSE)
  replace(rep(1L, 10), simulate %||% .sv_base_free(base), 0L)
}

# A-4 (M-376): is the pooled window an equilibrium? Per scenario x herd: how
# many seeds and years were pooled, the trend of the annual peak over the
# window (OLS slope of peak on year, pooled across seeds, as % of the window
# mean per year), and whether any seed is at zero at the last time step of the
# data. Diagnostics, not a gate.
.sv_equilibrium_checks <- function(data, var_prefix, years, file = "pop.out") {
  d <- data[grepl(paste0("^", var_prefix), data$variable), , drop = FALSE]
  if (!is.null(file) && "file" %in% names(d)) d <- d[d$file == file, , drop = FALSE]
  d <- d[!is.na(d$year), , drop = FALSE]
  if (!nrow(d)) return(tibble::tibble())
  if (!"seed" %in% names(d)) d$seed <- NA
  for (k in c("month", "week")) if (!k %in% names(d)) d[[k]] <- 0
  by <- intersect(c("scenario", "variable"), names(d))
  y_end <- max(d$year)

  # annual peak per seed and year, inside the window
  df_peak <-
    d |>
    dplyr::filter(.data$year > y_end - years) |>
    dplyr::summarise(peak = max(.data$value, na.rm = TRUE),
                     .by = dplyr::all_of(c(by, "seed", "year")))

  # trend of the peak over the window, % of the window mean per year
  df_trend <-
    df_peak |>
    dplyr::summarise(
      n_seeds = dplyr::n_distinct(.data$seed),
      n_years = dplyr::n_distinct(.data$year),
      trend_pct_per_yr = if (dplyr::n_distinct(.data$year) < 2L || mean(.data$peak) == 0)
                           NA_real_
                         else unname(stats::coef(stats::lm(peak ~ year))[["year"]]) /
                                mean(.data$peak) * 100,
      .by = dplyr::all_of(by))

  # any seed at zero at its last time step
  df_end <-
    d |>
    dplyr::arrange(.data$year, .data$month, .data$week) |>
    dplyr::summarise(final = dplyr::last(.data$value),
                     .by = dplyr::all_of(c(by, "seed"))) |>
    dplyr::summarise(extinct = any(.data$final <= 0, na.rm = TRUE),
                     .by = dplyr::all_of(by))

  dplyr::left_join(df_trend, df_end, by = by)
}

# Free / fixed / unknown for each pop variable ("Popsz-PlainsBison"), from the
# verified posture (the same ipopfix in every member). No posture: "unknown".
.sv_cc_herd_states <- function(variable, pop_var, postures) {
  if (is.null(postures) || !length(postures)) return(rep("unknown", length(variable)))
  h <- postures[[1]]$herds
  nm <- sub(sprintf("^%s-?", pop_var), "", variable)
  st <- h$state[match(nm, h$name)]
  ifelse(is.na(st), "unknown", st)
}

# Warn, naming the herds, when the equilibrium checks fail. Fixed herds carry
# NA diagnostics, so they are never named.
.sv_warn_equilibrium <- function(checks, trend_tol) {
  if (!nrow(checks)) return(invisible(FALSE))
  ext <- checks$variable[checks$extinct %in% TRUE]
  trd <- checks$variable[! is.na(checks$trend_pct_per_yr) &
                           abs(checks$trend_pct_per_yr) > trend_tol]
  unk <- if ("herd_state" %in% names(checks) && any(checks$herd_state == "unknown"))
           " (free or fixed unknown: no verified posture with supplied data)" else ""
  if (length(ext))
    warning("carrying capacity: herd(s) at zero by the end of the run in at least ",
            "one seed: ", paste(unique(ext), collapse = ", "), unk,
            ". Their pooled window is not an equilibrium.", call. = FALSE)
  if (length(trd))
    warning(sprintf(paste0("carrying capacity: the annual peak still trends by more ",
                           "than %g %% per year over the window for: %s%s. Lengthen ",
                           "the horizon before reading it as an equilibrium."),
                    trend_tol, paste(unique(trd), collapse = ", "), unk), call. = FALSE)
  invisible(length(ext) || length(trd))
}

# The posture the helper asks for, in sv_posture() field names. With block
# weather (A-BLK) it asks for the model's random weather off and the block
# posture from the sidecar instead of random weather from the first month.
.sv_cc_requested <- function(cfg, ipopfix, predators, burden, seed) {
  wx <- if (is.null(cfg$weather_block))
          list(random_weather_from_first_month = TRUE)
        else c(list(random_weather = FALSE, weather = "block",
                    weather_block = as.integer(cfg$weather_block)),
               if (is.null(cfg$weather_pool)) list(weather_pool_rule = "default")
               else list(weather_pool = as.integer(cfg$weather_pool)),
               list(weather_seed = as.integer(seed)))
  req <- c(list(ipopfix = ipopfix), wx, list(
    iburden   = if (burden) 1L else 0L,
    ipredmodl = if (predators) 1L else 0L,
    imgmt     = 0L,
    icull     = rep(0L, 10L),
    months    = as.integer(cfg$horizon),
    seed      = as.integer(seed),
    istatesv  = if (isTRUE(cfg$spinup)) 2L else 0L))
  if (!is.null(cfg$start_year)) req$start_year <- as.integer(cfg$start_year)
  if (!is.null(cfg$resolution)) req$resolution <- as.integer(cfg$resolution)
  req
}

# Stage one member in a scratch folder, read its posture, stop on a mismatch.
.sv_cc_preflight <- function(cfg, seed, requested) {
  cfg$seed <- seed
  cfg$runs_dir <- tempfile("cc_preflight")
  on.exit(unlink(cfg$runs_dir, recursive = TRUE, force = TRUE), add = TRUE)
  # a scratch staging, never run: the runs themselves give the known-flaw warning
  paths <- .sv_flaw_warnings(sv_prepare_run(cfg, run_id = "member", overwrite = TRUE), keep = 0L)
  .sv_cc_verify(sv_posture(paths$parm), requested, sprintf("seed %s (staged)", seed))
}

.sv_cc_verify <- function(posture, requested, what) {
  bad <- .sv_posture_mismatch(requested, posture)
  if (!is.null(bad) && length(posture$weather_problem))    # A-BLK: say why
    bad <- sprintf("%s (%s)", bad, paste(posture$weather_problem, collapse = "; "))
  if (!is.null(bad))
    stop("sv_carrying_capacity(): member ", what, " does not run the requested ",
         "posture -- ", bad, ". Nothing about this ensemble is a carrying capacity ",
         "until that is fixed.", call. = FALSE)
  posture
}

#' Estimate ecological carrying capacity
#'
#' Runs a **closed, no-removal, self-regulating** stochastic-weather ensemble to
#' a long horizon and reports each herd's equilibrium population as a
#' distribution (mean/sd/range of the annual peak over a trailing window across
#' replicates) -- the literature's ECC method (Coughenour 2005; Plumb 2009).
#' Pass `data` (a combined tidy frame) to re-summarise an existing run.
#'
#' @section What it runs, and how it checks:
#' Every member runs with the simulated herds free (`ipopfix = 0`) and the rest
#' fixed to the population file; random weather from the first month (or,
#' with `weather_block`, block-resampled recorded weather); both
#' removal engines off
#' (`imgmt = 0`, `icull = 0`, no management actions); predators off unless
#' `predators = TRUE`; parasite burden off unless `burden = TRUE`. A predator or
#' burden specification carried on `base` is dropped when its switch is off,
#' so it cannot turn its engine back on. Before any model run, each member is
#' staged in a scratch folder and its effective posture ([sv_posture()], read
#' from the staged deck) is compared with the requested one; the helper stops
#' at the first mismatch. After the runs, each complete member's archived deck
#' is checked again. The verified posture is attached as `attr(, "posture")`
#' (one [sv_posture()] per member) and printed.
#'
#' Three consequences of the check. The pre-flight runs any `writers`
#' functions on `base` twice per member (once in the scratch staging, once for
#' the real run), so a writer must give the same result when run again. A
#' `base` whose `params` set a switch the helper requests to something else
#' (for example `istatesv`, which must match `spinup`) now stops with a
#' mismatch. Members that did not complete are not re-checked and, as before,
#' are pooled into the statistic only through whatever data they returned.
#'
#' @section Random weather, and its limits:
#' The helper turns random weather on (see `random_weather` in [sv_config()]).
#' Each simulated year's weather is a whole year drawn at random from the
#' weather file, from the run's start year to the file's last year; each seed
#' decides its own draws, so the replicates follow different weather sequences,
#' and for a seed above 1 the same seed gives the same run (seed 0 asks the
#' model for a new seed each run) (repaired in A-RW, `notes/136`). Limits that
#' remain:
#' - The pool is only the years on the file from the start year on: on the
#'   shipped 1901-2025 file, 43 years for a 1983 start, 26 for 2000 and 11 for
#'   2015, so a late start resamples few years.
#' - The pool is the recent record: for a 1983 start it is about 0.7 °C warmer
#'   than the 1901-2025 mean (3.08 against 2.34 °C) and has fewer dry years
#'   (14 % against 20 %); a 2015 start is also unusually wet (479.5 against
#'   426.8 mm a year) and has only 11 years (`notes/136` §6). A carrying
#'   capacity from this helper is under the weather of the pool's years.
#' - Random weather resamples recorded years; it is not a climate projection.
#' - Years are drawn independently of one another, so multi-year droughts and
#'   wet spells in the record are not reproduced, and each simulated winter
#'   joins the December of one recorded year to the January and February of
#'   another; the model's own carry-over (soil water, snow, biomass) is kept.
#'   To keep runs of consecutive recorded years, pass `weather_block = n`
#'   (see "Block-resampled weather" below).
#' - Random weather is not a hindcast: the fire schedule and recorded removals
#'   stay tied to calendar years while the weather does not.
#' - With the shipped deck, herd numbers in a short ensemble may not respond to
#'   weather at all: in ten-year runs the free bison stayed on a plateau where
#'   condition did not change births or deaths (`notes/136` §8).
#'
#' Results made before A-RW drew from 1901-1943 for a 1983 start and shared
#' their opening years across seeds (`notes/135`); they are not comparable
#' with results made since.
#'
#' @section Block-resampled weather:
#' With `weather_block = n` (A-BLK, `notes/137`) the members run on
#' block-resampled recorded weather instead of the model's random weather:
#' each member's weather is drawn in R, with that member's seed, as runs of
#' `n` consecutive recorded years from the pool (`weather_pool`, by default
#' the start year to the weather file's last year, the same pool the model's
#' random weather uses), with the recorded monthly values unchanged and the
#' model's random weather off. See `weather_block` in [sv_config()] for what
#' it keeps (multi-year droughts and wet spells within a block) and its limits
#' (the wrap from the pool's last year to its first, arbitrary joins between
#' blocks, no within-month jitter; it resamples the record and is not a
#' climate projection). A drought longer than `n` years, or one that straddles
#' the start of a block, is still cut, and every simulated year is an exact
#' recorded year, so over a long horizon the same years recur. The default
#' pool is the recent record (for a 1983 start about 0.7 °C warmer than the
#' 1901-2025 mean, with fewer dry years), not the long-term climate, and is
#' small for a late start (11 years from 2015, 2 from 2024; staging warns
#' below 10 years or below the block length). Seeds must be 2 or more; seed 0
#' stops the staging. The package gives no recommendation for `n`. The
#' pre-flight and post-run checks then ask for the model's random weather
#' off and the block length, pool and member seed recorded in each member's
#' sidecar. The helper's own `weather_block` and `weather_pool` decide the
#' weather: a `weather_block` set on `base` is replaced by them (and dropped
#' when `weather_block = NULL`). The other limits above (the pool is the
#' recent record; not a hindcast; herds may not respond to weather in a short
#' ensemble) apply to block weather too.
#'
#' @section Which carrying capacity:
#' `predators` decides *which* equilibrium you get, and the two answer different
#' questions. With `predators = FALSE` (the default) the wolf/black-bear engine
#' is off and the equilibrium is **forage-limited** -- the Coughenour/Plumb ECC
#' the method above describes, and the number to compare against the literature.
#' With `predators = TRUE` the predator engine must be on in the staged deck
#' (`ipredmodl = 1`, as the default deck ships) and the equilibrium is
#' **predation-limited**: lower, and arguably the more management-relevant
#' number for a park that carries wolves and bears. Neither is wrong; state
#' which one you used when you report it. `burden` works the same way: `FALSE`
#' (default) removes the parasite-burden mortality proxy (`iburden = 0`), so the
#' equilibrium is set by forage alone; `TRUE` keeps the deck's burden and
#' requires `iburden = 1`.
#'
#' @section The statistic:
#' For each seed, the annual peak (the largest value within each year) of each
#' herd over the last `equilibrium_years` years of the run. These peaks are
#' pooled across seeds **and** years: `ecc_mean`, `ecc_sd`, `ecc_min`,
#' `ecc_max` describe that pool, so `ecc_sd` mixes weather variation between
#' seeds with variation between years. Beside them, as diagnostics rather than
#' a gate: `n_seeds` and `n_years` pooled; `trend_pct_per_yr`, the ordinary
#' least-squares slope of the annual peak against year over the window
#' (pooled across seeds), as a percentage of the window mean per year (`NA`
#' with fewer than two years); and `extinct`, `TRUE` if any seed's herd is at
#' zero at the last time step of the data. A warning names the herds that are
#' extinct or whose absolute trend exceeds `trend_tol`: a trending window is
#' not an equilibrium.
#'
#' The diagnostics cover **free herds only**. `herd_state` says whether each
#' herd was `"free"` or `"fixed"` in the verified posture. A herd fixed to the
#' population file replays an input, so its `trend_pct_per_yr` and `extinct`
#' are `NA` and it is never named in the warning. When `data` is supplied
#' there is no verified posture, so `herd_state` is `"unknown"`, the
#' diagnostics are computed for every herd, and the warning says that free or
#' fixed is unknown.
#'
#' @param base A base [sv_config()].
#' @param seeds Replicate seeds (>= 2 each; e.g. 8-20 per the literature).
#' @param simulate Herd indices to simulate dynamics for (see [sv_herds()]). `NULL`
#'   (default): the herds that `base` leaves free, which on the shipped deck are the
#'   two bison herds; the others are held at the numbers in the population file.
#'   Elk are held in this version because free elk did not meet the marks set for
#'   them (known flaw KF-27); `simulate = 1:4` still frees them, with a warning.
#' @param horizon Run length in months (default 600 = 50 years).
#' @param equilibrium_years Trailing window (years) to average (default 20).
#' @param pop_var Population variable prefix (default `"Popsz"`).
#' @param predators Keep the predator engine on? `FALSE` (default) gives the
#'   forage-limited Coughenour ECC; `TRUE` gives a predation-limited carrying
#'   capacity. See "Which carrying capacity" above. Ignored when `data` is given.
#' @param burden Keep the parasite-burden engine on? `FALSE` (default) sets
#'   `iburden = 0` and drops any burden specification on `base`; `TRUE` keeps
#'   the deck's burden. Ignored when `data` is given.
#' @param trend_tol Absolute trend (% of the window mean per year) above which
#'   a herd is named in a warning (default 1).
#' @param data Optional precomputed combined tidy frame (skips running).
#' @param workers,quiet Passed to [sv_run_ensemble()].
#' @param weather_block,weather_pool `NULL` (default): the model's random
#'   weather from the first month, as before. A whole number of years: run
#'   every member on block-resampled recorded weather with blocks of that
#'   length, drawn from `weather_pool` (see `weather_block` and `weather_pool`
#'   in [sv_config()]). Ignored when `data` is given.
#' @return A tibble (class `sv_ecc`): `variable` (herd) with `ecc_mean`/
#'   `ecc_sd`/`ecc_min`/`ecc_max`, `n_seeds`, `n_years`, `trend_pct_per_yr`,
#'   `extinct`, `herd_state`, `run_is` (what the runs are and which known flaws
#'   limit them, see [sv_load()]; also printed above the table); the full tidy data as `attr(, "data")`; the verified posture
#'   of each member as `attr(, "posture")` (absent when `data` is given).
#' @seealso [sv_harvest_scenarios()], [sv_run_ensemble()], [sv_posture()],
#'   [sv_config()] (`weather_block`), [sv_weather_trajectory()]
#' @export
sv_carrying_capacity <- function(base = NULL, seeds = NULL, simulate = NULL,
                                 horizon = 600, equilibrium_years = 20,
                                 pop_var = "Popsz", predators = FALSE,
                                 burden = FALSE, trend_tol = 1,
                                 data = NULL, workers = NULL,
                                 quiet = FALSE, weather_block = NULL,
                                 weather_pool = NULL) {
  postures <- NULL
  if (is.null(data)) {
    stopifnot(inherits(base, "sv_config"), !is.null(seeds))
    predators <- isTRUE(predators); burden <- isTRUE(burden)
    # A-BLK: the helper's own arguments decide the weather, whatever base says:
    # the model's random weather (NULL, as before) or block-resampled weather
    wb <- .sv_check_weather_block(weather_block, weather_pool, random_weather = FALSE)
    cfg <- base
    cfg$horizon <- horizon; cfg$random_weather <- is.null(wb$weather_block)
    cfg["weather_block"] <- list(wb$weather_block)
    cfg["weather_pool"]  <- list(wb$weather_pool)
    cfg$mgmt <- NULL
    cfg$scenario <- "carrying_capacity"
    # A-4 (M-375): a specification on base would switch its engine back on in
    # sv_prepare_run() steps 7c/7d, AFTER the scalar overrides; drop it here.
    if (!predators) cfg$predator <- NULL
    if (!burden)    cfg$burden   <- NULL
    ipopfix <- .sv_free_these(simulate, base)
    sim <- list(ipopfix = ipopfix)
    # D-99: the default deck ships ipredmodl = 1, so leaving it alone returns a
    # PREDATION-limited equilibrium while the method above describes the
    # forage-limited Coughenour ECC. Make the choice explicit rather than
    # inherited: predators = FALSE (default) gives the documented ECC.
    if (!predators) sim$ipredmodl <- 0L
    # A-4 (M-375): the deck ships iburden = 1 (North moose and North elk
    # parasite proxy), which a forage-limited ECC must not carry.
    if (!burden) sim$iburden <- 0L
    cfg$params[["simcon.prm"]] <- utils::modifyList(
      cfg$params[["simcon.prm"]] %||% list(), sim)
    # Disable BOTH removal engines for a closed, no-removal ECC run: the legacy
    # icull AND the default deck's cull-to-target engine (imgmt=1 in CULL.PRM,
    # 148 actions). Without imgmt=0 the herds are culled to the observed target
    # every year, so the "carrying capacity" would be the cull target, not the
    # forage-limited equilibrium. (imgmt is only re-enabled by run.R step 7 when
    # config$mgmt is non-NULL, which it never is here.)
    cfg$params[["CULL.PRM"]] <- utils::modifyList(
      cfg$params[["CULL.PRM"]] %||% list(), list(icull = rep(0L, 10), imgmt = 0L))

    # A-4: verify every member's staged deck BEFORE any run
    postures <- lapply(seeds, function(s)
      .sv_cc_preflight(cfg, s, .sv_cc_requested(cfg, ipopfix, predators, burden, s)))
    names(postures) <- paste0("seed", seeds)

    e <- sv_run_ensemble(cfg, seeds = seeds, workers = workers, tidy = TRUE,
                         quiet = quiet)
    # ... and AFTER, from each complete member's archived deck
    if (all(c("run_dir", "complete", "seed") %in% names(e)))
      for (i in which(e$complete %in% TRUE))
        postures[[paste0("seed", e$seed[i])]] <- .sv_cc_verify(
          sv_posture(e$run_dir[i]),
          .sv_cc_requested(cfg, ipopfix, predators, burden, e$seed[i]),
          sprintf("seed %s (archived run)", e$seed[i]))
    data <- attr(e, "data")
  }
  ecc <- .sv_equilibrium(data, pop_var, equilibrium_years)
  nm <- names(ecc) %in% c("mean", "sd", "min", "max")
  names(ecc)[nm] <- paste0("ecc_", names(ecc)[nm])
  checks <- .sv_equilibrium_checks(data, pop_var, equilibrium_years)
  if (nrow(checks)) {
    # A-4 review: diagnostics for free herds only; a fixed herd replays input
    checks$herd_state <- .sv_cc_herd_states(checks$variable, pop_var, postures)
    fixed <- checks$herd_state == "fixed"
    checks$trend_pct_per_yr[fixed] <- NA_real_
    checks$extinct[fixed] <- NA
  }
  if (nrow(ecc) && nrow(checks))
    ecc <- dplyr::left_join(ecc, checks,
                            by = intersect(c("scenario", "variable"), names(ecc)))
  .sv_warn_equilibrium(checks, trend_tol)
  attr(ecc, "data") <- data
  if (!is.null(postures)) {
    attr(ecc, "posture") <- postures
    if (!quiet) message(.sv_cc_posture_line(postures))
  }
  class(ecc) <- c("sv_ecc", class(ecc))
  ecc
}

# One line naming the verified posture (same for every member but the seed).
.sv_cc_posture_line <- function(postures) {
  p <- postures[[1]]
  f <- .sv_posture_fields(p)
  # A-BLK: block weather names itself (blocks and pool; the seed is per member)
  wx <- if (isTRUE(p$weather == "block"))
          sprintf("weather block-resampled recorded years, blocks of %s, pool %s, each member's own seed; random weather %s",
                  p$weather_block,
                  sprintf("%d-%d (%d years)", min(p$weather_pool), max(p$weather_pool),
                          length(p$weather_pool)),
                  f$PostureRandomWeather)
        else sprintf("random weather %s", f$PostureRandomWeather)
  sprintf(paste0("verified posture (%d member(s), seeds %s): free herds %s; ",
                 "%s; iburden %s; ipredmodl %s; imgmt %s; icull %s"),
          length(postures),
          paste(vapply(postures, function(x) as.character(x$seed), ""), collapse = ", "),
          f$PostureFreeHerds, wx, f$PostureIburden,
          f$PostureIpredmodl, f$PostureImgmt, f$PostureIcull)
}

#' @export
print.sv_ecc <- function(x, ...) {
  p <- attr(x, "posture")
  cat(if (is.null(p)) paste0("<sv_ecc> posture not verified (summarised from supplied data); ",
                             "free or fixed is unknown for every herd\n")
      else sprintf("<sv_ecc> %s\n", .sv_cc_posture_line(p)))
  .sv_cat_run_is(x)
  y <- x
  y$run_is <- NULL
  class(y) <- setdiff(class(y), "sv_ecc")
  attr(y, "data") <- NULL; attr(y, "posture") <- NULL
  print(y, ...)
  invisible(x)
}

#' Compare harvest / removal regimes
#'
#' Runs a set of named removal regimes (each a list of [sv_mgmt_action()]s, or
#' `NULL` for no cull) on the simulated herds and reports the equilibrium
#' population per regime x herd. With `seeds`, every regime runs the same seed
#' set (paired comparison). The full tidy outputs (populations, removals,
#' condition, ...) are attached for deeper analysis. Pass `data` to re-summarise.
#'
#' @param base A base [sv_config()].
#' @param regimes Named list; each element a list of [sv_mgmt_action()]s or `NULL`.
#' @param seeds Optional replicate seeds.
#' @param simulate Herd indices to simulate. `NULL` (default): the herds that `base`
#'   leaves free, which on the shipped deck are the two bison herds. The model removes
#'   nothing from a held herd, so a regime that names one brings a warning. See
#'   `simulate` in [sv_carrying_capacity()].
#' @param horizon Run length in months (default 240).
#' @param pop_var Population variable prefix (default `"Popsz"`).
#' @param equilibrium_years Trailing window (years) for the summary (default 10).
#' @param data Optional precomputed combined tidy frame (skips running).
#' @param workers,quiet Passed through.
#' @return A tibble (class `sv_equilibrium`): `scenario` x `variable` (herd)
#'   equilibrium population (`mean`/`sd`/`min`/`max`) and `run_is`, what the runs are
#'   (see [sv_load()]; also printed above the table); full tidy data in `attr(, "data")`.
#' @seealso [sv_carrying_capacity()], [sv_run_scenarios()]
#' @export
sv_harvest_scenarios <- function(base = NULL, regimes = NULL, seeds = NULL,
                                 simulate = NULL, horizon = 240, pop_var = "Popsz",
                                 equilibrium_years = 10, data = NULL,
                                 workers = NULL, quiet = FALSE) {
  if (is.null(data)) {
    stopifnot(inherits(base, "sv_config"), !is.null(regimes), length(regimes) > 0L)
    base$horizon <- horizon
    ipopfix <- .sv_free_these(simulate, base)
    # a regime of one action may be given as it is
    regimes <- lapply(regimes, function(r) if (is.list(r) && ! is.null(r$herds)) list(r) else r)
    base$params[["simcon.prm"]] <- utils::modifyList(
      base$params[["simcon.prm"]] %||% list(), list(ipopfix = ipopfix))
    # A NULL regime documents "no cull"; force imgmt=0 in the base so a NULL
    # regime truly disables the default deck's cull-to-target engine. A non-NULL
    # regime re-enables imgmt=1 via run.R step 7 when it writes its own actions,
    # so paired regime-vs-no-cull comparisons are honest.
    base$params[["CULL.PRM"]] <- utils::modifyList(
      base$params[["CULL.PRM"]] %||% list(), list(imgmt = 0L))
    # D-196: a regime for a herd that is held removes nothing; say so before the runs
    .sv_check_mgmt_pinned(.sv_pin_posture(ipopfix), unlist(unname(regimes), recursive = FALSE),
                          base$parm_dir, base$params)
    scen <- lapply(names(regimes), function(nm) sv_scenario(nm, mgmt = regimes[[nm]]))
    res <- sv_run_scenarios(base, scen, seeds = seeds, workers = workers,
                            tidy = TRUE, quiet = quiet)
    data <- attr(res, "data")
  }
  out <- .sv_equilibrium(data, pop_var, equilibrium_years)
  attr(out, "data") <- data
  class(out) <- c("sv_equilibrium", class(out))
  out
}

#' @export
print.sv_equilibrium <- function(x, ...) {
  .sv_cat_run_is(x)
  y <- x
  class(y) <- setdiff(class(y), "sv_equilibrium")
  y$run_is <- NULL
  attr(y, "data") <- NULL
  print(y, ...)
  invisible(x)
}

#' Run climate-change scenarios
#'
#' Runs a set of named climate deltas (each `list(precip_mult=, tmin_delta=,
#' tmax_delta=)`, applied via a per-run `climchg.prm`) and returns a
#' veg-community summary: mean biomass of each `veg_file` variable per scenario
#' over a trailing window. The full tidy data is attached, so you can also pass
#' it to [sv_carrying_capacity()] for ECC under future climate. Pass `data` to
#' re-summarise an existing run.
#'
#' @param base A base [sv_config()].
#' @param deltas Named list of climate deltas (see above).
#' @param seeds Optional replicate seeds.
#' @param horizon Run length in months (default 240).
#' @param veg_file Output file for the veg summary (default `"biocons.out"`).
#' @param years Trailing window (years) for the summary (default 10).
#' @param data Optional precomputed combined tidy frame (skips running).
#' @param workers,quiet Passed through.
#' @return A tibble (class `sv_equilibrium`, for its printing): `scenario` x
#'   `variable` mean biomass and `run_is`, what the runs are (see [sv_load()]; also
#'   printed above the table); full tidy data in `attr(, "data")`.
#' @seealso [sv_write_climate()], [sv_carrying_capacity()]
#' @export
sv_climate_change <- function(base = NULL, deltas = NULL, seeds = NULL,
                              horizon = 240, veg_file = "biocons.out",
                              years = 10, data = NULL, workers = NULL,
                              quiet = FALSE) {
  if (is.null(data)) {
    stopifnot(inherits(base, "sv_config"), !is.null(deltas), length(deltas) > 0L)
    base$horizon <- horizon
    scen <- lapply(names(deltas), function(nm) {
      writer <- local({
        dd <- deltas[[nm]]
        function(pd) sv_write_climate(
          precip_mult = dd$precip_mult %||% 1, tmin_delta = dd$tmin_delta %||% 0,
          tmax_delta = dd$tmax_delta %||% 0, on = TRUE,
          out = file.path(pd, "climchg.prm"))
      })
      sv_scenario(nm, writers = list(writer))
    })
    res <- sv_run_scenarios(base, scen, seeds = seeds, workers = workers,
                            tidy = TRUE, quiet = quiet)
    data <- attr(res, "data")
  }
  d <- data[!is.na(data$year), , drop = FALSE]
  if ("file" %in% names(d)) d <- d[d$file == veg_file, , drop = FALSE]
  if (nrow(d)) d <- d[d$year > max(d$year) - years, , drop = FALSE]
  out <- sv_summarise(d, by = intersect(c("scenario", "variable"), names(d)),
                      stats = "mean")
  attr(out, "data") <- data
  class(out) <- c("sv_equilibrium", class(out))
  out
}

#' Validate model predictions against observations
#'
#' Computes the standard model-evaluation panel for paired observed/predicted
#' values (Weisberg 2002; Weisberg & Coughenour 2003): RMSE, bias, a paired
#' t-test of the mean difference (with CI), the observed-on-predicted regression
#' (R^2, slope with CI -- check it brackets 1), and the modelling efficiency
#' (EF, Nash-Sutcliffe vs the 1:1 line). Also returns an observed-vs-predicted
#' plot with the y = x line.
#'
#' @param observed Numeric observations, or a data frame with `observed` and
#'   `predicted` columns. If it also has the column `run_is` of [sv_load()], the
#'   figure and the printed panel say which runs the predictions come from.
#' @param predicted Numeric predictions (omit if `observed` is a data frame).
#' @return An `sv_validation` object: `$metrics` (a one-row tibble), `$plot`
#'   (a ggplot) and `$run_is` (what the runs are, or that it is not recorded).
#' @seealso [sv_load()], [sv_summarise()]
#' @export
sv_validate <- function(observed, predicted = NULL) {
  source <- observed                                    # may say what the runs are (I-7)
  if (is.data.frame(observed) && is.null(predicted)) {
    stopifnot(all(c("observed", "predicted") %in% names(observed)))
    predicted <- observed$predicted; observed <- observed$observed
  }
  o <- as.numeric(observed); p <- as.numeric(predicted)
  ok <- is.finite(o) & is.finite(p); o <- o[ok]; p <- p[ok]
  if (length(o) < 3L) stop("need >= 3 paired finite values", call. = FALSE)

  dif <- p - o
  # paired t-test of the mean difference; degenerate when the diffs are constant
  tt <- tryCatch(stats::t.test(dif), error = function(e) NULL)
  fit <- stats::lm(o ~ p)
  r2 <- suppressWarnings(summary(fit)$r.squared)         # quiet on perfect fits
  ci <- tryCatch(suppressWarnings(stats::confint(fit)["p", ]),
                 error = function(e) c(NA_real_, NA_real_))
  ef <- 1 - sum(dif^2) / sum((o - mean(o))^2)
  metrics <- tibble::tibble(
    n = length(o), rmse = sqrt(mean(dif^2)), bias = mean(dif),
    r2 = r2, slope = unname(stats::coef(fit)[["p"]]),
    slope_lo = ci[[1]], slope_hi = ci[[2]],
    mean_diff = mean(dif),
    diff_lo = if (is.null(tt)) mean(dif) else tt$conf.int[1],
    diff_hi = if (is.null(tt)) mean(dif) else tt$conf.int[2],
    diff_p = if (is.null(tt)) NA_real_ else tt$p.value,
    modeling_efficiency = ef)

  df <- data.frame(observed = o, predicted = p)
  plot <- ggplot2::ggplot(df, ggplot2::aes(x = .data$predicted, y = .data$observed)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = 2, colour = "grey50") +
    ggplot2::geom_point(alpha = 0.7) +
    ggplot2::geom_smooth(method = "lm", se = FALSE, formula = y ~ x) +
    ggplot2::labs(x = "Predicted", y = "Observed",
                  subtitle = sprintf("R2=%.2f  slope=%.2f [%.2f, %.2f]  EF=%.2f",
                                     metrics$r2, metrics$slope, metrics$slope_lo,
                                     metrics$slope_hi, ef),
                  caption = .sv_run_is_caption(source)) +
    ggplot2::theme_bw()
  structure(list(metrics = metrics, plot = plot, run_is = .sv_run_is_lines(source)), class = "sv_validation")
}

#' @export
print.sv_validation <- function(x, ...) {
  cat("<sv_validation>\n")
  print(x$metrics)
  cat(strwrap(x$run_is, width = 100L, prefix = "  "), sep = "\n")
  invisible(x)
}
