# =============================================================================
# climate_scenarios.R  --  SSP climate-scenario ensembles. Unit 4 of the
# ClimateNA pipeline (notes/19); ties the per-seed trajectories (Unit 3) into the
# run engine.
#
#   sv_climate_scenarios()  -- run an SSP x seed ensemble of future runs
#
# D-13 + D-17: each SSP is a scenario, each seed an ensemble member. A member is
# its own sv_scenario named after the SSP (the seed is a native sv_config arg, so
# the run folder is "<ssp>_seed<n>") whose `writers` hook generates that
# member's transient trajectory (Unit 3) into the run's deck, with simcon pointed
# at it and random weather off (iranw = 0, the model reads the file as-is). The
# whole grid then flows through the validated sv_run_scenarios() pool.
# =============================================================================

# Standard SSP CO2 concentrations (ppm) by year (Meinshausen et al. 2020, the
# CMIP6 SSP GHG concentrations). Single-scalar per run; the model takes one `co2`.
.sv_ssp_co2_table <- function() {
  tibble::tribble(
    ~year,  ~ssp126, ~ssp245, ~ssp370, ~ssp585,
     2020,      412,     412,     412,     412,
     2040,      444,     467,     494,     540,
     2060,      446,     528,     603,     711,
     2080,      432,     575,     736,     934,
     2100,      446,     603,     867,    1135)
}

# Resolve a per-ssp CO2 (ppm) map for a run spanning `years`. `co2`: NULL = the
# built-in SSP table interpolated to mean(years); a single number = same for all;
# a named numeric (ssp -> ppm) = explicit; NA = don't set (keep the deck's co2).
.sv_resolve_co2 <- function(co2, ssps, years) {
  if (length(co2) == 1L && is.na(co2)) return(stats::setNames(rep(NA_real_, length(ssps)), ssps))
  if (is.null(co2)) {
    tbl <- .sv_ssp_co2_table()
    yr <- mean(years)
    vals <- vapply(ssps, function(s) {
      col <- tbl[[s]]
      if (is.null(col)) return(NA_real_)
      .sv_approx_safe(tbl$year, col, yr)
    }, numeric(1))
    return(stats::setNames(vals, ssps))
  }
  if (is.null(names(co2))) return(stats::setNames(rep(co2[1], length(ssps)), ssps))
  stats::setNames(unname(co2[ssps]), ssps)
}

# Patch the single co2 value on a positional weather.prm (the `//co2 ppm` line),
# preserving the trailing comment.
.sv_set_weather_prm_co2 <- function(path, co2) {
  ln <- readLines(path, warn = FALSE)
  i <- grep("co2", ln, ignore.case = TRUE)
  if (!length(i)) stop("no co2 line found in ", path, call. = FALSE)
  ln[i[1]] <- sub("^(\\s*)[0-9.eE+-]+", paste0("\\1", co2), ln[i[1]])
  writeLines(ln, path)
  invisible(path)
}

# Build the (ssp x seed) list of sv_scenario objects. Each scenario's writer
# closes over its own ssp/seed so every member gets a distinct trajectory file.
.sv_climate_scenarios_build <- function(obs, deltas, ssps, seeds, years,
                                        k_temp, k_precip, block, baseline_years,
                                        wthfile, co2map = NULL, mwthfile = "weather.prm",
                                        fill_missing = TRUE) {
  yr0 <- min(years)
  nmo <- length(years) * 12L
  make_one <- function(ssp_i, seed_i) {
    co2_i <- if (is.null(co2map)) NA_real_ else co2map[[ssp_i]]
    writer <- function(parm_dir) {
      traj <- sv_weather_trajectory(obs, deltas, years, seed = seed_i,
                                    scenario = ssp_i, k_temp = k_temp,
                                    k_precip = k_precip, block = block,
                                    baseline_years = baseline_years,
                                    fill_missing = fill_missing)
      sv_write_weather(traj, file.path(parm_dir, wthfile))
      if (!is.na(co2_i))
        .sv_set_weather_prm_co2(file.path(parm_dir, mwthfile), co2_i)
    }
    # Scenario name = the SSP; the seed is a native sv_config arg, so the run id
    # is "<ssp>_seed<n>" (seed appended once, not "<ssp>_seed<n>_seed<n>"). Native
    # args drive start year / horizon / random-weather-off; only `wthfile` has no
    # native arg, so it goes through `params`.
    sv_scenario(
      ssp_i,
      seed = seed_i, start_year = yr0, horizon = nmo, random_weather = FALSE,
      writers = list(writer),
      params = list("simcon.prm" = list(wthfile = wthfile)))
  }
  grid <- expand.grid(ssp = ssps, seed = seeds, stringsAsFactors = FALSE,
                      KEEP.OUT.ATTRS = FALSE)
  purrr::map2(grid$ssp, grid$seed, make_one)
}

#' Run an SSP climate-scenario ensemble
#'
#' Builds and runs a future-climate ensemble: every SSP scenario (D-13) is run
#' across a set of seeds, each seed a distinct stochastic trajectory
#' ([sv_weather_trajectory()]) that follows the SSP trend while preserving
#' observed variability (D-15/D-17). Each member writes its own weather deck and
#' runs with random weather off (`iranw = 0`); results flow through
#' [sv_run_scenarios()] into one combined tidy frame keyed by `ssp`, `scenario`
#' (the SSP), and `seed` (run folders are `<ssp>_seed<n>`).
#'
#' Unlike the model's own random weather (`random_weather` in [sv_config()]),
#' which draws single years independently from the start year to the end of
#' the deck's weather file with a small within-month jitter, each member's
#' weather is built in R by [sv_weather_trajectory()] from blocks of `block`
#' consecutive years of `observed` (all its years; `baseline_years` sets only
#' the climatology), with no jitter, and is run with random weather off.
#'
#' @param base A base [sv_config()] (resolution, spin-up/state, GIS, etc.).
#' @param observed Observed weather: a tidy tibble or a path to a `weather*.dat`.
#' @param years Integer future calendar years to simulate (e.g. `2023:2082`);
#'   sets the run start year and horizon.
#' @param seeds Integer seeds -- the ensemble members per SSP.
#' @param ... Reserved; must be empty.
#' @param climatena A ClimateNA download ([sv_download_climatena()]) to derive
#'   change factors from, if `deltas` is not supplied.
#' @param deltas Change factors ([sv_climate_deltas()]); computed from
#'   `climatena` when `NULL`.
#' @param ssps SSP scenarios to run (intersected with those in `deltas`).
#' @param k_temp,k_precip,block,baseline_years,fill_missing Passed to
#'   [sv_weather_trajectory()].
#' @param co2 Atmospheric CO2 (ppm) to set per run: `NULL` (default) uses the
#'   built-in SSP CO2 table (Meinshausen et al. 2020) interpolated to the run's
#'   mean year; a single number sets all SSPs; a named numeric (`ssp -> ppm`)
#'   sets each; `NA` keeps the deck's CO2. The model takes one scalar, so this is
#'   a per-run constant (a transient-CO2 limitation).
#' @param wthfile,mwthfile Names of the generated weather file and the
#'   mean-monthly/CO2 file inside each run deck.
#' @param workers,tidy,overwrite,quiet,geotiffs Passed to [sv_run_scenarios()].
#' @return The [sv_run_scenarios()] result with an added `ssp` column (and on
#'   `attr(, "data")` when `tidy = TRUE`).
#' @seealso [sv_climate_deltas()], [sv_weather_trajectory()], [sv_run_scenarios()]
#' @export
sv_climate_scenarios <- function(base, observed, years, seeds, ...,
                                 climatena = NULL, deltas = NULL,
                                 ssps = c("ssp126", "ssp245", "ssp370", "ssp585"),
                                 k_temp = 1, k_precip = 1, block = 1,
                                 baseline_years = NULL, fill_missing = TRUE,
                                 co2 = NULL, wthfile = "weather_future.dat",
                                 mwthfile = "weather.prm",
                                 workers = NULL, tidy = TRUE, overwrite = FALSE,
                                 quiet = FALSE, geotiffs = FALSE) {
  rlang::check_dots_empty()
  stopifnot(inherits(base, "sv_config"))
  # A-BLK review round: each member writes its own weather; a base asking for
  # block-resampled recorded weather would fight it (and used to fail later
  # with a confusing "weather file not in the staged deck")
  if (!is.null(base$weather_block))
    stop("sv_climate_scenarios() builds each member's weather itself (block = n); ",
         "a base config with weather_block set cannot be combined with it. ",
         "Use a base without weather_block, and pass block = n here.", call. = FALSE)
  .sv_check_seed(seeds)
  if (is.null(deltas)) {
    if (is.null(climatena)) {
      stop("supply either `deltas` (from sv_climate_deltas()) or `climatena` ",
           "(from sv_download_climatena()).", call. = FALSE)
    }
    deltas <- sv_climate_deltas(climatena)
  }
  obs <- if (is.character(observed)) sv_read_weather(observed) else observed
  ssps <- intersect(ssps, unique(deltas$scenario))
  if (!length(ssps)) stop("none of `ssps` are present in `deltas`.", call. = FALSE)
  years <- as.integer(years)
  co2map <- .sv_resolve_co2(co2, ssps, years)

  scenarios <- .sv_climate_scenarios_build(obs, deltas, ssps, seeds, years,
                                           k_temp, k_precip, block,
                                           baseline_years, wthfile,
                                           co2map = co2map, mwthfile = mwthfile,
                                           fill_missing = fill_missing)
  res <- sv_run_scenarios(base, scenarios, seeds = NULL, workers = workers,
                          tidy = tidy, overwrite = overwrite, quiet = quiet,
                          geotiffs = geotiffs)
  res$ssp <- sub("_seed.*$", "", res$scenario)
  if (tidy && !is.null(attr(res, "data"))) {
    d <- attr(res, "data")
    d$ssp <- sub("_seed.*$", "", d$scenario)
    attr(res, "data") <- d
  }
  res
}
