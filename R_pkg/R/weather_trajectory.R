# =============================================================================
# weather_trajectory.R  --  per-seed stochastic SSP weather trajectories.
# Unit 3 of the ClimateNA pipeline (notes/19); the D-17 Option-B core.
#
#   sv_weather_trajectory()  -- one transient wthfile per seed
#   .sv_stage_weather_block() -- A-BLK: sv_config(weather_block = n) at staging
#   .sv_weather_block_read()  -- A-BLK: the sidecar sv_posture() reads
#
# For each future simulation year, the SSP trend (period deltas interpolated to
# the year) sets the mean, and a *resampled observed year* supplies the anomaly
# (the ranweath bootstrap, lifted into R). Per-seed draw sequences give the
# ensemble spread; the variability parameters k_temp/k_precip scale the anomaly.
# The model then runs deterministically (iranw = 0) on each generated file.
# Built on the Unit-2 change-factor (.sv_change_factor, .sv_wx_missing).
# =============================================================================

#' Generate a stochastic SSP weather trajectory
#'
#' Builds one transient weather record over `years` by, for each future year,
#' resampling an observed year's monthly pattern and shifting it by the SSP
#' change factors interpolated to that year (additive for temperature,
#' multiplicative for precipitation). Each `seed` yields a distinct, reproducible
#' realization -- the ensemble member (D-17 Option B). Run the resulting deck with
#' `iranw = 0` (deterministic model weather).
#'
#' This differs from the model's own random weather (`random_weather` in
#' [sv_config()]): it is built in R, draws in blocks of `block` consecutive
#' years from the pool (`pool_years`, by default every year in `observed`;
#' `baseline_years` sets only the climatology the anomalies are taken from,
#' not the years drawn), applies no within-month jitter, and the model runs it
#' with random weather off (`random_weather = FALSE`), whereas the model's
#' random weather draws single years independently from the start year to the
#' end of its weather file.
#'
#' For block-resampled recorded weather under the present climate in an
#' ordinary run or ensemble, you do not need to call this yourself: set
#' `weather_block` (and optionally `weather_pool`) in [sv_config()] and the
#' staging step calls it with `deltas = NULL` for each run's own seed.
#'
#' @param observed A tidy weather tibble (`year`/`variable`/`month`/`value`) or a
#'   path to a `weather*.dat`.
#' @param deltas Change factors from [sv_climate_deltas()] for one scenario,
#'   ideally spanning several periods (interpolated to an annual trend). `NULL`
#'   means no climate change: with `k_temp = k_precip = 1` the drawn years'
#'   recorded values are returned unchanged (missing-value sentinels are still
#'   filled when `fill_missing = TRUE`).
#' @param years Integer future (calendar) years to generate, e.g. `2023:2082`.
#' @param seed Integer RNG seed for the resampling sequence (the member id).
#' @param ... Reserved; must be empty.
#' @param scenario Which scenario in `deltas` to use (required if more than one).
#' @param k_temp,k_precip Variability parameters (default `1`).
#' @param block Bootstrap block length in years (default `1` = independent annual
#'   draws; `> 1` preserves multi-year persistence such as multi-year droughts).
#' @param baseline_years Observed years defining the climatology (default: all).
#' @param pool_years Observed years the blocks are drawn from (default: every
#'   year in `observed`). Blocks run through the pool in year order and wrap
#'   from its last year to its first; a pool with a gap lets a block cross the
#'   gap. Every year must be in `observed`.
#' @param fill_missing If `TRUE` (default), months where the resampled observed
#'   year held a missing-value sentinel (`-99`) are filled with the trend-shifted
#'   climatology, so the synthetic record has no gaps. `FALSE` propagates the
#'   sentinel (the model then gap-fills it at read time).
#' @param out Optional output path; if given, the `weather*.dat` is written.
#' @return The trajectory weather tibble (invisibly if `out` is written).
#' @seealso [sv_climate_deltas()], [sv_climatena_to_weather()]
#' @export
sv_weather_trajectory <- function(observed, deltas, years, seed, ...,
                                  scenario = NULL, k_temp = 1, k_precip = 1,
                                  block = 1, baseline_years = NULL,
                                  pool_years = NULL,
                                  fill_missing = TRUE, out = NULL) {
  rlang::check_dots_empty()
  result <- .sv_trajectory_build(observed, deltas, years, seed,
                                 scenario = scenario, k_temp = k_temp,
                                 k_precip = k_precip, block = block,
                                 baseline_years = baseline_years,
                                 pool_years = pool_years,
                                 fill_missing = fill_missing)$weather
  if (!is.null(out)) {
    sv_write_weather(result, out)
    return(invisible(result))
  }
  result
}

# The one implementation behind sv_weather_trajectory() and the weather_block
# staging step (A-BLK): returns the trajectory (`weather`) and the drawn year
# for each simulated year (`draws`, a tibble `year` / `draw_year`).
.sv_trajectory_build <- function(observed, deltas, years, seed, scenario = NULL,
                                 k_temp = 1, k_precip = 1, block = 1,
                                 baseline_years = NULL, pool_years = NULL,
                                 fill_missing = TRUE) {
  obs <- if (is.character(observed)) sv_read_weather(observed) else observed
  years <- as.integer(years)
  # deltas = NULL (A-BLK): no climate change, so every year gets delta 0 and
  # ratio 1, which the change factor returns unchanged when k_temp = k_precip = 1
  if (is.null(deltas)) {
    factors <- tibble::tibble(year = integer(), variable = character(),
                              month = integer(), delta = numeric(),
                              ratio = numeric())
  } else {
    d <- deltas
    if (!is.null(scenario)) d <- d[d$scenario %in% scenario, , drop = FALSE]
    if (dplyr::n_distinct(d$scenario) > 1L) {
      stop("`deltas` spans multiple scenarios; pass `scenario=` to select one.",
           call. = FALSE)
    }
    factors <- NULL
  }

  # sentinel-free observed climatology per variable x month
  base <- if (is.null(baseline_years)) obs else obs[obs$year %in% baseline_years, ]
  base <- base[!.sv_wx_missing(base$variable, base$value), ]
  clim <- dplyr::summarise(base, obs_clim = mean(.data$value),
                           .by = c("variable", "month"))

  # time-varying change factors at each future year, and the seeded draw sequence
  if (is.null(factors)) factors <- .sv_interp_deltas(d, years)
  pool <- sort(unique(obs$year))
  if (!is.null(pool_years)) {
    pool_years <- sort(unique(as.integer(pool_years)))
    off <- setdiff(pool_years, pool)
    if (length(off))
      stop("`pool_years` holds year(s) not in `observed`: ",
           paste(off, collapse = ", "), call. = FALSE)
    pool <- pool_years
  }
  draws <- .sv_with_seed(seed, .sv_block_resample(pool, length(years), block))
  pick <- tibble::tibble(year = years, draw_year = draws)

  obs2 <- dplyr::rename(obs, draw_year = "year", obs_value = "value")

  result <- pick |>
    dplyr::left_join(obs2, by = "draw_year",
                     relationship = "many-to-many") |>
    dplyr::left_join(clim, by = c("variable", "month")) |>
    dplyr::left_join(factors, by = c("year", "variable", "month")) |>
    dplyr::mutate(
      delta = dplyr::coalesce(.data$delta, 0),
      ratio = dplyr::coalesce(.data$ratio, 1),
      value = .sv_change_factor(.data$variable, .data$obs_value, .data$obs_clim,
                                .data$delta, .data$ratio, k_temp, k_precip)
    )

  # A synthetic future has no "missing data": where a resampled month was a
  # sentinel, fill with the trend-shifted climatology (no anomaly) instead of
  # propagating the -99 flag. (sv_climatena_to_weather keeps sentinels -- it
  # transforms the *observed* record, where the flags are real.)
  if (fill_missing) {
    miss <- .sv_wx_missing(result$variable, result$obs_value)
    if (any(miss)) {
      trend <- .sv_change_factor(result$variable, result$obs_clim,
                                 result$obs_clim, result$delta, result$ratio,
                                 k_temp, k_precip)
      result$value[miss] <- trend[miss]
    }
  }

  result <- result |>
    dplyr::select("year", "variable", "month", "value") |>
    dplyr::arrange(.data$year, .data$variable, .data$month)

  list(weather = result, draws = pick)
}

# Midpoint year of a ClimateNA period code ("2011-2040" -> 2025.5; "2050" -> 2050).
.sv_period_midpoint <- function(period) {
  m <- regmatches(period, regexec("^(\\d{4})-(\\d{4})$", period))
  vapply(seq_along(period), function(i) {
    g <- m[[i]]
    if (length(g) == 3L) (as.numeric(g[2]) + as.numeric(g[3])) / 2
    else suppressWarnings(as.numeric(period[i]))
  }, numeric(1))
}

# Linear-interpolate per-month delta/ratio across periods to each target year
# (flat extrapolation outside the period midpoints; constant if a single period).
# NA-robust: e.g. precip `ratio` is the only meaningful factor for precip and
# temperature `delta` for temps, so all-NA series (ratio for temps) just stay NA.
.sv_interp_deltas <- function(d, years) {
  d <- dplyr::mutate(d, mid = .sv_period_midpoint(.data$period))
  vm <- unique(d[c("variable", "month")])
  purrr::pmap(vm, function(variable, month) {
    g <- d[d$variable == variable & d$month == month, ]
    g <- g[order(g$mid), ]
    tibble::tibble(
      year = years, variable = variable, month = month,
      delta = .sv_approx_safe(g$mid, g$delta, years),
      ratio = .sv_approx_safe(g$mid, g$ratio, years))
  }) |>
    dplyr::bind_rows()
}

# Linear interpolation tolerant of NA / too-few points: >=2 valid -> interpolate
# (flat outside), exactly 1 -> constant, none -> NA. Avoids approx()'s hard error.
.sv_approx_safe <- function(x, y, xout) {
  ok <- !is.na(x) & !is.na(y)
  if (sum(ok) >= 2L) stats::approx(x[ok], y[ok], xout = xout, rule = 2)$y
  else if (sum(ok) == 1L) rep(y[ok][1], length(xout))
  else rep(NA_real_, length(xout))
}

# Block bootstrap: draw `n` years from `pool` in consecutive blocks (wrapping).
.sv_block_resample <- function(pool, n, block) {
  np <- length(pool)
  out <- integer(0)
  while (length(out) < n) {
    start <- sample.int(np, 1L)
    idx <- ((start + seq_len(block) - 2L) %% np) + 1L
    out <- c(out, pool[idx])
  }
  out[seq_len(n)]
}

# Evaluate `expr` under a fixed seed without disturbing the global RNG stream.
.sv_with_seed <- function(seed, expr) {
  if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
    old <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
    on.exit(assign(".Random.seed", old, envir = globalenv()), add = TRUE)
  } else {
    on.exit(suppressWarnings(rm(list = ".Random.seed", envir = globalenv())),
            add = TRUE)
  }
  set.seed(seed)
  expr
}



# ---- A-BLK: block-resampled recorded weather at staging ----------------------

# The generated weather file and its sidecar, in the staged parm folder. The
# sidecar is a DCF record with a .txt name, so the harvest's config snapshot
# (which keeps .prm/.dat/.txt/.PRM) archives it beside the generated file.
.SV_BLOCK_WTHFILE <- "weather_block.dat"
.SV_BLOCK_SIDECAR <- "weather_block.txt"

# The last calendar year a run touches, from its start year, start month and
# length in months. The model reads one calendar year of weather at the start
# month and every January (Mainprog.f:531-533).
.sv_run_last_year <- function(ny, ms, nm) ny + (ms - 1L + nm - 1L) %/% 12L

# Stage sv_config(weather_block = n): read the staged deck's own weather file,
# draw a recorded year for every simulated calendar year in blocks of n from
# the pool with the staged iseed, write weather_block.dat, point wthfile at it,
# and write the sidecar. Called by sv_prepare_run() step 7e, after the simcon
# and per-file overrides, so it reads what the model will read.
.sv_stage_weather_block <- function(config, run_parm) {
  if (isTRUE(config$random_weather))
    stop("weather_block and random_weather = TRUE cannot be combined.", call. = FALSE)
  sc <- sv_read_parm(file.path(run_parm, "simcon.prm"))
  gi <- function(k) suppressWarnings(as.integer(sv_get_parm(sc, k)[1]))
  ny <- gi("nystrt"); ms <- gi("mstrt"); nm <- gi("nmnths"); seed <- gi("iseed")
  if (length(ms) == 0L || is.na(ms)) ms <- 1L
  if (anyNA(c(ny, nm, seed)) || length(c(ny, nm, seed)) != 3L)
    stop("weather_block: the staged simcon.prm must hold nystrt, nmnths and iseed.",
         call. = FALSE)
  # review round: iseed 0 makes the model seed itself from the clock, but the
  # block draws would be the same for every member; 1 stops the model
  if (seed < 2L)
    stop(sprintf(paste0("weather_block needs a seed of 2 or more: the staged iseed is %d ",
                        "(0 = the model seeds itself from the clock, which the block draws ",
                        "made in R cannot follow, so every member would get the same ",
                        "weather). Pass seed = 2 or more."), seed), call. = FALSE)
  last <- .sv_run_last_year(ny, ms, nm)

  # the model's own random weather must stay off (params could have moved it)
  ry <- gi("nyranwth"); rmon <- gi("nmranwth")
  if (length(rmon) == 0L || is.na(rmon)) rmon <- 1L
  k <- (ry - ny) * 12L + (rmon - ms)
  if (isTRUE(k >= 0L && k < nm))
    stop(sprintf(paste0("weather_block: the staged deck turns the model's random ",
                        "weather on inside the run (nyranwth %d, nmranwth %d); ",
                        "remove the nyranwth/nmranwth override."), ry, rmon),
         call. = FALSE)

  # the source: the weather file the staged deck names
  src_name <- trimws(as.character(sv_get_parm(sc, "wthfile")[1]))
  if (identical(src_name, .SV_BLOCK_WTHFILE))
    stop("weather_block: the staged deck's wthfile is already a generated ",
         .SV_BLOCK_WTHFILE, "; point wthfile at a recorded weather file.", call. = FALSE)
  src_path <- file.path(run_parm, src_name)
  if (! file.exists(src_path))
    stop("weather_block: the weather file named by wthfile is not in the staged ",
         "deck: ", src_name, call. = FALSE)
  obs <- sv_read_weather(src_path)
  file_years <- sort(unique(obs$year))

  # the pool: given, or the start year to the file's last year
  if (is.null(config$weather_pool)) {
    pool <- file_years[file_years >= ny]
    rule <- "default (the run's start year to the weather file's last year)"
    if (! length(pool))
      stop(sprintf(paste0("weather_block: %s has no year from the start year %d ",
                          "on (it ends %d); give weather_pool."),
                   src_name, ny, max(file_years)), call. = FALSE)
  } else {
    pool <- config$weather_pool
    rule <- "given (weather_pool)"
    off  <- setdiff(pool, file_years)
    if (length(off))
      stop(sprintf("weather_pool year(s) not on the weather file %s (%d-%d): %s",
                   src_name, min(file_years), max(file_years),
                   paste(off, collapse = ", ")), call. = FALSE)
  }

  # review round: a small pool repeats the same few years (a late start with
  # the default pool: start 2024 gives 2 years, 2025 one). Warn and carry on.
  if (length(pool) < config$weather_block || length(pool) < 10L)
    warning(sprintf(paste0("weather_block: the pool has only %d year(s) (%d-%d), fewer than ",
                           "%s, so the same recorded years recur throughout the run. ",
                           "weather_pool can widen it."),
                    length(pool), min(pool), max(pool),
                    if (length(pool) < config$weather_block)
                      sprintf("the block of %d", config$weather_block) else "10"),
            call. = FALSE)

  # draw and write: recorded values unchanged, sentinels passed through
  built <- .sv_trajectory_build(obs, deltas = NULL, years = ny:last, seed = seed,
                                block = config$weather_block, pool_years = pool,
                                fill_missing = FALSE)
  gen_path <- file.path(run_parm, .SV_BLOCK_WTHFILE)
  sv_write_weather(built$weather, gen_path)
  sc <- sv_set_parm(sc, "wthfile", .SV_BLOCK_WTHFILE)
  # review round: sv_set_parm() keeps the old comment, which describes the
  # recorded file; give the re-pointed line a comment that is true
  rec <- .sv_fortran_records(sc$records, "wthfile")
  mk  <- rec$marker[1]
  if (length(mk) != 1L || is.na(mk) || ! nzchar(mk)) mk <- "!"
  ln  <- .sv_format_line(rec$key[1], .sv_format_value(.SV_BLOCK_WTHFILE),
                         sprintf(paste0("block-resampled recorded weather (A-BLK), blocks of %d ",
                                        "drawn from %s; see %s"),
                                 config$weather_block, src_name, .SV_BLOCK_SIDECAR), mk)
  if (nzchar(rec$tail[1] %||% "")) ln <- paste(ln, rec$tail[1])
  sc$lines[rec$line[1]] <- ln
  sv_write_parm(sc)

  # the sidecar sv_posture() reads
  side <- data.frame(
    Option       = "weather_block (A-BLK, notes/137)",
    Block        = as.character(config$weather_block),
    PoolRule     = rule,
    PoolFirst    = as.character(min(pool)),
    PoolLast     = as.character(max(pool)),
    PoolCount    = as.character(length(pool)),
    PoolYears    = paste(pool, collapse = " "),
    Seed         = as.character(seed),
    SourceFile   = src_name,
    SourceMd5    = unname(tools::md5sum(src_path)),
    GeneratedFile = .SV_BLOCK_WTHFILE,
    GeneratedMd5 = unname(tools::md5sum(gen_path)),
    SimYears     = paste(built$draws$year, collapse = " "),
    DrawnYears   = paste(built$draws$draw_year, collapse = " "),
    stringsAsFactors = FALSE)
  write.dcf(side, file.path(run_parm, .SV_BLOCK_SIDECAR), width = 100000L)
  invisible(built$draws)
}

# Read a staged deck's block-weather sidecar; NULL when there is none.
.sv_weather_block_read <- function(parm_dir) {
  f <- file.path(parm_dir, .SV_BLOCK_SIDECAR)
  if (! file.exists(f)) return(NULL)
  s  <- read.dcf(f)
  gv <- function(k) if (k %in% colnames(s)) unname(s[1, k]) else NA_character_
  ints <- function(k) {
    v <- gv(k)
    if (is.na(v) || ! nzchar(trimws(v))) integer()
    else suppressWarnings(as.integer(strsplit(trimws(v), "[[:space:]]+")[[1]]))
  }
  list(block      = suppressWarnings(as.integer(gv("Block"))),
       pool_rule  = if (grepl("^default", gv("PoolRule"))) "default" else
                      if (grepl("^given", gv("PoolRule"))) "given" else NA_character_,
       pool       = ints("PoolYears"),
       seed       = suppressWarnings(as.integer(gv("Seed"))),
       source     = gv("SourceFile"),
       source_md5 = gv("SourceMd5"),
       generated  = gv("GeneratedFile"),
       generated_md5 = gv("GeneratedMd5"),
       sim_years  = ints("SimYears"),
       drawn_years = ints("DrawnYears"))
}

# Random weather draws whole years from the start year to the end of the weather
# file (RANWEATH.F, lines 27 to 40), so a late start has few or one. Warn, as
# weather_block does for a small pool; the staged deck is not touched.
.sv_warn_few_weather_years <- function(run_parm, enough = 10L) {
  sc    <- sv_read_parm(file.path(run_parm, "simcon.prm"))
  start <- as.integer(sv_get_parm(sc, "nystrt") %||% NA_integer_)
  file  <- gsub("^['\"]|['\"]$", "", trimws(as.character(sv_get_parm(sc, "wthfile") %||% "")))
  years <- tryCatch(sort(unique(sv_read_weather(file.path(run_parm, file))$year)), error = function(e) NULL)
  if (is.na(start) || is.null(years)) {
    message("random_weather = TRUE: the years there are to draw from could not be counted (weather file '", file, "')")
    return(invisible())
  }
  pool <- years[years >= start]
  if (length(pool) == 0 || length(pool) >= enough) return(invisible(pool))   # with none the model itself stops
  warning(sprintf("random_weather = TRUE: from the start year %d on, %s holds only %s to draw from, so %s. For other weather use sv_climate_scenarios(), or weather_block together with weather_pool (the years to draw from) in place of random_weather.",
                  start, file, if (length(pool) == 1) sprintf("one year (%d)", pool) else sprintf("%d years (%d-%d)", length(pool), min(pool), max(pool)),
                  if (length(pool) == 1) "every year of the run has the weather of that year, each month changed by a small random amount" else "the same few years recur throughout the run"),
          call. = FALSE)
  invisible(pool)
}
