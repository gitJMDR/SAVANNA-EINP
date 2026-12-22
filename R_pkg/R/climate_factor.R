# =============================================================================
# climate_factor.R  --  change-factor (delta) downscaling of ClimateNA futures
# onto the observed weather record.  Unit 2 of the ClimateNA pipeline (notes/19).
#
#   sv_climate_deltas()        -- ClimateNA historic vs future -> per-month change
#   sv_climatena_to_weather()  -- apply the change-factor to an observed wthfile
#
# Temperatures shift additively (delta, degC); precipitation scales
# multiplicatively (ratio), so the observed interannual variability is preserved
# and GCM bias is removed (D-15). The per-variable variability parameter `k`
# (D-16) inflates/deflates the observed anomaly around the shifted mean. The
# algebra is arranged so that with no climate change (delta = 0 / ratio = 1) and
# k = 1 the output equals the observed value byte-for-byte -- the key invariant.
# =============================================================================

#' Per-month climate change factors from ClimateNA
#'
#' Reduces a ClimateNA download (one historic baseline + one or more future
#' periods) to per-month change factors: an additive `delta` (future - historic)
#' and a multiplicative `ratio` (future / historic), GCM-ensemble-averaged per
#' scenario (D-13).
#'
#' @param climatena A tidy ClimateNA tibble from [sv_download_climatena()] (must
#'   contain the baseline rows plus `kind == "future"` rows).
#' @param baseline The `kind` of the rows to use as the historic baseline
#'   (default `"historic_normal"`).
#' @return A tibble: `scenario`, `period`, `variable`, `month`, `delta`, `ratio`.
#' @seealso [sv_climatena_to_weather()], [sv_download_climatena()]
#' @export
sv_climate_deltas <- function(climatena, baseline = "historic_normal") {
  hist <- climatena |>
    dplyr::filter(.data$kind == baseline) |>
    dplyr::summarise(hist = mean(.data$value), .by = c("variable", "month"))
  if (nrow(hist) == 0L) {
    stop("No `", baseline, "` rows in `climatena` to use as the baseline.",
         call. = FALSE)
  }
  climatena |>
    dplyr::filter(.data$kind == "future") |>
    # GCM-ensemble average per scenario x period (D-13)
    dplyr::summarise(fut = mean(.data$value),
                     .by = c("scenario", "period", "variable", "month")) |>
    dplyr::left_join(hist, by = c("variable", "month")) |>
    dplyr::mutate(
      delta = .data$fut - .data$hist,
      ratio = dplyr::if_else(.data$hist > 0, .data$fut / .data$hist, NA_real_)
    ) |>
    dplyr::select("scenario", "period", "variable", "month", "delta", "ratio")
}

#' Apply a ClimateNA change-factor to an observed weather record
#'
#' Builds a future weather record by shifting the observed monthly series by the
#' ClimateNA change factors (additive for temperature, multiplicative for
#' precipitation), preserving the observed interannual variability. The
#' per-variable variability parameters `k_temp`/`k_precip` scale the observed
#' anomaly around the shifted mean (`k = 1` keeps observed variability, `> 1`
#' inflates, `< 1` damps; D-16). This is the deterministic change-factor; the
#' stochastic per-seed trajectory (Unit 3) resamples the observed years on top.
#'
#' @details Per observed year `y`, variable, month `m`:
#'   * temperature: `value + delta + (k_temp - 1) * (value - obs_clim)`
#'   * precipitation: `value * ratio * (value / obs_clim)^(k_precip - 1)`,
#'     floored at 0 (a dry month stays dry).
#'   With `delta = 0`, `ratio = 1`, `k = 1` this returns `value` exactly.
#'
#' @param observed A tidy weather tibble (`year`, `variable`, `month`, `value`)
#'   or a path to a `weather*.dat` ([sv_read_weather()]).
#' @param deltas Change factors from [sv_climate_deltas()].
#' @param ... Reserved; must be empty.
#' @param scenario,period Which scenario / period in `deltas` to apply (required
#'   if `deltas` holds more than one).
#' @param k_temp,k_precip Variability parameters for temperature / precipitation
#'   (default `1`).
#' @param baseline_years Optional observed years defining the climatology
#'   `obs_clim` (default: all years in `observed`).
#' @param out Optional output path; if given, the `weather*.dat` is written.
#' @return The adjusted weather tibble (invisibly if `out` is written).
#' @seealso [sv_climate_deltas()], [sv_write_weather()]
#' @export
sv_climatena_to_weather <- function(observed, deltas, ...,
                                    scenario = NULL, period = NULL,
                                    k_temp = 1, k_precip = 1,
                                    baseline_years = NULL, out = NULL) {
  rlang::check_dots_empty()
  obs <- if (is.character(observed)) sv_read_weather(observed) else observed

  d <- deltas
  if (!is.null(scenario)) d <- d[d$scenario %in% scenario, , drop = FALSE]
  if (!is.null(period)) d <- d[d$period %in% period, , drop = FALSE]
  if (dplyr::n_distinct(d$scenario) > 1L || dplyr::n_distinct(d$period) > 1L) {
    stop("`deltas` spans multiple scenario/period combinations; pass ",
         "`scenario=` and/or `period=` to select one.", call. = FALSE)
  }

  base <- if (is.null(baseline_years)) obs else obs[obs$year %in% baseline_years, ]
  base <- base[!.sv_wx_missing(base$variable, base$value), ]   # drop sentinels
  clim <- dplyr::summarise(base, obs_clim = mean(.data$value),
                           .by = c("variable", "month"))

  result <- obs |>
    dplyr::left_join(clim, by = c("variable", "month")) |>
    dplyr::left_join(d[c("variable", "month", "delta", "ratio")],
                     by = c("variable", "month")) |>
    dplyr::mutate(
      delta = dplyr::coalesce(.data$delta, 0),
      ratio = dplyr::coalesce(.data$ratio, 1),
      value = .sv_change_factor(.data$variable, .data$value, .data$obs_clim,
                                .data$delta, .data$ratio, k_temp, k_precip)
    ) |>
    dplyr::select("year", "variable", "month", "value")

  if (!is.null(out)) {
    sv_write_weather(result, out)
    return(invisible(result))
  }
  result
}

# Missing-value sentinels in a SAVANNA weather deck: temps flagged `<= -99`,
# precip flagged `< 0` (matches yrweath's gap handling). These are passed through
# the change-factor untouched -- the model repairs them at read time.
.sv_wx_missing <- function(variable, value) {
  ifelse(variable == "prec", value < 0, value <= -99)
}

# Vectorised change-factor: additive for temperature, multiplicative for precip.
# Written so that delta = 0 / ratio = 1 / k = 1 returns `value` unchanged, and so
# that missing-value sentinels are preserved verbatim.
.sv_change_factor <- function(variable, value, obs_clim, delta, ratio,
                              k_temp, k_precip) {
  out <- value
  miss <- .sv_wx_missing(variable, value)
  is_precip <- variable == "prec"

  # temperature (real values): shift mean by delta; scale anomaly by k_temp
  t <- !is_precip & !miss
  out[t] <- value[t] + delta[t] + (k_temp - 1) * (value[t] - obs_clim[t])

  # precipitation (real values): scale mean by ratio; scale multiplicative
  # anomaly by k_precip. value * ratio * (value/obs_clim)^(k_precip-1); a dry
  # month (0) stays dry, and a degenerate climatology leaves the value as-is.
  p <- is_precip & !miss
  v <- value[p]; oc <- obs_clim[p]; r <- ratio[p]
  scaled <- ifelse(v == 0 | !is.finite(oc) | oc <= 0, v,
                   v * r * (v / oc)^(k_precip - 1))
  out[p] <- pmax(scaled, 0)

  out                                  # sentinels (out == value) left untouched
}
