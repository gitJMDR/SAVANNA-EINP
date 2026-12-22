# =============================================================================
# climatena.R  --  download climate data from the ClimateNA web API.
#
#   sv_download_climatena()  -- fetch one or more periods for a single point
#   sv_climatena_periods()   -- build the standard EINP period-code set
#
# ClimateNA (Wang et al.) serves scale-free monthly climate for North America,
# historic and future (GCM x SSP), via a keyless GET API:
#   https://api.climatena.ca/api/cnaApi6/LatLonEl?ID1=&ID2=&lat=&lon=&el=&prd=&varYSM=
# Docs: https://climatena.ca/web_API/ClimatenaAPI.pdf  (v7.30).
#
# This is the "acquire" step (Unit 0) ahead of sv_read_climatena() (parse) in the
# ClimateNA -> wthfile pipeline (see notes/19). It returns a tidy tibble lined up
# with sv_read_weather()'s shape (variable values `tmin`/`tmax`/`prec`), so the
# change-factor stage can join on variable + month directly.
#
# THROTTLE: the API allows at most 100 locations/request, 10 requests/hour, and
# 100 requests/day. Each `prd` is one request, so a full 4-SSP x 3-period pull
# (+ one historic normal) = 13 requests and will exceed the hourly cap -- split
# it across hours or expect throttling. The function warns when asked for >10.
# =============================================================================

.sv_climatena_base <- "https://api.climatena.ca/api/cnaApi6/LatLonEl"

#' Download climate data from the ClimateNA web API
#'
#' Fetches monthly (or annual/seasonal) climate variables for a single point and
#' one or more periods from the ClimateNA web API (v7.30). No API key is needed.
#'
#' @details
#' **Rate limits.** ClimateNA throttles to **10 requests/hour and 100/day**, with
#' one request per `prd`. A full future pull (4 SSPs x 3 periods + one historic
#' normal = 13 requests) exceeds the hourly cap; split it or expect a throttling
#' error. The function warns when `length(prd) > 10`.
#'
#' **Variables.** With `vars = "M"` the API returns 180 monthly fields; the tidy
#' return keeps them all (lower-cased: `tmin`, `tmax`, `tave`, `prec`, `rad`,
#' `rh`, `cmd`, ...). For the SAVANNA pipeline only `tmin`/`tmax`/`prec` are used
#' (D-14). For `vars` other than `"M"` the wide response is returned as-is.
#'
#' @param lat,lon Latitude and longitude in decimal degrees (lon negative west).
#' @param elev Elevation in metres.
#' @param prd Character vector of ClimateNA period codes, e.g.
#'   `"Normal_1991_2020.nrm"` or `"8GCMs_ensemble_ssp245_2041-2070.gcm"`. Build
#'   the standard set with [sv_climatena_periods()].
#' @param ... Reserved; must be empty (forces later arguments to be named).
#' @param vars One of `"M"` (monthly, default), `"Y"`, `"S"`, `"YS"`, `"YSM"`,
#'   `"SST"`.
#' @param id Location identifier sent as `ID1` (default `"savanna"`).
#' @param pause Seconds to wait between requests (politeness; default 1).
#' @param raw If `TRUE`, return the wide response (one row per `prd`) unparsed.
#' @param quiet Suppress progress and the throttle warning.
#' @return A tidy tibble with `prd`, `kind`, `gcm`, `scenario`, `period`, `lat`,
#'   `lon`, `elev`, `variable`, `month` (1-12), `value`; or the wide tibble if
#'   `raw = TRUE`.
#' @seealso [sv_climatena_periods()], [sv_read_weather()]
#' @examples
#' \dontrun{
#' # Elk Island NP centroid, historic normal + one future ensemble period
#' prd <- c("Normal_1991_2020.nrm", "8GCMs_ensemble_ssp245_2041-2070.gcm")
#' cna <- sv_download_climatena(53.6, -112.85, 715, prd)
#' }
#' @export
sv_download_climatena <- function(lat, lon, elev, prd, ...,
                                  vars = "M", id = "savanna",
                                  pause = 1, raw = FALSE, quiet = FALSE) {
  rlang::check_dots_empty()
  if (!requireNamespace("httr2", quietly = TRUE)) {
    stop("sv_download_climatena() needs the 'httr2' package. ",
         "Install it with install.packages('httr2').", call. = FALSE)
  }
  vars <- rlang::arg_match(vars, c("M", "Y", "S", "YS", "YSM", "SST"))
  prd <- as.character(prd)
  n <- length(prd)
  if (n == 0L) stop("`prd` must name at least one period.", call. = FALSE)
  if (n > 10L && !quiet) {
    cli::cli_warn(c(
      "Requesting {n} periods, but ClimateNA allows only 10 requests/hour.",
      i = "Split the pull across hours or expect throttling (100/day also caps)."
    ))
  }

  wide <- seq_len(n) |>
    purrr::map(\(i) {
      if (i > 1L && pause > 0) Sys.sleep(pause)
      if (!quiet) cli::cli_inform("Fetching {prd[i]} ({i}/{n})")
      .sv_climatena_fetch_one(lat, lon, elev, prd[i], vars, id)
    }) |>
    dplyr::bind_rows()

  if (raw || vars != "M") {
    if (vars != "M" && !raw && !quiet) {
      cli::cli_inform("Tidy output is defined for monthly data; returning raw.")
    }
    return(wide)
  }
  .sv_climatena_tidy(wide)
}

# Fetch a single (point, period) and return a one-row wide tibble.
.sv_climatena_fetch_one <- function(lat, lon, elev, prd, vars, id) {
  req <- httr2::request(.sv_climatena_base)
  req <- httr2::req_url_query(req, ID1 = id, ID2 = prd, lat = lat, lon = lon,
                              el = elev, prd = prd, varYSM = vars)
  req <- httr2::req_retry(req, max_tries = 3,
                          is_transient = \(resp) httr2::resp_status(resp) %in%
                            c(429, 500, 503))
  req <- httr2::req_error(req, is_error = \(resp) FALSE)  # handle status below
  resp <- httr2::req_perform(req)
  if (httr2::resp_status(resp) >= 400) {
    stop("ClimateNA API error (", httr2::resp_status(resp), ") for prd '", prd,
         "'. The hourly (10) or daily (100) request limit may have been hit.",
         call. = FALSE)
  }
  body <- httr2::resp_body_json(resp, simplifyVector = TRUE)
  row <- tibble::as_tibble(body)
  if (nrow(row) == 0L)
    stop("ClimateNA returned no data for prd '", prd, "'.", call. = FALSE)
  row <- row[1, , drop = FALSE]
  row$prd <- prd            # trust the input, not the echoed value
  row
}

# Pivot the 180 monthly fields long and split variable / month.
.sv_climatena_tidy <- function(wide) {
  month_cols <- grep("_\\d{2}$", names(wide), value = TRUE)
  if (length(month_cols) == 0L)
    stop("No monthly (`*_NN`) fields found in the ClimateNA response.",
         call. = FALSE)

  meta <- .sv_parse_climatena_prd(wide$prd)
  wide |>
    dplyr::bind_cols(meta) |>
    tidyr::pivot_longer(dplyr::all_of(month_cols),
                        names_to = "field", values_to = "value") |>
    dplyr::mutate(
      value = suppressWarnings(as.numeric(.data$value)),
      month = as.integer(sub("^.*_(\\d{2})$", "\\1", .data$field)),
      variable = tolower(sub("_\\d{2}$", "", .data$field)),
      lat = as.numeric(.data$lat),
      lon = as.numeric(.data$lon),
      elev = as.numeric(.data$elev)
    ) |>
    dplyr::select("prd", "kind", "gcm", "scenario", "period",
                  "lat", "lon", "elev", "variable", "month", "value") |>
    dplyr::arrange(.data$prd, .data$variable, .data$month)
}

# Decompose a ClimateNA period code into kind / gcm / scenario / period.
.sv_parse_climatena_prd <- function(prd) {
  has_ssp <- grepl("ssp\\d{3}", prd)
  is_normal <- grepl("^Normal_", prd)
  is_year <- grepl("^Year_", prd)

  scenario <- ifelse(has_ssp, sub(".*_(ssp\\d{3}).*", "\\1", prd), NA_character_)
  kind <- dplyr::case_when(
    has_ssp ~ "future",
    is_normal ~ "historic_normal",
    is_year ~ "historic_year",
    .default = "other"
  )

  gcm <- ifelse(has_ssp, sub("_ssp\\d{3}.*", "", prd), NA_character_)

  # period: "YYYY-YYYY" for future ensembles/normals, "YYYY" for single years.
  future_year <- has_ssp & grepl("[\\\\/]\\d{4}", prd)
  period <- rep(NA_character_, length(prd))
  period[has_ssp & !future_year] <-
    sub(".*_(\\d{4}-\\d{4})\\.gcm$", "\\1", prd[has_ssp & !future_year])
  period[future_year] <- sub(".*[\\\\/](\\d{4})\\.gcm$", "\\1", prd[future_year])
  period[is_normal] <- sub("^Normal_(\\d{4})_(\\d{4}).*", "\\1-\\2", prd[is_normal])
  period[is_year] <- sub("^Year_(\\d{4}).*", "\\1", prd[is_year])

  tibble::tibble(kind = kind, gcm = gcm, scenario = scenario, period = period)
}

#' Build the standard EINP ClimateNA period-code set
#'
#' Convenience constructor for the `prd` vector consumed by
#' [sv_download_climatena()]: one historic normal plus the future GCM-ensemble
#' periods for each SSP (D-13 = 8-GCM ensemble averaged per SSP).
#'
#' @param ssps SSP scenario codes (default all four).
#' @param periods Future normal periods (default the three 30-year windows).
#' @param gcm GCM (ensemble) prefix (default `"8GCMs_ensemble"`).
#' @param historic Historic normal period code, or `NULL` to omit.
#' @return A character vector of ClimateNA period codes.
#' @seealso [sv_download_climatena()]
#' @examples
#' sv_climatena_periods(ssps = "ssp245", periods = "2041-2070")
#' @export
sv_climatena_periods <- function(ssps = c("ssp126", "ssp245", "ssp370", "ssp585"),
                                 periods = c("2011-2040", "2041-2070", "2071-2100"),
                                 gcm = "8GCMs_ensemble",
                                 historic = "Normal_1991_2020.nrm") {
  future <- ssps |>
    purrr::map(\(s) sprintf("%s_%s_%s.gcm", gcm, s, periods)) |>
    purrr::list_c()
  c(historic, future)
}
