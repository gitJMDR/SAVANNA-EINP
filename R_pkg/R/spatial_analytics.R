# =============================================================================
# spatial_analytics.R  --  L3 spatial summaries over the Phase-3 per-variable
# multi-band GeoTIFFs (band = timestep) produced by savanna_spatial.R.
#
#   sv_geotiff_trend()        per-pixel temporal reduction (mean/slope/min/...)
#   sv_geotiff_change()       per-pixel change (between timesteps, or scenarios)
#   sv_zonal()                summarise a raster by zone -> tidy table
#   sv_geotiff_significance() per-pixel mean/sd/t/p across replicate rasters
#
# Each accepts a SpatRaster or a path (read with terra::rast). terra is a
# Suggested dependency (heavy); the functions error cleanly if it is absent.
# Returns are SpatRasters (for further mapping) or tibbles (for plotting/stats).
# (`%||%` is defined in run.R -- same package namespace.)
# =============================================================================

# Coerce x to a SpatRaster (from a SpatRaster or a path), requiring terra.
.sv_rast <- function(x) {
  if (!requireNamespace("terra", quietly = TRUE))
    stop("the spatial functions need the 'terra' package; ",
         "install.packages('terra')", call. = FALSE)
  if (inherits(x, "SpatRaster")) x else terra::rast(x)
}

# Same geometry?
.sv_compat <- function(a, b)
  isTRUE(tryCatch(terra::compareGeom(a, b, stopOnError = FALSE),
                  error = function(e) FALSE))

# Per-pixel OLS slope of layer values against `tt`.
.sv_slope <- function(v, tt) {
  ok <- !is.na(v)
  if (sum(ok) < 2L) return(NA_real_)
  stats::coef(stats::lm(v[ok] ~ tt[ok]))[[2L]]
}

# Expand `runs` into run folders that actually hold .img outputs: each element
# may be a run folder (with native/*.img or *.img directly) or a parent of such.
.sv_geotiff_run_dirs <- function(runs) {
  has_img <- function(d)
    length(list.files(d, pattern = "\\.img$")) > 0L ||
    length(list.files(file.path(d, "native"), pattern = "\\.img$")) > 0L
  out <- character()
  for (p in runs) {
    if (!dir.exists(p)) { warning("not a directory: ", p, call. = FALSE); next }
    if (has_img(p)) { out <- c(out, p); next }
    kids <- list.dirs(p, recursive = FALSE)        # treat as a parent of runs
    out <- c(out, kids[vapply(kids, has_img, logical(1))])
  }
  unique(normalizePath(out, winslash = "/", mustWork = FALSE))
}

#' Build GeoTIFFs from run image outputs, on demand
#'
#' Converts the native SAVANNA `.img`/`.hdr` image outputs of one or more run
#' folders into per-variable multi-band GeoTIFFs (band = timestep), written to a
#' `geotiff/` subfolder of each run. Use it to build maps after a run made with
#' `geotiffs = FALSE` (the [sv_run()] default) -- for a single run, a list of
#' runs, or a whole `runs/` directory at once.
#'
#' @param runs One or more paths: each a run folder (holding `native/*.img` or
#'   `*.img` directly), or a parent directory containing such run folders.
#' @param crs CRS for the output rasters (default Elk Island `"EPSG:26912"`).
#' @param descale If `TRUE`, undo the model's integer scaling (passed through to
#'   the converter).
#' @param overwrite If `FALSE` (default), skip a run whose `geotiff/` already
#'   holds `.tif` files.
#' @param verbose Print per-run progress.
#' @return The `geotiff/` output directories created (invisibly).
#' @seealso [sv_run()], [sv_geotiff_trend()], [sv_geotiff_change()]
#' @export
sv_extract_geotiffs <- function(runs, crs = "EPSG:26912", descale = FALSE,
                                overwrite = FALSE, verbose = TRUE) {
  if (!requireNamespace("terra", quietly = TRUE))
    stop("sv_extract_geotiffs() needs the 'terra' package; ",
         "install.packages('terra')", call. = FALSE)
  dirs <- .sv_geotiff_run_dirs(runs)
  if (!length(dirs)) {
    warning("no run folders with .img outputs found", call. = FALSE)
    return(invisible(character()))
  }
  out <- vapply(dirs, function(rd) {
    img <- if (length(list.files(file.path(rd, "native"), pattern = "\\.img$")))
             file.path(rd, "native") else rd
    dest <- file.path(rd, "geotiff")
    if (!overwrite && dir.exists(dest) &&
        length(list.files(dest, pattern = "\\.tif$"))) {
      if (verbose) message("skip (geotiff/ exists): ", rd)
      return(dest)
    }
    savanna_images_to_geotiff(img, out_dir = dest, crs = crs, descale = descale,
                              verbose = verbose)
    dest
  }, character(1))
  invisible(unname(out))
}

#' Reduce a multi-band GeoTIFF over time, per pixel
#'
#' Collapses a per-variable timestep stack to a single layer: the temporal
#' `"mean"`/`"min"`/`"max"`/`"sd"`/`"median"`, or the per-pixel linear `"slope"`
#' over time (the trend).
#'
#' @param x A multi-band `SpatRaster` or a path to a GeoTIFF.
#' @param stat One of `"mean"`, `"slope"`, `"min"`, `"max"`, `"sd"`, `"median"`.
#' @param times Numeric time for each band (for `"slope"`); defaults to band order.
#' @return A single-layer `SpatRaster`.
#' @seealso [sv_geotiff_change()], [sv_zonal()]
#' @export
sv_geotiff_trend <- function(x, stat = c("mean", "slope", "min", "max", "sd",
                                         "median"), times = NULL) {
  x <- .sv_rast(x); stat <- match.arg(stat)
  out <- if (stat == "slope") {
    tt <- times %||% seq_len(terra::nlyr(x))
    terra::app(x, fun = function(v) .sv_slope(v, tt))
  } else {
    fn <- switch(stat, mean = mean, min = min, max = max,
                 sd = stats::sd, median = stats::median)
    terra::app(x, fun = fn, na.rm = TRUE)
  }
  names(out) <- stat
  out
}

#' Per-pixel change map (between timesteps or between scenarios)
#'
#' With `y = NULL`, the within-stack change `layer(to) - layer(from)` (band index
#' or name). With a second raster `y`, the between-stack difference of each side
#' reduced over time by `stat` (so scenario A minus scenario B). The second raster
#' is resampled to the first if their grids differ.
#'
#' @param x A `SpatRaster` or path (the first/"after" stack).
#' @param y Optional second `SpatRaster`/path (the "before"/baseline scenario).
#' @param from,to Band index or name for the within-stack change (`to` defaults
#'   to the last band).
#' @param stat Temporal reduction used for each side when `y` is given.
#' @return A single-layer `SpatRaster` of differences.
#' @seealso [sv_geotiff_trend()]
#' @export
sv_geotiff_change <- function(x, y = NULL, from = 1, to = NULL, stat = "mean") {
  x <- .sv_rast(x)
  if (is.null(y)) {
    to <- to %||% terra::nlyr(x)
    out <- x[[to]] - x[[from]]
  } else {
    y <- .sv_rast(y)
    rx <- if (terra::nlyr(x) > 1L) sv_geotiff_trend(x, stat) else x
    ry <- if (terra::nlyr(y) > 1L) sv_geotiff_trend(y, stat) else y
    if (!.sv_compat(rx, ry)) ry <- terra::resample(ry, rx)
    out <- rx - ry
  }
  names(out) <- "change"
  out
}

#' Summarise a raster by zone into a tidy table
#'
#' Reduces every band of `x` to one statistic per zone of a categorical `zones`
#' raster (e.g. N/S block, vegetation type, management area), returning a long
#' tibble ready for plotting. `zones` is resampled (nearest) to `x` if needed.
#'
#' @param x A `SpatRaster` or path (one or more bands).
#' @param zones A categorical `SpatRaster`/path of zone ids.
#' @param fun Aggregation function name (default `"mean"`; e.g. `"sum"`, `"min"`).
#' @param na.rm Drop `NA` cells (default `TRUE`).
#' @return A tibble: `zone`, `layer`, and the statistic column (named `fun`).
#' @seealso [sv_geotiff_trend()]
#' @export
sv_zonal <- function(x, zones, fun = "mean", na.rm = TRUE) {
  x <- .sv_rast(x); zones <- .sv_rast(zones)
  if (!.sv_compat(x, zones)) zones <- terra::resample(zones, x, method = "near")
  z <- terra::zonal(x, zones, fun = fun, na.rm = na.rm)
  zcol <- names(z)[1]
  out <- tidyr::pivot_longer(tibble::as_tibble(z), -1, names_to = "layer",
                             values_to = fun)
  names(out)[1] <- "zone"
  out
}

#' Per-pixel significance across replicate rasters
#'
#' Given a list of replicate rasters (e.g. one change map per stochastic-weather
#' seed), returns per-pixel `mean`, `sd`, a one-sample `t` statistic
#' (mean / (sd / sqrt(n))) and its two-sided `p` -- i.e. "is this change
#' consistent across replicates, or just weather noise?" Multi-band inputs are
#' first reduced to one layer by their temporal mean.
#'
#' @param rasters A list of `SpatRaster`s/paths (>= 2 replicates), same geometry.
#' @return A 4-layer `SpatRaster`: `mean`, `sd`, `t`, `p`.
#' @seealso [sv_geotiff_change()]
#' @export
sv_geotiff_significance <- function(rasters) {
  if (length(rasters) < 2L)
    stop("need >= 2 replicate rasters", call. = FALSE)
  rs <- lapply(rasters, function(r) {
    r <- .sv_rast(r)
    if (terra::nlyr(r) > 1L) terra::app(r, mean, na.rm = TRUE) else r
  })
  s <- terra::rast(rs)
  n <- terra::nlyr(s)
  mu  <- terra::app(s, mean, na.rm = TRUE)
  sdv <- terra::app(s, stats::sd, na.rm = TRUE)
  tval <- mu / (sdv / sqrt(n))
  pval <- terra::app(tval, function(v) 2 * stats::pt(-abs(v), df = n - 1L))
  out <- c(mu, sdv, tval, pval)
  names(out) <- c("mean", "sd", "t", "p")
  out
}
