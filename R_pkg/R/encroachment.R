# =============================================================================
# encroachment.R  --  sv_encroachment(): how much grassland is being lost?
#
# WHY THIS FILE EXISTS (D-159, notes/105 Layer D).  "How much grassland is EINP
# losing to woody encroachment, and how fast?" is the management question the
# `iencroach` engine exists to answer, and until now the model could not answer
# it in any packaged way: the number had to be reconstructed session by session
# from an image cube, and every reconstruction re-derived the same mask, the same
# unit conversion and the same decade arithmetic by hand.
#
# ⭐ IT NEEDS NO HABITAT REASSIGNMENT.  A cell's `vegtype` never changes in this
# model (it is set once at Mapdata.f:596 and never reassigned -- D-156/D-158), so
# "grassland lost" cannot be read off a class map. It CAN be read off canopy
# cover: the fraction of cells that are STILL CLASSED grassland but now carry
# woody canopy above a threshold. That is what this function reports, and the
# distinction is stated in the returned object rather than papered over.
#
# THREE TRAPS ARE LOAD-BEARING HERE:
#
#  1. ⚠️ THE MASK IS DERIVED FROM THE RUN'S OWN `mapprm.prm`, never from a stored
#     grassland_mask_*.rst. On the SAME 500 m run the stored mask reports +5.00
#     pp/decade where the derived mask reports -0.06 (notes/76 sec 6.3): the
#     stored masks predate the current vegetation map. A stored mask is not a
#     convenience, it is a different question silently answered.
#     [[deck-defect-blast-radius]]
#
#  2. ⚠️ UNITS. The MODEL's canopy cover is a FRACTION (0-1); `IMAGES.F` writes
#     the image cube in PERCENT (0-100). This function reads the image, so it is
#     in percent, and `threshold` is in percent. Getting this backwards is a
#     100x error and has already cost this project a confidently wrong prediction
#     about which way dispfac had to move (notes/103 sec 3c).
#     [[units-and-mapping-traps-s70]]
#
#  3. ⚠️ TREE AND SHRUB ARE REPORTED SEPARATELY, and that is the point rather
#     than a nicety. Real EINP encroachment runs grassland -> shrub -> aspen, and
#     before D-157 the model had no shrub phase at all (D-156). Reporting only
#     total woody cover would hide exactly the mechanism Layer B added.
#
# ⓘ A cell is counted at a threshold when its cover EXCEEDS it (strictly), so
# threshold = 0 counts any cell with any canopy at all -- the colonisation test
# S71f ran by hand.
# =============================================================================

# Resolve the run directory from whatever the caller has to hand: a path, or the
# list sv_run() returns. Kept private.
.sv_enc_run_dir <- function(run) {
  p <- if (is.list(run) && !is.null(run$run_dir)) run$run_dir else run
  if (!is.character(p) || length(p) != 1L || !dir.exists(p))
    stop("`run` must be a run directory, or an sv_run() result carrying one.",
         call. = FALSE)
  normalizePath(p, winslash = "/", mustWork = TRUE)
}

# The run's OWN gis directory, read from the svpaths.dat the model actually used.
.sv_enc_gispath <- function(run_dir) {
  f <- file.path(run_dir, "config", "svpaths.dat")
  if (!file.exists(f))
    stop("no config/svpaths.dat in the run -- cannot locate the run's own GIS ",
         "directory, and guessing one would answer a different question.",
         call. = FALSE)
  ln <- grep("^\\s*gispath", readLines(f, warn = FALSE), value = TRUE)
  if (!length(ln)) stop("svpaths.dat carries no gispath entry.", call. = FALSE)
  p <- trimws(gsub("'", "", sub("^[^=]*=", "", ln[length(ln)])))
  gsub("\\\\", "/", p)
}

# The vegetation map the run actually used, named by its own mapprm.prm. sv_run
# copies the resolution-specific mapprm<res>.prm over mapprm.prm during
# materialisation, so mapprm.prm in the run IS the effective one.
.sv_enc_vegmap <- function(run_dir) {
  f <- file.path(run_dir, "config", "parm", "mapprm.prm")
  if (!file.exists(f))
    stop("no config/parm/mapprm.prm in the run -- the mask must come from the ",
         "run's own map (notes/105 Layer D).", call. = FALSE)
  ln <- grep("^\\s*vegmap\\s*=", readLines(f, warn = FALSE), value = TRUE)
  if (!length(ln)) stop("mapprm.prm carries no vegmap entry.", call. = FALSE)
  v <- sub("^\\s*vegmap\\s*=\\s*'([^']*)'.*$", "\\1", ln[1])
  trimws(v)
}

#' Grassland loss to woody encroachment
#'
#' Reports how much of the landscape that the vegetation map calls **grassland**
#' now carries woody canopy above one or more thresholds -- the "how much
#' grassland are we losing?" number, per decade (D-159).
#'
#' The model never reassigns a cell's vegetation class (`vegtype` is set once at
#' initialisation and never moves -- see `notes/105`), so grassland loss cannot
#' be read from a class map and is instead measured as canopy cover on cells that
#' are still *classed* grassland. Tree and shrub canopy are reported separately
#' as well as combined, because EINP encroachment passes through a shrub phase
#' before aspen closes a canopy (D-156/D-157).
#'
#' @section Mask provenance:
#' The grassland mask is derived from the vegetation map named in the **run's
#' own** `mapprm.prm`, resolved through the run's own `svpaths.dat`. Stored masks
#' such as `grassland_mask_500.rst` are deliberately not used: they predate the
#' current vegetation map and, on one and the same 500 m run, report +5.00
#' pp/decade where the derived mask reports -0.06.
#'
#' @param run A run directory, or the list returned by [sv_run()].
#' @param thresholds Numeric canopy-cover thresholds in **percent** (the units
#'   the image cube is written in; the model's internal cover is a 0-1
#'   fraction). A cell counts at a threshold when its cover strictly exceeds it,
#'   so `0` counts any canopy at all. Default `c(0, 5, 10, 25)`.
#' @param veg_class Integer vegetation class treated as grassland. Default `13`
#'   (EINP grassland). Class 8 is the separate "grass/shrub" class.
#' @param by `"decade"` (default) scores the last image band of each decade of
#'   simulation; `"year"` returns every band.
#' @param crs CRS passed to the image-to-GeoTIFF conversion.
#'
#' @return A tibble with one row per scored period x threshold x layer
#'   (`tree`, `shrub`, `woody`), carrying `year`, `decade`, `threshold_pct`,
#'   `n_cells` (grassland cells in the mask), `n_above`, `area_above_km2`,
#'   `frac_above`, `mean_cover_pct` and `run_is` (see [sv_load()]). Attributes `vegmap`, `mask_cells`,
#'   `cell_km2` and `run_dir` record the provenance.
#'
#' @seealso [sv_c1_blocks()] for the two C1 output blocks; acceptance is scored
#'   by `scoring/score.R` (the C1 gate was retired in ticket A-12).
#' @export
sv_encroachment <- function(run, thresholds = c(0, 5, 10, 25), veg_class = 13L,
                            by = c("decade", "year"), crs = "EPSG:26912") {
  .need_terra()
  by <- match.arg(by)
  stopifnot("`thresholds` must be numeric percentages in [0, 100)" =
              is.numeric(thresholds) && length(thresholds) &&
              all(thresholds >= 0 & thresholds < 100))
  run_dir <- .sv_enc_run_dir(run)

  img <- list.files(run_dir, pattern = "^image1\\.img$", recursive = TRUE,
                    full.names = TRUE)[1]
  if (is.na(img))
    stop("no image1.img in ", run_dir, " -- the run must be configured to write ",
         "the image cube (imgsav/nfout in simcon.prm) for encroachment ",
         "reporting.", call. = FALSE)
  hdr <- sub("\\.img$", ".hdr", img)

  gt <- file.path(tempdir(), paste0("sv_enc_", basename(run_dir)))
  unlink(gt, recursive = TRUE); dir.create(gt, recursive = TRUE)
  suppressMessages(savanna_image_to_geotiff(img, hdr, gt, crs = crs,
                                            verbose = FALSE))
  pick <- function(pat) {
    f <- list.files(gt, pattern = pat, full.names = TRUE)
    if (!length(f)) NULL else terra::rast(f[1])
  }
  Rtree  <- pick("TreeCanopyCover")
  Rshrub <- pick("ShrubCanopyCover")
  if (is.null(Rtree))
    stop("image1 carries no Tree Canopy Cover variable.", call. = FALSE)

  # ---- the mask, from the run's own map -------------------------------------
  vegmap <- .sv_enc_vegmap(run_dir)
  vpath  <- file.path(.sv_enc_gispath(run_dir), vegmap)
  if (!file.exists(vpath))
    stop("the run's own vegmap (", vegmap, ") was not found at ", vpath,
         call. = FALSE)
  vg <- terra::rast(vpath)
  vg <- terra::resample(vg, Rtree[[1]], method = "near")
  m  <- terra::values(vg)[, 1] == as.integer(veg_class)
  m[is.na(m)] <- FALSE
  if (!any(m))
    stop("the derived grassland mask (vegtype == ", veg_class, " in ", vegmap,
         ") selects no cells -- a metric computed on an empty mask reports ",
         "zero for every arm and measures nothing.", call. = FALSE)

  cell_km2 <- prod(terra::res(Rtree)) / 1e6
  bands    <- read_savanna_imghdr(hdr)
  bt       <- savanna_image_band_times(bands, terra::nlyr(Rtree))
  yrs      <- bt$year[seq_len(terra::nlyr(Rtree))]

  # ---- which bands to score -------------------------------------------------
  # A decade is scored on its LAST available band: canopy cover is a state, not
  # a flux, so the decade's endpoint is the meaningful summary.
  dec <- (yrs - min(yrs)) %/% 10L
  idx <- if (by == "decade")
    vapply(split(seq_along(yrs), dec), max, integer(1)) else seq_along(yrs)

  grab <- function(R, b) {
    v <- terra::values(R[[b]])[, 1]
    v[v == -999] <- NA_real_
    v[m]
  }
  layers <- list(tree = Rtree)
  if (!is.null(Rshrub)) layers$shrub <- Rshrub

  rows <- list()
  for (b in idx) {
    vt <- grab(Rtree, b)
    vs <- if (is.null(Rshrub)) NULL else grab(Rshrub, b)
    vv <- list(tree = vt, shrub = vs,
               woody = if (is.null(vs)) NULL else vt + vs)
    for (ln in names(vv)) {
      v <- vv[[ln]]
      if (is.null(v)) next
      ok <- is.finite(v)
      for (th in thresholds) {
        na <- sum(v[ok] > th)
        rows[[length(rows) + 1L]] <- data.frame(
          year           = yrs[b],
          decade         = as.integer(dec[b] + 1L),
          layer          = ln,
          threshold_pct  = th,
          n_cells        = sum(ok),
          n_above        = na,
          area_above_km2 = na * cell_km2,
          frac_above     = if (sum(ok)) na / sum(ok) else NA_real_,
          mean_cover_pct = if (sum(ok)) mean(v[ok]) else NA_real_,
          stringsAsFactors = FALSE)
      }
    }
  }
  out <- tibble::as_tibble(do.call(rbind, rows))
  out$run_is <- .sv_run_is(run_dir)                      # what the run is (I-7)
  attr(out, "vegmap")     <- vegmap
  attr(out, "veg_class")  <- as.integer(veg_class)
  attr(out, "mask_cells") <- sum(m)
  attr(out, "cell_km2")   <- cell_km2
  attr(out, "run_dir")    <- run_dir
  out
}

#' Rate of woody encroachment onto grassland
#'
#' The single trend number the `dispfac`/`dispfacsh` calibration is fitted
#' against: mean woody canopy cover on grassland cells, expressed as percentage
#' points gained per decade, using the same run-derived mask as
#' [sv_encroachment()].
#'
#' @param run A run directory, or the list returned by [sv_run()].
#' @param layer Which canopy to trend: `"woody"` (default, tree + shrub),
#'   `"tree"`, or `"shrub"`.
#' @param ... Passed to [sv_encroachment()] (e.g. `veg_class`, `crs`).
#'
#' @return A one-row tibble: `layer`, `first_year`, `last_year`, `years`,
#'   `cover_first_pct`, `cover_last_pct`, `pp_per_decade`, `run_is`.
#'
#' @section Target:
#' EINP's observed rate is **3.3-3.6 pp woody cover per decade** (the G11 robust
#' Landsat trend; Fent & Richard 1999's air-photo series gives ~3.2).
#' @export
sv_encroachment_rate <- function(run, layer = c("woody", "tree", "shrub"), ...) {
  layer <- match.arg(layer)
  d <- sv_encroachment(run, thresholds = 0, by = "year", ...)
  d <- d[d$layer == layer, , drop = FALSE]
  if (nrow(d) < 2L)
    stop("need at least two image bands to compute a rate; got ", nrow(d),
         call. = FALSE)
  d  <- d[order(d$year), ]
  y0 <- d$year[1]; y1 <- d$year[nrow(d)]
  c0 <- d$mean_cover_pct[1]; c1 <- d$mean_cover_pct[nrow(d)]
  yrs <- y1 - y0
  tibble::tibble(
    layer           = layer,
    first_year      = y0,
    last_year       = y1,
    years           = yrs,
    cover_first_pct = c0,
    cover_last_pct  = c1,
    pp_per_decade   = if (yrs > 0) (c1 - c0) / yrs * 10 else NA_real_,
    run_is          = d$run_is[1])
}
