# =============================================================================
# savanna_spatial.R  --  convert SAVANNA ver5c image*.img stacks to GeoTIFF
#
# Part of the Phase 3 output post-processor. The Fortran model is unchanged; this
# layer reads the native Idrisi-style image*.img spatial stacks (+ their .hdr
# sidecars) and writes one georeferenced multi-band GeoTIFF per output variable
# (band = timestep), for analysis in R (terra/stars) or any GIS.
#
#   read_savanna_imghdr()      : parse an image*.hdr
#   read_savanna_image_cube()  : image*.img -> [ncol, nrow, nvar, ntime] array
#   savanna_image_band_times() : derive the calendar time of each band
#   savanna_image_to_geotiff() : one image stack -> per-variable GeoTIFFs   (terra)
#   savanna_images_to_geotiff(): all image stacks in a run folder           (terra)
#
# The hdr/cube functions are base R (no deps); the GeoTIFF writers need `terra`.
#
# Image record layout (from src/ver5c/IMAGES.F, imagesv1..4): the .img is a
# direct-access integer*2 file whose records are grid ROWS (recl = ncols*2).
# Records run, contiguously, as:  time (outer) -> variable -> row (inner),
# each record holding ncols column values left->right. Values are scaled
# integers (see the unit label, e.g. "#/km2*10"); -999 marks a masked cell.
# (image5.img uses a different per-cell layout (recl=2) and is handled
# separately / skipped for now.)
# =============================================================================


# ---- header -----------------------------------------------------------------

# Parse an image*.hdr. Returns a list of geometry, timing, and per-variable
# labels/units/min/max. `ntime` (number of saved timesteps) is NOT in the hdr;
# it is computed from the .img size by read_savanna_image_cube().
read_savanna_imghdr <- function(hdr_path) {
  raw <- readLines(hdr_path, warn = FALSE)
  raw <- sub("\r$", "", raw)
  num <- function(i) as.numeric(trimws(raw[i]))
  int <- function(i) as.integer(trimws(raw[i]))

  nvars <- int(1); nrows <- int(2); ncols <- int(3); ncells <- int(4)
  cellw <- num(5); xll <- num(6); yll <- num(7)
  nfmon <- int(8); nystrt <- int(9)
  imgmon <- as.integer(strsplit(trimws(raw[10]), "\\s+")[[1]])
  imgweek <- int(11)

  lab0 <- 12L
  labels_raw <- raw[lab0:(lab0 + nvars - 1L)]
  # Label layout is 27 chars, but image2 is NOT a single fixed split (D-101).
  # IMAGES.F:131-148: image1/3/4/5/6 write every label with format 200 = a27, so
  # cols 1-18 = name, 19-27 = units. image2 instead writes its first nspmx*2 labels
  # with format 201 = (a11,1x,a8,1x,a6) -- variable, species binname, unit -- and
  # only the final TWO (varlab2a/varlab2b, the "All Spp" rows) with a27. The count
  # is deterministic (nvars = nspmx*2 + 2), so this is a positional split, not a
  # guess. Applying the a27 split to a 201 row truncates any binname longer than 6
  # chars and drags its tail into the unit: "ANPP -      Wetgrass kg/ha" came out
  # as name "ANPP -      Wetgra" / unit "ss kg/ha".
  if (grepl("image2", basename(hdr_path), ignore.case = TRUE) && nvars > 2L) {
    n201 <- nvars - 2L
    i201 <- seq_len(n201); i200 <- (n201 + 1L):nvars
    vname <- character(nvars); vunit <- character(nvars)
    vname[i201] <- trimws(paste(trimws(substr(labels_raw[i201], 1, 11)),
                                trimws(substr(labels_raw[i201], 13, 20))))
    vunit[i201] <- trimws(substr(labels_raw[i201], 22, 27))
    vname[i200] <- trimws(substr(labels_raw[i200], 1, 18))
    vunit[i200] <- trimws(substr(labels_raw[i200], 19, 27))
  } else {
    vname <- trimws(substr(labels_raw, 1, 18))
    vunit <- trimws(substr(labels_raw, 19, 27))
  }

  mm0 <- lab0 + nvars
  mm <- raw[mm0:(mm0 + nvars - 1L)]
  mmv <- lapply(strsplit(trimws(mm), "\\s+"), as.numeric)
  vmax <- vapply(mmv, function(x) x[1], numeric(1))
  vmin <- vapply(mmv, function(x) if (length(x) >= 2) x[2] else NA_real_, numeric(1))

  list(nvars = nvars, nrows = nrows, ncols = ncols, ncells = ncells,
       cellw = cellw, xll = xll, yll = yll, nfmon = nfmon, nystrt = nystrt,
       imgmon = imgmon, imgweek = imgweek,
       vname = vname, vunit = vunit, vmax = vmax, vmin = vmin)
}


# ---- cube -------------------------------------------------------------------

# Read image*.img into a [ncol, nrow, nvar, ntime] integer array (with -999 left
# in place; descaling/masking applied later). ntime is derived from file size.
read_savanna_image_cube <- function(img_path, hdr) {
  bytes <- file.info(img_path)$size
  per_t <- hdr$nrows * hdr$ncols * hdr$nvars * 2
  if (per_t <= 0) stop("bad geometry in hdr for ", basename(img_path))
  if (bytes %% per_t != 0)
    warning(sprintf("%s size %d not a multiple of per-timestep bytes %d",
                    basename(img_path), bytes, per_t))
  ntime <- bytes %/% per_t
  n <- ntime * hdr$nvars * hdr$nrows * hdr$ncols
  v <- readBin(img_path, what = integer(), n = n, size = 2L,
               signed = TRUE, endian = "little")
  # File order: col (fastest) -> row -> var -> time (slowest).
  arr <- array(v, dim = c(hdr$ncols, hdr$nrows, hdr$nvars, ntime))
  attr(arr, "ntime") <- ntime
  arr
}


# ---- band times -------------------------------------------------------------

# Spacing (in months) between saved months, from the imgmon flag vector. SAVANNA
# requires evenly spaced saved months (Init.f), so this is a single interval.
.savanna_imgmon_interval <- function(imgmon) {
  on <- which(imgmon == 1L)
  # D-160 (S72). ONE flagged month means ANNUAL sampling -- imgmon flags which
  # months of EVERY year are saved, so a single flag is a 12-month interval, not
  # a 1-month one. Returning 1L here dated every band after the first one month
  # later instead of one year later: a 30-band annual cube starting Dec 1983 was
  # reported as Dec 1983, Jan 1984, ... Apr 1986, compressing 30 years into 3.
  # Caught by S72b, which found sv_encroachment_rate() reporting 3.80 pp/decade
  # where S71f's hand computation over the same two bands gave 0.39 -- the pixel
  # values agreed exactly and only the time base was wrong.
  # ⓘ The SHIPPED deck sets imgmon = 1,1,...,1 (all 12 months), where the spacing
  # is inferable and this function was always right. The bug bites only runs that
  # reduce imgmon to save space -- which is what the 30-yr 100 m encroachment
  # runs do, and why it surfaced here.
  if (length(on) <= 1L) return(12L)
  d <- unique(diff(on))
  if (length(d) == 1L) d else min(d)   # fall back to min if irregular
}

# Calendar time of each band. With imgweek=0 there is one band per saved month;
# with imgweek=1 each saved month is split into 4 weekly bands. Returns a
# data.frame(band, year, month, week) of length ntime.
savanna_image_band_times <- function(hdr, ntime) {
  step <- .savanna_imgmon_interval(hdr$imgmon)
  per_month <- if (isTRUE(hdr$imgweek == 1L)) 4L else 1L
  n_months <- ntime %/% per_month
  start0 <- (hdr$nfmon - 1L)                       # 0-based month-of-year start
  mo_idx <- start0 + (seq_len(n_months) - 1L) * step
  year <- hdr$nystrt + mo_idx %/% 12L
  month <- (mo_idx %% 12L) + 1L
  if (per_month == 1L) {
    data.frame(band = seq_len(ntime), year = year, month = month,
               week = NA_integer_)
  } else {
    data.frame(band = seq_len(ntime),
               year = rep(year, each = 4L),
               month = rep(month, each = 4L),
               week = rep(1:4, times = n_months))
  }
}


# ---- GeoTIFF writers (require terra) ----------------------------------------

.need_terra <- function() {
  if (!requireNamespace("terra", quietly = TRUE))
    stop("package 'terra' is required for GeoTIFF output. install.packages('terra')")
}

# Filesystem-safe short token from a variable label.
.savanna_var_slug <- function(name, idx) {
  s <- gsub("[^A-Za-z0-9]+", "", name)
  if (!nzchar(s)) s <- "var"
  sprintf("%02d_%s", idx, substr(s, 1, 24))
}

# Descale a variable's values to physical units when the unit label encodes a
# multiplier (e.g. "#/km2*10" -> divide by 10). Otherwise unchanged.
.savanna_descale <- function(vals, unit) {
  if (grepl("\\*100", unit)) return(vals / 100)
  if (grepl("\\*10", unit))  return(vals / 10)
  vals
}

# Convert ONE image stack (e.g. image1) to per-variable multi-band GeoTIFFs.
# Writes <prefix>__<NN_varname>.tif for each variable, plus a band-time CSV and
# a variable-metadata CSV. Returns an invisible character vector of files written.
savanna_image_to_geotiff <- function(img_path, hdr_path, out_dir,
                                      crs = "EPSG:26912",
                                      prefix = sub("\\.img$", "", basename(img_path)),
                                      descale = FALSE, mask_value = -999L,
                                      flip_vertical = TRUE,
                                      verbose = TRUE) {
  .need_terra()
  hdr <- read_savanna_imghdr(hdr_path)
  cube <- read_savanna_image_cube(img_path, hdr)
  ntime <- attr(cube, "ntime")
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

  ext <- terra::ext(hdr$xll, hdr$xll + hdr$ncols * hdr$cellw,
                    hdr$yll, hdr$yll + hdr$nrows * hdr$cellw)
  bt <- savanna_image_band_times(hdr, ntime)
  band_names <- if (all(is.na(bt$week)))
    sprintf("%04d-%02d", bt$year, bt$month)
  else
    sprintf("%04d-%02d-w%d", bt$year, bt$month, bt$week)

  written <- character()
  for (iv in seq_len(hdr$nvars)) {
    vals <- matrix(NA_real_, nrow = hdr$nrows * hdr$ncols, ncol = ntime)
    for (it in seq_len(ntime)) {
      m <- t(cube[, , iv, it])          # [nrow, ncol]; row 1 = first .img row
      # The .img first row is the SOUTH edge of the window, but terra fills cells
      # from the top (north) down -- so flip rows to get a north-up GeoTIFF.
      if (flip_vertical) m <- m[hdr$nrows:1, , drop = FALSE]
      vals[, it] <- as.vector(t(m))     # row-major cell order for terra
    }
    vals[vals == mask_value] <- NA
    if (descale) vals <- .savanna_descale(vals, hdr$vunit[iv])

    r <- terra::rast(nrows = hdr$nrows, ncols = hdr$ncols, nlyrs = ntime,
                     extent = ext, crs = crs)
    terra::values(r) <- vals
    names(r) <- band_names

    # short name: image number + variable, e.g. "1_01_Precipitation.tif"
    f <- file.path(out_dir, sprintf("%s_%s.tif", gsub("\\D", "", prefix),
                                    .savanna_var_slug(hdr$vname[iv], iv)))
    terra::writeRaster(r, f, overwrite = TRUE,
                       gdal = c("COMPRESS=DEFLATE", "PREDICTOR=2"))
    written <- c(written, f)
  }

  # sidecar metadata
  utils::write.csv(
    data.frame(prefix = prefix, var_index = seq_len(hdr$nvars),
               variable = hdr$vname, units = hdr$vunit,
               file = basename(written), descaled = descale,
               stringsAsFactors = FALSE),
    file.path(out_dir, paste0(prefix, "_variables.csv")), row.names = FALSE)
  bt$prefix <- prefix
  utils::write.csv(bt[, c("prefix", "band", "year", "month", "week")],
                   file.path(out_dir, paste0(prefix, "_bands.csv")),
                   row.names = FALSE)

  if (verbose)
    message(sprintf("%s: %d variables x %d bands -> %d GeoTIFF(s) in %s",
                    prefix, hdr$nvars, ntime, length(written), out_dir))
  invisible(written)
}

# Convert every non-empty image{1..4,6}.img in a run folder.  image5 has a
# different per-cell layout (recl=2) and is handled separately; image6 (F3 inc-2d,
# per-cell fireline intensity) shares image4's layout so it reads with the same path.
savanna_images_to_geotiff <- function(run_dir, out_dir = file.path(run_dir, "geotiff"),
                                      crs = "EPSG:26912", descale = FALSE,
                                      flip_vertical = TRUE, which = c(1:4, 6L),
                                      verbose = TRUE) {
  .need_terra()
  written <- list()
  for (n in which) {
    img <- file.path(run_dir, sprintf("image%d.img", n))
    hdr <- file.path(run_dir, sprintf("image%d.hdr", n))
    if (!file.exists(img) || !file.exists(hdr)) next
    if (file.info(img)$size == 0) {
      if (verbose) message(sprintf("image%d.img empty - skipped (feature off)", n))
      next
    }
    written[[as.character(n)]] <-
      savanna_image_to_geotiff(img, hdr, out_dir, crs = crs, descale = descale,
                               flip_vertical = flip_vertical, verbose = verbose)
  }
  if (verbose && !length(written))
    message("no non-empty image stacks found in ", run_dir)
  invisible(written)
}
