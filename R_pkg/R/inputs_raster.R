# =============================================================================
# inputs_raster.R  --  sv_geotiff_to_input(): ingest an arbitrary GeoTIFF and
# write a model-readable Idrisi .rst/.rdc input raster.
#
# Decision D-9: GeoTIFF support lives in R, not in the Fortran. The model reads
# inputs via Mapread.f/Headerin.f as Idrisi `.rst` (raw row-major binary) + a
# `.rdc` header parsed STRICTLY by line position. So we:
#   * reproject/resample the GeoTIFF onto the model grid (a gis/ reference);
#   * write the .rst raw, north-row-first (Mapread reads record 1 -> top row),
#     with the datatype the model expects (real=4B, integer=2B, byte=1B);
#   * write the .rdc by CLONING a reference .rdc and substituting only the value
#     fields -- guaranteeing the exact line layout Headerin.f requires.
#
# Uses terra (a package Import). Validate any new map with a real-run round-trip before
# relying on it (.sv_compat / same datatype / row order must match the model).
# =============================================================================

# integer-valued within tolerance?
.sv_is_intish <- function(v) {
  v <- v[!is.na(v)]
  length(v) > 0L && all(abs(v - round(v)) < 1e-6)
}

# Path to the .rdc beside a .rst (or pass a .rdc through).
.sv_rdc_path <- function(ref) {
  if (grepl("\\.rdc$", ref, ignore.case = TRUE)) ref
  else sub("\\.rst$", ".rdc", ref, ignore.case = TRUE)
}

# The grid `ref` with EPSG:26912 as its reference system, if `reference` is a map of
# the deck. The headers of the deck's maps call that system "us83tm12" or "plane",
# names GDAL does not know, so terra can project nothing onto them. Only these two
# names, only in metres, and only with the corners at Elk Island (within about 10 km of
# the deck's own maps); every other grid comes back as it is.
.sv_deck_crs <- function(ref, reference) {
  rdc <- .sv_rdc_path(if (is.character(reference)) reference else terra::sources(ref)[1L])
  if (!grepl("\\.rdc$", rdc, ignore.case = TRUE) || !file.exists(rdc)) return(ref)
  lines <- readLines(rdc, warn = FALSE)
  field <- function(key) {
    i <- grep(paste0("^\\s*", key), lines, ignore.case = TRUE)
    if (length(i)) tolower(trimws(sub("^[^:]*:", "", lines[i[1L]]))) else ""
  }
  e <- as.vector(terra::ext(ref))
  if (field("ref\\. system") %in% c("us83tm12", "plane") &&
      field("ref\\. units") %in% c("m", "metre", "metres", "meter", "meters") &&
      isTRUE(suppressWarnings(as.numeric(field("unit dist"))) == 1) &&
      e[["xmin"]] >= 360000  && e[["xmax"]] <= 393000 &&
      e[["ymin"]] >= 5920000 && e[["ymax"]] <= 5964000)
    terra::crs(ref) <- "EPSG:26912"
  ref
}

# Clone a reference .rdc and substitute the value fields (keeps the exact
# line layout Headerin.f reads by position). Headerin.f reads each field list-directed
# from columns 15 to 49: the corners, the cell size and "max. value" into reals, which
# take 1 and 1.0000000 alike ("min. value" is skipped); "flag value" into a real for a
# real map but into an INTEGER for a byte or integer map, where 255.0000000 stops the model.
.sv_write_rdc <- function(ref_rdc, out, type, ncol, nrow, ext, res,
                          vmin, vmax, nodata) {
  lines <- readLines(ref_rdc, warn = FALSE)
  set <- function(lines, key, val) {
    i <- grep(paste0("^\\s*", key), lines, ignore.case = TRUE)
    if (length(i)) lines[i[1]] <- sub(":.*$", paste0(": ", val), lines[i[1]])
    lines
  }
  num <- function(x) formatC(x, format = "f", digits = 7)
  lines <- set(lines, "data type",  type)
  lines <- set(lines, "file type",  "binary")
  lines <- set(lines, "columns",    ncol)
  lines <- set(lines, "rows",       nrow)
  lines <- set(lines, "min\\. X",   num(ext[["xmin"]]))
  lines <- set(lines, "max\\. X",   num(ext[["xmax"]]))
  lines <- set(lines, "min\\. Y",   num(ext[["ymin"]]))
  lines <- set(lines, "max\\. Y",   num(ext[["ymax"]]))
  lines <- set(lines, "resolution", num(res))
  lines <- set(lines, "min\\. value", num(vmin))
  lines <- set(lines, "max\\. value", num(vmax))
  lines <- set(lines, "flag value", if (is.null(nodata)) "none" else
    if (type == "real") num(nodata) else sprintf("%.0f", nodata))
  writeLines(lines, out)
  invisible(out)
}

#' Convert a GeoTIFF into a model-readable Idrisi input raster
#'
#' Ingests an arbitrary GeoTIFF (any CRS/resolution), reprojects and resamples it
#' onto the model grid defined by a `reference` GIS raster (from the deck's `gis/`
#' folder), and writes the
#' Idrisi `.rst` (+ `.rdc`) pair the SAVANNA model reads -- without touching the
#' model (decision D-9). Use it to supply fire-severity, habitat-class, or other
#' map inputs from modern rasters.
#'
#' The `.rst` is written raw, north-row-first, with the datatype the model expects
#' (`real` 4-byte / `integer` 2-byte / `byte` 1-byte); the `.rdc` is cloned from
#' the reference and its value fields substituted, so the header keeps the exact
#' line layout `Headerin.f` parses. **Validate a new map with a real-run
#' round-trip before relying on it.**
#'
#' @section Reference system of the deck's maps:
#' The headers of the Elk Island maps name their reference system `us83tm12` or
#' `plane`, which GDAL does not know. A `reference` with one of these two names, in
#' metres and with its corners at Elk Island (x 360000 to 393000, y 5920000 to
#' 5964000), is read as EPSG:26912 (NAD83 / UTM zone 12N), so that a map in any real
#' reference system can be brought onto it. Any other `reference` is taken as its file
#' says; if GDAL does not know its system, a map in a real one is refused.
#'
#' GDAL makes no difference between names it does not know. A map (or outline) whose own
#' system it does not know is laid onto such a `reference` by its coordinates,
#' unchecked: also an Idrisi map named `us83tm11` or `latlong` onto one named
#' `us83tm12`. Give such a map its real system first (`terra::crs(x) <- "EPSG:..."`).
#'
#' @param x A GeoTIFF path or `SpatRaster` (first band used).
#' @param out Output `.rst` path (the `.rdc` is written beside it).
#' @param reference A GIS `.rst`/`.rdc` (from `gis/`) at the target resolution;
#'   defines the output grid and the `.rdc` template.
#' @param type `"auto"` (categorical -> byte/integer, continuous -> real), or
#'   force `"real"`/`"integer"`/`"byte"`.
#' @param method Resample method; default `"bilinear"` for real, `"near"` for
#'   categorical.
#' @param mask Optional `SpatRaster`/path; cells where it is 0 or `NA` become
#'   `nodata`.
#' @param nodata Flag value for missing cells; default `-9999` (real/integer) or
#'   `0` (byte).
#' @param crs CRS to assume if `x` lacks one (default `"EPSG:26912"`).
#' @return The output `.rst` path, invisibly.
#' @export
sv_geotiff_to_input <- function(x, out, reference,
                                type = c("auto", "real", "integer", "byte"),
                                method = NULL, mask = NULL, nodata = NULL,
                                crs = "EPSG:26912") {
  type <- match.arg(type)
  r <- .sv_rast(x); if (terra::nlyr(r) > 1L) r <- r[[1L]]
  ref <- .sv_rast(reference)
  if (is.na(terra::crs(r, describe = TRUE)$code) && !nzchar(terra::crs(r)))
    terra::crs(r) <- crs

  if (type == "auto") {
    vv <- terra::values(r)
    type <- if (.sv_is_intish(vv)) {
      rng <- range(vv, na.rm = TRUE)
      if (rng[1] >= 0 && rng[2] <= 127) "byte" else "integer"
    } else "real"
  }
  if (is.null(method)) method <- if (type == "real") "bilinear" else "near"

  # the grid that `y` can be brought onto: as the file says if that is y's own system
  # too, else with the system the deck's names stand for
  grid_for <- function(y) if (isTRUE(terra::same.crs(y, ref))) ref else .sv_deck_crs(ref, reference)
  grid <- grid_for(r)
  aligned <- if (isTRUE(terra::same.crs(r, grid))) {
    terra::resample(r, grid, method = method)
  } else {
    terra::project(r, grid, method = method)
  }

  if (!is.null(mask)) {
    m <- .sv_rast(mask)
    grid <- grid_for(m)
    if (!isTRUE(terra::same.crs(m, grid))) m <- terra::project(m, grid, method = "near")
    else if (!.sv_compat(m, grid)) m <- terra::resample(m, grid, method = "near")
    terra::crs(m) <- terra::crs(aligned)                # one grid, perhaps under two names
    aligned <- terra::mask(aligned, m, maskvalue = 0)
    aligned <- terra::mask(aligned, m)                  # also NA where mask is NA
  }

  if (is.null(nodata)) nodata <- if (type == "byte") 0 else -9999
  v <- terra::values(aligned)[, 1L]
  finite <- v[!is.na(v)]
  v[is.na(v)] <- nodata

  con <- file(out, "wb"); on.exit(close(con))
  switch(type,
    real    = writeBin(as.double(v),          con, size = 4L),
    integer = writeBin(as.integer(round(v)),  con, size = 2L),
    byte    = writeBin(as.integer(round(v)),  con, size = 1L))

  .sv_write_rdc(.sv_rdc_path(reference), sub("\\.rst$", ".rdc", out, ignore.case = TRUE),
                type = type, ncol = terra::ncol(aligned), nrow = terra::nrow(aligned),
                ext = as.list(as.vector(terra::ext(aligned))),
                res = terra::res(aligned)[1L],
                vmin = if (length(finite)) min(finite) else 0,
                vmax = if (length(finite)) max(finite) else 0, nodata = nodata)
  invisible(out)
}


# ---- map-era selection (D-182) ---------------------------------------------

# The four mapprm.prm keys that name an era-specific vegetation layer. Kept in
# one place so a new era cannot be half-applied.
.sv_map_era_keys <- c("vegmap", "treehtmap(1)", "trcancvmap(1)", "shcancvmap(1)")
.sv_map_era_stems <- c(vegmap = "vegtype", `treehtmap(1)` = "tree_height",
                       `trcancvmap(1)` = "treed_area_percent",
                       `shcancvmap(1)` = "shrub_area_percent")

# The layers of an era that were drawn anew on the lakes, ponds and shores, by era and
# resolution; their file names carry "shores". 1983: F-47 (notes/393), the class map.
# 2023: F-70 (notes/429), the class map and, at 100 m, the three cover layers.
.sv_map_era_shores <- list("1983_100" = "vegmap", "1983_500" = "vegmap",
                           "2023_100" = .sv_map_era_keys, "2023_500" = "vegmap")

#' Run on a different vegetation-map era
#'
#' Returns a deck writer that repoints `mapprm.prm`'s four era-specific map keys
#' -- `vegmap`, `treehtmap(1)`, `trcancvmap(1)`, `shcancvmap(1)` -- at the layers
#' for a given AVI era. Pass it in `config$writers` (see [sv_run()]).
#' For `"1983"` the class map is `vegtype_avi1983_shores_*.rst` (F-47, notes/393): the
#' 1983 classes with the lakes and ponds of 1983 as water or sedge fen. The start
#' states in `statesv/` were spun on that map and belong to it.
#' For `"2023"` the class map is `vegtype_avi2023_shores_*.rst` (F-70, notes/429): the
#' 2023 classes with 859 hectares of old lake shore and pond put right: 115 are water and
#' 644 marsh, where satellites and the inventory show water or wet ground, and 100 are as
#' drawn before. That the marsh is cattail is the park's site knowledge. At 100 m
#' the three cover layers follow (`*_avi2023_shores_100.rst`: no trees and no shrubs on
#' the 759 changed cells); at 500 m they stay as they were. The maps used before F-70
#' are still in `gis/`, without `shores` in their names. The saved state of December 2024
#' (`statesv/start_2025`, 100 m) was made on the 2023 maps; `sv_config(start_from = 2025)`
#' takes the two together.
#'
#' The shipped deck names the **1983** maps, which belong to its start states. This
#' function names the 2023 maps in a run's own deck, for the present day and after.
#'
#' @section Why it matters (D-182):
#' The model carries *1983's levels with 2023's arrangement*. On the 1800
#' grassland cells the best predictor of the model's 1983 woody field is AVI
#' **2023** same-cell (Spearman 0.560), beating AVI **1983** (0.416) -- because
#' the deck initialises its woody population from the 2023 map and the
#' encroachment source term is 80--95 % exogenous, i.e. driven by that inherited
#' matrix. A run asking where woody cover sat in a historical year should
#' therefore start from that era's map.
#'
#' @section What this does NOT change:
#' Only the four map keys. The warm-start **state**, the herd series, the fire
#' schedule and every calibrated parameter are untouched -- so a historical-era
#' run started from the shipped warm state is still inheriting a 2023-seeded
#' population. For a clean historical run, combine this with `spinup = FALSE` or
#' a state re-seated on the same era.
#'
#' @param era `"1983"` or `"2023"`.
#' @param resolution `100` or `500`; must match the deck being written.
#' @return A function of one argument (the run's `parm/` directory), suitable
#'   for `config$writers`.
#' @seealso [sv_run()]
#' @examples
#' \dontrun{
#' cfg <- sv_base_config(resolution = 100)
#' cfg$writers <- list(sv_map_era_writer("1983", 100))
#' }
#' @export
sv_map_era_writer <- function(era = c("2023", "1983"), resolution = 100) {
  era <- match.arg(era)
  resolution <- as.integer(resolution)
  if (!resolution %in% c(100L, 500L))
    stop("resolution must be 100 or 500, not ", resolution, call. = FALSE)
  force(era)
  function(parm_dir) {
    p <- file.path(parm_dir, "mapprm.prm")
    if (!file.exists(p)) stop("no mapprm.prm in ", parm_dir, call. = FALSE)
    raw <- readBin(p, "raw", file.size(p))
    txt <- rawToChar(raw)
    crlf <- grepl("\r\n", txt, fixed = TRUE)
    L <- strsplit(txt, if (crlf) "\r\n" else "\n", fixed = TRUE)[[1]]
    for (k in .sv_map_era_keys) {
      pat <- sprintf("^\\s*%s\\s*=", gsub("([()])", "\\\\\\1", k))
      i <- grep(pat, L)
      if (length(i) != 1L)
        stop("expected exactly one '", k, "' line in mapprm.prm, found ",
             length(i), call. = FALSE)
      # the layers drawn anew on the lakes, ponds and shores (F-47, F-70)
      shores  <- if (k %in% .sv_map_era_shores[[sprintf("%s_%d", era, resolution)]]) "_shores" else ""
      newfile <- sprintf("%s_avi%s%s_%d.rst", .sv_map_era_stems[[k]], era, shores, resolution)
      L[i] <- sub("'[^']*'", sprintf("'%s'", newfile), L[i])
    }
    con <- file(p, "wb")
    writeBin(charToRaw(paste0(paste(L, collapse = if (crlf) "\r\n" else "\n"),
                              if (grepl("\n$", txt)) if (crlf) "\r\n" else "\n" else "")), con)
    close(con)
    invisible(p)
  }
}
