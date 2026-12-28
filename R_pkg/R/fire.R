# =============================================================================
# fire.R  --  Phase F0: R-side prescribed-fire authoring + fire output helpers.
#
# Lets a user add a prescribed burn by supplying an OUTLINE + a date -- no model
# change (decision D-9: format conversion lives in R; the model reads native
# Idrisi `.rst` footprints + a `mapprm.prm` schedule).  See notes/20 + notes/21.
#
#   sv_read_fire_schedule()  : parse the mapprm.prm fire block -> tidy schedule
#   sv_write_fire_schedule() : write a schedule back into mapprm.prm
#   sv_rasterize_burn()      : burn outline (polygon) -> Idrisi byte `.rst` mask
#   sv_add_fire()            : outline + year/month -> footprint + schedule entry
#   sv_load_fire()           : tidy a run's fire time-series (pptsnfire*.out)
#   sv_fire_summary()        : per-year area burned / number of fires
#   sv_load_firediag()       : tidy the ifiremod=4 fire-behaviour diag (firediag.out)
#
# The mapprm.prm fire schedule is a Fortran namelist with INDEXED array elements
# (`nfyear(3)=1986`, `firefl(3)='...'`) and -- in the live EINP deck -- TWO
# `nfires=` assignments (a `nfires=0` template then the real `nfires=18`); under
# namelist semantics the LAST assignment wins -- but only WITHIN the group, up to
# its `/` terminator (the 500 m deck parks more dead `nfires=` text after it).
# Both the reader and the writer scope themselves to that terminator.  The generic
# line-preserving namelist tools in parm.R do NOT address indexed elements, so the
# schedule gets a dedicated parser/writer here.  Invariant: non-fire lines of
# mapprm.prm are preserved byte-for-byte; the fire block is normalised to one
# canonical block.
#
# Deck/raster I/O is base R + terra (reusing parm.R / inputs_raster.R helpers);
# the analysis-facing loaders are tidyverse, like load.R.
# =============================================================================


# ---- fire-schedule I/O (base R; model-deck interfacing) ---------------------

# Array keys that make up a per-fire schedule record.
.sv_fire_keys <- c("nfyear", "nfmnth", "nfweek", "firefl", "nonspatlfire")

# Is this (comment-stripped) line part of the fire schedule? (`nfires=` scalar
# or an indexed array element of one of the fire keys).
.sv_is_fire_line <- function(code) {
  grepl("^\\s*nfires\\s*=", code, ignore.case = TRUE) ||
    grepl(sprintf("^\\s*(%s)\\s*\\(\\s*\\d+\\s*\\)\\s*=",
                  paste(.sv_fire_keys, collapse = "|")),
          code, ignore.case = TRUE)
}

# Resolve a mapprm.prm path: accept the file, or a directory holding it.
.sv_mapprm_path <- function(path) {
  if (dir.exists(path)) path <- file.path(path, "mapprm.prm")
  if (!file.exists(path))
    stop("mapprm.prm not found: ", path, call. = FALSE)
  path
}

#' Read the prescribed-fire schedule from a `mapprm.prm`
#'
#' Parses the fire block of a SAVANNA `mapprm.prm` namelist into a tidy schedule.
#' Handles the indexed array elements (`nfyear(i)`, `firefl(i)`, ...) and honours
#' namelist "last assignment wins" semantics (so the live EINP deck's `nfires=0`
#' template followed by the real `nfires=18` resolves to the 18 real fires).
#'
#' Only the `&mapprm` group is scanned -- everything at or before its closing
#' `/` terminator. Text after the terminator is dead to the model (the 500 m
#' deck keeps a commented-out template there), so it is dead to the reader too.
#'
#' @param path Path to a `mapprm.prm` (or a directory containing it).
#' @return A tibble with one row per scheduled fire: `index`, `year`, `month`,
#'   `week`, `map` (footprint `.rst` filename), and `severity` (the non-spatial
#'   severity `nonspatlfire`, `NA` for spatial/footprint fires). Carries an
#'   `annual` attribute (`TRUE` when `nfires < 0`, i.e. annual-fire mode).
#' @seealso [sv_write_fire_schedule()], [sv_add_fire()]
#' @export
sv_read_fire_schedule <- function(path) {
  path <- .sv_mapprm_path(path)
  lines <- readLines(path, warn = FALSE)

  # Scan only the &mapprm GROUP -- "last assignment wins" holds WITHIN the group,
  # but the namelist ends at its `/` terminator and the model reads nothing past
  # it. The live 500 m deck (mapprm500.prm) carries dead template text after the
  # terminator ending in `nfires=0`; scanning the whole file resolved nfires to 0
  # and reported a fire-free deck for the 18 real EINP burns -- which then had
  # sv_add_fire() write that empty schedule back, deleting them. Match the writer,
  # which has always scoped its insert to the terminator. Fall back to the whole
  # file only when there is no &mapprm group to scope to.
  # A-2b: the terminator by the reader's rule, so a `/` sharing the last
  # entry's line ends the scan there (only the text before it is read)
  term <- .sv_group_terminator(lines, "mapprm")
  if (!is.na(term)) {
    lines <- lines[seq_len(term)]
    lines[term] <- substr(lines[term], 1L, attr(term, "col") - 1L)
  }

  nf <- NA_integer_
  arr <- list()                              # arr[[key]][[index]] = value (last wins)
  arr_re <- sprintf("^\\s*(%s)\\s*\\(\\s*(\\d+)\\s*\\)\\s*=\\s*(.*\\S)\\s*$",
                    paste(.sv_fire_keys, collapse = "|"))
  for (raw in lines) {
    code <- .sv_strip_comment(raw)
    sc <- regmatches(code, regexec("^\\s*nfires\\s*=\\s*(-?\\d+)", code,
                                   ignore.case = TRUE))[[1]]
    if (length(sc) == 2L) { nf <- as.integer(sc[2]); next }
    m <- regmatches(code, regexec(arr_re, code, ignore.case = TRUE))[[1]]
    if (length(m) == 4L) {
      key <- tolower(m[2]); idx <- m[3]
      arr[[key]][[idx]] <- .sv_parse_value(m[4])
    }
  }
  if (is.na(nf)) stop("no 'nfires' assignment found in ", basename(path), call. = FALSE)

  annual <- nf < 0L
  n <- if (annual) 1L else nf
  idx <- seq_len(n)
  cell <- function(key, i) arr[[key]][[as.character(i)]]   # NULL if absent
  int_of <- function(key) vapply(idx, function(i) {
    v <- cell(key, i); if (is.null(v)) NA_integer_ else as.integer(v[[1]])
  }, integer(1))

  sched <- tibble::tibble(
    index = idx,
    year  = int_of("nfyear"),
    month = int_of("nfmnth"),
    week  = int_of("nfweek"),
    map   = vapply(idx, function(i) {
      v <- cell("firefl", i); if (is.null(v)) NA_character_ else trimws(as.character(v[[1]]))
    }, character(1)),
    severity = vapply(idx, function(i) {
      v <- cell("nonspatlfire", i); if (is.null(v)) NA_real_ else as.numeric(v[[1]])
    }, double(1))
  )
  attr(sched, "annual") <- annual
  sched
}

# Build the canonical fire block (a character vector of lines) from a schedule.
.sv_fire_block <- function(schedule, comment = TRUE) {
  n <- nrow(schedule)
  has_sev <- "severity" %in% names(schedule) && any(!is.na(schedule$severity))
  cm <- function(txt) if (comment) txt else ""
  rows <- unlist(lapply(seq_len(n), function(i) {
    r <- c(
      sprintf(" nfyear(%d)=%d%s", i, schedule$year[i],  cm("                 ! Year of fire")),
      sprintf(" nfmnth(%d)=%d%s", i, schedule$month[i], cm("                 ! Month of fire")),
      sprintf(" nfweek(%d)=%d%s", i, schedule$week[i],  cm("                 ! Week of month")),
      sprintf(" firefl(%d)='%s'%s", i, schedule$map[i], cm("    ! Fire footprint map")))
    if (has_sev && !is.na(schedule$severity[i]))
      r <- c(r, sprintf(" nonspatlfire(%d)=%g", i, schedule$severity[i]))
    r
  }), use.names = FALSE)
  c(sprintf(" nfires=%d%s", n, cm("                       ! Number of fires (-1 if annual)")),
    rows)
}

#' Write a prescribed-fire schedule into a `mapprm.prm`
#'
#' Replaces the fire block of a `mapprm.prm` with the given schedule, leaving all
#' other namelist lines byte-for-byte unchanged. The fire block is normalised to
#' a single canonical block just before the group terminator (so the live deck's
#' duplicate `nfires` template/real blocks collapse to one).
#'
#' @param schedule A schedule data frame/tibble with at least `year`, `month`,
#'   `week`, `map` columns (e.g. from [sv_read_fire_schedule()]); an optional
#'   `severity` column writes `nonspatlfire`.
#' @param path Source `mapprm.prm` (or a directory containing it).
#' @param out Output path (defaults to `path`, i.e. in place).
#' @param comment Append explanatory `!`-comments to the written lines
#'   (default `TRUE`).
#' @return `out`, invisibly.
#' @seealso [sv_read_fire_schedule()], [sv_add_fire()]
#' @export
sv_write_fire_schedule <- function(schedule, path, out = NULL, comment = TRUE) {
  path <- .sv_mapprm_path(path)
  if (is.null(out)) out <- path
  req <- c("year", "month", "week", "map")
  miss <- setdiff(req, names(schedule))
  if (length(miss))
    stop("schedule is missing column(s): ", paste(miss, collapse = ", "), call. = FALSE)
  schedule <- as.data.frame(schedule, stringsAsFactors = FALSE)

  raw <- readChar(path, file.info(path)$size, useBytes = TRUE)
  eol <- if (grepl("\r\n", raw, fixed = TRUE)) "\r\n" else "\n"
  lines <- readLines(path, warn = FALSE)
  term <- .sv_group_terminator(lines, "mapprm")
  if (is.na(term))
    stop("no &mapprm '/' terminator in ", basename(path), call. = FALSE)

  # A-2b: a fire entry that shares its line with the group terminator
  # (`firefl(2)='b.rst' /`) gives up its entry but keeps the terminator
  if (.sv_is_fire_line(.sv_strip_comment(substr(lines[term], 1L, attr(term, "col") - 1L)))) {
    indent <- sub("\\S.*$", "", lines[term])
    lines[term] <- paste0(indent, substring(lines[term], attr(term, "col")))
  }
  is_fire <- vapply(lines, function(l) .sv_is_fire_line(.sv_strip_comment(l)),
                    logical(1), USE.NAMES = FALSE)
  kept <- lines[!is_fire]

  # the new block goes just before the terminator the reader finds
  newlines <- .sv_insert_in_group(kept, "mapprm", .sv_fire_block(schedule, comment))

  con <- file(out, open = "wb"); on.exit(close(con))
  writeChar(paste0(paste(newlines, collapse = eol), eol), con, eos = NULL)
  invisible(out)
}


# ---- footprint rasterizer (terra; reuses inputs_raster.R) -------------------

# The model-grid reference `.rst` when the caller doesn't supply one: the grid is that
# of the deck's own vegetation map (`vegmap` in mapprm.prm), because gis/ holds maps of
# 100 m and of 500 m side by side. A fire map on that grid is taken before the
# vegetation map itself: the new header is cloned from it, title and legend included.
.sv_fire_reference <- function(gis_dir, mapprm) {
  map <- trimws(as.character(sv_get_parm(sv_read_parm(mapprm), "vegmap") %||% ""))[1L]
  veg <- file.path(gis_dir, map)
  if (!nzchar(map) || !file.exists(veg))
    stop("the grid of the deck is not known: its vegetation map (vegmap = '", map,
         "' in ", mapprm, ") is not in ", gis_dir,
         "; pass reference = a map on the grid of the run", call. = FALSE)
  grid  <- .sv_rast(veg)
  fires <- list.files(gis_dir, pattern = "(?i)^fire_.*\\.rst$", full.names = TRUE)
  Find(function(f) .sv_compat(.sv_rast(f), grid), fires) %||% veg
}

#' Rasterize a burn outline to a model-readable footprint
#'
#' Converts a burn-unit outline (a polygon: an `sf`/`SpatVector` object, or a
#' path to a shapefile/GeoPackage) into the Idrisi byte `.rst` (+ `.rdc`)
#' burn-mask the SAVANNA model reads as a fire footprint -- `1` inside the
#' outline, `0` outside -- on the model grid defined by `reference`. No model
#' change (decision D-9; built on [sv_geotiff_to_input()]).
#'
#' Severity is **not** prescribed here: the footprint is a binary burn mask and
#' `ifiremod=4` computes per-cell severity from fuel/weather (decision D-24).
#'
#' @param outline A polygon `SpatVector`/`sf`, or a path readable by
#'   `terra::vect()` (shapefile, GeoPackage, ...); not a raster.
#' @param out Output `.rst` path (the `.rdc` is written beside it).
#' @param reference A GIS `.rst`/`.rdc` (from the deck's `gis/`) defining the
#'   output grid at the model resolution.
#' @param field Optional attribute/column to burn instead of a binary mask (for
#'   advanced use); default `NULL` = binary 0/1 mask.
#' @param touches If `TRUE` (default) include every grid cell the outline
#'   touches (good for small/thin burns), not only cell-centre hits.
#' @param crs CRS to assume if `outline` lacks one (default `"EPSG:26912"`,
#'   Elk Island); a message says so. An outline that marks no cell of the map is
#'   refused, and the message gives both extents.
#' @inheritSection sv_geotiff_to_input Reference system of the deck's maps
#' @return The output `.rst` path, invisibly.
#' @seealso [sv_add_fire()], [sv_geotiff_to_input()]
#' @export
sv_rasterize_burn <- function(outline, out, reference, field = NULL,
                              touches = TRUE, crs = "EPSG:26912") {
  if (!requireNamespace("terra", quietly = TRUE))
    stop("sv_rasterize_burn() needs the 'terra' package; ",
         "install.packages('terra')", call. = FALSE)
  v <- if (inherits(outline, "SpatVector")) outline else terra::vect(outline)
  if (is.na(terra::crs(v, describe = TRUE)$code) && !nzchar(terra::crs(v))) {
    message("the outline names no reference system: its coordinates are taken as ", crs,
            " (another one: crs =)")
    terra::crs(v) <- crs
  }
  ref <- .sv_rast(reference)
  if (!isTRUE(terra::same.crs(v, ref))) {
    ref <- .sv_deck_crs(ref, reference)
    if (!isTRUE(terra::same.crs(v, ref))) v <- terra::project(v, ref)
  }

  r <- if (is.null(field)) terra::rasterize(v, ref, background = 0, touches = touches)
       else terra::rasterize(v, ref, field = field, background = 0, touches = touches)

  # an empty map would be a fire that burns nothing and says nothing
  if (!any(terra::values(r) != 0, na.rm = TRUE)) {
    ov <- as.vector(terra::ext(v)); og <- as.vector(terra::ext(ref))
    apart <- !isTRUE(ov[["xmin"]] < og[["xmax"]] && ov[["xmax"]] > og[["xmin"]] &&
                       ov[["ymin"]] < og[["ymax"]] && ov[["ymax"]] > og[["ymin"]])
    says <- function(e) sprintf("x %.0f to %.0f, y %.0f to %.0f",
                                e[["xmin"]], e[["xmax"]], e[["ymin"]], e[["ymax"]])
    stop("no cell would burn: the outline ",
         if (apart) "misses the map" else "marks no cell of the map",
         ". Outline: ", says(ov), "; map: ", says(og), " (both in the map's system). ",
         if (apart) "Is the outline's reference system right (crs =)?"
         else "Is it smaller than a cell (touches = TRUE), or its `field` 0?", call. = FALSE)
  }

  # Byte mask; nodata=255 (an unused value) so the valid 0 = unburned cells are
  # NOT treated as missing by the model.
  sv_geotiff_to_input(r, out = out, reference = reference, type = "byte",
                      nodata = 255)
  invisible(out)
}


# ---- one-call add-a-fire ----------------------------------------------------

#' Add a prescribed fire to a run deck from an outline + date
#'
#' The headline convenience: given a burn-unit outline and a year/month, this
#' rasterizes the outline into a footprint `.rst` in the deck's `gis/` folder and
#' inserts the matching entry into `mapprm.prm`'s fire schedule -- so the next run
#' burns that unit at that time. Zero model change (decision D-9).
#'
#' It writes into the two folders you name. To leave the project as it is, give it a
#' copy of `gis/` and call it from a writer, which gets the run's own deck (example).
#'
#' @param outline Burn-unit polygon (`sf`/`SpatVector` or a path), as for
#'   [sv_rasterize_burn()].
#' @param year,month Calendar year and month (1-12) of the burn.
#' @param parm_dir Deck parameter folder holding `mapprm.prm`.
#' @param gis_dir GIS folder to write the footprint `.rst` into (and the source
#'   of the grid reference).
#' @param week Week of the month (1-4; default 2, matching the EINP deck).
#' @param name Footprint base name (no extension); default `fire_<year>_<month>`.
#'   Keep the resulting `<name>.rst` filename under ~40 characters (the model's
#'   `firefl` field is `character*45`).
#' @param reference Grid reference `.rst`; default = a map in `gis_dir` on the grid of
#'   the deck's own vegetation map (`vegmap` in `mapprm.prm`). It stops if that map is
#'   not in `gis_dir`.
#' @param severity Optional non-spatial severity to record (`nonspatlfire`);
#'   normally left `NULL` (footprint = binary mask, severity computed).
#' @param overwrite Overwrite an existing footprint of the same name
#'   (default `FALSE`).
#' @param ... Passed to [sv_rasterize_burn()] (e.g. `touches`, `crs`).
#' @return The updated schedule tibble, invisibly.
#' @seealso [sv_rasterize_burn()], [sv_write_fire_schedule()]
#' @examples
#' \dontrun{
#' dir.create("gis_burn")
#' file.copy(list.files("gis", full.names = TRUE), "gis_burn")
#' add_burn <- function(parm_dir)
#'   sv_add_fire("my_burn.shp", year = 1984, month = 5, parm_dir = parm_dir,
#'               gis_dir = "gis_burn", overwrite = TRUE)
#' res <- sv_run(sv_config(resolution = 500, horizon = 24, gis_dir = "gis_burn",
#'                         writers = list(add_burn)))
#' }
#' @export
sv_add_fire <- function(outline, year, month, parm_dir, gis_dir,
                        week = 2L, name = NULL, reference = NULL,
                        severity = NULL, overwrite = FALSE, ...) {
  stopifnot(dir.exists(parm_dir), dir.exists(gis_dir))
  mapprm <- file.path(parm_dir, "mapprm.prm")
  if (!file.exists(mapprm)) stop("no mapprm.prm in ", parm_dir, call. = FALSE)
  if (is.null(reference)) reference <- .sv_fire_reference(gis_dir, mapprm)
  if (is.null(name)) name <- sprintf("fire_%d_%02d", year, month)

  out_rst <- file.path(gis_dir, paste0(name, ".rst"))
  if (file.exists(out_rst) && !overwrite)
    stop(basename(out_rst), " already exists in gis/; use overwrite = TRUE or a ",
         "different name=", call. = FALSE)

  # the schedule first: if it cannot take the fire, no map is written
  sched <- sv_read_fire_schedule(mapprm)
  if (isTRUE(attr(sched, "annual")))
    stop("mapprm.prm is in annual-fire mode (nfires < 0); ",
         "edit the schedule explicitly instead", call. = FALSE)

  # and if a later step fails, no new map stays behind
  was_there <- file.exists(out_rst); added <- FALSE
  on.exit(if (!added && !was_there) unlink(c(out_rst, .sv_rdc_path(out_rst))), add = TRUE)
  sv_rasterize_burn(outline, out = out_rst, reference = reference, ...)

  cols <- c("index", "year", "month", "week", "map", "severity")
  new <- data.frame(index = nrow(sched) + 1L, year = as.integer(year),
                    month = as.integer(month), week = as.integer(week),
                    map = basename(out_rst),
                    severity = if (is.null(severity)) NA_real_ else as.numeric(severity),
                    stringsAsFactors = FALSE)
  sched2 <- rbind(as.data.frame(sched)[cols], new[cols])

  # D-183 (S80): THE MODEL REQUIRES CHRONOLOGICAL ORDER AND HARD-STOPS OTHERWISE.
  # Mapdata.f:287-302 walks the schedule and calls stop() with "Fires must be in
  # sequential order" if nfyear(n) < nfyear(n-1), or if the years tie and
  # nfmnth(n) < nfmnth(n-1). Appending is therefore only safe for a fire later
  # than every existing entry; adding an earlier one (e.g. backfilling the 1994
  # burns into a schedule that already runs to 2024 -- D-176) produced a deck the
  # model refuses to start.
  ord <- order(sched2$year, sched2$month)
  reordered <- !identical(ord, seq_len(nrow(sched2)))
  sched2 <- sched2[ord, , drop = FALSE]
  sched2$index <- seq_len(nrow(sched2))
  rownames(sched2) <- NULL
  sv_write_fire_schedule(sched2, mapprm)
  added <- TRUE

  message(sprintf("Added fire '%s' (%d-%02d, week %d) -> gis/%s; schedule now has %d fires.%s",
                  name, year, month, week, basename(out_rst), nrow(sched2),
                  if (reordered)
                    sprintf(" Schedule re-sorted into chronological order (new entry at index %d) -- the model requires it.",
                            which(sched2$year == as.integer(year) &
                                    sched2$month == as.integer(month))[1])
                  else ""))
  invisible(tibble::as_tibble(sched2))
}


# ---- fire output helpers (tidyverse; build on sv_load) ----------------------

#' Load a run's fire time-series
#'
#' Tidies the fire metrics a run writes to `pptsnfire.out` (and any per-block
#' `pptsnfire_<block>.out`): area burned (`BurnArea`, square kilometres), number of
#' fires, and mean fire size (`FireSize`, square kilometres), per timestep. A thin
#' fire-focused wrapper over [sv_load()].
#'
#' For a flame-height map, run with `imgfire = 1` and build the GeoTIFF from
#' `image4.img` with [sv_extract_geotiffs()].
#'
#' @param run_dir Directory holding the model's `.out` outputs.
#' @param scenario Scenario label stamped on every row (default `"unnamed"`).
#' @param seed Random-number seed; if `NA`, read from `simcon.prm`.
#' @param simcon_path Path to the run's `simcon.prm`; auto-detected if `NULL`.
#' @param ... Passed to [sv_load()].
#' @return A tidy tibble of the fire variables (rows where `variable` names a
#'   burn/fire metric), with the usual `scenario/seed/block/year/month/variable/
#'   value` columns.
#' @seealso [sv_fire_summary()], [sv_load()], [sv_extract_geotiffs()]
#' @export
sv_load_fire <- function(run_dir, scenario = "unnamed", seed = NA_integer_,
                         simcon_path = NULL, ...) {
  stopifnot(dir.exists(run_dir))
  files <- list.files(run_dir, pattern = "(?i)^pptsnfire.*\\.out$")
  if (!length(files))
    stop("no pptsnfire*.out in ", run_dir,
         " (run with fire on, ifiref = 1)", call. = FALSE)
  d <- sv_load(run_dir, scenario = scenario, seed = seed,
               simcon_path = simcon_path, files = files, ...)
  dplyr::filter(d, grepl("burn|fire", .data[["variable"]], ignore.case = TRUE))
}

#' Summarise fire activity to per-year totals
#'
#' Collapses a tidy fire frame from [sv_load_fire()] to total area burned (ha)
#' and number of fires per grouping (by default per scenario/seed/block/year).
#' The model writes `BurnArea` in square kilometres with one decimal, so each fire is
#' known to the nearest 10 ha.
#'
#' @param data A tidy fire frame from [sv_load_fire()].
#' @param by Grouping columns (those present are used). Default
#'   `c("scenario","seed","block","year")`.
#' @return A tibble: the grouping columns plus `area_burned_ha` and `n_fires`.
#' @seealso [sv_load_fire()]
#' @export
sv_fire_summary <- function(data, by = c("scenario", "seed", "block", "year")) {
  stopifnot("variable" %in% names(data), "value" %in% names(data))
  by <- intersect(by, names(data))
  burn  <- data[grepl("burn",    data$variable, ignore.case = TRUE), , drop = FALSE]
  fires <- data[grepl("firenum", data$variable, ignore.case = TRUE), , drop = FALSE]
  # BurnArea is in km2 (Svland.f: cells burned times cellsz, the cell in km2)
  area <- dplyr::summarise(
    burn, area_burned_ha = sum(.data[["value"]], na.rm = TRUE) * 100,
    .by = dplyr::all_of(by))
  nfr <- dplyr::summarise(
    fires, n_fires = sum(.data[["value"]], na.rm = TRUE),
    .by = dplyr::all_of(by))
  dplyr::full_join(area, nfr, by = by) |>
    .sv_carry_run_is(data, by)
}

#' Load a run's fire-behaviour diagnostics
#'
#' Tidies `firediag.out` -- the per-fire-step fire-behaviour diagnostics the model
#' writes when the Rothermel/Byram/Van Wagner engine is active (`ifiremod = 4`).
#' Each data row is one print step in which at least one facet burned, holding
#' the system mean over the burning facets of: fuel load, fuel moisture, flame
#' height, spread rate, fireline intensity, scorch height and flame length, plus
#' the number of contributing facets (`Nfacets`). Per-block files
#' (`firediag_<block>.out`, when block output is on) are read too and tagged in
#' `block`; the whole-system file is `block = "all"`.
#'
#' Unlike [sv_load_fire()] (the `pptsnfire.out` area/count time-series), this is
#' the *behaviour* of the fire on the cells that burned. The file is parsed
#' directly (base R) because it carries its own header, distinct from the
#' metadata-driven tables [sv_load()] handles.
#'
#' @param run_dir Directory holding the model's `.out` outputs.
#' @param scenario Scenario label stamped on every row (default `"unnamed"`).
#' @param seed Random-number seed; if `NA` and `simcon_path` is given, read from it.
#' @param simcon_path Optional path to the run's `simcon.prm` (to recover `seed`).
#' @return A tidy tibble `scenario, seed, block, year, month, week, variable,
#'   value` -- one row per (timestep x metric). `variable` is one of
#'   `Nfacets`, `FuelLoad_gm2`, `FuelMoist_pct`, `FlameHt_m`, `SpreadRate_mmin`,
#'   `FirelineIntensity_kWm`, `ScorchHt_m`, `FlameLength_m`. Zero-row (typed) if
#'   the engine ran but nothing ever burned.
#' @seealso [sv_load_fire()], [sv_fire_summary()], [sv_load()]
#' @export
sv_load_firediag <- function(run_dir, scenario = "unnamed", seed = NA_integer_,
                             simcon_path = NULL) {
  stopifnot(dir.exists(run_dir))
  if (is.na(seed) && !is.null(simcon_path)) seed <- savanna_read_iseed(simcon_path)
  files <- list.files(run_dir, pattern = "(?i)^firediag.*\\.out$", full.names = TRUE)
  if (!length(files))
    stop("no firediag*.out in ", run_dir,
         " (run with the fire-behaviour model on, ifiremod = 4)", call. = FALSE)
  # A-5: an overflowed (asterisk) field would parse as a silent NA
  .sv_stop_on_overflow(files)

  read_one <- function(f) {
    block <- sub("(?i)^firediag_?(.*)\\.out$", "\\1", basename(f), perl = TRUE)
    block <- if (nzchar(block)) tolower(block) else "all"
    lines <- readLines(f, warn = FALSE)
    if (length(lines) < 2L) return(NULL)              # header only -> nothing burned
    hdr  <- trimws(strsplit(trimws(lines[1L]), ",")[[1L]])
    vals <- lapply(lines[-1L], function(ln) {
      v <- trimws(strsplit(ln, ",")[[1L]])
      as.numeric(v[seq_along(hdr)])                   # drop the trailing-comma field
    })
    m <- matrix(unlist(vals), ncol = length(hdr), byrow = TRUE,
                dimnames = list(NULL, hdr))
    d <- tibble::as_tibble(as.data.frame(m))
    long <- tidyr::pivot_longer(
      d, cols = -dplyr::all_of(c("Month", "Week", "Year")),
      names_to = "variable", values_to = "value")
    tibble::tibble(
      scenario = scenario, seed = as.integer(seed), block = block,
      year = long[["Year"]], month = long[["Month"]], week = long[["Week"]],
      variable = long[["variable"]], value = long[["value"]])
  }

  out <- dplyr::bind_rows(lapply(files, read_one))
  if (!nrow(out))
    out <- tibble::tibble(
      scenario = character(), seed = integer(), block = character(),
      year = double(), month = double(), week = double(),
      variable = character(), value = double())
  out$run_is <- rep(.sv_run_is(run_dir), nrow(out))      # what the run is (I-7)
  out
}


# =============================================================================
# F4 -- prescribed-fire ACTION ENGINE: R authoring API.
#
# Compose &fire_action lists, write fire_actions.prm, and read fire_actions.out.
# The fire analog of the cull-engine API (sv_mgmt_*, R/savanna_mgmt.R).  Engine +
# schema: notes/20 section 11, notes/21 phase F4.  The Fortran reader (firemgmt.f)
# resets every &fire_action field to its default before each read, so the writer
# emits only the fields a scenario sets.  A run needs three things in the deck:
#   (1) fireresp.prm at ifiremod=4 (computed severity);
#   (2) simcon.prm ifiremgmt = 1 (engine on)  -- e.g. params=list(simcon.prm=
#       list(ifiremgmt=1));
#   (3) fire_actions.prm  -- written by sv_write_fire_actions() / sv_fire_writer().
# Base R only.
# =============================================================================

# field -> namelist render type.  "mask12"/"mask4": the user passes the allowed
# MONTH numbers (e.g. c(4, 5)) / WEEK-of-month numbers (e.g. 2); we expand to the
# engine's 0/1 mask.  Order here = emit order.
.sv_fire_fields <- list(
  fname                = "chr",
  area_id              = "int",
  area_mask            = "chr",
  months               = "mask12",
  weeks                = "mask4",
  year_start           = "int",
  year_end             = "int",
  priority             = "int",
  enabled              = "int",
  cadence              = "int",
  fmdead_min           = "real",
  fmdead_max           = "real",
  fueltot_min          = "real",
  cure_min             = "real",
  wind_max             = "real",
  ignite_mode          = "chr",
  target_ha            = "real",
  max_per_week         = "int",
  min_interval_weeks   = "int",
  annual_area_cap      = "real",
  program_area_cap     = "real",
  program_ignition_cap = "int",
  pburnwind            = "real",
  pfbbulk              = "real",
  pburnfmdead          = "real"
)

# Build a 1/0 month(12) or week(4) mask from a vector of indices.
# Out-of-range, fractional or non-numeric entries used to be silently DROPPED,
# which produced an all-zero mask -- an action that never fires, with no error or
# warning. Reject them up front instead.
.sv_fire_mask <- function(idx, n, nm = "value") {
  m <- integer(n)
  if (is.null(idx) || !length(idx)) return(m)
  if (!is.numeric(idx))
    stop(nm, " must be numeric (whole numbers in 1..", n, "), not \"",
         paste(idx, collapse = ", "), "\".", call. = FALSE)
  bad <- is.na(idx) | idx < 1 | idx > n | idx != trunc(idx)
  if (any(bad))
    stop(nm, " must be whole numbers in 1..", n, "; got ",
         paste(unique(idx[bad]), collapse = ", "), ".", call. = FALSE)
  m[as.integer(idx)] <- 1L
  m
}

#' Build one prescribed-fire action.
#'
#' Returns a named list holding only the fields you set (plus the action name).
#' Unset fields fall to the engine defaults (firemgmt.f).  An action describes a
#' candidate prescribed burn and the conditions under which the model carries it
#' out: a burn **unit** (`area_id`, or an R-generated `area_mask` raster that
#' overrides it; `0`/unset = whole landscape; see "The burn unit"), an allowed **season**
#' (`months` = month numbers, `weeks` = week-of-month numbers), a calendar window
#' (`year_start`/`year_end`), a re-burn `cadence` (years), and a **prescription**
#' on the model's native weekly fuel state evaluated over the unit's grass facet:
#' `fmdead_min`/`fmdead_max` (dead fine-fuel moisture FRACTION -- the
#' fire-carrying variable, the model analog of FFMC) and `fueltot_min` (g/m2).
#' Each action may carry its own prescribed-burn-day wind (`pburnwind`, m/s),
#' woody surface-bed bulk density (`pfbbulk`, g/m3), and burn-day dead fine-fuel
#' moisture fraction (`pburnfmdead`, e.g. `sv_ffmc_to_moisture(88)`).  With
#' `ignite_mode = "target_area"` the model burns only the driest cells of the unit
#' up to `target_ha`; the default `"whole_unit"` ignites the whole
#' unit (`ignite_mode = "whole_unit"`); within it, the physical fuel-moisture gate
#' still decides which cells actually carry fire.
#'
#' Requires a run with `ifiremod = 4` and `ifiremgmt = 1` (see file header).
#' Prescription windows (`fmdead_min`/`fmdead_max`, `fueltot_min`, `cure_min` =
#' minimum herbaceous cured %), the logistics (`cadence`, `min_interval_weeks`,
#' and the program-wide caps `max_per_week`, `annual_area_cap`, `program_area_cap`,
#' `program_ignition_cap` in ha/counts), and the ignite mode
#' (`ignite_mode = "whole_unit"` default, or `"target_area"` which burns the
#' DRIEST cells up to `target_ha`) are all enforced.  Only `wind_max` is accepted
#' but not yet used.
#'
#' @section The burn unit:
#' Give the unit as `area_mask`: the name of a map in `gis/` that is 1 inside the unit,
#' on the grid of the run. `area_id` is a number on the deck's own map of areas (`cullmap`
#' in `mapprm.prm`), and the Elk Island deck names none. On such a deck an action with
#' an `area_id` would never burn and log nothing, so it is refused when the actions are
#' written into the run's deck ([sv_write_fire_actions()]).
#'
#' @examples
#'   # ignite the North unit in spring (Apr-May) whenever the grass carries,
#'   # at a 15 km/h burn-day wind
#'   sv_fire_action("north_spring", area_mask = "northmask_500.rst", months = c(4, 5),
#'                  fmdead_max = 0.22, pburnwind = 4.17)
#'
#'   # a drier prescription: only burn when dead fine fuel <= 16%
#'   sv_fire_action("dry_only", area_mask = "northmask_500.rst", months = 5,
#'                  fmdead_max = 0.16, fueltot_min = 50)
#' @param name Action label.
#' @param ... `&fire_action` fields to set (see Details); unset fields take the
#'   engine defaults.  `months`/`weeks` are given as month/week numbers.
#' @return A named list holding the set fields (a fire-action spec).
#' @export
sv_fire_action <- function(name, ...) {
  a <- c(list(fname = name), list(...))
  unknown <- setdiff(names(a), names(.sv_fire_fields))
  if (length(unknown))
    stop("unknown &fire_action field(s): ", paste(unknown, collapse = ", "),
         call. = FALSE)
  if (is.null(a$months))
    warning("fire action '", name,
            "' sets no months -> it will never fire", call. = FALSE)
  a
}

.sv_fire_fmt_field <- function(key, value) {
  type <- .sv_fire_fields[[key]]
  switch(type,
    chr    = sprintf("%s='%s'", key, value),
    int    = sprintf("%s=%s", key, .sv_fmt_num(as.integer(value))),
    real   = sprintf("%s=%s", key, .sv_fmt_num(as.numeric(value))),
    mask12 = sprintf("%s=%s", key, paste(.sv_fire_mask(value, 12, key), collapse = " ")),
    mask4  = sprintf("%s=%s", key, paste(.sv_fire_mask(value, 4,  key), collapse = " ")))
}

#' Render one fire action to a single `&fire_action ... /` namelist group.
#' @param action A spec from [sv_fire_action()].
#' @return A single `&fire_action ... /` namelist line (character).
#' @export
sv_format_fire_action <- function(action) {
  keys <- intersect(names(.sv_fire_fields), names(action))
  fields <- vapply(keys, function(k) .sv_fire_fmt_field(k, action[[k]]),
                   character(1))
  paste0("&fire_action ", paste(fields, collapse = ", "), " /")
}

# Stop at an action that names an `area_id` on a deck without a map of areas: the model
# compares the number with cullarea, which is then 0 in every cell (firemgmt.f, Mapdata.f),
# so the action finds no cell, never burns and writes no line in the log.
.sv_check_fire_area <- function(actions, parm_dir) {
  mapprm <- file.path(parm_dir, "mapprm.prm")
  if (!file.exists(mapprm)) return(invisible())          # not a deck folder
  by_id <- Filter(function(a) !nzchar(trimws(a$area_mask %||% "")) &&
                    as.integer(a$area_id %||% 0L) != 0L, actions)
  if (!length(by_id)) return(invisible())
  map <- trimws(as.character(sv_get_parm(sv_read_parm(mapprm), "cullmap") %||% ""))[1L]
  if (!tolower(map) %in% c("", "none")) return(invisible())
  stop("fire action '", by_id[[1L]]$fname, "' has area_id = ", by_id[[1L]]$area_id,
       ", but this deck has no map of areas (cullmap in mapprm.prm is empty), so it would ",
       "never burn. Name the unit with area_mask instead: a map in gis/ that is 1 inside ",
       "it, e.g. area_mask = \"northmask_500.rst\".", call. = FALSE)
}

#' Write a list of fire actions to a fire_actions.prm file.
#'
#' If `file` lies in a parameter deck (a folder with a `mapprm.prm`), an action with an
#' `area_id` is refused when that deck names no map of areas (`cullmap`): it would never
#' burn. Use `area_mask` (see [sv_fire_action()]). A `cullmap` that a function in
#' `writers` sets later is not seen here; set it through `params` of [sv_config()].
#' @param actions A list of [sv_fire_action()] results (or one action).
#' @param file Output path.
#' @param header Optional comment line(s) written at the top.
#' @return `file`, invisibly.
#' @export
sv_write_fire_actions <- function(actions, file, header = NULL) {
  if (!is.null(actions$fname)) actions <- list(actions)  # single action
  .sv_check_fire_area(actions, dirname(file))
  lines <- c(
    if (!is.null(header)) paste("!", header),
    vapply(actions, sv_format_fire_action, character(1)))
  writeLines(lines, file)
  invisible(file)
}

#' A `writers=` hook that drops a fire_actions.prm into an isolated run deck.
#'
#' Use with [sv_run()]: `writers = list(sv_fire_writer(actions))` together with
#' `params = list(simcon.prm = list(ifiremgmt = 1))` and an `ifiremod = 4`
#' fireresp.prm.  Keeps the committed deck untouched (D-3).
#' @param actions A list of [sv_fire_action()]s (or one action).
#' @return A function of one argument (the run parm dir) suitable for `writers=`.
#' @export
sv_fire_writer <- function(actions) {
  force(actions)
  function(parm_dir)
    sv_write_fire_actions(actions, file.path(parm_dir, "fire_actions.prm"))
}

#' Read fire_actions.out (the per-action prescribed-fire log) into a data frame.
#'
#' One row per logged event: an `ignite` (a unit burned) or a `skip`.  The `note`
#' says why a skip happened -- `out_of_prescription` (the in-season-but-unburned
#' diagnostic) or a binding logistics constraint (`annual_area_cap`,
#' `program_area_cap`, `week_ignition_cap`, `program_ignition_cap`).  Columns:
#' `year,month,week,action,unit,event,ncells,fmdead,fueltot_gm2,area,note`
#' (`area` is in HECTARES: burned area for an ignite, cumulative annual program
#' area for an annual-cap skip).
#' @param file A `fire_actions.out` path, or a run directory containing one.
#' @return A data.frame, one row per logged fire event.
#' @export
sv_read_fire_actions <- function(file) {
  if (dir.exists(file)) {
    cand <- file.path(file, c("fire_actions.out", "native/fire_actions.out"))
    hit <- cand[file.exists(cand)]
    if (!length(hit))
      stop("no fire_actions.out found in ", file, call. = FALSE)
    file <- hit[1]
  }
  df <- utils::read.csv(file, stringsAsFactors = FALSE, strip.white = TRUE)
  names(df) <- trimws(names(df))
  for (col in c("action", "event", "note"))
    if (col %in% names(df)) df[[col]] <- trimws(df[[col]])
  df
}

#' Convert a CFFDRS Fine Fuel Moisture Code (FFMC) to a dead fine-fuel moisture
#' fraction, for use as the model's burn-day moisture override (`burnfmdead`).
#'
#' Uses the standard CFFDRS FFMC<->moisture relation
#' `m = 147.2 (101 - F) / (59.5 + F)` (percent), returned as a fraction.  Lets you
#' express an EINP prescribed-burn day in familiar FFMC terms and feed the result
#' to the model: `params = list(simcon.prm = list(burnfmdead = sv_ffmc_to_moisture(88)))`
#' (global), or per F4 action via `pburnfmdead`.  E.g. FFMC 85->0.16, 88->0.13,
#' 92->0.09 -- the EINP prescription window (FFMC 85-92).
#' @param ffmc Fine Fuel Moisture Code (numeric, ~0-101).
#' @return Dead fine-fuel moisture as a fraction (e.g. 0.13).
#' @export
sv_ffmc_to_moisture <- function(ffmc) {
  round(147.2 * (101 - ffmc) / (59.5 + ffmc) / 100, 4)
}

# The `/name` annotation token of a fireresp.prm line (the deck annotates each
# line "value / ... /name - description"); the first letters-only token after a
# slash.  "" when unannotated. Used to drive .sv_fireresp_to_ifiremod4().
.sv_fireresp_tag <- function(line) {
  m <- regmatches(line, regexpr("/\\s*[A-Za-z_][A-Za-z0-9_]*", line))
  if (length(m)) tolower(sub("^/\\s*", "", m)) else ""
}

# Transform a fireresp.prm from the severity-class deck (ifiremod=2) into the
# computed-fire-behaviour deck (ifiremod=4) the F4 engine needs.  The ifiremod=4
# reader (Fireresp.f) consumes a different line set: it reads `ifirespread` where
# ifiremod<=3 reads `fburn`, and does NOT read the per-severity scorch/flame
# heights (scrchhtclass/flamehtclass) or the per-woody-species icrownburn flag.
# Everything else -- itreemort, litter combustion, ash fractions, and every
# species' lfloss/frdth/firesckr/firegrm/frdr -- carries over unchanged. Driven
# by the deck's `/name` annotations (the EINP deck is fully annotated). Idempotent
# on an already-ifiremod=4 file. Returns the transformed lines.
.sv_fireresp_to_ifiremod4 <- function(lines) {
  if (!any(.sv_fireresp_tag(lines) == "ifiremod"))
    stop("fireresp.prm has no annotated `ifiremod` line; cannot convert to ",
         "ifiremod=4 automatically", call. = FALSE)
  out <- character(0)
  for (l in lines) {
    t <- .sv_fireresp_tag(l)
    if (t == "ifiremod") {
      out <- c(out, sub("^(\\s*)[0-9]+", "\\14", l))          # value -> 4
    } else if (t == "fburn") {
      out <- c(out, paste0("1                  /ifirespread - 1=prescribed ",
                           "footprint maps, 2=dynamic spread (F4 uses 1)"))
    } else if (t %in% c("scrchhtclass", "flamehtclass", "icrownburn")) {
      # not read at ifiremod=4 -- drop
    } else {
      out <- c(out, l)
    }
  }
  out
}

#' Switch a parameter deck's fire-effects model to ifiremod=4 (computed behaviour).
#'
#' Rewrites `fireresp.prm` in `parm_dir` from the severity-class form
#' (`ifiremod=2`, where flame/scorch heights are fixed inputs) to the computed
#' fire-behaviour form (`ifiremod=4`, Rothermel/Byram/Van Wagner), which the
#' prescribed-fire action engine and per-cell fire maps require.  Per-species fire
#' effects (`lfloss`/`frdth`/`firesckr`/`firegrm`/`frdr`) are preserved; the lines
#' the ifiremod=4 reader does not consume are dropped and `ifirespread=1`
#' (prescribed footprints) is set.  Intended for an isolated run deck (D-3), not
#' the committed deck.  [sv_config()] applies this automatically when `fire=` is
#' set; call it directly only for hand-built decks.
#' @param parm_dir A parameter directory containing `fireresp.prm`.
#' @return `parm_dir`, invisibly.
#' @export
sv_set_fire_model4 <- function(parm_dir) {
  f <- file.path(parm_dir, "fireresp.prm")
  if (!file.exists(f))
    stop("no fireresp.prm in ", parm_dir, call. = FALSE)
  writeLines(.sv_fireresp_to_ifiremod4(readLines(f, warn = FALSE)), f)
  invisible(parm_dir)
}
