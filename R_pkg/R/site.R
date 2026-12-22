# =============================================================================
# site.R  --  Unit 8: adapting the model to a new site (a different park).
#
#   sv_new_project()       scaffold a new project from a template deck
#   sv_set_domain()        set the simulated window/grid from a reference raster
#   sv_data_requirements() the input-data checklist for a new site (DATAREQ)
#   sv_check_site()        validate a project's readiness to run
#
# Standing up a new site = scaffold a co-tuned deck, conform the GIS stack
# (sv_geotiff_to_input), set the domain, supply weather/population (the Unit-5
# generators), then calibrate to the site's data with the Unit-6 engine
# (sv_sensitivity / sv_calibrate). sv_check_site() catches a misconfigured deck
# before a run.
#
# Note: the model's plant/animal array sizes are COMPILED, so changing the number
# of plant functional groups or herds beyond the built-in limits needs Fortran
# changes + a rebuild (e.g. the cattail/invasive additions). Within those limits,
# reconfigure via the deck files + the generators here.
#
# Base R for the deck scaffolding; terra (a package Import) for sv_set_domain.
# =============================================================================

#' Scaffold a new project from a template deck
#'
#' Creates `<path>/{parm,out,statesv}` (and an empty `gis/`) and copies a
#' template parameter deck into `parm/` as a co-tuned starting point. Adapt the
#' copy to the new site: conform the GIS rasters with [sv_geotiff_to_input()],
#' author weather/population with the Unit-5 generators, set the grid with
#' [sv_set_domain()], then validate with [sv_check_site()].
#'
#' @param path Directory to create for the new project (the model's path buffers
#'   are 512 chars, so long roots are fine).
#' @param template An existing project root whose `parm/` deck is copied. If
#'   `NULL` (default) it is auto-detected like [sv_config()]'s `project` (the
#'   bundle's deck if run from a bundle root, else the Elk Island site).
#' @param gis Optional directory of GIS rasters to copy into `<path>/gis`; if
#'   `NULL`, an empty `gis/` is created for you to populate.
#' @param overwrite Overwrite an existing `path` (default `FALSE`).
#' @return The new project path, invisibly.
#' @seealso [sv_set_domain()], [sv_check_site()], [sv_geotiff_to_input()]
#' @export
sv_new_project <- function(path, template = NULL, gis = NULL,
                           overwrite = FALSE) {
  if (dir.exists(path) && !overwrite)
    stop("'", path, "' already exists; use overwrite = TRUE", call. = FALSE)
  template <- template %||% .sv_default_project()
  tparm <- file.path(template, "parm")
  .sv_require_path(tparm, "template parameter deck (template/parm)", dir = TRUE)
  parm <- file.path(path, "parm"); gisdir <- file.path(path, "gis")
  for (d in c(parm, gisdir, file.path(path, "out"), file.path(path, "statesv")))
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
  src <- list.files(tparm, full.names = TRUE)
  file.copy(src[!dir.exists(src)], parm, overwrite = TRUE)
  if (!is.null(gis)) {
    g <- list.files(gis, full.names = TRUE)
    file.copy(g[!dir.exists(g)], gisdir, overwrite = TRUE)
  }
  message(sprintf("scaffolded project at %s (parm: %d files, gis: %s)",
                  normalizePath(path), length(list.files(parm)),
                  if (is.null(gis)) "empty -- populate it" else "copied"))
  invisible(path)
}

#' Set the simulated domain from a reference raster
#'
#' Reads a reference raster (a GIS layer at the run resolution) and writes the
#' full-extent simulated window into `spacedat.prm` (`nfrow`/`nlrow`/`nfcol`/
#' `nlcol`, Idrisi numbering, row 0 = bottom), clamping the diagnostic cell
#' (`nrdiag`/`ncdiag`) to stay in bounds.
#'
#' @param project_dir The per-project / per-analysis root directory (with
#'   `parm/spacedat.prm`).
#' @param reference A `SpatRaster` or path defining the grid (rows x cols).
#' @return The number of rows and cols set, invisibly.
#' @seealso [sv_new_project()]
#' @export
sv_set_domain <- function(project_dir, reference) {
  r <- .sv_rast(reference)
  nrow <- terra::nrow(r); ncol <- terra::ncol(r)
  sp_path <- file.path(project_dir, "parm", "spacedat.prm")
  sp <- sv_read_parm(sp_path)
  sp <- sv_set_parm(sp, "nfrow", 0L)
  sp <- sv_set_parm(sp, "nlrow", as.integer(nrow - 1L))
  sp <- sv_set_parm(sp, "nfcol", 0L)
  sp <- sv_set_parm(sp, "nlcol", as.integer(ncol - 1L))
  # keep the diagnostic cell in bounds
  if (!is.null(sv_get_parm(sp, "nrdiag")))
    sp <- sv_set_parm(sp, "nrdiag", as.integer(min(sv_get_parm(sp, "nrdiag")[1], nrow - 1L)))
  if (!is.null(sv_get_parm(sp, "ncdiag")))
    sp <- sv_set_parm(sp, "ncdiag", as.integer(min(sv_get_parm(sp, "ncdiag")[1], ncol - 1L)))
  sv_write_parm(sp)
  message(sprintf("set domain to %d rows x %d cols in %s", nrow, ncol,
                  basename(sp_path)))
  invisible(c(rows = nrow, cols = ncol))
}

#' Input-data requirements for a new site
#'
#' A checklist of the data needed to parameterise SAVANNA at a new site,
#' distilled from the model's data-requirements documentation -- the inputs to
#' assemble before scaffolding and calibrating.
#'
#' @return A tibble: `category`, `input`, `format`, `notes`.
#' @seealso [sv_new_project()], [sv_check_site()]
#' @export
sv_data_requirements <- function() {
  tibble::tribble(
    ~category,     ~input,                        ~format,            ~notes,
    "weather",     "monthly ppt/tmin/tmax",       "weather .dat",     "base station, many years; sv_make_weather()",
    "weather",     "RH, wind, radiation, PET",    "weather.prm",      "monthly means / option switches",
    "GIS",         "soils (+ study mask)",        "raster",           "subarea-1 soils doubles as the cell mask",
    "GIS",         "elevation / slope / aspect",  "raster",           "from a DEM; sv_geotiff_to_input()",
    "GIS",         "vegetation cover & types",    "raster",           "tree/shrub cover, sizes, composition",
    "GIS",         "herbivore range / HSI maps",  "raster",           "per herd; range/force masks (N/S etc.)",
    "GIS",         "water / fire-history maps",   "raster",           "distance-to-water; fire severity",
    "plants",      "production & phenology",      "pl*.prm",          "peak biomass, growth, leaf N, allometry",
    "soils/N",     "texture, C/N, water table",   "soil.prm/decomp",  "CENTURY pools; borrow analogues if absent",
    "herbivores",  "past counts & cull history",  "conspops/cull",    "sv_population()/sv_make_cull()",
    "herbivores",  "demography & energetics",     "pop*.prm/enbudgt", "birth/death, body size, intake, diet",
    "predators",   "abundance, diet, ranges",     "pred*.prm",        "optional (ipredmodl)",
    "fire",        "history, severity effects",   "fires/maps",       "% burned & mortality by severity")
}

#' Check a project's readiness to run
#'
#' Validates a new (or edited) project: runs the deck set-integrity checks
#' ([sv_validate_deck()] on `parm/`) and adds site-level checks that the `gis/`
#' and `statesv/` directories exist and are populated. Returns the combined tidy
#' report so problems surface before a run.
#'
#' @param project_dir The per-project / per-analysis root directory.
#' @param quiet If `FALSE` (default), print a one-line summary.
#' @return A tibble: `check`, `status`, `detail` (invisibly).
#' @seealso [sv_validate_deck()], [sv_new_project()]
#' @export
sv_check_site <- function(project_dir, quiet = FALSE) {
  stopifnot(dir.exists(project_dir))
  parm <- file.path(project_dir, "parm")
  rep <- if (dir.exists(parm)) sv_validate_deck(parm, quiet = TRUE) else
    tibble::tibble(check = "parm dir", status = "error", detail = "missing parm/")
  extra <- function(check, ok, detail)
    tibble::tibble(check = check, status = if (ok) "ok" else "error", detail = detail)
  gis <- file.path(project_dir, "gis"); st <- file.path(project_dir, "statesv")
  ng <- if (dir.exists(gis)) length(list.files(gis)) else 0L
  add <- dplyr::bind_rows(
    extra("gis dir", ng > 0L, sprintf("%d file(s) in gis/", ng)),
    extra("statesv dir", dir.exists(st),
          if (dir.exists(st)) sprintf("%d file(s)", length(list.files(st))) else "missing"))
  rep <- dplyr::bind_rows(rep, add)
  if (!quiet) {
    tally <- table(factor(rep$status, c("error", "warning", "info", "ok")))
    message(sprintf("sv_check_site(%s): %d error, %d ok, %d info/warn",
                    basename(normalizePath(project_dir)), tally[["error"]],
                    tally[["ok"]], tally[["info"]] + tally[["warning"]]))
  }
  invisible(rep)
}
