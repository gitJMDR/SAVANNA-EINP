# =============================================================================
# run.R  --  L1 run engine: configure and drive SAVANNA runs in isolated run
# directories, with spin-up and parallel multi-seed ensembles.
#
#   sv_config()        build a serializable run configuration
#   sv_prepare_run()   materialise an isolated run directory (no launch)
#   sv_run()           prepare + launch one run, return a result
#   sv_spinup()        run to dump an end-of-run state for warm-starting
#   sv_run_ensemble()  run many seeds (and/or a shared seed set), in parallel
#
# Isolated run-directory model (D-3): every run gets its own dir holding a full
# parm snapshot + a freshly written svpaths.dat + its own out/ and statesv/, so
# runs never share state files and the project stays relocatable.  The model
# reads svpaths.dat from its working directory, so the exe is launched (via
# processx, never rstudioapi) from the run's parm/ dir.
#
# Validated run gotchas baked in (notes/13): clear outpath before each run;
# statesv DUMPS land in outpath (statesvpath is the restore INPUT); SAVANNA path
# variables are CHARACTER*512 so every path must be <= 512 chars; deterministic
# runs use a fixed iseed>0 and push random weather (nyranwth) beyond the horizon.
#
# Base R + processx (this is model-driving, not analysis); ensemble summaries are
# returned as tibbles.
# =============================================================================

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a

# Absolute Windows path with trailing backslash, length-checked against the
# model's CHARACTER*512 path buffers (widened from 50 in the v6 source; see
# PATHNAME.INC). Still guarded so a pathological path fails clearly rather than
# silently truncating.
.sv_winpath <- function(path, label = "path") {
  p <- normalizePath(path, winslash = "\\", mustWork = FALSE)
  if (!grepl("\\\\$", p)) p <- paste0(p, "\\")
  lim <- getOption("savanna.path_limit", 512L)   # model uses CHARACTER*512
  if (nchar(p) > lim)
    stop(sprintf(paste0("%s is %d chars but SAVANNA path variables are ",
                        "CHARACTER*%d:\n  %s\nUse a shorter runs_dir or scenario ",
                        "name."),
                 label, nchar(p), lim, p), call. = FALSE)
  p
}

# Reject SAVANNA's forbidden iseed=1 (degenerate RNG). Valid: 0 (fresh seed
# each run) or an integer >= 2 (reproducible). The model itself stops on iseed=1
# (Init.f:234) with a cryptic message; catch it early with a clear one.
.sv_check_seed <- function(seed) {
  if (is.null(seed)) return(invisible())
  if (!is.numeric(seed))
    stop("seed must be a non-negative integer (0 = a fresh random seed, or an ",
         "integer >= 2), not \"", seed, "\".", call. = FALSE)
  # A negative or fractional seed used to pass here and then be silently truncated
  # by as.integer() downstream, contradicting this function's own error text.
  odd <- !is.na(seed) & (seed < 0 | seed != trunc(seed))
  if (any(odd))
    stop("seed must be a non-negative integer (0 = a fresh random seed, or an ",
         "integer >= 2), not ", paste(seed[odd], collapse = ", "), ".", call. = FALSE)
  bad <- !is.na(seed) & seed == 1
  if (any(bad))
    stop("iseed = 1 is invalid in SAVANNA (degenerate RNG seed). Use seed = 0 ",
         "for a fresh random seed, or an integer >= 2.", call. = FALSE)
  invisible()
}

# ---- source-deck layout resolution -----------------------------------------
# The package drives the model from a source deck that may live in one of two
# layouts: the flat distribution bundle (savanna_v6: parm/ gis/ bin/sav6.exe
# statesv/ in one root) or the repository development tree
# ({parm,gis,statesv} + build/sav6.exe). Both are now flat;
# the resolver still also accepts a child gis_final/ or a sibling gis_final/ for
# older checkouts. These helpers resolve the right defaults for either, so a no-arg
# sv_config() "just works" from either root and explicit paths always win.

# Where the GUI remembers the last project root the user pointed it at, so it
# doesn't fall back to the (often non-existent) repo path on the next launch.
.sv_last_project_file <- function()
  file.path(tools::R_user_dir("SAVANNA", "config"), "last_project")

.sv_get_last_project <- function() {
  f <- .sv_last_project_file()
  if (!file.exists(f)) return(NULL)
  p <- tryCatch(readLines(f, warn = FALSE)[1L], error = function(e) NULL)
  if (!is.null(p) && nzchar(p) && dir.exists(p)) p else NULL
}

# Persist a project root for next time (only if it exists). Best-effort; silent.
.sv_save_last_project <- function(project) {
  if (is.null(project) || !nzchar(project) || !dir.exists(project)) return(invisible())
  d <- tools::R_user_dir("SAVANNA", "config")
  tryCatch({
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
    writeLines(normalizePath(project, winslash = "/", mustWork = FALSE),
               .sv_last_project_file())
  }, error = function(e) NULL)
  invisible()
}

# Pick the default project root when the caller doesn't pass one. Precedence:
#   1. options(savanna.home=) or the SAVANNA_HOME env var (a relocated bundle);
#   2. a flat bundle in the working directory (./parm/simcon.prm present);
#   3. the last project the GUI was pointed at (remembered across sessions);
#   4. the repository development tree.
.sv_default_project <- function() {
  home <- getOption("savanna.home", Sys.getenv("SAVANNA_HOME", ""))
  if (nzchar(home)) return(home)
  if (file.exists(file.path("parm", "simcon.prm"))) return(".")
  .sv_get_last_project() %||% "."
}

# Resolve the four source paths for a given project root, probing flat vs nested
# layouts by what actually exists on disk, and falling back to the historical
# repo-dev derivation when nothing exists yet (so pure-function callers stay
# predictable). The deck is always <project>/parm; GIS prefers a child gis/
# (flat bundle, sv_new_project) then a child gis_final/, then a sibling
# gis_final/ (repo dev); the exe prefers <project>/bin/sav6.exe (bundle), then
# <project>/build/sav6.exe (this repository, whose root is the project), then a
# build/ beside the project, then one in the working directory.
.sv_resolve_paths <- function(project) {
  gis_child  <- file.path(project, "gis")
  gis_childf <- file.path(project, "gis_final")
  gis_sib    <- file.path(dirname(project), "gis_final")
  gis <- if (dir.exists(gis_child)) gis_child
         else if (dir.exists(gis_childf)) gis_childf
         else if (dir.exists(gis_sib)) gis_sib
         else gis_sib
  # I-6 (notes/363): the project's own build/ was only found when R stood in the
  # project root, so the app, which runs from its own folder, found none.
  exes <- c(file.path(project, "bin", "sav6.exe"), file.path(project, "build", "sav6.exe"),
            file.path(dirname(project), "build", "sav6.exe"), "build/sav6.exe")
  exe  <- c(exes[file.exists(exes)], exes[2])[1]      # none: name the one to build
  list(project = project,
       parm    = file.path(project, "parm"),
       gis     = gis,
       exe     = exe,
       statesv = file.path(project, "statesv"))
}

# Assert that a resolved path exists, naming the path (and its absolute form) in
# the error and pointing at the ways to fix it. Replaces a bare stopifnot whose
# message ("dir.exists(parm_dir) is not TRUE") hid which path was searched.
.sv_require_path <- function(path, what, dir = TRUE) {
  # A file path (e.g. `exe`) that points at a DIRECTORY would pass file.exists()
  # on Windows and only fail later in processx ("command not found"). Catch it
  # here with an actionable hint instead.
  if (!dir && dir.exists(path))
    stop(sprintf(paste0(
      "SAVANNA %s is a directory, not the executable file:\n  '%s'\n",
      "Point `exe` at the binary itself, e.g. '%s'."),
      what, path, file.path(path, "bin", "sav6.exe")), call. = FALSE)
  ok <- if (dir) dir.exists(path) else file.exists(path)
  if (!ok)
    stop(sprintf(paste0(
      "SAVANNA %s not found:\n  '%s'\n  (resolved to '%s')\n",
      "Pass an explicit path, set options(savanna.home=) or the SAVANNA_HOME ",
      "environment variable to the bundle root, or run from the deck's root ",
      "directory."),
      what, path, normalizePath(path, winslash = "/", mustWork = FALSE)),
      call. = FALSE)
  invisible(path)
}

# Sanitize a scenario label into a filesystem-safe run-id stem.
.sv_runid <- function(scenario, seed) {
  s <- gsub("[^A-Za-z0-9._-]+", "-", scenario)
  s <- gsub("(^-+|-+$)", "", s)
  if (!is.null(seed) && !is.na(seed)) paste0(s, "_seed", seed) else s
}

# Run-id using the seed actually in effect: config$seed, or the prepared deck's
# iseed when no seed was given. So a single run's folder is <scenario>_seed<n>,
# consistent with ensemble runs (which always carry a seed). `parm_dir` is a
# prepared run's parm/ (its simcon.prm holds the resolved iseed).
.sv_resolved_runid <- function(config, parm_dir) {
  seed <- config$seed %||% tryCatch(
    sv_get_parm(sv_read_parm(file.path(parm_dir, "simcon.prm")), "iseed")[1L],
    error = function(e) NULL)
  # SSP climate-ensemble members carry a "<scenario>_sspNNN" label; put the seed
  # before the SSP tag so the folder is <scenario>_seed<n>_<ssp> (the SSP after
  # the seed, mirroring the seed-ensemble "<scenario>_seed<n>" form).
  m <- regmatches(config$scenario,
                  regexec("^(.+)_(ssp[0-9]{3})$", config$scenario))[[1]]
  if (length(m) == 3L) return(paste0(.sv_runid(m[2L], seed), "_", m[3L]))
  .sv_runid(config$scenario, seed)
}

# A short, unique working-directory name under `runs_dir`. The model runs here,
# then the results are archived under the readable run-id (clean structured output
# + isolation; path lengths sit well within the model's CHARACTER*512 buffers). ~9 chars.
.sv_work_id <- function(runs_dir) {
  repeat {
    id <- paste0(".w", paste(sample(c(0:9, letters), 7L, replace = TRUE),
                             collapse = ""))
    if (!dir.exists(file.path(runs_dir, id))) return(id)
  }
}

# De-duplicate a target run directory by auto-suffixing _2, _3, ... if it exists.
.sv_unique_dir <- function(path) {
  if (!dir.exists(path)) return(path)
  k <- 2L
  repeat { alt <- sprintf("%s_%d", path, k)
    if (!dir.exists(alt)) return(alt); k <- k + 1L }
}


# ---- provenance + posture helpers (v7 W0 0.4 / 0.12 / D-196) ----------------

# The last year the pinned-herd replay is anchored to OBSERVED data. The obspops
# file continues past it (to 2150) as a stationary rejection-sampled draw, which
# is INPUT, not a projection. TODO(v7 4.3): re-derive when the census is
# refreshed annually rather than hardcoding.
.SV_CENSUS_END <- 2025L

# SW-14 (v7 W0 0.4): the installed package can lag the source tree (it sat four
# releases stale when the review ran), so any harness that skips load_all()
# runs an old wrapper against new decks. Pure comparator, so it is testable.
.sv_stale_install_warning <- function(inst, src) {
  if (is.na(inst) || is.na(src)) return(invisible(FALSE))
  if (as.numeric_version(inst) < as.numeric_version(src)) {
    options(savanna.stale_install_warned = TRUE)
    warning(sprintf(paste0("installed SAVANNA %s is OLDER than the source tree ",
                           "(%s) -- reinstall (R CMD INSTALL R_pkg) or use ",
                           "devtools::load_all(); runs may not reproduce."),
                    inst, src), call. = FALSE)
    return(invisible(TRUE))
  }
  invisible(FALSE)
}

# Warn once per session when a development checkout's R_pkg/DESCRIPTION is
# newer than the loaded package. Skips silently for installed-only use (no
# visible R_pkg/) and under pkgload (system.file() points at the source root
# itself, so the comparison would be meaningless).
.sv_check_install <- function(repo = ".") {
  if (isTRUE(getOption("savanna.stale_install_warned", FALSE))) return(invisible(FALSE))
  sf <- tryCatch(normalizePath(system.file(package = "SAVANNA"), mustWork = FALSE),
                 error = function(e) "")
  if (grepl("[/\\]R_pkg$", sf)) return(invisible(FALSE))    # running from source
  desc <- local({
    for (d in c(file.path(repo, "R_pkg", "DESCRIPTION"),
                file.path(repo, "..", "R_pkg", "DESCRIPTION"),
                file.path(repo, "..", "..", "R_pkg", "DESCRIPTION")))
      if (file.exists(d)) return(normalizePath(d, mustWork = FALSE))
    NULL
  })
  if (is.null(desc)) return(invisible(FALSE))
  src  <- tryCatch(as.character(read.dcf(desc, "Version")[1, 1]),
                   error = function(e) NA_character_)
  inst <- tryCatch(as.character(utils::packageVersion("SAVANNA")),
                   error = function(e) NA_character_)
  .sv_stale_install_warning(inst, src)
}

# What the printed run says of an engine it sets no entries for: the deck's own
# setting stands, unless `params` holds the switch itself.
.sv_switch_says <- function(switch) if (is.null(switch)) "as in the deck" else if (as.integer(switch)[1] == 0L) "off" else "on"

# The pinning posture of a run: which of the 10 herds are DYNAMIC (ipopfix=0)
# vs PINNED (ipopfix=1, population replayed from obspops). `label` is the
# one-line banner (print method / GUI / manifest).
.sv_pin_posture <- function(ipopfix) {
  n   <- sv_herds()
  ip  <- as.integer(ipopfix)
  dyn <- n$name[ip == 0L]
  pin <- n$name[ip == 1L]
  list(ipopfix = ip, dynamic = dyn, pinned = pin,
       label = sprintf("herds dynamic: %s; pinned (replay): %d of %d",
                       if (length(dyn)) paste(dyn, collapse = ", ") else "none",
                       length(pin), length(ip)))
}

# D-196 (v7 W0): the removal engine books nothing for a PINNED herd (measured
# S83: zero elk/moose rows in every removal record, including the deck's own
# historic cull years), so a management action aimed at a pinned herd is an
# inert passenger. Warn once per config, naming the herds. Silent when the
# engine is off (imgmt=0) or nothing pinned is targeted.
.sv_check_mgmt_pinned <- function(posture, mgmt, parm_dir, params) {
  if (is.null(posture) || !length(posture$pinned)) return(invisible(FALSE))
  pin_idx <- which(posture$ipopfix == 1L)
  targeted <- unique(c(
    unlist(lapply(mgmt, function(a) as.integer(a$herds)), use.names = FALSE),
    .sv_mgmtfile_herds(parm_dir, params)))
  targeted <- targeted[!is.na(targeted)]
  hit <- intersect(targeted, pin_idx)
  if (!length(hit)) return(invisible(FALSE))
  warning(sprintf(paste0(
    "management action(s) target PINNED herd(s) %s: the engine books no removals ",
    "for a pinned herd (D-196), so these actions are inert passengers. Unpin the ",
    "herd(s) if the removals are meant to act."),
    paste(sv_herds()$name[sort(hit)], collapse = ", ")), call. = FALSE)
  invisible(TRUE)
}

# Herd indices targeted by the deck's EFFECTIVE management-action file
# (CULL.PRM's mgmtfile -- possibly re-pointed by preset params, e.g.
# plan_targets), honouring the effective imgmt. Missing pieces: silent.
.sv_mgmtfile_herds <- function(parm_dir, params) {
  cull <- file.path(parm_dir, "CULL.PRM")
  if (!file.exists(cull)) return(integer())
  cp <- tryCatch(sv_read_parm(cull), error = function(e) NULL)
  if (is.null(cp)) return(integer())
  get <- function(key) params[["CULL.PRM"]][[key]] %||% sv_get_parm(cp, key)
  imgmt <- get("imgmt")
  if (is.null(imgmt) || as.integer(imgmt) == 0L) return(integer())
  mf <- get("mgmtfile")
  if (is.null(mf) || !length(mf)) return(integer())
  path <- if (grepl("[:/\\\\]", mf)) mf else file.path(parm_dir, mf)
  if (!file.exists(path)) return(integer())
  ln  <- readLines(path, warn = FALSE)
  hit <- grep("^\\s*&mgmt_action", ln, ignore.case = TRUE, value = TRUE)
  hs  <- regmatches(hit, gregexpr("herds\\s*=\\s*[0-9][0-9, ]*", hit,
                                  ignore.case = TRUE))
  out <- unlist(lapply(hs, function(h) {
    if (!length(h)) return(integer())
    as.integer(strsplit(trimws(sub("^herds\\s*=\\s*", "", h, ignore.case = TRUE)),
                        "[,[:space:]]+")[[1]])
  }), use.names = FALSE)
  out[!is.na(out)]
}

# A-9 (notes/144): four deck options whose code paths are known to be wrong and
# which no shipped deck uses. The model refuses them at start-up (exit 1,
# Init.f / Mapdata.f); this is the same refusal in R, so a user finds out when
# the run is configured or staged rather than when the model stops. It reads
# the values the run will use: a `params` entry for the staged file name, else
# the source deck's value (with `resolution`, the spacedat/mapprm variant the
# swap stages). Only values the deck states are judged: an absent key, or a
# missing file, is left to the model. Writers run after this check, so a deck a
# writer (or a hand edit) changes still meets the model's own fence.
.sv_check_fenced_options <- function(parm_dir, params = list(), resolution = NULL) {
  # the file staged as `staged` (the resolution swap copies the variant over it)
  src_file <- function(staged) {
    if (! is.null(resolution) && staged %in% names(.sv_grid_files(resolution))) {
      variant <- file.path(parm_dir, .sv_grid_files(resolution)[[staged]])
      if (file.exists(variant)) return(variant)
    }
    file.path(parm_dir, staged)
  }
  decks <- list()
  # effective value of `key` in staged file `staged`, as numbers (NULL if unstated)
  value_of <- function(staged, key) {
    v <- params[[staged]][[key]]
    if (is.null(v)) {
      if (is.null(decks[[staged]])) {
        p <- src_file(staged)
        decks[[staged]] <<- if (file.exists(p))
                              tryCatch(sv_read_parm(p), error = function(e) FALSE)
                            else FALSE
      }
      if (isFALSE(decks[[staged]])) return(NULL)
      v <- sv_get_parm(decks[[staged]], key)
    }
    if (is.null(v) || ! length(v)) return(NULL)
    num <- suppressWarnings(as.numeric(unlist(strsplit(as.character(v), "[,[:space:]]+"))))
    num <- num[! is.na(num)]
    if (length(num)) num else NULL
  }
  fenced <- function(file, key, value, why, finding, remedy) {
    sprintf("%s: %s = %s is disabled: %s (review finding %s, notes/144). %s",
            file, key, value, why, finding, remedy)
  }
  hits <- character()

  # M-143: the cell-subset path keeps the full window's neighbour tables
  iruncells <- value_of("spacedat.prm", "iruncells")
  if (isTRUE(iruncells[1] == 1))
    hits <- c(hits, fenced("spacedat.prm", "iruncells", 1,
                           "the cell-subset path mismatches the neighbour tables", "M-143",
                           paste("Use iruncells = 0; to simulate part of the park, narrow the",
                                 "window (nfrow, nlrow, nfcol, nlcol) or use a run mask (irunmask",
                                 "on mapprm.prm).")))

  # M-218: runstrm's SCS retention shrinks as the soil dries; only the
  # simulated subareas (1..nsubar) are read
  nsubar <- value_of("spacedat.prm", "nsubar")[1] %||% 1
  irunof <- value_of("spacedat.prm", "irunof")
  irunof <- irunof[seq_len(min(length(irunof), max(nsubar, 0)))]
  for (k in which(irunof %in% c(1, 2)))
    hits <- c(hits, fenced("spacedat.prm", "irunof", sprintf("%g (subarea %d)", irunof[k], k),
                           "runstrm's runoff retention shrinks as the soil dries", "M-218",
                           "Use irunof = 0 for every subarea."))

  # M-155: without a tree cover map no trees are initialised. The model tests it
  # in a spatial run (ispatial /= 0) that initialises woody plants (idistrd /= 1,
  # nfacet >= 2); idistrd left out of simcon.prm is 0
  ispatial <- value_of("simcon.prm", "ispatial")[1]
  idistrd  <- value_of("simcon.prm", "idistrd")[1] %||% 0
  nfacet   <- value_of("spacedat.prm", "nfacet")[1]
  itrcvmap <- value_of("mapprm.prm", "itrcvmap")[1]
  if (isTRUE(ispatial != 0) && idistrd != 1 && isTRUE(nfacet >= 2) && isTRUE(itrcvmap != 1))
    hits <- c(hits, fenced("mapprm.prm", "itrcvmap", itrcvmap,
                           "without a tree cover map no trees are initialised", "M-155",
                           "Use itrcvmap = 1 with a tree cover map (trcancvmap), as the shipped decks do."))

  # M-339: ratio interpolation adds each station's precipitation twice
  iwthr <- value_of("simcon.prm", "iwthr")
  if (isTRUE(iwthr[1] == 3))
    hits <- c(hits, fenced("simcon.prm", "iwthr", 3,
                           "this option double-counts base-station precipitation", "M-339",
                           "Use iwthr = 1, 2, 4 or 5."))

  if (length(hits))
    stop(paste(c("the deck selects an option disabled in A-9 (the model refuses it at start-up):",
                 paste0("  ", hits)), collapse = "\n"), call. = FALSE)
  invisible(TRUE)
}

# Mechanical provenance the harvest cannot derive from the deck alone: the
# wrapper version (0.4), the identity of the exact binary that ran (0.4), and
# the pinning posture (0.12). The statesv hash (0.17) lives in the harvest
# itself, which owns the staged input folder.
.sv_manifest_extra <- function(config, work) {
  exe <- if (!is.null(work$exe)) work$exe else config$exe
  ok  <- !is.null(exe) && file.exists(exe)
  extra <- list(
    WrapperVersion = tryCatch(as.character(utils::packageVersion("SAVANNA")),
                              error = function(e) "NA"),
    ExePath  = if (ok) normalizePath(exe, winslash = "/", mustWork = FALSE) else "NA",
    ExeMd5   = if (ok) unname(tools::md5sum(exe)) else "NA",
    ExeBytes = if (ok) as.character(file.size(exe)) else "NA",
    ExeMtime = if (ok) format(file.mtime(exe), "%Y-%m-%d %H:%M:%S") else "NA")
  if (!is.null(config$posture)) extra$PinningPosture <- config$posture$label
  # A-14: whether the audit ledgers were on (only when the staged deck holds a
  # ledger.prm, so a run without one has the manifest it had before)
  ledger <- .sv_ledger_manifest(work$parm, config$ledger)
  if (!is.null(ledger)) extra$Ledger <- ledger
  # C-13b (notes/248): the random-weather switch moved by sv_prepare_run(), if it was
  if (!is.null(work$random_weather_moved))
    extra$RandomWeatherMoved <- work$random_weather_moved
  # R-1223: what sv_prepare_run() said of the lines shorter than the model reads
  if (!is.null(work$parameter_lines))
    extra$ParameterLines <- work$parameter_lines
  extra
}

# ---- sv_config --------------------------------------------------------------

#' Configure a SAVANNA run
#'
#' Builds a serializable run configuration: where the source deck, GIS, executable
#' and run directory live, plus the parameter overrides for this run. Convenience
#' arguments (`seed`, `horizon`, `start_year`, `random_weather`, `spinup`,
#' `resolution`) are translated into the right `simcon.prm` edits; `params` lets
#' you override any namelist key in any deck file (these win over the convenience
#' arguments). The object is plain data (class `sv_config`) so it round-trips to
#' disk and a GUI can build it.
#'
#' @param scenario Scenario label (used in the run-id and stamped on outputs).
#' @param seed Random-number seed (`iseed`). A fixed `seed > 0` gives a
#'   reproducible run.
#' @param project_dir The per-project / per-analysis root directory holding this
#'   deck (its `parm/`, `gis/`, `bin/`, `statesv/`). Each study or analysis gets
#'   its own `project_dir`, so a copied/relocated bundle just points here. If
#'   `NULL` (default) it is taken from the parent of an explicit `parm_dir` when
#'   one is given, otherwise auto-detected: `options(savanna.home=)` or the
#'   `SAVANNA_HOME` environment variable if set (a relocated bundle), else a flat
#'   distribution bundle in the working directory (`./parm/simcon.prm` present),
#'   else the repository development tree.
#' @param parm_dir,gis_dir,exe,statesv_dir Explicit source paths; each defaults
#'   from `project_dir` by probing the layout on disk -- the deck
#'   (`<project_dir>/parm`), the GIS rasters (a child `gis/`, or a legacy
#'   `gis_final/` child/sibling),
#'   the executable (`<project>/bin/sav6.exe`, else `<project>/build/sav6.exe`;
#'   the console and the run's manifest name the one used), and the spin-up state (`<project>/statesv`). A missing
#'   path raises an error naming the path that was searched.
#' @param runs_dir Directory under which the isolated run folder is created
#'   (default `<project_dir>/runs`; the model's path buffers are 512 chars, so
#'   very long roots are fine).
#' @param resolution `100` or `500` to swap in that resolution's
#'   `mapprm`/`spacedat`/`rangemaps`/`predranges` set (and matching spin-up
#'   state); all four must be there. `NULL` uses the deck as it stands. Either way
#'   a run whose maps, window and start state are not of one grid is refused when
#'   it is staged (see [sv_prepare_run()]).
#' @param horizon Run length in months (`nmnths`).
#' @param start_year First year (`nystrt`). A run that begins in 2025 or later is
#'   staged only from a saved state of the month before it begins, made on the
#'   vegetation map the run uses: see `start_from`.
#' @param random_weather If `FALSE` (default) the run uses the recorded weather
#'   sequence: random weather is pushed beyond the horizon (`nyranwth` = a year
#'   past the end). If `TRUE` the model's random weather generator runs from the
#'   first month of the run (`nyranwth` = the start year, `nmranwth` = the start
#'   month, as the staged deck will hold them). Before A-4, `TRUE` left the
#'   deck's `nyranwth` (9999 since D-133), so it did nothing.
#'
#'   \strong{What random weather is} (repaired in A-RW, `notes/136`): each
#'   simulated year's weather is a whole year drawn at random from the weather
#'   file, from the run's start year to the file's last year, with each month
#'   nudged by a small random amount. The seed decides the draws, so different
#'   seeds give different sequences, and for a seed above 1 the same seed gives
#'   the same run (seed 0 asks the model for a new seed each run; seed 1 stops
#'   it). The pool is only the years on the file from the start year on: on the
#'   shipped 1901-2025 file that is 43 years for a 1983 start, 26 for 2000,
#'   11 for 2015 and 1 for 2025: every year of the run then has the weather of
#'   2025. With fewer than 10 years staging warns, and carries on. It resamples
#'   recorded years; it is not a climate projection.
#'
#'   \strong{Cautions.} The pool is the recent record: for a 1983 start it is
#'   about 0.7 °C warmer than the 1901-2025 mean (3.08 against 2.34 °C) and has
#'   fewer dry years (14 % against 20 %); a 2015 start is also unusually wet
#'   (479.5 against 426.8 mm a year) and has only 11 years (`notes/136` §6).
#'   Years are drawn independently of one another, so multi-year droughts and
#'   wet spells in the record are not reproduced, and each simulated winter
#'   joins the December of one recorded year to the January and February of
#'   another; the model's own carry-over (soil water, snow, biomass) is kept.
#'   To keep runs of consecutive recorded years, use `weather_block = n`
#'   below instead (block-resampled recorded weather); for climate-change
#'   ensembles, [sv_climate_scenarios()] (`block = n`).
#'   Random weather is not a hindcast: the fire schedule and recorded removals
#'   stay tied to calendar years while the weather does not. Runs made before
#'   A-RW drew from the top of the file (1901-1943 for a 1983 start) and shared
#'   their first years across seeds (`notes/135`), so they are not comparable
#'   with runs made since.
#' @param spinup If `TRUE` (default) initialise from saved state (`istatesv=2`);
#'   if `FALSE` start fresh (`istatesv=0`). **Cold starts are not comparable with
#'   warm starts** and are for diagnostics or deliberately rebuilding a state:
#'   (a) a warm start *overrides the soil initialisation entirely*, so editing
#'   `soilfert.dat` has no effect on a warm run; (b) a cold start has no
#'   established woody canopy, so herbaceous production is high for decades; and
#'   (c) soil carbon needs centuries, not decades, to settle. If you do rebuild a
#'   state, re-check the calibrations before adopting it — see guide 3 §3.9 and
#'   guide 9 §6.
#' @param spinup_from Directory holding `statesvout.bin`/`.hdr` to warm-start
#'   from (e.g. the `out_dir` of a [sv_spinup()] run); defaults to `statesv_dir`.
#'   Keep the `.bin` and its `.hdr` together: a state written by this version is
#'   format 2, whose header carries a stamp and a content checksum, and the
#'   model refuses a pair that was edited, truncated or mixed with another
#'   state's file. A format-1 state (the older 8-line header) is still read;
#'   the pools it does not hold start from their initial values. A format-2
#'   state also holds the herds' expected body mass and forage per herd and
#'   cell, restored only with the herd state (`ipopstatesv` 1, and the
#'   file's herd count equal to the run's); with
#'   `ipopstatesv` 0, the deck's setting, they are skipped.
#' @param params Named list of per-file namelist overrides, e.g.
#'   `list("simcon.prm" = list(dtpmon = 12))`.
#'
#'   \strong{Disabled options} (ticket A-9, `notes/144`). Four option values
#'   select code that is known to be wrong, and no shipped deck uses them; the
#'   model refuses them at start-up, and `sv_config()` (and [sv_prepare_run()],
#'   on the staged deck) refuses them too, whether they come from `params` or
#'   from the deck being staged: `iruncells = 1` in `spacedat.prm` (the
#'   cell-subset run mismatches the neighbour tables, review finding M-143);
#'   `irunof` 1 or 2 for a simulated subarea in `spacedat.prm` (the runoff
#'   routine's retention shrinks as the soil dries, M-218); `itrcvmap` other
#'   than 1 in `mapprm.prm` when woody plants are initialised from the maps
#'   (no trees are initialised, M-155); and `iwthr = 3` in `simcon.prm` (the
#'   station precipitation is counted twice, M-339). A deck changed by a
#'   `writers` function is not checked in R; the model's own check still stops
#'   it.
#' @param mgmt Optional list of [sv_mgmt_action()]s; enables the management
#'   engine (`imgmt=1`) and writes `mgmt_actions.prm` in the run's own copy of the
#'   deck. **Your list takes the place of the deck's whole list**, the recorded
#'   removals of 1981 to 2025 included: a herd you do not name has no removals in
#'   that run. The deck itself is not touched. `NULL` (default) keeps the deck's list.
#'   An action without its value (`to_size` without `target_size`, for example), with a
#'   rate above 1, with the trigger `pop_above` but no `trig_size`, or with its last year
#'   before its first is refused, here and in a list written by hand.
#' @param mgmt_floor,mgmt_max Optional inputs for [sv_write_mgmt_floor()] /
#'   [sv_write_mgmt_max()].
#' @param fire Optional list of [sv_fire_action()]s; enables the prescribed-fire
#'   action engine (`ifiremgmt=1`), writes `fire_actions.prm`, and switches the
#'   fire-effects model to computed behaviour (`ifiremod=4`, via
#'   [sv_set_fire_model4()]) which the engine requires.
#' @param burden Optional list of [sv_burden()] entries; enables the burden engine
#'   (`iburden=1`) and writes `burden.prm` -- un-modeled extra-mortality / reduced-
#'   fecundity (disease/parasite/predation) on dynamic herds. See `notes/27` sec 9.
#'   A births factor acts only if the entry's month is the herd's birth month; a
#'   warning says so if it is not.
#' @param predator Optional. Predation by wolves and black bears is already on in the
#'   deck as shipped (`ipredmodl = 1`), with the numbers of both given year by year in
#'   `predpop.dat`: no wolves before 2010, and 1 bear in 1983, 0 in 1984 and 20 in
#'   2025. `NULL` (default) leaves that alone. `TRUE` only makes sure the switch is on:
#'   it does not change the numbers, so on the shipped deck the run is the same as
#'   without it. To give numbers of your own use an [sv_predator()] specification,
#'   which writes them for every year (`sv_predator()` with nothing named is 5 wolves
#'   and 50 bears), or [sv_write_predpop()] for a series that changes by year.
#'   Predators take animals only from free herds (`ipopfix = 0`). See `notes/37`.
#' @param suckering Optional logical toggling the reserve-limited fire-suckering
#'   engine (`isuckmodl`). The shipped deck has it **on**; `FALSE` takes the older
#'   rule in its place, a constant number of suckers for each stem killed
#'   (`firesckr`), under which aspen runs away under repeated fire (D-62). `NULL`
#'   (default) leaves the deck's own setting alone. See `notes/39`. `FALSE` does not
#'   bring the original model back: the rest of the program has changed since
#'   (`docs/release/LINEAGE.md`).
#'
#'   \strong{Warning --- `FALSE` also disables the D-161 leaf-age guard.} The
#'   v6.2.4 repair for a fire-triggered `NaN` cascade in the leaf-age pools is
#'   applied only when `isuckmodl = 1`. Passing `FALSE` therefore takes the older
#'   suckering rule \emph{and} its
#'   numerical hazard. It did not produce `NaN` in two tests made with it
#'   off, on older versions, but the mechanism is unguarded there: \strong{if you
#'   combine `suckering = FALSE` with fire, count `NaN` and infinite values
#'   before using the output}: `v <- sv_load(res$out_dir)$value`, then
#'   `sum(is.nan(v) | is.infinite(v))`. `sv_run()` does not look for them. See
#'   guide 4 section 4.13 and `notes/109`.
#' @param encroach Optional logical toggling the aspen clonal-spread
#'   (encroachment) engine (`iencroach`). The shipped deck has it **on**; pass
#'   `FALSE` for a run without this spread, which does not
#'   bring the original model back (`docs/release/LINEAGE.md`). `NULL` (default)
#'   leaves the deck's own setting alone. See `notes/36` (D-53).
#' @param dispfac Optional numeric clonal-spread RATE (`dispfac`, plants/km2 per
#'   unit summed-neighbour tree-cover per suitability). The shipped deck is
#'   `18000` (calibrated to ~3.4 pp woody cover/decade, D-53). Pass a number to
#'   tune the encroachment rate; `NULL` (default) leaves the deck's value alone.
#' @param dispfacsh Optional numeric SHRUB clonal-spread rate (`dispfacsh`,
#'   D-157), the shrub analogue of `dispfac`: it adds neighbour propagule
#'   pressure from surrounding shrub-facet canopy cover, giving encroachment the
#'   shrub phase that `dispfac` alone cannot represent (D-156). It also gates
#'   shrub species-slot persistence, so `dispfacsh = 0` switches the whole shrub
#'   pathway off. `NULL` (default) leaves the deck's value alone.
#'   See `notes/105` Layer B.
#' @param writers Optional list of `function(parm_dir)` callbacks run during
#'   materialisation (after the snapshot + overrides), to author non-namelist
#'   inputs into the run -- e.g. a generated weather/population/cull file, a
#'   `climchg.prm`, or a [sv_geotiff_to_input()] raster. The Unit-5 generators
#'   plug in here. A writer is called with the folder only, not the seed, so
#'   for weather that differs by ensemble member use `weather_block` instead.
#'   Writers run after the `weather_block` step, so a writer that re-points
#'   `wthfile` leaves a deck [sv_posture()] reports as inconsistent.
#' @param preset Optional named scenario preset that pre-sets the engine posture
#'   so you get a documented, realistic configuration without hand-setting flags.
#'   Any explicit `params`/arguments you also pass override the preset. One of:
#'   \describe{
#'     \item{`"baseline_default"` / `"observed_practice_continued"`}{the shipped
#'       deck, under a name: these change nothing. The two **bison herds are free**
#'       (born, dying and removed inside the model); elk, deer, moose and beaver are
#'       **held** at the numbers in the population file. Elk are held because free elk
#'       did not meet the marks set for them beforehand (known flaw KF-27). Wolves and
#'       black bears (`ipredmodl = 1`), extra mortality (`iburden = 1`) and removals
#'       (`imgmt = 1`) are on; none of them acts on a held herd's numbers.
#'       No preset frees a herd: choose it with
#'       `params = list(simcon.prm = list(ipopfix = ...))`, ten values in the order of
#'       [sv_herds()], 0 for free and 1 for held.
#'       ⚠️ D-189 (S83): the forward cull rule (2026-2150) **continues observed
#'       practice** -- recent history -- and is **not** the approved plan's targets
#'       (hyperabundant ungulate management plan, 2018, register 2103-038, Table 2). Use `plan_targets` for that arm.}
#'     \item{`"plan_targets"`}{the same engine posture with the forward cull rule
#'       set to the plan's **Table 2** (`mgmt_actions_plan_targets.prm`):
#'       recommended adult populations PlainsBison 275, WoodBison 300, NorthElk 400,
#'       SouthElk 75 (top of each range), converted to whole-herd `to_size` targets
#'       at an assumed **0.75 adult fraction** => 367 / 400 / 533 / 100 (D-195; the
#'       conversion is an assumption, not a measurement -- a 20 % calf/juvenile
#'       share is reviewer B's estimate, not a census). The historic 1981-2025
#'       replay is identical to the default deck; the arms diverge from 2026. Both
#'       forward sets run 2026-2150. ⚠️ Licensed as a **relative** comparison
#'       against `"observed_practice_continued"` -- NOT an absolute projection of
#'       either arm (guide 4 §4.13).}
#'     \item{`"current_targets"`}{the same engine posture with the forward rule
#'       set to the owner's **B-0 targets and rule** (`mgmt_actions_b0_current.prm`;
#'       E-11, `notes/302`): from 2026 each herd is culled in February, every second
#'       year, to the middle of its range -- plains bison 600, wood bison 370, north
#'       elk 460, south elk 245 -- taking animals from all age classes in proportion.
#'       In each block bison and elk alternate: plains bison and south elk in odd
#'       years, wood bison and north elk in even years (in a run that starts by 2025;
#'       the engine counts the alternation from the run's first year inside the
#'       window). A bison removal is held to the
#'       handling count (300 plains, 200 wood: the owner's figures) and to **30 % of
#'       the herd's January herd** in the year; the preset writes the 30 % into the
#'       run's own `mgmt_max.prm` (never into the deck, where the engine would read it
#'       for every run). Elk have no cap. The owner's age order (calves, yearlings and
#'       old animals first) is not applied: he chose both limits and all ages when
#'       the engine could not hold the count while it removed by age in turn
#'       (register row E11-2). Since F-49 (`notes/390`) an action can take young
#'       animals first within both limits (`yfrac` in [sv_mgmt_action()]); this
#'       preset does not use it. The history 1981-2025 is the
#'       default deck's. ⚠️ Elk are pinned in the shipped deck (`ipopfix`), so the elk
#'       actions act only in a run that frees elk. ⚠️ The 30 % applies to every
#'       non-`observed` action of the bison herds, so in a run from 1983 it also caps
#'       the history's bison culls in any year it binds (E-11, `notes/302`).}
#'     \item{`"pinned"`}{fixes every herd to the population file (`ipopfix` all
#'       1) and turns predators **off** (`ipredmodl = 0`). Nothing else: the
#'       deck's `iburden`, `iencroach`, `isuckmodl` and `imgmt` stay as shipped
#'       (burden has no effect on fixed herds, and nor do management actions,
#'       D-196). It is **not** a restoration of the original (LF95) model:
#'       encroachment, suckering, the unconditional source fixes, the maps and
#'       the warm states are those of the current deck.}
#'   }
#'   [sv_presets()] lists what each preset sets and which posture switches it
#'   leaves at the deck's values; `print()` of a config shows the same. See
#'   guide 4 ("What we changed") for the default-deck engine posture.
#' @param weather_block Optional whole number of years, 1 or more: run on
#'   \strong{block-resampled recorded weather} (ticket A-BLK, `notes/137`).
#'   `NULL` (default) changes nothing. When the run is staged,
#'   [sv_prepare_run()] reads the staged deck's own weather file (`wthfile`),
#'   draws a recorded year for every simulated calendar year of the run (the
#'   start year through the last year the run touches) in runs of
#'   `weather_block` consecutive recorded years, each run starting at a year
#'   picked at random from the pool, writes them as `weather_block.dat` in the
#'   staged deck, points `wthfile` at it, and keeps the model's own random
#'   weather off. The draws use the seed the staged deck runs with (`iseed`:
#'   `seed`, or the deck's own when `seed` is `NULL`), so each ensemble member
#'   gets its own sequence and the same seed gives the same file. A sidecar,
#'   `weather_block.txt`, records the block length, pool, seed, source file
#'   and its md5, the drawn year for each simulated year, and the generated
#'   file's md5; [sv_posture()] reads it.
#'
#'   \strong{How it differs from `random_weather = TRUE`.} The model's random
#'   weather draws every simulated year independently and nudges each month by
#'   a small random amount. Block resampling keeps runs of consecutive recorded
#'   years together, so multi-year droughts and wet spells in the record are
#'   kept within a block; the values are the recorded monthly values, with no
#'   jitter; and it is drawn in R with the member's seed, not by the model.
#'   \strong{Limits.} A block runs through the pool in year order and wraps
#'   from the pool's last year to its first, which joins two years that were
#'   not consecutive in the record; the join between one block and the next is
#'   arbitrary too. A drought longer than `n` years, or one that straddles the
#'   start of a block, is still cut. Every simulated year is an exact recorded
#'   year, so over a long run the same recorded years recur. The default pool
#'   is the recent record, not the long-term climate: for a 1983 start it is
#'   about 0.7 °C warmer than the 1901-2025 mean (3.08 against 2.34 °C) with
#'   fewer dry years (14 % against 20 %) (`notes/136` §6). It resamples the
#'   record; it is not a climate projection. For climate-change ensembles use
#'   [sv_climate_scenarios()] (`block = n`). The fire schedule, recorded
#'   removals and the population file of fixed herds stay tied to calendar
#'   years while the weather does not, so a block run is not a hindcast.
#'   "Consecutive" means consecutive by the year labels on the file `wthfile`
#'   names: if those labels are not the years the values were recorded in
#'   (the old `weather1983-2020.dat` holds a shuffled 1983-2019 record under
#'   chronological labels, D-132), the years of a block are not consecutive
#'   in time.
#'
#'   \strong{Choosing `n`.} The package gives no recommendation. A block longer
#'   than the pool repeats the pool in order, and a block longer than the run
#'   draws one unbroken stretch, so neither adds anything over a shorter one.
#'   Cannot be combined with `random_weather = TRUE`, and needs a seed of 2 or
#'   more: with seed 0 the model seeds itself from the clock, which the draws
#'   made in R cannot follow, so staging stops.
#' @param weather_pool Optional set of recorded years (whole numbers) that
#'   `weather_block` draws from; needs `weather_block`. Default: the run's
#'   start year to the weather file's last year, the same pool the model's
#'   random weather uses, so the two are comparable. On the shipped 1901-2025
#'   file that is 43 years for a 1983 start, 26 for 2000, 11 for 2015, 6 for
#'   2020, 2 for 2024 and 1 (the same year every year) for 2025. Staging warns,
#'   and carries on, when the pool has fewer years than the block or fewer than
#'   10. Any subset of the file's years is allowed (a year not on the file
#'   stops the staging); a pool with a gap lets a block cross the gap.
#' @param ledger Optional: switch on the model's carbon, nitrogen and water
#'   audit ledgers (tickets A-13 and A-14, `notes/153`, `notes/154`), which
#'   write `ledger_c.out`, `ledger_n.out` and `ledger_w.out` (read them with
#'   [sv_read_ledger()]). The ledgers change no model computation, but a run
#'   with all three costs about twice the time at 500 m (`notes/154` §6.7).
#'   \describe{
#'     \item{`NULL` (default)}{nothing is written: the staged deck is the
#'       source deck's (which normally has no `ledger.prm`, so the ledgers are
#'       off).}
#'     \item{`TRUE`}{all three ledgers, with the deck's diagnostic cell as the
#'       only hand-budget cell.}
#'     \item{a list}{with `accounts`, the letters of the ledgers to write
#'       (`"c"` carbon, `"n"` nitrogen, `"w"` water, e.g. `"cn"` or
#'       `c("c", "w")`; all three when absent), and/or `cells`, a data frame
#'       with columns `row` and `col` naming up to three more hand-budget
#'       cells in the deck's own numbering (as `nrdiag`/`ncdiag` in
#'       `spacedat*.prm`: IDRISI, row 0 at the top). A data frame alone is
#'       taken as `cells`.}
#'   }
#'   The staged deck gets a `ledger.prm` (format version 2, `notes/154` §3),
#'   and the run's `MANIFEST.dcf` a `Ledger` line. R checks the form of the
#'   setting; whether a named cell is inside the simulated window, not masked
#'   and not the diagnostic cell is checked by the model, which stops with a
#'   message naming the line.
#' @param start_from `2025`, or `NULL` (default) for the start the deck and the other
#'   arguments give. `2025` is the ready-made start for a run into the future. It sets
#'   three things that belong together: the first year 2025; the saved state of
#'   December 2024 (`<statesv_dir>/start_2025`); and the vegetation maps of 2023, on
#'   which that state was made ([sv_map_era_writer()], before your own `params` and `writers`).
#'   It stops beside another `start_year` or `spinup_from`, `spinup = FALSE`, or a grid
#'   other than 100 m: there is no state of December 2024 at 500 m.
#'
#'   \strong{What it still takes without asking.} These are the deck's own and not a
#'   forecast. Weather: the recorded years are used again from 1901 on, unless you choose
#'   `weather_block`, `random_weather` or [sv_climate_scenarios()]. The held herds: they
#'   follow the population file, whose numbers after the last count are an assumed path.
#'   Fires: the deck's own schedule, which has none after 2024. Removals: the deck's own
#'   list, unless you give `mgmt` or a `preset`. A message says so once a run.
#' @return An `sv_config` object (a list).
#' @seealso [sv_run()], [sv_run_ensemble()], [sv_spinup()], [sv_posture()],
#'   [sv_weather_trajectory()] (the block resampler behind `weather_block`)
#' @export
sv_config <- function(scenario = "unnamed", seed = NULL, project_dir = NULL,
                      parm_dir = NULL, gis_dir = NULL, exe = NULL,
                      statesv_dir = NULL, runs_dir = NULL, resolution = NULL,
                      horizon = NULL, start_year = NULL, random_weather = FALSE,
                      spinup = TRUE, spinup_from = NULL, params = list(),
                      mgmt = NULL, mgmt_floor = NULL, mgmt_max = NULL,
                      fire = NULL, burden = NULL, predator = NULL,
                      suckering = NULL, encroach = NULL, dispfac = NULL,
                      dispfacsh = NULL,
                      writers = list(), preset = NULL,
                      weather_block = NULL, weather_pool = NULL, ledger = NULL,
                      start_from = NULL) {
  # A-BLK: block-resampled recorded weather (checked before any deck is read)
  wb <- .sv_check_weather_block(weather_block, weather_pool, random_weather)
  # A-14: the audit ledgers' ledger.prm (checked here, written at staging)
  ledger <- .sv_check_ledger_option(ledger)
  # Scenario presets pre-set the engine posture (explicit params/args override).
  if (!is.null(preset)) {
    preset  <- .sv_check_preset(preset)
    pov     <- .sv_preset_simcon(preset)
    if (length(pov)) {
      cur <- params[["simcon.prm"]] %||% list()
      params[["simcon.prm"]] <- utils::modifyList(pov, cur)  # user's simcon overrides win
    }
    # D-195: a preset may also imply non-simcon namelist overrides (plan_targets
    # re-points CULL.PRM's mgmtfile). Same contract: the user's explicit params win.
    pparams <- .sv_preset_params(preset)
    for (fn in names(pparams)) {
      cur <- params[[fn]] %||% list()
      params[[fn]] <- utils::modifyList(pparams[[fn]], cur)
    }
  }
  # If a deck (parm_dir) is given without an explicit project_dir, treat its
  # parent as the project root so the sibling statesv/ (and gis/, bin/) resolve
  # from the deck you pointed at -- not from cwd auto-detection.
  project_dir <- project_dir %||%
    (if (!is.null(parm_dir)) dirname(parm_dir) else .sv_default_project())
  paths       <- .sv_resolve_paths(project_dir)
  parm_dir    <- parm_dir    %||% paths$parm
  gis_dir     <- gis_dir     %||% paths$gis
  statesv_dir <- statesv_dir %||% paths$statesv
  exe         <- exe         %||% paths$exe
  # Default runs/ under the project root (not a cwd-relative "runs"), so outputs
  # land beside the deck you pointed at rather than in the working directory.
  runs_dir    <- runs_dir    %||% file.path(project_dir, "runs")

  .sv_require_path(parm_dir, "parameter deck (parm_dir)", dir = TRUE)
  .sv_require_path(gis_dir,  "GIS raster directory (gis_dir)", dir = TRUE)
  .sv_require_path(exe,      "model executable (exe)", dir = FALSE)
  # resolution must be the NUMBER 100/500. Catch the classic novice mistake of a
  # STRING ("500"), which used to slip past (character coercion in %in%) and then
  # blow up much later with an opaque sprintf("%d", "500") at run time.
  if (!is.null(resolution)) {
    if (!is.numeric(resolution) || !isTRUE(resolution %in% c(100, 500)))
      stop("resolution must be the number 100 or 500, or NULL for the deck ",
           "default (got ",
           if (is.character(resolution)) paste0("the string \"", resolution,
             "\" -- pass the NUMBER 500, not \"500\"") else resolution,
           ").", call. = FALSE)
  }
  # horizon is a positive count of months (NA/NULL = leave the deck's nmnths).
  if (!is.null(horizon) && !is.na(horizon) &&
      (!is.numeric(horizon) || horizon < 1))
    stop("horizon must be a positive number of MONTHS (e.g. 240 for 20 years), ",
         "or NULL for the deck default. Got: ", horizon, call. = FALSE)
  .sv_check_seed(seed)

  # I-20: the ready-made start of 2025; the map of 2023 is written at staging
  from <- .sv_start_from(start_from, start_year, spinup, spinup_from, statesv_dir, parm_dir, resolution)
  if (!is.null(from)) {
    start_from  <- 2025L
    start_year  <- from$start_year
    spinup_from <- from$spinup_from
  }

  # A-9 (notes/144): refuse the four options the model refuses at start-up,
  # judged on the values this run will stage (params, else the source deck)
  .sv_check_fenced_options(parm_dir, params, resolution)

  # SW-14 (v7 W0 0.4): warn when the installed package lags a visible source
  # tree (once per session; silent for installed-only use).
  .sv_check_install(dirname(parm_dir))

  # W0 0.12 (v7): resolve the EFFECTIVE ipopfix -- explicit params / preset
  # first (they are what the run will stage), else the deck's simcon.prm --
  # and record the pinning posture on the config. Warn (once, per config) when
  # a pinned-herd horizon runs past the observed census.
  sc <- tryCatch(sv_read_parm(file.path(parm_dir, "simcon.prm")),
                 error = function(e) NULL)
  ipopfix <- params[["simcon.prm"]]$ipopfix
  if (is.null(ipopfix) && !is.null(sc)) ipopfix <- sv_get_parm(sc, "ipopfix")
  posture <- if (!is.null(ipopfix) && length(ipopfix) == 10L)
               .sv_pin_posture(ipopfix) else NULL
  if (!is.null(posture) && length(posture$pinned)) {
    gv <- function(k) if (!is.null(sc)) suppressWarnings(as.integer(sv_get_parm(sc, k))) else NULL
    ny <- if (!is.null(start_year)) as.integer(start_year) else gv("nystrt")
    nm <- if (!is.null(horizon))    as.integer(horizon)    else gv("nmnths")
    if (length(ny) == 1L && length(nm) == 1L && !is.na(ny) && !is.na(nm)) {
      endyr <- ny + (nm - 1L) %/% 12L
      posture$end_year <- endyr          # the GUI marks the past-census case
      if (endyr > .SV_CENSUS_END)
        warning(sprintf(paste0(
          "horizon reaches %d, past the %d census: pinned herd(s) %s replay a ",
          "FIXED INPUT -- the obspops file holds a stationary draw past the ",
          "census, NOT a projection. Treat their post-%d population as input, ",
          "not model output."),
          endyr, .SV_CENSUS_END,
          paste(posture$pinned, collapse = ", "), .SV_CENSUS_END), call. = FALSE)
    }
  }
  # I-23: a removal without its value, or with its years reversed, is refused here, before anything is laid out
  for (a in if (is.null(mgmt[["name"]])) mgmt else list(mgmt)) .sv_check_mgmt_contract(a)
  # I-23: a births factor in a month that is not the herd's birth month does nothing (KF-79)
  .sv_warn_births_month(burden, parm_dir)

  # D-196 (v7 W0): management actions aimed at a pinned herd book nothing.
  .sv_check_mgmt_pinned(posture, mgmt, parm_dir, params)

  structure(list(
    scenario = scenario, seed = seed,
    parm_dir = normalizePath(parm_dir), gis_dir = normalizePath(gis_dir),
    exe = normalizePath(exe), statesv_dir = normalizePath(statesv_dir, mustWork = FALSE),
    runs_dir = runs_dir, resolution = resolution, horizon = horizon,
    start_year = start_year, random_weather = isTRUE(random_weather),
    spinup = isTRUE(spinup),
    spinup_from = if (is.null(spinup_from)) NULL else normalizePath(spinup_from, mustWork = FALSE),
    params = params, mgmt = mgmt, mgmt_floor = mgmt_floor, mgmt_max = mgmt_max,
    fire = fire, burden = burden, predator = predator, suckering = suckering,
    encroach = encroach, dispfac = dispfac, dispfacsh = dispfacsh,
    writers = writers, preset = preset,
    weather_block = wb$weather_block, weather_pool = wb$weather_pool,
    posture = posture, ledger = ledger, start_from = start_from
  ), class = "sv_config")
}

# A-BLK: check and normalise the block-weather arguments of sv_config() and
# sv_carrying_capacity(). Returns list(weather_block, weather_pool), each an
# integer or NULL (the pool sorted, duplicates dropped).
.sv_check_weather_block <- function(weather_block, weather_pool, random_weather) {
  whole <- function(x) is.numeric(x) && length(x) && ! anyNA(x) &&
                       all(is.finite(x)) && all(x == trunc(x))
  if (! is.null(weather_block)) {
    if (! whole(weather_block) || length(weather_block) != 1L || weather_block < 1)
      stop("weather_block must be one whole number of years, 1 or more (got ",
           paste(format(weather_block), collapse = ", "), ").", call. = FALSE)
    if (isTRUE(random_weather))
      stop("weather_block and random_weather = TRUE cannot be combined: ",
           "weather_block runs block-resampled recorded weather with the model's ",
           "own random weather off. Choose one.", call. = FALSE)
    weather_block <- as.integer(weather_block)
  }
  if (! is.null(weather_pool)) {
    if (is.null(weather_block))
      stop("weather_pool is the set of years weather_block draws from; give ",
           "weather_block too.", call. = FALSE)
    if (! whole(weather_pool))
      stop("weather_pool must be whole-number calendar years.", call. = FALSE)
    weather_pool <- sort(unique(as.integer(weather_pool)))
  }
  list(weather_block = weather_block, weather_pool = weather_pool)
}

# Known scenario presets (see the `preset` argument of sv_config()).
.sv_scenario_presets <- c("baseline_default", "observed_practice_continued",
                          "plan_targets", "current_targets", "pinned")

# One of them by its whole name, or an error that lists them and says how to free
# a herd: v7 has no ready-made setting that frees one (I-7, notes/453).
.sv_check_preset <- function(preset) {
  if (is.character(preset) && length(preset) == 1L && preset %in% .sv_scenario_presets) return(preset)
  stop("unknown preset: ", paste(format(preset), collapse = ", "), ". There are: ", paste(.sv_scenario_presets, collapse = ", "),
       ". To free a herd, choose it: params = list(simcon.prm = list(ipopfix = ...)), ten values in the order of ",
       "sv_herds(), 0 for a free herd and 1 for one held at the numbers in the population file.", call. = FALSE)
}

# simcon.prm overrides implied by a preset. Returns a (possibly empty) named list.
# Herd order (anfiles.prm): 1 PlainsBison, 2 WoodBison, 3 NorthElk, 4 SouthElk,
# 5 NorthDeer, 6 SouthDeer, 7 NorthMoose, 8 SouthMoose, 9 NorthBeaver, 10 SouthBeaver.
.sv_preset_simcon <- function(preset) {
  switch(preset,
    baseline_default            = list(),
    observed_practice_continued = list(),  # == the shipped default deck; documentation alias (D-189)
    plan_targets                = list(),  # the switch is mgmtfile, below (D-195)
    current_targets             = list(),  # the switches are mgmtfile and mgmt_max.prm, below (E-11)
    # every herd fixed to the population file + predators off. NOT the legacy
    # (LF95) model: encroachment, suckering, source fixes, maps and warm states
    # are the current deck's (A-4, M-381)
    pinned                     = list(
      ipopfix = rep(1L, 10L),
      ipredmodl = 0L
    ),
    stop("unknown preset: ", preset, call. = FALSE)
  )
}

# Per-file (non-simcon) namelist overrides implied by a preset, merged into
# `params` by sv_config() with the user's explicit entries winning. plan_targets
# only re-points CULL.PRM's mgmtfile at the plan-target action deck (D-195);
# imgmt stays at the deck's shipped 1. Everything else: nothing.
.sv_preset_params <- function(preset) {
  switch(preset,
    baseline_default            = list(),
    observed_practice_continued = list(),
    plan_targets                = list(
      "CULL.PRM" = list(mgmtfile = "mgmt_actions_plan_targets.prm")
    ),
    current_targets             = list(
      "CULL.PRM" = list(mgmtfile = "mgmt_actions_b0_current.prm")
    ),
    pinned                      = list(),
    stop("unknown preset: ", preset, call. = FALSE)
  )
}

# The yearly management ceiling a preset writes into the run's own mgmt_max.prm
# (E-11, notes/302): a list for sv_write_mgmt_max() (herd number = c(mode,
# value); mode 1 = a share of the herd's January herd), or NULL for none. Never
# written into the deck: the engine reads mgmt_max.prm by a fixed name, so a
# file in parm/ would cap every run, the default deck's history included.
.sv_preset_mgmt_max <- function(preset) {
  stopifnot(preset %in% .sv_scenario_presets)
  switch(preset,
    current_targets = list(`1` = c(1, 0.30), `2` = c(1, 0.30)),   # bison: 30 % of the January herd (A134)
    NULL)
}

#' @export
print.sv_config <- function(x, ...) {
  cat(sprintf("<sv_config> scenario=%s seed=%s\n", x$scenario,
              x$seed %||% "(deck)"))
  cat(sprintf("  deck: %s\n", x$parm_dir))
  cat(sprintf("  exe : %s\n", x$exe))
  cat(sprintf("  horizon=%s start_year=%s resolution=%s\n",
              x$horizon %||% "(deck)", x$start_year %||% "(deck)",
              x$resolution %||% "(deck)"))
  cat(sprintf("  random_weather=%s spinup=%s mgmt=%s fire=%s burden=%s\n",
              x$random_weather, x$spinup,
              if (is.null(x$mgmt)) .sv_switch_says(x$params$CULL.PRM$imgmt) else paste0(length(x$mgmt), " action(s)"),
              if (is.null(x$fire)) .sv_switch_says(x$params$simcon.prm$ifiremgmt) else paste0(length(x$fire), " action(s)"),
              if (is.null(x$burden)) .sv_switch_says(x$params$simcon.prm$iburden) else paste0(NROW(do.call(rbind, x$burden)), " entr(ies)")))
  # I-7: which herds are free by the deck and `params` (a function in `writers` can still change it)
  if (! is.null(x$posture)) cat(sprintf("  %s\n", x$posture$label))
  # A-BLK: block-resampled recorded weather, when asked for
  if (! is.null(x$weather_block)) {
    pool <- if (is.null(x$weather_pool))
              "the run's start year to the weather file's last year"
            else sprintf("%d-%d (%d years)", min(x$weather_pool), max(x$weather_pool),
                         length(x$weather_pool))
    cat(sprintf("  weather: block-resampled recorded years, blocks of %d, pool %s\n",
                x$weather_block, pool))
  }
  if (!is.null(x$preset)) {
    ps <- sv_presets()
    ps <- ps[ps$preset == x$preset, ]
    cat(sprintf(paste0("  preset=%s\n    sets: %s\n    leaves at the deck's values: %s\n",
                       "    not set by the preset (written from the config): %s\n"),
                x$preset, ps$sets, ps$leaves_at_deck, ps$not_set_by_preset))
  }
  invisible(x)
}

# Build the simcon.prm override list from the convenience arguments, reading the
# source deck for any defaults needed to compute derived values.
.sv_simcon_overrides <- function(config) {
  src <- sv_read_parm(file.path(config$parm_dir, "simcon.prm"))
  ov <- list()
  if (!is.null(config$seed))       ov$iseed  <- as.integer(config$seed)
  if (!is.null(config$horizon))    ov$nmnths <- as.integer(config$horizon)
  if (!is.null(config$start_year)) ov$nystrt <- as.integer(config$start_year)
  # A-4 review: the start and length the STAGED deck will hold. Step 5 lets
  # the user's simcon params win over these arguments, so read params first,
  # then the argument, then the source deck.
  up <- config$params[["simcon.prm"]] %||% list()
  ny <- as.integer(up$nystrt %||% config$start_year %||% sv_get_parm(src, "nystrt"))
  ms <- as.integer(up$mstrt  %||% sv_get_parm(src, "mstrt") %||% 1L)
  nm <- as.integer(up$nmnths %||% config$horizon %||% sv_get_parm(src, "nmnths"))
  if (config$random_weather) {
    # A-4 (M-374): random weather from the run's first month. Init.f:258 sets
    # iranw = 1 when nystrt == nyranwth and mstrt == nmranwth. Leaving the
    # deck's nyranwth (9999 since D-133) never started it.
    ov$nyranwth <- ny
    ov$nmranwth <- ms
  } else {                                       # push random weather past horizon
    ov$nyranwth <- ny + as.integer(ceiling(nm / 12)) + 1L
  }
  ov$istatesv <- if (config$spinup) 2L else 0L
  # D-62 reserve-limited fire suckering. The shipped deck sets isuckmodl=1; pass
  # suckering = FALSE for the older constant multiplier (firesckr), in today's program.
  if (!is.null(config$suckering))
    ov$isuckmodl <- as.integer(isTRUE(config$suckering))
  # D-53/D-79 aspen clonal-spread (encroachment): iencroach toggles the engine,
  # dispfac tunes the spread rate. Both may be absent from a pre-v6.0.7 deck (so
  # they are inserted, not required, in sv_prepare_run).
  if (!is.null(config$encroach))
    ov$iencroach <- as.integer(isTRUE(config$encroach))
  if (!is.null(config$dispfac))
    ov$dispfac <- config$dispfac
  # D-157 shrub clonal spread (notes/105 Layer B). dispfacsh is the shrub
  # analogue of dispfac and ALSO gates shrub species-slot persistence in
  # Treepop.f, so dispfacsh = 0 (the default, and what any pre-v6.2.3 deck
  # supplies by omission) switches the whole of Layer B off.
  if (!is.null(config$dispfacsh))
    ov$dispfacsh <- config$dispfacsh
  ov
}


# ---- materialisation --------------------------------------------------------

#' Materialise an isolated run directory (without launching)
#'
#' Creates `<runs_dir>/<scenario>_seed<seed>/` with a full parm snapshot, a
#' freshly written `svpaths.dat`, an empty `out/`, and (for warm starts) the
#' spin-up state copied into `statesv/`. Applies the resolution swap, the
#' `simcon.prm`/`params` overrides, and any management-action deck. Returns the
#' resolved paths; the run is ready to launch but nothing is run. Exposed so the
#' preparation can be tested independently of the (slow) model.
#'
#' After the overrides and before the `writers`, the staged deck is checked for
#' the four options disabled in A-9 (see `params` in [sv_config()] and
#' `notes/144`); one of them stops the staging with an error naming the key.
#'
#' Then the grid is checked. Every map named in `mapprm.prm`, `rangemaps.prm` and
#' `predranges.prm` (and in `blockout.prm` when `iblockout = 1`), the window in
#' `spacedat.prm` and the start state (its grid and its window) must be of one grid,
#' and of the `resolution` asked for. `predranges.prm` counts only with the predator
#' model on, the start state only if the run reads one. A map the run would not use,
#' such as that of a later fire, counts too. If they differ, the run is refused, its
#' folder is removed, and the message says which file is of which grid (`notes/362`).
#'
#' A run whose first month is January 2025 or later is refused in the same way unless it
#' reads a saved state of the month before, made on the vegetation map the run uses. The
#' map is compared by its content, not its name, and a state or map that cannot be read
#' is refused too. `sv_config(start_from = 2025)` gives such a start.
#'
#' Last, the deck is checked as the model will read it (`notes/397`). A free herd
#' that would start with no animals, because `ipopstatesv` 1 or 2 takes it from a
#' saved state that holds no ages for it, stops the staging; free elk give a warning
#' (known flaw KF-27), which is also kept with the run.
#'
#' The lines of the parameter files are counted too: each must hold as many values as the
#' model reads from it. A shorter line gives a warning that names the file, the line and
#' what the model will do; the run goes on and no file is changed. The short lines the
#' shipped deck is known to have are told in the one message each run gives, with how much
#' was checked; [sv_validate_deck()] lists them. Warning and message are kept in the run's
#' `MANIFEST.dcf` (`ParameterLines`). Files read by name (such as
#' `simcon.prm`), lists of management actions and yearly data (`*.dat`) are not counted.
#'
#' @param config An [sv_config()] object.
#' @param run_id Run-directory name (default `<scenario>_seed<seed>`).
#' @param overwrite Overwrite an existing run directory (default `FALSE`:
#'   auto-suffix a unique name).
#' @return A list of resolved paths (`run_dir`, `parm`, `out`, `statesv`, `exe`,
#'   `run_id`) and the run's `resolution` in metres (`NA` if not known), invisibly.
#' @seealso [sv_run()]
#' @export
sv_prepare_run <- function(config, run_id = NULL, overwrite = FALSE) {
  stopifnot(inherits(config, "sv_config"))
  # I-15: the grid files of a resolution (grid.R), all of them or no run. A
  # missing one used to warn, and the run went on with half of each grid.
  if (!is.null(config$resolution)) {
    swap <- .sv_grid_files(config$resolution)
    lost <- swap[! file.exists(file.path(config$parm_dir, swap))]
    if (length(lost))
      stop("resolution = ", config$resolution, " needs ", length(swap), " files in ", config$parm_dir,
           ", and ", length(lost), " of them ", if (length(lost) == 1L) "is" else "are", " missing: ",
           paste(lost, collapse = ", "), ". The run was not started.\n  What to do: point sv_config() at a deck that has them ",
           "(`project_dir` or `parm_dir`), or leave `resolution` out to run the deck on the grid it stands at.", call. = FALSE)
  }
  # I-20: said before any folder is made; a cold start is no way out here
  if (!is.null(config$start_from) && !is.null(config$spinup_from) &&
      !all(file.exists(file.path(config$spinup_from, c("statesvout.bin", "statesvout.hdr")))))
    stop("start_from = ", config$start_from, " needs the state of December ", config$start_from - 1L, ", and ", config$spinup_from,
         " does not hold it (statesvout.bin and statesvout.hdr). The run was not started.", call. = FALSE)
  run_id <- run_id %||% .sv_runid(config$scenario, config$seed)
  run_dir <- file.path(config$runs_dir, run_id)
  if (dir.exists(run_dir) && !overwrite) {
    k <- 2L
    repeat { alt <- sprintf("%s_%d", run_dir, k)
      if (!dir.exists(alt)) { run_dir <- alt; break }; k <- k + 1L }
  }
  made_here <- !dir.exists(run_dir)
  run_parm  <- file.path(run_dir, "parm")
  run_out   <- file.path(run_dir, "out")
  run_state <- file.path(run_dir, "statesv")
  for (d in c(run_dir, run_parm, run_out, run_state))
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
  unlink(list.files(run_out, full.names = TRUE), recursive = TRUE)  # clear outpath

  # 1. snapshot the full deck (set-integrity), top-level files only
  src <- list.files(config$parm_dir, full.names = TRUE)
  file.copy(src[!dir.exists(src)], run_parm, overwrite = TRUE)

  # 2. the grid files of the resolution, all of them (their presence is checked above)
  if (!is.null(config$resolution))
    file.copy(file.path(run_parm, swap), file.path(run_parm, names(swap)), overwrite = TRUE)

  # 3. spin-up state into the run's statesv/ (the restore INPUT)
  if (config$spinup) {
    src_state <- config$spinup_from %||% config$statesv_dir
    res <- config$resolution
    base <- if (!is.null(config$spinup_from) || is.null(res)) "statesvout"
            else sprintf("statesvout%d", res)
    # both files from one name, and said since I-15; step 9 judges the grid
    if (base != "statesvout" && !all(file.exists(file.path(src_state, paste0(base, c(".bin", ".hdr")))))) {
      message("no ", base, ".bin with its .hdr in ", src_state, ": starting from statesvout.bin instead")
      base <- "statesvout"
    }
    for (ext in c("bin", "hdr")) {
      f <- file.path(src_state, paste0(base, ".", ext))
      if (!file.exists(f))
        stop("spin-up state file not found in ", src_state,
             " (need ", base, ".", ext, "); set spinup=FALSE for a fresh start",
             call. = FALSE)
      file.copy(f, file.path(run_state, paste0("statesvout.", ext)), overwrite = TRUE)
    }
  }

  # 4. svpaths.dat -- rewrite the 5 paths the model actually uses
  sp <- sv_read_parm(file.path(run_parm, "svpaths.dat"))
  sp <- sv_set_parm(sp, "binpath",  .sv_winpath(dirname(config$exe), "binpath"))
  sp <- sv_set_parm(sp, "workpath", .sv_winpath(run_dir,  "workpath"))
  sp <- sv_set_parm(sp, "parmpath", .sv_winpath(run_parm, "parmpath"))
  sp <- sv_set_parm(sp, "gispath",  .sv_winpath(config$gis_dir, "gispath"))
  sp <- sv_set_parm(sp, "outpath",  .sv_winpath(run_out,  "outpath"))
  sv_write_parm(sp)

  # 5. simcon.prm overrides (convenience + statesvpath + user params win)
  sc_ov <- .sv_simcon_overrides(config)
  sc_ov$statesvpath <- .sv_winpath(run_state, "statesvpath")
  sc_ov <- utils::modifyList(sc_ov, config$params[["simcon.prm"]] %||% list())
  sc <- sv_read_parm(file.path(run_parm, "simcon.prm"))
  # isuckmodl (D-62) / iencroach + dispfac (D-53) / ifuncresp (Type II) may be
  # absent from an older deck, so insert rather than fail; every other override
  # targets a key the deck is guaranteed to carry.
  for (k in names(sc_ov))
    sc <- sv_set_parm(sc, k, sc_ov[[k]],
                      add = k %in% c("isuckmodl", "iencroach", "dispfac",
                                     "ifuncresp", "dispfacsh", "iprfpl",
                                     "nyranwth", "nmranwth"))
  # C-13b (runs/C13b/DESIGN.md section 4): the model turns random weather on
  # only when the run starts exactly at (nyranwth, nmranwth) (Init.f) or when
  # its clock reaches that date (Mainprog.f 671-672), so a restart (istatesv 2,
  # 3 or 5) handed a switch date before its first month would run chronological
  # weather where an unbroken run that passed the date had random weather.
  # Move the switch to the restart's first month and say so. FALSE (switch
  # past the horizon), TRUE (switch at the start) and a cold start stage what
  # they did before. The state does not record whether the run that wrote it
  # had passed the switch: a switch date before that run's own start is taken
  # as passed too (runs/C13b/PROPOSAL.md, a question for the owner).
  rw_ist <- as.integer(sv_get_parm(sc, "istatesv") %||% 0L)
  rw_ny  <- as.integer(sv_get_parm(sc, "nystrt") %||% NA_integer_)
  rw_ms  <- as.integer(sv_get_parm(sc, "mstrt") %||% 1L)
  rw_nyw <- as.integer(sv_get_parm(sc, "nyranwth") %||% NA_integer_)
  rw_nmw <- as.integer(sv_get_parm(sc, "nmranwth") %||% 1L)
  rw_moved <- NULL
  if (rw_ist %in% c(2L, 3L, 5L) && !is.na(rw_nyw) && !is.na(rw_ny) &&
      (rw_nyw < rw_ny || (rw_nyw == rw_ny && rw_nmw < rw_ms))) {
    message(sprintf(paste0("random weather from the first month: the switch date ",
                           "%d-%d is before this restart's start %d-%d"),
                    rw_nyw, rw_nmw, rw_ny, rw_ms))
    sc <- sv_set_parm(sc, "nyranwth", rw_ny, add = TRUE)
    sc <- sv_set_parm(sc, "nmranwth", rw_ms, add = TRUE)
    rw_moved <- sprintf("%d-%d to %d-%d", rw_nyw, rw_nmw, rw_ny, rw_ms)
  }
  sv_write_parm(sc)

  # 5b. I-20: start_from = 2025 runs on the map its state was made on. Before the
  # user's params and writers, so that another map named there is met by the check
  # of step 9b; not one of the writers, so that reproduce.R replays it from start_from.
  if (! is.null(config$start_from)) sv_map_era_writer("2023", 100)(run_parm)

  # 6. other per-file param overrides
  for (fn in setdiff(names(config$params), "simcon.prm")) {
    pp <- sv_read_parm(file.path(run_parm, fn))
    ov <- config$params[[fn]]
    for (k in names(ov)) pp <- sv_set_parm(pp, k, ov[[k]])
    sv_write_parm(pp)
  }

  # 6b. A-9 (notes/144): the staged deck, overrides applied, must not select an
  # option the model refuses (catches a config whose params changed after
  # sv_config()). Before the writers, which keep the last word.
  .sv_check_fenced_options(run_parm)

  # 7. management-action deck (enable the engine via imgmt; insert if absent)
  if (!is.null(config$mgmt)) {
    sv_write_mgmt_actions(config$mgmt, file.path(run_parm, "mgmt_actions.prm"))
    if (!is.null(config$mgmt_floor))
      sv_write_mgmt_floor(config$mgmt_floor, file.path(run_parm, "mgmt_floor.prm"))
    if (!is.null(config$mgmt_max))
      sv_write_mgmt_max(config$mgmt_max, file.path(run_parm, "mgmt_max.prm"))
    cull <- sv_read_parm(file.path(run_parm, "CULL.PRM"))
    cull <- sv_set_parm(cull, "imgmt", 1L, add = TRUE, comment = "1=mgmt-action engine")
    cull <- sv_set_parm(cull, "mgmtfile", "mgmt_actions.prm", add = TRUE)
    sv_write_parm(cull)
  } else if (!is.null(config$mgmt_floor) || !is.null(config$mgmt_max)) {
    # A floor/ceiling only takes effect through the mgmt-action engine, which is
    # enabled above alongside an action deck. Supplying one WITHOUT mgmt used to be
    # dropped in silence; say so rather than let the user believe a cap is active.
    warning("mgmt_floor/mgmt_max were supplied without `mgmt`, so the ",
            "management-action engine is not enabled and they have NO effect. ",
            "Pass a mgmt action list (see sv_mgmt_action()) to apply them.",
            call. = FALSE)
  }

  # 7b. prescribed-fire action deck: write the &fire_action list, switch the
  # fire-effects model to computed behaviour (ifiremod=4, which the engine
  # requires), and enable the engine (ifiremgmt=1 in simcon.prm).
  if (!is.null(config$fire)) {
    sv_write_fire_actions(config$fire, file.path(run_parm, "fire_actions.prm"))
    sv_set_fire_model4(run_parm)
    sc <- sv_read_parm(file.path(run_parm, "simcon.prm"))
    sc <- sv_set_parm(sc, "ifiremgmt", 1L, add = TRUE,
                      comment = "1=prescribed-fire action engine")
    sv_write_parm(sc)
  }

  # 7c. burden deck: write burden.prm (un-modeled mortality/fecundity) and enable
  # the engine (iburden=1 in simcon.prm). Acts only on dynamic herds (ipopfix=0).
  if (!is.null(config$burden)) {
    sv_write_burden(config$burden, file.path(run_parm, "burden.prm"))
    sc <- sv_read_parm(file.path(run_parm, "simcon.prm"))
    sc <- sv_set_parm(sc, "iburden", 1L, add = TRUE,
                      comment = "1=un-modeled mortality/fecundity engine")
    sv_write_parm(sc)
  }

  # 7d. predator deck: enable the wolf + black-bear engine (ipredmodl=1). The deck
  # ships with the engine ON and yearly numbers in predpop.dat. `predator` is
  # TRUE (switch on, the deck's own numbers kept) or an sv_predator()
  # spec (prescribe numbers + free wolf/bear via ipredfix). Predation only removes
  # DYNAMIC prey (ipopfix=0); with pinned prey it is a predation-pressure diagnostic.
  if (!is.null(config$predator) && !isFALSE(config$predator)) {
    sc <- sv_read_parm(file.path(run_parm, "simcon.prm"))
    sc <- sv_set_parm(sc, "ipredmodl", 1L, add = TRUE,
                      comment = "1=wolf+black-bear predator engine")
    sv_write_parm(sc)
    if (inherits(config$predator, "sv_predator")) {
      p <- config$predator
      sv_write_predpop(p$wolves, p$bears, file.path(run_parm, "predpop.dat"))
      pp <- file.path(run_parm, "pred.prm"); ln <- readLines(pp, warn = FALSE)
      i4 <- grep("/ipredfix", ln)[1]        # line 4: "<wolf> <bear>  /ipredfix ..."
      wf <- if (p$wolf_dynamic) 0L else 1L; bf <- if (p$bear_dynamic) 0L else 1L
      ln[i4] <- sub("^\\s*\\S+\\s+\\S+", sprintf("%d %d", wf, bf), ln[i4])
      wi <- grep("/wdin", ln)               # wolf then bear initial number
      if (length(wi) >= 1L) ln[wi[1]] <- sub("^\\s*\\S+", as.character(p$wolves), ln[wi[1]])
      if (length(wi) >= 2L) ln[wi[2]] <- sub("^\\s*\\S+", as.character(p$bears),  ln[wi[2]])
      writeLines(ln, pp)
    }
  }

  # 7e. A-BLK: block-resampled recorded weather (weather_block.dat + sidecar,
  # wthfile re-pointed), drawn from the staged deck's own weather file with
  # the staged iseed. Before the writers, which keep the last word.
  if (! is.null(config$weather_block)) .sv_stage_weather_block(config, run_parm)

  # 7f. A-14: the audit ledgers' switch file (nothing when ledger is NULL).
  # Before the writers, which keep the last word. A ledger.prm that came with
  # the source deck is kept (ledger = NULL changes nothing), but said.
  if (is.null(config$ledger) && file.exists(file.path(run_parm, "ledger.prm")))
    message("the source deck ", config$parm_dir, " holds a ledger.prm, so this run writes the ",
            "audit ledgers (ledger = NULL leaves the deck as it is); with all three accounts a ",
            "run takes about twice as long (notes/154 section 6.7)")
  if (! is.null(config$ledger))
    writeLines(.sv_ledger_prm_lines(config$ledger), file.path(run_parm, "ledger.prm"))

  # 7g. E-11: a preset's yearly management ceiling, written into this run's own
  # mgmt_max.prm (current_targets: bison at 30 % of the January herd), unless
  # the config gives its own mgmt_max. Before the writers, which keep the last word.
  preset_max <- if (is.null(config$preset)) NULL else .sv_preset_mgmt_max(config$preset)
  if (! is.null(preset_max) && is.null(config$mgmt_max))
    sv_write_mgmt_max(preset_max, file.path(run_parm, "mgmt_max.prm"), apply_observed = 0L)

  # 8. arbitrary input-file writers (climate, generated weather/pop/cull/rasters)
  for (w in config$writers) if (is.function(w)) w(run_parm)

  # 9. I-15: deck, maps and start state must be of one grid. After the writers,
  # so that what is judged is what the model will read. A refused run leaves no
  # folder behind (its state alone is 234 MB at 100 m), unless it was there before.
  refuse <- function(e) {
    if (made_here) unlink(run_dir, recursive = TRUE)
    stop(e)
  }
  grid <- tryCatch(.sv_check_grid(run_parm, config$gis_dir, resolution = config$resolution), error = refuse)
  message("grid of this run: ", if (is.na(grid$resolution)) "resolution not known" else paste(grid$resolution, "m"),
          if (is.null(config$resolution)) " (as the deck has it)",
          if (! is.null(grid$part)) sprintf(", only rows %d to %d and columns %d to %d of the maps", grid$part[["nfrow"]],
                                            grid$part[["nlrow"]], grid$part[["nfcol"]], grid$part[["nlcol"]]),
          if (length(grid$unchecked)) paste0("; not checked: ", paste(grid$unchecked, collapse = ", ")))
  # I-6: which executable, in full: it may be found in one of four places
  # (.sv_resolve_paths); the manifest keeps the same path as ExePath
  message("model of this run: ", normalizePath(config$exe, winslash = "/", mustWork = FALSE))

  # 9b. I-20: a run from 2025 on must read a state of the month before it begins,
  # made on its own vegetation map; an earlier one is not touched
  tryCatch(.sv_check_future_start(run_parm, config$gis_dir, config$start_from), error = refuse)
  if (! is.null(config$start_from)) message(.SV_START_FROM_SAYS)

  # 9b2. I-23: the removals as the model will read them, a list written by hand or by a writer included
  tryCatch(.sv_check_mgmt_deck(run_parm), error = refuse)

  # 9c. notes/477: few years to draw from, on the weather file the model will read
  if (isTRUE(config$random_weather)) .sv_warn_few_weather_years(run_parm)

  # 10. I-19 (notes/397): on the deck as the model will read it, stop if a free
  # herd would start with no animals; warn if elk are free (known flaw KF-27)
  .sv_check_start(run_parm, record_dir = run_dir)

  # 11. R-1223: say which parameter lines hold fewer values than the model reads
  # from them, and warn if one is not a known one. It only looks: the run goes on and the deck stays as it is
  parameter_lines <- .sv_warn_parm_lines(run_parm)

  invisible(list(run_dir = normalizePath(run_dir), parm = normalizePath(run_parm),
                 out = normalizePath(run_out), statesv = normalizePath(run_state),
                 exe = config$exe, run_id = basename(run_dir),
                 random_weather_moved = rw_moved,
                 parameter_lines = parameter_lines,
                 resolution = grid$resolution,
                 # W-13: the commit the run starts from, read now: a commit made
                 # while the model runs must not be recorded as this run's
                 git = savanna_git_info(config$parm_dir)))
}


# ---- launch -----------------------------------------------------------------

# Launch the exe from `wd`, logging stdout+stderr to `log`. With `progress = TRUE`
# the model runs asynchronously and a cli spinner + elapsed-time indicator is
# shown until it exits. The indicator is CAPTURE-FREE: it watches the process and
# the wall clock only (never the model's stdout), so it works in every R front-end
# regardless of whether stdout is captured. No percent / ETA -- those would need
# the model's per-timestep output, which isn't reliably captured. Returns the exit
# `status` and wall-clock `elapsed`.
.sv_exec <- function(exe, wd, log, timeout = Inf, progress = FALSE,
                     label = "model run") {
  t0 <- proc.time()[["elapsed"]]
  if (!isTRUE(progress)) {
    res <- processx::run(exe, wd = wd, stdout = log, stderr = "2>&1",
                         error_on_status = FALSE, timeout = timeout)
    return(list(status = res$status, elapsed = proc.time()[["elapsed"]] - t0))
  }
  p <- processx::process$new(exe, wd = wd, stdout = log, stderr = "2>&1")
  on.exit(if (p$is_alive()) p$kill(), add = TRUE)
  cli::cli_progress_bar(
    label,
    format = "{cli::pb_spin} {cli::pb_name} running -- {round(cli::pb_elapsed_raw)}s elapsed",
    clear = FALSE)
  repeat {
    if (!p$is_alive()) break
    if (is.finite(timeout) && (proc.time()[["elapsed"]] - t0) > timeout) {
      p$kill(); break
    }
    try(cli::cli_progress_update(), silent = TRUE)
    Sys.sleep(0.2)
  }
  try(cli::cli_progress_done(), silent = TRUE)
  list(status = if (p$is_alive()) NA_integer_ else p$get_exit_status(),
       elapsed = proc.time()[["elapsed"]] - t0)
}

# Emit a stand-alone R script that reproduces a run from its config -- written to
# config/reproduce.R in every post-processed run (the GUI's reproducible-as-a-
# script guarantee, package-side). Faithful for scalar args + params/mgmt/mgmt_max/
# fire and every engine toggle (suckering/encroach/dispfac/burden/predator/
# spinup_from), all deparsed with attributes; writers (closures applied to the deck
# at run time) are noted, since the materialised deck lives beside it in config/parm/.
.sv_reproduce_script <- function(config, tidy = TRUE) {
  lit <- function(x) paste(deparse(            # keep class attrs + 2L, not 17-digit
    x, control = c("keepInteger", "showAttributes", "quoteExpressions")),
    collapse = "\n")
  arg <- function(name, val)
    if (!is.null(val)) sprintf("  %s = %s", name, lit(val))
  args <- c(
    sprintf("  scenario = %s", lit(config$scenario)),
    arg("seed", config$seed),
    sprintf("  parm_dir = %s", lit(config$parm_dir)),
    sprintf("  gis_dir = %s", lit(config$gis_dir)),
    sprintf("  exe = %s", lit(config$exe)),
    arg("statesv_dir", config$statesv_dir),
    arg("runs_dir", config$runs_dir),
    arg("resolution", config$resolution),
    arg("horizon", config$horizon),
    arg("start_year", config$start_year),
    if (isTRUE(config$random_weather)) "  random_weather = TRUE",
    arg("weather_block", config$weather_block),
    arg("weather_pool", config$weather_pool),
    if (!isTRUE(config$spinup)) "  spinup = FALSE",
    if (length(config$params)) sprintf("  params = %s", lit(config$params)),
    if (length(config$mgmt)) sprintf("  mgmt = %s", lit(config$mgmt)),
    arg("mgmt_floor", config$mgmt_floor),
    if (length(config$mgmt_max)) sprintf("  mgmt_max = %s", lit(config$mgmt_max)),
    if (length(config$fire)) sprintf("  fire = %s", lit(config$fire)),
    # engine toggles: without these, a run built with an explicit engine override
    # (e.g. suckering=FALSE, predator=sv_predator(...), a non-default dispfac, a
    # custom spinup_from) would replay at the deck defaults -- a different run.
    arg("suckering", config$suckering),
    arg("encroach", config$encroach),
    arg("dispfac", config$dispfac),
    arg("spinup_from", config$spinup_from),
    if (length(config$burden)) sprintf("  burden = %s", lit(config$burden)),
    if (!is.null(config$predator)) sprintf("  predator = %s", lit(config$predator)),
    arg("ledger", config$ledger),
    arg("start_from", config$start_from))
  args <- args[!vapply(args, is.null, logical(1))]
  note <- if (length(config$writers))
    c("# NOTE: this run also applied writers() (e.g. a climate/weather/population",
      "# generator). Those edits are baked into the deck snapshot in config/parm/",
      "# beside this script; re-supply the same writers to sv_config() to",
      "# regenerate them from scratch.", "")
  paste(c(
    "# Auto-generated by SAVANNA sv_run(): the R equivalent to reproduce this run.",
    "# Paths are absolute as run; edit them if you have moved the deck.",
    "library(SAVANNA)", "", note,
    "config <- sv_config(", paste(args, collapse = ",\n"), ")", "",
    sprintf("result <- sv_run(config, tidy = %s)", lit(tidy))),
    collapse = "\n")
}

# Move a finished run from its short working directory into the readable,
# structured archive `<runs_dir>/<run_id>/`. With postprocess (the default for a
# successful run) it is harvested into native/ + tidy/ (+ geotiff/ if asked) +
# config/{parm,statesv,svpaths.dat} + MANIFEST.dcf; otherwise the raw working
# layout (parm/ out/ statesv/) is simply renamed under the readable name so the
# run is still inspectable. Returns the resolved archive paths. The work dir is
# removed afterwards.
.sv_archive_run <- function(work, config, run_id, postprocess = TRUE,
                            geotiffs = FALSE, crs = "EPSG:26912",
                            descale = FALSE, overwrite = FALSE,
                            reproduce = NULL, tidy = TRUE) {
  if (overwrite)                                   # honour the exact readable name
    unlink(file.path(config$runs_dir, run_id), recursive = TRUE, force = TRUE)
  if (postprocess) {
    archive <- savanna_harvest_run(
      out_dir = work$out, scenario = config$scenario, parm_dir = work$parm,
      statesv_dir = work$statesv, gis_dir = config$gis_dir,
      # A-3: the commit of the repo holding the SOURCE deck, not of the cwd
      repo = config$parm_dir, git = work$git, dest_root = config$runs_dir, run_id = run_id,
      crs = crs, descale = descale, geotiff = geotiffs, verbose = FALSE,
      extra = .sv_manifest_extra(config, work))
    log_dst <- file.path(archive, "run.log")
    log_src <- file.path(work$run_dir, "run.log")
    # The model always writes progress to run.log; keep it whenever it has
    # content. NOTE: a non-empty log alone is NOT a crash signal (it carries
    # init chatter on clean runs too) -- completion is judged by
    # .sv_run_verdict() ("Done!" marker + final-month check), not by size.
    if (file.exists(log_src) && file.size(log_src) > 0)
      file.copy(log_src, log_dst, overwrite = TRUE)
    # config/reproduce.R: the GUI passes its exact "equivalent R" text; a console
    # run generates it from the config.
    # thread the caller's actual tidy through: the emitted script used to hard-code
    # tidy = TRUE regardless of what the run actually did
    writeLines(reproduce %||% .sv_reproduce_script(config, tidy = tidy),
               file.path(archive, "config", "reproduce.R"))
    unlink(work$run_dir, recursive = TRUE, force = TRUE)
    list(run_dir = normalizePath(archive), out = file.path(archive, "native"),
         parm = file.path(archive, "config", "parm"),
         statesv = file.path(archive, "config", "statesv"),
         log = log_dst, run_id = basename(archive))
  } else {
    archive <- .sv_unique_dir(file.path(config$runs_dir, run_id))
    dir.create(dirname(archive), recursive = TRUE, showWarnings = FALSE)
    if (!file.rename(work$run_dir, archive)) {       # cross-device fallback
      dir.create(archive, recursive = TRUE, showWarnings = FALSE)
      file.copy(list.files(work$run_dir, full.names = TRUE), archive,
                recursive = TRUE)
      unlink(work$run_dir, recursive = TRUE, force = TRUE)
    }
    list(run_dir = normalizePath(archive), out = file.path(archive, "out"),
         parm = file.path(archive, "parm"), statesv = file.path(archive, "statesv"),
         log = file.path(archive, "run.log"), run_id = basename(archive))
  }
}

#' Run a SAVANNA simulation
#'
#' Materialises an isolated run directory (see [sv_prepare_run()]) and launches
#' the model from it, returning a result with the exit status, paths, and timing.
#' With `tidy = TRUE` the run's outputs are loaded via [sv_load()] and attached.
#'
#' A run with free elk (`ipopfix` 0 for herd 3 or 4) gives a warning that says what
#' not to conclude from it (known flaw KF-27); it is kept as `KnownFlaws` in the
#' run's `MANIFEST.dcf`, or in `KNOWN_FLAWS.txt` beside a run that is not archived.
#' A run whose free herds would start with no animals (`ipopstatesv` 1 or 2 with a
#' saved state that holds no ages for them) is not started.
#'
#' @param config An [sv_config()] object.
#' @param tidy If `TRUE`, load the outputs with [sv_load()] into `$data`.
#' @param timeout Seconds before the run is killed (`Inf` = no limit).
#' @param overwrite Overwrite an existing run directory (default `FALSE`).
#' @param quiet Suppress the progress message.
#' @param postprocess If `TRUE` (default), a successful run is archived into the
#'   structured run folder `<runs_dir>/<scenario>_seed<seed>/` with `native/`
#'   (the raw `.out`/`.img`), `tidy/` (tidy long CSVs), `config/`
#'   (`parm/` + `statesv/` + `svpaths.dat` snapshot + a `reproduce.R` script that
#'   re-runs this exact config), and a `MANIFEST.dcf` provenance record. `FALSE` leaves the raw working layout (`parm/`/`out/`/
#'   `statesv/`) under that folder for manual post-processing later.
#' @param geotiffs If `TRUE`, also build per-variable GeoTIFFs into `geotiff/`
#'   during post-processing (needs the `terra` package). Default `FALSE` -- use
#'   [sv_extract_geotiffs()] to build them on demand from any run folder.
#' @param crs CRS for the GeoTIFFs (default Elk Island `"EPSG:26912"`).
#' @param progress If `TRUE` (default when interactive), show a live spinner with
#'   the elapsed run time (a capture-free indicator -- no percent/ETA, which would
#'   need the model's per-timestep output). Suppressed by `quiet`.
#' @return An `sv_run_result` list: `status`, `elapsed`, `run_dir`, `out_dir`
#'   (the `native/` folder when post-processed), `parm_dir`, `log`, `config`,
#'   and (if `tidy`) `data`.
#' @seealso [sv_run_ensemble()], [sv_spinup()], [sv_extract_geotiffs()]
#' @export
sv_run <- function(config, tidy = FALSE, timeout = Inf, overwrite = FALSE,
                   quiet = FALSE, postprocess = TRUE, geotiffs = FALSE,
                   crs = "EPSG:26912", progress = interactive()) {
  # Execute in a short working dir, then archive under the readable run-id (clean
  # structured layout + isolation; paths stay well inside the CHARACTER*512 buffers).
  work <- sv_prepare_run(config, run_id = .sv_work_id(config$runs_dir),
                         overwrite = TRUE)
  run_id <- .sv_resolved_runid(config, work$parm)   # <scenario>_seed<n>
  if (!quiet && !isTRUE(progress)) message(sprintf("sv_run: %s ...", run_id))
  r <- .sv_exec(work$exe, work$parm,
                file.path(work$run_dir, "run.log"), timeout = timeout,
                progress = isTRUE(progress) && !quiet, label = run_id)
  verdict <- .sv_run_verdict(r$status, file.path(work$run_dir, "run.log"),
                             work$parm, out_dir = work$out)
  paths <- .sv_archive_run(work, config, run_id = run_id,
                           postprocess = postprocess && verdict$ok,
                           geotiffs = geotiffs, crs = crs, overwrite = overwrite,
                           tidy = tidy)
  if (!quiet) {
    message(sprintf("  exit %d in %.0fs -> %s", r$status, r$elapsed, paths$run_dir))
    if (!verdict$ok) message("  *** RUN FAILED: ", verdict$reason, " ***")
  }
  result <- structure(list(
    status = r$status, elapsed = r$elapsed, run_dir = paths$run_dir,
    out_dir = paths$out, parm_dir = paths$parm, log = paths$log, config = config,
    verdict = verdict, posture = config$posture),
    class = "sv_run_result")
  if (tidy && verdict$ok)
    result$data <- sv_load(paths$out, scenario = config$scenario,
                           simcon_path = file.path(paths$parm, "simcon.prm"))
  result
}

# D-187 (v7 W0 0.2): a bare `stop` in the Fortran exits 0, so the exit code
# alone cannot certify that a run completed. The model prints "Done!" only
# when it reaches the end of the requested horizon, and its monthly
# "+ <mnth> <year>" progress lines give the last simulated month. A run is
# COMPLETE only if the exit code is 0 AND the log carries "Done!" AND the
# progress lines reach the requested final month (`nmnths` months counted
# from month `mstrt` of year `nystrt`). Everything else is an
# abort: do not post-process, tidy, or manifest it as a finished run.
# A-5: since then every fatal stop exits 1, but executables built before A-5
# still exit 0, so the "Done!" check stays. A-5 also fails a finished run
# whose `out_dir` holds an overflowed (asterisk) field in a file the tidy
# loader reads (.sv_overflow_check(); one in a prose report only warns, unless
# `warn = FALSE`). Without `out_dir` the outputs are not judged.
.sv_run_verdict <- function(status, log_path, parm_dir, out_dir = NULL, warn = TRUE) {
  fail <- function(reason) list(ok = FALSE, reason = reason)
  txt  <- if (file.exists(log_path)) readLines(log_path, warn = FALSE) else character()
  done <- any(trimws(txt) == "Done!")
  # a non-zero exit fails; say also whether the log reached "Done!", which
  # tells an abort (no marker) from a failure after the last month
  if (status != 0L)
    return(fail(if (done)
      sprintf(paste0("non-zero exit %d although run.log has the 'Done!' marker ",
                     "(the run reached its last month and failed afterwards)"), status)
    else
      sprintf(paste0("non-zero exit %d; run.log has no 'Done!' marker ",
                     "(the model stopped before the end of the run)"), status)))
  if (! done)
    return(fail(.sv_no_done_reason))
  simcon <- sv_read_parm(file.path(parm_dir, "simcon.prm"))
  nm <- as.integer(sv_get_parm(simcon, "nmnths"))
  ny <- as.integer(sv_get_parm(simcon, "nystrt"))
  prog <- grep("^\\+\\s*[0-9]+\\s+[0-9]{4}", txt, value = TRUE)
  last <- utils::tail(prog, 1)
  if (!length(last)) return(fail("run.log carries no monthly progress lines"))
  f <- as.integer(strsplit(trimws(sub("^\\+", "", last)), "[[:space:]]+")[[1]])
  # S88: the run starts in month `mstrt` of `nystrt`, not always in January
  # (a start month given through `params` used to fail every finished run)
  ms <- as.integer(sv_get_parm(simcon, "mstrt") %||% 1L)
  last  <- ms - 1L + nm - 1L          # months after January of the start year
  exp_m <- last %% 12L + 1L
  exp_y <- ny + last %/% 12L
  if (f[1] != exp_m || f[2] != exp_y)
    return(fail(sprintf("run stopped early: last simulated month %d/%d, expected %d/%d",
                        f[2], f[1], exp_y, exp_m)))
  # A-5: a finished run with an unreadable output field is not a clean run
  .sv_overflow_check(out_dir, warn = warn)
}

# The verdict's reason for a log without "Done!". True of every executable:
# a fatal stop exits 1 since A-5, but one built before A-5 exits 0 (D-187).
.sv_no_done_reason <- paste0(
  "run.log has no 'Done!' marker -- the model stopped before the end of the run ",
  "(an executable built before A-5 exits 0 even then, so the exit status alone ",
  "does not show it; see D-187)")

#' @export
print.sv_run_result <- function(x, ...) {
  cat(sprintf("<sv_run_result> %s  exit=%d  %.0fs\n",
              basename(x$run_dir), x$status, x$elapsed))
  # W0 0.12 (v7): lead with the pinning posture -- a pinned herd's population is
  # a replayed fixed input, and a reader must know that before any number.
  # Read from the deck that ran: a writer may have changed what the configuration said (I-7)
  parm <- Filter(dir.exists, file.path(x$run_dir, c("config/parm", "parm")))
  ran  <- if (length(parm)) tryCatch(.sv_deck_ipopfix(parm[1]), error = function(e) integer())
  said <- if (length(ran)) .sv_pin_posture(ran)$label else x$posture$label
  if (!is.null(said)) cat(sprintf("  posture: %s\n", said))
  if (!is.null(x$verdict) && !x$verdict$ok)
    cat(sprintf("  *** RUN FAILED: %s ***\n", x$verdict$reason))
  # I-7: and what must not be read from it, in words
  .sv_cat_limits(tryCatch(.sv_app_run_facts(x$run_dir)$limits, error = function(e) NULL))
  cat(sprintf("  out: %s\n", x$out_dir))
  if (!is.null(x$data)) cat(sprintf("  data: %d tidy rows\n", nrow(x$data)))
  invisible(x)
}

#' Run a spin-up (state-dump) simulation
#'
#' A convenience wrapper that runs with `istatesv=1` so the model dumps its
#' end-of-run state. SAVANNA writes the dump to the output directory, so the
#' result's `out_dir` (containing `statesvout.bin`/`.hdr`) is what you pass as
#' `spinup_from` to a later [sv_run()] / [sv_config()].
#'
#' The state is written in format 2: the header states the format, the month
#' the state belongs to, the run that wrote it and a content checksum, so the
#' `.bin` and `.hdr` must be kept together, and the model stops on a pair that
#' was edited or truncated. A format-1 state (written before format 2) is still
#' read, and the pools that a format-1 file does not hold start from their
#' initial values. The state also holds the herds' expected body mass and
#' forage per herd and cell, restored only with the herd state (`ipopstatesv` 1, and the
#' file's herd count equal to the run's); with `ipopstatesv` 0, the deck's setting, they are skipped. The manifest of a run that starts from a state records the
#' state's format and stamp (`StatesvFormat`, `StatesvStamp`). The header also
#' records the maps the state was made on, how the run that made it started and
#' the state that run started from, and `StatesvStamp` carries the file name of
#' the vegetation map.
#'
#' @param config An [sv_config()] object (its `spinup`/`istatesv` is overridden).
#' @param ... Passed to [sv_run()].
#' @return An `sv_run_result`; `out_dir` holds the dumped state
#'   (`statesvout.bin`/`.hdr`).
#' @export
sv_spinup <- function(config, ...) {
  config$params[["simcon.prm"]] <-
    utils::modifyList(config$params[["simcon.prm"]] %||% list(),
                      list(istatesv = 1L))
  config$spinup <- FALSE                 # don't require an input state to dump one
  # A spin-up's product is the dumped state, not analysis outputs -- keep the raw
  # layout (no tidy/geotiff archive) so out_dir holds statesvout.bin/.hdr.
  sv_run(config, postprocess = FALSE, ...)
}


#' Post-process a hand-run model output into a structured run folder
#'
#' Packages a run you launched **by hand** (e.g. via the bundle's `1_RUN_MODEL.bat`,
#' which writes to `out/`) into the same structured folder [sv_run()] produces:
#' `native/` (the raw `.out`/`.img`), `tidy/` (tidy long CSVs), `config/`
#' (`parm/` + `statesv/` + `svpaths.dat` snapshot), and a `MANIFEST.dcf`. This is
#' what the bundle's `2_POSTPROCESS.bat` calls, so manual-run users can tidy outputs
#' without writing R. GeoTIFFs are opt-in (as for `sv_run()`).
#'
#' The defaults match a flat distribution bundle run from its own root.
#'
#' **Completion check.** A run is packaged only if it finished: its `run.log`
#' must carry the model's `Done!` line and its last monthly progress line must
#' be the final month requested in `simcon.prm` (the same rule [sv_run()]
#' applies; a bare Fortran `stop` exits 0, so a finished-looking `out/` folder
#' proves nothing). The bundle's `1_RUN_MODEL.bat` writes `run.log` beside
#' `out/`, where this function looks, and appends a `MODEL EXIT CODE: <n>` line;
#' a non-zero code is refused. (A log without that line is accepted on its
#' other checks, and the manifest records "exit code not recorded".) An aborted
#' run is refused with an error naming the reason, always.
#'
#' What cannot be known is not the same as complete. With no `run.log` nothing
#' can be checked; with no `simcon.prm` the final month cannot be checked. Both
#' stop by default. `unverified = TRUE` packages such a run anyway, with a
#' warning naming what was not checked, and records `Completion: NOT VERIFIED
#' ...` in the run's `MANIFEST.dcf`. It never waives a check that could be made:
#' a log without `Done!` is refused even then.
#'
#' @param out_dir Folder holding the model's `.out`/`.img` outputs (default
#'   `"out"`).
#' @param scenario Scenario label for the archive and the tidy `scenario` column
#'   (default `"manual"`).
#' @param parm_dir Deck folder to snapshot and read `simcon.prm` from (default
#'   `"parm"`).
#' @param statesv_dir Spin-up state folder to snapshot into `config/statesv/`
#'   (default `"statesv"`; skipped if absent).
#' @param dest_root Parent directory for the run folder (default `"runs"`).
#' @param geotiffs If `TRUE`, also build per-variable GeoTIFFs (needs `terra`;
#'   default `FALSE` -- use [sv_extract_geotiffs()] later).
#' @param crs CRS for the GeoTIFFs (default Elk Island `"EPSG:26912"`).
#' @param log The model's console log for this run (default `run.log` in the
#'   folder that holds `out_dir`, i.e. the bundle root).
#' @param unverified If `TRUE`, package a run whose completion cannot be fully
#'   checked (no `run.log`, or no `simcon.prm` to check the final month against),
#'   with a warning and a `Completion: NOT VERIFIED` manifest entry saying what
#'   was not checked. Default `FALSE`: stop. It never lets through a run whose
#'   log shows it aborted (no `Done!`, a non-zero exit code, or an early stop).
#' @return The created run-directory path, invisibly.
#' @seealso [sv_run()], [sv_extract_geotiffs()]
#' @export
sv_postprocess_run <- function(out_dir = "out", scenario = "manual",
                               parm_dir = "parm", statesv_dir = "statesv",
                               dest_root = "runs", geotiffs = FALSE,
                               crs = "EPSG:26912",
                               log = file.path(dirname(out_dir), "run.log"),
                               unverified = FALSE) {
  # refuse an aborted run before anything is written
  completion <- .sv_handrun_completion(log, parm_dir, unverified = unverified,
                                       out_dir = out_dir)
  if (!is.null(statesv_dir) && !dir.exists(statesv_dir)) statesv_dir <- NULL
  savanna_harvest_run(out_dir = out_dir, scenario = scenario, parm_dir = parm_dir,
                      statesv_dir = statesv_dir, dest_root = dest_root,
                      crs = crs, geotiff = geotiffs, verbose = TRUE,
                      extra = list(Completion = completion))
}

# A-2: the D-187 completion rule for a run launched OUTSIDE sv_run() (a hand-run
# bundle, or the harvest_run.R CLI). Every check that CAN be made is made, and
# a failed check always stops, whatever `unverified` says:
#   - exit code: 1_RUN_MODEL.bat appends "MODEL EXIT CODE: <n>" to run.log; a
#     non-zero code stops. Absent (an older bundle, a log made another way), it
#     is recorded as "exit code not recorded".
#   - "Done!": whenever a log exists, its absence stops.
#   - final month: needs simcon.prm (nystrt + nmnths); a run that stopped early
#     stops.
# `unverified = TRUE` waives only what cannot be known: no log at all (nothing
# can be checked), or no simcon.prm (the final month cannot be checked). It
# warns, naming what was not checked. Returns the manifest's Completion text,
# which says exactly what was and was not checked.
.sv_handrun_completion <- function(log, parm_dir, unverified = FALSE, out_dir = NULL) {
  # A-5: an unreadable output field can always be checked, so it is never
  # waived; checked first, as it needs neither the log nor the deck
  ov <- .sv_overflow_check(out_dir)
  if (! ov$ok)
    stop("refusing to post-process: ", ov$reason, call. = FALSE)

  waive <- function(reason, unchecked) {
    if (!isTRUE(unverified))
      stop("refusing to post-process: ", reason, " -- completion cannot be verified. ",
           "A missing log or deck is not proof the run finished. Re-run the model ",
           "with 1_RUN_MODEL.bat (which writes run.log), or pass unverified = TRUE ",
           "(harvest_run.R: --unverified) to package it anyway.", call. = FALSE)
    warning("post-processing a run whose completion was NOT verified: ", reason,
            "; not checked: ", unchecked, call. = FALSE)
  }

  # nothing at all can be checked without the log
  if (!file.exists(log)) {
    reason <- sprintf("no run.log at '%s'", log)
    waive(reason, "exit code, Done!, final month")
    return(sprintf("NOT VERIFIED: %s -- completion cannot be verified (not checked: exit code, Done!, final month)",
                   reason))
  }
  txt <- readLines(log, warn = FALSE)
  refuse <- function(why)
    stop("refusing to post-process an incomplete run: ", why, " (log: '", log, "')",
         call. = FALSE)

  # exit code, when the launcher recorded it
  ex <- regmatches(txt, regexec("^\\s*MODEL EXIT CODE:\\s*(-?[0-9]+)\\s*$", txt))
  ex <- ex[lengths(ex) == 2L]
  exit <- if (length(ex)) as.integer(ex[[length(ex)]][2]) else NA_integer_
  if (!is.na(exit) && exit != 0L) refuse(sprintf("the model exited with code %d", exit))
  exit_txt <- if (is.na(exit)) "exit code not recorded" else sprintf("exit code %d", exit)

  # "Done!" is checkable whenever there is a log -- never waived
  if (!any(trimws(txt) == "Done!"))
    refuse(.sv_no_done_reason)

  # the final month needs the deck's horizon
  simcon <- if (is.null(parm_dir)) "" else file.path(parm_dir, "simcon.prm")
  if (!file.exists(simcon)) {
    reason <- sprintf("no simcon.prm in '%s'", parm_dir %||% "(none)")
    waive(reason, "final month")
    return(sprintf("NOT VERIFIED: Done! found, %s; final month not checked (%s)",
                   exit_txt, reason))
  }
  v <- .sv_run_verdict(if (is.na(exit)) 0L else exit, log, parm_dir)
  if (!v$ok) refuse(v$reason)
  sprintf("verified: Done! + final month in run.log; %s", exit_txt)
}


# ---- ensembles --------------------------------------------------------------

# Materialise a list of configs and run them in a throttled process pool (up to
# `workers` model processes concurrently). Returns one result list per config:
# run_id, status, elapsed, run_dir, out_dir, parm, verdict (the D-187 completion
# verdict, list(ok, reason), as sv_run() returns it; a member is archived as a
# finished run only when verdict$ok). The shared engine behind every
# multi-run entry point (ensembles, scenario sweeps, calibration/sensitivity).
#
# With `postprocess = TRUE` each run gets the same structured archive as sv_run()
# (native/ + tidy/ + config/ + MANIFEST.dcf, executed in a short work dir then
# moved under the readable run-id; GeoTIFFs opt-in via `geotiffs`) -- this is what
# the user-facing run variants (sv_run_ensemble/sv_run_scenarios) pass. Calibration
# /sensitivity leave it FALSE: they want only the metric, not hundreds of archives.
# Default size of the run pool. `parallel::detectCores()` counts LOGICAL processors
# (hyperthreads), so the old `detectCores() - 1` default put 7 model processes on a
# 4-physical-core box -- ~1.75x oversubscription. The model is CPU-bound scalar FP
# code and hyperthread siblings share the FP units, so the extra processes buy almost
# no throughput and slow every run in the pool (notes/24 item 14; notes/52 Option D).
# Default to PHYSICAL cores instead.
#
# `detectCores(logical = FALSE)` returns NA on some platforms; fall back to half the
# logical count (the usual SMT ratio), then to 1.
#
# 100 m runs get one fewer worker: each holds ~0.5 GB and writes ~20 MB of image
# output per run, so this leaves headroom for the OS, the disk, and the archiving/
# tidy step. NB memory is not the binding constraint at this pool size (4 x ~0.5 GB
# on a 16 GB box) -- CPU and disk are; the cap is for I/O headroom, not RAM.
.sv_default_workers <- function(n, resolution = NULL) {
  phys <- suppressWarnings(parallel::detectCores(logical = FALSE))
  if (!isTRUE(is.finite(phys)) || phys < 1L) {
    lg   <- suppressWarnings(parallel::detectCores())
    phys <- if (isTRUE(is.finite(lg))) max(1L, lg %/% 2L) else 1L
  }
  cap <- if (isTRUE(as.integer(resolution %||% 0L) == 100L)) max(1L, phys - 1L) else phys
  max(1L, min(n, as.integer(cap)))
}

.sv_run_many <- function(configs, workers = NULL, quiet = FALSE, overwrite = TRUE,
                         postprocess = FALSE, geotiffs = FALSE,
                         progress = FALSE, paths = NULL, run_ids = NULL) {
  n <- length(configs)
  # Resolution drives the cap; a mixed-resolution pool takes the heavier (100 m) rule.
  res <- unique(unlist(lapply(configs, function(c) c$resolution %||% NA_integer_)))
  workers <- workers %||%
    .sv_default_workers(n, if (any(res == 100L, na.rm = TRUE)) 100L else NULL)
  # A-10: the arm runner names each archive after its arm
  run_ids <- run_ids %||%
    vapply(configs, function(c) .sv_runid(c$scenario, c$seed), character(1))
  # postprocess => execute in short work dirs (then archive); else the readable
  # run-id dir as before. A-10: the arm runner stages each deck itself (to
  # check it before launch) and passes the sv_prepare_run() paths here.
  paths <- paths %||% .sv_flaw_warnings(lapply(seq_len(n), function(i) sv_prepare_run(
    configs[[i]],
    run_id = if (postprocess) .sv_work_id(configs[[i]]$runs_dir) else NULL,
    overwrite = if (postprocess) TRUE else overwrite)))
  status <- rep(NA_integer_, n); elapsed <- rep(NA_real_, n)
  final <- vector("list", n); verdict <- vector("list", n)
  procs <- vector("list", n); started <- rep(NA_real_, n)
  pending <- seq_len(n); active <- integer(0)
  # Capture-free indicator: finished-run count + elapsed (no model-stdout read).
  show_pb <- isTRUE(progress) && !quiet
  if (show_pb)
    cli::cli_progress_bar(
      sprintf("%d runs", n), total = n,
      format = "{cli::pb_spin} {cli::pb_name}: {cli::pb_current}/{cli::pb_total} done -- {cli::pb_elapsed} elapsed",
      clear = FALSE)
  repeat {
    while (length(active) < workers && length(pending)) {
      i <- pending[1L]; pending <- pending[-1L]
      procs[[i]] <- processx::process$new(
        paths[[i]]$exe, wd = paths[[i]]$parm,
        stdout = file.path(paths[[i]]$run_dir, "run.log"), stderr = "2>&1")
      started[i] <- proc.time()[["elapsed"]]; active <- c(active, i)
      if (!quiet && !show_pb) message(sprintf("  [start] %s", run_ids[i]))
    }
    if (!length(active)) break
    Sys.sleep(0.5)
    if (show_pb) try(cli::cli_progress_update(set = sum(!is.na(status))), silent = TRUE)
    for (i in active) if (!procs[[i]]$is_alive()) {
      status[i] <- procs[[i]]$get_exit_status()
      elapsed[i] <- proc.time()[["elapsed"]] - started[i]
      active <- setdiff(active, i)
      # A-2: the same D-187 completion rule as sv_run(), judged in the work dir
      # BEFORE archiving moves run.log. Exit 0 alone is not completion.
      verdict[[i]] <- .sv_run_verdict(status[i],
                                      file.path(paths[[i]]$run_dir, "run.log"),
                                      paths[[i]]$parm, out_dir = paths[[i]]$out)
      final[[i]] <- if (postprocess)
        # .sv_run_many does not tidy (callers load afterwards), so emit tidy = FALSE
        # rather than the old hard-coded TRUE
        .sv_archive_run(paths[[i]], configs[[i]], run_id = run_ids[i],
                        postprocess = verdict[[i]]$ok, geotiffs = geotiffs,
                        overwrite = overwrite, tidy = FALSE)
      else paths[[i]]
      if (!quiet && !show_pb) message(sprintf("  [exit %d] %s (%.0fs)%s", status[i],
                                  run_ids[i], elapsed[i],
                                  if (verdict[[i]]$ok) ""
                                  else paste0(" *** RUN FAILED: ", verdict[[i]]$reason)))
    }
  }
  if (show_pb) {
    try(cli::cli_progress_update(set = n), silent = TRUE)
    try(cli::cli_progress_done(), silent = TRUE)
  }
  lapply(seq_len(n), function(i) list(
    run_id = run_ids[i], status = status[i], elapsed = elapsed[i],
    run_dir = final[[i]]$run_dir, out_dir = final[[i]]$out, parm = final[[i]]$parm,
    verdict = verdict[[i]]))
}

# Load the tidy outputs of a .sv_run_many result (NULL if the run failed).
.sv_load_result <- function(r, scenario, seed = NA_integer_) {
  if (r$status != 0L) return(NULL)
  # the pool's own verdict, judged before archiving, when it has one
  if (! is.null(r$verdict) && ! isTRUE(r$verdict$ok)) return(NULL)
  # same D-187 completion gate as sv_run(): exit 0 alone proves nothing; the
  # A-5 output check again, silently (the pool already warned once)
  v <- .sv_run_verdict(r$status, file.path(r$run_dir, "run.log"), r$parm,
                       out_dir = r$out_dir, warn = FALSE)
  if (!v$ok) return(NULL)
  sv_load(r$out_dir, scenario = scenario, seed = seed,
          simcon_path = file.path(r$parm, "simcon.prm"))
}

#' Run a multi-seed ensemble in parallel
#'
#' Runs one configuration across a set of random-weather replicate `seeds`, each
#' in its own isolated run directory, launching up to `workers` model processes
#' at once. Pass the **same** `seeds` to several scenarios so each scenario sees
#' the same weather draws (paired comparison).
#'
#' @param config An [sv_config()] object (its `seed` is replaced per replicate).
#' @param seeds Integer vector of seeds.
#' @param workers Max concurrent model processes. The default is the number of
#'   **physical** cores (one fewer at 100 m, whose runs are heavier), which avoids
#'   oversubscribing this CPU-bound model across hyperthreads.
#' @param tidy If `TRUE`, load each run with [sv_load()] and return the
#'   row-bound tibble as the `data` attribute.
#' @param overwrite Overwrite existing run directories.
#' @param quiet Suppress per-run progress messages.
#' @param geotiffs If `TRUE`, also build per-variable GeoTIFFs for each run
#'   (needs `terra`; default `FALSE` -- use [sv_extract_geotiffs()] later).
#' @param progress If `TRUE` (default when interactive), show a spinner with the
#'   count of finished runs and elapsed time (capture-free). Suppressed by `quiet`.
#' @return A tibble (one row per seed): `seed`, `run_id`, `status` (the model's
#'   exit code), `complete` (`TRUE` only if the run passed the same completion
#'   check as [sv_run()]: exit 0, a `Done!` line in `run.log`, and the final
#'   requested month reached), `reason` (why an incomplete run failed; `""` when
#'   complete), `elapsed`, `run_dir`, `out_dir` (each complete run's `native/`
#'   folder). A bare Fortran `stop` exits 0, so `status == 0` alone does not mean
#'   the run finished: read `complete`. If `tidy`, the combined long table of the
#'   complete runs is attached as `attr(, "data")`. Each complete run is
#'   post-processed into the same structured folder as [sv_run()]; an incomplete
#'   run keeps the raw layout.
#' @seealso [sv_run()], [sv_run_scenarios()], [sv_extract_geotiffs()]
#' @export
sv_run_ensemble <- function(config, seeds, workers = NULL, tidy = FALSE,
                            overwrite = FALSE, quiet = FALSE, geotiffs = FALSE,
                            progress = interactive()) {
  stopifnot(inherits(config, "sv_config"), length(seeds) >= 1L)
  .sv_check_seed(seeds)
  configs <- lapply(seeds, function(s) { cfg <- config; cfg$seed <- s; cfg })
  r <- .sv_run_many(configs, workers = workers, quiet = quiet,
                    overwrite = overwrite, postprocess = TRUE, geotiffs = geotiffs,
                    progress = progress)
  res <- tibble::tibble(
    seed     = seeds,
    run_id   = vapply(r, `[[`, character(1), "run_id"),
    status   = vapply(r, `[[`, integer(1),   "status"),
    # A-2: exit status alone cannot tell an aborted member from a finished one
    # (a bare Fortran `stop` exits 0); report the D-187 verdict beside it
    complete = vapply(r, function(x) isTRUE(x$verdict$ok), logical(1)),
    reason   = vapply(r, function(x) x$verdict$reason %||% "no verdict", character(1)),
    elapsed  = vapply(r, `[[`, numeric(1),   "elapsed"),
    run_dir  = vapply(r, `[[`, character(1), "run_dir"),
    out_dir  = vapply(r, `[[`, character(1), "out_dir"))
  if (tidy)
    attr(res, "data") <- purrr::list_rbind(lapply(seq_along(r), function(i)
      .sv_load_result(r[[i]], config$scenario, seeds[i])))
  res
}
