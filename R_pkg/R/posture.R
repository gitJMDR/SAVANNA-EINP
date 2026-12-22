# =============================================================================
# posture.R  --  A-4 (v7 meta plan, package A1 step 6): the EFFECTIVE posture
# of a run, read from the staged deck the model will read.
#
#   sv_posture()  the switches that decide what kind of experiment a run is
#   sv_presets()  what each sv_config() preset sets, and what it leaves alone
#
# "Posture" is the set of switches that decide what kind of experiment a run
# is: which herds are free (ipopfix = 0) and which are fixed to the population
# file (ipopfix = 1), recorded or random weather, parasite burden, predators,
# management removals, fire, encroachment, suckering, resolution, seed, start
# and length, and the start state. A config says what was ASKED for; only the
# staged deck says what the model will READ, after every sv_prepare_run() step
# (engine decks 7b-7d and user writers included). So sv_posture() reads files.
# Base R for deck I/O.
# =============================================================================

# Find the parameter folder of a staged deck, an archived run, or a result.
.sv_posture_dir <- function(x) {
  if (inherits(x, "sv_run_result")) x <- x$parm_dir
  if (is.list(x) && !is.null(x$parm)) x <- x$parm          # sv_prepare_run() paths
  stopifnot("give a staged parameter folder, a run folder or an sv_run() result" =
              is.character(x) && length(x) == 1L)
  for (d in c(x, file.path(x, "config", "parm"), file.path(x, "parm")))
    if (file.exists(file.path(d, "simcon.prm"))) return(normalizePath(d, winslash = "/"))
  stop("no simcon.prm in ", x, " (nor in its config/parm/ or parm/)", call. = FALSE)
}

# One namelist value as integer, NA when the key (or the file) is absent.
# Absent is "unknown", not "off": the Fortran default is not read here.
.sv_posture_int <- function(parm, key) {
  v <- if (is.null(parm)) NULL else sv_get_parm(parm, key)
  if (is.null(v)) NA_integer_ else suppressWarnings(as.integer(v))
}

# The resolution of a staged deck: the variant file mapprm.prm is a byte copy of.
.sv_posture_resolution <- function(parm_dir) {
  live <- file.path(parm_dir, "mapprm.prm")
  if (!file.exists(live)) return(NA_integer_)
  md5 <- unname(tools::md5sum(live))
  for (r in c(100L, 500L)) {
    v <- file.path(parm_dir, sprintf("mapprm%d.prm", r))
    if (file.exists(v) && identical(unname(tools::md5sum(v)), md5)) return(r)
  }
  NA_integer_
}

#' Read the effective posture of a run from its staged deck
#'
#' Reads the switches that decide what kind of experiment a run is from the
#' parameter files the model will actually read, so the answer includes every
#' step of [sv_prepare_run()] (the fire, burden and predator decks, and any
#' `writers`), not only what the [sv_config()] asked for.
#'
#' Random weather is judged against the run's own start and length. The model
#' switches it on when the simulation reaches year `nyranwth`, month `nmranwth`
#' (`Init.f:258` at the first month, `Mainprog.f:518` later), so it is on when
#' that month falls inside the run, and on "from the first month" when it is the
#' run's start month. "On" says when the generator starts, not what it draws:
#' it draws whole years from the run's start year to the weather file's last
#' year, the draws set by the seed (see `random_weather` in [sv_config()] and
#' `notes/136`). It draws each year independently, so it does not reproduce
#' multi-year droughts or wet spells; to keep runs of consecutive recorded
#' years, use `weather_block = n` in [sv_config()] (block-resampled recorded
#' weather), or [sv_climate_scenarios()] (`block = n`) for climate-change
#' ensembles.
#'
#' The weather mode (`weather`) is one of: `"file"` (the model's random
#' weather is off and the run reads the file `wthfile` names, `weather_file`,
#' in its order, with no block record beside it); `"random"` (the model's
#' random weather, starting inside the run); `"block"` (block-resampled
#' recorded weather staged by `weather_block`, read from the sidecar
#' `weather_block.txt` beside the generated `weather_block.dat`); or
#' `"inconsistent"` when the deck and its block record disagree: a sidecar
#' whose generated file is missing, changed since staging, or not the file
#' `wthfile` names; the model's random weather also on; a sidecar that does not
#' cover exactly the run's calendar years from its pool; or `wthfile` naming
#' the reserved `weather_block.dat` with no sidecar. An inconsistent deck is
#' reported with its reasons in `weather_problem`, never guessed at.
#'
#' Why `"file"` and not "recorded": a staged deck is a copy, and any `writers`
#' function or `params` override can add a weather file or overwrite one, so
#' nothing in the staged deck shows whether the file it names is the deck's
#' shipped record or a generated one (for example a [sv_climate_scenarios()]
#' member's `weather_future.dat`). The deck says only which file the model
#' reads; the printed line names it and says so.
#'
#' A key missing from the deck reads `NA`
#' (unknown), never "off", except a key whose Fortran default is known
#' (`ifiremgmt`, set to 0 at `Init.f:70` before the namelist is read), which
#' reads as that default and is listed in `defaults_used`.
#'
#' @param x A staged parameter folder (the `parm` of [sv_prepare_run()]), an
#'   archived run folder (its `config/parm/` is read), or an [sv_run()] result.
#' @return An `sv_posture` list:
#'   \describe{
#'     \item{`parm_dir`}{the folder read.}
#'     \item{`herds`}{a tibble: `herd`, `name`, `ipopfix` (0 free, 1 fixed to
#'       the population file), `state` (`"free"`/`"fixed"`), `burden_entries`
#'       (rows for that herd in `burden.prm`; they act only when `iburden = 1`
#'       and the herd is free).}
#'     \item{`random_weather`}{`TRUE` if random weather starts inside the run.}
#'     \item{`random_weather_from_first_month`}{`TRUE` if it starts in the
#'       run's first month.}
#'     \item{`nyranwth`, `nmranwth`}{the year and month it would start.}
#'     \item{`weather`}{the weather mode: `"file"`, `"random"`, `"block"`
#'       or `"inconsistent"` (`NA` if it cannot be read).}
#'     \item{`weather_file`}{the file `wthfile` names in the staged deck.}
#'     \item{`weather_block`, `weather_pool`, `weather_pool_rule`,
#'       `weather_seed`, `weather_years_drawn`, `weather_draws`,
#'       `weather_source`}{for block weather (from the sidecar): the block
#'       length, the pool's years, `"default"` or `"given"`, the seed the
#'       draws used, how many years were drawn, a tibble `year` / `draw_year`
#'       (the recorded year each simulated year reads), and the source
#'       weather file. `NA`, empty or `NULL` without a sidecar.}
#'     \item{`weather_problem`}{why a deck is `"inconsistent"`; empty
#'       otherwise.}
#'     \item{`iburden`, `burden_herds`}{the parasite-burden engine flag and the
#'       herds with entries in `burden.prm`.}
#'     \item{`ipredmodl`}{wolf and black-bear predator engine.}
#'     \item{`imgmt`, `mgmtfile`, `icull`}{management-action engine, its action
#'       file, and the legacy per-herd cull flags (all in `CULL.PRM`).}
#'     \item{`ifiref`, `ifiremgmt`}{fire on, and the prescribed-fire action
#'       engine (0 when absent: the model's default).}
#'     \item{`defaults_used`}{the keys absent from the deck that read as the
#'       model's known default.}
#'     \item{`iencroach`, `isuckmodl`}{aspen encroachment and fire suckering.}
#'     \item{`resolution`}{100 or 500 (the variant `mapprm.prm` copies), else
#'       `NA`.}
#'     \item{`seed`, `start_year`, `start_month`, `months`, `istatesv`}{`iseed`,
#'       `nystrt`, `mstrt`, `nmnths` and the start-state flag (2 = warm start
#'       from the saved state, 0 = cold start).}
#'   }
#' @seealso [sv_config()], [sv_presets()], [sv_carrying_capacity()]
#' @export
sv_posture <- function(x) {
  parm_dir <- .sv_posture_dir(x)
  sc   <- sv_read_parm(file.path(parm_dir, "simcon.prm"))
  cull <- if (file.exists(file.path(parm_dir, "CULL.PRM")))
            sv_read_parm(file.path(parm_dir, "CULL.PRM")) else NULL
  gi <- function(p, k) .sv_posture_int(p, k)

  # herds: ipopfix and burden entries, in the fixed herd order
  ip   <- suppressWarnings(as.integer(sv_get_parm(sc, "ipopfix") %||% integer()))
  hd   <- sv_herds()
  n    <- length(ip)
  bf   <- file.path(parm_dir, "burden.prm")
  bdf  <- if (file.exists(bf)) tryCatch(sv_read_burden(bf), error = function(e) NULL) else NULL
  b_n  <- vapply(seq_len(n), function(i)
            if (is.null(bdf)) 0L else sum(bdf$herd == i), integer(1))
  herds <- tibble::tibble(
    herd           = seq_len(n),
    name           = hd$name[seq_len(n)],
    ipopfix        = ip,
    state          = ifelse(ip == 0L, "free", ifelse(ip == 1L, "fixed", NA_character_)),
    burden_entries = b_n)

  # random weather, judged against the run's own months
  ny <- gi(sc, "nystrt"); ms <- gi(sc, "mstrt"); nm <- gi(sc, "nmnths")
  ry <- gi(sc, "nyranwth"); rmon <- gi(sc, "nmranwth")
  k  <- (ry - ny) * 12L + (rmon - ms)        # months from the start; NA if unknown
  rw <- if (is.na(k) || is.na(nm)) NA else k >= 0L && k < nm

  # keys absent from the deck whose Fortran default is known (set before the
  # namelist read): ifiremgmt = 0 at Init.f:70. Anything else absent stays NA.
  model_defaults <- c(ifiremgmt = 0L)
  defaults_used <- names(model_defaults)[vapply(names(model_defaults), function(k)
    is.null(sv_get_parm(sc, k)), logical(1))]
  gd <- function(k) if (k %in% defaults_used) model_defaults[[k]] else gi(sc, k)

  mf <- if (is.null(cull)) NULL else sv_get_parm(cull, "mgmtfile")
  icull <- if (is.null(cull)) NULL else sv_get_parm(cull, "icull")

  # A-BLK: which weather the run reads: recorded, the model's random weather,
  # or block-resampled recorded weather (the sidecar), or an inconsistent deck
  wx <- .sv_posture_weather(parm_dir, sc, rw, ny, ms, nm)

  structure(c(list(
    parm_dir   = parm_dir,
    herds      = herds,
    random_weather = rw,
    random_weather_from_first_month = if (is.na(k)) NA else k == 0L,
    nyranwth   = ry,
    nmranwth   = rmon),
    wx,
    list(
    iburden    = gi(sc, "iburden"),
    burden_herds = herds$name[herds$burden_entries > 0L],
    ipredmodl  = gi(sc, "ipredmodl"),
    imgmt      = gi(cull, "imgmt"),
    mgmtfile   = if (is.null(mf)) NA_character_ else as.character(mf[1]),
    icull      = if (is.null(icull)) NA_integer_ else suppressWarnings(as.integer(icull)),
    ifiref     = gi(sc, "ifiref"),
    ifiremgmt  = gd("ifiremgmt"),
    iencroach  = gi(sc, "iencroach"),
    isuckmodl  = gi(sc, "isuckmodl"),
    resolution = .sv_posture_resolution(parm_dir),
    seed       = gi(sc, "iseed"),
    start_year = ny,
    start_month = ms,
    months     = nm,
    istatesv   = gi(sc, "istatesv"),
    defaults_used = defaults_used
  )), class = "sv_posture")
}

# A-BLK: the weather a staged deck runs on. Without a sidecar it is the
# model's random weather or the recorded file, as `rw` says. With one it is
# block-resampled weather only if the deck agrees with the sidecar: wthfile
# names the generated file, the file is unchanged since staging, the model's
# random weather is off, and the sidecar covers exactly the run's calendar
# years from its pool. Anything else is "inconsistent", with the reasons.
.sv_posture_weather <- function(parm_dir, sc, rw, ny, ms, nm) {
  wth <- trimws(as.character(sv_get_parm(sc, "wthfile")[1] %||% NA_character_))
  # review round: without a sidecar the deck cannot show whether its weather
  # file is a recorded record or a generated one, so it is named, not judged
  out <- list(weather = if (is.na(rw)) NA_character_ else if (rw) "random" else "file",
              weather_file = wth,
              weather_block = NA_integer_, weather_pool = integer(),
              weather_pool_rule = NA_character_, weather_seed = NA_integer_,
              weather_years_drawn = NA_integer_, weather_draws = NULL,
              weather_source = NA_character_, weather_problem = character())
  s <- .sv_weather_block_read(parm_dir)
  if (is.null(s)) {
    # the reserved generated name without its sidecar cannot be judged
    if (identical(wth, .SV_BLOCK_WTHFILE)) {
      out$weather <- "inconsistent"
      out$weather_problem <- sprintf(paste0("wthfile names the reserved generated file '%s' ",
                                            "but there is no %s sidecar"),
                                     .SV_BLOCK_WTHFILE, .SV_BLOCK_SIDECAR)
    }
    return(out)
  }

  bad <- character()
  if (! identical(wth, s$generated))
    bad <- c(bad, sprintf("wthfile is '%s', not the generated file '%s' the sidecar describes",
                          wth, s$generated))
  gen <- file.path(parm_dir, s$generated %||% "")
  if (is.na(s$generated) || ! file.exists(gen))
    bad <- c(bad, "the generated weather file is missing")
  else if (! identical(unname(tools::md5sum(gen)), s$generated_md5))
    bad <- c(bad, "the generated weather file has changed since it was staged (md5)")
  if (is.na(rw)) bad <- c(bad, "whether the model's random weather is on cannot be read")
  else if (rw)   bad <- c(bad, "the model's random weather is also on")
  if (! is.na(ny) && ! is.na(nm)) {
    yrs <- ny:.sv_run_last_year(ny, if (is.na(ms)) 1L else ms, nm)
    if (! identical(s$sim_years, yrs))
      bad <- c(bad, sprintf("the sidecar covers simulated years %s, the run %d-%d",
                            if (length(s$sim_years)) sprintf("%d-%d", min(s$sim_years),
                                                             max(s$sim_years)) else "none",
                            min(yrs), max(yrs)))
  }
  if (length(s$drawn_years) != length(s$sim_years))
    bad <- c(bad, "the sidecar's drawn years do not match its simulated years one to one")
  else if (! all(s$drawn_years %in% s$pool))
    bad <- c(bad, "the sidecar's drawn years are not all in its pool")

  out$weather             <- if (length(bad)) "inconsistent" else "block"
  out$weather_block       <- s$block
  out$weather_pool        <- s$pool
  out$weather_pool_rule   <- s$pool_rule
  out$weather_seed        <- s$seed
  out$weather_years_drawn <- length(s$drawn_years)
  if (length(s$drawn_years) == length(s$sim_years))
    out$weather_draws <- tibble::tibble(year = s$sim_years, draw_year = s$drawn_years)
  out$weather_source      <- s$source
  out$weather_problem     <- bad
  out
}

# One line naming the weather a posture runs on (print, manifest, the ECC line).
.sv_posture_weather_line <- function(p, rw_text) {
  pool <- function() if (length(p$weather_pool))
    sprintf("%d-%d (%d years%s)", min(p$weather_pool), max(p$weather_pool),
            length(p$weather_pool),
            if (identical(p$weather_pool_rule, "default")) ", the default" else "")
    else "unknown"
  if (length(p$weather) != 1L || is.na(p$weather)) return("unknown")
  switch(p$weather,
    file     = if (is.na(p$weather_file %||% NA)) "file: unknown (no wthfile in the deck)"
               else sprintf("file: %s (%sno block record; recorded or generated cannot be told from the deck)",
                            p$weather_file,
                            if (! file.exists(file.path(p$parm_dir, p$weather_file)))
                              "NOT in the deck; " else ""),
    random   = sprintf("the model's random weather, %s", rw_text),
    block    = sprintf(paste0("block-resampled recorded years: blocks of %s, pool %s, ",
                              "seed %s, %s years drawn from %s"),
                       p$weather_block, pool(), p$weather_seed,
                       p$weather_years_drawn, p$weather_source),
    inconsistent = sprintf("INCONSISTENT block-weather deck: %s",
                           paste(p$weather_problem, collapse = "; ")),
    "unknown")
}

# One line per switch, for print() and the run manifest.
.sv_posture_fields <- function(p) {
  fmt <- function(x) if (length(x) == 0L) "none" else paste(x, collapse = " ")
  # a value that is the model's default because the key is absent
  fmt_d <- function(k) if (k %in% p$defaults_used)
                         sprintf("%s (model default; key absent)", p[[k]]) else fmt(p[[k]])
  free <- p$herds$name[p$herds$state %in% "free"]
  # where (nyranwth, nmranwth) falls against the run: before it, or past it
  k  <- (p$nyranwth - p$start_year) * 12L + (p$nmranwth - p$start_month)
  rw <- if (is.na(p$random_weather)) "unknown"
        else if (p$random_weather)
          sprintf("on from %d-%02d%s", p$nyranwth, p$nmranwth,
                  if (isTRUE(p$random_weather_from_first_month)) " (first month)" else "")
        # review round: say only that the model's random weather is off; which
        # file the run reads is PostureWeather's business
        else if (isTRUE(k < 0L))
          sprintf("off (nyranwth %s-%02d is before the run's start, never reached)",
                  p$nyranwth, p$nmranwth)
        else sprintf("off (nyranwth %s past the run)", p$nyranwth)
  # A-BLK: the weather mode, and the block details when a sidecar is present
  wx <- list(PostureWeather = .sv_posture_weather_line(p, rw))
  if (isTRUE(p$weather %in% c("block", "inconsistent")))
    wx <- c(wx, list(
      PostureWeatherBlock = fmt(p$weather_block),
      PostureWeatherPool  = if (length(p$weather_pool))
                              sprintf("%d-%d (%d years; %s)", min(p$weather_pool),
                                      max(p$weather_pool), length(p$weather_pool),
                                      p$weather_pool_rule)
                            else "none",
      PostureWeatherSeed  = fmt(p$weather_seed),
      PostureWeatherDrawn = if (is.null(p$weather_draws)) "unreadable"
                            else paste(sprintf("%d:%d", p$weather_draws$year,
                                               p$weather_draws$draw_year), collapse = " ")))
  c(list(
    PostureIpopfix       = fmt(p$herds$ipopfix),
    PostureFreeHerds     = fmt(free),
    PostureRandomWeather = rw),
    wx,
    list(
    PostureIburden       = fmt(p$iburden),
    PostureBurdenHerds   = fmt(p$burden_herds),
    PostureIpredmodl     = fmt(p$ipredmodl),
    PostureImgmt         = fmt(p$imgmt),
    PostureMgmtfile      = fmt(p$mgmtfile),
    PostureIcull         = fmt(p$icull),
    PostureIfiref        = fmt(p$ifiref),
    PostureIfiremgmt     = fmt_d("ifiremgmt"),
    PostureIencroach     = fmt(p$iencroach),
    PostureIsuckmodl     = fmt(p$isuckmodl),
    PostureResolution    = fmt(p$resolution),
    PostureIstatesv      = fmt(p$istatesv)))
}

# The manifest fields of a staged deck; "NA" fields if it cannot be read, so a
# harvest never fails on the posture record.
.sv_posture_manifest <- function(parm_dir) {
  p <- if (is.null(parm_dir)) NULL else
         tryCatch(sv_posture(parm_dir), error = function(e) NULL)
  if (is.null(p)) return(list(PostureRead = "NA"))
  c(list(PostureRead = "staged deck"), .sv_posture_fields(p))
}

#' @export
print.sv_posture <- function(x, ...) {
  cat(sprintf("<sv_posture> %s\n", x$parm_dir))
  f <- .sv_posture_fields(x)
  for (k in names(f)) cat(sprintf("  %-14s %s\n", sub("^Posture", "", k), f[[k]]))
  cat(sprintf("  seed %s | start %s-%02d | %s months\n", x$seed, x$start_year,
              x$start_month, x$months))
  invisible(x)
}

# The first difference between a requested posture (a named list holding any
# of sv_posture()'s fields, plus `ipopfix`) and a read one; NULL if none.
.sv_posture_mismatch <- function(requested, actual) {
  for (k in names(requested)) {
    want <- requested[[k]]
    got  <- if (k == "ipopfix") actual$herds$ipopfix else actual[[k]]
    same <- length(want) == length(got) &&
            isTRUE(all(as.character(want) == as.character(got)))
    if (!same)
      return(sprintf("%s: requested %s, staged deck has %s", k,
                     paste(want, collapse = " "),
                     if (length(got)) paste(got, collapse = " ") else "nothing"))
  }
  NULL
}



# ---- presets -----------------------------------------------------------------

# The posture switches a preset could set. Anything a preset does not set stays
# at the deck's value unless an argument or `params` sets it ...
.sv_posture_switches <- c("ipopfix", "iburden / burden.prm", "ipredmodl", "imgmt",
                          "mgmtfile", "icull", "ifiref", "iencroach", "isuckmodl",
                          "resolution", "seed")
# ... except these two, which sv_prepare_run() ALWAYS writes from the config's
# own arguments (random_weather, spinup), whatever the preset or the deck say.
.sv_config_switches <- c("random weather (nyranwth / nmranwth, from random_weather)",
                         "start state (istatesv, from spinup)")

#' What each scenario preset sets
#'
#' Lists every [sv_config()] `preset` with the switches it sets and, explicitly,
#' the posture switches it leaves at the deck's values. Built from the same
#' internal functions [sv_config()] applies, so the table cannot drift from what
#' a preset does. Explicit `params` or arguments passed to [sv_config()] still
#' win over a preset.
#'
#' @return A tibble, one row per preset: `preset`, `ipopfix` (the vector it sets,
#'   or `NA` = the deck's), `ipredmodl` (`NA` = the deck's), `burden` (`TRUE` if
#'   it loads the deck's `burden.prm`, which turns `iburden = 1` on),
#'   `mgmtfile` (`NA` = the deck's), `sets` (one line, which also names a
#'   `mgmt_max.prm` the preset writes into the run's own deck), `leaves_at_deck` (the
#'   posture switches it does not touch, which stay at the deck's values unless
#'   an argument or `params` sets them), and `not_set_by_preset` (random weather
#'   and the start state, which no preset sets and [sv_prepare_run()] always
#'   writes from the config's `random_weather` and `spinup`).
#' @seealso [sv_config()], [sv_posture()]
#' @export
sv_presets <- function() {
  rows <- lapply(.sv_scenario_presets, function(nm) {
    sim <- .sv_preset_simcon(nm)
    par <- .sv_preset_params(nm)
    bur <- .sv_preset_burden(nm)
    mx  <- .sv_preset_mgmt_max(nm)
    set <- c(
      if (!is.null(sim$ipopfix))   sprintf("ipopfix = %s", paste(sim$ipopfix, collapse = " ")),
      if (!is.null(sim$ipredmodl)) sprintf("ipredmodl = %d", sim$ipredmodl),
      if (bur) "burden: the deck's burden.prm, iburden = 1",
      if (!is.null(mx)) sprintf("mgmt_max.prm (the run's own): %s",
                                paste(sprintf("herd %s mode %g value %g", names(mx),
                                              vapply(mx, `[`, 0, 1), vapply(mx, `[`, 0, 2)),
                                      collapse = ", ")),
      unlist(lapply(names(par), function(f)
        sprintf("%s = '%s' (%s)", names(par[[f]]), unlist(par[[f]]), f))),
      setdiff(names(sim), c("ipopfix", "ipredmodl")))     # any other key, by name
    touched <- c(if (!is.null(sim$ipopfix)) "ipopfix",
                 if (!is.null(sim$ipredmodl)) "ipredmodl",
                 if (bur) "iburden / burden.prm",
                 unlist(lapply(par, names)))
    tibble::tibble(
      preset         = nm,
      ipopfix        = if (is.null(sim$ipopfix)) NA_character_
                       else paste(sim$ipopfix, collapse = " "),
      ipredmodl      = if (is.null(sim$ipredmodl)) NA_integer_ else as.integer(sim$ipredmodl),
      burden         = bur,
      mgmtfile       = par[["CULL.PRM"]]$mgmtfile %||% NA_character_,
      sets           = if (length(set)) paste(set, collapse = "; ") else "nothing (the deck as shipped)",
      leaves_at_deck = paste(setdiff(.sv_posture_switches, touched), collapse = ", "),
      not_set_by_preset = paste(.sv_config_switches, collapse = ", "))
  })
  purrr::list_rbind(rows)
}
