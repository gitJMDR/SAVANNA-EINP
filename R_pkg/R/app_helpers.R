# =============================================================================
# app_helpers.R  --  Phase 6: Shiny-independent helpers for the GUI.
#
# Everything here is pure (no Shiny, no side effects beyond what the run engine
# already does) so it can be unit-tested with testthat. The Shiny layer in
# inst/shiny/ binds these; keeping the logic here is what keeps the GUI thin and
# a GUI session reproducible as a plain R script.
# =============================================================================

# Resolve the app settings list from the user-facing sv_app() arguments. Pure;
# does not require the paths to exist (the app validates + reports existence).
.sv_app_settings <- function(project = NULL, exe = NULL, gis_dir = NULL,
                             parm_dir = NULL, runs_dir = NULL,
                             absolute = TRUE) {
  project <- project %||% .sv_default_project()
  paths   <- .sv_resolve_paths(project)
  s <- list(project  = project,
            parm_dir = parm_dir %||% paths$parm,
            gis_dir  = gis_dir  %||% paths$gis,
            exe      = exe      %||% paths$exe,
            runs_dir = runs_dir %||% file.path(project, "runs"))
  # Anchor every path to an ABSOLUTE location while we still know the working
  # directory: sv_app() captures these, then shiny::runApp() changes the cwd to
  # the installed app dir, so a relative "." would later resolve there instead
  # of the project root.
  if (absolute) {
    abs1 <- function(p) if (is.null(p) || !nzchar(p)) p
                        else normalizePath(p, winslash = "/", mustWork = FALSE)
    s[c("project", "parm_dir", "gis_dir", "exe", "runs_dir")] <-
      lapply(s[c("project", "parm_dir", "gis_dir", "exe", "runs_dir")], abs1)
  }
  s
}

# Report which configured paths exist -- drives the Project tab's status panel.
.sv_app_check_paths <- function(settings) {
  items <- c(project = settings$project, parm_dir = settings$parm_dir,
             gis_dir = settings$gis_dir, exe = settings$exe)
  tibble::tibble(
    what   = names(items),
    path   = unname(items),
    exists = file.exists(unname(items)))
}

# A small, display-friendly summary of the key simcon.prm parameters for the
# Project tab. Reads the live deck via the package's namelist parser; returns a
# two-column tibble (parameter, value). Unknown ones are reported as NA rather
# than erroring.
.sv_app_simcon_summary <- function(parm_dir) {
  path <- file.path(parm_dir, "simcon.prm")
  if (!file.exists(path))
    return(tibble::tibble(parameter = character(), value = character()))
  parm <- sv_read_parm(path)
  parameters <- c(
    "nystrt", "nmnths", "ndtmn", "nspcon", "iseed", "iwthr",
    "nyranwth", "ifiref", "ipredmodl", "istatesv", "iblockout")
  get1 <- function(k) {
    v <- tryCatch(sv_get_parm(parm, k), error = function(e) NULL)
    if (is.null(v)) NA_character_ else paste(v, collapse = " ")
  }
  labels <- c(
    nystrt = "Start year", nmnths = "Horizon (months)",
    ndtmn = "Steps per month", nspcon = "Herds (nspcon)",
    iseed = "Seed (iseed)", iwthr = "Weather mode (iwthr)",
    nyranwth = "Random-weather start year", ifiref = "Fire model (ifiref)",
    ipredmodl = "Predator model (ipredmodl)", istatesv = "Spin-up (istatesv)",
    iblockout = "Block outputs (iblockout)")
  tibble::tibble(
    parameter = unname(labels[parameters]),
    value     = unname(vapply(parameters, get1, character(1))))
}

# ---- config assembly --------------------------------------------------------
# Coerce a widget value to NULL when blank/NA so sv_config() falls back to the
# deck default. numericInput() yields NA when empty; textInput() yields "".
.sv_app_opt <- function(x) {
  if (is.null(x)) return(NULL)
  if (length(x) == 1L && (is.na(x) || (is.character(x) && !nzchar(x)))) return(NULL)
  x
}

# Build an sv_config() from the app settings and a flat list of UI values. Pure
# mapping; sv_config() does the path validation. `values` may carry: scenario,
# resolution, horizon, start_year, seed, random_weather, spinup, ipopfix (length
# nspcon), mgmt/mgmt_floor/mgmt_max, writers. Unset/blank fields fall to the deck.
.sv_app_build_config <- function(settings, values = list()) {
  params <- list()
  ipopfix <- .sv_app_opt(values$ipopfix)
  if (!is.null(ipopfix))
    params[["simcon.prm"]] <- list(ipopfix = as.integer(ipopfix))

  # Where herd starting numbers come from on a warm start (ipopstatesv); 0 is the
  # deck default (population input files), so only override for 1/2 (state file).
  ipopstatesv <- .sv_app_opt(values$ipopstatesv)
  if (!is.null(ipopstatesv) && !identical(as.character(ipopstatesv), "0"))
    params[["simcon.prm"]] <- c(params[["simcon.prm"]] %||% list(),
                                list(ipopstatesv = as.integer(ipopstatesv)))

  # Per-block (N/S) outputs: turn on iblockout and drop in a resolution-matched
  # blockout.prm (the deck ships North/South masks at 100 m and 500 m).
  writers <- values$writers %||% list()
  if (isTRUE(.sv_app_opt(values$blocks))) {
    params[["simcon.prm"]] <- c(params[["simcon.prm"]] %||% list(),
                                list(iblockout = 1L))
    writers <- c(writers,
                 list(.sv_app_blockout_writer(.sv_app_opt(values$resolution))))
  }

  # Drive from project_dir; sv_config() derives parm/gis/exe/statesv + runs/ from it.
  sv_config(
    scenario       = .sv_app_opt(values$scenario) %||% "unnamed",
    seed           = .sv_app_opt(values$seed),
    project_dir    = settings$project,
    resolution     = .sv_app_opt(values$resolution),
    horizon        = .sv_app_opt(values$horizon),
    start_year     = .sv_app_opt(values$start_year),
    random_weather = isTRUE(values$random_weather),
    spinup         = isTRUE(values$spinup),
    params         = params,
    mgmt           = values$mgmt,
    mgmt_floor     = values$mgmt_floor,
    mgmt_max       = values$mgmt_max,
    fire           = values$fire,
    burden         = values$burden,
    predator       = values$predator,
    # Encroachment (D-79): the deck default is ON, so only override when the box
    # is unchecked (-> FALSE); dispfac only when it differs from the deck's 18000.
    # This keeps the built config and the saved reproduce.R faithful to each other.
    encroach       = if (isTRUE(.sv_app_opt(values$encroach) %||% TRUE)) NULL else FALSE,
    dispfac        = .sv_app_dispfac_opt(values$dispfac),
    writers        = writers)
}

# I-19 (notes/397): what the choices on the Build-run tab mean before anything is
# built or launched, in the words the run itself would use (start_checks.R):
# `stop` when a free herd would start with no animals, `flaw` when elk are free,
# each NULL otherwise. Reads the source deck and the state sv_config() would take.
.sv_app_start_notes <- function(settings, values = list()) {
  simcon <- file.path(settings$parm_dir, "simcon.prm")
  if (! file.exists(simcon)) return(list(stop = NULL, flaw = NULL))
  sc      <- sv_read_parm(simcon)
  ipopfix <- as.integer(.sv_app_opt(values$ipopfix) %||% .sv_deck_ipopfix(settings$parm_dir))
  # as in .sv_app_build_config(), 0 leaves the deck's own setting
  setting <- as.integer(.sv_app_opt(values$ipopstatesv) %||% 0L)
  if (setting == 0L) setting <- as.integer(sv_get_parm(sc, "ipopstatesv") %||% 0L)
  res     <- .sv_app_opt(values$resolution)
  states  <- file.path(.sv_resolve_paths(settings$project)$statesv,
                       c(if (! is.null(res)) sprintf("statesvout%d.bin", as.integer(res)), "statesvout.bin"))
  list(stop = .sv_empty_herds(ipopfix, setting, if (isTRUE(values$spinup)) 2L else 0L,
                              c(states[file.exists(states)], states)[1]),
       flaw = .sv_elk_flaw(ipopfix))
}

# dispfac override: NULL (leave the deck's 18000) unless the user set a different
# positive number. Keeps build_config and the equivalent-R script in step.
.sv_app_dispfac_opt <- function(x, deck_default = 18000) {
  v <- .sv_app_opt(x)
  if (is.null(v)) return(NULL)
  v <- suppressWarnings(as.numeric(v))
  if (is.na(v) || v <= 0 || isTRUE(all.equal(v, deck_default))) NULL else v
}

# A writers() callback that drops a resolution-matched blockout.prm (the deck's
# North/South area masks) into a run, so iblockout produces per-block veg/system
# .out files. `resolution` NULL falls back to 500 m (the deck default).
.sv_app_blockout_writer <- function(resolution = 500) {
  res <- if (is.null(resolution)) 500L else as.integer(resolution)
  force(res)
  function(pd)
    writeLines(c("2",
                 sprintf("North  northmask_%d.rst", res),
                 sprintf("South  southmask_%d.rst", res)),
               file.path(pd, "blockout.prm"))
}

# ---- reproducible-script generator ------------------------------------------
# Render a numeric/character literal the way it would be typed in R source.
.sv_lit <- function(x) {
  if (is.character(x)) {
    x <- gsub("\\", "\\\\", x, fixed = TRUE)   # escape backslashes (Windows paths)
    x <- gsub('"', '\\"', x, fixed = TRUE)      # escape embedded quotes
    return(paste0('"', x, '"'))
  }
  if (is.logical(x))   return(if (isTRUE(x)) "TRUE" else "FALSE")
  if (length(x) > 1L)  return(paste0("c(", paste(x, collapse = ", "), ")"))
  format(x, trim = TRUE)
}

# Render one management-action spec as an sv_mgmt_action() call (for the script).
.sv_app_action_call <- function(a) {
  fields <- a[setdiff(names(a), "name")]
  parts <- vapply(names(fields),
                  function(k) sprintf("%s = %s", k, .sv_lit(fields[[k]])),
                  character(1))
  sprintf("sv_mgmt_action(%s%s)", .sv_lit(a$name),
          if (length(parts)) paste0(", ", paste(parts, collapse = ", ")) else "")
}

# Render one fire-action spec as an sv_fire_action() call (for the script). The
# spec's label is stored under `fname` (sv_fire_action's first positional arg).
.sv_app_fire_action_call <- function(a) {
  fields <- a[setdiff(names(a), "fname")]
  parts <- vapply(names(fields),
                  function(k) sprintf("%s = %s", k, .sv_lit(fields[[k]])),
                  character(1))
  sprintf("sv_fire_action(%s%s)", .sv_lit(a$fname),
          if (length(parts)) paste0(", ", paste(parts, collapse = ", ")) else "")
}

# Render one burden entry (a one-row data.frame) as an sv_burden() call.
.sv_app_burden_call <- function(b) {
  sprintf("sv_burden(%d, %d, %d, month = %d, mort_rate = %s, fec_mult = %s)",
          as.integer(b$herd), as.integer(b$year_start), as.integer(b$year_end),
          as.integer(b$month), .sv_fmt_num(b$mort_rate), .sv_fmt_num(b$fec_mult))
}

# A writers() callback that drops a climate-change deck (climchg.prm) into a run.
.sv_app_climate_writer <- function(precip_mult = 1, tmin_delta = 0,
                                   tmax_delta = 0) {
  force(precip_mult); force(tmin_delta); force(tmax_delta)
  function(pd) sv_write_climate(precip_mult = precip_mult, tmin_delta = tmin_delta,
                                tmax_delta = tmax_delta, on = TRUE,
                                out = file.path(pd, "climchg.prm"))
}

# Turn an input "spec" (a named list with `kind`) into a writers() callback. The
# weather/population generators rewrite the run's own deck snapshot in place
# (writers run after the snapshot), so the model reads the generated file.
.sv_app_writer_from_spec <- function(spec) {
  switch(spec$kind,
    population = function(pd) {
      f <- file.path(pd, spec$file)
      pop <- sv_read_population(f)
      pop$ipopmult <- 1L
      pop$hpopmult <- if (length(spec$hpopmult) == 1L)
        rep(spec$hpopmult, pop$nhrd) else spec$hpopmult
      sv_write_population(pop, f)
    },
    weather = function(pd) {
      f <- file.path(pd, spec$file)
      sv_make_weather(f, precip_mult = spec$precip_mult %||% 1,
                      tmin_delta = spec$tmin_delta %||% 0,
                      tmax_delta = spec$tmax_delta %||% 0, out = f)
    },
    stop("unknown input spec kind: ", spec$kind, call. = FALSE))
}

# The R source for an input-spec writer (for the reproducible script).
.sv_app_writer_code <- function(spec) {
  switch(spec$kind,
    population = sprintf(paste0(
      "function(pd) { f <- file.path(pd, %s); pop <- sv_read_population(f); ",
      "pop$ipopmult <- 1L; pop$hpopmult <- %s; sv_write_population(pop, f) }"),
      .sv_lit(spec$file), .sv_lit(spec$hpopmult)),
    weather = sprintf(paste0(
      "function(pd) sv_make_weather(file.path(pd, %s), precip_mult = %s, ",
      "tmin_delta = %s, tmax_delta = %s, out = file.path(pd, %s))"),
      .sv_lit(spec$file), .sv_lit(spec$precip_mult %||% 1),
      .sv_lit(spec$tmin_delta %||% 0), .sv_lit(spec$tmax_delta %||% 0),
      .sv_lit(spec$file)),
    "")
}

# Emit the equivalent R script for a Build-run config -- the GUI's
# reproducible-as-a-script guarantee. Only non-default args are written. Returns
# a single string (newline-joined). `tidy`/`ensemble_seeds` drive the run call;
# `mgmt` (action specs) -> sv_mgmt_action() defs; `climate` + `inputs` (weather/
# population specs) -> a writers = list(...) of generator callbacks.
.sv_app_script <- function(settings, values = list(), tidy = TRUE,
                           ensemble_seeds = NULL, mgmt = NULL, climate = NULL,
                           inputs = NULL, mgmt_max = NULL, fire = NULL,
                           burden = NULL, predator = NULL, workers = NULL) {
  arg <- function(name, val, default = NULL) {
    v <- .sv_app_opt(val)
    if (is.null(v) || (!is.null(default) && identical(v, default))) return(NULL)
    sprintf("  %s = %s", name, .sv_lit(v))
  }
  # Drive from the single project_dir; parm/gis/bin/statesv and runs/ all cascade
  # from it, so the script needs only project_dir.
  cfg_args <- c(
    sprintf('  scenario = %s', .sv_lit(.sv_app_opt(values$scenario) %||% "unnamed")),
    sprintf('  project_dir = %s', .sv_lit(settings$project)),
    arg("resolution", values$resolution),
    arg("horizon", values$horizon),
    arg("start_year", values$start_year),
    arg("seed", values$seed),
    arg("random_weather", isTRUE(values$random_weather), default = FALSE),
    arg("spinup", isTRUE(values$spinup), default = TRUE),
    # D-79 encroachment: emit only when the box is unchecked / dispfac changed,
    # matching .sv_app_build_config so the config and this reproduce.R agree.
    arg("encroach", isTRUE(.sv_app_opt(values$encroach) %||% TRUE), default = TRUE),
    arg("dispfac", .sv_app_dispfac_opt(values$dispfac)))

  sc_params <- character()
  ipopfix <- .sv_app_opt(values$ipopfix)
  if (!is.null(ipopfix))
    sc_params <- c(sc_params,
                   sprintf("ipopfix = %s", .sv_lit(as.integer(ipopfix))))
  ipopstatesv <- .sv_app_opt(values$ipopstatesv)
  if (!is.null(ipopstatesv) && !identical(as.character(ipopstatesv), "0"))
    sc_params <- c(sc_params,
                   sprintf("ipopstatesv = %s", .sv_lit(as.integer(ipopstatesv))))
  if (isTRUE(.sv_app_opt(values$blocks)))
    sc_params <- c(sc_params, "iblockout = 1L")
  if (length(sc_params))
    cfg_args <- c(cfg_args, sprintf(
      "  params = list(simcon.prm = list(%s))", paste(sc_params, collapse = ", ")))

  # management-action defs + the mgmt = list(...) arg
  preamble <- character()
  if (length(mgmt)) {
    nms <- sprintf("act%d", seq_along(mgmt))
    preamble <- c(vapply(seq_along(mgmt), function(i)
      sprintf("%s <- %s", nms[i], .sv_app_action_call(mgmt[[i]])), character(1)),
      "")
    cfg_args <- c(cfg_args,
                  sprintf("  mgmt = list(%s)", paste(nms, collapse = ", ")))
  }
  if (length(mgmt_max)) {
    entries <- vapply(names(mgmt_max), function(h)
      sprintf("`%s` = c(%s)", h, paste(.sv_fmt_num(mgmt_max[[h]]), collapse = ", ")),
      character(1))
    cfg_args <- c(cfg_args, sprintf("  mgmt_max = list(%s)",
                                    paste(entries, collapse = ", ")))
  }
  # prescribed-fire action defs + the fire = list(...) arg
  if (length(fire)) {
    fnms <- sprintf("fire%d", seq_along(fire))
    preamble <- c(preamble, vapply(seq_along(fire), function(i)
      sprintf("%s <- %s", fnms[i], .sv_app_fire_action_call(fire[[i]])),
      character(1)), "")
    cfg_args <- c(cfg_args,
                  sprintf("  fire = list(%s)", paste(fnms, collapse = ", ")))
  }
  # burden defs + the burden = list(...) arg
  if (length(burden)) {
    bnms <- sprintf("burden%d", seq_along(burden))
    preamble <- c(preamble, vapply(seq_along(burden), function(i)
      sprintf("%s <- %s", bnms[i], .sv_app_burden_call(burden[[i]])),
      character(1)), "")
    cfg_args <- c(cfg_args,
                  sprintf("  burden = list(%s)", paste(bnms, collapse = ", ")))
  }
  # predator engine: predator = sv_predator(...) (bears always prescribed)
  if (!is.null(predator)) {
    cfg_args <- c(cfg_args, if (inherits(predator, "sv_predator"))
      sprintf("  predator = sv_predator(wolves = %g, bears = %g, wolf_dynamic = %s)",
              predator$wolves, predator$bears,
              if (isTRUE(predator$wolf_dynamic)) "TRUE" else "FALSE")
      else "  predator = TRUE")
  }
  # writers: climate-change deck + weather/population generators
  wcode <- character()
  if (!is.null(climate))
    wcode <- c(wcode, sprintf(paste0(
      "function(pd) sv_write_climate(precip_mult = %s, tmin_delta = %s, ",
      'tmax_delta = %s, on = TRUE, out = file.path(pd, "climchg.prm"))'),
      .sv_lit(climate$precip_mult %||% 1), .sv_lit(climate$tmin_delta %||% 0),
      .sv_lit(climate$tmax_delta %||% 0)))
  for (sp in inputs) wcode <- c(wcode, .sv_app_writer_code(sp))
  if (isTRUE(.sv_app_opt(values$blocks))) {
    res <- .sv_app_opt(values$resolution) %||% 500
    wcode <- c(wcode, sprintf(paste0(
      'function(pd) writeLines(c("2", "North  northmask_%d.rst", ',
      '"South  southmask_%d.rst"), file.path(pd, "blockout.prm"))'),
      as.integer(res), as.integer(res)))
  }
  if (length(wcode))
    cfg_args <- c(cfg_args, sprintf("  writers = list(\n    %s)",
                                    paste(wcode, collapse = ",\n    ")))

  cfg_args <- cfg_args[!vapply(cfg_args, is.null, logical(1))]
  lines <- c(
    "library(SAVANNA)",
    "",
    preamble,
    "config <- sv_config(",
    paste(cfg_args, collapse = ",\n"),
    ")")

  if (!is.null(.sv_app_opt(ensemble_seeds)))
    lines <- c(lines, "", sprintf(
      "result <- sv_run_ensemble(config, seeds = %s%s, tidy = %s)",
      .sv_lit(as.integer(ensemble_seeds)),
      if (!is.null(.sv_app_opt(workers)))
        sprintf(", workers = %s", .sv_lit(as.integer(workers))) else "",
      .sv_lit(tidy)))
  else
    lines <- c(lines, "", sprintf("result <- sv_run(config, tidy = %s)",
                                  .sv_lit(tidy)))

  paste(lines, collapse = "\n")
}

# The run-directory name a config will materialise to (for queued-row labels).
.sv_app_runid <- function(config) .sv_runid(config$scenario, config$seed)

# ---- assistant --------------------------------------------------------------
# Flatten an sv_chat() history (list of {role, content}) to a role/text frame
# for rendering the conversation. Pure.
.sv_app_chat_turns <- function(history) {
  if (!length(history))
    return(data.frame(role = character(), text = character(),
                      stringsAsFactors = FALSE))
  do.call(rbind, lapply(history, function(m) data.frame(
    role = m$role %||% "",
    text = if (is.character(m$content)) paste(m$content, collapse = "\n") else "",
    stringsAsFactors = FALSE)))
}

# ---- runs library -----------------------------------------------------------
# Summarise one run directory: prefer its MANIFEST.dcf, fall back to the run's
# simcon.prm + run.log for runs made before the GUI wrote manifests.
.sv_app_one_run <- function(d) {
  # Read the first non-empty of several possible manifest keys (the GUI's
  # sv_manifest uses lowercase keys; the structured harvest MANIFEST.dcf -- the
  # same one sv_run() writes -- uses TitleCase).
  g <- function(m, ...) {
    for (k in c(...)) { v <- m[[k]]
      if (!is.null(v) && nzchar(v)) return(as.character(v)) }
    NA_character_
  }
  m <- list()
  man_p <- file.path(d, "MANIFEST.dcf")
  if (file.exists(man_p))
    m <- tryCatch(as.list(as.data.frame(read.dcf(man_p),
                                        stringsAsFactors = FALSE)),
                  error = function(e) list())
  scenario <- g(m, "scenario", "Scenario"); seed <- g(m, "seed", "Seed")
  horizon  <- g(m, "horizon", "Months");  resolution <- g(m, "resolution")
  status   <- g(m, "run_status"); elapsed <- g(m, "run_elapsed")
  generated <- g(m, "generated", "Created")

  simcon <- file.path(d, "config", "parm", "simcon.prm")     # structured runs
  if (!file.exists(simcon)) simcon <- file.path(d, "parm", "simcon.prm")
  if (file.exists(simcon) && (is.na(horizon) || is.na(seed))) {
    p <- tryCatch(sv_read_parm(simcon), error = function(e) NULL)
    if (!is.null(p)) {
      if (is.na(horizon)) horizon <- as.character(sv_get_parm(p, "nmnths")[1])
      if (is.na(seed))    seed    <- as.character(sv_get_parm(p, "iseed")[1])
    }
  }
  # A-2: a run without a manifest status is listed as finished ("0") only if
  # its log carries "Done!" AND reaches the final month (last mtot == horizon,
  # the run's nmnths). With the horizon unknown it stays NA (unverified).
  log <- file.path(d, "run.log")
  if (is.na(status) && file.exists(log)) {
    ll <- .sv_app_tail(log, 50L)
    if (.sv_log_reached_end(ll, horizon)$reached_end) status <- "0"
  }
  out_dir <- if (dir.exists(file.path(d, "native"))) file.path(d, "native")
             else file.path(d, "out")
  has_out <- dir.exists(out_dir) &&
    length(list.files(out_dir, pattern = "\\.out$")) > 0L
  cp <- .sv_app_run_completion(m, g, log, horizon)

  tibble::tibble(
    run = basename(d), scenario = scenario %||% NA_character_, seed = seed,
    horizon = horizon, resolution = resolution, status = status,
    complete = cp$complete, reason = cp$reason,
    elapsed_s = elapsed, generated = generated, out_dir = out_dir,
    has_outputs = has_out)
}

# A-2: did a library run finish? `status` above is the recorded exit code (a
# bare Fortran `stop` exits 0), so completion is judged separately, preferring a
# recorded verdict: (1) a manifest's run_complete/run_reason (sv_manifest() with
# a verdict-carrying result); (2) a hand-run harvest's Completion field
# ("verified ..." is TRUE; "NOT VERIFIED ..." is unknown); (3) a manifest that
# records only an exit code (run_status) is unknown -- an old manifest is never
# read as finished; (4) with no manifest verdict, the run's own run.log ("Done!"
# and the last month count == horizon); (5) otherwise unknown. Returns
# list(complete = TRUE/FALSE/NA, reason).
.sv_app_run_completion <- function(m, g, log, horizon) {
  rc <- g(m, "run_complete")
  if (!is.na(rc)) {
    why <- g(m, "run_reason")
    return(list(complete = toupper(trimws(rc)) == "TRUE",
                reason   = if (is.na(why)) "" else why))
  }
  cmp <- g(m, "Completion")
  if (!is.na(cmp))
    return(list(complete = if (grepl("^verified", cmp)) TRUE else NA,
                reason   = if (grepl("^verified", cmp)) "" else cmp))
  if (!is.na(g(m, "run_status")))
    return(list(complete = NA,
                reason = "manifest records only an exit code, not a completion verdict"))
  if (file.exists(log)) {
    lg <- .sv_log_reached_end(.sv_app_tail(log, 50L), horizon)
    if (lg$reached_end) return(list(complete = TRUE, reason = ""))
    if (is.na(suppressWarnings(as.integer(horizon))))
      return(list(complete = NA, reason = "horizon unknown: final month not checked"))
    return(list(complete = FALSE,
                reason = if (!lg$marker) "run.log has no 'Done!' marker"
                         else "run.log stops before the final month"))
  }
  list(complete = NA, reason = "no recorded verdict and no run.log")
}

# Scan a runs directory into a tibble (one row per run), newest first. A run is
# an immediate subdirectory holding a MANIFEST.dcf, an out/, or a parm/. Drives
# the GUI's run library; pure apart from reading the filesystem.
.sv_app_runs <- function(runs_dir) {
  cols <- c("run", "scenario", "seed", "horizon", "resolution", "status",
            "complete", "reason", "elapsed_s", "generated", "out_dir", "has_outputs")
  empty <- tibble::tibble(!!!stats::setNames(
    rep(list(character()), length(cols)), cols))
  empty$has_outputs <- logical()
  empty$complete    <- logical()
  if (!dir.exists(runs_dir)) return(empty)
  subs <- list.dirs(runs_dir, recursive = FALSE, full.names = TRUE)
  is_run <- function(d) file.exists(file.path(d, "MANIFEST.dcf")) ||
    dir.exists(file.path(d, "native")) || dir.exists(file.path(d, "out")) ||
    dir.exists(file.path(d, "parm"))
  subs <- subs[vapply(subs, is_run, logical(1))]
  if (!length(subs)) return(empty)
  subs <- subs[order(file.info(subs)$mtime, decreasing = TRUE)]  # newest first
  purrr::list_rbind(lapply(subs, .sv_app_one_run))
}

# The run folder for an output directory (its `native/` or `out/` parent, else
# the directory itself).
.sv_app_run_dir <- function(out_dir) {
  if (basename(out_dir) %in% c("native", "out")) dirname(out_dir) else out_dir
}

# Map a tidy output frame's variables to selectable categories for the Outputs
# tab's two-level variable picker: category = the source .out file name (e.g.
# "pop.out") -> the sorted variables in that file. Returns a named list
# (file -> character vector of variables), stable order. The file's dictionary
# description is surfaced separately by .sv_app_file_desc() once a category is
# chosen. Pure; empty list for empty/incompatible input.
.sv_app_var_categories <- function(d) {
  if (is.null(d) || !nrow(d) || !all(c("file", "variable") %in% names(d)))
    return(list())
  vf <- unique(as.data.frame(d[c("file", "variable")]))
  vf <- vf[order(vf$file, vf$variable), , drop = FALSE]
  lapply(split(vf$variable, factor(vf$file, levels = unique(vf$file))), unique)
}

# The Outputs tab's default category: prefer pop.out (the headline herd file)
# when present, else the first category.
.sv_app_default_category <- function(cats) {
  if (!length(cats)) return(NULL)
  if ("pop.out" %in% names(cats)) "pop.out" else names(cats)[1]
}

# The Outputs tab's default variable selection for a category: for pop.out, the
# herd population-size series for elk/moose/bison (6 herds); otherwise the first
# variable. Keeps the default plot focused rather than a single arbitrary line.
.sv_app_default_vars <- function(vars, file = NULL) {
  if (!length(vars)) return(character())
  if (identical(file, "pop.out")) {
    sel <- vars[grepl("^Popsz-.*(Elk|Moose|Bison)", vars, ignore.case = TRUE)]
    if (length(sel)) return(sel)
  }
  utils::head(vars, 1L)
}

# Map each output file (e.g. "pop.out") to its dictionary description, for the
# Outputs category helptext. Empty named character if no descriptions present.
.sv_app_file_desc <- function(d) {
  if (is.null(d) || !nrow(d) ||
      !all(c("file", "file_description") %in% names(d)))
    return(character())
  dd <- unique(as.data.frame(d[c("file", "file_description")]))
  out <- stats::setNames(as.character(dd$file_description), dd$file)
  out[!is.na(out) & nzchar(out)]
}

# The scenario label for an output directory: prefer the run's MANIFEST/simcon
# (via .sv_app_one_run), else parse it off the "<scenario>_seed<seed>" dir name.
# sv_load() defaults scenario to "unnamed", so the Outputs tab passes this in to
# keep the scenario tag (and colour-by-scenario) faithful to the run.
.sv_app_run_scenario <- function(out_dir) {
  d  <- .sv_app_run_dir(out_dir)
  sc <- .sv_app_one_run(d)$scenario
  if (!is.null(sc) && !is.na(sc) && nzchar(sc)) return(sc)
  sub("_seed-?[0-9]+$", "", basename(d))
}

# Keep only selected calendar months (1-12) of a tidy frame, for the Outputs
# month filter. `months` may be character or integer; empty/NULL (or a frame
# with no `month` column, e.g. weekly/annual files) passes through unchanged.
.sv_app_months <- function(d, months) {
  if (is.null(d) || !nrow(d) || !("month" %in% names(d))) return(d)
  m <- suppressWarnings(as.integer(months))
  m <- m[!is.na(m)]
  if (!length(m)) return(d)
  d[d$month %in% m, , drop = FALSE]
}

# Collapse a tidy frame to an annual statistic (one row per group per year) for
# the Outputs "annual" view. `stat` is "mean"/"max"/"min"; any other value (e.g.
# "none") returns `d` unchanged (raw monthly). Dropping month/week lets the plot
# place each point at its year.
.sv_app_annual <- function(d, stat = "none") {
  if (!stat %in% c("mean", "max", "min") || is.null(d) || !nrow(d) ||
      !all(c("year", "value") %in% names(d)))
    return(d)
  # All-NA groups (some files carry placeholder rows) collapse to NA, not -Inf/
  # NaN-with-warning.
  agg <- switch(stat, mean = mean, max = max, min = min)
  f <- function(x) { x <- x[!is.na(x)]; if (!length(x)) NA_real_ else agg(x) }
  # Keep every keep-able dimension so downstream colour/facet (incl. the SSP tag)
  # survives aggregation -- dropping `ssp` here was the "[object Object]" plot error.
  grp <- intersect(c("scenario", "seed", "ssp", "block", "variable", "run", "file",
                     "file_description", "file_units", "units", "group_axis", "year"),
                   names(d))
  dplyr::summarise(dplyr::group_by(d, dplyr::across(dplyr::all_of(grp))),
                   value = f(.data$value), .groups = "drop")
}

# Relative year/month labels for the first `n` monthly GeoTIFF bands, for the
# Maps timestep picker (band 1 = year 1 month 1; 12 months/year).
.sv_app_band_labels <- function(n) {
  if (is.null(n) || !length(n) || is.na(n) || n < 1) return(character())
  b <- seq_len(as.integer(n))
  sprintf("Y%d M%02d", (b - 1L) %/% 12L + 1L, (b - 1L) %% 12L + 1L)
}

# ---- outputs: GeoTIFF cache --------------------------------------------------
# Ensure a run's image*.img stacks are converted to per-variable multi-band
# GeoTIFFs (cached under the run's `geotiff/`, the same place as
# sv_extract_geotiffs()) and return their paths. Needs terra; the spatial
# functions (sv_geotiff_*/sv_zonal) consume these. Returns character(0) if the
# run has no images.
.sv_app_geotiffs <- function(out_dir) {
  if (!requireNamespace("terra", quietly = TRUE))
    stop("map rendering needs the 'terra' package; install.packages('terra')",
         call. = FALSE)
  img_dir <- if (length(list.files(out_dir, pattern = "\\.img$"))) out_dir
             else file.path(out_dir, "native")
  if (!length(list.files(img_dir, pattern = "\\.img$"))) return(character())
  gt_dir <- file.path(.sv_app_run_dir(out_dir), "geotiff")
  if (!length(list.files(gt_dir, pattern = "\\.tif$")))
    savanna_images_to_geotiff(img_dir, out_dir = gt_dir)
  sort(list.files(gt_dir, pattern = "\\.tif$", full.names = TRUE))
}

# ---- async run launch + progress --------------------------------------------
# Total simulated months for a materialised run (after the resolution swap and
# overrides), read from the run's simcon.prm. Used as the progress denominator.
.sv_app_total_months <- function(parm_dir) {
  p <- file.path(parm_dir, "simcon.prm")
  if (!file.exists(p)) return(NA_integer_)
  v <- tryCatch(sv_get_parm(sv_read_parm(p), "nmnths"),
                error = function(e) NULL)
  if (is.null(v) || !length(v)) NA_integer_ else as.integer(v[1])
}

# Read the model's stdout (run.log lines) for the two log arms of the D-187
# completion rule: the "Done!" marker (Mainprog.f:757, printed only at the end
# of the run) and the last monthly progress line "<month> <year> <mtot>"
# (Mainprog.f:486, mtot = months simulated so far). `reached_end` is TRUE only
# if the marker is present AND the last mtot equals `total` (the requested
# nmnths); with `total` unknown (NA) the final month cannot be checked and
# `reached_end` is FALSE. Used where only nmnths is at hand (no exit status, no
# start year); sv_run() and the pools use .sv_run_verdict(). Pure.
.sv_log_reached_end <- function(log_lines, total = NA_integer_) {
  if (is.null(log_lines)) log_lines <- character()
  marker <- any(trimws(log_lines) == "Done!")
  # progress lines: optional '+', then month, a 4-digit year, then mtot
  rx <- "^\\+?\\s+([0-9]+)\\s+([0-9]{4})\\s+([0-9]+)"
  hits <- grepl(rx, log_lines)
  month <- year <- mtot <- NA_integer_
  if (any(hits)) {
    last <- log_lines[max(which(hits))]
    m <- regmatches(last, regexec(rx, last))[[1]]
    month <- as.integer(m[2]); year <- as.integer(m[3]); mtot <- as.integer(m[4])
  }
  total <- suppressWarnings(as.integer(total))
  reached_end <- marker && length(total) == 1L && !is.na(total) &&
    !is.na(mtot) && mtot == total
  list(marker = marker, reached_end = reached_end, month = month, year = year,
       mtot = mtot)
}

# Parse the model's stdout (a character vector of run.log lines) into a progress
# record. The model prints "<month> <year> <mtot>" each timestep (Mainprog.f:486,
# the '+' overwrite lines) and "Done!"/"Elapsed Time" on completion. A-2: the
# state is "done" only if the log also reaches the final requested month
# (mtot == total); a "Done!" without it -- or with `total` unknown -- is
# "incomplete". Pure.
.sv_app_progress <- function(log_lines, total = NA_integer_) {
  lg <- .sv_log_reached_end(log_lines, total)
  mtot <- lg$mtot
  frac <- NA_real_
  if (lg$reached_end) frac <- 1
  else if (!is.na(mtot) && !is.na(total) && total > 0)
    frac <- min(1, mtot / total)
  state <- if (lg$reached_end) "done" else if (lg$marker) "incomplete"
           else if (!is.na(mtot)) "running" else "starting"
  list(state = state, frac = frac, month = lg$month, year = lg$year, mtot = mtot,
       total = total)
}

# Compact human duration: "45s", "3m 20s", "1h 12m". "--" for NA/negative. Used
# by the GUI's capture-free elapsed-time indicator.
.sv_fmt_dur <- function(s) {
  if (is.null(s) || is.na(s) || s < 0) return("--")
  s <- round(s); h <- s %/% 3600L; m <- (s %% 3600L) %/% 60L; sec <- s %% 60L
  if (h > 0) sprintf("%dh %dm", h, m)
  else if (m > 0) sprintf("%dm %ds", m, sec)
  else sprintf("%ds", sec)
}

# Read the last `n` lines of a file (empty character() if absent). Thin IO.
.sv_app_tail <- function(path, n = 20L) {
  if (!file.exists(path)) return(character())
  ln <- tryCatch(readLines(path, warn = FALSE), error = function(e) character())
  utils::tail(ln, n)
}

# Materialise + launch one config WITHOUT blocking, for the GUI's async monitor.
# Returns a handle: the processx process, resolved paths, the log path, the run
# id, the total-month denominator, and a wall-clock start. The Shiny layer polls
# the handle; .sv_app_finalize() records provenance when it exits.
.sv_app_launch_one <- function(config, overwrite = FALSE, reproduce = NULL) {
  # Execute in a short working dir, then .sv_app_finalize() archives under the
  # readable run-id (mirrors sv_run(): clean structured layout + isolation; paths
  # stay well inside the model's CHARACTER*512 buffers). `reproduce` is the GUI's
  # exact "equivalent R" text, saved verbatim as the run's config/reproduce.R.
  paths <- sv_prepare_run(config, run_id = .sv_work_id(config$runs_dir),
                          overwrite = TRUE)
  run_id <- .sv_resolved_runid(config, paths$parm)   # <scenario>_seed<n>
  log <- file.path(paths$run_dir, "run.log")
  proc <- processx::process$new(paths$exe, wd = paths$parm,
                                stdout = log, stderr = "2>&1")
  list(proc = proc, paths = paths, log = log, run_id = run_id,
       total = .sv_app_total_months(paths$parm), t0 = proc.time()[["elapsed"]],
       config = config, overwrite = overwrite, reproduce = reproduce)
}

# After a launched run exits, archive it exactly as sv_run() does: a run that
# passes the D-187 completion verdict (exit 0 AND "Done!" AND the final month;
# .sv_run_verdict) is post-processed into the structured run folder (native/ +
# tidy/ + config/ + MANIFEST.dcf); any other run keeps the raw layout. The
# verdict is judged in the work dir, before archiving moves run.log. GeoTIFFs
# stay opt-in (the Outputs tab builds them on demand). Returns an
# sv_run_result carrying `verdict`, as sv_run()'s does.
.sv_app_finalize <- function(handle, status, elapsed) {
  verdict <- .sv_run_verdict(status, file.path(handle$paths$run_dir, "run.log"),
                             handle$paths$parm, out_dir = handle$paths$out)
  paths <- .sv_archive_run(handle$paths, handle$config, run_id = handle$run_id,
                           postprocess = verdict$ok, geotiffs = FALSE,
                           overwrite = isTRUE(handle$overwrite),
                           reproduce = handle$reproduce)
  structure(list(
    status = status, elapsed = elapsed, run_dir = paths$run_dir,
    out_dir = paths$out, parm_dir = paths$parm,
    log = paths$log, config = handle$config, verdict = verdict),
    class = "sv_run_result")
}

# The Shiny server's view of one finished run (an entry of rv$finished: a list
# with `status`, `elapsed`, and `result` from .sv_app_finalize()). A run is
# "done" -- shown as done and offered in the Outputs list -- only if its
# completion verdict is ok; exit status 0 alone is not enough (D-187). An entry
# without a verdict is "failed". Pure.
.sv_app_finished_ok <- function(f) isTRUE(f$result$verdict$ok)

.sv_app_finished_state <- function(f) {
  if (.sv_app_finished_ok(f)) "done" else "failed"
}

.sv_app_finished_reason <- function(f) {
  if (.sv_app_finished_ok(f)) "" else f$result$verdict$reason %||% "no completion verdict"
}

# ---- ClimateNA / SSP climate-scenario tab -----------------------------------
# A character-vector R literal, e.g. c("ssp245", "ssp585"). (.sv_lit quotes the
# elements of a character vector but does not wrap them in c().)
.sv_lit_cvec <- function(x) paste0("c(", paste0('"', x, '"', collapse = ", "), ")")

# The chosen SSPs (default all four).
.sv_app_climatena_ssps <- function(values) {
  s <- values$ssps
  if (!length(s)) c("ssp126", "ssp245", "ssp370", "ssp585") else s
}

# Where the GUI persists a ClimateNA download: a CSV in <project>/parm/weather/,
# keyed by the point so it accumulates and is reusable across sessions. Pure.
.sv_app_climatena_csv_path <- function(settings, values) {
  file.path(settings$parm_dir, "weather",
            sprintf("cna_%s_%s.csv", values$lat %||% 53.6, values$lon %||% -112.85))
}

# The full set of ClimateNA period codes a download should cover. With the
# historic-observed toggle on, the annual `Year_YYYY.ann` files are both the
# observed record AND the change-factor baseline, so the historic period normal
# is skipped; otherwise the SSP futures + the historic normal. Pure.
.sv_app_climatena_target_prds <- function(values) {
  # Without climate change, no SSP futures are needed -- only the historic pull.
  ssps <- if (isTRUE(values$climate_change %||% TRUE))
    .sv_app_climatena_ssps(values) else character(0)
  if (isTRUE(values$use_historic)) {
    y0 <- as.integer(values$hist_y0 %||% 1991L)
    y1 <- as.integer(values$hist_y1 %||% 2020L)
    prds <- c(if (length(ssps))
                sv_climatena_periods(ssps = ssps, historic = NULL),
              sprintf("Year_%d.ann", y0:y1))
  } else {
    prds <- if (length(ssps)) sv_climatena_periods(ssps = ssps) else character(0)
  }
  unique(prds)
}

# Which target periods are not yet in the cached download (drives scan/append).
.sv_app_climatena_missing_prds <- function(existing, target) {
  setdiff(target, existing)
}

# Strip the trailing `result <- sv_run...()` call (and blank lines) off an
# .sv_app_script() result, leaving just the reproducible config-construction
# code. Lets the climate tab reuse the EXACT Build-run config. Pure.
.sv_app_strip_run <- function(script) {
  ln <- strsplit(script, "\n", fixed = TRUE)[[1]]
  trim <- function(x) { while (length(x) && !nzchar(x[length(x)])) x <- x[-length(x)]; x }
  ln <- trim(ln)
  if (length(ln) && grepl("^result <- sv_run", ln[length(ln)])) ln <- ln[-length(ln)]
  trim(ln)
}

# The `obs <- ...` lines: either the deck weather file, or (historic toggle on)
# the ClimateNA historic-year rows reshaped into an observed weather frame. Pure.
.sv_app_climatena_obs_code <- function(values) {
  if (isTRUE(values$use_historic)) {
    c('h <- cna[cna$kind == "historic_year" & cna$variable %in% c("tmin", "tmax", "prec"), ]',
      "obs <- data.frame(year = as.integer(h$period), variable = h$variable,",
      "                  month = h$month, value = h$value)")
  } else {
    sprintf("obs <- file.path(config$parm_dir, %s)",
            # D-135: must NOT default to weather1983-2020.dat -- its year labels are
            # shuffled and it carries -99 sentinels, and this value becomes the
            # change-factor baseline every SSP future is built on.
            .sv_lit(values$observed %||% "weather1901-2025.dat"))
  }
}

# The sv_climate_scenarios() call lines, shared by the display + run scripts. With
# historic observed, the change-factor baseline is the annual years
# (baseline = "historic_year"), passed via deltas; otherwise climatena = cna.
.sv_app_climatena_call <- function(values, quiet = TRUE) {
  seeds <- as.integer(values$seeds %||% c(2L, 3L))
  y0 <- as.integer(values$year0 %||% 2023L)
  y1 <- as.integer(values$year1 %||% 2082L)
  hist <- isTRUE(values$use_historic)
  c(if (hist) 'deltas <- sv_climate_deltas(cna, baseline = "historic_year")' else character(),
    "res <- sv_climate_scenarios(config, observed = obs,",
    sprintf("  years = %d:%d, seeds = %s,", y0, y1, .sv_lit(seeds)),
    sprintf("  %s, ssps = %s,",
            if (hist) "deltas = deltas" else "climatena = cna",
            .sv_lit_cvec(.sv_app_climatena_ssps(values))),
    sprintf("  k_temp = %s, k_precip = %s, block = %s,",
            .sv_lit(values$k_temp %||% 1), .sv_lit(values$k_precip %||% 1),
            as.integer(values$block %||% 1)),
    sprintf("  workers = %s%s)", as.integer(values$workers %||% 2),
            if (quiet) ", quiet = TRUE" else ""))
}

# The R expression for the download's period set (for the display script).
.sv_app_climatena_prd_code <- function(values) {
  ssps <- .sv_lit_cvec(.sv_app_climatena_ssps(values))
  if (isTRUE(values$use_historic)) {
    y0 <- as.integer(values$hist_y0 %||% 1991L)
    y1 <- as.integer(values$hist_y1 %||% 2020L)
    sprintf("c(sv_climatena_periods(ssps = %s, historic = NULL), sprintf(\"Year_%%d.ann\", %d:%d))",
            ssps, y0, y1)
  } else sprintf("sv_climatena_periods(ssps = %s)", ssps)
}

# Equivalent, copy-pasteable R for the full workflow: the Build-run config (reused
# verbatim via .sv_app_script) + ClimateNA download + the SSP ensemble. `build_*`
# are the Build-run tab's values/specs; `values` the climate-tab inputs. Pure.
.sv_app_climatena_script <- function(values = list()) {
  paste(c(
    "# Uses the `config` built on the Build-run tab (build it there first).",
    "",
    "# Download ClimateNA (keyless web API; throttle 10/hr, 100/day).",
    sprintf("cna <- sv_download_climatena(%s, %s, %s,",
            .sv_lit(values$lat %||% 53.6), .sv_lit(values$lon %||% -112.85),
            .sv_lit(values$elev %||% 715)),
    sprintf("  %s)", .sv_app_climatena_prd_code(values)),
    .sv_app_climatena_obs_code(values),
    "",
    "# SSP x seed ensemble on the Build-run config (each member a trajectory).",
    .sv_app_climatena_call(values, quiet = FALSE)),
    collapse = "\n")
}

# (The GUI builds the per-member configs in-process and queues them into the run
# pool -- see ssp_member_configs() in app.R -- so each SSP x seed member shows up
# in the Runs table like a seed-ensemble member. No separate background launcher.)
