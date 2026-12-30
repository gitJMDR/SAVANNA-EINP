# =============================================================================
# arms.R -- the arm runner (ticket A-10, notes/146). Runs the arms of an
# experiment, one directory per arm, each with a CHANGES.md written from the
# staged deck and a STATUS.dcf completion record.
#
#   sv_read_arms()    read and strictly validate an arms folder
#   sv_run_arms()     stage, check and run the named arms
#   sv_arm_status()   one row per arm folder with its recorded status
#
# An arm is one run of an experiment: a named set of deck changes relative to
# the shipped deck, with a resolution, a start, a length and a seed. The runner
# is a thin layer over the package's own run path: every edit goes through an
# sv_config() route (its `params`, its `writers` with the positional writer, or
# one of its arguments), every deck is staged by sv_prepare_run(), and every run
# is launched, judged (.sv_run_verdict()) and archived by .sv_run_many(). It is
# the R port of the Stage 7 Python wrapper, which stays in the review record
# (docs/reviews/Meta review/tools/exp/run_arm.py).
#
# Base R for the deck and the CSV tables; tibble for the returned tables.
# =============================================================================



# Format constants ---------------------------------------------------------

# arms file format, version 1: the exact columns of the two tables
.SV_ARM_COLS  <- c("arm", "experiment", "role", "control", "resolution", "start_year",
                   "months", "seed", "exe", "prediction", "note")
.SV_EDIT_COLS <- c("arm", "op", "file", "key", "value")
.SV_ARM_ROLES <- c("treatment", "matched_control", "positive_control")
.SV_ARM_OPS   <- c("set", "scale", "set_pos", "scale_pos", "replace_file", "option")

# the three builds by their short names (AGENTS.md, "Build and run")
.SV_ARM_EXES <- c(prod    = "build/sav6.exe",
                  checked = "build_checked/sav6.exe",
                  strict  = "build_strict/sav6.exe")

# keys the staging itself writes; an arm sets them through its columns
# (seed, start_year, months) or an option (random_weather, spinup)
.SV_ARM_OWNED <- c("iseed", "nmnths", "nystrt", "nyranwth", "nmranwth", "istatesv",
                   "statesvpath")

# the only lines a no-edit staging may change: the five paths of svpaths.dat
# and the keys above in simcon.prm (run.R, sv_prepare_run() steps 4 and 5)
.SV_ARM_STANDARD <- c(paste("svpaths.dat", c("binpath", "workpath", "parmpath",
                                             "gispath", "outpath")),
                      paste("simcon.prm", .SV_ARM_OWNED))

# the sv_config() arguments an arm may give as an `option` edit: the type of
# value, and the deck lines ("file key") and files the option may change
.SV_ARM_OPTIONS <- list(
  random_weather = list(type  = "logical",
                        keys  = paste("simcon.prm", c("nyranwth", "nmranwth")),
                        files = character()),
  weather_block  = list(type  = "count",
                        keys  = "simcon.prm wthfile",
                        files = c("weather_block.dat", "weather_block.txt")),
  preset         = list(type  = "preset",
                        keys  = c(paste("simcon.prm", c("ipopfix", "ipredmodl", "iburden")),
                                  "cull.prm mgmtfile"),
                        files = "burden.prm"),
  spinup         = list(type  = "logical", keys = "simcon.prm istatesv",  files = character()),
  suckering      = list(type  = "logical", keys = "simcon.prm isuckmodl", files = character()),
  encroach       = list(type  = "logical", keys = "simcon.prm iencroach", files = character()),
  # A-LGH: the audit ledgers (sv_config(ledger = )), written as ledger.prm
  ledger         = list(type  = "ledger",  keys = character(), files = "ledger.prm"),
  # I-20: the ready-made start of 2025; the arm's own column gives the year
  start_from     = list(type  = "start",
                        keys  = paste("mapprm.prm", c("vegmap", "treehtmap", "trcancvmap", "shcancvmap")),
                        files = character()))

# the files sv_prepare_run() swaps by resolution (run.R, step 2): staged name
# -> the shipped variant it is a copy of
.sv_arm_swaps <- function(resolution) .sv_grid_files(resolution)   # grid.R, the one list

# the variant files of every resolution (never edited directly: the swap
# copies them over the live names, so an edit to one is not what the model reads)
# a function, not a value: grid.R is read after this file when the package is built
.sv_arm_variants <- function() tolower(unname(c(.sv_arm_swaps(100), .sv_arm_swaps(500))))



# Small helpers ------------------------------------------------------------

# stop with a header and one bullet per problem (cli; braces in deck text are
# escaped so cli does not read them as glue)
.sv_arm_abort <- function(header, problems = character()) {
  esc <- function(s) gsub("\\}", "}}", gsub("\\{", "{{", s))
  cli::cli_abort(c(esc(header), stats::setNames(esc(problems), rep("x", length(problems)))),
                 call = NULL)
}

# a whole number written as text, or NA
.sv_arm_whole <- function(s) {
  v <- suppressWarnings(as.numeric(s))
  if (length(v) != 1L || is.na(v) || ! is.finite(v) || v != trunc(v)) NA_integer_
  else as.integer(v)
}

# md5 of a character string (written as bytes, so the same on every machine)
.sv_arm_md5_text <- function(s) {
  f <- tempfile()
  on.exit(unlink(f), add = TRUE)
  writeBin(charToRaw(enc2utf8(s)), f)
  unname(tools::md5sum(f))
}

# why a repo-relative path is not acceptable, or NULL: absolute paths and paths
# that climb out of the repo are refused
.sv_arm_path_problem <- function(p) {
  if (grepl("^([A-Za-z]:|[/\\\\~])", p)) return("is an absolute path (give it relative to the repo)")
  depth <- 0L
  for (s in strsplit(p, "[/\\\\]+")[[1]]) {
    if (s == "..") depth <- depth - 1L
    else if (! s %in% c("", ".")) depth <- depth + 1L
    if (depth < 0L) return("leaves the repo (a '..' climbs above its root)")
  }
  NULL
}

# the repo root above an arms folder: the first folder up holding parm/simcon.prm
.sv_arm_root <- function(dir) {
  d <- normalizePath(dir, winslash = "/", mustWork = TRUE)
  repeat {
    if (file.exists(file.path(d, "parm", "simcon.prm"))) return(d)
    up <- dirname(d)
    if (identical(up, d))
      .sv_arm_abort(sprintf("No SAVANNA repo above the arms folder '%s'.", dir),
                    "Pass `root =` (the folder holding parm/, gis/ and statesv/).")
    d <- up
  }
}

# the executable an arm names: a short build name or a repo-relative path
.sv_arm_exe <- function(root, exe) {
  rel <- if (exe %in% names(.SV_ARM_EXES)) .SV_ARM_EXES[[exe]] else exe
  file.path(root, rel)
}

# the shipped file a staged deck file is a copy of (its resolution variant for
# the four swapped files)
.sv_arm_source <- function(parm_dir, file, resolution) {
  sw <- .sv_arm_swaps(resolution)
  file.path(parm_dir, if (file %in% names(sw)) sw[[file]] else file)
}

# the start state an arm's staging copies: the two files, and their names under statesv/
.sv_arm_state <- function(x, arm, edits) {
  ready <- any(edits$arm == arm$arm & edits$op == "option" & edits$key == "start_from")
  names <- if (ready) c("start_2025/statesvout.bin", "start_2025/statesvout.hdr")
           else sprintf("statesvout%d.%s", as.integer(arm$resolution), c("bin", "hdr"))
  list(files = file.path(x$root, "statesv", names), names = names)
}

# an option's value from its text (validated already by .sv_arm_validate())
.sv_arm_option_value <- function(key, value) {
  switch(.SV_ARM_OPTIONS[[key]]$type,
         logical = as.logical(toupper(value)),
         count   = .sv_arm_whole(value),
         start   = .sv_arm_whole(value),
         preset  = value,
         ledger  = .sv_arm_ledger_value(value))
}

# The `ledger` option's text as sv_config(ledger = ) takes it: "TRUE" (all
# three accounts, the deck's diagnostic cell only); the letters of the
# accounts ("cn"); or the lines of ledger.prm separated by ";" ("accounts cn;
# cell 27 4; cell 12 12"). The result is checked by .sv_check_ledger_option(),
# so an arm accepts exactly the settings sv_config() accepts, and stops with
# its message otherwise.
.sv_arm_ledger_value <- function(value) {
  v <- trimws(value)
  if (toupper(v) == "TRUE") return(TRUE)
  if (toupper(v) == "FALSE") .sv_check_ledger_option(FALSE)    # stops with sv_config()'s message
  parts <- trimws(strsplit(v, ";", fixed = TRUE)[[1]])
  parts <- parts[nzchar(parts)]
  if (! length(parts)) stop("ledger: the value is empty", call. = FALSE)
  if (length(parts) == 1L && grepl("^[A-Za-z]+$", parts)) {
    spec <- list(accounts = parts)
  } else {
    acc <- NULL; rows <- numeric(); cols <- numeric()
    for (p in parts) {
      tok <- strsplit(p, "[[:space:]]+")[[1]]
      if (tok[1] == "accounts" && length(tok) == 2L) {
        if (! is.null(acc)) stop("ledger: `accounts` given twice", call. = FALSE)
        acc <- tok[2]
      } else if (tok[1] == "cell" && length(tok) == 3L) {
        rc <- suppressWarnings(as.numeric(tok[2:3]))
        rows <- c(rows, rc[1]); cols <- c(cols, rc[2])
      } else {
        stop(sprintf("ledger: '%s' is neither 'accounts <letters>' nor 'cell <row> <col>'", p), call. = FALSE)
      }
    }
    spec <- list(accounts = acc, cells = data.frame(row = rows, col = cols))
  }
  .sv_check_ledger_option(spec)
  spec
}

# two deck values the same (numbers to 1e-9 relative, else as trimmed text)
.sv_arm_same_value <- function(a, b) {
  if (is.null(a) || is.null(b)) return(FALSE)
  if (is.numeric(a) && is.numeric(b))
    return(length(a) == length(b) &&
             all(abs(a - b) <= 1e-9 * pmax(1, abs(a), abs(b))))
  identical(trimws(as.character(a)), trimws(as.character(b)))
}

# a deck value as one line of text
.sv_arm_fmt_value <- function(v) {
  if (is.null(v)) return("(absent)")
  if (is.character(v)) paste(v, collapse = " ")
  else paste(trimws(formatC(v, format = "fg", digits = 12, drop0trailing = TRUE, width = 1L)),
             collapse = " ")
}

# a deck line for CHANGES.md: ASCII, whitespace squeezed, cut to `width`
.sv_arm_show <- function(x, width = 110L) {
  x <- iconv(x, "latin1", "ASCII", sub = "?")
  x <- gsub("`", "'", gsub("[[:space:]]+", " ", trimws(x)))
  ifelse(nchar(x) > width, paste0(substr(x, 1L, width - 3L), "..."), x)
}



# Reading and validating an arms folder ------------------------------------

# one of the two tables, all columns as text; unknown and missing columns refused
.sv_arm_read_csv <- function(path, cols) {
  if (! file.exists(path))
    .sv_arm_abort(sprintf("%s is missing from the arms folder '%s'.", basename(path),
                          dirname(path)))
  df <- tryCatch(
    utils::read.csv(path, colClasses = "character", na.strings = character(),
                    check.names = FALSE, strip.white = TRUE, fileEncoding = "UTF-8-BOM"),
    error = function(e) .sv_arm_abort(sprintf("%s could not be read as a CSV table.", basename(path)),
                                      conditionMessage(e)))
  unknown <- setdiff(names(df), cols)
  missing <- setdiff(cols, names(df))
  if (length(unknown) || length(missing))
    .sv_arm_abort(sprintf("%s does not have the columns of arms format version 1.", basename(path)),
                  c(if (length(unknown)) sprintf("unknown column(s): %s", paste(unknown, collapse = ", ")),
                    if (length(missing)) sprintf("missing column(s): %s", paste(missing, collapse = ", ")),
                    sprintf("expected exactly: %s", paste(cols, collapse = ", "))))
  df[cols]
}

# The canonical text of what an arm asks for, without its seed: the columns the
# staging uses and its edits in a fixed order. Two arms with the same request
# and seed stage identical decks.
.sv_arm_request <- function(arm, edits) {
  ed <- edits[edits$arm == arm$arm, , drop = FALSE]
  ed <- ed[order(ed$op, tolower(ed$file), tolower(ed$key), ed$value), , drop = FALSE]
  paste(c(sprintf("resolution=%s start_year=%s months=%s exe=%s", arm$resolution,
                  arm$start_year, arm$months, arm$exe),
          sprintf("%s|%s|%s|%s", ed$op, tolower(ed$file), tolower(ed$key), ed$value)),
        collapse = "\n")
}

# how an arm asks for the audit ledgers, for STATUS.dcf's Ledger field: the
# option and its value, an edit of ledger.prm, or neither (A-LGH). The request
# fingerprint covers it already; this is the readable record.
.sv_arm_ledger_record <- function(arm, edits) {
  ed  <- edits[edits$arm == arm, , drop = FALSE]
  opt <- ed$value[ed$op == "option" & ed$key == "ledger"]
  rep <- ed[ed$op != "option" & tolower(ed$file) == "ledger.prm", , drop = FALSE]
  if (length(opt)) sprintf("option ledger = %s", opt[1])
  else if (nrow(rep) && rep$op[1] == "replace_file") sprintf("ledger.prm by a replace_file edit (%s)", rep$value[1])
  else if (nrow(rep)) sprintf("ledger.prm by a %s edit (key %s, value %s)", rep$op[1], rep$key[1], rep$value[1])
  else "not asked for (no ledger option, no edit of ledger.prm)"
}

# the fingerprint of an arm's request with its seed, kept in STATUS.dcf
# (`Request`) so a complete folder is reused only for the same request
.sv_arm_request_id <- function(arm, edits) {
  a <- lapply(arm, as.character)
  .sv_arm_md5_text(paste0(.sv_arm_request(a, edits), "\nseed=", a$seed))
}

# the md5 of a set of files as one value: the md5 of their sorted
# "name:md5" lines (a missing file reads "name:missing")
.sv_arm_md5_files <- function(paths, names = basename(paths)) {
  m <- ifelse(file.exists(paths), unname(tools::md5sum(paths)), "missing")
  o <- order(names)
  .sv_arm_md5_text(paste(sprintf("%s:%s", names[o], m[o]), collapse = "\n"))
}

# The four parts of an arm's fingerprint, recorded in STATUS.dcf so a complete
# folder is reused only while all four still hold (A-10 review):
#   Request  the arm's columns, seed and edits (.sv_arm_request_id())
#   ExeMd5   the executable it names
#   DeckMd5  every shipped deck file the staging copies (all of parm/, the
#            resolution variants included), plus each file a replace_file
#            edit copies in
#   StateMd5 the start-up state the staging copies (statesvout<res>.bin and
#            .hdr; with the option start_from those of statesv/start_2025), or
#            "none (cold start)" when the arm sets spinup = FALSE
.SV_ARM_PRINT <- c(Request = "request (its row or edits in the arms tables)",
                   ExeMd5 = "executable", DeckMd5 = "deck (parm/ or a replacement file)",
                   StateMd5 = "state file (statesv/)")
.sv_arm_fingerprint <- function(x, arm, edits) {
  ed   <- edits[edits$arm == arm$arm, , drop = FALSE]
  parm <- file.path(x$root, "parm")
  f    <- list.files(parm, full.names = TRUE)
  f    <- f[! dir.exists(f)]
  rep  <- ed$value[ed$op == "replace_file"]
  deck <- .sv_arm_md5_files(c(f, file.path(x$root, rep)),
                            c(paste0("parm/", basename(f)), rep))
  cold <- any(ed$op == "option" & ed$key == "spinup" & toupper(ed$value) == "FALSE")
  st   <- .sv_arm_state(x, arm, edits)
  exe  <- .sv_arm_exe(x$root, as.character(arm$exe))
  c(Request  = .sv_arm_request_id(arm, edits),
    ExeMd5   = if (file.exists(exe)) unname(tools::md5sum(exe)) else "missing",
    DeckMd5  = deck,
    StateMd5 = if (cold) "none (cold start)" else .sv_arm_md5_files(st$files, st$names))
}

# Check both tables; stop listing every problem (each naming its row), or
# return the arms table with typed columns. Nothing is staged or run here.
.sv_arm_validate <- function(x) {
  arms  <- as.data.frame(lapply(x$arms,  as.character), stringsAsFactors = FALSE)
  edits <- as.data.frame(lapply(x$edits, as.character), stringsAsFactors = FALSE)
  for (tb in list(list(arms, .SV_ARM_COLS, "arms.csv"), list(edits, .SV_EDIT_COLS, "arm_edits.csv")))
    if (! identical(sort(names(tb[[1]])), sort(tb[[2]])))
      .sv_arm_abort(sprintf("%s does not have the columns of arms format version 1.", tb[[3]]),
                    sprintf("expected exactly: %s", paste(tb[[2]], collapse = ", ")))
  root <- x$root
  bad  <- character()
  # arms.csv data row i is line i + 1 of the file (line 1 is the header)
  at <- function(i) sprintf("arms.csv line %d (arm '%s')", i + 1L, arms$arm[i])
  ate <- function(i) sprintf("arm_edits.csv line %d (arm '%s', op '%s')", i + 1L,
                             edits$arm[i], edits$op[i])

  ## arms.csv, row by row --------------------------------------------------

  if (! nrow(arms)) bad <- c(bad, "arms.csv has no arms")
  dup <- unique(arms$arm[duplicated(arms$arm)])
  for (d in dup)
    bad <- c(bad, sprintf("arms.csv lines %s: the arm name '%s' is used more than once",
                          paste(which(arms$arm == d) + 1L, collapse = ", "), d))
  for (i in seq_len(nrow(arms))) {
    a <- arms[i, ]
    if (! nzchar(a$arm)) bad <- c(bad, sprintf("arms.csv line %d: the arm name is empty", i + 1L))
    else if (! grepl("^[A-Za-z0-9_]+$", a$arm))
      bad <- c(bad, sprintf("%s: an arm name may hold only letters, digits and underscores", at(i)))
    if (! nzchar(a$experiment)) bad <- c(bad, sprintf("%s: experiment is empty", at(i)))
    if (! a$role %in% .SV_ARM_ROLES)
      bad <- c(bad, sprintf("%s: unknown role '%s' (use %s)", at(i), a$role,
                            paste(.SV_ARM_ROLES, collapse = ", ")))
    # the control: empty for a matched control; for the others, an arm of the
    # same experiment whose role is matched_control
    if (a$role == "matched_control" && nzchar(a$control))
      bad <- c(bad, sprintf("%s: a matched control names no control (control is '%s')", at(i), a$control))
    if (a$role %in% c("treatment", "positive_control")) {
      j <- match(a$control, arms$arm)
      if (! nzchar(a$control))
        bad <- c(bad, sprintf("%s: a %s needs a control (the name of its matched control arm)",
                              at(i), a$role))
      else if (is.na(j))
        bad <- c(bad, sprintf("%s: control '%s' names no arm in arms.csv", at(i), a$control))
      else if (arms$role[j] != "matched_control")
        bad <- c(bad, sprintf("%s: control '%s' is a %s, not a matched_control", at(i),
                              a$control, arms$role[j]))
      else if (arms$experiment[j] != a$experiment)
        bad <- c(bad, sprintf("%s: control '%s' belongs to experiment '%s', not '%s'", at(i),
                              a$control, arms$experiment[j], a$experiment))
    }
    # the numbers
    if (! nzchar(a$resolution)) bad <- c(bad, sprintf("%s: resolution is missing", at(i)))
    else if (! isTRUE(.sv_arm_whole(a$resolution) %in% c(100L, 500L)))
      bad <- c(bad, sprintf("%s: resolution must be 100 or 500 (got '%s')", at(i), a$resolution))
    if (! nzchar(a$start_year)) bad <- c(bad, sprintf("%s: start_year is missing", at(i)))
    else if (is.na(.sv_arm_whole(a$start_year)) || .sv_arm_whole(a$start_year) < 1L)
      bad <- c(bad, sprintf("%s: start_year must be a whole year (got '%s')", at(i), a$start_year))
    if (! nzchar(a$months)) bad <- c(bad, sprintf("%s: months is missing", at(i)))
    else if (is.na(.sv_arm_whole(a$months)) || .sv_arm_whole(a$months) < 1L)
      bad <- c(bad, sprintf("%s: months must be a whole number, 1 or more (got '%s')", at(i), a$months))
    if (! nzchar(a$seed)) bad <- c(bad, sprintf("%s: seed is missing", at(i)))
    else if (is.na(.sv_arm_whole(a$seed)) || .sv_arm_whole(a$seed) < 0L || .sv_arm_whole(a$seed) == 1L)
      bad <- c(bad, sprintf("%s: seed must be 0 or a whole number of 2 or more (got '%s')", at(i), a$seed))
    # the executable: a build name or a repo-relative path
    if (! nzchar(a$exe)) bad <- c(bad, sprintf("%s: exe is missing (prod, checked, strict, or a path)", at(i)))
    else if (! a$exe %in% names(.SV_ARM_EXES)) {
      pp <- .sv_arm_path_problem(a$exe)
      if (! is.null(pp)) bad <- c(bad, sprintf("%s: exe '%s' %s", at(i), a$exe, pp))
    }
    # the prediction: required except for a matched control; a file in the repo
    if (! nzchar(a$prediction) && a$role %in% c("treatment", "positive_control"))
      bad <- c(bad, sprintf("%s: a %s needs a prediction (where it was written before the run)",
                            at(i), a$role))
    if (nzchar(a$prediction)) {
      pf <- sub("#.*$", "", a$prediction)
      pp <- .sv_arm_path_problem(pf)
      if (! is.null(pp)) bad <- c(bad, sprintf("%s: prediction '%s' %s", at(i), a$prediction, pp))
      else if (! is.null(root) && ! file.exists(file.path(root, pf)))
        bad <- c(bad, sprintf("%s: prediction file '%s' does not exist", at(i), pf))
    }
  }

  ## arm_edits.csv, row by row ---------------------------------------------

  for (i in seq_len(nrow(edits))) {
    e <- edits[i, ]
    if (! e$arm %in% arms$arm)
      bad <- c(bad, sprintf("%s: the edit is for arm '%s', which is not in arms.csv", ate(i), e$arm))
    if (! e$op %in% .SV_ARM_OPS) {
      bad <- c(bad, sprintf("%s: unknown op '%s' (use %s)", ate(i), e$op,
                            paste(.SV_ARM_OPS, collapse = ", ")))
      next
    }
    plain_file <- grepl("^[A-Za-z0-9._-]+$", e$file)
    if (e$op == "option") {
      if (nzchar(e$file)) bad <- c(bad, sprintf("%s: an option names no file (file is '%s')", ate(i), e$file))
      spec <- .SV_ARM_OPTIONS[[e$key]]
      if (is.null(spec)) {
        bad <- c(bad, sprintf("%s: unknown option '%s' (use %s)", ate(i), e$key,
                              paste(names(.SV_ARM_OPTIONS), collapse = ", ")))
        next
      }
      if (spec$type == "ledger") {
        why <- tryCatch({ .sv_arm_ledger_value(e$value); NULL }, error = function(err) conditionMessage(err))
        if (! is.null(why))
          bad <- c(bad, sprintf("%s: option ledger cannot take the value '%s' (%s). Give TRUE, the account letters (e.g. cnw), or ledger.prm lines separated by ';' (e.g. 'accounts cn; cell 27 4')",
                                ate(i), e$value, why))
        next
      }
      ok <- switch(spec$type,
                   logical = toupper(e$value) %in% c("TRUE", "FALSE"),
                   count   = isTRUE(.sv_arm_whole(e$value) >= 1L),
                   start   = isTRUE(.sv_arm_whole(e$value) == 2025L),
                   preset  = e$value %in% .sv_scenario_presets)
      if (! ok)
        bad <- c(bad, sprintf("%s: option %s cannot take the value '%s' (%s)", ate(i), e$key, e$value,
                              switch(spec$type, logical = "TRUE or FALSE",
                                     count = "a whole number, 1 or more",
                                     start = "2025",
                                     preset = paste(.sv_scenario_presets, collapse = ", "))))
      else if (spec$type == "start" && e$arm %in% arms$arm) {
        a <- arms[match(e$arm, arms$arm), ]
        if (nzchar(a$start_year) && ! isTRUE(.sv_arm_whole(a$start_year) == 2025L))
          bad <- c(bad, sprintf("%s: option start_from = 2025 needs start_year 2025 in arms.csv (got '%s')", ate(i), a$start_year))
        if (nzchar(a$resolution) && ! isTRUE(.sv_arm_whole(a$resolution) == 100L))
          bad <- c(bad, sprintf("%s: option start_from = 2025 needs resolution 100 in arms.csv (got '%s'); there is no state of December 2024 at 500 m", ate(i), a$resolution))
      }
      next
    }
    # the deck-file ops: a plain file name in the deck
    if (! nzchar(e$file)) { bad <- c(bad, sprintf("%s: file is missing", ate(i))); next }
    if (! plain_file) {
      pp <- .sv_arm_path_problem(e$file)
      bad <- c(bad, sprintf("%s: file '%s' must be a deck file name with no folder%s", ate(i), e$file,
                            if (is.null(pp)) "" else paste0("; it ", pp)))
      next
    }
    if (tolower(e$file) == "svpaths.dat")
      bad <- c(bad, sprintf("%s: svpaths.dat is written by the staging and cannot be edited", ate(i)))
    if (tolower(e$file) %in% .sv_arm_variants())
      bad <- c(bad, sprintf("%s: %s is a resolution variant that the staging copies over the live file; edit the live name instead",
                            ate(i), e$file))
    if (e$op == "replace_file") {
      if (tolower(e$file) == "simcon.prm")
        bad <- c(bad, sprintf("%s: simcon.prm cannot be replaced (the staging writes into it); use set", ate(i)))
      if (nzchar(e$key)) bad <- c(bad, sprintf("%s: replace_file takes no key (key is '%s')", ate(i), e$key))
      if (! nzchar(e$value)) { bad <- c(bad, sprintf("%s: value (the replacement file) is missing", ate(i))); next }
      pp <- .sv_arm_path_problem(e$value)
      if (! is.null(pp)) bad <- c(bad, sprintf("%s: replacement '%s' %s", ate(i), e$value, pp))
      else if (! is.null(root) && ! file.exists(file.path(root, e$value)))
        bad <- c(bad, sprintf("%s: replacement file '%s' does not exist", ate(i), e$value))
      next
    }
    if (! nzchar(e$key)) bad <- c(bad, sprintf("%s: key is missing", ate(i)))
    if (! nzchar(e$value)) bad <- c(bad, sprintf("%s: value is missing", ate(i)))
    if (e$op %in% c("set", "scale") && tolower(e$file) == "simcon.prm" && tolower(e$key) %in% .SV_ARM_OWNED)
      bad <- c(bad, sprintf("%s: %s is set by the staging; use the arm's seed, start_year or months column, or the random_weather or spinup option",
                            ate(i), e$key))
    if (e$op %in% c("scale", "scale_pos") && nzchar(e$value) &&
        is.na(suppressWarnings(as.numeric(e$value))))
      bad <- c(bad, sprintf("%s: a scale factor must be a number (got '%s')", ate(i), e$value))
  }

  ## edits that collide within an arm --------------------------------------

  if (nrow(edits)) {
    target <- ifelse(edits$op == "option", paste("option", tolower(edits$key)),
              ifelse(edits$op == "replace_file", paste("file", tolower(edits$file)),
                     paste("value", tolower(edits$file), tolower(edits$key))))
    hit <- duplicated(paste(edits$arm, target)) | duplicated(paste(edits$arm, target), fromLast = TRUE)
    for (k in unique(paste(edits$arm, target)[hit]))
      bad <- c(bad, sprintf("arm_edits.csv lines %s: more than one edit of the same thing (%s)",
                            paste(which(paste(edits$arm, target) == k) + 1L, collapse = ", "), k))
    # a replaced file cannot also be edited (the replacement is copied last)
    rep_files <- unique(paste(edits$arm, tolower(edits$file))[edits$op == "replace_file"])
    clash <- which(edits$op != "replace_file" & edits$op != "option" &
                     paste(edits$arm, tolower(edits$file)) %in% rep_files)
    for (i in clash)
      bad <- c(bad, sprintf("%s: %s is also replaced by a replace_file edit of this arm", ate(i), edits$file[i]))
    # the ledger option writes ledger.prm; an edit of ledger.prm in the same
    # arm (replace_file, which the staging would copy over it) could disagree
    # with the option, so the arm gives one or the other
    ledger_arms <- unique(edits$arm[edits$op == "option" & edits$key == "ledger"])
    both <- which(edits$op != "option" & tolower(edits$file) == "ledger.prm" & edits$arm %in% ledger_arms)
    for (i in both)
      bad <- c(bad, sprintf("%s: this arm switches the ledgers on with option ledger, which writes ledger.prm, and also edits ledger.prm; the two could disagree, so give one or the other",
                            ate(i)))
  }

  ## arms of one experiment that would stage the same deck -----------------

  if (! length(bad)) {
    req <- vapply(seq_len(nrow(arms)), function(i) .sv_arm_request(arms[i, ], edits), character(1))
    for (ex in unique(arms$experiment)) {
      ii <- which(arms$experiment == ex)
      for (p in seq_along(ii)) for (q in seq_along(ii)) if (p < q) {
        i <- ii[p]; j <- ii[q]
        if (req[i] != req[j]) next
        if (arms$seed[i] == arms$seed[j]) {
          bad <- c(bad, sprintf("arms.csv lines %d and %d: arms '%s' and '%s' of experiment '%s' would stage identical decks",
                                i + 1L, j + 1L, arms$arm[i], arms$arm[j], ex))
          next
        }
        # they differ only by seed: allowed when declared as replicates by seed
        # (one names the other as its control, or both name the same control)
        declared <- arms$control[i] == arms$arm[j] || arms$control[j] == arms$arm[i] ||
          (nzchar(arms$control[i]) && arms$control[i] == arms$control[j])
        if (! declared)
          bad <- c(bad, sprintf("arms.csv lines %d and %d: arms '%s' and '%s' of experiment '%s' differ only by seed but are not declared replicates (name one as the other's control, or give both the same control)",
                                i + 1L, j + 1L, arms$arm[i], arms$arm[j], ex))
      }
    }
  }

  if (length(bad))
    .sv_arm_abort(sprintf("The arms folder '%s' is not valid (%d problem%s); nothing was staged or run.",
                          x$dir %||% "(in memory)", length(bad), if (length(bad) == 1L) "" else "s"),
                  bad)

  tibble::tibble(
    arm        = arms$arm,
    experiment = arms$experiment,
    role       = arms$role,
    control    = arms$control,
    resolution = vapply(arms$resolution, .sv_arm_whole, integer(1), USE.NAMES = FALSE),
    start_year = vapply(arms$start_year, .sv_arm_whole, integer(1), USE.NAMES = FALSE),
    months     = vapply(arms$months,     .sv_arm_whole, integer(1), USE.NAMES = FALSE),
    seed       = vapply(arms$seed,       .sv_arm_whole, integer(1), USE.NAMES = FALSE),
    exe        = arms$exe,
    prediction = arms$prediction,
    note       = arms$note)
}

#' Read an arms folder
#'
#' Reads and strictly validates the two tables that define the arms of one or
#' more experiments (arms file format, version 1; ticket A-10, `notes/146`).
#' An **arm** is one run of an experiment: a named set of deck changes relative
#' to the shipped deck, with a resolution, a start, a length and a seed. The
#' folder holds two flat CSV tables, readable in R or a spreadsheet:
#'
#' \describe{
#'   \item{`arms.csv`}{one row per arm, with exactly these columns: `arm`
#'     (unique; letters, digits and underscores), `experiment`, `role`
#'     (`treatment`, `matched_control` or `positive_control`), `control` (the
#'     arm name of this arm's matched control, in the same experiment; empty
#'     for a matched control), `resolution` (100 or 500), `start_year`,
#'     `months`, `seed`, `exe` (`prod`, `checked`, `strict` or a repo-relative
#'     path), `prediction` (a repo-relative pointer, optionally with a
#'     `#section`, to where the prediction was written before the run; the file
#'     must exist; may be empty only for a matched control) and `note`.}
#'   \item{`arm_edits.csv`}{zero or more rows per arm, with exactly the columns
#'     `arm`, `op`, `file`, `key`, `value`. The ops:
#'     \itemize{
#'       \item `set`: set the namelist key `key` of deck file `file` to `value`
#'         (numbers separated by spaces for a vector; a quoted value for text).
#'       \item `scale`: multiply that namelist value by the factor `value`.
#'       \item `set_pos`: set the value(s) on the line of positional file `file`
#'         whose text contains the tag `key` (see [sv_set_pos()]); the tag must
#'         match exactly one line.
#'       \item `scale_pos`: multiply every value on that line by `value`.
#'       \item `replace_file`: replace deck file `file` with the repo-relative
#'         file `value` (`key` empty).
#'       \item `option`: an [sv_config()] argument, `key` one of
#'         `random_weather`, `weather_block`, `preset`, `spinup`, `suckering`,
#'         `encroach`, `ledger`, `start_from` (`file` empty).
#'     }
#'     The `ledger` option switches on the audit ledgers ([sv_read_ledger()])
#'     as `sv_config(ledger = )` does, and writes the same `ledger.prm`. Its
#'     value is `TRUE` (all three accounts, the deck's diagnostic cell only),
#'     the letters of the accounts (`cnw`, `cn`, `n`, ...), or the lines of
#'     `ledger.prm` separated by `;` (`accounts cn; cell 27 4; cell 12 12`:
#'     at most three hand-budget cells besides the diagnostic cell, in the
#'     deck's numbering). An arm that sets the option and also edits
#'     `ledger.prm` (for example by `replace_file`) is refused, since the two
#'     could disagree. The run's `MANIFEST.dcf` then says
#'     `Ledger: on: ... (written by sv_config(ledger))`, and `STATUS.dcf`
#'     records the setting in its `Ledger` field.
#'     The `start_from` option (value `2025`) gives an arm the ready-made start of
#'     2025 of [sv_config()]: the state of December 2024 in `statesv/start_2025` and
#'     the vegetation maps of 2023. Its row in `arms.csv` must then have
#'     `start_year` 2025 and `resolution` 100. An arm that begins in 2025 or later
#'     without a state that fits fails at staging.
#'     The keys the staging writes (`iseed`, `nmnths`, `nystrt`, `nyranwth`,
#'     `nmranwth`, `istatesv`, `statesvpath`) are set through the arm's
#'     columns or an option, not by `set`.}
#' }
#'
#' Validation stops before anything is staged, naming the row, on: a duplicate
#' arm name; an unknown column, role, op or option; a control that names no
#' arm, or names an arm that is not a matched control of the same experiment; a
#' treatment or positive control without a control or a prediction; an
#' absolute path or one leaving the repo; an edit for an arm that does not
#' exist; a missing or non-numeric required field; an option value the
#' option does not take; two edits of the same thing in one arm; the `ledger`
#' option together with an edit of `ledger.prm`; and two arms of one
#' experiment that would stage identical decks.
#' Two arms that differ only by their seed are allowed only as declared
#' replicates: one names the other as its control, or both name the same
#' control. Whether a key exists in the deck is checked when the arm is staged
#' ([sv_run_arms()]), where a missing key fails that arm alone.
#'
#' @param dir The arms folder.
#' @param root The repo root that every path in the tables is relative to
#'   (the folder holding `parm/`, `gis/`, `statesv/` and the builds). `NULL`
#'   (default): the first folder above `dir` that holds `parm/simcon.prm`.
#' @return An `sv_arms` object: a list with `dir`, `root`, `arms` (a tibble,
#'   one row per arm, numbers as integers) and `edits` (a tibble of the edits,
#'   as text).
#' @examples
#' \dontrun{
#'   arms <- sv_read_arms("analysis/arms/A10")
#'   arms$arms
#' }
#' @seealso [sv_run_arms()], [sv_arm_status()]
#' @export
sv_read_arms <- function(dir, root = NULL) {
  if (! dir.exists(dir)) .sv_arm_abort(sprintf("The arms folder '%s' does not exist.", dir))
  dir  <- normalizePath(dir, winslash = "/")
  root <- if (is.null(root)) .sv_arm_root(dir) else normalizePath(root, winslash = "/", mustWork = TRUE)
  x <- structure(list(dir   = dir,
                      root  = root,
                      arms  = .sv_arm_read_csv(file.path(dir, "arms.csv"), .SV_ARM_COLS),
                      edits = .sv_arm_read_csv(file.path(dir, "arm_edits.csv"), .SV_EDIT_COLS)),
                 class = "sv_arms")
  x$arms  <- .sv_arm_validate(x)
  x$edits <- tibble::as_tibble(x$edits)
  x
}

#' @export
print.sv_arms <- function(x, ...) {
  cat(sprintf("<sv_arms> %d arm(s) in %d experiment(s), %d edit(s)\n", nrow(x$arms),
              length(unique(x$arms$experiment)), nrow(x$edits)))
  cat(sprintf("  folder: %s\n  root:   %s\n", x$dir, x$root))
  for (i in seq_len(nrow(x$arms)))
    cat(sprintf("  %-24s %-18s %-16s %d m, %d from %d, seed %d, %s\n", x$arms$arm[i],
                x$arms$experiment[i], x$arms$role[i], x$arms$resolution[i], x$arms$months[i],
                x$arms$start_year[i], x$arms$seed[i], x$arms$exe[i]))
  invisible(x)
}



# Building an arm's configuration ------------------------------------------

# a writers-hook that copies a repo file over a staged deck file, byte for byte
.sv_arm_copy_writer <- function(src, file) {
  force(src); force(file)
  function(parm_dir) {
    if (! file.copy(src, file.path(parm_dir, file), overwrite = TRUE))
      stop(sprintf("could not copy %s over the staged %s", src, file), call. = FALSE)
    invisible(parm_dir)
  }
}

# The sv_config() of one arm. Every edit goes through an sv_config() route:
# set/scale through `params`; set_pos/scale_pos through `writers` with the
# positional writer (sv_pos_override()); replace_file through a copying
# writer; an option as the sv_config() argument of that name. Errors (a file
# or key not in the deck, a tag that is not on exactly one line) stop the arm.
.sv_arm_config <- function(x, arm, edits, runs_dir) {
  parm <- file.path(x$root, "parm")
  exe  <- .sv_arm_exe(x$root, arm$exe)
  if (! file.exists(exe)) stop(sprintf("the executable %s is not built", exe), call. = FALSE)
  params <- list(); writers <- list(); opts <- list()
  for (i in seq_len(nrow(edits))) {
    e <- edits[i, ]
    if (e$op == "option") { opts[[e$key]] <- .sv_arm_option_value(e$key, e$value); next }
    if (e$op == "replace_file") {
      writers <- c(writers, list(.sv_arm_copy_writer(file.path(x$root, e$value), e$file)))
      next
    }
    src <- .sv_arm_source(parm, e$file, arm$resolution)
    if (! file.exists(src)) stop(sprintf("%s is not a file in the deck", e$file), call. = FALSE)
    if (e$op %in% c("set", "scale")) {
      cur <- sv_get_parm(sv_read_parm(src), e$key)
      if (is.null(cur)) stop(sprintf("the key %s is not in %s", e$key, e$file), call. = FALSE)
      val <- if (e$op == "set") .sv_parse_value(e$value)
             else if (! is.numeric(cur)) stop(sprintf("%s in %s is not a number, so it cannot be scaled",
                                                      e$key, e$file), call. = FALSE)
             else cur * as.numeric(e$value)
      params[[e$file]][[e$key]] <- val
    } else {
      n_hit <- sum(grepl(e$key, readLines(src, warn = FALSE), fixed = TRUE, useBytes = TRUE))
      if (n_hit != 1L)
        stop(sprintf("the tag '%s' is on %d lines of %s (it must be on exactly one)", e$key, n_hit, e$file),
             call. = FALSE)
      val <- if (e$op == "set_pos") .sv_parse_value(e$value)
             else sv_get_pos(src, e$key) * as.numeric(e$value)
      writers <- c(writers, list(sv_pos_override(e$file, e$key, val)))
    }
  }
  args <- list(scenario    = arm$arm,
               seed        = arm$seed,
               parm_dir    = parm,
               gis_dir     = file.path(x$root, "gis"),
               exe         = exe,
               statesv_dir = file.path(x$root, "statesv"),
               runs_dir    = runs_dir,
               resolution  = arm$resolution,
               horizon     = arm$months,
               start_year  = arm$start_year,
               params      = params,
               writers     = writers)
  do.call(sv_config, c(args, opts))
}



# Line differences ---------------------------------------------------------

# The changes between two versions of a file, as records list(old_at, new_at)
# of line numbers: a changed line is one record with one line each side; an
# insertion or deletion that cannot be paired is one block record. Common
# leading and trailing lines are dropped first; the middle is aligned by the
# longest common subsequence when it is small, else paired by position (equal
# lengths) or kept as one block.
.sv_arm_diff <- function(old, new) {
  n_old <- length(old); n_new <- length(new)
  lim <- min(n_old, n_new)
  p <- 0L
  while (p < lim && old[p + 1L] == new[p + 1L]) p <- p + 1L
  s <- 0L
  while (s < lim - p && old[n_old - s] == new[n_new - s]) s <- s + 1L
  io <- seq.int(p + 1L, length.out = n_old - p - s)
  jn <- seq.int(p + 1L, length.out = n_new - p - s)
  if (! length(io) && ! length(jn)) return(list())
  if (length(io) && length(jn) && as.numeric(length(io)) * length(jn) <= 4e5) {
    m <- .sv_arm_lcs(old[io], new[jn])
    # the unmatched runs between matched lines
    ai <- c(0L, m$a, length(io) + 1L); bj <- c(0L, m$b, length(jn) + 1L)
    out <- list()
    for (k in seq_len(length(ai) - 1L)) {
      ga <- io[seq.int(ai[k] + 1L, length.out = ai[k + 1L] - ai[k] - 1L)]
      gb <- jn[seq.int(bj[k] + 1L, length.out = bj[k + 1L] - bj[k] - 1L)]
      out <- c(out, .sv_arm_pair(ga, gb))
    }
    return(out)
  }
  if (length(io) == length(jn)) {
    d <- which(old[io] != new[jn])
    return(lapply(d, function(k) list(old_at = io[k], new_at = jn[k])))
  }
  list(list(old_at = io, new_at = jn))
}

# one unmatched run: paired line by line when both sides have the same length
.sv_arm_pair <- function(ga, gb) {
  if (! length(ga) && ! length(gb)) return(list())
  if (length(ga) == length(gb))
    return(lapply(seq_along(ga), function(k) list(old_at = ga[k], new_at = gb[k])))
  list(list(old_at = ga, new_at = gb))
}

# longest common subsequence of two line vectors: the matched positions
.sv_arm_lcs <- function(a, b) {
  n <- length(a); m <- length(b)
  len <- matrix(0L, n + 1L, m + 1L)
  for (i in n:1) for (j in m:1)
    len[i, j] <- if (a[i] == b[j]) len[i + 1L, j + 1L] + 1L else max(len[i + 1L, j], len[i, j + 1L])
  k  <- len[1L, 1L]
  ma <- integer(k); mb <- integer(k)
  i <- 1L; j <- 1L; h <- 0L
  while (i <= n && j <= m) {
    if (a[i] == b[j]) { h <- h + 1L; ma[h] <- i; mb[h] <- j; i <- i + 1L; j <- j + 1L }
    else if (len[i + 1L, j] >= len[i, j + 1L]) i <- i + 1L
    else j <- j + 1L
  }
  list(a = ma, b = mb)
}

# the namelist key a line sets ("nppfile(3) = ..." gives "nppfile"), or ""
.sv_arm_line_key <- function(line) {
  m <- regmatches(line, regexec("^\\s*([A-Za-z][A-Za-z0-9_]*)\\s*(\\([^)]*\\))?\\s*=", line))
  vapply(m, function(v) if (length(v) >= 2L) tolower(v[2]) else "", character(1))
}

# The difference records of one file, with their lines and a signature that
# ignores the staging folder's name (the paths in svpaths.dat and statesvpath
# hold it), so a record can be matched with the no-edit staging's.
.sv_arm_records <- function(file, old, new, run_dirs) {
  norm <- function(x) {
    for (d in run_dirs) {
      x <- gsub(normalizePath(d, winslash = "\\", mustWork = FALSE), "<run>", x, fixed = TRUE, useBytes = TRUE)
      x <- gsub(normalizePath(d, winslash = "/", mustWork = FALSE), "<run>", x, fixed = TRUE, useBytes = TRUE)
    }
    x
  }
  recs <- .sv_arm_diff(old, new)
  # bytes differ but every line is the same: line endings or the final newline
  if (! length(recs))
    return(list(list(file = file, old_at = integer(), new_at = integer(),
                     old = character(), new = character(), eol_only = TRUE,
                     sig = paste(file, "<line endings>", sep = "|"))))
  lapply(recs, function(r) {
    o <- old[r$old_at]; n <- new[r$new_at]
    c(r, list(file = file, old = norm(o), new = norm(n), eol_only = FALSE,
              sig = paste(file, paste(norm(o), collapse = "\n"), "->",
                          paste(norm(n), collapse = "\n"), sep = "|")))
  })
}

# Does edit `e` explain one line of a record in `file`?
.sv_arm_explains <- function(e, file, line) {
  f <- tolower(file)
  switch(e$op,
         set = , scale = f == tolower(e$file) && .sv_arm_line_key(line) == tolower(e$key),
         set_pos = , scale_pos = f == tolower(e$file) && grepl(e$key, line, fixed = TRUE, useBytes = TRUE),
         replace_file = f == tolower(e$file),
         option = {
           spec <- .SV_ARM_OPTIONS[[e$key]]
           paste(f, .sv_arm_line_key(line)) %in% spec$keys || f %in% spec$files
         },
         FALSE)
}

# a short label for an edit
.sv_arm_edit_label <- function(k, e) {
  sprintf("edit %d: %s", k,
          switch(e$op,
                 set          = sprintf("set %s %s = %s", e$file, e$key, e$value),
                 scale        = sprintf("scale %s %s by %s", e$file, e$key, e$value),
                 set_pos      = sprintf("set_pos %s [%s] = %s", e$file, e$key, e$value),
                 scale_pos    = sprintf("scale_pos %s [%s] by %s", e$file, e$key, e$value),
                 replace_file = sprintf("replace_file %s with %s", e$file, e$value),
                 option       = sprintf("option %s = %s", e$key, e$value)))
}



# CHANGES.md ---------------------------------------------------------------

# Compare the arm's staged deck (`work`) and a no-edit staging with the same
# columns (`ref`) with the shipped deck. Returns the problems (empty when the
# arm may run) and the text of CHANGES.md. A difference that is neither a
# standard staging difference nor explained by a requested edit, and an edit
# that changed nothing, are problems.
.sv_arm_changes <- function(x, arm, edits, work, ref, config = NULL) {
  shipped  <- file.path(x$root, "parm")
  sw       <- .sv_arm_swaps(arm$resolution)
  md5      <- function(f) unname(tools::md5sum(f))
  files_in <- function(d) { f <- list.files(d); f[! dir.exists(file.path(d, f))] }
  rd       <- function(f) readLines(f, warn = FALSE)
  problems <- character()

  ship_files  <- files_in(shipped)
  arm_files   <- files_in(work$parm)
  ref_files   <- files_in(ref$parm)
  src_name    <- function(f) if (f %in% names(sw)) sw[[f]] else f
  run_dirs    <- c(work$run_dir, ref$run_dir)
  missing     <- setdiff(ship_files, arm_files)
  if (length(missing))
    problems <- c(problems, sprintf("shipped deck file(s) missing from the staged deck: %s",
                                    paste(missing, collapse = ", ")))

  ## the no-edit staging: its differences are the standard ones ------------

  # the map lines of the option start_from, which the no-edit staging has too
  start_maps <- if (any(edits$op == "option" & edits$key == "start_from")) .SV_ARM_OPTIONS$start_from$keys
  std_sig <- character(); std_recs <- list()
  for (f in ref_files) {
    src <- file.path(shipped, src_name(f))
    if (! file.exists(src)) {
      problems <- c(problems, sprintf("the no-edit staging created %s, which is not in the shipped deck", f))
      next
    }
    if (md5(src) == md5(file.path(ref$parm, f))) next
    recs <- .sv_arm_records(f, rd(src), rd(file.path(ref$parm, f)), run_dirs)
    for (r in recs) {
      keys <- paste(tolower(f), .sv_arm_line_key(c(r$old, r$new)))
      if (! r$eol_only && length(keys) && all(keys %in% start_maps)) next
      if (r$eol_only || ! length(keys) || ! all(keys %in% .SV_ARM_STANDARD))
        problems <- c(problems, sprintf("the no-edit staging changed %s line(s) %s, which is not a standard staging difference: %s",
                                        f, paste(r$new_at, collapse = ","),
                                        paste(.sv_arm_show(r$new, 80L), collapse = " / ")))
      std_sig <- c(std_sig, r$sig)
    }
  }

  ## the arm's staged deck against the shipped deck ------------------------

  group_i <- list(); group_ii <- list(); n_same <- 0L; differ <- character()
  used <- rep(FALSE, nrow(edits))
  new_files <- setdiff(arm_files, ship_files)
  for (f in arm_files) {
    if (f %in% new_files) {
      who <- which(vapply(seq_len(nrow(edits)), function(k)
        .sv_arm_explains(edits[k, ], f, ""), logical(1)))
      if (! length(who))
        problems <- c(problems, sprintf("the staged deck holds a new file %s that no requested edit explains", f))
      used[who] <- TRUE
      group_ii[[length(group_ii) + 1L]] <- list(file = f, new_file = TRUE, edits = who,
                                                n = length(rd(file.path(work$parm, f))))
      next
    }
    src <- file.path(shipped, src_name(f))
    if (md5(src) == md5(file.path(work$parm, f))) { n_same <- n_same + 1L; next }
    differ <- c(differ, f)
    replaced <- which(edits$op == "replace_file" & tolower(edits$file) == tolower(f))
    recs <- .sv_arm_records(f, rd(src), rd(file.path(work$parm, f)), run_dirs)
    if (length(replaced)) {
      # a replaced file is explained as a whole; its lines are counted, not listed
      used[replaced] <- TRUE
      group_ii[[length(group_ii) + 1L]] <- list(file = f, replaced = TRUE, edits = replaced,
                                                n = sum(vapply(recs, function(r)
                                                  max(length(r$old_at), length(r$new_at)), numeric(1))),
                                                n_lines = length(rd(file.path(work$parm, f))))
      next
    }
    for (r in recs) {
      if (r$sig %in% std_sig) { group_i[[length(group_i) + 1L]] <- r; next }
      lines <- c(r$old, r$new)
      who <- which(vapply(seq_len(nrow(edits)), function(k) {
        e <- edits[k, ]
        if (r$eol_only) return(tolower(f) == tolower(e$file %||% ""))
        any(vapply(lines, function(l) .sv_arm_explains(e, f, l), logical(1)))
      }, logical(1)))
      # every line of the record must be explained by some edit
      all_lines <- r$eol_only ||
        all(vapply(lines, function(l) any(vapply(seq_len(nrow(edits)), function(k)
          .sv_arm_explains(edits[k, ], f, l), logical(1))), logical(1)))
      if (! length(who) || ! all_lines)
        problems <- c(problems, sprintf("%s line(s) %s differ(s) from the shipped deck and nothing requested explains it: %s -> %s",
                                        f, paste(r$new_at, collapse = ","),
                                        paste(.sv_arm_show(r$old, 70L), collapse = " / "),
                                        paste(.sv_arm_show(r$new, 70L), collapse = " / ")))
      used[who] <- TRUE
      group_ii[[length(group_ii) + 1L]] <- c(r, list(edits = who))
    }
  }

  ## each requested edit: did it take effect? ------------------------------

  effect <- character(nrow(edits))
  for (k in seq_len(nrow(edits))) {
    e <- edits[k, ]
    a_f <- file.path(work$parm, e$file); r_f <- file.path(ref$parm, e$file)
    if (e$op %in% c("set", "scale")) {
      before <- if (file.exists(r_f)) sv_get_parm(sv_read_parm(r_f), e$key)
      got    <- if (file.exists(a_f)) sv_get_parm(sv_read_parm(a_f), e$key)
      want   <- if (e$op == "set") .sv_parse_value(e$value) else before * as.numeric(e$value)
      effect[k] <- sprintf("%s: %s -> %s", e$key, .sv_arm_fmt_value(before), .sv_arm_fmt_value(got))
      if (! .sv_arm_same_value(got, want))
        problems <- c(problems, sprintf("%s: the staged deck holds %s, not the requested %s",
                                        .sv_arm_edit_label(k, e), .sv_arm_fmt_value(got),
                                        .sv_arm_fmt_value(want)))
      else if (.sv_arm_same_value(before, got)) used[k] <- FALSE
    } else if (e$op %in% c("set_pos", "scale_pos")) {
      before <- if (file.exists(r_f)) sv_get_pos(r_f, e$key)
      got    <- if (file.exists(a_f)) sv_get_pos(a_f, e$key)
      want   <- if (e$op == "set_pos") .sv_parse_value(e$value) else before * as.numeric(e$value)
      effect[k] <- sprintf("[%s]: %s -> %s", e$key, .sv_arm_fmt_value(before), .sv_arm_fmt_value(got))
      if (! .sv_arm_same_value(got, rep_len(want, length(got))))
        problems <- c(problems, sprintf("%s: the staged deck holds %s, not the requested %s",
                                        .sv_arm_edit_label(k, e), .sv_arm_fmt_value(got),
                                        .sv_arm_fmt_value(want)))
      else if (.sv_arm_same_value(before, got)) used[k] <- FALSE
    } else if (e$op == "replace_file") {
      src_md5 <- md5(file.path(x$root, e$value))
      effect[k] <- sprintf("%s now a copy of %s (md5 %s)", e$file, e$value, src_md5)
      if (! file.exists(a_f) || md5(a_f) != src_md5)
        problems <- c(problems, sprintf("%s: the staged %s is not a copy of %s",
                                        .sv_arm_edit_label(k, e), e$file, e$value))
      else if (file.exists(r_f) && md5(r_f) == src_md5) used[k] <- FALSE
    } else {
      effect[k] <- sprintf("changed %s", if (used[k]) "the lines listed in (ii)" else "nothing")
    }
    if (! used[k])
      problems <- c(problems, sprintf("%s changed nothing in the staged deck", .sv_arm_edit_label(k, e)))
  }

  ## the state file and the rest of the record -----------------------------

  # both halves of the state: the .bin and its .hdr
  spinup  <- config$spinup %||% TRUE
  st_src  <- .sv_arm_state(x, arm, edits)
  st_line <- if (! spinup) "none: cold start (option spinup = FALSE)" else {
    parts <- vapply(1:2, function(k) {
      ext    <- c("bin", "hdr")[k]
      st_arm <- file.path(work$statesv, sprintf("statesvout.%s", ext))
      if (! file.exists(st_arm)) {
        problems <<- c(problems, sprintf("the staged deck has no state file (statesv/statesvout.%s)", ext))
        return(sprintf("statesv/%s MISSING from the staged deck", st_src$names[k]))
      }
      same <- file.exists(st_src$files[k]) && md5(st_src$files[k]) == md5(st_arm)
      if (! same) problems <<- c(problems, sprintf("the staged state file is not a copy of statesv/%s",
                                                   st_src$names[k]))
      sprintf("statesv/%s (md5 %s); staged copy %s", st_src$names[k], md5(st_arm),
              if (same) "byte-identical" else "DIFFERS")
    }, character(1))
    paste(parts, collapse = "; ")
  }

  list(problems = problems,
       md = .sv_arm_changes_md(x, arm, edits, work, group_i, group_ii, effect, problems,
                               n_staged = length(arm_files), n_same = n_same, differ = differ,
                               new_files = new_files, missing = missing, st_line = st_line))
}

# the text of CHANGES.md
.sv_arm_changes_md <- function(x, arm, edits, work, group_i, group_ii, effect, problems,
                               n_staged, n_same, differ, new_files, missing, st_line) {
  exe   <- .sv_arm_exe(x$root, arm$exe)
  exe_r <- if (arm$exe %in% names(.SV_ARM_EXES)) .SV_ARM_EXES[[arm$exe]] else arm$exe
  git   <- savanna_git_info(x$root)
  pp    <- tryCatch(sv_posture(work$parm), error = function(e) NULL)
  pst   <- if (is.null(pp)) NULL else .sv_posture_fields(pp)
  ms    <- if (is.null(pp) || is.na(pp$start_month)) NA_integer_ else pp$start_month
  sw    <- .sv_arm_swaps(arm$resolution)
  ln    <- function(r, side) if (length(r[[side]])) paste(sprintf("`%s`", .sv_arm_show(r[[side]])), collapse = " / ") else "(none)"
  # .sv_arm_show() squeezes whitespace, so a change of whitespace alone would
  # print the same text on both sides: say so, with the byte counts
  ws    <- function(r) {
    if (! length(r$old) || length(r$old) != length(r$new)) return("")
    strip <- function(s) gsub("[[:space:]]+", "", s, useBytes = TRUE)
    if (! all(strip(r$old) == strip(r$new))) return("")
    sprintf(" (whitespace only: %d bytes -> %d bytes)", sum(nchar(r$old, type = "bytes")),
            sum(nchar(r$new, type = "bytes")))
  }
  where <- function(r) {
    keys <- unique(.sv_arm_line_key(c(r$old, r$new)))
    keys <- keys[nzchar(keys)]
    sprintf("`%s` line %s%s", r$file, if (length(r$new_at)) paste(r$new_at, collapse = ",")
            else sprintf("(deleted at %s)", paste(r$old_at, collapse = ",")),
            if (length(keys)) sprintf(" (%s)", paste(keys, collapse = ", ")) else "")
  }
  c(sprintf("# CHANGES: arm `%s`", arm$arm),
    "",
    sprintf("Written by `sv_run_arms()` (SAVANNA %s) from the staged deck, %s, before the run.",
            tryCatch(as.character(utils::packageVersion("SAVANNA")), error = function(e) "NA"),
            format(Sys.time(), "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")),
    "Every staged deck file is compared with its shipped source in `parm/` (the resolution variant for the files the staging swaps).",
    "",
    "| | |", "|---|---|",
    sprintf("| Experiment | %s |", arm$experiment),
    sprintf("| Role | %s |", arm$role),
    sprintf("| Control | %s |", if (nzchar(arm$control)) arm$control else "(none: this is a matched control)"),
    sprintf("| Prediction | %s |", if (nzchar(arm$prediction)) arm$prediction else "(none)"),
    sprintf("| Note | %s |", gsub("\\|", "/", arm$note)),
    sprintf("| Resolution | %d m |", arm$resolution),
    sprintf("| Start and length | %s %d, %d months |",
            if (is.na(ms)) "(start month unreadable)" else month.name[ms], arm$start_year, arm$months),
    sprintf("| Seed | %d |", arm$seed),
    sprintf("| Executable | %s (md5 %s) |", exe_r, unname(tools::md5sum(exe))),
    sprintf("| State file | %s |", st_line),
    sprintf("| Commit | %s (branch %s; uncommitted changes in the tree: %s) |", git$commit %||% "NA",
            git$branch %||% "NA", if (is.na(git$dirty)) "unknown" else tolower(as.character(git$dirty))),
    "",
    "## Posture (`sv_posture()` of the staged deck)",
    "",
    if (is.null(pst)) "- could not be read" else sprintf("- %s: %s", sub("^Posture", "", names(pst)), unlist(pst)),
    "",
    sprintf("## Requested edits (%d)", nrow(edits)),
    "",
    if (! nrow(edits)) "None: no deck change beyond the standard staging." else
      c("| # | op | file | key | value | in the staged deck |", "|---|---|---|---|---|---|",
        sprintf("| %d | %s | %s | %s | %s | %s |", seq_len(nrow(edits)), edits$op, edits$file,
                edits$key, edits$value, gsub("\\|", "/", effect))),
    "",
    "## (i) Standard staging differences (a no-edit arm with the same columns has them too)",
    "",
    "`<run>` is this arm's staging folder.",
    "",
    if (! length(group_i)) "None." else
      vapply(group_i, function(r) sprintf("- %s: %s -> %s%s", where(r), ln(r, "old"), ln(r, "new"), ws(r)),
             character(1)),
    "",
    "## (ii) Differences explained by a requested edit",
    "",
    if (! length(group_ii)) "None." else
      vapply(group_ii, function(r) {
        by <- paste(vapply(r$edits, function(k) .sv_arm_edit_label(k, edits[k, ]), character(1)),
                    collapse = "; ")
        if (isTRUE(r$new_file))
          sprintf("- `%s`: a new file (%d lines) [%s]", r$file, r$n, by)
        else if (isTRUE(r$replaced))
          sprintf("- `%s`: replaced; %d of its %d lines differ from the shipped file [%s]",
                  r$file, as.integer(r$n), r$n_lines, by)
        else sprintf("- %s [%s]: %s -> %s%s", where(r), if (nzchar(by)) by else "NOTHING", ln(r, "old"),
                     ln(r, "new"), ws(r))
      }, character(1)),
    "",
    "## Files compared",
    "",
    sprintf("%d staged deck files: %d byte-identical to their shipped source, %d differ (%s); %d new (%s); %d shipped files missing.",
            n_staged, n_same, length(differ), if (length(differ)) paste(differ, collapse = ", ") else "none",
            length(new_files), if (length(new_files)) paste(new_files, collapse = ", ") else "none",
            length(missing)),
    sprintf("Compared with their %d m variant: %s.", arm$resolution,
            paste(sprintf("%s with %s", names(sw), sw), collapse = ", ")),
    "",
    "## Problems",
    "",
    if (! length(problems)) "None. The arm may run." else
      c(sprintf("- %s", problems), "", "The arm is not run."),
    "")
}



# Staging, status and folders ----------------------------------------------

# Stage one arm and check its deck. Returns list(ok, config, work, md,
# problems); on failure `work_dir` names a partly or fully staged folder, if any.
.sv_arm_stage <- function(x, arm, edits, runs_dir) {
  work_id <- .sv_work_id(runs_dir)
  ref_dir <- NULL
  on.exit(if (! is.null(ref_dir)) unlink(ref_dir, recursive = TRUE, force = TRUE), add = TRUE)
  res <- tryCatch({
    cfg     <- .sv_arm_config(x, arm, edits, runs_dir)
    work    <- sv_prepare_run(cfg, run_id = work_id, overwrite = TRUE)
    ref_id  <- .sv_work_id(runs_dir)
    ref_dir <- file.path(runs_dir, ref_id)
    # the same columns without the edits (warnings already given for the arm)
    # I-20: start_from stays, since a run from 2025 is staged from no other start;
    # .sv_arm_changes() counts its map lines as the arm's, not as standard ones
    kept    <- edits$op == "option" & edits$key == "start_from"
    ref_cfg <- suppressWarnings(.sv_arm_config(x, arm, edits[kept, , drop = FALSE], runs_dir))
    ref     <- .sv_flaw_warnings(sv_prepare_run(ref_cfg, run_id = ref_id, overwrite = TRUE), keep = 0L)
    ch      <- .sv_arm_changes(x, arm, edits, work, ref, config = cfg)
    list(config = cfg, work = work, md = ch$md, problems = ch$problems)
  }, error = function(e) {
    msg <- conditionMessage(e)
    list(config = NULL, work = NULL, problems = sprintf("staging failed: %s", msg),
         md = c(sprintf("# CHANGES: arm `%s`", arm$arm), "",
                sprintf("Staging failed, %s: %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S UTC", tz = "UTC"), msg),
                "", "The arm is not run.", ""))
  })
  res$ok <- ! length(res$problems)
  res$work_dir <- file.path(runs_dir, work_id)
  res
}

# months reached by a run (its last monthly progress line) and the months it
# completed, both read from its run.log: for a complete run (the model printed
# "Done!") every month reached was completed; otherwise one fewer than reached
# (the last month printed may not have finished). `months` (asked for) is not
# used, so the field can disagree with the request.
.sv_arm_months <- function(log, parm_dir, months, complete) {
  txt  <- if (file.exists(log)) readLines(log, warn = FALSE) else character()
  prog <- grep("^\\+\\s*[0-9]+\\s+[0-9]{4}", txt, value = TRUE)
  if (! length(prog)) return(c(reached = 0L, completed = 0L))
  f  <- as.integer(strsplit(trimws(sub("^\\+", "", utils::tail(prog, 1))), "[[:space:]]+")[[1]])
  sc <- tryCatch(sv_read_parm(file.path(parm_dir, "simcon.prm")), error = function(e) NULL)
  ny <- if (is.null(sc)) NA_integer_ else as.integer(sv_get_parm(sc, "nystrt"))
  ms <- if (is.null(sc)) 1L else as.integer(sv_get_parm(sc, "mstrt") %||% 1L)
  reached <- (f[2] - ny) * 12L + (f[1] - ms) + 1L
  c(reached = reached, completed = if (complete) reached else max(reached - 1L, 0L))
}

# write STATUS.dcf (the same DCF form as MANIFEST.dcf)
.sv_arm_write_status <- function(dir, fields) {
  fields <- lapply(fields, function(v) if (is.null(v) || ! length(v) || is.na(v[1])) "NA" else as.character(v[1]))
  write.dcf(as.data.frame(fields, stringsAsFactors = FALSE, optional = TRUE),
            file.path(dir, "STATUS.dcf"))
}

# an arm folder's STATUS.dcf as a named character vector, or NULL
.sv_arm_read_status <- function(dir) {
  f <- file.path(dir, "STATUS.dcf")
  if (! file.exists(f)) return(NULL)
  m <- tryCatch(read.dcf(f), error = function(e) NULL)
  if (is.null(m) || ! nrow(m)) return(NULL)
  # write.dcf() wraps long fields; read.dcf() keeps the line breaks
  stats::setNames(gsub("\\s*\n\\s*", " ", as.character(m[1, ])), colnames(m))
}

# The existing-folder rules, applied to every requested arm before anything is
# staged. A complete arm is kept only when all four parts of its fingerprint
# (.sv_arm_fingerprint(): request, executable, deck, state) match what it
# would run now. Anything else is not done: a complete arm whose fingerprint
# has moved (or was recorded without one, by a runner before the A-10
# review, so it cannot be verified), an incomplete or failed arm, a folder
# with no STATUS.dcf. Each stops the call, naming the folder and why, unless
# `retry`, which renames the folder with a dated suffix (never deletes it) so
# the arm runs again. `fingerprints` is a list of named vectors, one per arm.
# Returns the action for each arm and the folders renamed.
.sv_arm_folders <- function(todo, fingerprints, runs_dir, retry) {
  action  <- rep("run", nrow(todo))
  blocked <- character()
  for (i in seq_len(nrow(todo))) {
    d <- file.path(runs_dir, todo$arm[i])
    if (! dir.exists(d)) next
    st <- .sv_arm_read_status(d)
    if (! is.null(st) && identical(st[["Complete"]], "true")) {
      fp      <- fingerprints[[i]]
      absent  <- setdiff(names(fp), names(st))
      moved   <- names(fp)[vapply(names(fp), function(k)
                   k %in% names(st) && ! identical(unname(st[[k]]), unname(fp[[k]])), logical(1))]
      if (! length(absent) && ! length(moved)) { action[i] <- "complete, kept"; next }
      why <- if (length(absent))
               sprintf("complete, but cannot be verified: its STATUS.dcf has no %s (written before the A-10 review fingerprint)",
                       paste(absent, collapse = ", "))
             else sprintf("complete, but stale: the %s changed since it ran",
                          paste(.SV_ARM_PRINT[moved], collapse = "; and the "))
      blocked <- c(blocked, sprintf("%s %s", d, why))
      action[i] <- "retry"
      next
    }
    why <- if (is.null(st)) "has no STATUS.dcf (an interrupted or foreign folder)"
           else if (identical(st[["Stage"]], "staging failed"))
             sprintf("failed at staging: %s", st[["StagingError"]] %||% "")
           else sprintf("incomplete: %s", st[["VerdictReason"]] %||% "")
    blocked <- c(blocked, sprintf("%s %s", d, why))
    action[i] <- "retry"
  }
  if (length(blocked) && ! retry)
    .sv_arm_abort("An arm folder holds a run that is not done (incomplete, failed, stale or unverifiable); nothing was staged or run.",
                  c(blocked, "Look at it, then call again with retry = TRUE to keep it under a dated name and run the arm again."))
  moved <- character()
  for (i in which(action == "retry")) {
    d   <- file.path(runs_dir, todo$arm[i])
    new <- .sv_unique_dir(sprintf("%s_old_%s", d, format(Sys.time(), "%Y%m%d_%H%M%S", tz = "UTC")))
    if (! file.rename(d, new))
      .sv_arm_abort(sprintf("Could not rename %s to %s; nothing was run.", d, new))
    moved <- c(moved, new)
    action[i] <- "run"
  }
  list(action = action, moved = moved)
}



# Running arms -------------------------------------------------------------

#' Run the arms of an experiment
#'
#' Stages, checks and runs the named arms of an [sv_read_arms()] folder, one
#' directory per arm (`<runs_dir>/<arm>/`), through the package's own run path:
#' each arm becomes an [sv_config()] (its edits as `params`, positional
#' writers, file copies or arguments), is staged by [sv_prepare_run()], run
#' and judged by the same completion check as [sv_run()], and archived like an
#' [sv_run()] run (`native/`, `tidy/`, `config/`, `MANIFEST.dcf`), so
#' [sv_load()] and the manifest work unchanged. Each arm folder also holds:
#'
#' \describe{
#'   \item{`CHANGES.md`}{written from the staged deck before the run. Every
#'     staged deck file is compared with its shipped source (the resolution
#'     variant for the swapped files), and each difference is listed with its
#'     old and new line, grouped as (i) standard staging differences, which a
#'     no-edit arm with the same columns also has, and (ii) differences
#'     explained by a requested edit. It also gives the posture
#'     ([sv_posture()] of the staged deck), the executable and its md5, the
#'     state file, the commit, and the arm's role, control and prediction. A
#'     difference that nothing explains, or a requested edit that changed
#'     nothing, fails the arm before it runs.}
#'   \item{`STATUS.dcf`}{the exit code, the completion verdict and its reason,
#'     the months asked for, and the months reached and completed as read from
#'     the run's `run.log`, the seconds, `Complete: true` or `false`, and the
#'     arm's fingerprint in four fields: `Request` (its columns, seed and
#'     edits), `ExeMd5` (the executable), `DeckMd5` (every file of `parm/`,
#'     resolution variants included, and any `replace_file` source) and
#'     `StateMd5` (`statesvout<res>.bin` and `.hdr`, or those of
#'     `statesv/start_2025` with the option `start_from`). `Ledger` says how the
#'     arm asked for the audit ledgers (the `ledger` option and its value, an
#'     edit of `ledger.prm`, or neither); being part of the request, it is
#'     covered by `Request`, so a folder made without the ledgers is never
#'     reused for an arm that asks for them, nor the reverse.}
#' }
#'
#' An arm that fails at staging (a key or file not in the deck, an unexplained
#' difference) is not run; its folder keeps what was staged, `CHANGES.md` and
#' `STATUS.dcf`. A model run that fails is kept in the raw layout, as
#' [sv_run()] keeps it.
#'
#' **Existing folders.** A complete arm folder is kept and reported as
#' "complete, kept" only when all four parts of its recorded fingerprint match
#' what the arm would run now. Every other folder is not done and is never
#' deleted: a complete arm whose request, executable, deck or state file has
#' changed since it ran (stale; the message names the part), a complete arm
#' recorded without the four fields (unverifiable), an incomplete or failed
#' arm, and a folder with no `STATUS.dcf`. By default the call stops and names
#' each, before anything is staged; with `retry = TRUE` each is renamed
#' `<arm>_old_<yyyymmdd>_<hhmmss>` (UTC) and the arm runs again. An arm named
#' twice in `names` stops the call.
#'
#' @param arms An [sv_read_arms()] object.
#' @param names The arms to run (default: all).
#' @param runs_dir The folder for the arm folders.
#' @param workers How many model runs at once (default 1).
#' @param retry Run again an arm whose folder holds an incomplete or failed run
#'   (the old folder is renamed, not deleted). Default `FALSE`.
#' @param quiet Suppress progress messages.
#' @param ... Passed to the run pool: `progress` (a spinner) and `geotiffs`.
#' @return A tibble, one row per arm asked for: `arm`, `action` (`"ran"`,
#'   `"complete, kept"` or `"staging failed"`), `complete`, `reason` (why an
#'   arm is not complete; `""` when complete), `run_dir`.
#' @examples
#' \dontrun{
#'   arms <- sv_read_arms("analysis/arms/A10")
#'   sv_run_arms(arms, names = "a10_noedit500", runs_dir = "runs/A10/arms")
#'   sv_arm_status("runs/A10/arms")
#' }
#' @seealso [sv_read_arms()], [sv_arm_status()], [sv_run()]
#' @export
sv_run_arms <- function(arms, names = NULL, runs_dir, workers = 1, retry = FALSE,
                        quiet = FALSE, ...) {
  if (! inherits(arms, "sv_arms"))
    .sv_arm_abort("`arms` must be an arms folder read by sv_read_arms().")
  # re-check the tables: the object may have been changed since it was read
  arms$arms <- .sv_arm_validate(arms)
  names <- names %||% arms$arms$arm
  unknown <- setdiff(names, arms$arms$arm)
  if (length(unknown))
    .sv_arm_abort("Unknown arm name(s); nothing was staged or run.", sprintf("'%s' is not in arms.csv", unknown))
  # an arm named twice would be staged twice into one folder
  dup <- unique(names[duplicated(names)])
  if (length(dup))
    .sv_arm_abort("An arm is named more than once in `names`; nothing was staged or run.",
                  sprintf("'%s' appears %d times", dup, vapply(dup, function(d) sum(names == d), integer(1))))
  if (missing(runs_dir)) .sv_arm_abort("Give `runs_dir`, the folder for the arm folders.")
  dir.create(runs_dir, recursive = TRUE, showWarnings = FALSE)
  runs_dir <- normalizePath(runs_dir, winslash = "/")
  todo  <- arms$arms[match(names, arms$arms$arm), ]
  edits <- as.data.frame(arms$edits, stringsAsFactors = FALSE)
  # each arm's fingerprint (request, executable, deck, state), taken before staging
  fps <- lapply(seq_len(nrow(todo)), function(i) .sv_arm_fingerprint(arms, todo[i, ], edits))

  # the existing-folder rules, for every arm, before anything is staged
  fd <- .sv_arm_folders(todo, fps, runs_dir, retry)
  for (m in fd$moved) if (! quiet) cli::cli_inform(c("i" = "Kept the old folder as {.path {m}}."))

  ## stage and check each arm ----------------------------------------------

  out <- tibble::tibble(arm = todo$arm, action = fd$action, complete = fd$action == "complete, kept",
                        reason = "", run_dir = file.path(runs_dir, todo$arm))
  staged <- vector("list", nrow(todo))
  stamp  <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
  base_fields <- function(i) list(
    Arm = todo$arm[i], Experiment = todo$experiment[i], Role = todo$role[i],
    Control = todo$control[i], Prediction = todo$prediction[i],
    Request = fps[[i]][["Request"]], ExeMd5 = fps[[i]][["ExeMd5"]],
    DeckMd5 = fps[[i]][["DeckMd5"]], StateMd5 = fps[[i]][["StateMd5"]],
    Ledger = .sv_arm_ledger_record(todo$arm[i], edits),
    Runner = sprintf("SAVANNA %s sv_run_arms()",
                     tryCatch(as.character(utils::packageVersion("SAVANNA")), error = function(e) "NA")))
  for (i in which(fd$action == "run")) {
    a  <- todo[i, ]
    ed <- edits[edits$arm == a$arm, , drop = FALSE]
    if (! quiet) cli::cli_inform(c("*" = "Staging arm {.val {a$arm}}."))
    s <- .sv_arm_stage(arms, a, ed, runs_dir)
    if (s$ok) { staged[[i]] <- s; next }
    # failed at staging: keep what was staged under the arm's name, record why
    d <- out$run_dir[i]
    if (dir.exists(s$work_dir)) file.rename(s$work_dir, d) else dir.create(d, recursive = TRUE)
    writeLines(s$md, file.path(d, "CHANGES.md"), useBytes = TRUE)
    .sv_arm_write_status(d, c(base_fields(i), list(
      Stage = "staging failed", StagingError = paste(s$problems, collapse = " | "),
      ExitCode = NA, Verdict = "not run", VerdictReason = "the arm failed at staging and was not run",
      MonthsAsked = a$months, MonthsReached = 0L, MonthsCompleted = 0L, Seconds = NA,
      Complete = "false", Finished = stamp())))
    out$action[i] <- "staging failed"
    out$reason[i] <- paste(s$problems, collapse = " | ")
    if (! quiet) cli::cli_inform(c("x" = "Arm {.val {a$arm}} failed at staging and was not run: see {.path {file.path(d, 'CHANGES.md')}}."))
  }

  ## run the staged arms through the package's run pool --------------------

  go <- which(! vapply(staged, is.null, logical(1)))
  if (length(go)) {
    for (i in go) writeLines(staged[[i]]$md, file.path(staged[[i]]$work$run_dir, "CHANGES.md"), useBytes = TRUE)
    res <- .sv_run_many(lapply(staged[go], `[[`, "config"), workers = workers, quiet = quiet,
                        overwrite = FALSE, postprocess = TRUE,
                        paths = lapply(staged[go], `[[`, "work"), run_ids = todo$arm[go], ...)
    for (k in seq_along(go)) {
      i <- go[k]; r <- res[[k]]
      ok <- isTRUE(r$verdict$ok)
      mo <- .sv_arm_months(file.path(r$run_dir, "run.log"), r$parm, todo$months[i], ok)
      writeLines(staged[[i]]$md, file.path(r$run_dir, "CHANGES.md"), useBytes = TRUE)
      .sv_arm_write_status(r$run_dir, c(base_fields(i), list(
        Stage = "staged", StagingError = "none",
        ExitCode = r$status, Verdict = if (ok) "complete" else "failed",
        VerdictReason = if (ok) "complete: exit 0, Done!, final month reached, outputs readable"
                        else r$verdict$reason %||% "no verdict",
        MonthsAsked = todo$months[i], MonthsReached = mo[["reached"]],
        MonthsCompleted = mo[["completed"]], Seconds = round(r$elapsed),
        Complete = if (ok) "true" else "false", Finished = stamp())))
      out$action[i]   <- "ran"
      out$complete[i] <- ok
      out$reason[i]   <- if (ok) "" else r$verdict$reason %||% "no verdict"
      out$run_dir[i]  <- normalizePath(r$run_dir, winslash = "/")
    }
  }
  out
}

#' The recorded status of every arm folder
#'
#' Reads the `STATUS.dcf` of every arm folder under `runs_dir` (the folders
#' [sv_run_arms()] writes, including old folders kept by `retry = TRUE`).
#' Staging folders (names starting with a dot) are left out.
#'
#' @param runs_dir The folder holding the arm folders.
#' @return A tibble, one row per folder: `folder`, `arm`, `experiment`, `role`,
#'   `status` (`"complete"`, `"incomplete"`, `"staging failed"` or
#'   `"no STATUS.dcf"`), `complete`, `exit_code`, `reason`, `months_asked`,
#'   `months_completed`, `seconds`, `finished`.
#' @seealso [sv_run_arms()]
#' @export
sv_arm_status <- function(runs_dir) {
  empty <- tibble::tibble(folder = character(), arm = character(), experiment = character(),
                          role = character(), status = character(), complete = logical(),
                          exit_code = integer(), reason = character(), months_asked = integer(),
                          months_completed = integer(), seconds = numeric(), finished = character())
  if (! dir.exists(runs_dir)) return(empty)
  dirs <- list.dirs(runs_dir, full.names = TRUE, recursive = FALSE)
  dirs <- sort(dirs[! startsWith(basename(dirs), ".")])
  if (! length(dirs)) return(empty)
  rows <- lapply(dirs, function(d) {
    st <- .sv_arm_read_status(d)
    g  <- function(k) if (is.null(st) || ! k %in% names(st) || st[[k]] == "NA") NA_character_ else st[[k]]
    tibble::tibble(
      folder           = basename(d),
      arm              = g("Arm"),
      experiment       = g("Experiment"),
      role             = g("Role"),
      status           = if (is.null(st)) "no STATUS.dcf"
                         else if (identical(g("Complete"), "true")) "complete"
                         else if (identical(g("Stage"), "staging failed")) "staging failed"
                         else "incomplete",
      complete         = identical(g("Complete"), "true"),
      exit_code        = suppressWarnings(as.integer(g("ExitCode"))),
      reason           = if (identical(g("Stage"), "staging failed")) g("StagingError") else g("VerdictReason"),
      months_asked     = suppressWarnings(as.integer(g("MonthsAsked"))),
      months_completed = suppressWarnings(as.integer(g("MonthsCompleted"))),
      seconds          = suppressWarnings(as.numeric(g("Seconds"))),
      finished         = g("Finished"))
  })
  dplyr::bind_rows(rows)
}
