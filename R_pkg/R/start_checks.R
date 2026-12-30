# =============================================================================
# start_checks.R  --  I-19 (notes/397) and I-20: what a user must hear before a run
# starts, read from the staged deck (what the model will read, writers included).
#
#   known flaw KF-27  an elk herd is free: a warning, also kept with the run
#   empty herds       a free herd would start with no animals: a stop
#   from 2025 on      the start state is not of the month before, or was made on
#                     another vegetation map: a stop (.sv_check_future_start())
#
# sv_prepare_run() (every sv_run*(), the arm runner and the app) and
# sv_run_mgmt(), the two ways the package launches the model, call
# .sv_check_start() and .sv_check_future_start(). Base R for deck and state I/O.
# =============================================================================

# KF-27 (docs/registers/known_flaws.csv), in the one place its text is kept:
# NULL when every elk herd is held. When the flaw is lifted, make this function
# return NULL; the warning, the run's record and the app's note go with it.
.sv_elk_flaw <- function(ipopfix) {
  herds <- sv_herds()
  free  <- herds$name[herds$species == "elk" & herds$herd %in% which(ipopfix == 0L)]
  if (! length(free)) return(NULL)
  sprintf(paste0(
    "elk are free in this run (%s), and free elk run short of food on the start ",
    "states of this version (known flaw KF-27). Do not take from it any elk number, ",
    "carrying capacity, unmanaged level or elk cull result, nor any bison number after ",
    "1995. Hold elk at the counts instead: ipopfix = 1 for herds 3 and 4 (in the app, ",
    "leave NorthElk and SouthElk unchecked)."), paste(free, collapse = ", "))
}

# The animals of each herd by age and sex, summed, in a saved state; NULL if
# the pair cannot be read (the model checks the pair itself and stops on a bad
# one). The herds stand at the end of the format-1 body, 128 records of 4 bytes
# each (Statesv.f, statesv): expected number, condition, weight, 5 coarse
# classes, then 60 ages x 2 sexes. Only that block is read: a 100 m state is
# 234 MB, and the full reader needs about 15 GB for it.
.sv_state_ages <- function(bin) {
  hdr <- sub("\\.bin$", ".hdr", bin)
  if (! all(file.exists(bin, hdr))) return(NULL)
  ln      <- readLines(hdr, warn = FALSE, skipNul = TRUE)
  number  <- function(x) suppressWarnings(as.numeric(strsplit(trimws(x), "[[:space:]]+")[[1]]))
  n_herds <- if (length(ln) >= 8L) number(ln[7])[1] else NA
  # formats 2 and 3 add records after the body and state its length; format 1 ends with it
  body <- grep("^[[:space:]]*records_body[[:space:]]", ln, value = TRUE)
  body <- if (length(body)) number(body[1])[2] else file.size(bin) / 4
  if (is.na(n_herds) || is.na(body) || n_herds < 1 || body < 128 * n_herds ||
      file.size(bin) < 4 * body) return(NULL)
  con <- file(bin, "rb")
  on.exit(close(con))
  seek(con, 4 * (body - 128 * n_herds))
  x <- readBin(con, "numeric", n = 128 * n_herds, size = 4, endian = "little")
  colSums(matrix(x, nrow = 128)[9:128, , drop = FALSE])
}

# R-956: why a run would start free herds with no animals, or NULL. With
# ipopstatesv 1 or 2 the model takes a free herd from the state's ages, and a
# state made with the herd held at the counts has none: the run then finishes
# with 0 animals and says nothing (shown in notes/397). A held herd follows the
# population file whatever the state holds.
.sv_empty_herds <- function(ipopfix, ipopstatesv, istatesv, bin) {
  if (! isTRUE(ipopstatesv >= 1L) || ! isTRUE(istatesv %in% c(2L, 3L, 5L))) return(NULL)
  ages <- .sv_state_ages(bin)
  if (is.null(ages)) return(NULL)
  # another number of herds in the file: the model puts setting 1 back to 0
  if (ipopstatesv == 1L && length(ages) != length(ipopfix)) return(NULL)
  empty <- intersect(which(ipopfix == 0L), which(ages == 0))
  if (! length(empty)) return(NULL)
  sprintf(paste0(
    "%s would start with no animals. ipopstatesv = %d takes the free herds from the ",
    "saved state, and this state holds no animals by age and sex for them (a state made ",
    "with a herd held at the counts has none). Use ipopstatesv = 0, which starts the ",
    "herds from the population files (in the app: Start herds from \"Population input files\")."),
    paste(sv_herds()$name[empty], collapse = ", "), ipopstatesv)
}

# Both checks on a staged deck. Stops on an empty herd; warns once on KF-27 and
# writes the text to KNOWN_FLAWS.txt in `record_dir`, beside the run.log, for a
# run kept as it is (a finished archive has it as KnownFlaws in MANIFEST.dcf).
.sv_check_start <- function(parm_dir, record_dir) {
  sc     <- sv_read_parm(file.path(parm_dir, "simcon.prm"))
  whole  <- function(key) suppressWarnings(as.integer(sv_get_parm(sc, key) %||% 0L))
  # the folder the model reads the state from, as it reads it: from parm_dir
  folder <- gsub("\\", "/", sv_get_parm(sc, "statesvpath") %||% "", fixed = TRUE)
  if (! grepl("^(/|[A-Za-z]:)", folder)) folder <- file.path(parm_dir, folder)
  ipopfix <- .sv_deck_ipopfix(parm_dir)

  empty <- .sv_empty_herds(ipopfix, whole("ipopstatesv"), whole("istatesv"),
                           file.path(sub("/+$", "", folder), "statesvout.bin"))
  if (! is.null(empty)) stop("the run was not started: ", empty, call. = FALSE)

  record <- file.path(record_dir, "KNOWN_FLAWS.txt")
  unlink(record)
  flaw <- .sv_elk_flaw(ipopfix)
  if (is.null(flaw)) return(invisible(NULL))
  writeLines(flaw, record)
  warning(structure(class = c("sv_known_flaw", "warning", "condition"),
                    list(message = flaw, call = NULL)))
  invisible(flaw)
}

# ipopfix as the model holds it: a deck that states fewer values than it has
# herds (nspcon) leaves the others at 0, free. integer(0) when the deck or the
# key is absent
.sv_deck_ipopfix <- function(parm_dir) {
  f <- file.path(parm_dir %||% "", "simcon.prm")
  if (! file.exists(f)) return(integer())
  sc      <- sv_read_parm(f)
  ipopfix <- suppressWarnings(as.integer(sv_get_parm(sc, "ipopfix") %||% integer()))
  n_herds <- suppressWarnings(as.integer(sv_get_parm(sc, "nspcon") %||% 0L))
  if (! length(ipopfix) || is.na(n_herds)) return(ipopfix)
  c(ipopfix, rep(0L, max(0L, n_herds - length(ipopfix))))
}

# Many runs, one warning: let the first `keep` known-flaw warnings of `expr`
# through (0 for a scratch staging that is never run) and no other.
.sv_flaw_warnings <- function(expr, keep = 1L) {
  seen <- 0L
  withCallingHandlers(expr, sv_known_flaw = function(w) {
    seen <<- seen + 1L
    if (seen > keep) invokeRestart("muffleWarning")
  })
}



# A run that begins in 2025 or later (I-20) -----------------------------------
#
# The plants and soil of such a run must be those of the month before it begins,
# on the maps it uses. Without sv_config(start_from = 2025) the deck gives those
# of January 1983. All is read from the staged deck.

# the model's own checksum of a map (Statesv.f, svxmap), as it stands in the
# header of a saved state: c(a, b). The cells of the simulated window (`window`
# as .sv_window_grid() gives it, NULL for the whole map) are taken row by row
# from the south, west to east, their values as 4-byte reals. Stops with the
# reason if the map cannot be read.
.sv_map_stamp <- function(path, window = NULL) {
  map <- .sv_pr_read_rst(path)
  # filled by column: a column of `m` is a row of the map, the northern one first
  m <- matrix(map$v, nrow = map$ncol)
  if (is.null(window)) window <- c(nfrow = 0L, nlrow = map$nrow - 1L, nfcol = 0L, nlcol = map$ncol - 1L)
  if (window[["nlrow"]] >= map$nrow || window[["nlcol"]] >= map$ncol)
    stop("the simulated window reaches outside the map ", basename(path), call. = FALSE)
  v <- as.vector(m[(window[["nfcol"]]:window[["nlcol"]]) + 1L, (window[["nlrow"]]:window[["nfrow"]]) + 1L])
  bits <- readBin(writeBin(as.double(v), raw(), size = 4L, endian = "little"), "integer", length(v), size = 4L, endian = "little")
  bits <- as.double(bits)
  bits[is.na(bits)] <- -2147483648                 # R reads the bits of -0 as NA
  p <- 2147483647
  a <- cumsum(bits + 2147483648) %% p
  c(a = a[length(a)], b = sum(a) %% p)
}

# what the header of a saved state says of its date and its vegetation map:
# `month` (year and month at whose end it was taken), `map` and `stamp`. Stops
# with the reason if it does not say.
.sv_state_origin <- function(hdr) {
  if (! file.exists(hdr)) stop("its header (", basename(hdr), ") is missing", call. = FALSE)
  ln <- readLines(hdr, warn = FALSE, skipNul = TRUE)
  if (! any(nzchar(trimws(ln)))) stop("its header is empty", call. = FALSE)
  words <- function(key) strsplit(trimws(grep(sprintf("^\\s*%s\\s", key), ln, value = TRUE, useBytes = TRUE)), "\\s+")
  whole <- function(x) suppressWarnings(as.numeric(x))
  taken <- words("state_end_of")
  if (! length(taken)) stop("its header does not say of which month it is (a state of the older format 1)", call. = FALSE)
  month <- whole(taken[[1]][2:3])
  if (length(taken) > 1L || anyNA(month) || ! month[2] %in% 1:12) stop("the month in its header cannot be read", call. = FALSE)
  # map vegmap <subarea> <1 if it has a stamp> <a> <b> <file>
  map <- words("map\\s+vegmap")
  if (! length(map)) stop("its header does not say on which vegetation map it was made", call. = FALSE)
  if (length(map) > 1L) stop("it has more than one subarea, which is not checked here", call. = FALSE)
  stamp <- whole(map[[1]][5:6])
  if (! identical(map[[1]][4], "1") || anyNA(stamp)) stop("its header holds no stamp of its vegetation map", call. = FALSE)
  list(month = month, map = if (length(map[[1]]) >= 7L) map[[1]][7] else "-", stamp = stamp)
}

# the vegetation map a staged deck names: `name` and `stamp`. Stops with the
# reason if it cannot be told or read.
.sv_deck_vegmap <- function(parm_dir, gis_dir) {
  f <- file.path(parm_dir, c("mapprm.prm", "spacedat.prm", "svpaths.dat"))
  if (! all(file.exists(f))) stop(basename(f)[! file.exists(f)][1], " is missing", call. = FALSE)
  if (! identical(as.numeric(sv_get_parm(sv_read_parm(f[1]), "mapfmt")), 4))
    stop("the type of the maps (mapfmt in mapprm.prm) is not 4, the only one read here", call. = FALSE)
  # as the model reads it: also as vegmap(1), and the last one counts
  ln  <- paste(.sv_live_lines(f[1], "mapprm"), collapse = "\n")
  at  <- "(?i)\\bvegmap\\s*(\\(\\s*\\d+\\s*\\))?\\s*=\\s*['\"][^'\"]*['\"]"
  key <- regmatches(ln, gregexpr(at, ln, perl = TRUE, useBytes = TRUE))[[1]]
  if (! length(key)) stop("mapprm.prm names no vegetation map (vegmap)", call. = FALSE)
  n_sub <- sv_get_parm(sv_read_parm(f[2]), "nsubar")
  if (isTRUE(as.numeric(n_sub)[1] > 1) || any(grepl("\\(\\s*0*([2-9]|1\\d)", key, perl = TRUE)))
    stop("the deck has more than one subarea, which is not checked here", call. = FALSE)
  name <- trimws(sub("^.*=\\s*['\"]([^'\"]*)['\"]$", "\\1", key[length(key)]))
  win  <- .sv_window_grid(f[2])
  if (is.null(win)) stop("the simulated window (spacedat.prm) cannot be read", call. = FALSE)
  gis  <- sv_get_parm(sv_read_parm(f[3]), "gispath")
  if (! is.null(gis)) gis_dir <- .sv_deck_path(parm_dir, gis)
  list(name = name, stamp = .sv_map_stamp(file.path(gis_dir, name), win))
}

# Stops a run whose first month is January 2025 or later, unless it reads a state
# of the month before, made on the vegetation map the run uses, judged by the
# map's content. What cannot be read stops too. An earlier run passes untouched.
# `start_from` is the config's: a run with it must begin in January of that year.
.sv_check_future_start <- function(parm_dir, gis_dir, start_from = NULL) {
  sc    <- sv_read_parm(file.path(parm_dir, "simcon.prm"))
  whole <- function(key, none) { v <- suppressWarnings(as.integer(sv_get_parm(sc, key)))[1]; if (is.na(v)) none else v }
  first <- c(whole("nystrt", 0L), whole("mstrt", 1L))
  say   <- function(m) paste(month.name[m[2]], m[1])
  moved <- ! is.null(start_from) && ! identical(first, c(as.integer(start_from), 1L))
  if (! moved && first[1] < 2025L) return(invisible(NULL))

  before <- if (first[2] == 1L) c(first[1] - 1L, 12L) else first - c(0L, 1L)
  why <- if (moved) sprintf("it was asked for with start_from = %d, which begins in January %d", as.integer(start_from), as.integer(start_from)) else tryCatch({
    hdr <- .sv_state_read(parm_dir)
    if (is.null(hdr)) "it starts from bare maps, without a saved state"
    # istatesv 5 keeps the soil of the state and takes the plants from the maps (Mainprog.f)
    else if (identical(.sv_state_mode(parm_dir), 5L)) "it takes only the soil of its saved state, and its plants from the maps (istatesv 5)"
    else {
      state <- tryCatch(.sv_state_origin(hdr), error = function(e) stop("its start state cannot be judged: ", conditionMessage(e), call. = FALSE))
      if (any(state$month != before)) sprintf("the state it reads is of %s, not of %s", say(state$month), say(before))
      else {
        map <- tryCatch(.sv_deck_vegmap(parm_dir, gis_dir), error = function(e) stop("its vegetation map cannot be judged: ", conditionMessage(e), call. = FALSE))
        if (any(state$stamp != map$stamp))
          sprintf("the state it reads was made on another vegetation map (%s) than the run uses (%s)%s", state$map, map$name,
                  if (identical(tolower(state$map), tolower(basename(map$name)))) ": the names are the same, the content is not" else "")
      }
    }
  }, error = conditionMessage)
  if (is.null(why)) return(invisible(NULL))

  todo <- if (! is.null(start_from))
    "leave the first month, the start state and the vegetation map to start_from: take out of `params`, `writers` or the arm what changes them."
  else if (identical(.sv_deck_resolution(parm_dir), 500L))
    sprintf("there is no state of December 2024 at 500 m; sv_config(start_from = 2025) works at 100 m only. Run at 100 m, or name a state of %s with spinup_from.", say(before))
  else sprintf(paste0("give sv_config(start_from = 2025) (in an arms table the option start_from, value 2025), which takes the state of December 2024, ",
                      "the map of 2023 and the first year 2025 together (100 m), or name a state of %s with spinup_from."), say(before))
  stop("This run begins in ", say(first), ", but ", why, ". Plants and soil would not be those of the time it begins in. The run was not started.",
       "\n  What to do: ", todo, call. = FALSE)
}

# sv_config(start_from = ): NULL, or the first year and the folder of the start
# state it stands for. Stops beside an argument that says something else; an
# equal one passes, so that a config can be built again from its own fields.
.sv_start_from <- function(start_from, start_year, spinup, spinup_from, statesv_dir, parm_dir, resolution) {
  if (is.null(start_from)) return(NULL)
  if (! is.numeric(start_from) || length(start_from) != 1L || ! isTRUE(start_from == 2025))
    stop("start_from must be the number 2025, or NULL (got ", paste(format(start_from), collapse = ", "), ").", call. = FALSE)
  clash <- function(...) stop("start_from = 2025 ", ..., call. = FALSE)
  if (! is.null(start_year) && ! isTRUE(start_year == 2025))
    clash("begins in January 2025, but start_year is ", format(start_year), ". Leave out one of the two.")
  if (! isTRUE(spinup)) clash("starts from the saved state of December 2024, but spinup is FALSE. Leave out one of the two.")
  grid <- resolution %||% .sv_deck_resolution(parm_dir)
  if (is.na(grid)) clash("works at 100 m only, and the grid of the deck cannot be told. Give resolution = 100.")
  if (grid != 100) clash("works at 100 m only: there is no state of December 2024 at ", grid, " m. Give resolution = 100.")
  folder <- file.path(statesv_dir, "start_2025")
  same   <- function(x) normalizePath(x, winslash = "/", mustWork = FALSE)
  if (! is.null(spinup_from) && ! identical(same(spinup_from), same(folder)))
    clash("takes its start state from ", same(folder), ", but spinup_from is ", same(spinup_from), ". Leave out one of the two.")
  list(start_year = 2025L, spinup_from = folder)
}

# what a run with start_from still takes without a choice: said once a run
.SV_START_FROM_SAYS <- paste0(
  "from 2025: state of December 2024 on the map of 2023. What you do not choose yourself stays as the deck has it: weather that repeats the record from 1901, ",
  "the assumed path of the held herds, and its own fires (none after 2024) and removals.")
