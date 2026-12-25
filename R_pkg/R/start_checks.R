# =============================================================================
# start_checks.R  --  I-19 (notes/397): two things a user must hear before a run
# starts, read from the staged deck (what the model will read, writers included).
#
#   known flaw KF-27  an elk herd is free: a warning, also kept with the run
#   empty herds       a free herd would start with no animals: a stop
#
# sv_prepare_run() (every sv_run*(), the arm runner and the app) and
# sv_run_mgmt(), the two ways the package launches the model, call
# .sv_check_start(). Base R for deck and state I/O.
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
