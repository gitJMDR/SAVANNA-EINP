# chain.R: the census chain on a GitHub runner, and the start state of a later year
#
# A run that starts in January of year Y needs the state of the landscape (soil, plants,
# herds) at the end of December of Y - 1. This script makes those states as they are made
# on the owner's computer (ticket F-1, whose scripts are in the private repository): 12-month runs ("links") one after
# the other from January 1983, every herd held to the population file, removals off, each
# starting from the state the one before left. The links are kept in blocks of seven years,
# one entry of the workflow cache each, so that an arm fetches one block and a job that
# broke off goes on after its last whole block.
#
# Called by .github/workflows/model-runs.yml from the repo root:
#   Rscript tools/gh/chain.R key  <build> <resolution> <source>      the cache keys of all blocks
#   Rscript tools/gh/chain.R make <build> <resolution> <source> <first year of the block>
#   Rscript tools/gh/chain.R need <arm> [<arm> ...]                  the blocks these arms start from
# Everything is kept under runs/gh_chain/, one folder per key.
# run_arm.R sources it for take_state(). <source> is single, control or candidate.
#
# A key names what a state depends on: the Git trees of the source, the maps and the
# January 1983 states, the deck as the package stages it for the first and the last link,
# the build, the compiler's version, and this script. A change in any of them gives another
# key and another folder, and an arm stops if the block it finds was made under another key.
# Not in it: the version of the compiler's run-time libraries, R's version, and a staging that
# would treat a year between the first and the last link in a way of its own (none does).
#
# Written by ticket W-13 (2026-12-22). Base R and the SAVANNA package only.



# Setup --------------------------------------------------------------------

CHAIN_FIRST <- 1983L                          # the deck's first year, and the start states'
CHAIN_LAST  <- 2024L                          # its state starts the forward runs of 2025
BLOCK_YEARS <- 7L
BLOCKS      <- seq(CHAIN_FIRST, CHAIN_LAST, by = BLOCK_YEARS)

chain_stop <- function(...) stop(paste0(...), call. = FALSE)

# the first year of the block that holds a link
block_of <- function(year) BLOCKS[findInterval(year, BLOCKS)]

# where a block is kept, from the repo root. The cache takes the path as part of an entry's name,
# so the folder is named by what the states depend on, not by the arm or branch that asks: a control
# arm finds the chain made for the same source on the default branch
block_dir <- function(inputs, first) {
  file.path("runs/gh_chain", paste(inputs[["resolution"]], inputs[["build"]], substr(inputs_md5(inputs), 1, 12), sep = "_"), first)
}

# the executables' root of a source: the control tree's are under ctl/
exe_root_of <- function(source) if (source == "control") "ctl" else "."
exe_of <- function(build, source) {
  file.path(exe_root_of(source), if (build == "prod") "build" else "build_checked", "sav6.exe")
}

# one line of git's answer
git_line <- function(...) {
  out <- system2("git", c(...), stdout = TRUE)
  if (! is.null(attr(out, "status")) || length(out) != 1L) chain_stop("git ", paste(c(...), collapse = " "), " failed")
  out
}

# pass values on to the workflow's next steps, and print them
put_output <- function(...) {
  x    <- c(...)
  line <- paste0(names(x), "=", x)
  f    <- Sys.getenv("GITHUB_OUTPUT")
  if (nzchar(f)) cat(line, file = f, sep = "\n", append = TRUE)
  cat(line, sep = "\n")
}

# copy a file packed or unpacked, in pieces (a 100 m state is 234 MB)
copy_gz <- function(from, to, pack) {
  a <- if (pack) file(from, "rb") else gzfile(from, "rb")
  on.exit(close(a))
  b <- if (pack) gzfile(to, "wb", compression = 6) else file(to, "wb")
  on.exit(close(b), add = TRUE)
  while (length(x <- readBin(a, "raw", 2^24)) > 0) writeBin(x, b)
  invisible(to)
}

# the year and month a state was taken at, and its cell width, from its text header
read_state_header <- function(hdr) {
  lines <- readLines(hdr, warn = FALSE)
  value <- function(key, n) {
    l <- grep(paste0("^\\s*", key, "\\s"), lines, value = TRUE)
    if (length(l) != 1L) return(rep(NA_integer_, n))
    suppressWarnings(as.integer(strsplit(trimws(l), "\\s+")[[1]][1 + seq_len(n)]))
  }
  list(year = value("state_end_of", 2)[1], month = value("state_end_of", 2)[2],
       cell = value("cell_width_m", 1))
}

# stop unless a state was taken at the end of December of `year` at this resolution
check_state <- function(hdr, year, resolution) {
  h <- read_state_header(hdr)
  if (! identical(c(h$year, h$month, h$cell), as.integer(c(year, 12L, resolution))))
    chain_stop("the state is of ", h$year, "-", h$month, " at ", h$cell, " m, not of ", year, "-12 at ", resolution, " m")
  invisible(TRUE)
}



# A link -------------------------------------------------------------------

# the settings of one link: every herd held to the population file, removals off,
# the state read at the start and written at the end
link_config <- function(year, from, build, resolution, source, runs_dir) {
  root <- normalizePath(getwd(), winslash = "/")
  SAVANNA::sv_config(scenario = paste0("link_", year), seed = NULL,
                     parm_dir = file.path(root, "parm"), gis_dir = file.path(root, "gis"),
                     statesv_dir = file.path(root, "statesv"), spinup = TRUE, spinup_from = from,
                     exe = normalizePath(exe_of(build, source), winslash = "/"),
                     runs_dir = runs_dir, resolution = resolution, horizon = 12L, start_year = year,
                     random_weather = FALSE,
                     params = list("simcon.prm" = list(ipopfix = rep(1L, 10), istatesv = 3L),
                                   "CULL.PRM"   = list(imgmt = 0L)))
}



# Keys ---------------------------------------------------------------------

# md5 of the staged deck of one year's link, with the paths of the working and program folders taken out
staged_deck_md5 <- function(year, build, resolution, source) {
  # made first and named after: Windows gives only a folder that exists its full name, and the
  # staged deck holds that one, however the temporary folder is written
  dir  <- tempfile("chain_key_")
  dir.create(dir)
  dir  <- normalizePath(dir, winslash = "/", mustWork = TRUE)
  on.exit(unlink(dir, recursive = TRUE))
  # the state's bytes are named by its Git tree: an empty pair is enough to stage a deck
  from <- file.path(dir, "from")
  dir.create(from)
  file.create(file.path(from, c("statesvout.bin", "statesvout.hdr")))
  work  <- SAVANNA::sv_prepare_run(link_config(year, from, build, resolution, source, dir), run_id = "deck")
  files <- sort(list.files(work$parm))
  # (the program's folder first: the control tree's lies inside the working folder)
  here  <- c(dirname(normalizePath(exe_of(build, source), winslash = "/")), dir, normalizePath(getwd(), winslash = "/"))
  here  <- unique(c(here, gsub("/", "\\", here, fixed = TRUE)))
  sums  <- vapply(file.path(work$parm, files), function(f) {
    if (! basename(f) %in% c("svpaths.dat", "simcon.prm")) return(unname(tools::md5sum(f)))
    txt <- readLines(f, warn = FALSE)
    for (h in here) txt <- gsub(h, "<here>", txt, fixed = TRUE, useBytes = TRUE)
    text_md5(txt)
  }, "")
  text_md5(paste(files, sums))
}

text_md5 <- function(lines) {
  f <- tempfile()
  on.exit(unlink(f))
  writeBin(charToRaw(paste0(paste(lines, collapse = "\n"), "\n")), f)
  unname(tools::md5sum(f))
}

# what the states of a chain depend on, one named value each
chain_inputs <- function(build, resolution, source) {
  commit <- if (source == "control") trimws(grep("^[0-9a-f]{40}", readLines("tools/gh/control_commit.txt"), value = TRUE)[1])
            else "HEAD"
  info   <- file.path(exe_root_of(source), "BUILD_INFO.txt")
  c(source_tree = git_line("rev-parse", paste0(commit, ":src")),
    makefile    = git_line("rev-parse", paste0(commit, ":Makefile")),
    maps_tree   = git_line("rev-parse", "HEAD:gis"),
    states_tree = git_line("rev-parse", "HEAD:statesv"),
    first_deck  = staged_deck_md5(CHAIN_FIRST, build, resolution, source),
    last_deck   = staged_deck_md5(CHAIN_LAST, build, resolution, source),
    compiler    = if (file.exists(info)) readLines(info, n = 1L, warn = FALSE) else chain_stop("no ", info),
    build       = build,
    resolution  = as.character(resolution),
    script      = git_line("rev-parse", "HEAD:tools/gh/chain.R"))
}

inputs_md5 <- function(inputs) text_md5(paste(names(inputs), inputs))

chain_key <- function(inputs, first) {
  paste("chain", inputs[["resolution"]], inputs[["build"]], first, inputs_md5(inputs), sep = "-")
}



# Make a block -------------------------------------------------------------

make_block <- function(build, resolution, source, first) {
  years  <- seq(first, min(first + BLOCK_YEARS - 1L, CHAIN_LAST))
  inputs <- chain_inputs(build, resolution, source)
  store  <- block_dir(inputs, first)
  key    <- chain_key(inputs, first)
  unlink(store, recursive = TRUE)
  dir.create(store, recursive = TRUE)
  runs   <- file.path(normalizePath(getwd(), winslash = "/"), "runs/gh/_chain")
  unlink(runs, recursive = TRUE)
  dir.create(runs, recursive = TRUE)

  # the state the block starts from: the deck's, or the last one of the block before
  from <- if (first == CHAIN_FIRST) NULL
          else take_state(first, resolution, inputs, file.path(runs, "from"))$dir
  rows <- list()
  for (year in years) {
    t0 <- Sys.time()
    r  <- SAVANNA::sv_run(link_config(year, from, build, resolution, source, runs),
                          quiet = TRUE, progress = FALSE, postprocess = FALSE, timeout = 3600)
    if (r$status != 0 || ! isTRUE(r$verdict$ok))
      chain_stop("link ", year, " failed: exit ", r$status, "; ", r$verdict$reason)
    dump <- file.path(r$out_dir, c("statesvout.bin", "statesvout.hdr"))
    check_state(dump[2], year, resolution)
    copy_gz(dump[1], file.path(store, paste0("state_", year, ".bin.gz")), pack = TRUE)
    file.copy(dump[2], file.path(store, paste0("state_", year, ".hdr")))
    simcon <- SAVANNA::sv_read_parm(file.path(r$parm_dir, "simcon.prm"))
    rows[[length(rows) + 1L]] <-
      data.frame(year = year, resolution = resolution, build = build, source = source,
                 state_in_md5 = unname(tools::md5sum(file.path(r$run_dir, "statesv/statesvout.bin"))),
                 state_md5    = unname(tools::md5sum(dump[1])),
                 header_md5   = unname(tools::md5sum(dump[2])),
                 ipopfix      = paste(SAVANNA::sv_get_parm(simcon, "ipopfix"), collapse = " "),
                 imgmt        = SAVANNA::sv_get_parm(SAVANNA::sv_read_parm(file.path(r$parm_dir, "CULL.PRM")), "imgmt"),
                 exe_md5      = unname(tools::md5sum(exe_of(build, source))),
                 commit       = git_line("rev-parse", "HEAD"),
                 key          = key,
                 seconds      = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1))
    write.csv(do.call(rbind, rows), file.path(store, "LINKS.csv"), row.names = FALSE)
    cat("link ", year, ": state ", rows[[length(rows)]]$state_md5, ", ", rows[[length(rows)]]$seconds, " s\n", sep = "")
    # the next link starts from this one's folder; the one before is done with
    old  <- setdiff(list.dirs(runs, recursive = FALSE), normalizePath(r$run_dir, winslash = "/"))
    unlink(old, recursive = TRUE)
    from <- r$out_dir
  }
  write.csv(data.frame(input = names(inputs), value = unname(inputs)), file.path(store, "INPUTS.csv"), row.names = FALSE)
  unlink(runs, recursive = TRUE)
  invisible(store)
}



# Take a state -------------------------------------------------------------

# unpack the state an arm that starts in January of `start_year` begins from into `to`, as
# statesvout.bin and .hdr, and check it: the key it was made under, the md5 the chain recorded,
# the year, the resolution. `inputs` is chain_inputs() of the arm's own tree and build
take_state <- function(start_year, resolution, inputs, to) {
  year  <- start_year - 1L
  if (year < CHAIN_FIRST || year > CHAIN_LAST)
    chain_stop("no state for a start in ", start_year, ": the chain holds the Decembers of ", CHAIN_FIRST, " to ", CHAIN_LAST)
  store <- block_dir(inputs, block_of(year))
  gz    <- file.path(store, paste0("state_", year, ".bin.gz"))
  links <- file.path(store, "LINKS.csv")
  if (! file.exists(gz) || ! file.exists(links)) chain_stop("the state of December ", year, " is not here: ", gz)
  row <- read.csv(links, colClasses = "character")
  row <- row[row$year == year, ]
  if (nrow(row) != 1L) chain_stop("the chain has no record of December ", year, ": ", links)
  if (row$key != chain_key(inputs, block_of(year)))
    chain_stop("the state of December ", year, " was made for another model, deck or compiler: ", row$key)
  dir.create(to, recursive = TRUE, showWarnings = FALSE)
  bin <- file.path(to, "statesvout.bin")
  hdr <- file.path(to, "statesvout.hdr")
  copy_gz(gz, bin, pack = FALSE)
  file.copy(file.path(store, paste0("state_", year, ".hdr")), hdr, overwrite = TRUE)
  md5 <- unname(tools::md5sum(c(bin, hdr)))
  if (! identical(md5, c(row$state_md5, row$header_md5)))
    chain_stop("the state of December ", year, " is not the one the chain recorded")
  check_state(hdr, year, resolution)
  list(dir = to, link = row, inputs = file.path(store, "INPUTS.csv"))
}



# The arms of a job --------------------------------------------------------

# the start year in an arms table's cell; blank, or no column, is the deck's first year
start_year_of <- function(arm) {
  cell <- if (is.null(arm$start_year)) "" else trimws(as.character(arm$start_year))
  if (is.na(cell) || ! nzchar(cell)) return(CHAIN_FIRST)
  year <- suppressWarnings(as.integer(cell))
  if (is.na(year) || as.character(year) != cell || year < CHAIN_FIRST || year > CHAIN_LAST + 1L)
    chain_stop("arm ", arm$arm, ": start_year must be a year from ", CHAIN_FIRST, " to ", CHAIN_LAST + 1L, ", not ", cell)
  year
}

# which tree an arm's executable comes from (the plan job's rule)
source_of <- function(arm, df_arms) {
  src <- if (is.null(df_arms$source)) rep("", nrow(df_arms)) else ifelse(is.na(df_arms$source), "", df_arms$source)
  if (! "candidate" %in% src) return("single")
  own <- src[df_arms$arm == arm$arm]
  if (own == "") "control" else own
}

# the key and folder of each block the named arms start from, for up to four fetch steps
need_blocks <- function(arm_names, arms_file) {
  df_arms <- read.csv(arms_file, stringsAsFactors = FALSE, comment.char = "#")
  want    <- list()
  for (a in arm_names) {
    arm  <- df_arms[df_arms$arm == a, ]
    year <- start_year_of(arm)
    if (year == CHAIN_FIRST) next
    inputs <- chain_inputs(arm$build, as.integer(arm$resolution), source_of(arm, df_arms))
    first  <- block_of(year - 1L)
    want[[length(want) + 1L]] <- data.frame(key = chain_key(inputs, first), path = block_dir(inputs, first))
  }
  df <- if (length(want)) unique(do.call(rbind, want)) else data.frame(key = character(), path = character())
  for (i in seq_len(4L)) {
    put_output(setNames(if (i > nrow(df)) c("", "") else c(df$key[i], df$path[i]), paste0(c("key", "path"), i)))
  }
  invisible(df)
}



# Run ----------------------------------------------------------------------

# only when called by Rscript, so that run_arm.R and tests can source the functions
if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (args[1] == "key") {
    inputs <- chain_inputs(args[2], as.integer(args[3]), args[4])
    cat(paste0("  ", names(inputs), ": ", inputs), sep = "\n")
    for (b in BLOCKS) put_output(setNames(chain_key(inputs, b), paste0("key", b)))
    put_output(c(dir = dirname(block_dir(inputs, BLOCKS[1]))))
  } else if (args[1] == "make") {
    make_block(args[2], as.integer(args[3]), args[4], as.integer(args[5]))
  } else if (args[1] == "need") {
    need_blocks(args[-1], Sys.getenv("ARMS", unset = "tools/gh/arms.csv"))
  } else chain_stop("usage: chain.R key | make | need")
}
