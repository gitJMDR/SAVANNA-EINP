# Run one arm of tools/gh/arms.csv on a GitHub runner -------------------------
#
# Called by .github/workflows/model-runs.yml, once per arm (up to four arms of
# one job run side by side, each in its own Rscript process):
#   Rscript tools/gh/run_arm.R <arm> [arms table]
# It also runs on the owner's computer from the repo root, which is how a
# runner's outputs are compared with a local run (tools/gh/README.md).
# Everything of the arm is written under runs/gh/<arm>/; what its artifact holds is
# gathered (as links to the same files) under runs/gh_up/<arm>/. The executables are
# read from $SAV_EXE_ROOT/build/ and $SAV_EXE_ROOT/build_checked/; without
# that variable, from the repo root.
#
# Base R and the SAVANNA package only: every extra package is installed again
# on every runner, so the tidyverse is left out on purpose.



# Setup --------------------------------------------------------------------

library(SAVANNA)
source("tools/gh/chain.R")   # start_year_of(), source_of(), take_state()

args      <- commandArgs(trailingOnly = TRUE)
arm_name  <- args[1]
arms_file <- if (length(args) > 1) args[2] else "tools/gh/arms.csv"

# the repo root is the working directory, here and on the runner; each arm
# has a folder of its own, so two arms on one machine do not meet
root     <- normalizePath(getwd(), winslash = "/")
runs_dir <- file.path(root, "runs/gh", arm_name)
dir.create(runs_dir, recursive = TRUE, showWarnings = FALSE)

# the two builds the workflow makes (same paths as a local build), under the
# root the workflow names: the control tree's executables sit under ctl/
exe_root <- Sys.getenv("SAV_EXE_ROOT", unset = root)
exes     <- c(prod    = file.path(exe_root, "build/sav6.exe"),
              checked = file.path(exe_root, "build_checked/sav6.exe"))

# which of an arm's output files its artifact holds, one TRUE or FALSE per file:
#   "all", and blank at 500 m      every file
#   "no_images", blank at 100 m    every file but image1.img and image2.img
#   names, separated by ";"        those files only; * stands for any characters
# A name that matches no output stops the arm after its md5 table is written (`absent`)
choose_uploads <- function(files, upload, resolution) {
  if (upload == "all" || (upload == "" && resolution == 500)) return(list(up = rep(TRUE, length(files)), absent = character()))
  if (upload %in% c("", "no_images")) return(list(up = ! files %in% c("image1.img", "image2.img"), absent = character()))
  want <- trimws(strsplit(upload, ";", fixed = TRUE)[[1]])
  want <- want[nzchar(want)]
  hit  <- vapply(want, function(w) grepl(glob2rx(w), files), logical(length(files)))
  hit  <- matrix(hit, nrow = length(files))
  list(up = rowSums(hit) > 0, absent = want[colSums(hit) == 0])
}

# which files of runs/gh/<arm>/ (paths below it) the artifact holds: the arm's records and its
# deck, run.log and runtime.out, and the output files `chosen`. Never the start state (run
# folder, _state/, _root/). A run that stopped (`finished` FALSE) keeps the raw layout, out/:
# its tables come, to see why. console.log and the tree file are put there by the workflow
choose_artifact <- function(files, run, out_sub, chosen, finished) {
  in_run <- startsWith(files, paste0(run, "/"))
  rel    <- substring(files, nchar(run) + 2L)
  (! in_run & dirname(files) %in% c(".", "_arms_in") & ! files %in% c("console.log", "ENDED", "PID") & ! startsWith(files, "TREE_")) |
    (in_run & (rel %in% c("run.log", "STATUS.dcf", "MANIFEST.dcf", "CHANGES.md", paste0(out_sub, "/", c("runtime.out", chosen))) |
                 startsWith(rel, "parm/") | (startsWith(rel, "config/") & ! startsWith(rel, "config/statesv/")) |
                 (! finished & startsWith(rel, "out/") & ! grepl("[.](img|bin)$", rel))))
}

# where an arm's start state comes from when its "state" cell is not blank:
#   tools/gh/setup/<name>.bin.gz   a packed state sent with the batch, its header <name>.hdr beside it
#   from:<arm>                     the state another arm of the same job leaves at its end
parse_state_cell <- function(cell) {
  if (grepl("^from:[A-Za-z0-9_]+$", cell)) return(list(kind = "arm", name = sub("^from:", "", cell)))
  if (grepl("^tools/gh/setup/[^/]+[.]bin[.]gz$", cell)) return(list(kind = "file", name = cell))
  stop("the state cell must be blank, tools/gh/setup/<name>.bin.gz or from:<arm>, not \"", cell, "\"", call. = FALSE)
}

# a state must end in the December before the arm's January, at the arm's resolution. A state of
# the first format carries no date (NA): the arm's own log then says what it was
check_given_state <- function(hdr, start_year, resolution) {
  h <- read_state_header(hdr)
  if (is.na(h$year)) return(invisible(message("the state's header has no date: its year is not checked")))
  check_state(hdr, start_year - 1L, resolution)
}

# the marker an arm leaves when it ends: "ok" and the folder of its outputs, or "failed"
mark_end <- function(dir, word, out = "") writeLines(c(word, out), file.path(dir, "ENDED"))

# wait until another arm of this job has ended; its output folder, or stop when it failed, when its
# process is gone without a word (a crash), or when it has not begun after `patience` seconds
wait_for_arm <- function(dir, name, pause = 5, patience = 600) {
  f     <- file.path(dir, "ENDED")
  pid   <- file.path(dir, "PID")
  ended <- function() file.exists(f) && length(readLines(f, warn = FALSE)) >= 2
  since <- Sys.time()
  while (! ended()) {
    if (file.exists(pid)) {
      # (looked at once more after the process is gone: it may have ended in between)
      if (! as.integer(readLines(pid, warn = FALSE)[1]) %in% ps::ps_pids() && ! ended())
        stop("arm ", name, ", whose end state this arm starts from, is gone without a word", call. = FALSE)
    } else if (difftime(Sys.time(), since, units = "secs") > patience) {
      stop("arm ", name, ", whose end state this arm starts from, has not begun", call. = FALSE)
    }
    Sys.sleep(pause)
  }
  end <- readLines(f, warn = FALSE)
  if (end[1] != "ok") stop("arm ", name, ", whose end state this arm starts from, failed", call. = FALSE)
  if (! all(file.exists(file.path(end[2], c("statesvout.bin", "statesvout.hdr")))))
    stop("arm ", name, " left no end state: its deck needs istatesv 1, 3 or 5", call. = FALSE)
  end[2]
}

# the processor's model name, for TIMES.csv (runners differ in speed by
# processor); NA if it cannot be read
read_cpu <- function() {
  cpu <- tryCatch(
    if (.Platform$OS.type == "windows") {
      system2("powershell", c("-NoProfile", "-Command", "(Get-CimInstance Win32_Processor).Name"),
              stdout = TRUE, stderr = FALSE)
    } else {
      sub("^[^:]*:\\s*", "", grep("^model name", readLines("/proc/cpuinfo"), value = TRUE))
    },
    error   = function(e) character(0),
    warning = function(w) character(0))
  cpu <- trimws(cpu)
  cpu <- cpu[nzchar(cpu)]
  if (length(cpu)) cpu[1] else NA_character_
}



# Read the arm ---------------------------------------------------------------

# an arm that stops says so to an arm that waits for it
unlink(file.path(runs_dir, "ENDED"))
writeLines(as.character(Sys.getpid()), file.path(runs_dir, "PID"))
options(error = quote({ mark_end(runs_dir, "failed"); quit(status = 1) }))

df_arms <- read.csv(arms_file, stringsAsFactors = FALSE, comment.char = "#")
arm     <- df_arms[df_arms$arm == arm_name, ]
stopifnot("arm not found, or found twice" = nrow(arm) == 1,
          "build must be prod or checked" = arm$build %in% names(exes),
          "resolution must be 100 or 500" = arm$resolution %in% c(100, 500),
          "months must be positive"       = arm$months > 0,
          "executable not found"          = file.exists(exes[[arm$build]]))

# the "upload" column says which outputs the arm's artifact holds (choose_uploads()
# above). A single word without a dot is a typo of "all" or "no_images": stop here,
# before the model runs
upload <- if (is.null(arm$upload) || is.na(arm$upload)) "" else trimws(as.character(arm$upload))
if (! upload %in% c("", "all", "no_images") && ! grepl("^[A-Za-z0-9_*-]+([.][A-Za-z0-9_*-]+)+(\\s*;\\s*[A-Za-z0-9_*-]+([.][A-Za-z0-9_*-]+)+)*$", upload))
  stop(sprintf("arm '%s': upload must be blank, \"all\", \"no_images\" or file names separated by \";\", not \"%s\"",
               arm$arm, upload), call. = FALSE)

# the year the arm starts in (January), and the tree its executable is from. An arm that names its
# start state may start in any year of the weather record; the census chain holds 1983 to 2025
state_cell <- if (is.null(arm$state) || is.na(arm$state)) "" else trimws(as.character(arm$state))
given      <- if (nzchar(state_cell)) parse_state_cell(state_cell) else NULL
start_year <- if (is.null(given) || is.null(arm$start_year) || is.na(arm$start_year)) start_year_of(arm) else as.integer(arm$start_year)
stopifnot("start_year must be a year" = isTRUE(start_year >= 1901L && start_year <= 2025L))
arm$start_year <- start_year   # a setup file reads the year, never a blank
tree       <- source_of(arm, df_arms)

# the "job" column names the arms that share a runner (blank: a job of its own)
job <- if (is.null(arm$job) || is.na(arm$job)) "" else as.character(arm$job)

# an arm that changes anything names an R file in its "setup" column. That file
# defines one of two functions:
#   arm_args(arm): extra arguments for sv_config() (params, preset, fire, mgmt,
#     ...); the arm runs through sv_run() and its folder holds out/, parm/ and
#     run.log. scoring/score.R cannot judge such a folder (no STATUS.dcf or
#     MANIFEST.dcf).
#   arm_spec(arm) (E-12): the arm as an arm of the package's arm runner, a list
#     with start_year and edits (a data frame op, file, key, value in the form of
#     arm_edits.csv, `arm` left out), and optionally experiment, note and actions (a
#     list of sv_mgmt_action(): the arm's own mgmt_actions.prm). The arm
#     runs through sv_run_arms(), and its folder arrives as an arm folder:
#     STATUS.dcf, MANIFEST.dcf, CHANGES.md, config/ and native/, which
#     scoring/score.R reads.
# An empty cell means the deck as committed, through sv_run().
extra <- list()
spec  <- NULL
if (! is.na(arm$setup) && nzchar(arm$setup)) {
  source(arm$setup, local = TRUE)
  has_args <- exists("arm_args", inherits = FALSE)
  has_spec <- exists("arm_spec", inherits = FALSE)
  if (has_args == has_spec)
    stop(sprintf("setup file %s must define exactly one of arm_args() and arm_spec()", arm$setup),
         call. = FALSE)
  if (has_args) extra <- arm_args(arm) else spec <- arm_spec(arm)
}
layout <- if (is.null(spec)) "out" else "arm"

# a start year in the setup file must be the table's: the table's is the one the
# workflow fetched a state for (a blank cell is 1983)
setup_year <- if (layout == "arm") spec$start_year else extra$start_year
if (! is.null(setup_year) && ! isTRUE(as.integer(setup_year) == start_year))
  stop(sprintf("arm %s: its setup file starts in %s and the arms table in %d (column start_year; blank is %d)",
               arm$arm, setup_year, start_year, CHAIN_FIRST), call. = FALSE)
# nor may an arm_args() setup set it behind the table's back (sv_read_arms() refuses it for the other form)
if ("nystrt" %in% names(unlist(unname(extra$params), recursive = FALSE)))
  stop(sprintf("arm %s: its setup file sets nystrt; give the year in the arms table's start_year", arm$arm), call. = FALSE)

# the state the arm starts from: the deck's of January 1983, or the census chain's of
# the December before, checked against the chain's own record (chain.R, take_state())
state <- NULL
if (! is.null(given)) {
  # a state sent with the batch, or left by another arm of this job (W-13)
  to <- file.path(runs_dir, "_state")
  dir.create(to, showWarnings = FALSE)
  if (given$kind == "file") {
    copy_gz(given$name, file.path(to, "statesvout.bin"), pack = FALSE)
    ok <- file.copy(sub("[.]bin[.]gz$", ".hdr", given$name), file.path(to, "statesvout.hdr"), overwrite = TRUE)
  } else {
    left <- wait_for_arm(file.path(root, "runs/gh", given$name), given$name)
    ok   <- all(file.copy(file.path(left, c("statesvout.bin", "statesvout.hdr")), to, overwrite = TRUE))
  }
  if (! ok) stop("could not take the start state ", state_cell, call. = FALSE)
  check_given_state(file.path(to, "statesvout.hdr"), start_year, as.integer(arm$resolution))
  state <- list(dir = to, link = list(key = state_cell, state_md5 = unname(tools::md5sum(file.path(to, "statesvout.bin")))))
} else if (start_year > CHAIN_FIRST)
  state <- take_state(start_year, as.integer(arm$resolution), chain_inputs(arm$build, as.integer(arm$resolution), tree),
                      file.path(runs_dir, "_state"))



# Run ------------------------------------------------------------------------

if (layout == "out") {
  extra$start_year <- NULL
  if (! is.null(state)) extra <- c(extra, list(start_year = start_year, spinup_from = state$dir))
  config <- do.call(sv_config,
                    c(list(scenario    = arm$arm,
                           seed        = if (is.na(arm$seed)) NULL else arm$seed,
                           project_dir = root,
                           exe         = exes[[arm$build]],
                           runs_dir    = runs_dir,
                           resolution  = arm$resolution,
                           horizon     = arm$months,
                           spinup      = TRUE),
                      extra))

  time_start <- Sys.time()
  result     <- sv_run(config, quiet = TRUE, postprocess = FALSE, overwrite = TRUE)
  seconds    <- as.numeric(difftime(Sys.time(), time_start, units = "secs"))
} else {
  # the arm as a one-arm arms folder (arms format version 1) under
  # runs/gh/<arm>/_arms_in/ (a name that does not start with the arm's, so it is never taken for the run
  # folder), read and validated by sv_read_arms(), run by sv_run_arms() into
  # runs/gh/<arm>/<arm>/. A blank seed cell is the deck's own iseed, written
  # out because the arm runner needs a seed. The arm runner reads parm/, gis/, statesv/
  # and the executable under one root, so the arm gets a root of its own,
  # runs/gh/<arm>/_root/, with its start state and the executable this job's tree
  # built (SAV_EXE_ROOT) in it.
  stopifnot("arm_spec() must give edits (a data frame, possibly with no rows)" = is.data.frame(spec$edits),
            "arm_spec() edits need the columns op, file, key, value" =
              identical(sort(names(spec$edits)), c("file", "key", "op", "value")))
  seed <- if (is.na(arm$seed)) {
    as.integer(sv_get_parm(sv_read_parm(file.path(root, "parm/simcon.prm")), "iseed"))
  } else as.integer(arm$seed)
  arm_root <- file.path(runs_dir, "_root")
  unlink(arm_root, recursive = TRUE)
  exe_rel  <- if (arm$build == "prod") "build/sav6.exe" else "build_checked/sav6.exe"
  for (d in c("statesv", "cand", dirname(exe_rel), "tools/gh")) dir.create(file.path(arm_root, d), recursive = TRUE)
  copied <- c(file.copy(file.path(root, c("parm", "gis")), arm_root, recursive = TRUE),
              file.copy(exes[[arm$build]], file.path(arm_root, exe_rel)))
  # a replace_file edit may name a file sent beside the setup file
  if (dir.exists("tools/gh/setup")) copied <- c(copied, file.copy("tools/gh/setup", file.path(arm_root, "tools/gh"), recursive = TRUE))
  state_from <- if (is.null(state)) file.path(root, "statesv", sprintf("statesvout%d", arm$resolution))
                else file.path(state$dir, "statesvout")
  copied <- c(copied, file.copy(paste0(state_from, c(".bin", ".hdr")),
                                file.path(arm_root, "statesv", sprintf("statesvout%d%s", arm$resolution, c(".bin", ".hdr")))))
  if (! all(copied)) stop(sprintf("arm %s: its root could not be filled", arm$arm), call. = FALSE)
  # the arm's own removals and other management actions, as its mgmt_actions.prm
  if (! is.null(spec$actions)) {
    sv_write_mgmt_actions(spec$actions, file.path(arm_root, "cand/mgmt_actions.prm"),
                          header = sprintf("%s: the management actions of its setup file", arm$arm))
    spec$edits <- rbind(spec$edits[, c("op", "file", "key", "value")],
                        data.frame(op = "replace_file", file = "mgmt_actions.prm", key = "", value = "cand/mgmt_actions.prm"))
  }
  in_dir <- file.path(runs_dir, "_arms_in")
  dir.create(in_dir, showWarnings = FALSE)
  df_in <- data.frame(arm = arm$arm,
                      experiment = if (is.null(spec$experiment)) "gh_run" else spec$experiment,
                      role = "matched_control", control = "",
                      resolution = arm$resolution, start_year = start_year,
                      months = arm$months, seed = seed, exe = arm$build, prediction = "",
                      note = if (is.null(spec$note)) "" else spec$note)
  df_edits <- data.frame(arm = rep(arm$arm, nrow(spec$edits)), spec$edits[, c("op", "file", "key", "value")])
  write.csv(df_in, file.path(in_dir, "arms.csv"), row.names = FALSE)
  write.csv(df_edits, file.path(in_dir, "arm_edits.csv"), row.names = FALSE)
  arms_in <- sv_read_arms(in_dir, root = arm_root)

  time_start <- Sys.time()
  res_arms   <- sv_run_arms(arms_in, names = arm$arm, runs_dir = runs_dir, quiet = TRUE)
  seconds    <- as.numeric(difftime(Sys.time(), time_start, units = "secs"))
  # the arm runner keeps a complete folder whose fingerprint still holds
  # ("complete, kept") instead of running it again; sv_run() here always
  # re-ran (overwrite = TRUE). An arm that was not run now is not a result
  # of this job: stop, as for any other failure to run
  if (! res_arms$action[1] %in% c("ran", "staging failed"))
    stop(sprintf("arm %s was not run by this job (sv_run_arms(): %s); remove runs/gh/%s/ first",
                 arm$arm, res_arms$action[1], arm$arm), call. = FALSE)
  # the same verdict sv_run() gives (sv_run_arms() records it in STATUS.dcf)
  result <- list(verdict = list(ok     = isTRUE(res_arms$complete[1]),
                                reason = if (nzchar(res_arms$reason[1])) res_arms$reason[1] else NULL))
}



# Record the time and a fingerprint of every output --------------------------

df_time <- data.frame(arm = arm$arm, build = arm$build, resolution = arm$resolution,
                      months = arm$months, seconds = round(seconds, 1),
                      seconds_per_month = round(seconds / arm$months, 1),
                      cores = parallel::detectCores(), machine = Sys.info()[["nodename"]])

# did the model finish? sv_run() judges it (exit status 0, "Done!" in run.log,
# the last month reached, and no overflowed field in a table output); a job
# must not show green when the model stopped. A failed run's seconds are not a
# speed: read TIMES.csv rows with finished == TRUE only
finished <- isTRUE(result$verdict$ok)
df_time$finished <- finished

# which job the arm ran in, and on which processor
df_time$job <- job
df_time$cpu <- read_cpu()
df_time$layout <- layout   # out: sv_run(); arm: sv_run_arms() (E-12)

# the run's own folder
run_dir <- list.dirs(runs_dir, recursive = FALSE)
run_dir <- run_dir[startsWith(basename(run_dir), arm$arm)][1]

# the state the run started from (W-13): the md5 of the copy in the run's own folder, which is
# what the model read, and the key of the chain that made it ("deck": the committed state)
state_read <- file.path(run_dir, if (layout == "out" || ! finished) "statesv" else "config/statesv", "statesvout.bin")
df_time$start_year <- start_year
df_time$state_md5  <- unname(tools::md5sum(state_read))
df_time$state_key  <- if (is.null(state)) "deck" else state$link$key
if (! is.null(state)) {
  if (finished && ! identical(df_time$state_md5, state$link$state_md5))
    stop(sprintf("arm %s read the state %s, not the %s it was given", arm$arm, df_time$state_md5, state$link$state_md5), call. = FALSE)
  # what the chain's key stands for, line by line
  if (! is.null(state$inputs)) invisible(file.copy(state$inputs, file.path(runs_dir, "STATE_INPUTS.csv"), overwrite = TRUE))
}

# the deck the model read must be the table's run: a setup file can still set these keys, and a run of
# another length or start, or one that did not read its state, is not the arm that was asked for
if (finished) {
  simcon <- sv_read_parm(file.path(run_dir, if (layout == "out") "parm" else "config/parm", "simcon.prm"))
  ran    <- vapply(c("nystrt", "nmnths", "istatesv", "mstrt"), function(k) as.integer(sv_get_parm(simcon, k)), 1L)
  if (ran[["mstrt"]] != 1L || ran[["nystrt"]] != start_year || ran[["nmnths"]] != arm$months)
    stop(sprintf("arm %s ran %d months from %d, not the table's %d from %d", arm$arm, ran[["nmnths"]], ran[["nystrt"]], arm$months, start_year), call. = FALSE)
  if (! is.null(state) && ! ran[["istatesv"]] %in% c(2L, 3L, 5L))
    stop(sprintf("arm %s has istatesv %d: it did not read its start state", arm$arm, ran[["istatesv"]]), call. = FALSE)
}

# md5 of each output file, so two runs can be compared without downloading them.
# runtime.out is left out: it holds timings and differs between any two runs.
# the outputs are under out/ (arm_args() or no setup) or native/ (arm_spec())
out_sub   <- if (layout == "out") "out" else "native"
out_files <- list.files(file.path(run_dir, out_sub), recursive = TRUE)
out_files <- out_files[basename(out_files) != "runtime.out"]
df_md5    <- data.frame(file = out_files,
                        md5  = unname(tools::md5sum(file.path(run_dir, out_sub, out_files))))

# one line that identifies the whole run: the md5 of the list of md5s, taken
# over the file and md5 columns only, so it does not depend on the upload column
# and stays comparable with runs made before that column existed
md5_list <- tempfile(fileext = ".csv")
write.csv(df_md5, md5_list, row.names = FALSE)
fingerprint <- unname(tools::md5sum(md5_list))

# a third column says whether the file is in the artifact: FALSE for the files
# the upload column leaves out (their md5 is still listed, for comparison)
chosen <- choose_uploads(out_files, upload, arm$resolution)
df_md5$uploaded <- chosen$up
# names in the upload cell that no output has: the job ends red, and fetch_batch.R says so
df_time$not_written <- paste(chosen$absent, collapse = ";")
write.csv(df_time, file.path(runs_dir, "TIMES.csv"), row.names = FALSE)
# a fourth column names the folder the files are in, for fetch_batch.R (E-12)
df_md5$folder <- rep(out_sub, nrow(df_md5))
write.csv(df_md5, file.path(runs_dir, sprintf("MD5_%s.csv", arm$arm)), row.names = FALSE)

# gather what the artifact holds under runs/gh_up/<arm>/ (hard links, so nothing is copied)
up_dir    <- file.path(root, "runs/gh_up", arm_name)
all_files <- list.files(runs_dir, recursive = TRUE, all.files = TRUE)
keep      <- choose_artifact(all_files, basename(run_dir), out_sub, out_files[df_md5$uploaded], finished)
for (f in all_files[keep]) {
  to <- file.path(up_dir, f)
  dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
  unlink(to)
  if (! suppressWarnings(file.link(file.path(runs_dir, f), to)) && ! file.copy(file.path(runs_dir, f), to))
    stop("could not gather ", f, " for the artifact", call. = FALSE)
}

# an arm that waits for this one's end state may go on (its outputs are written and hashed)
mark_end(runs_dir, if (finished) "ok" else "failed", if (finished) normalizePath(file.path(run_dir, out_sub), winslash = "/") else "")

print(df_time)
cat(sprintf("%d output files (%d not uploaded), fingerprint %s\n",
            nrow(df_md5), sum(! df_md5$uploaded), fingerprint))

# show the same on the run's summary page on GitHub
summary_file <- Sys.getenv("GITHUB_STEP_SUMMARY")
if (nzchar(summary_file)) {
  cat(sprintf("**%s** (%s, %s m, %s months): %.0f s, %.1f s per simulated month, %d files, fingerprint `%s`\n",
              arm$arm, arm$build, arm$resolution, arm$months, seconds, seconds / arm$months,
              nrow(df_md5), fingerprint),
      file = summary_file, append = TRUE)
}

# fail the job, after the times and fingerprints are written (they are uploaded
# either way), when the model did not finish
if (length(chosen$absent)) {
  message("NOT WRITTEN BY THE RUN, though the upload cell names it: ", paste(chosen$absent, collapse = ", "))
  if (finished) quit(status = 1)
}
if (! finished) {
  reason <- if (is.null(result$verdict$reason)) "no verdict from sv_run()" else result$verdict$reason
  message("RUN FAILED: ", reason)
  if (nzchar(summary_file))
    cat(sprintf("**%s FAILED**: %s\n", arm$arm, reason), file = summary_file, append = TRUE)
  quit(status = 1)
}
