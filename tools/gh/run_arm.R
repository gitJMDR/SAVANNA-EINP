# Run one arm of tools/gh/arms.csv on a GitHub runner -------------------------
#
# Called by .github/workflows/model-runs.yml, once per arm (two arms of one
# job run side by side, each in its own Rscript process):
#   Rscript tools/gh/run_arm.R <arm> [arms table]
# It also runs on the owner's computer from the repo root, which is how a
# runner's outputs are compared with a local run (tools/gh/README.md).
# Everything of the arm is written under runs/gh/<arm>/. The executables are
# read from $SAV_EXE_ROOT/build/ and $SAV_EXE_ROOT/build_checked/; without
# that variable, from the repo root.
#
# Base R and the SAVANNA package only: every extra package is installed again
# on every runner, so the tidyverse is left out on purpose.



# Setup --------------------------------------------------------------------

library(SAVANNA)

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

# does the arm's artifact hold the two image files? Yes for upload "all", and
# for a blank cell at 500 m; no for "no_images", and for a blank cell at 100 m.
# The plan job of the workflow applies the same rule
images_uploaded <- function(upload, resolution) {
  upload == "all" || (upload == "" && resolution == 500)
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

df_arms <- read.csv(arms_file, stringsAsFactors = FALSE, comment.char = "#")
arm     <- df_arms[df_arms$arm == arm_name, ]
stopifnot("arm not found, or found twice" = nrow(arm) == 1,
          "build must be prod or checked" = arm$build %in% names(exes),
          "resolution must be 100 or 500" = arm$resolution %in% c(100, 500),
          "months must be positive"       = arm$months > 0,
          "executable not found"          = file.exists(exes[[arm$build]]))

# the "upload" column says which outputs the workflow leaves out of the arm's
# artifact (the upload step follows the same rule, images_uploaded() above).
# Blank, or a table without the column, means no images at 100 m and everything
# at 500 m; "all" means everything; "no_images" leaves out out/image1.img and
# out/image2.img. Any other value stops here, before the model runs, so a typo
# cannot silently upload more or less than meant
upload <- if (is.null(arm$upload) || is.na(arm$upload)) "" else as.character(arm$upload)
if (! upload %in% c("", "all", "no_images"))
  stop(sprintf("arm '%s': upload must be blank, \"all\" or \"no_images\", not \"%s\"", arm$arm, upload),
       call. = FALSE)
not_uploaded <- if (images_uploaded(upload, arm$resolution)) character(0) else c("image1.img", "image2.img")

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
#     arm_edits.csv, `arm` left out), and optionally experiment and note. The arm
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



# Run ------------------------------------------------------------------------

if (layout == "out") {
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
  # out because the arm runner needs a seed. The executable is the one this
  # job's tree built (SAV_EXE_ROOT), as a path relative to the repo root.
  stopifnot("arm_spec() must give start_year" = ! is.null(spec$start_year),
            "arm_spec() must give edits (a data frame, possibly with no rows)" = is.data.frame(spec$edits),
            "arm_spec() edits need the columns op, file, key, value" =
              identical(sort(names(spec$edits)), c("file", "key", "op", "value")))
  seed <- if (is.na(arm$seed)) {
    as.integer(sv_get_parm(sv_read_parm(file.path(root, "parm/simcon.prm")), "iseed"))
  } else as.integer(arm$seed)
  exe_rel <- substring(normalizePath(exes[[arm$build]], winslash = "/"), nchar(root) + 2L)
  stopifnot("the executable must lie under the repo root" =
              startsWith(normalizePath(exes[[arm$build]], winslash = "/"), paste0(root, "/")))
  in_dir <- file.path(runs_dir, "_arms_in")
  dir.create(in_dir, showWarnings = FALSE)
  df_in <- data.frame(arm = arm$arm,
                      experiment = if (is.null(spec$experiment)) "gh_run" else spec$experiment,
                      role = "matched_control", control = "",
                      resolution = arm$resolution, start_year = spec$start_year,
                      months = arm$months, seed = seed, exe = exe_rel, prediction = "",
                      note = if (is.null(spec$note)) "" else spec$note)
  df_edits <- data.frame(arm = rep(arm$arm, nrow(spec$edits)), spec$edits[, c("op", "file", "key", "value")])
  write.csv(df_in, file.path(in_dir, "arms.csv"), row.names = FALSE)
  write.csv(df_edits, file.path(in_dir, "arm_edits.csv"), row.names = FALSE)
  arms_in <- sv_read_arms(in_dir, root = root)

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
write.csv(df_time, file.path(runs_dir, "TIMES.csv"), row.names = FALSE)

# md5 of each output file, so two runs can be compared without downloading them.
# runtime.out is left out: it holds timings and differs between any two runs.
run_dir   <- list.dirs(runs_dir, recursive = FALSE)
run_dir   <- run_dir[startsWith(basename(run_dir), arm$arm)][1]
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
df_md5$uploaded <- ! out_files %in% not_uploaded
# a fourth column names the folder the files are in, for fetch_batch.R (E-12)
df_md5$folder <- rep(out_sub, nrow(df_md5))
write.csv(df_md5, file.path(runs_dir, sprintf("MD5_%s.csv", arm$arm)), row.names = FALSE)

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
if (! finished) {
  reason <- if (is.null(result$verdict$reason)) "no verdict from sv_run()" else result$verdict$reason
  message("RUN FAILED: ", reason)
  if (nzchar(summary_file))
    cat(sprintf("**%s FAILED**: %s\n", arm$arm, reason), file = summary_file, append = TRUE)
  quit(status = 1)
}
