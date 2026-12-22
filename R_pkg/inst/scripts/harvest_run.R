#!/usr/bin/env Rscript
# =============================================================================
# harvest_run.R  --  CLI to package a finished SAVANNA run into runs/<run_id>/
# with native outputs, a full parameter snapshot, derived tidy CSVs + GeoTIFFs,
# and a provenance manifest.
#
# Usage:
#   Rscript R/harvest_run.R <out_dir> <scenario> <parm_dir> [run_id] [crs] [dest_root] [--unverified]
#
#   <out_dir>      the model's output folder just produced (its `outpath`)
#   <scenario>     scenario label
#   <parm_dir>     the run's parameter folder (snapshotted; simcon read for seed)
#   [run_id]       run folder name (default "<scenario>_seed<seed>")
#   [crs]          CRS for GeoTIFFs (default "EPSG:26912")
#   [dest_root]    parent folder for run folders (default "runs")
#   --unverified   package the run even if its completion cannot be verified
#                  (no run.log beside <out_dir>, or no simcon.prm); warns and
#                  records "Completion: NOT VERIFIED" in MANIFEST.dcf
#
# Completion check (A-2, the D-187 rule): the run's run.log, in the folder that
# holds <out_dir>, must carry the model's "Done!" line and reach the final
# requested month. An aborted run is refused. A missing log stops the harvest
# unless --unverified is given. A-5: so is a run whose <out_dir> holds an
# overflowed (asterisk) field in a file the tidy loader reads, always.
#
# Example:
#   Rscript R/harvest_run.R site/out baseline \
#           site/parm
# =============================================================================

args <- commandArgs(trailingOnly = TRUE)
unverified <- "--unverified" %in% args
args <- args[args != "--unverified"]
if (length(args) < 3L) {
  cat("Usage: Rscript R/harvest_run.R <out_dir> <scenario> <parm_dir> [run_id] [crs] [dest_root] [--unverified]\n")
  quit(status = 1L)
}

this_file <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
script_dir <- if (length(this_file)) dirname(normalizePath(this_file)) else "R"
source(file.path(script_dir, "savanna_io.R"))
source(file.path(script_dir, "savanna_spatial.R"))
source(file.path(script_dir, "savanna_run.R"))
# the namelist reader and the completion rule (.sv_handrun_completion)
source(file.path(script_dir, "parm.R"))
source(file.path(script_dir, "run.R"))

out_dir  <- args[1]
scenario <- args[2]
parm_dir <- args[3]
run_id    <- if (length(args) >= 4L && nzchar(args[4])) args[4] else NULL
crs       <- if (length(args) >= 5L && nzchar(args[5])) args[5] else "EPSG:26912"
dest_root <- if (length(args) >= 6L && nzchar(args[6])) args[6] else "runs"

# refuse an aborted run (stops with the reason) before anything is written
completion <- .sv_handrun_completion(file.path(dirname(out_dir), "run.log"), parm_dir,
                                     unverified = unverified, out_dir = out_dir)

savanna_harvest_run(out_dir = out_dir, scenario = scenario, parm_dir = parm_dir,
                    run_id = run_id, crs = crs, dest_root = dest_root,
                    extra = list(Completion = completion))
