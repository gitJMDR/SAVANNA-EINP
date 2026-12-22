#!/usr/bin/env Rscript
# =============================================================================
# postprocess_run.R  --  CLI front-end for the SAVANNA tabular post-processor.
#
# Converts the wide ".out" reports in a finished run's output folder into tidy
# long CSVs (one per file + a combined all_timeseries_tidy.csv) plus a column
# catalog. Each tidy row carries `scenario` and `seed` identifiers so multiple
# runs can be row-bound and compared.
#
# Also converts any image*.img spatial stacks in the folder to per-variable
# GeoTIFFs (if the `terra` package is installed).
#
# Usage:
#   Rscript R/postprocess_run.R <run_out_dir> [scenario] [simcon.prm] [tidy_out_dir] [crs]
#
#   <run_out_dir>   folder of .out files (e.g. an `outpath`, or a harvested run)
#   [scenario]      scenario label (default "unnamed")
#   [simcon.prm]    path to the run's simcon.prm, to read `iseed` for the seed
#                   column (default: <run_out_dir>/simcon.prm if present, else NA)
#   [tidy_out_dir]  where to write the CSVs (default: <run_out_dir>/tidy)
#   [crs]           CRS for the GeoTIFFs (default "EPSG:26912" = NAD83/UTM 12N;
#                   confirm this matches your GIS reference system)
#
# Examples:
#   Rscript R/postprocess_run.R site/out
#   Rscript R/postprocess_run.R runs/cull_high/out cull_high runs/cull_high/out/simcon.prm
# =============================================================================

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1L) {
  cat("Usage: Rscript R/postprocess_run.R <run_out_dir> [scenario] [simcon.prm] [tidy_out_dir]\n")
  quit(status = 1L)
}

# Locate savanna_io.R relative to this script, so it works from any CWD.
this_file <- sub("^--file=", "",
                 grep("^--file=", commandArgs(FALSE), value = TRUE))
script_dir <- if (length(this_file)) dirname(normalizePath(this_file)) else "R"
source(file.path(script_dir, "savanna_io.R"))
source(file.path(script_dir, "savanna_spatial.R"))

run_dir  <- args[1]
scenario <- if (length(args) >= 2L && nzchar(args[2])) args[2] else "unnamed"
simcon   <- if (length(args) >= 3L && nzchar(args[3])) args[3] else
                 file.path(run_dir, "simcon.prm")
out_dir  <- if (length(args) >= 4L && nzchar(args[4])) args[4] else
                 file.path(run_dir, "tidy")
crs      <- if (length(args) >= 5L && nzchar(args[5])) args[5] else "EPSG:26912"

if (!dir.exists(run_dir)) stop("run_out_dir not found: ", run_dir)
if (!file.exists(simcon)) simcon <- NULL   # seed will be NA

# 1. tabular: wide .out -> tidy long CSVs
savanna_run_to_tidy(run_dir = run_dir, scenario = scenario,
                    simcon_path = simcon, out_dir = out_dir)

# 2. spatial: image*.img -> per-variable GeoTIFFs (skipped if terra is absent)
if (requireNamespace("terra", quietly = TRUE)) {
  savanna_images_to_geotiff(run_dir, out_dir = file.path(dirname(out_dir),
                            if (basename(out_dir) == "tidy") "geotiff"
                            else paste0(basename(out_dir), "_geotiff")),
                            crs = crs)
} else {
  message("note: package 'terra' not installed - skipping GeoTIFF conversion ",
          "(install.packages('terra'))")
}
