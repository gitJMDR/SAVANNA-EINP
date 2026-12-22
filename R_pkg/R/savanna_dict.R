# =============================================================================
# savanna_dict.R  --  attach human-readable meaning to tidy SAVANNA outputs.
#
# Two shipped reference tables (filled from the model author's
# "Report Part 2 - Model Outputs", March 2022, M. Coughenour):
#   savanna_files.csv  : per output file -> description, units, group axis
#   savanna_groups.csv : index -> name for the `herd` (1-10) and `pfg` (1-12) axes
#                        (reference; herd names are applied live from consume.prm)
#
# Helper:
#   savanna_describe()      : add file-level description/units/group_axis
#
# Herd names are embedded directly in the tidy `variable` for herd-indexed files
# (e.g. "Popsz-PlainsBison"), done by the run driver from consume.prm -- there is
# no separate `herd` column to derive.
#
# Caution: the bio*.out column LABELS in the Elk Island deck are generic
# (every bioN file shows "UPGR-*") and do NOT identify the species; the author's
# report describes the intended plant-group content but per-column species
# mapping must be confirmed against the SMS/author. So this code does NOT
# auto-map bio* columns to species. Herd-indexed files are safe and handled.
# Base R only.
# =============================================================================

# Directory holding the dictionary CSVs.  Inside the installed package they live
# in inst/extdata; the `savanna.r_dir` option overrides (e.g. for dev/source use).
savanna_r_dir <- function() {
  getOption("savanna.r_dir", default = {
    d <- system.file("extdata", package = "SAVANNA")
    if (nzchar(d)) d else "R"
  })
}

savanna_files_dict <- function(path = file.path(savanna_r_dir(), "savanna_files.csv"))
  utils::read.csv(path, stringsAsFactors = FALSE)

savanna_groups_dict <- function(path = file.path(savanna_r_dir(), "savanna_groups.csv"))
  utils::read.csv(path, stringsAsFactors = FALSE)

# Add file-level description, units, and group_axis to a tidy frame (join on `file`).
savanna_describe <- function(tidy_df,
                             files_path = file.path(savanna_r_dir(), "savanna_files.csv")) {
  fd <- savanna_files_dict(files_path)
  keep <- intersect(c("file", "group_axis", "units", "description"), names(fd))
  fd <- fd[, keep, drop = FALSE]
  names(fd)[names(fd) == "units"] <- "file_units"
  names(fd)[names(fd) == "description"] <- "file_description"
  merge(tidy_df, fd, by = "file", all.x = TRUE, sort = FALSE)
}
