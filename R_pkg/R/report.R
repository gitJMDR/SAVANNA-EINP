# =============================================================================
# report.R  --  Unit 9 (L5): provenance + reporting.
#
#   sv_manifest()       capture a run/analysis provenance record
#   sv_write_manifest() write it as a read.dcf()-compatible MANIFEST.dcf
#   sv_report()         generate a TRACE-structured Markdown report
#
# Provenance makes an analysis reproducible (model commit, config, seeds,
# software versions); the report communicates it. Dependency-light: Markdown +
# DCF, no rmarkdown (add plots with sv_plot() + ggsave() and link them).
# =============================================================================

# Run a git command, returning trimmed stdout or NA. To aim it at a repository
# other than the working directory, start `args` with c("-C", <folder>).
.sv_git <- function(args) {
  tryCatch({
    r <- processx::run("git", args, error_on_status = FALSE)
    if (r$status != 0L) NA_character_ else trimws(r$stdout)
  }, error = function(e) NA_character_)
}

#' Capture a provenance record
#'
#' Records what is needed to reproduce an analysis: the model commit (+ dirty
#' flag) and executable, the run configuration (scenario/seed/horizon/
#' resolution), and software versions. Build it after a run and write it beside
#' the outputs with [sv_write_manifest()].
#'
#' **Which repository.** With a `config`, the model commit and dirty flag come
#' from the git work tree holding the deck the run used (`config$parm_dir`),
#' wherever R's working directory is, and the map folder `config$gis_dir` is
#' recorded as `gis_dir`, `gis_files` and one combined hash, `gis_hash` (the md5
#' of the sorted per-file `name:md5` lines, as in the run archive's `GisHash`;
#' `desktop.ini` and `Thumbs.db` are left out). The hash identifies the contents
#' of the whole map folder, not the maps a run opened: two runs with equal
#' `gis_hash` were given identical map folders (a 500 m and a 100 m run on one
#' folder carry the same hash). Without a
#' `config` there is only the working directory to go on, so git is asked there.
#' Either way, a folder outside a git work tree, or no git, gives `NA`.
#'
#' @param config Optional [sv_config()] whose key fields are recorded.
#' @param result Optional [sv_run()] result. Records `run_status` (the exit
#'   code), `run_elapsed`, `out_dir`, and, when the result carries a completion
#'   verdict, `run_complete` (`TRUE` only if the run finished: exit 0, `Done!`,
#'   final month) and `run_reason`. A bare Fortran `stop` exits 0, so read
#'   `run_complete`, not `run_status`. When the result's `parm_dir` exists, the
#'   effective posture read from it by [sv_posture()] is added as `posture_*`
#'   fields.
#' @param extra Optional named list of extra fields to record.
#' @return An `sv_manifest` (a named list). `model_dirty` is `TRUE` (uncommitted
#'   changes), `FALSE` (clean tree), or `NA` when git is unavailable or the
#'   folder asked (the deck's, or the working directory) is not in a git work
#'   tree (unknown, not clean).
#' @seealso [sv_write_manifest()], [sv_report()]
#' @export
sv_manifest <- function(config = NULL, result = NULL, extra = list()) {
  # A-3: ask git in the deck's repository when there is a config
  git_args <- function(a) if (is.null(config$parm_dir)) a else c("-C", config$parm_dir, a)
  # A-2 (M-373): git unavailable gives NA ("unknown"), never FALSE ("clean")
  git_status <- .sv_git(git_args(c("status", "--porcelain")))
  m <- list(
    generated = format(Sys.time()),
    model_commit = .sv_git(git_args(c("rev-parse", "HEAD"))),
    model_dirty = if (is.na(git_status)) NA else nzchar(git_status),
    r_version = R.version.string,
    savanna_version = tryCatch(as.character(utils::packageVersion("SAVANNA")),
                              error = function(e) NA_character_),
    terra_version = tryCatch(as.character(utils::packageVersion("terra")),
                            error = function(e) NA_character_))
  if (!is.null(config)) {
    m$scenario   <- config$scenario
    m$seed       <- config$seed %||% NA
    m$horizon    <- config$horizon %||% NA
    m$resolution <- config$resolution %||% NA
    m$exe        <- basename(config$exe)
    # W0 0.4 (v7): the binary's identity -- two builds of the same source are
    # not the same instrument (D-166's builds vs v6.2.5 is the standing case).
    m$exe_path   <- config$exe
    m$exe_md5    <- if (file.exists(config$exe))
                      unname(tools::md5sum(config$exe)) else NA_character_
    m$exe_mtime  <- if (file.exists(config$exe))
                      format(file.mtime(config$exe), "%Y-%m-%d %H:%M:%S") else NA_character_
    # A-3: the map folder, by one combined hash (NA with a warning if unreadable)
    gis <- .savanna_gis_inventory(config$gis_dir)
    m$gis_dir   <- gis$dir
    m$gis_files <- gis$files
    m$gis_hash  <- gis$hash
    m$random_weather <- config$random_weather
    m$spinup     <- config$spinup
    if (!is.null(config$posture)) m$pinning_posture <- config$posture$label
  }
  if (!is.null(result)) {
    m$run_status  <- result$status             # the exit code, NOT completion
    # A-2: the D-187 completion verdict, when the result carries one. A result
    # without a verdict records nothing here, which readers treat as unknown.
    if (!is.null(result$verdict)) {
      m$run_complete <- isTRUE(result$verdict$ok)
      m$run_reason   <- result$verdict$reason %||% ""
    }
    m$run_elapsed <- round(result$elapsed, 1)
    m$out_dir     <- result$out_dir
    # A-4: the effective posture, read from the run's archived deck
    if (!is.null(result$parm_dir) && dir.exists(result$parm_dir)) {
      pf <- .sv_posture_manifest(result$parm_dir)
      names(pf) <- paste0("posture_", tolower(sub("^Posture", "", names(pf))))
      m <- c(m, pf)
    }
  }
  m <- utils::modifyList(m, extra)
  structure(m, class = "sv_manifest")
}

#' @export
print.sv_manifest <- function(x, ...) {
  cat("<sv_manifest>\n")
  for (k in names(x)) cat(sprintf("  %-16s %s\n", k, paste(x[[k]], collapse = ", ")))
  invisible(x)
}

#' Write a provenance manifest (`MANIFEST.dcf`)
#'
#' Emits an [sv_manifest()] as a `read.dcf()`-readable DCF file (the Phase-3
#' run-harvest convention).
#'
#' @param manifest An [sv_manifest()].
#' @param path Output path (e.g. `MANIFEST.dcf`).
#' @return `path`, invisibly.
#' @seealso [sv_manifest()]
#' @export
sv_write_manifest <- function(manifest, path) {
  flat <- vapply(manifest, function(x) paste(as.character(x), collapse = ", "),
                 character(1))
  write.dcf(as.data.frame(as.list(flat), stringsAsFactors = FALSE,
                          check.names = FALSE), path)
  invisible(path)
}

# Render a data frame as GitHub-flavoured Markdown table lines.
.sv_md_table <- function(df, digits = 4) {
  df <- as.data.frame(df)
  if (!nrow(df)) return("_(no rows)_")
  fmt <- function(x) if (is.numeric(x)) formatC(x, digits = digits, format = "g")
                     else as.character(x)
  body <- as.matrix(as.data.frame(lapply(df, fmt), stringsAsFactors = FALSE))
  c(paste0("| ", paste(names(df), collapse = " | "), " |"),
    paste0("| ", paste(rep("---", ncol(df)), collapse = " | "), " |"),
    apply(body, 1L, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
}

#' Generate a TRACE-structured analysis report
#'
#' Writes a Markdown report with a section on what the runs are (which herds were
#' free or held, grid, years, known flaws; from the `run_is` column of the summary), a
#' provenance section (from [sv_manifest()]) and a results section (a summary table), following the spirit of TRACE
#' documentation. Dependency-light -- add figures by saving [sv_plot()] output
#' and linking the images.
#'
#' @param summary A results tibble/data frame (e.g. from [sv_summarise()],
#'   [sv_carrying_capacity()], [sv_harvest_scenarios()]).
#' @param manifest An [sv_manifest()] for the provenance section (optional).
#' @param file Output `.md` path.
#' @param title Report title.
#' @param notes Optional character vector of caveats/notes to append.
#' @return `file`, invisibly.
#' @seealso [sv_manifest()], [sv_summarise()]
#' @export
sv_report <- function(summary, manifest = NULL, file, title = "SAVANNA analysis",
                      notes = NULL) {
  prov <- if (is.null(manifest)) "_(no manifest supplied)_" else
    vapply(names(manifest), function(k)
      sprintf("- **%s:** %s", k, paste(manifest[[k]], collapse = ", ")),
      character(1))
  # I-7: what the runs are and which known flaws limit them, before any number
  what <- .sv_run_is_lines(summary)
  if (is.data.frame(summary)) summary <- summary[setdiff(names(summary), "run_is")]
  lines <- c(
    paste("#", title), "",
    sprintf("_Generated %s_", format(Sys.time())), "",
    "## What the runs are", "", paste("-", what), "",
    "## Provenance", "", prov, "",
    "## Results", "", .sv_md_table(summary), "")
  if (!is.null(notes))
    lines <- c(lines, "## Notes", "", paste("-", notes), "")
  writeLines(lines, file)
  invisible(file)
}
