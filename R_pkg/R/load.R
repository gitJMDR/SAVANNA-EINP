# =============================================================================
# load.R  --  sv_load() / sv_summarise(): the user-facing bridge onto the
# Phase 3 tidy output layer (savanna_io.R + savanna_dict.R).
#
# sv_load() reads a run's ASCII ".out" reports into one tidy tibble
#   (scenario, seed, file, block, month, week, year, variable, value [+ dict]),
# resolving the seed and herd names from the run's simcon.prm/consume.prm and
# carrying the per-block `block` column (whole-park rows = "all").
# sv_summarise() collapses that long table to per-group statistics of `value`.
#
# These are the analysis-facing functions, so they are tidyverse (dplyr/purrr/
# tibble); the underlying deck/output parsing stays base R in savanna_io.R.
# =============================================================================

# Resolve a simcon.prm for a run output directory: an explicit path, else the
# usual spots (the out dir itself, a sibling parm/, or a harvested config/parm/).
.sv_find_simcon <- function(run_dir, simcon_path) {
  if (!is.null(simcon_path)) return(if (file.exists(simcon_path)) simcon_path else NULL)
  cand <- c(file.path(run_dir, "simcon.prm"),
            file.path(dirname(run_dir), "parm", "simcon.prm"),
            file.path(run_dir, "config", "parm", "simcon.prm"),
            file.path(dirname(run_dir), "config", "parm", "simcon.prm"))
  hit <- cand[file.exists(cand)]
  if (length(hit)) hit[1] else NULL
}

#' Load a run's tidy time-series outputs
#'
#' Reads every standard time-series `.out` report in a run's output directory and
#' returns one tidy tibble. The random-number `seed` and the herbivore herd names
#' are resolved automatically from the run's `simcon.prm`/`consume.prm` when
#' available, and the per-block (area-of-interest) outputs are folded in via a
#' `block` column (`"all"` for whole-park rows, the area label otherwise).
#'
#' Builds on the Phase 3 post-processor (`savanna_io.R`); the native wide `.out`
#' files are left untouched. Non-time-series outputs (prose reports, the
#' per-cell dump, images) are skipped.
#'
#' A file it reads that holds an overflowed field (asterisks printed where a
#' value was too wide for its format) is an error naming the file, its first
#' such line and the count, rather than a silent `NA`.
#'
#' Where the header of a file holds one name for several columns, the first keeps
#' the name and each later one says what it is (`UPGRASS_eaten` in `biocons.out`,
#' `UPGRASS_WoodBison` in `diet1.out`, `Haze1_plant_weight` in `shrubsiz.out`), or,
#' in a file the package does not know, ends in `#2`, `#3` with a warning.
#'
#' @param run_dir Directory holding the model's `.out` outputs (a run's `out/`,
#'   or a harvested run's `native/`).
#' @param scenario Scenario label stamped on every row (default `"unnamed"`).
#' @param seed Random-number seed; if `NA`, read from `simcon.prm`.
#' @param simcon_path Path to the run's `simcon.prm` (for seed + locating
#'   `consume.prm`); auto-detected from `run_dir` if `NULL`.
#' @param consume_path Path to `consume.prm` (herd names); defaults to the
#'   `consume.prm` beside `simcon_path`.
#' @param files Optional character vector of `.out` basenames to restrict to.
#' @param combine If `TRUE` (default) return one row-bound tibble of the
#'   month/week/year family; if `FALSE` return a named list of per-file tibbles
#'   (including run/year and date-indexed files).
#' @param describe If `TRUE` (default) join the file-level dictionary
#'   (`group_axis`, `file_units`, `file_description`).
#' @return A tibble (or, with `combine = FALSE`, a named list of tibbles). Its last
#'   column, `run_is`, says in words what the run is: which herds were free and
#'   which were held at given numbers, the grid, the years, and the known flaws
#'   that limit what may be read from it. The plotting functions print it under
#'   their figures and [sv_summarise()] carries it on; print [sv_posture()] of
#'   the run folder to read the flaws in words.
#' @seealso [sv_summarise()], [sv_herds()]
#' @export
sv_load <- function(run_dir, scenario = "unnamed", seed = NA_integer_,
                    simcon_path = NULL, consume_path = NULL, files = NULL,
                    combine = TRUE, describe = TRUE) {
  stopifnot(dir.exists(run_dir))
  simcon_path <- .sv_find_simcon(run_dir, simcon_path)
  if (is.na(seed) && !is.null(simcon_path))
    seed <- savanna_read_iseed(simcon_path)
  if (is.null(consume_path) && !is.null(simcon_path)) {
    cp <- file.path(dirname(simcon_path), "consume.prm")
    if (file.exists(cp)) consume_path <- cp
  }
  herds <- savanna_read_herds(consume_path)
  diet_herds <- savanna_read_diet_herds(simcon_path, herds)

  .sv_check_out_shapes(run_dir, files)

  outs <- list.files(run_dir, pattern = "\\.out$", full.names = TRUE)
  outs <- outs[!(basename(outs) %in% SAVANNA_NONTABULAR)]
  # A-14: the audit ledgers have their own reader, sv_read_ledger()
  outs <- outs[!(basename(outs) %in% SAVANNA_OWN_READER)]
  if (!is.null(files)) outs <- outs[basename(outs) %in% files]
  if (!length(outs)) stop("no readable .out files in ", run_dir, call. = FALSE)

  # A-5: an overflowed (asterisk) field would load as a silent NA -- refuse it
  .sv_stop_on_overflow(outs)

  # (outs were checked above, so savanna_tidy() need not scan them again)
  tidy_one <- function(p) tryCatch(
    savanna_tidy(p, scenario = scenario, seed = seed, herds = herds,
                 check_overflow = FALSE, diet_herds = diet_herds),
    error = function(e) NULL)

  # I-7: what the run is and what not to read from it, in every table
  run_is <- .sv_run_is(run_dir)

  if (!combine) {
    lst <- purrr::map(outs, tidy_one)
    names(lst) <- basename(outs)
    lst <- purrr::compact(lst)
    lst <- purrr::map(lst, tibble::as_tibble)
    if (describe) lst <- purrr::map(lst, ~ tibble::as_tibble(savanna_describe(.x)))
    return(purrr::map(lst, ~ dplyr::mutate(.x, run_is = run_is)))
  }

  long <- purrr::map(outs, function(p) {
    t <- tidy_one(p)
    if (is.null(t)) NULL else .savanna_standardize_month(t)
  })
  out <- purrr::list_rbind(purrr::compact(long))
  if (!nrow(out)) stop("no month/week/year time-series rows found in ", run_dir,
                       " (try combine = FALSE)", call. = FALSE)
  out <- tibble::as_tibble(out)
  if (describe) out <- tibble::as_tibble(savanna_describe(out))
  out$run_is <- run_is
  out
}

# W0 0.7 (v7 SW-5) -- cheap label/data-count insurance on the two files with a
# documented parser-trap history. Warn (never stop: an archive can legitimately
# predate a format fix):
# * decomp.out carried one trailing comma too many (37 parsed data fields vs 36
#   header labels) until ticket A-16 removed it from the writer (notes/158,
#   M-299; decomp.out and the per-block decomp_<block>.out). Runs made before
#   A-16 still carry it, and a future writer drift would reintroduce it.
# * predator.out: the row is asserted against what the writer gives for the deck
#   as shipped (predator.F, format 101): month and year, then number, prey and
#   intake for each predator species (one group each), then the kills of ten
#   herds for each species: 2 + 3 * 2 + 10 * 2 = 28. The 50 in that format is
#   room, not a count; the check asked for 52 until I-12 and so warned at every
#   load. The header has one name per field. sv_read_predator() reads the same
#   28 places, so a deck with more species or groups is rightly named here.
.sv_check_out_shapes <- function(run_dir, files = NULL) {
  want <- function(f) is.null(files) || f %in% files
  # --- decomp.out: header labels vs data fields, and no trailing comma
  p <- file.path(run_dir, "decomp.out")
  if (want("decomp.out") && file.exists(p)) {
    ln <- readLines(p, warn = FALSE)
    ln <- ln[nzchar(trimws(ln))]
    if (length(ln) >= 2L) {
      ntok <- function(l) length(strsplit(trimws(l), ",", fixed = TRUE)[[1]])
      nh <- ntok(ln[1]); nd <- ntok(ln[2])
      if (grepl(",\\s*$", ln[2]))
        warning("decomp.out: data rows end in a trailing comma (the pre-v7 ",
                "W0 0.7 writer defect -- header labels vs data fields will ",
                "misalign by one).", call. = FALSE)
      if (nh != nd)
        warning(sprintf(paste0("decomp.out: %d header labels vs %d data ",
                 "fields. If the run predates the v7 W0 0.7 format fix this ",
                 "is the known trailing-comma defect; otherwise a writer or ",
                 "parser has changed."), nh, nd), call. = FALSE)
    }
  }
  # --- predator.out: data-row shape, and one header name per field
  p <- file.path(run_dir, "predator.out")
  if (want("predator.out") && file.exists(p)) {
    ln <- readLines(p, warn = FALSE)
    ln <- ln[nzchar(trimws(ln))]
    if (length(ln) >= 2L) {
      n_field  <- function(l) length(strsplit(trimws(l), ",", fixed = TRUE)[[1]])
      expected <- 28L
      nh <- n_field(ln[1]); nd <- n_field(ln[2])
      if (nd != expected || nh != nd)
        warning(sprintf(paste0("predator.out: %d header names and %d fields in the ",
                 "first data row, expected %d of each (month, year, 3 values for ",
                 "each of 2 predators, kills of 10 herds by each). The writer ",
                 "(predator.F format 101), the deck's predators or this reader ",
                 "changed, so do not trust the names of its columns."),
                 nh, nd, expected), call. = FALSE)
    }
  }
  # --- herdledger.out (A-8L): the header is the writer's, and the data rows
  # have one field per header label
  p <- file.path(run_dir, "herdledger.out")
  if (want("herdledger.out") && file.exists(p)) {
    ln <- readLines(p, warn = FALSE)
    ln <- ln[nzchar(trimws(ln))]
    if (length(ln) >= 1L) {
      hdr <- trimws(strsplit(ln[1], ",", fixed = TRUE)[[1]])
      if (! identical(hdr, SAVANNA_LEDGER_COLS))
        warning("herdledger.out: header is not the one the reader knows (",
                paste(SAVANNA_LEDGER_COLS, collapse = ","), "). The writer ",
                "(herdldg.f) or this reader has drifted.", call. = FALSE)
      if (length(ln) >= 2L) {
        nd <- length(strsplit(trimws(ln[2]), ",", fixed = TRUE)[[1]])
        if (nd != length(hdr))
          warning(sprintf(paste0("herdledger.out: %d header labels vs %d data ",
                   "fields. The writer (herdldg.f format 700) or this reader ",
                   "has drifted."), length(hdr), nd), call. = FALSE)
      }
    }
  }
  invisible(NULL)
}

#' Summarise tidy SAVANNA outputs to per-group statistics
#'
#' Collapses a tidy frame from [sv_load()] to one row per grouping with the
#' requested statistics of `value` -- e.g. annual maxima (population), means or
#' minima (condition), or replicate spreads. Group by what you keep in `by`:
#' include `seed` for per-replicate summaries, drop it to summarise across an
#' ensemble.
#'
#' @param data A tidy frame from [sv_load()].
#' @param by Grouping columns (those present in `data` are used). Default
#'   `c("scenario","seed","block","variable","year")` (annual, per replicate).
#' @param stats Statistics of `value` to compute: any of `"mean"`, `"min"`,
#'   `"max"`, `"sd"`, `"median"`, `"sum"`, `"n"`.
#' @param na.rm Drop `NA` values (default `TRUE`).
#' @return A tibble: the grouping columns plus one column per statistic, and
#'   `run_is` (see [sv_load()]) if `data` has it.
#' @seealso [sv_load()]
#' @export
sv_summarise <- function(data,
                         by = c("scenario", "seed", "block", "variable", "year"),
                         stats = c("mean", "min", "max"), na.rm = TRUE) {
  stopifnot("value" %in% names(data))
  by <- intersect(by, names(data))
  make_fn <- function(s) switch(s,
    mean   = function(x) mean(x, na.rm = na.rm),
    min    = function(x) if (all(is.na(x))) NA_real_ else min(x, na.rm = na.rm),
    max    = function(x) if (all(is.na(x))) NA_real_ else max(x, na.rm = na.rm),
    sd     = function(x) stats::sd(x, na.rm = na.rm),
    median = function(x) stats::median(x, na.rm = na.rm),
    sum    = function(x) sum(x, na.rm = na.rm),
    n      = function(x) sum(!is.na(x)),
    stop("unknown stat: ", s, call. = FALSE))
  fns <- stats::setNames(lapply(stats, make_fn), stats)
  dplyr::summarise(data, dplyr::across("value", fns, .names = "{.fn}"),
                   .by = dplyr::all_of(by)) |>
    .sv_carry_run_is(data, by)
}
