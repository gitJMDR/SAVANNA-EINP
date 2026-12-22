# =============================================================================
# savanna_ledger.R  --  the herd ledger, herdledger.out (A-8L, notes/143).
#
# The model writes one record per herd per month: the herd at the start of the
# month, every flow that changed it, the herd at the end and a residual. This
# file is the R surface:
#   sv_read_herd_ledger()  : herdledger.out -> tibble, herd names joined
#   sv_check_herd_ledger() : recompute the closing and the month-to-month links
#   .sv_ledger_wide()      : the same file in the wide layout the tidy layer
#                            reads (read_savanna_table() hands it over)
# Base R for the file I/O, as the other model-output readers.
# =============================================================================

# the file's columns, in the writer's order (herdldg.f, format 700)
SAVANNA_LEDGER_COLS <- c("year", "month", "herd", "fixed", "n_start", "births",
                         "deaths_age", "deaths_condition", "deaths_energy",
                         "deaths_burden", "newborns_burden", "kills_predator",
                         "removals_mgmt", "moved_in", "moved_out", "imposed",
                         "n_end", "residual", "kills_expected")

# the flows that add to the herd and those that take from it (the residual's
# terms, herdldg.f:66-69); kills_expected is information only
SAVANNA_LEDGER_GAINS  <- c("births", "moved_in", "imposed")
SAVANNA_LEDGER_LOSSES <- c("deaths_age", "deaths_condition", "deaths_energy",
                           "deaths_burden", "newborns_burden", "kills_predator",
                           "removals_mgmt", "moved_out")


# The ledger file for a path: the file itself, or herdledger.out in a folder
# (a run's out/ or native/), or in the folder's native/ (an archived run).
.sv_ledger_path <- function(path) {
  if (dir.exists(path)) {
    cand <- file.path(path, c("herdledger.out", file.path("native", "herdledger.out")))
    hit  <- cand[file.exists(cand)]
    path <- if (length(hit)) hit[1] else cand[1]
  }
  if (! file.exists(path))
    stop("herdledger.out not found: ", path,
         " (executables built before A-8L do not write it)", call. = FALSE)
  path
}

# Read herdledger.out into a base data.frame with numeric columns, named from
# the header. Every column but kills_expected must be present.
.sv_read_ledger_raw <- function(path) {
  .sv_stop_on_overflow(path)
  ln <- readLines(path, warn = FALSE)
  ln <- ln[nzchar(trimws(ln))]
  if (! length(ln)) stop("herdledger.out is empty: ", path, call. = FALSE)
  hdr  <- trimws(strsplit(ln[1], ",", fixed = TRUE)[[1]])
  need <- setdiff(SAVANNA_LEDGER_COLS, "kills_expected")
  miss <- setdiff(need, hdr)
  if (length(miss))
    stop("herdledger.out header lacks column(s) ", paste(miss, collapse = ", "),
         ": ", path, call. = FALSE)
  if (length(ln) < 2L) {
    df <- as.data.frame(stats::setNames(rep(list(numeric()), length(hdr)), hdr))
  } else {
    df <- utils::read.table(text = ln[-1L], sep = ",", header = FALSE,
                            strip.white = TRUE, colClasses = "numeric",
                            col.names = hdr, comment.char = "", quote = "")
  }
  if (! "kills_expected" %in% names(df)) df$kills_expected <- NA_real_
  df[SAVANNA_LEDGER_COLS]
}

# The herd names for a ledger file, from the consume.prm of its run (found the
# way sv_load() finds it); character(0) when there is none.
.sv_ledger_herds <- function(path, consume_path = NULL) {
  if (is.null(consume_path)) {
    simcon <- .sv_find_simcon(dirname(path), NULL)
    if (! is.null(simcon)) consume_path <- file.path(dirname(simcon), "consume.prm")
  }
  savanna_read_herds(consume_path)
}

#' Read a run's herd ledger
#'
#' Reads `herdledger.out`, the herd ledger the model writes in every run (from
#' A-8L; `notes/143`). The ledger accounts for every change to each herd's
#' numbers, one record per herd per month: the herd at the start of the month
#' (`n_start`), each flow that changed it, the herd at the end of the month
#' (`n_end`) and the `residual`,
#'
#' `n_end - (n_start + births + moved_in + imposed - deaths_age -
#' deaths_condition - deaths_energy - deaths_burden - newborns_burden -
#' kills_predator - removals_mgmt - moved_out)`.
#'
#' The ledger **closes** when the residual is zero (to rounding) in every
#' herd-month and each month's `n_end` is the next month's `n_start`;
#' [sv_check_herd_ledger()] checks both.
#'
#' @section Columns: All herd sizes and flows are in animals.
#' * `year`, `month`: the ledger month; `time` is the decimal year
#'   `year + (month - 1) / 12`, the time axis the package's plots use.
#' * `herd`, `herd_name`: the herd index (1-10 in the Elk Island deck) and its
#'   name from the run's `consume.prm` (`NA` when that file cannot be found).
#' * `fixed`: `TRUE` for a fixed ("pinned", `ipopfix = 1`) herd, whose numbers
#'   follow the population file.
#' * `n_start`, `n_end`: for a dynamic herd, the sum of its age-sex classes
#'   (animals on and off the simulated area); for a fixed herd, its total.
#' * `births`: newborns added.
#' * `deaths_age`, `deaths_condition`, `deaths_energy`: deaths, each age-sex
#'   class's deaths booked wholly to the cause with the largest rate that month
#'   (the nominal age-specific rate, the body-condition rate or the
#'   energy-balance rate); a tie goes to age, then to condition.
#' * `deaths_burden`: deaths from the parasite-burden mortality term.
#' * `newborns_burden`: newborns removed by the burden fecundity multiplier
#'   (negative if the multiplier is above 1).
#' * `kills_predator`: the predator kill **applied**, the animals taken
#'   from the herd: a fractional number, the expected additive kill as it is,
#'   unless the herd's `idemostoc` is 1, when it is in whole animals (ticket
#'   E2-FK, `notes/164`; before it, always whole animals decided by a random
#'   draw). `predator.out` and [sv_read_predator()] report the
#'   **expected** kill instead, which is the ledger's `kills_expected`
#'   (information only, not in the residual; non-zero for fixed herds too, which
#'   predators do not reduce). The two are not expected to agree even for a
#'   dynamic herd: `kills_expected` is the predator routine's total expected
#'   kill, of which only the additive share is taken from the herd; the compensatory share (`prcomp` in `pred.prm`, 0.2 to
#'   0.5 by herd in the Elk Island deck) is never taken.
#' * `removals_mgmt`: management removals (culls).
#' * `moved_in`, `moved_out`: transfers between herds or out of the system
#'   (`TRANSPOP.F`), immigration (`immigrat.f`), and animals held in captivity
#'   and released by the legacy cull path (`Cullage.f`). Animals moved into a
#'   **fixed** herd are added to age classes the model never uses for that herd,
#'   so they leave the model: that herd-month's ledger does not close, with a
#'   residual equal to minus the animals moved in (see
#'   [sv_check_herd_ledger()]).
#' * `imposed`: the change made when the model overwrites a herd size directly:
#'   the population file (each January in the shipped deck, for the fixed
#'   herds) and, for a fixed herd that migrates, the migration overwrite.
#'   Measured as the herd after less the herd before, not as a remainder. It is
#'   the whole of a fixed herd's change.
#' * `residual`: as written by the model, in double precision.
#'
#' @section How the ledger relates to pop.out: The ledger month ends after every
#'   routine that changes herd numbers. `pop.out`'s herd size is taken earlier,
#'   in the population routine: after the legacy hold-and-release in
#'   `Cullage.f`, but before the predators act and before the transfers
#'   (`TRANSPOP.F`) and immigration (`immigrat.f`) of that month. So for a
#'   **dynamic** herd `pop.out`'s herd size is
#'   `n_end + kills_predator - (moved_in - moved_out)`, where the moves counted
#'   are the transfers and immigration only, not the legacy holding and
#'   release; with no transfers or immigration (the shipped Elk Island deck) it
#'   is `n_end + kills_predator`. The ledger does not split `moved_in` and
#'   `moved_out` by routine, so in a deck that uses both kinds of move the
#'   relation cannot be applied from the ledger alone. For a fixed herd that
#'   does not migrate, `pop.out` is `n_end`. `pop.out` prints three
#'   significant digits, so agreement is to that precision. For a herd that
#'   migrates, `pop.out` counts only the animals on the area.
#'
#' @param path A `herdledger.out` file, or a folder holding one (a run's `out/`
#'   or `native/`, or an archived run folder).
#' @param consume_path The run's `consume.prm`, for herd names; found beside the
#'   run's `simcon.prm` when `NULL`.
#' @return A tibble, one row per herd per month: `year, month, time, herd,
#'   herd_name, fixed, n_start`, the flows, `n_end, residual, kills_expected`.
#' @examples
#' \dontrun{
#'   res <- sv_run(sv_config(horizon = 24))
#'   hl  <- sv_read_herd_ledger(res$out_dir)
#'   sv_check_herd_ledger(hl)
#' }
#' @seealso [sv_check_herd_ledger()], [sv_read_predator()], [sv_load()]
#' @export
sv_read_herd_ledger <- function(path, consume_path = NULL) {
  path  <- .sv_ledger_path(path)
  df    <- .sv_read_ledger_raw(path)
  herds <- .sv_ledger_herds(path, consume_path)

  # integer keys, the decimal-year time axis, the herd name where known
  key <- c("year", "month", "herd")
  for (k in key) df[[k]] <- as.integer(df[[k]])
  df$fixed     <- df$fixed == 1
  df$time      <- df$year + (df$month - 1) / 12
  df$herd_name <- if (length(herds)) herds[df$herd] else NA_character_
  first <- c("year", "month", "time", "herd", "herd_name", "fixed")
  df <- df[c(first, setdiff(SAVANNA_LEDGER_COLS, c(first, "herd")))]
  rownames(df) <- NULL
  tibble::as_tibble(df)
}

#' Check that a herd ledger closes
#'
#' Recomputes each herd-month's residual from the ledger's columns (rather than
#' trusting the file's `residual` column) and checks that each month's `n_end`
#' is the next month's `n_start` for the same herd. See [sv_read_herd_ledger()]
#' for what the ledger is and what each column means.
#'
#' A herd-month **closes** when
#' `|n_end - (n_start + gains - losses)|` is at most the larger of `tol`
#' animals and `1e-6 * n_start`. The model sums flows in double precision from
#' single-precision class updates, so a closing ledger has residuals of about
#' 1e-5 animals at 1,000 animals and 2e-4 at 19,000. The same tolerance is used
#' for the link between months; the model writes both sides from the same
#' number, so a closing ledger matches exactly. Records of a herd that are not
#' consecutive months (a gap or a repeated month) are reported as `"gap"`.
#'
#' The relative part of the tolerance (1e-6 of the herd) grows with the herd:
#' above about a million animals it exceeds one animal, so a one-animal
#' discrepancy in a herd that large would not be reported.
#'
#' A row is a herd-month in which animals changed outside every ledger term.
#' One known cause is reported like any other: animals transferred or
#' immigrating into a **fixed** herd are added to age classes the model never
#' uses for that herd, so they leave the model, and the row's `difference` is
#' minus the animals moved in (`notes/143` section 6.4). That is a fault in the
#' model's bookkeeping that the ledger exposes, not in the ledger. In the shipped
#' Elk Island deck no animals are moved, and the ledger closes.
#'
#' @param ledger A tibble from [sv_read_herd_ledger()], or anything it accepts
#'   (a `herdledger.out` file or a run folder).
#' @param tol Tolerance in animals (default `1e-3`).
#' @return A tibble of the herd-months that do not close (no rows when the
#'   ledger closes): `year, month, herd, herd_name, check` (`"flows"`, the
#'   month's own record; `"chain"`, its `n_start` against the previous month's
#'   `n_end`; `"gap"`, the previous record is not the month before),
#'   `expected, observed, difference` (observed less expected) and
#'   `tolerance`. A message gives the counts either way.
#' @seealso [sv_read_herd_ledger()]
#' @export
sv_check_herd_ledger <- function(ledger, tol = 1e-3) {
  stopifnot(is.numeric(tol), length(tol) == 1L, tol >= 0)
  if (! is.data.frame(ledger)) ledger <- sv_read_herd_ledger(ledger)
  df <- as.data.frame(ledger)
  if (! "herd_name" %in% names(df)) df$herd_name <- NA_character_
  miss <- setdiff(c("year", "month", "herd", "n_start", "n_end",
                    SAVANNA_LEDGER_GAINS, SAVANNA_LEDGER_LOSSES), names(df))
  if (length(miss)) stop("ledger lacks column(s) ", paste(miss, collapse = ", "),
                         call. = FALSE)
  df  <- df[order(df$herd, df$year, df$month), , drop = FALSE]
  tol_of <- function(n) pmax(tol, 1e-6 * abs(n))

  # each record: n_end against n_start plus the net of its flows
  net <- rowSums(df[SAVANNA_LEDGER_GAINS]) - rowSums(df[SAVANNA_LEDGER_LOSSES])
  flows <- data.frame(year = df$year, month = df$month, herd = df$herd,
                      herd_name = df$herd_name, check = "flows",
                      expected = df$n_start + net, observed = df$n_end,
                      tolerance = tol_of(df$n_start), stringsAsFactors = FALSE)

  # each link: a record's n_start against the same herd's previous n_end
  n    <- nrow(df)
  prev <- c(NA_integer_, seq_len(n - 1L))
  prev[c(TRUE, df$herd[-1] != df$herd[-n])] <- NA_integer_
  has  <- ! is.na(prev)
  idx  <- df$year * 12L + df$month
  step <- idx[has] - idx[prev[has]]
  chain <- data.frame(year = df$year[has], month = df$month[has], herd = df$herd[has],
                      herd_name = df$herd_name[has],
                      check = ifelse(step == 1L, "chain", "gap"),
                      expected = df$n_end[prev[has]], observed = df$n_start[has],
                      tolerance = tol_of(df$n_start[has]), stringsAsFactors = FALSE)

  all <- rbind(flows, chain)
  all$difference <- all$observed - all$expected
  bad <- all[all$check == "gap" | ! (abs(all$difference) <= all$tolerance), , drop = FALSE]
  bad <- bad[order(bad$herd, bad$year, bad$month, bad$check), , drop = FALSE]
  bad <- bad[c("year", "month", "herd", "herd_name", "check", "expected",
               "observed", "difference", "tolerance")]
  rownames(bad) <- NULL

  n_flow  <- sum(bad$check == "flows")
  n_chain <- sum(bad$check != "flows")
  if (! nrow(bad)) {
    message(sprintf(paste0("herd ledger closes: 0 of %d herd-months outside tolerance, ",
                           "0 of %d month-to-month links broken"), nrow(flows), nrow(chain)))
  } else {
    message(sprintf(paste0("herd ledger does not close: %d of %d herd-months outside ",
                           "tolerance, %d of %d month-to-month links broken or missing ",
                           "(first: herd %d, %d-%02d, %s, off by %.6g animals)"),
                    n_flow, nrow(flows), n_chain, nrow(chain), bad$herd[1],
                    bad$year[1], bad$month[1], bad$check[1], bad$difference[1]))
  }
  tibble::as_tibble(bad)
}

# herdledger.out in the wide layout read_savanna_table() returns: one row per
# month (month, year), one column per ledger column per herd, labelled
# "<column>-<herd>" (e.g. "births-1"), so the tidy layer's herd-index handling
# names them ("births-PlainsBison"). The file's herd column becomes the label.
.sv_ledger_wide <- function(path) {
  df <- .sv_read_ledger_raw(path)
  if (! nrow(df)) stop("no data rows in ", basename(path))
  vals  <- setdiff(SAVANNA_LEDGER_COLS, c("year", "month", "herd"))
  idx   <- df$year * 12 + df$month
  times <- sort(unique(idx))
  herds <- sort(unique(df$herd))
  w <- data.frame(month = as.integer((times - 1) %% 12 + 1),
                  year  = as.integer((times - 1) %/% 12))
  row <- match(idx, times)
  for (v in vals) for (h in herds) {
    col <- rep(NA_real_, length(times))
    sel <- df$herd == h
    col[row[sel]] <- df[[v]][sel]
    w[[sprintf("%s-%d", v, as.integer(h))]] <- col
  }
  attr(w, "prefix")     <- c("month", "year")
  attr(w, "value_cols") <- setdiff(names(w), c("month", "year"))
  w
}
