# =============================================================================
# savanna_predator.R  --  R interface to the wolf + black-bear predator engine.
#
# The predator engine (predator.F + predpreydist.f, gated by `ipredmodl` in
# simcon.prm; default 0 -> never called -> byte-identical legacy) models a
# territory-limited, prey-biomass-driven predator population with a Type-III
# functional response.  The Elk Island deck ships it PARAMETERIZED (wolf + black
# bear, all four ungulate prey; notes/37, notes/38) but OFF.  This file is the
# `sv_`-prefixed R surface:
#   sv_predator()        : describe a prescribed/dynamic predator setup
#   sv_write_predpop()   : write a predpop.dat (prescribed predator numbers)
#   sv_read_predator()   : tidy predator.out (numbers + kills per prey per year)
# and `sv_config(predator = ...)` enables the engine for a run (see run.R 7d).
#
# ⚠ EINP is fenced; wolves are effectively absent and the herds are culled BECAUSE
# predation is insufficient.  Enabling predators is a COUNTERFACTUAL / scenario-
# library capability, not a canonical-deck change.  And predators only remove prey
# that are DYNAMIC (ipopfix=0); with the all-pinned deck they report kills but
# remove nothing (a predation-pressure diagnostic).  See notes/37 Part C.
# =============================================================================

# canonical labels (consume.prm herd order; pred.prm species order)
.sv_pred_herds <- c("PlainsBison", "WoodBison", "NorthElk", "SouthElk",
                    "NorthDeer", "SouthDeer", "NorthMoose", "SouthMoose",
                    "NorthBeaver", "SouthBeaver")
.sv_pred_species <- c("wolf", "bear")

#' Describe a predator setup for a SAVANNA run
#'
#' Builds a small spec passed to `sv_config(predator = ...)` to enable the
#' wolf + black-bear engine (`ipredmodl = 1`) and prescribe (or free) the two
#' predator populations.  Meaningful predation requires DYNAMIC prey (`ipopfix =
#' 0` on the prey herds); with the default all-pinned deck the engine reports
#' kills but removes nothing (a predation-pressure diagnostic).
#'
#' **Keep black bears prescribed (`bear_dynamic = FALSE`, the default).** The
#' engine's numerical response grows/shrinks a predator population from *ungulate
#' prey biomass* (carrying capacity) and *meat intake* (growth rate) -- a
#' wolf-shaped model.  Black bears are omnivores whose numbers track vegetation
#' (berries, hazelnuts, mast, forbs), **not** ungulate biomass, so that response
#' is the wrong regulator for them: their numerical-response parameters in
#' `pred.prm` are inert placeholders, and `bear_dynamic = TRUE` does not error but
#' models nothing (the bear sits frozen at its starting number) -- it emits a
#' warning.  To represent a *changing* bear population (e.g. the ~30 -> 50 increase
#' at Elk Island), prescribe a rising series with [sv_write_predpop()] instead of
#' making it dynamic.  See guide 5.10 and `notes/37` Part C.
#'
#' @param wolves,bears Prescribed park-total numbers (used as the fixed series
#'   when the species is prescribed, and as the starting number when dynamic).
#' @param wolf_dynamic,bear_dynamic If `TRUE`, simulate that predator's numbers
#'   via the numerical response (`ipredfix = 0`) instead of holding them fixed.
#'   `bear_dynamic = TRUE` is not recommended (see Description); it warns.
#' @return An `sv_predator` object (a list).
#' @examples
#'   sv_predator()                                   # 5 wolves, 50 bears, both fixed
#'   sv_predator(wolves = 10, wolf_dynamic = TRUE)   # dynamic wolf counterfactual
#' @seealso [sv_config()], [sv_write_predpop()], [sv_read_predator()]
#' @export
sv_predator <- function(wolves = 5, bears = 50,
                        wolf_dynamic = FALSE, bear_dynamic = FALSE) {
  stopifnot(is.numeric(wolves), is.numeric(bears), wolves >= 0, bears >= 0)
  if (isTRUE(bear_dynamic))
    warning("bear_dynamic = TRUE is not recommended: the predator numerical ",
            "response is driven by ungulate biomass/meat intake, which does not ",
            "regulate black bears (omnivores tracking vegetation/mast). The bear ",
            "numerical-response parameters are inert placeholders, so a dynamic ",
            "bear will not change from its starting number. Prescribe a bear ",
            "trajectory with sv_write_predpop() instead. See guide 5.10.",
            call. = FALSE)
  structure(list(wolves = wolves, bears = bears,
                 wolf_dynamic = isTRUE(wolf_dynamic),
                 bear_dynamic = isTRUE(bear_dynamic)),
            class = "sv_predator")
}

#' Write a predpop.dat (prescribed predator numbers)
#'
#' One row per year `year wolves bears`; the model self-seeks to the run's first
#' year.  Read only when a species has `ipredfix = 1` in pred.prm (the default for
#' both species).  Pass a **vector** for `wolves` and/or `bears` to prescribe a
#' *trajectory* -- the recommended way to represent a changing predator population
#' (e.g. the increasing Elk Island black-bear population, which should not be
#' modelled dynamically; see [sv_predator()] and guide 5.10).
#'
#' @param wolves,bears Park-total numbers -- a scalar (held constant) or a vector
#'   the same length as `years` (a per-year trajectory).
#' @param file Output path (typically `<parm>/predpop.dat`).
#' @param years Integer year vector to cover (default 1900:2100).
#' @return `file`, invisibly.
#' @examples
#'   # constant 5 wolves / 50 bears
#'   sv_write_predpop(5, 50, tempfile())
#'   # bears ramp 30 -> 50 over a decade, no wolves
#'   yr <- 2016:2025
#'   sv_write_predpop(0, round(seq(30, 50, length.out = length(yr))), tempfile(), years = yr)
#' @seealso [sv_predator()], [sv_config()]
#' @export
sv_write_predpop <- function(wolves, bears, file, years = 1900:2100) {
  w <- rep_len(wolves, length(years)); b <- rep_len(bears, length(years))
  writeLines(sprintf("%d  %g  %g", years, w, b), file)
  invisible(file)
}

#' Read a predator.out into a tidy frame
#'
#' Parses the predator engine's monthly output (predator numbers, prey biomass
#' density, per-predator intake, and annual kills of each prey herd) into a long
#' tibble.  Kills accumulate over the calendar year and reset each January, so the
#' December (`month == 12`) row holds the annual total per predator x prey.
#'
#' @param path A `predator.out` file, or a run's `out/` directory containing one.
#' @return A tibble: `year, month, predator, number, prey_biomass, intake_kg,
#'   prey, kills` (long over the 10 prey herds x 2 predators).
#' @seealso [sv_predator()]
#' @export
sv_read_predator <- function(path) {
  if (dir.exists(path)) path <- file.path(path, "predator.out")
  if (!file.exists(path)) stop("predator.out not found: ", path, call. = FALSE)
  # A-5: an overflowed (asterisk) field would not parse as a number
  .sv_stop_on_overflow(path)
  ln <- readLines(path, warn = FALSE)
  ln <- ln[nzchar(trimws(ln))]
  if (length(ln) < 2L) return(tibble::tibble())
  # data rows: month, year, then 2 predn, 2 preybioden, 2 intake, 20 kills
  rows <- utils::read.csv(text = ln[-1L], header = FALSE, strip.white = TRUE)
  rows <- rows[, colSums(!is.na(rows)) > 0, drop = FALSE]   # drop trailing empty col
  np <- length(.sv_pred_species); nh <- length(.sv_pred_herds)
  base <- 2L + 3L * np                                       # month,year + predn+preyb+intake
  out <- list()
  for (s in seq_len(np)) {
    number <- rows[[2L + s]]
    preyb  <- rows[[2L + np + s]]
    intake <- rows[[2L + 2L * np + s]]
    for (h in seq_len(nh)) {
      kcol <- base + (s - 1L) * nh + h
      out[[length(out) + 1L]] <- data.frame(
        year = rows[[2L]], month = rows[[1L]],
        predator = .sv_pred_species[s], number = number,
        prey_biomass = preyb, intake_kg = intake,
        prey = .sv_pred_herds[h], kills = rows[[kcol]],
        stringsAsFactors = FALSE)
    }
  }
  tibble::as_tibble(do.call(rbind, out))
}
