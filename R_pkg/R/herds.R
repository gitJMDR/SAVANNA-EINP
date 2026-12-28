# =============================================================================
# herds.R  --  the canonical EINP herd table (the fixed positional order the
# model's length-10 per-herd vectors are indexed by).
# =============================================================================

#' The Elk Island herd table
#'
#' The 10 herbivore populations SAVANNA tracks at EINP, in their fixed positional
#' order -- the order every length-10 per-herd vector in the deck (`ipopfix`,
#' `icull`, `hpopmult`, ...) is indexed by, and the order the `consume.prm`
#' `hbname` list defines. North and South are separate fenced ecosystems enforced
#' by range/force masks, not an engine split.
#'
#' @details
#' **The table does not say which herds are free in a run.** In the deck as shipped
#' the two bison herds are free (the model works out their numbers) and the other
#' eight, elk included, are held at the numbers in the population file. That is set
#' by `ipopfix` in `simcon.prm`; [sv_posture()] reads it for any run.
#'
#' `dynamics` says only that the model has the birth and death rates it would need
#' if the herd were set free (`ipopfix = 0`), which is so for all ten.
#' `calibrated` says that the herd's rates were fitted to Elk Island data at some
#' time (bison, elk and deer; not moose and beaver). It
#' does not say that a free herd behaves like the park's: free elk did not meet the
#' marks set for them (known flaw KF-27 in `docs/registers/known_flaws.csv`).
#'
#' @return A tibble with one row per herd: `herd` (1-10), `name` (the
#'   `consume.prm` hbname), `species`, `block` (`"N"`/`"S"`), `dynamics`,
#'   `calibrated`.
#' @examples
#' sv_herds()
#' subset(sv_herds(), species == "elk")
#' @export
sv_herds <- function() {
  tibble::tibble(
    herd       = 1:10,
    name       = c("PlainsBison", "WoodBison", "NorthElk", "SouthElk",
                   "NorthDeer", "SouthDeer", "NorthMoose", "SouthMoose",
                   "NorthBeaver", "SouthBeaver"),
    species    = c("bison", "bison", "elk", "elk", "deer", "deer",
                   "moose", "moose", "beaver", "beaver"),
    block      = c("N", "S", "N", "S", "N", "S", "N", "S", "N", "S"),
    dynamics   = rep(TRUE, 10),
    calibrated = c(rep(TRUE, 6), rep(FALSE, 4))
  )
}
