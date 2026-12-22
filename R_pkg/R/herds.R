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
#' `dynamics` marks herds whose population dynamics the model can *simulate*
#' (`ipopfix = 0`); since the Session-11 moose/beaver parameterization this is all
#' ten. `calibrated` marks the herds whose vital rates were fit to EINP data
#' (bison/elk/deer); moose and beaver currently carry literature-default
#' parameters and are **not** site-calibrated -- simulate them with that caveat.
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
