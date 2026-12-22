# =============================================================================
# c1_gate.R  --  sv_c1_blocks(): the two C1 output blocks (Grass, WetMdw).
#
# The C1 vegetation gate that used these blocks (the C1 assessor and its
# caged-NPP targets) was retired on 2026-11-19 (ticket A-12; record in
# analysis/code/RETIRED_GATES.md; change note notes/149). Acceptance is now
# scored by scoring/score.R from scoring/targets.csv (scoring/README.md).
# This file keeps only the block definitions, which any run can still use to
# write per-block outputs (biom1_<block>.out etc.) for the two areas.
#
# The block masks are committed in the deck's gis/; sv_c1_blocks() only names
# them in blockout.prm (which also requires `iblockout = 1` in simcon.prm).
# For reading biom1_<block>.out: parse POSITIONALLY against the WRITE
# statement (blockout.f:355 + :396; field 5 = herbaceous ANPP), not the file's
# header, and note that its year field is a run-relative counter.
#
# ⭐⭐ THE DEFAULT RESOLUTION IS 100 m (Jonathan's call, S69).  The default was
# 500 m by inheritance rather than by decision, and S69 (notes/98 sec 5e-5g)
# measured that the choice changed the old gate's verdict:
#
#     block    500 m                    100 m
#     Grass    550 = 147.5 %            803 = 215.3 %   (diagnostic either way)
#     WetMdw   310 =  53.1 %  FAIL-low  710 = 121.6 %   FAIL-high by 1.3 %
#
# The cause is D-150: with itrcvmap = 1 the AVI tree-cover raster IS facet cover,
# and at 500 m it gives horsetail, grass/shrub and grassland 18-23 % canopy where
# the 100 m layer gives them EXACTLY 0.0 %.  So the 500 m block numbers carry
# a canopy the finer layer says is not there.
#
# `resolution` is still a parameter -- 500 m remains callable and every historical
# script that passes it explicitly is unaffected.  Only the DEFAULT moved.
# =============================================================================

# The committed mask rasters, by block label.  Labels must be <= 12 characters:
# blockout.f:29 does a list-directed `read(2,*) lbl, blkmask(iz)`, so label and
# filename are whitespace-separated tokens, and nblkx = 8 caps the block count.
.sv_c1_masks <- function(resolution = 100)
  c(Grass  = sprintf("c1grass_vegtype_avi2023_%d.rst",  resolution),
    WetMdw = sprintf("c1wetmdw_vegtype_avi2023_%d.rst", resolution))

#' Block definitions for the C1 vegetation areas
#'
#' Returns a `blockout.prm` writer for the two C1 areas of interest (`Grass`,
#' `WetMdw`), suitable for the `writers` element of an [sv_config()].  The
#' block outputs also need `iblockout = 1` in `simcon.prm`.
#'
#' The mask rasters are committed in the deck's `gis/` folder; this function
#' only names them. Pass `extra` to append diagnostic blocks (for example a
#' single vegetation class) to the same run -- at most 8 blocks in total, each
#' label at most 12 characters, because `blockout.f` reads label and filename as
#' whitespace-separated tokens with `nblkx = 8`.
#'
#' The C1 vegetation gate that scored these blocks was retired in ticket A-12 (2026-11-19); see `analysis/code/RETIRED_GATES.md`
#' in the repo. Acceptance is scored by `scoring/score.R` (`scoring/README.md`).
#'
#' @param resolution Grid resolution in metres (numeric), selecting the matching
#'   mask rasters.  Defaults to **100**: levels are read at 100 m (S69), because
#'   at 500 m the AVI tree-cover raster puts 18-23 % canopy on classes the 100 m
#'   layer calls treeless, which changed the old wet-meadow verdict.  Pass `500`
#'   explicitly to reproduce a historical measurement.
#' @param extra Optional named character vector of additional
#'   `label = "mask.rst"` blocks to append.
#' @param check_dir Optional path to the `gis/` folder the run will use; when
#'   given, every named mask must exist there or the call fails immediately
#'   rather than at model run time.
#'
#' @return A function of one argument (the run's `parm/` directory) that writes
#'   `blockout.prm`, with the resolved block vector attached as the
#'   `"sv_blocks"` attribute.
#' @export
#' @examples
#' w <- sv_c1_blocks()          # 100 m, the default
#' attr(w, "sv_blocks")
#' attr(sv_c1_blocks(500), "sv_blocks")   # historical 500 m measurements
sv_c1_blocks <- function(resolution = 100, extra = NULL, check_dir = NULL) {
  if (!is.numeric(resolution) || length(resolution) != 1L)
    stop("`resolution` must be a single number (e.g. 100), not a string.",
         call. = FALSE)
  blocks <- .sv_c1_masks(resolution)
  if (!is.null(extra)) {
    if (is.null(names(extra)) || !all(nzchar(names(extra))))
      stop("`extra` must be a NAMED character vector of label = mask.rst.",
           call. = FALSE)
    blocks <- c(blocks, extra)
  }
  if (length(blocks) > 8L)
    stop("blockout.f allows at most 8 blocks (nblkx); got ", length(blocks),
         ".", call. = FALSE)
  if (any(nchar(names(blocks)) > 12L))
    stop("block labels must be <= 12 characters: ",
         paste(names(blocks)[nchar(names(blocks)) > 12L], collapse = ", "),
         call. = FALSE)
  if (!is.null(check_dir)) {
    miss <- blocks[!file.exists(file.path(check_dir, blocks))]
    if (length(miss))
      stop("mask raster(s) not found in ", check_dir, ": ",
           paste(miss, collapse = ", "), call. = FALSE)
  }
  w <- function(parm_dir)
    writeLines(c(as.character(length(blocks)),
                 sprintf("%-12s %s", names(blocks), blocks)),
               file.path(parm_dir, "blockout.prm"))
  attr(w, "sv_blocks") <- blocks
  w
}
