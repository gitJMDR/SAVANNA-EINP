# =============================================================================
# validate.R  --  sv_validate_deck(): structural set-integrity checks on a
# SAVANNA parameter directory.
#
# A SAVANNA deck is only meaningful as a complete, co-tuned SET (the project's
# set-integrity rule).  This validator reads the index files and checks the
# invariants that must hold for the deck to be internally consistent:
#
#   * herd count agrees across simcon.prm (nspcon / ipopfix), consume.prm
#     (hbname list), and anfiles.prm (its count header);
#   * plant-type count agrees across plfile.prm (nptyp / nppfile / trpopfile);
#   * the length-10 per-herd vectors really are length nspcon;
#   * referenced input files (plant, animal, weather, population, cull) exist.
#
# It is the foundation the site-adaptation phase extends: it does NOT yet
# cross-check the plant/facet index pointers in sppmix.prm / treecon.prm /
# shbfile.prm / the facet files, or the diet-array lengths in consume.prm.  Those
# are flagged here and built when the package gains deck-restructuring.
#
# Returns a tidy tibble (one row per check) so results compose with the rest of
# the analysis layer; deck reading itself uses the base-R parm functions.
# =============================================================================

# Length-nspcon per-herd vectors we can length-check.  (nscdia is a fixed
# 4-herd diagnostic selector; tarmalep/hefrrepl/bullrepl are historically NOT
# length-10 in the EINP deck -- reported as info, not error.)
.SV_HERD_VEC_SIMCON <- c("ipopfix")
.SV_HERD_VEC_CULL <- c("icull", "cullrule", "icullcompos", "cullinterv",
                       "cullstartyr", "cullendyr", "moncullfrst", "monculllst",
                       "idcullarea", "cullfloor", "culltrig", "cullresult",
                       "icullyng")
.SV_HERD_VEC_EXCEPT <- c("tarmalep", "hefrrepl", "bullrepl")

# One result row.
.sv_chk <- function(check, status, detail)
  data.frame(check = check, status = status, detail = detail,
             stringsAsFactors = FALSE)

# Parse the leading integer count from anfiles.prm (first non-blank line).
.sv_anfiles_count <- function(path) {
  if (!file.exists(path)) return(NA_integer_)
  ln <- readLines(path, warn = FALSE)
  ln <- ln[nzchar(trimws(ln))]
  if (!length(ln)) return(NA_integer_)
  m <- regmatches(ln[1], regexpr("^\\s*([0-9]+)", ln[1]))
  if (!length(m)) NA_integer_ else as.integer(trimws(m))
}

# Pull the quoted filenames from indexed namelist entries like
# `nppfile(3) = 'plforb.prm'` for a given array name.
.sv_indexed_files <- function(lines, array_name) {
  rx <- sprintf("(?i)^\\s*%s\\s*\\(\\s*[0-9]+\\s*\\)\\s*=", array_name)
  hit <- grep(rx, lines, perl = TRUE, value = TRUE)
  fn <- regmatches(hit, regexpr("'[^']*'", hit))
  gsub("'", "", fn)
}

#' Validate the structural set-integrity of a SAVANNA parameter deck
#'
#' Reads the co-tuned index files in a parameter directory and checks the
#' invariants a runnable deck must satisfy: a consistent herd count across
#' `simcon.prm`, `consume.prm`, and `anfiles.prm`; a consistent plant-type count
#' in `plfile.prm`; correct per-herd vector lengths; and existence of every
#' referenced plant, animal, weather, population, and cull input file. The row
#' "parameter lines" counts the values on each line against what the model reads
#' from it and lists every short line, those the shipped deck is known to have too
#' (see [sv_prepare_run()]).
#'
#' This is the first-pass validator (counts, vector lengths, file existence). It
#' does **not** yet cross-check the plant/facet index pointers in `sppmix.prm` /
#' `treecon.prm` / `shbfile.prm` or the per-plant diet arrays in `consume.prm`;
#' those checks arrive with the site-adaptation deck-restructuring tools.
#'
#' @param parm_dir Path to the parameter directory (holding `simcon.prm` etc.).
#' @param quiet If `FALSE` (default), print a one-line summary.
#' @return A tibble with one row per check: `check`, `status`
#'   (`"ok"`/`"warning"`/`"error"`/`"info"`), and `detail`. Returned invisibly.
#' @examples
#' \dontrun{
#' sv_validate_deck("parm")   # a bundle's deck
#' }
#' @export
sv_validate_deck <- function(parm_dir, quiet = FALSE) {
  .sv_require_path(parm_dir, "parameter deck (parm_dir)", dir = TRUE)
  f <- function(...) file.path(parm_dir, ...)
  rows <- list()
  add <- function(check, status, detail)
    rows[[length(rows) + 1L]] <<- .sv_chk(check, status, detail)

  # --- read the control + index files (defensively) ------------------------
  simcon_p  <- f("simcon.prm")
  cull_p    <- f("CULL.PRM")
  consume_p <- f("consume.prm")
  plfile_p  <- f("plfile.prm")
  anfiles_p <- f("anfiles.prm")

  simcon <- if (file.exists(simcon_p)) sv_read_parm(simcon_p) else NULL
  cull   <- if (file.exists(cull_p))   sv_read_parm(cull_p)   else NULL
  plfile <- if (file.exists(plfile_p)) sv_read_parm(plfile_p) else NULL
  for (need in list(c(simcon_p, "simcon.prm"), c(consume_p, "consume.prm"),
                    c(anfiles_p, "anfiles.prm"), c(plfile_p, "plfile.prm")))
    if (!file.exists(need[1]))
      add("file present", "error", sprintf("missing %s", need[2]))

  # --- herd count consistency ---------------------------------------------
  nspcon  <- if (!is.null(simcon)) sv_get_parm(simcon, "nspcon") else NULL
  ipopfix <- if (!is.null(simcon)) sv_get_parm(simcon, "ipopfix") else NULL
  hbnames <- savanna_read_herds(consume_p)            # from savanna_io.R
  nanf    <- .sv_anfiles_count(anfiles_p)

  counts <- c(nspcon = if (length(nspcon)) nspcon[1] else NA,
              ipopfix = if (length(ipopfix)) length(ipopfix) else NA,
              consume_hbname = if (length(hbnames)) length(hbnames) else NA,
              anfiles = nanf)
  ucount <- unique(stats::na.omit(counts))
  if (length(ucount) <= 1L && length(stats::na.omit(counts)) >= 2L)
    add("herd count", "ok",
        sprintf("nspcon=%s consistent across simcon/ipopfix/consume/anfiles",
                if (length(nspcon)) nspcon[1] else "?"))
  else
    add("herd count", "error",
        paste(sprintf("%s=%s", names(counts), counts), collapse = ", "))

  # --- plant-type count consistency (plfile.prm) ---------------------------
  if (!is.null(plfile)) {
    nptyp <- sv_get_parm(plfile, "nptyp")
    npp   <- length(.sv_indexed_files(plfile$lines, "nppfile"))
    trp   <- length(.sv_indexed_files(plfile$lines, "trpopfile"))
    pcounts <- c(nptyp = if (length(nptyp)) nptyp[1] else NA, nppfile = npp,
                 trpopfile = trp)
    if (length(unique(stats::na.omit(pcounts))) <= 1L)
      add("plant-type count", "ok",
          sprintf("nptyp=%s == nppfile == trpopfile",
                  if (length(nptyp)) nptyp[1] else "?"))
    else
      add("plant-type count", "error",
          paste(sprintf("%s=%s", names(pcounts), pcounts), collapse = ", "))
  }

  # --- D-62 suckering engine: isuckmodl=1 requires suckering.prm -----------
  # Fireresp.f opens suckering.prm only when the engine is on, and its leading
  # count must match plfile.prm's nptyp (the model stops otherwise).
  if (!is.null(simcon)) {
    isuck <- sv_get_parm(simcon, "isuckmodl")
    if (length(isuck) && isuck[1] == 1L) {
      suck_p <- f("suckering.prm")
      if (!file.exists(suck_p)) {
        add("suckering engine", "error",
            "simcon.prm has isuckmodl=1 but suckering.prm is missing")
      } else {
        n_suck <- suppressWarnings(as.integer(
          sub("^\\s*([0-9]+).*", "\\1",
              utils::head(grep("^\\s*[0-9]", readLines(suck_p, warn = FALSE),
                               value = TRUE), 1L))))
        nptyp <- if (!is.null(plfile)) sv_get_parm(plfile, "nptyp") else NULL
        if (length(nptyp) && !is.na(n_suck) && n_suck != nptyp[1])
          add("suckering engine", "error",
              sprintf("suckering.prm nptyp=%d != plfile.prm nptyp=%d",
                      n_suck, nptyp[1]))
        else
          add("suckering engine", "ok",
              sprintf("isuckmodl=1, suckering.prm present (nptyp=%s)", n_suck))
      }
    }
  }

  # --- per-herd vector lengths --------------------------------------------
  if (!is.null(nspcon) && length(nspcon)) {
    n <- nspcon[1]
    chk_vec <- function(parm, key, src) {
      v <- sv_get_parm(parm, key)
      if (is.null(v)) return(invisible())
      if (length(v) == n)
        add(sprintf("%s length", key), "ok", sprintf("%d (== nspcon)", length(v)))
      else
        add(sprintf("%s length", key), "error",
            sprintf("%d, expected nspcon=%d (%s)", length(v), n, src))
    }
    for (k in .SV_HERD_VEC_SIMCON) chk_vec(simcon, k, "simcon.prm")
    if (!is.null(cull)) for (k in .SV_HERD_VEC_CULL) chk_vec(cull, k, "CULL.PRM")
    if (!is.null(cull)) for (k in .SV_HERD_VEC_EXCEPT) {
      v <- sv_get_parm(cull, k)
      if (!is.null(v) && length(v) != n)
        add(sprintf("%s length", k), "info",
            sprintf("%d (not length-nspcon by design; not checked)", length(v)))
    }
  }

  # --- referenced-file existence ------------------------------------------
  check_files <- function(files, label) {
    files <- files[nzchar(trimws(files))]
    miss <- files[!file.exists(f(files))]
    if (!length(files)) return(invisible())
    if (!length(miss)) add(label, "ok", sprintf("%d file(s) present", length(files)))
    else add(label, "error", sprintf("missing: %s", paste(miss, collapse = ", ")))
  }
  if (!is.null(plfile)) {
    check_files(.sv_indexed_files(plfile$lines, "nppfile"), "plant NPP files")
    check_files(.sv_indexed_files(plfile$lines, "trpopfile"), "plant pop files")
  }
  if (file.exists(anfiles_p)) {
    al <- readLines(anfiles_p, warn = FALSE)
    anf <- regmatches(al, regexpr("'[^']*'", al))
    check_files(gsub("'", "", anf), "animal pop/age files")
  }
  if (!is.null(simcon))
    check_files(c(sv_get_parm(simcon, "hpopfile"), sv_get_parm(simcon, "wthfile"),
                  sv_get_parm(simcon, "mwthfile")), "weather/population files")
  if (!is.null(cull))
    check_files(sv_get_parm(cull, "cullfile"), "cull data file")

  # --- values on each parameter line (read_count.R) --------------------------
  said <- tryCatch(.sv_rc_say(.sv_check_parm_lines(parm_dir)), error = function(e) list(short = paste("not checked:", conditionMessage(e))))
  add("parameter lines", if (! is.null(said$short)) "warning" else if (said$complete) "ok" else "info",
      paste(c(said$short, said$message, if (! is.null(said$known_list)) c("Known short lines:", said$known_list)), collapse = "\n"))

  # not-yet-implemented checks, declared so the report is honest
  add("plant/facet index pointers", "info",
      "sppmix/treecon/shbfile/facet & diet-array cross-checks not yet implemented")

  report <- tibble::as_tibble(do.call(rbind, rows))
  if (!quiet) {
    tally <- table(factor(report$status, c("error", "warning", "info", "ok")))
    message(sprintf("sv_validate_deck(%s): %d error, %d warning, %d ok, %d info",
                    basename(normalizePath(parm_dir)), tally[["error"]],
                    tally[["warning"]], tally[["ok"]], tally[["info"]]))
  }
  invisible(report)
}
