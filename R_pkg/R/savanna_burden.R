# =============================================================================
# savanna_burden.R  --  author the gated "burden" engine inputs (notes/27 sec 9,
# decision D-49).  The burden engine applies un-modeled extra mortality and/or
# reduced fecundity (disease/parasite/predation -- e.g. giant liver fluke on
# moose -- or a forage-artifact stand-in) to specified herds x calendar-year
# ranges.  Switched by `iburden` in simcon.prm (0: never called; the deck as
# shipped has 1); acts only on DYNAMIC herds (ipopfix=0).
#   sv_burden()        build one burden entry
#   sv_write_burden()  render a list -> burden.prm
#   sv_read_burden()   parse burden.prm -> data.frame
# Engine: src/ver5c/burden.f, burden.inc.  Enable via sv_config(burden = ...).
# =============================================================================

#' Build one "burden" entry (gated extra-mortality / reduced-fecundity)
#'
#' Returns a one-row data.frame describing un-modeled mortality and/or fecundity
#' loss applied to one herd over a calendar-year window.  Compose a list of these
#' and pass to [sv_write_burden()] or `sv_config(burden = ...)`.  The mortality is
#' an **annual pulse** at `month`.  Acts only when the herd is dynamic (`ipopfix = 0`).
#'
#' @section The births factor needs the birth month:
#' An entry acts in its own `month` and in no other. So `fec_mult` lowers births only
#' if `month` is the month in which the herd gives birth: 5 (May) for every herd of the
#' deck as shipped, the first number in the herd's `pop*.prm` file. In any other month,
#' **the default 6 included**, it does nothing, and the model does not say so (known flaw
#' KF-79). [sv_config()] warns of it. With `month = 5` the extra deaths of that entry
#' fall in May too; to keep them in another month, write two entries.
#'
#' @param herd Integer herd index (1-10).
#' @param year_start,year_end Active calendar-year window (inclusive).
#' @param month Month in which the entry acts (1-12; default 6): the extra deaths fall in
#'   it, and `fec_mult` acts only if it is the herd's birth month.
#' @param mort_rate Fraction of every age/sex class removed at `month` each active
#'   year (0-1; e.g. 0.12 = 12 %/yr excess mortality). Default 0.
#' @param fec_mult Multiplier of the newborn animals (1 = no effect; 0.7 = 30 % fewer
#'   calves). Default 1. Acts only if `month` is the herd's birth month (see below).
#' @return A one-row data.frame (class `sv_burden`).
#' @examples
#'   # North moose giant-liver-fluke decline, 12 %/yr from 2004
#'   sv_burden(7, 2004, 2025, month = 6, mort_rate = 0.12)
#'   # South moose forage-artifact stand-in, 5 %/yr, all years
#'   sv_burden(8, 1980, 2025, mort_rate = 0.05)
#'   # 30 % fewer calves of the plains bison: the month is the birth month
#'   sv_burden(1, 1990, 1995, month = 5, fec_mult = 0.7)
#' @export
sv_burden <- function(herd, year_start, year_end, month = 6L,
                      mort_rate = 0, fec_mult = 1) {
  stopifnot(length(herd) == 1L, herd >= 1, herd <= 10,
            year_end >= year_start, month >= 1, month <= 12,
            mort_rate >= 0, mort_rate <= 1, fec_mult >= 0)
  structure(data.frame(herd = as.integer(herd),
                       year_start = as.integer(year_start),
                       year_end = as.integer(year_end),
                       month = as.integer(month),
                       mort_rate = as.numeric(mort_rate),
                       fec_mult = as.numeric(fec_mult)),
            class = c("sv_burden", "data.frame"))
}

# I-23: the month in which each herd gives birth, 1 to 10: the first number of the file that anfiles.prm names for it
# (Popinage.f reads the two lines a herd and then monbirth). NA where it cannot be read
.sv_birth_months <- function(parm_dir) {
  top <- function(f, n) if (file.exists(f <- file.path(parm_dir, f))) readLines(f, n = n, warn = FALSE) else character()
  files <- sub("^\\s*'([^']*)'.*", "\\1", top("anfiles.prm", 21L)[2L * seq_len(10L)])
  vapply(files, function(f) {
    m <- if (is.na(f) || ! nzchar(trimws(f))) character() else top(trimws(f), 1L)
    m <- suppressWarnings(as.integer(sub("^\\s*([0-9]+).*", "\\1", m)))
    if (length(m) && m %in% 1:12) m else NA_integer_
  }, 0L, USE.NAMES = FALSE)
}

# I-23, KF-79: burden.f leaves an entry in any month but its own before it asks for the birth month. Warn of each entry
# whose births factor can therefore do nothing in this deck; silent where the birth month is not known
.sv_warn_births_month <- function(burden, parm_dir) {
  df <- if (is.null(burden) || is.data.frame(burden)) burden else do.call(rbind, burden)
  if (is.null(df) || ! NROW(df)) return(invisible(FALSE))
  birth <- .sv_birth_months(parm_dir)[df$herd]
  idle  <- which(df$fec_mult != 1 & df$month != birth)
  if (! length(idle)) return(invisible(FALSE))
  warning(paste0("the births factor of ", sprintf("burden entry %d (%s, %d to %d: fec_mult = %s, month = %d; the herd gives birth in month %d)", idle,
                                                  sv_herds()$name[df$herd[idle]], as.integer(df$year_start[idle]), as.integer(df$year_end[idle]),
                                                  vapply(df$fec_mult[idle], format, ""), as.integer(df$month[idle]), birth[idle]) |> paste(collapse = " and of "),
                 " will do nothing. An entry acts in its own month only (known flaw KF-79): give it the herd's birth month. ",
                 "Its extra deaths (mort_rate) then fall in that month too; to keep them in another, write two entries."), call. = FALSE)
  invisible(TRUE)
}

#' Write a burden.prm file
#'
#' @param entries A list of [sv_burden()] entries (or a data.frame of the same
#'   columns).
#' @param file Output path (typically `<parm>/burden.prm`).
#' @return `file`, invisibly.
#' @export
sv_write_burden <- function(entries, file) {
  df <- if (is.data.frame(entries)) entries else do.call(rbind, entries)
  stopifnot(all(c("herd","year_start","year_end","month","mort_rate","fec_mult")
                %in% names(df)))
  ln <- c(sprintf("%d                       ! nburden (number of entries)", nrow(df)),
          "! herd  y0    y1   mon  mort_rate  fec_mult",
          apply(df, 1L, function(r)
            sprintf("%4d  %4d  %4d  %3d  %8.4f  %8.4f",
                    as.integer(r[["herd"]]), as.integer(r[["year_start"]]),
                    as.integer(r[["year_end"]]), as.integer(r[["month"]]),
                    as.numeric(r[["mort_rate"]]), as.numeric(r[["fec_mult"]]))))
  writeLines(ln, file)
  invisible(file)
}

#' Read a burden.prm file
#'
#' @param file Path to a `burden.prm`.
#' @return A data.frame with one row per entry.
#' @export
sv_read_burden <- function(file) {
  ln <- readLines(file)
  ln <- ln[!grepl("^\\s*!", ln) & nchar(trimws(ln)) > 0]   # drop comment/blank lines
  n <- as.integer(strsplit(trimws(ln[1]), "\\s+")[[1]][1])
  rows <- lapply(ln[1 + seq_len(n)], function(l) {
    v <- as.numeric(strsplit(trimws(l), "\\s+")[[1]][1:6])
    data.frame(herd = v[1], year_start = v[2], year_end = v[3],
               month = v[4], mort_rate = v[5], fec_mult = v[6])
  })
  do.call(rbind, rows)
}
