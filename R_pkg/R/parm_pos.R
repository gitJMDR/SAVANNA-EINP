# =============================================================================
# parm_pos.R  --  read / edit POSITIONAL (list-directed) SAVANNA parameter files.
#
# Most of SAVANNA's science decks are NOT namelist files -- they are positional
# Fortran list-directed reads (one or more values per line, in a fixed order the
# Fortran `read` statements depend on), e.g. enbudgt.prm, the pl*.prm plant files,
# consume.prm, diet.prm, decomp.prm, soil.prm, weather.prm, fireresp.prm, pop*.prm.
# parm.R (sv_read_parm / sv_set_parm) only handles `key = value` namelist files, so
# it cannot touch any of these -- which is why the sensitivity/calibration layer
# could not perturb a single science parameter. This module fills that gap.
#
# The universal rule (Fortran list-directed semantics): on a data line the VALUES
# are everything before the first unquoted `/` -- the `/` terminates the read; the
# text after it (`/key  -- description` or `// comment`) is ignored by the model
# and, by deck convention, names the parameter. So:
#   * locate a line by a `tag` substring of its comment (optionally within a
#     species/plant `block`, or by `occurrence` for repeated tags);
#   * the data = the tokens before the first unquoted `/`; tokens may be plain
#     numbers, the Fortran `N*value` repeat, or quoted strings;
#   * editing replaces only the requested value token(s) IN PLACE (by character
#     span), leaving every separator and the whole comment byte-for-byte intact,
#     and preserving the file's CRLF -- so a no-op round-trip is byte-identical and
#     an edit perturbs exactly the tokens it touches (the set-integrity discipline).
#
# Base R only (low-level model-deck interfacing).
# =============================================================================


# ---- internal helpers -------------------------------------------------------

# Read a file's lines + detect its line ending, byte-faithfully (CRLF preserved).
.sv_pos_read <- function(path) {
  stopifnot(file.exists(path))
  raw <- readChar(path, file.info(path)$size, useBytes = TRUE)
  eol <- if (grepl("\r\n", raw, fixed = TRUE)) "\r\n" else "\n"
  # split on the detected eol without dropping trailing empties beyond the last
  lines <- strsplit(raw, eol, fixed = TRUE)[[1]]
  # strsplit drops a single trailing "" after a final eol; record whether the
  # file ended with an eol so we can re-emit it exactly.
  trailing_eol <- grepl(paste0(eol, "$"), raw)
  list(lines = lines, eol = eol, trailing_eol = trailing_eol)
}

# Write lines back with the original eol + trailing-eol state (byte-faithful).
.sv_pos_write <- function(lines, eol, trailing_eol, path) {
  body <- paste(lines, collapse = eol)
  if (trailing_eol) body <- paste0(body, eol)
  writeBin(charToRaw(body), path)
  invisible(path)
}

# Index (1-based) of the first `/` not inside single quotes; nchar+1 if none.
.sv_pos_data_end <- function(line) {
  chars <- strsplit(line, "", fixed = TRUE)[[1]]
  in_q <- FALSE
  for (i in seq_along(chars)) {
    c1 <- chars[i]
    if (c1 == "'") in_q <- !in_q
    else if (!in_q && c1 == "/") return(i)
  }
  length(chars) + 1L
}

# Token regex: quoted string | N*value repeat | signed real (incl. .5, 5., 5e3).
.SV_POS_TOKEN_RX <- "'[^']*'|[0-9]+\\*[-+0-9.eEdD]+|[-+]?(?:[0-9]*\\.[0-9]+|[0-9]+\\.?)(?:[eEdD][-+]?[0-9]+)?"

# Find value tokens (text + char span) in the data portion of a line.
.sv_pos_tokens <- function(data_str) {
  m <- gregexpr(.SV_POS_TOKEN_RX, data_str, perl = TRUE)[[1]]
  if (length(m) == 1L && m == -1L) return(list())
  lens <- attr(m, "match.length")
  lapply(seq_along(m), function(k)
    list(text = substr(data_str, m[k], m[k] + lens[k] - 1L),
         start = m[k], stop = m[k] + lens[k] - 1L))
}

# Numeric value of one token ("N*V" -> V; quoted -> NA; Fortran d-exp -> e).
.sv_pos_token_value <- function(text) {
  if (startsWith(text, "'")) return(NA_real_)
  v <- if (grepl("\\*", text)) sub("^[0-9]+\\*", "", text) else text
  suppressWarnings(as.numeric(gsub("[dD]", "e", v)))
}

# Format a value for re-insertion, matching the deck's trailing-dot convention
# for whole numbers (754. not 754). Keeps the `N*` prefix if the old token had one.
.sv_pos_fmt <- function(value, old_text = NULL) {
  if (is.character(value)) return(sprintf("'%s'", value))
  s <- formatC(value, format = "fg", digits = 12, drop0trailing = TRUE, width = 1L)
  # Match the OLD token's convention rather than always adding a dot: a REAL field
  # keeps it (754.), but an INTEGER-formatted field must not gain one -- "8." is
  # invalid list-directed input for a Fortran INTEGER and also breaks the
  # byte-identical no-op contract. Fall back to adding it when there is no
  # reference token (prior behaviour).
  old_val <- if (is.null(old_text)) NA_character_ else sub("^[0-9]+\\*", "", old_text)
  wants_dot <- is.na(old_val) || grepl("[.eEdD]", old_val)
  if (wants_dot && !grepl("[.eE]", s)) s <- paste0(s, ".")   # whole number -> "754."
  if (!is.null(old_text) && grepl("\\*", old_text))
    s <- paste0(sub("\\*.*$", "*", old_text), s)        # preserve "12*" repeat
  s
}

# Locate the line index of the `occurrence`-th line whose text contains `tag`,
# optionally only at/after the first line containing `block`. Errors if not found.
.sv_pos_locate <- function(lines, tag, block = NULL, occurrence = 1L) {
  start <- 1L
  if (!is.null(block)) {
    b <- grep(block, lines, fixed = TRUE)
    if (!length(b)) stop("block anchor not found: '", block, "'", call. = FALSE)
    start <- b[1]
  }
  hits <- start - 1L + grep(tag, lines[start:length(lines)], fixed = TRUE)
  if (length(hits) < occurrence)
    stop(sprintf("tag '%s'%s: found %d, need occurrence %d", tag,
                 if (is.null(block)) "" else sprintf(" in block '%s'", block),
                 length(hits), occurrence), call. = FALSE)
  hits[occurrence]
}


# ---- public API -------------------------------------------------------------

#' Read value(s) from a positional SAVANNA parameter line
#'
#' Reads the numeric value tokens (the data before the first unquoted `/`) from
#' the line located by `tag` in a positional (list-directed) deck file -- the
#' files [sv_read_parm()] cannot handle (`enbudgt.prm`, the `pl*.prm` files,
#' `consume.prm`, `diet.prm`, `decomp.prm`, `soil.prm`, `weather.prm`, `pop*.prm`).
#'
#' @param path Path to the parameter file.
#' @param tag A fixed substring of the target line's comment that names the
#'   parameter (e.g. `"/bodsiz"`, `"pnetmx"`). Must be unique unless `block` /
#'   `occurrence` disambiguate.
#' @param block Optional fixed substring of an earlier line (e.g. `"PLAINS BISON"`)
#'   to anchor the search, for tags that repeat across species/plant blocks.
#' @param occurrence Which match to take (default 1) when the tag repeats.
#' @param element Optional integer index/indices of the value token(s) to return
#'   (default: all). `N*value` repeats count as one token (returns `value`).
#' @return A numeric vector of the requested token value(s).
#' @seealso [sv_set_pos()], [sv_pos_override()]
#' @export
sv_get_pos <- function(path, tag, block = NULL, occurrence = 1L, element = NULL) {
  r <- .sv_pos_read(path)
  i <- .sv_pos_locate(r$lines, tag, block, occurrence)
  de <- .sv_pos_data_end(r$lines[i])
  toks <- .sv_pos_tokens(substr(r$lines[i], 1L, de - 1L))
  vals <- vapply(toks, function(t) .sv_pos_token_value(t$text), numeric(1))
  if (is.null(element)) vals else vals[element]
}

#' Set value(s) on a positional SAVANNA parameter line
#'
#' Rewrites the value token(s) before the first unquoted `/` on the line located
#' by `tag`, leaving every separator and the trailing comment byte-for-byte intact
#' and preserving the file's CRLF. A no-op (writing the same value) is
#' byte-identical; an edit perturbs exactly the requested token(s) -- the
#' positional analogue of [sv_set_parm()].
#'
#' @param path Path to the parameter file.
#' @param tag,block,occurrence Locate the line (see [sv_get_pos()]).
#' @param value New value(s). Recycled/length-matched to `element`; if `element`
#'   is `NULL`, `value` must be length 1 (replaces every token) or match the
#'   number of tokens (replaces them in order).
#' @param element Optional integer index/indices of the token(s) to replace
#'   (default: all tokens on the line).
#' @param write If `TRUE` (default) write the file in place; if `FALSE` return the
#'   edited character vector of lines without writing.
#' @return Invisibly: `path` (when `write=TRUE`) or the edited `lines`.
#' @seealso [sv_get_pos()], [sv_pos_override()]
#' @export
sv_set_pos <- function(path, tag, value, block = NULL, occurrence = 1L,
                       element = NULL, write = TRUE) {
  r <- .sv_pos_read(path)
  i <- .sv_pos_locate(r$lines, tag, block, occurrence)
  line <- r$lines[i]
  de <- .sv_pos_data_end(line)
  data_str <- substr(line, 1L, de - 1L)
  rest <- substr(line, de, nchar(line))               # "/comment ..." (verbatim)
  toks <- .sv_pos_tokens(data_str)
  if (!length(toks)) stop("no value tokens on line for tag '", tag, "'", call. = FALSE)

  idx <- element %||% seq_along(toks)
  if (any(idx < 1L | idx > length(toks)))
    stop(sprintf("element out of range (line has %d tokens)", length(toks)), call. = FALSE)
  vals <- if (length(value) == 1L) rep(value, length(idx)) else value
  if (length(vals) != length(idx))
    stop("length(value) must be 1 or match length(element)", call. = FALSE)

  # splice right-to-left so earlier token spans stay valid
  ord <- order(idx, decreasing = TRUE)
  for (j in ord) {
    tk <- toks[[idx[j]]]
    new_txt <- .sv_pos_fmt(vals[match(idx[j], idx)], tk$text)
    data_str <- paste0(substr(data_str, 1L, tk$start - 1L), new_txt,
                       substr(data_str, tk$stop + 1L, nchar(data_str)))
  }
  r$lines[i] <- paste0(data_str, rest)
  if (!write) return(invisible(r$lines))
  .sv_pos_write(r$lines, r$eol, r$trailing_eol, path)
}

#' Build a positional-override writer
#'
#' Returns a `writers`-hook function `function(parm_dir)` that applies an
#' [sv_set_pos()] edit to `file` inside a run's staged parameter directory. This
#' is how a sensitivity/calibration run perturbs a positional science parameter
#' without modifying the validated run engine: attach it to `sv_config(writers=)`
#' (the same mechanism the climate/mgmt layers use). Several can be combined.
#'
#' @param file Deck file name (relative to the parm dir), e.g. `"enbudgt.prm"`.
#' @param tag,value,block,occurrence,element Passed to [sv_set_pos()].
#' @return A function of one argument (the run's parm directory).
#' @seealso [sv_set_pos()]
#' @export
sv_pos_override <- function(file, tag, value, block = NULL, occurrence = 1L,
                            element = NULL) {
  force(file); force(tag); force(value); force(block); force(occurrence); force(element)
  function(parm_dir)
    sv_set_pos(file.path(parm_dir, file), tag = tag, value = value, block = block,
               occurrence = occurrence, element = element, write = TRUE)
}
