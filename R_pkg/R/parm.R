# =============================================================================
# parm.R  --  L0 foundations: read / modify / write SAVANNA parameter files.
#
# SAVANNA's configuration is Fortran *namelist* files: a `&group ... /` block of
# `key = value !/ comment` lines (simcon.prm, CULL.PRM, svpaths.dat, mapprm.prm,
# spacedat.prm, plfile.prm, ...).  These functions parse such a file, let you get
# and set values by key, and emit it again.
#
# Design: line-preserving.  A parm object keeps the file's original lines; setting
# a key rewrites only that one line (value reformatted, comment kept, comment
# marker re-aligned to ~column 25 per the Phase 3 convention).  So read -> write
# with no changes is byte-identical, and an edit perturbs exactly one line --
# important for the set-integrity of a co-tuned deck.
#
# Base R only (low-level model-deck interfacing).  Values parsed/emitted support
# scalars, vectors (`maccum = 0 0 0 1`), and the Fortran `N*value` repeat
# (`ipopfix = 4*0 6*1`).
# =============================================================================


# ---- internal helpers -------------------------------------------------------

# Strip a trailing namelist comment ("!..." or "//...") that is not inside quotes.
.sv_strip_comment <- function(s) {
  in_q <- FALSE
  chars <- strsplit(s, "", fixed = TRUE)[[1]]
  n <- length(chars)
  i <- 1L
  while (i <= n) {
    c1 <- chars[i]
    if (c1 == "'") in_q <- !in_q
    else if (!in_q && c1 == "!") return(paste(chars[seq_len(i - 1L)], collapse = ""))
    else if (!in_q && c1 == "/" && i < n && chars[i + 1L] == "/")
      return(paste(chars[seq_len(i - 1L)], collapse = ""))
    i <- i + 1L
  }
  s
}

# A-2 (M-369, M-460): the character position of the namelist group terminator
# on a line, or NA. Fortran's rule: a `/` outside a quoted string ('...' or
# "...") and before any `!` comment ends the group. So `!/ comment` and a `/`
# inside a quoted Windows or Unix path are NOT terminators. (A `//` outside
# quotes is one: Fortran reads its first `/` as the end of the group.)
.sv_group_end <- function(s) {
  chars <- strsplit(s, "", fixed = TRUE)[[1]]
  q <- ""                                   # the open quote character, if any
  for (i in seq_along(chars)) {
    ch <- chars[i]
    if (nzchar(q)) { if (ch == q) q <- ""; next }
    if (ch == "'" || ch == '"') q <- ch
    else if (ch == "!") return(NA_integer_)
    else if (ch == "/") return(i)
  }
  NA_integer_
}

# The part of a line Fortran reads as data: up to (not including) a group
# terminator, with any trailing comment stripped.
.sv_code_part <- function(s) {
  end <- .sv_group_end(s)
  .sv_strip_comment(if (is.na(end)) s else substr(s, 1L, end - 1L))
}

# Parse a namelist value string into a vector (character if quoted, else numeric;
# falls back to character if any token is non-numeric).  Expands `N*value`.
.sv_parse_value <- function(rhs) {
  rhs <- trimws(rhs)
  if (startsWith(rhs, "'")) {
    m <- gregexpr("'([^']*)'", rhs)[[1]]
    lens <- attr(m, "match.length")
    return(vapply(seq_along(m), function(k)
      substr(rhs, m[k] + 1L, m[k] + lens[k] - 2L), character(1)))
  }
  toks <- strsplit(rhs, "[[:space:],]+")[[1]]
  toks <- toks[nzchar(toks)]
  expanded <- unlist(lapply(toks, function(t) {
    if (grepl("\\*", t)) {
      kv <- strsplit(t, "\\*", fixed = FALSE)[[1]]
      rep(kv[2], as.integer(kv[1]))
    } else t
  }), use.names = FALSE)
  num <- suppressWarnings(as.numeric(expanded))
  if (anyNA(num)) expanded else num
}

# Format an R value back to namelist text.
.sv_format_value <- function(value) {
  if (is.character(value))
    paste(sprintf("'%s'", value), collapse = " ")
  else
    paste(trimws(formatC(value, format = "fg", digits = 12,
                         drop0trailing = TRUE, width = 1L)), collapse = " ")
}

# Build a "key = value !/ comment" line with the comment marker near column 25.
.sv_format_line <- function(key, value_str, comment, marker) {
  lhs <- paste(key, "=", value_str)
  if (is.na(comment) || !nzchar(comment)) return(lhs)
  pad <- if (nchar(lhs) <= 20L) max(24L - nchar(lhs), 1L) else 5L
  paste0(lhs, strrep(" ", pad), marker, " ", comment)
}

# The line holding the terminator of a named group's FIRST block (the one
# Fortran reads), by the reader's rule (.sv_group_end): the first `/` outside
# quotes and before any `!` comment, from the end of the `&group` token on. So a
# terminator followed by a note (`/ end`), one sharing a key's line (`b = 2 /`)
# and a one-line group (`&g a=1 /`, which returns the header line itself) are
# all found where Fortran finds them. Attribute `col` is the `/`'s character
# position on that line. NA if the group is absent, or if another `&name`
# header opens before it closes.
# A-2b: this used to mean "the first line that is exactly `/`", which could
# sit in dead text after the real terminator, or in the next group.
.sv_group_terminator <- function(lines, group) {
  hdr <- grep(sprintf("^\\s*&\\s*%s\\b", group), lines, perl = TRUE, ignore.case = TRUE)
  if (!length(hdr)) return(NA_integer_)
  i <- hdr[1]
  # on the header line, only the text after the `&group` token can close it
  tok <- regmatches(lines[i], regexpr("^\\s*&\\s*\\w+", lines[i], perl = TRUE))
  end <- .sv_group_end(substring(lines[i], nchar(tok) + 1L))
  if (!is.na(end)) return(structure(i, col = nchar(tok) + end))
  for (j in seq.int(i + 1L, length.out = length(lines) - i)) {
    if (grepl("^\\s*&\\s*\\w", lines[j], perl = TRUE)) return(NA_integer_)
    end <- .sv_group_end(lines[j])
    if (!is.na(end)) return(structure(j, col = end))
  }
  NA_integer_
}

# Insert `new` lines into a group just before its terminator. A terminator on
# its own line (or after a key on a key's line) gets the new lines above that
# line, which keeps them inside the group. A one-line group (`&g a=1 /`) is
# split: header text, the new lines, then the terminator and anything after it.
.sv_insert_in_group <- function(lines, group, new) {
  term <- .sv_group_terminator(lines, group)
  if (is.na(term))
    stop("could not find a '/' terminator for group '", group, "'", call. = FALSE)
  hdr <- grep(sprintf("^\\s*&\\s*%s\\b", group), lines, perl = TRUE, ignore.case = TRUE)[1]
  if (term != hdr) return(append(lines, new, after = term - 1L))
  col  <- attr(term, "col")
  head <- sub("\\s+$", "", substr(lines[term], 1L, col - 1L))
  indent <- sub("\\S.*$", "", lines[term])
  c(lines[seq_len(term - 1L)], head, new,
    paste0(indent, substring(lines[term], col)),
    lines[seq.int(term + 1L, length.out = length(lines) - term)])
}

# Locate `key = ...` lines and their group, returning a records data.frame.
# A-2 (M-369, M-460): a group closes at its terminator (.sv_group_end), and
# every line after it is ignored until the next `&name` header -- Fortran never
# reads that text (mapprm500.prm used to carry two dead blocks there, whose
# `nfires` the old reader folded into the live group). Lines before the first
# header are indexed with group NA, as before (list-directed and header-less
# files are read that way). A key on the same line as the terminator keeps the
# terminator in `tail`, so sv_set_parm() can re-emit it.
.sv_index_lines <- function(lines) {
  group <- NA_character_
  open <- FALSE        # inside a group, before its terminator
  inst <- 0L           # which &group BLOCK a record sits in (a file may legally
  recs <- list()       # repeat a group name; Fortran reads only the FIRST block)
  for (i in seq_along(lines)) {
    raw <- lines[i]
    g <- regmatches(raw, regexpr("(?i)^\\s*&\\s*(\\w+)", raw, perl = TRUE))
    if (length(g) && nzchar(g)) {
      group <- sub("(?i)^\\s*&\\s*", "", g, perl = TRUE)
      inst <- inst + 1L
      # a one-line group (`&name key=1 /`) closes on its own header line
      open <- is.na(.sv_group_end(substring(raw, nchar(g) + 1L)))
      next
    }
    if (!is.na(group) && !open) next   # after the terminator: not read by Fortran
    end <- .sv_group_end(raw)
    if (!is.na(end)) open <- FALSE
    src  <- if (is.na(end)) raw else substr(raw, 1L, end - 1L)
    tail <- if (is.na(end)) "" else substring(raw, end)
    code <- .sv_strip_comment(src)
    m <- regmatches(code, regexec("^\\s*([A-Za-z]\\w*)\\s*=\\s*(.*\\S)\\s*$", code))[[1]]
    if (length(m) == 3L) {
      # Take the comment as whatever .sv_strip_comment() left behind: that scan IS
      # quote-aware, whereas the old sub("^[^!/]*", ...) stopped at the first '/'
      # even inside a quoted value (e.g. statesvpath='old/path'), so such a line's
      # stored comment was mangled -- and re-emitted mangled by sv_set_parm().
      comment <- substring(src, nchar(code) + 1L)   # text from the marker on
      marker <- if (grepl("^\\s*//", comment)) "//" else "!/"
      comment <- trimws(sub("^\\s*(!+/?|//)\\s*", "", comment))
      recs[[length(recs) + 1L]] <- data.frame(
        key = m[2], line = i, group = group, inst = inst,
        comment = comment, marker = marker, tail = tail, stringsAsFactors = FALSE)
    }
  }
  if (length(recs)) do.call(rbind, recs)
  else data.frame(key = character(), line = integer(), group = character(),
                  inst = integer(), comment = character(), marker = character(),
                  tail = character())
}

# Fortran namelist semantics: only the FIRST instance of a group is read, and
# within it the LAST occurrence of a repeated key wins. Return the records a
# key resolves to under those rules (>=0 rows; >1 row inside one instance is
# the deck defect 0.3 guards against).
.sv_fortran_records <- function(records, key) {
  i <- which(tolower(records$key) == tolower(key))
  if (!length(i)) return(records[0, ])
  first <- records[i[1], ]
  cand <- i[records$inst[i] == first$inst & records$group[i] == first$group]
  records[utils::tail(cand, 1), , drop = FALSE]      # last wins, as in Fortran
}


# ---- public API -------------------------------------------------------------

#' Read a SAVANNA namelist parameter file
#'
#' Parses a Fortran namelist file (`&group ... /`) into an `sv_parm` object that
#' preserves the original lines, so edits perturb only the lines they touch.
#'
#' @param path Path to the parameter file (e.g. a `simcon.prm`).
#' @return An object of class `sv_parm`: a list with `path`, `lines`, `eol`, and
#'   a `records` data frame (`key`, `line`, `group`, `comment`, `marker`).
#' @export
sv_read_parm <- function(path) {
  stopifnot(file.exists(path))
  raw <- readChar(path, file.info(path)$size, useBytes = TRUE)
  eol <- if (grepl("\r\n", raw, fixed = TRUE)) "\r\n" else "\n"
  lines <- readLines(path, warn = FALSE)
  structure(list(path = path, lines = lines, eol = eol,
                 records = .sv_index_lines(lines)),
            class = "sv_parm")
}

#' Get a parameter value by key
#'
#' @param parm An `sv_parm` object from [sv_read_parm()].
#' @param key Parameter name (case-insensitive).
#' @return The parsed value: a numeric or character vector, or `NULL` if absent.
#' @export
sv_get_parm <- function(parm, key) {
  stopifnot(inherits(parm, "sv_parm"))
  # Fortran semantics (see .sv_fortran_records): the first group block only,
  # last occurrence of the key within it -- what the model would actually read.
  rec <- .sv_fortran_records(parm$records, key)
  if (nrow(rec) == 0L) return(NULL)
  rhs <- trimws(sub("^[^=]*=\\s*", "", .sv_code_part(parm$lines[rec$line[1]])))
  .sv_parse_value(rhs)
}

#' Set (or insert) a parameter value by key
#'
#' Rewrites the single line for `key` (value reformatted, comment preserved). If
#' the key is absent and `add = TRUE`, a new line is inserted just before the
#' target group's closing `/`, matching that group's indentation. (Inserting is
#' how the run engine adds engine-gate flags the canonical deck omits, e.g.
#' `imgmt`/`mgmtfile` in `CULL.PRM`.)
#'
#' @param parm An `sv_parm` object.
#' @param key Parameter name (case-insensitive).
#' @param value New value: a numeric or character vector. Character values are
#'   single-quoted; numeric vectors are space-separated.
#' @param add If `TRUE`, insert the key when it does not already exist (default
#'   `FALSE`: a missing key is an error).
#' @param group Namelist group to insert into when adding. Defaults to the file's
#'   sole group; required if the file has more than one group and `key` is new.
#' @param comment Optional comment for an inserted line (ignored when editing an
#'   existing line, whose comment is preserved).
#' @return The updated `sv_parm` object.
#' @export
sv_set_parm <- function(parm, key, value, add = FALSE, group = NULL,
                        comment = NULL) {
  stopifnot(inherits(parm, "sv_parm"))
  i <- which(tolower(parm$records$key) == tolower(key))
  if (length(i)) {
    # W0 0.3 (SW-2): the writer used to rewrite only the FIRST match while
    # Fortran takes the LAST within the group block -- on a deck with a
    # duplicated key an R override silently no-ops. Guard: a key repeated
    # INSIDE one group instance is a deck defect -- stop and say where.
    # (Repeats across DIFFERENT &group blocks are legal; Fortran reads only
    # the first block, so we edit its last occurrence.)
    same_inst <- i[parm$records$inst[i] == parm$records$inst[i[1]] &
                     parm$records$group[i] == parm$records$group[i[1]]]
    if (length(same_inst) > 1L)
      stop("duplicate key '", key, "' in ", basename(parm$path),
           " (one &", parm$records$group[i[1]], " block, lines ",
           paste(parm$records$line[same_inst], collapse = ", "), ") -- Fortran reads ",
           "the last occurrence and any single-line edit is ambiguous. ",
           "Fix the deck (W0 0.3): delete the stale copy.", call. = FALSE)
    rec <- .sv_fortran_records(parm$records, key)
    newline <- .sv_format_line(rec$key[1], .sv_format_value(value),
                               rec$comment[1], rec$marker[1])
    # keep a terminator that shares the key's line (`nfires = 0 /`)
    if (nzchar(rec$tail[1] %||% "")) newline <- paste(newline, rec$tail[1])
    parm$lines[rec$line[1]] <- newline
    return(parm)
  }
  if (!add)
    stop("key '", key, "' not found in ", basename(parm$path),
         " (use add = TRUE to insert)", call. = FALSE)

  groups <- unique(stats::na.omit(parm$records$group))
  if (is.null(group)) {
    if (length(groups) == 1L) group <- groups[1]
    else stop("file has multiple groups (", paste(groups, collapse = ", "),
              "); specify group= to insert '", key, "'", call. = FALSE)
  }
  in_grp <- parm$records$line[parm$records$group %in% group]
  indent <- if (length(in_grp))
    sub("\\S.*$", "", parm$lines[in_grp[1]]) else ""
  newline <- paste0(indent, .sv_format_line(key, .sv_format_value(value),
                    if (is.null(comment)) NA_character_ else comment, "!/"))
  # A-2b: before the terminator the reader (and Fortran) finds
  parm$lines <- .sv_insert_in_group(parm$lines, group, newline)
  parm$records <- .sv_index_lines(parm$lines)
  parm
}

#' Write a SAVANNA namelist parameter file
#'
#' Emits the (possibly edited) lines, preserving the file's original line ending.
#' With no edits this is byte-identical to the source.
#'
#' @param parm An `sv_parm` object.
#' @param path Output path (defaults to the object's own `path`).
#' @return `path`, invisibly.
#' @export
sv_write_parm <- function(parm, path = parm$path) {
  stopifnot(inherits(parm, "sv_parm"))
  con <- file(path, open = "wb")
  on.exit(close(con))
  writeChar(paste0(paste(parm$lines, collapse = parm$eol), parm$eol),
            con, eos = NULL)
  invisible(path)
}

#' @export
print.sv_parm <- function(x, ...) {
  grp <- unique(stats::na.omit(x$records$group))
  cat(sprintf("<sv_parm> %s\n", basename(x$path)))
  cat(sprintf("  group(s): %s\n", if (length(grp)) paste(grp, collapse = ", ") else "(none)"))
  cat(sprintf("  %d keys, %d lines\n", nrow(x$records), length(x$lines)))
  invisible(x)
}
