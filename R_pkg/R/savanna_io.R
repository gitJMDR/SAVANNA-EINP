# =============================================================================
# savanna_io.R  --  read & tidy SAVANNA ver5c ASCII ".out" outputs (base R only)
#
# Part of the Phase 3 output post-processor. The Fortran model is unchanged; this
# layer converts the native wide ".out" reports into R-friendly forms:
#   * read_savanna_table() : one wide .out file  -> wide data.frame
#   * savanna_tidy()       : one wide .out file  -> tidy long data.frame
#   * savanna_run_to_tidy(): a whole run folder  -> per-file + combined long CSVs
#
# Tidy columns: scenario, seed, file, <month/week/year>, variable, value.
# `variable` is the native column label with whitespace stripped; for herd-indexed
# files (pop, ratios, ...) the trailing herd index is replaced by the herd name
# from consume.prm (e.g. "Popsz-1" -> "Popsz-PlainsBison"). `scenario` and `seed`
# let results from multiple runs be row-bound and compared. The native wide files
# are left untouched.
#
# No external packages required (works on a bare R install).
# =============================================================================


# ---- file registry ----------------------------------------------------------
# Output files that are NOT regular comma-delimited time-series tables: prose
# reports, histograms, the space-delimited per-cell dump, timing, location
# reference text, or files that are empty unless a feature is on. The tidy
# driver skips these (with a note) rather than forcing them into the long
# schema. (Several are handled by other parts of Phase 3: the spatial dump
# nppcell.out and the image*.img stacks are P3-3; provenance is P3-4.)
SAVANNA_NONTABULAR <- c(
  "consrpt.out", "diagrpt.out", "prtreekill.out", "treekilltot.out",
  "wdybio.out", "conhisto.out", "upmx.out",
  "locs.out", "dlocs.out", "nppcell.out",
  "runtime.out", "anmask.out", "consfrc.out", "debug.out",
  "diagfire.out", "diversity.out", "error.out"
)

# Tables with a reader of their own, which the tidy driver and sv_load() leave
# to it (they are not month/week/year tables): the audit ledgers of A-13/A-14,
# read with sv_read_ledger(). Unlike SAVANNA_NONTABULAR they are still scanned
# for overflowed fields (A-5) as tables.
SAVANNA_OWN_READER <- c("ledger_c.out", "ledger_n.out", "ledger_w.out")

# Files whose value columns end in a herbivore-herd index (1..nherd): the
# trailing number is resolved to the herd name from consume.prm (see
# savanna_read_herds). Mirrors group_axis=="herd" in savanna_files.csv. Diet
# files are excluded -- their columns are plant species grouped by herd, not a
# simple trailing herd index.
SAVANNA_HERD_FILES <- c("pop.out", "ratios.out", "enbudgt.out",
                        "intake.out", "forage.out", "herdledger.out")


# ---- overflowed fields ------------------------------------------------------
# A-5: when a value is too wide for its Fortran format the model prints the
# field as asterisks ("*******"). The tidy loader reads such a field as NA
# without a word, so a run carrying one looks finished and clean. This finds
# them in a run's native .out files: a run of two or more "*" that does not
# touch a letter. Column labels are not hits: where a two-digit herd index
# overflows a one-digit label the model prints a single "*" against the label
# ("Cond- *", "Conges*", "Kill1-*"). Returns one row per file with at least
# one overflowed field: file, first_line, n_fields, n_lines, and tabular
# (FALSE for the prose reports in SAVANNA_NONTABULAR, which the loader skips).
# Cheap: a file is split into lines only if its raw bytes contain "**".
.sv_scan_overflow <- function(out_dir, files = NULL) {
  empty <- data.frame(file = character(), first_line = integer(), n_fields = integer(),
                      n_lines = integer(), tabular = logical(), stringsAsFactors = FALSE)
  fs <- list.files(out_dir, pattern = "\\.out$", full.names = TRUE)
  if (! is.null(files)) fs <- fs[basename(fs) %in% files]
  rows <- lapply(fs, function(f) {
    n <- file.size(f)
    if (is.na(n) || n == 0) return(NULL)
    # quick test on the bytes; most files have no "**" at all
    if (! length(grepRaw("**", readBin(f, "raw", n), fixed = TRUE))) return(NULL)
    # some prose reports carry NUL bytes (diagrpt.out)
    ln    <- readLines(f, warn = FALSE, skipNul = TRUE)
    m     <- gregexpr("(?<![A-Za-z*])\\*{2,}(?![A-Za-z*])", ln, perl = TRUE)
    n_hit <- vapply(m, function(x) sum(x > 0L), integer(1))
    if (! any(n_hit > 0L)) return(NULL)
    data.frame(file = basename(f), first_line = which(n_hit > 0L)[1],
               n_fields = sum(n_hit), n_lines = sum(n_hit > 0L),
               tabular = ! (basename(f) %in% SAVANNA_NONTABULAR),
               stringsAsFactors = FALSE)
  })
  rows <- rows[! vapply(rows, is.null, logical(1))]
  if (! length(rows)) return(empty)
  do.call(rbind, rows)
}

# One line per file of a .sv_scan_overflow() result, for messages.
.sv_overflow_text <- function(hits) {
  sprintf("%s: %d overflowed field(s) (asterisks) on %d line(s), first at line %d",
          hits$file, hits$n_fields, hits$n_lines, hits$first_line)
}

# Stop if any of `paths` (.out files a reader is about to parse) holds an
# overflowed field, naming each file, its count and first line. Used by every
# reader that would otherwise turn the field into a silent NA.
.sv_stop_on_overflow <- function(paths) {
  paths <- paths[file.exists(paths)]
  by_dir <- split(basename(paths), dirname(paths))
  hits <- lapply(names(by_dir), function(d) .sv_scan_overflow(d, files = by_dir[[d]]))
  hits <- do.call(rbind, hits)
  if (is.null(hits) || ! nrow(hits)) return(invisible(NULL))
  stop("unreadable output field(s) in ", paste(unique(dirname(paths)), collapse = ", "),
       " -- ", paste(.sv_overflow_text(hits), collapse = "; "),
       ". The model printed asterisks where a value was too wide for its ",
       "format; reading would turn each into a missing value (A-5).", call. = FALSE)
}

# The A-5 rule on a run's output folder: an overflowed field in a file the
# tidy loader reads fails the run (list(ok, reason), as .sv_run_verdict()
# returns); one in a prose report only warns (once, naming every such file),
# since nothing reads it as data. A missing folder is not judged here.
.sv_overflow_check <- function(out_dir, warn = TRUE) {
  ok <- list(ok = TRUE, reason = "")
  if (is.null(out_dir) || ! dir.exists(out_dir)) return(ok)
  hits  <- .sv_scan_overflow(out_dir)
  prose <- hits[! hits$tabular, , drop = FALSE]
  tab   <- hits[hits$tabular, , drop = FALSE]
  if (warn && nrow(prose))
    warning("overflowed field(s) in prose report(s), which the tidy loader does not read ",
            "(the run is not failed for them): ",
            paste(.sv_overflow_text(prose), collapse = "; "), call. = FALSE)
  if (! nrow(tab)) return(ok)
  list(ok = FALSE,
       reason = paste0("unreadable output field(s) -- ",
                       paste(.sv_overflow_text(tab), collapse = "; "),
                       "; the tidy loader would read each as a missing value (A-5)"))
}


# ---- helpers ----------------------------------------------------------------

# Detect the leading date/run columns from the header tokens.
# Returns a character vector of canonical prefix names, or NULL if the file is
# not a recognized standard table.
.savanna_detect_prefix <- function(header_tokens) {
  toks <- tolower(trimws(header_tokens))
  toks <- toks[nzchar(toks)]
  if (length(toks) == 0) return(NULL)
  if (toks[1] == "month") {
    if (length(toks) >= 2 && toks[2] == "week") return(c("month", "week", "year"))
    return(c("month", "year"))
  }
  if (toks[1] == "run") return(c("run", "year"))
  if (toks[1] == "date") return("date")
  NULL
}

# Read iseed from a simcon.prm (the model's random-number seed). Returns an
# integer, or NA if not found. Used so the post-processor can stamp the seed
# automatically.
savanna_read_iseed <- function(simcon_path) {
  if (!file.exists(simcon_path)) return(NA_integer_)
  ln <- grep("^\\s*iseed\\s*=", readLines(simcon_path, warn = FALSE),
             ignore.case = TRUE, value = TRUE)
  if (!length(ln)) return(NA_integer_)
  m <- regmatches(ln[1], regexpr("=\\s*-?[0-9]+", ln[1]))
  if (!length(m)) return(NA_integer_)
  as.integer(sub("=\\s*", "", m))
}

# Read the herbivore-herd names from consume.prm, in order (index 1..nherd).
# consume.prm lists them as  'PlainsBison'  // hbname -- ... Herd 1  (etc.).
# Returns a character vector (herds[i] = name of herd i), or character(0).
savanna_read_herds <- function(consume_path) {
  if (is.null(consume_path) || !file.exists(consume_path)) return(character(0))
  hb <- grep("hbname", readLines(consume_path, warn = FALSE),
             ignore.case = TRUE, value = TRUE)
  nm <- regmatches(hb, regexpr("'[^']+'", hb))
  gsub("'", "", nm)
}

# For herd-indexed files, replace the trailing herd index in each
# (whitespace-stripped) variable label with the herd name, e.g.
# "Popsz-1" -> "Popsz-PlainsBison", "Dens-2" -> "Dens-WoodBison",
# "Conges1" -> "Conges-PlainsBison". Non-herd files (or labels without a valid
# trailing index) are returned unchanged.
.savanna_herdify <- function(labels, file, herds) {
  if (!length(herds) || !(file %in% SAVANNA_HERD_FILES)) return(labels)
  rx <- regexpr("[0-9]+$", labels)
  hit <- rx > 0L
  idx <- rep(NA_integer_, length(labels))
  if (any(hit)) idx[hit] <- as.integer(regmatches(labels, rx))
  stem <- sub("[-_]*[0-9]+$", "", labels)
  # D-100: the model writes the herd index into an i1 field, so index 10 overflows
  # to "*" and never matched the digit rule -- herd 10's columns stayed labelled
  # "...-*" in the tidy output. With a 10-herd deck "*" is unambiguous; with more
  # than 10 herds several indices would collide on "*", so leave those alone.
  star <- !hit & grepl("\\*$", labels)
  if (any(star) && length(herds) == 10L) {
    idx[star] <- 10L
    stem[star] <- sub("[-_]*\\*$", "", labels[star])
  }
  ok <- !is.na(idx) & idx >= 1L & idx <= length(herds)
  out <- labels
  out[ok] <- paste0(stem[ok], "-", herds[idx[ok]])
  out
}


# ---- wide reader ------------------------------------------------------------

# Read one standard SAVANNA .out table into a wide data.frame.
# Prefix columns (month/week/year or run/year) become integers; value columns
# become numeric. Attributes "prefix" and "value_cols" record the column roles.
read_savanna_table <- function(path) {
  # A-8L: herdledger.out is long by herd (year, month, herd, ...), not a wide
  # month table, so its own reader lays it out wide ("<column>-<herd>")
  if (basename(path) == "herdledger.out") return(.sv_ledger_wide(path))
  lines <- readLines(path, warn = FALSE)
  lines <- lines[nzchar(trimws(lines))]
  if (length(lines) < 2L) stop("no data rows in ", basename(path))

  hdr <- trimws(strsplit(lines[1L], ",", fixed = TRUE)[[1]])
  prefix <- .savanna_detect_prefix(hdr)
  if (is.null(prefix))
    stop("unrecognized header (not a standard time/run table): ", basename(path))

  body <- lines[-1L]

  # ROBUSTNESS (S57, notes/71): some legacy Fortran headers spill onto a 2nd
  # physical line when the label list exceeds the format's repeat count (e.g.
  # bio*, biom3, enbudgt, shrubsiz). That continuation leaks into the body as a
  # row whose first field is a label, not a number. Standard tables always lead
  # with an integer month or a numeric date, so drop any body rows whose first
  # field is non-numeric rather than parse them into an all-NA "data" row.
  .first_numeric <- function(s) {
    f <- trimws(sub(",.*$", "", s))
    suppressWarnings(!is.na(as.numeric(f)))
  }
  body <- body[vapply(body, .first_numeric, logical(1))]
  if (!length(body)) stop("no numeric data rows in ", basename(path))

  m <- utils::read.table(text = body, sep = ",", header = FALSE, fill = TRUE,
                  strip.white = TRUE, na.strings = c("", "NA"),
                  colClasses = "character", comment.char = "", quote = "")

  # The Fortran formats end with a trailing comma -> a final all-NA column.
  # Drop any trailing all-NA columns.
  while (ncol(m) > 0L && all(is.na(m[[ncol(m)]]))) m[[ncol(m)]] <- NULL
  # Drop trailing empty header tokens (same trailing-comma artifact).
  while (length(hdr) > 0L && !nzchar(hdr[length(hdr)])) hdr <- hdr[-length(hdr)]

  ncols <- ncol(m)
  if (ncols == 0L) stop("no columns after parsing ", basename(path))

  # Align header length to data width.
  if (length(hdr) < ncols) hdr <- c(hdr, paste0("V", (length(hdr) + 1L):ncols))
  if (length(hdr) > ncols) hdr <- hdr[seq_len(ncols)]

  # ROBUSTNESS (S57, notes/71): guard a header that over-counts the prefix. Only
  # 'Month,Week,Year' can over-count -- some writers (predator, diagpred pre-fix)
  # emit month,nyear (2 cols) of data under the iprweek-adaptive 3-col header,
  # which shifts every value label. Trust the DATA: the week column is an integer
  # week number, so if data col 3 is not all-integer there is no week -> the
  # prefix is really month,year. (Don't shrink element-wise: dropping 'year'
  # would wrongly leave 'month,week'.)
  if (identical(prefix, c("month", "week", "year")) && ncols >= 3L) {
    v3 <- suppressWarnings(as.numeric(m[[3L]]))
    if (anyNA(v3) || any(v3 != round(v3))) prefix <- c("month", "year")
  }

  np <- length(prefix)
  if (ncols <= np) stop("no value columns in ", basename(path))

  names(m) <- hdr
  names(m)[seq_len(np)] <- prefix

  for (j in seq_len(np)) m[[j]] <- suppressWarnings(as.integer(m[[j]]))
  for (j in (np + 1L):ncols) m[[j]] <- suppressWarnings(as.numeric(m[[j]]))

  attr(m, "prefix") <- prefix
  attr(m, "value_cols") <- names(m)[(np + 1L):ncols]
  m
}


# ---- tidy (long) ------------------------------------------------------------

# Base stems of the per-block (area-of-interest) output files. The model, when
# iblockout=1, additionally writes <stem>_<label>.out (e.g. biocons_North.out)
# alongside the whole-park <stem>.out. See notes/07 "Per-block outputs".
SAVANNA_BLOCK_STEMS <- c("biocons", "nppcons", "biom1", "biom2", "biom3",
                         "decomp", "pptsnfire")

# Split a filename into its base file + block label. A per-block sibling
# "<stem>_<label>.out" -> list(file="<stem>.out", block="<label>"); any other
# file -> list(file=<unchanged>, block="all"). This lets block rows share the
# base file's dictionary entry and be faceted by `block`.
.savanna_blockify <- function(file) {
  stem <- sub("\\.out$", "", file)
  for (b in SAVANNA_BLOCK_STEMS) {
    pre <- paste0(b, "_")
    if (startsWith(stem, pre)) {
      return(list(file = paste0(b, ".out"),
                  block = substring(stem, nchar(pre) + 1L)))
    }
  }
  list(file = file, block = "all")
}

# Convert one .out file to a tidy long data.frame:
#   scenario, seed, file, block, <prefix cols>, variable, value
# `variable` is the native header label with all whitespace removed (e.g.
# "Popsz- 1" -> "Popsz-1"). For herd-indexed files the trailing herd index is
# replaced by the herd name from consume.prm (e.g. "Popsz-1" -> "Popsz-PlainsBison");
# pass `herds` from savanna_read_herds(). For per-block sibling files
# (biocons_North.out etc.) `file` is set to the base name and `block` to the
# area label; all other files get block="all".
# A-5: an overflowed (asterisk) field in the file is an error. sv_load() and
# savanna_run_to_tidy() check their whole set of files first and pass
# check_overflow = FALSE, so a file is not scanned twice.
savanna_tidy <- function(path, scenario = "unnamed", seed = NA_integer_,
                         file = basename(path), herds = character(0),
                         check_overflow = TRUE) {
  if (check_overflow) .sv_stop_on_overflow(path)
  w <- read_savanna_table(path)
  prefix <- attr(w, "prefix")
  vcols  <- attr(w, "value_cols")
  nr <- nrow(w); nv <- length(vcols)
  if (nr == 0L || nv == 0L) return(NULL)

  bl    <- .savanna_blockify(file)
  file  <- bl$file
  block <- bl$block

  # An "<scenario>_sspNNN" label (from the SSP climate ensemble) is split into a
  # clean `scenario` + an `ssp` column; ordinary runs are untouched.
  ssp <- NA_character_
  m <- regmatches(scenario, regexec("^(.+)_(ssp[0-9]{3})$", scenario))[[1]]
  if (length(m) == 3L) { scenario <- m[2L]; ssp <- m[3L] }

  idx <- w[rep(seq_len(nr), times = nv), prefix, drop = FALSE]
  rownames(idx) <- NULL
  vlab <- gsub("[[:space:]]+", "", vcols)        # "Popsz- 1" -> "Popsz-1"
  vlab <- .savanna_herdify(vlab, file, herds)    # -> "Popsz-PlainsBison" (herd files)

  out <- data.frame(
    scenario = scenario,
    seed     = seed,
    file     = file,
    block    = block,
    idx,
    variable = rep(vlab, each = nr),
    value    = unlist(w[vcols], use.names = FALSE),
    stringsAsFactors = FALSE,
    row.names = NULL
  )
  if (!is.na(ssp)) out$ssp <- ssp                # SSP tag for climate-ensemble runs
  out
}


# ---- column dictionary ------------------------------------------------------

# Best-effort structural hint: pull a trailing integer index off a column label
# (e.g. "Popsz- 1" -> 1, "Flow 1" -> 1, "Haze1" -> 1). Returns NA when there is
# no trailing integer. This is only a HINT for filling the dictionary by hand;
# it is deliberately NOT authoritative, because some trailing digits are part of
# a pool name (e.g. "metabc1"/"metabc2" are distinct SOM pools, not group #1/#2).
.savanna_index_hint <- function(labels) {
  rx <- regexpr("[0-9]+\\s*$", labels)
  out <- rep(NA_integer_, length(labels))
  hit <- rx > 0L
  if (any(hit)) out[hit] <- as.integer(trimws(regmatches(labels, rx)))
  out
}

# Build the (file, variable) catalog seen in a set of tidy frames -- the skeleton
# of the column dictionary. `group_index_hint` and `variable_stem` are parsing
# hints to make hand-filling `group`/`units`/`description` easier (those
# human-readable fields are filled against the author's output documentation;
# see R/README.md).
savanna_column_catalog <- function(tidy_list) {
  rows <- lapply(names(tidy_list), function(f) {
    vars <- unique(tidy_list[[f]]$variable)
    data.frame(file = f, variable = vars, stringsAsFactors = FALSE)
  })
  cat_df <- do.call(rbind, rows)
  cat_df$group_index_hint <- .savanna_index_hint(cat_df$variable)
  cat_df$variable_stem <- trimws(sub("[-_]*[0-9]+$", "", cat_df$variable))
  cat_df$group <- ""         # to fill: herd/species/pool/facet name
  cat_df$units <- ""         # to fill
  cat_df$description <- ""    # to fill (aligned to author's Report Part 2)
  rownames(cat_df) <- NULL
  cat_df
}

# Join a filled column dictionary onto a tidy frame, adding group/units/
# description columns. Unmatched (file,variable) pairs keep NA for those fields;
# the raw `variable` label is always retained.
savanna_apply_dict <- function(tidy_df, dict) {
  if (is.character(dict)) dict <- utils::read.csv(dict, stringsAsFactors = FALSE)
  keep <- intersect(c("file", "variable", "group", "units", "description"),
                    names(dict))
  merge(tidy_df, dict[, keep, drop = FALSE],
        by = intersect(c("file", "variable"), keep), all.x = TRUE, sort = FALSE)
}


# ---- run driver -------------------------------------------------------------

# Standardize a per-file tidy frame to the common month/week/year schema used
# for the combined time-series CSV. Files without a `week` column get week=NA.
# Non-month-prefixed files (run/year, date) are returned NULL (kept per-file
# only).
.savanna_standardize_month <- function(t) {
  if (!"month" %in% names(t)) return(NULL)
  if (!"week" %in% names(t)) t$week <- NA_integer_
  if (!"year" %in% names(t)) return(NULL)
  if (!"block" %in% names(t)) t$block <- "all"
  cols <- c("scenario", "seed", "file", "block", "month", "week", "year",
            "variable", "value")
  if ("ssp" %in% names(t)) cols <- append(cols, "ssp", after = 2L)  # keep SSP tag
  t[, cols]
}

# Process every .out file in `run_dir`:
#   * writes <name>_tidy.csv for each recognized table (native prefix preserved)
#   * writes all_timeseries_tidy.csv = row-bound month/week/year family
# Returns an invisible list(written=, skipped=, combined_rows=).
savanna_run_to_tidy <- function(run_dir,
                                scenario = "unnamed",
                                seed = NA_integer_,
                                out_dir = file.path(run_dir, "tidy"),
                                simcon_path = NULL,
                                consume_path = NULL,
                                combined = TRUE,
                                verbose = TRUE) {
  if (is.na(seed) && !is.null(simcon_path)) seed <- savanna_read_iseed(simcon_path)
  # Herd names for herd-indexed files: from consume.prm (next to simcon.prm).
  if (is.null(consume_path) && !is.null(simcon_path)) {
    cp <- file.path(dirname(simcon_path), "consume.prm")
    if (file.exists(cp)) consume_path <- cp
  }
  herds <- savanna_read_herds(consume_path)

  outs <- list.files(run_dir, pattern = "\\.out$", full.names = TRUE)
  # A-5: an overflowed (asterisk) field in a table it reads would be written
  # as a silent NA -- refuse it, before anything is written
  .sv_stop_on_overflow(outs[! (basename(outs) %in% SAVANNA_NONTABULAR)])
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

  written <- character(); skipped <- character()
  month_family <- list(); all_tidy <- list()

  for (p in outs) {
    f <- basename(p)
    if (f %in% SAVANNA_NONTABULAR) { skipped <- c(skipped, f); next }
    if (f %in% SAVANNA_OWN_READER) {
      skipped <- c(skipped, paste0(f, "  [read with sv_read_ledger()]")); next
    }
    t <- tryCatch(savanna_tidy(p, scenario, seed, herds = herds, check_overflow = FALSE),
                  error = function(e) { attr(e, "msg") <- conditionMessage(e); e })
    if (inherits(t, "error")) {
      skipped <- c(skipped, paste0(f, "  [", conditionMessage(t), "]")); next
    }
    if (is.null(t) || nrow(t) == 0L) { skipped <- c(skipped, paste0(f, "  [empty]")); next }

    csv <- file.path(out_dir, sub("\\.out$", "_tidy.csv", f))
    utils::write.csv(t, csv, row.names = FALSE)
    written <- c(written, basename(csv))
    all_tidy[[f]] <- t

    s <- .savanna_standardize_month(t)
    if (!is.null(s)) month_family[[f]] <- s
  }

  # Column catalog (dictionary scaffold) for this run.
  if (length(all_tidy)) {
    utils::write.csv(savanna_column_catalog(all_tidy),
                     file.path(out_dir, "column_catalog.csv"), row.names = FALSE)
    written <- c(written, "column_catalog.csv")
  }

  combined_rows <- 0L
  if (combined && length(month_family)) {
    big <- do.call(rbind, month_family)
    rownames(big) <- NULL
    utils::write.csv(big, file.path(out_dir, "all_timeseries_tidy.csv"),
                     row.names = FALSE)
    written <- c(written, "all_timeseries_tidy.csv")
    combined_rows <- nrow(big)
  }

  if (verbose) {
    message(sprintf("scenario=%s  seed=%s  herds=%s", scenario,
                    if (is.na(seed)) "NA" else seed,
                    if (length(herds)) length(herds) else "none (no consume.prm)"))
    message(sprintf("  wrote %d CSV(s) to %s", length(written), out_dir))
    message(sprintf("  combined time-series rows: %d", combined_rows))
    message(sprintf("  skipped %d file(s): %s", length(skipped),
                    paste(skipped, collapse = ", ")))
  }
  invisible(list(written = written, skipped = skipped, combined_rows = combined_rows))
}
