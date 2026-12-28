# =============================================================================
# inputs.R  --  authoring SAVANNA's non-namelist input files from R.
#
#   weather:    sv_read_weather / sv_write_weather / sv_make_weather
#   population: sv_read_population / sv_write_population / sv_population
#   cull data:  sv_read_cull / sv_write_cull / sv_make_cull
#
# These are the deck files the namelist I/O (parm.R) does NOT cover: the
# tab-delimited weather record, the positional conspops_*.txt population file,
# and the cull/removal series. Readers return tidy/structured R objects; writers
# emit the model's exact layout (the model reads them list-directed, so numbers
# are whitespace-tolerant but column/line ORDER is load-bearing).
#
# Base R (model-deck I/O) with tibble for the tidy weather/return shapes.
# (`%||%` is defined in run.R -- same package namespace.)
# =============================================================================

# ---- weather ----------------------------------------------------------------
# File: 3 tab-delimited lines per year -- "prec"/"tmin"/"tmax", year, 12 months.

.SV_WX_VARS <- c("prec", "tmin", "tmax")

#' Read a SAVANNA weather file
#'
#' @param path Path to a `weather*.dat` (3 tab-delimited lines per year:
#'   `prec`/`tmin`/`tmax`, year, then 12 monthly values).
#' @return A tidy tibble: `year`, `variable` (`prec`/`tmin`/`tmax`), `month`
#'   (1-12), `value`.
#' @seealso [sv_write_weather()], [sv_make_weather()]
#' @export
sv_read_weather <- function(path) {
  ln <- readLines(path, warn = FALSE)
  ln <- ln[nzchar(trimws(ln))]
  recs <- lapply(ln, function(l) {
    t <- strsplit(trimws(l), "[[:space:]]+")[[1]]
    data.frame(variable = tolower(t[1]), year = as.integer(t[2]),
               month = 1:12, value = as.numeric(t[3:14]),
               stringsAsFactors = FALSE)
  })
  tibble::as_tibble(do.call(rbind, recs))
}

#' Write a SAVANNA weather file
#'
#' @param weather A tidy weather tibble (`year`, `variable`, `month`, `value`),
#'   e.g. from [sv_read_weather()] or [sv_make_weather()].
#' @param path Output path.
#' @return `path`, invisibly.
#' @seealso [sv_read_weather()]
#' @export
sv_write_weather <- function(weather, path) {
  num <- function(x) trimws(formatC(x, format = "fg", digits = 6, drop0trailing = TRUE))
  years <- sort(unique(weather$year))
  lines <- character(0)
  for (y in years) for (v in .SV_WX_VARS) {
    r <- weather[weather$year == y & weather$variable == v, ]
    r <- r[order(r$month), ]
    if (nrow(r) != 12L)
      stop("year ", y, " variable ", v, " does not have 12 months", call. = FALSE)
    lines <- c(lines, paste(c(v, y, num(r$value)), collapse = "\t"))
  }
  writeLines(lines, path)
  invisible(path)
}

#' Generate a climate-adjusted weather file
#'
#' Applies monthly precipitation multipliers and temperature deltas to a base
#' weather record -- the simple, transparent climate-scenario lever (the
#' complement to `climchg.prm`). Adjustments may be a single number (applied to
#' all months) or a length-12 vector (per calendar month).
#'
#' @param base A base weather tibble or a path to a `weather*.dat`.
#' @param precip_mult Multiplier(s) on `prec` (default `1` = unchanged).
#' @param tmin_delta,tmax_delta Additive `degC` deltas on `tmin`/`tmax`.
#' @param years Optional subset/extent of years to keep.
#' @param out Optional output path; if given, the file is written.
#' @return The adjusted weather tibble (invisibly if `out` is written).
#' @seealso [sv_write_weather()]
#' @export
sv_make_weather <- function(base, precip_mult = 1, tmin_delta = 0,
                            tmax_delta = 0, years = NULL, out = NULL) {
  w <- if (is.character(base)) sv_read_weather(base) else base
  if (!is.null(years)) w <- w[w$year %in% years, ]
  # A length other than 1 or 12 used to index past the end and silently produce NA
  # weather values; fail early and clearly instead.
  per_month <- function(x, m, nm) {
    if (length(x) == 1L) return(x)
    if (length(x) != 12L)
      stop(nm, " must be length 1 (applied to every month) or 12 (one value per ",
           "month), not ", length(x), ".", call. = FALSE)
    x[m]
  }
  w$value <- ifelse(w$variable == "prec",
                    w$value * per_month(precip_mult, w$month, "precip_mult"),
             ifelse(w$variable == "tmin",
                    w$value + per_month(tmin_delta, w$month, "tmin_delta"),
             ifelse(w$variable == "tmax",
                    w$value + per_month(tmax_delta, w$month, "tmax_delta"),
                    w$value)))
  if (!is.null(out)) { sv_write_weather(w, out); return(invisible(w)) }
  w
}


# ---- population (conspops_*.txt) --------------------------------------------
# Positional file: nhrd; nhrd age/sex lines (5 fractions); ipopin; ihdens;
# ipopmult; hpopmult (nhrd multipliers); then a year x nhrd count matrix.
# The model reads list-directed, so trailing "//"/"/" comments are ignored
# (the slash terminates each record's read).

# Canonical EINP initial age/sex distributions (10 herds x 5 classes).
.SV_AGESEX_EINP <- rbind(
  c(.2, .05, .05, .35, .35), c(.2, .05, .05, .35, .35),       # bison N/S
  c(.15, .05, .05, .55, .2), c(.15, .05, .05, .55, .2),       # elk N/S
  c(.15, .05, .05, .40, .35), c(.15, .05, .05, .40, .35),     # deer N/S
  c(.24, .08, .06, .31, .31), c(.24, .08, .06, .31, .31),     # moose N/S
  c(.332, .166, .166, .166, .166), c(.332, .166, .166, .166, .166)) # beaver N/S

# Drop trailing "//..." or "/..." comment and split a header line into tokens.
.sv_pop_tokens <- function(l) {
  code <- sub("\\s*/.*$", "", l)
  strsplit(trimws(code), "[[:space:],]+")[[1]]
}

#' Read a SAVANNA population file
#'
#' Reads the file that holds the yearly number of every herd. **Which file a run
#' reads** is named by `hpopfile` in `simcon.prm`: in the deck as shipped that is
#' `obspops_1983-2150.dat`. The older `conspops_*.txt` files also lie in `parm/`, but
#' the model does not read them, so a change to one of them changes no run.
#'
#' A held herd follows these numbers through the whole run; a free herd takes only
#' its first number from them.
#'
#' **To scale the herds**, set both `hpopmult` (one factor a herd) and
#' `ipopmult = 1`. With `ipopmult = 0`, as shipped, the model passes the factors
#' over without a message.
#'
#' @param path Path to a population file, such as `parm/obspops_1983-2150.dat`.
#' @return An `sv_population` object: `nhrd`, `agesex` (nhrd x 5 matrix), `ipopin`,
#'   `ihdens`, `ipopmult`, `hpopmult` (length nhrd), and `counts` (a data frame of
#'   `year` plus one column per herd).
#' @seealso [sv_write_population()], [sv_population()]
#' @export
sv_read_population <- function(path) {
  ln <- readLines(path, warn = FALSE)
  ln <- ln[nzchar(trimws(ln))]
  nhrd <- as.integer(.sv_pop_tokens(ln[1])[1])
  agesex <- t(vapply(ln[2:(1 + nhrd)],
                     function(l) as.numeric(.sv_pop_tokens(l)[1:5]),
                     numeric(5), USE.NAMES = FALSE))
  i <- 2L + nhrd
  ipopin   <- as.integer(.sv_pop_tokens(ln[i])[1])
  ihdens   <- as.integer(.sv_pop_tokens(ln[i + 1L])[1])
  ipopmult <- as.integer(.sv_pop_tokens(ln[i + 2L])[1])
  hpopmult <- .sv_expand_rep(.sv_pop_tokens(ln[i + 3L]))[1:nhrd]
  mat <- ln[(i + 4L):length(ln)]
  m <- do.call(rbind, lapply(mat, function(l) {
    t <- as.numeric(strsplit(trimws(l), "[[:space:]]+")[[1]])
    t[1:(nhrd + 1L)]
  }))
  counts <- as.data.frame(m)
  names(counts) <- c("year", paste0("herd", seq_len(nhrd)))
  counts$year <- as.integer(counts$year)
  structure(list(nhrd = nhrd, agesex = agesex, ipopin = ipopin, ihdens = ihdens,
                 ipopmult = ipopmult, hpopmult = as.numeric(hpopmult),
                 counts = counts), class = "sv_population")
}

# Expand Fortran "N*v" repeats in a token vector to a flat numeric vector.
.sv_expand_rep <- function(toks) {
  as.numeric(unlist(lapply(toks, function(t)
    if (grepl("\\*", t)) {
      kv <- strsplit(t, "\\*")[[1]]; rep(kv[2], as.integer(kv[1]))
    } else t)))
}

#' Construct a population (`conspops`) specification
#'
#' Builds an `sv_population` from a `counts` table (a `year` column plus one
#' column per herd, in the canonical 10-herd order). Use it to author constant,
#' custom-trajectory, or multiplier-swept population inputs.
#'
#' @param counts A data frame: `year` plus one column per herd.
#' @param agesex An nhrd x 5 initial age/sex matrix (default: the EINP set).
#' @param ipopin `2` = yearly (default), `1` = monthly, `0` = constant (first row).
#' @param ihdens `0` = total numbers (default), `1` = densities (#/km2).
#' @param ipopmult `0`/`1` -- apply `hpopmult`.
#' @param hpopmult Per-herd multipliers (default all `1`). The 0.5x/1x/2x density
#'   sweep is `ipopmult = 1` with `hpopmult` set.
#' @return An `sv_population` object.
#' @seealso [sv_write_population()]
#' @export
sv_population <- function(counts, agesex = NULL, ipopin = 2L, ihdens = 0L,
                          ipopmult = 0L, hpopmult = NULL) {
  nhrd <- ncol(counts) - 1L
  agesex <- agesex %||% .SV_AGESEX_EINP[seq_len(nhrd), , drop = FALSE]
  if (nrow(agesex) != nhrd) stop("agesex must have ", nhrd, " rows", call. = FALSE)
  structure(list(nhrd = nhrd, agesex = agesex, ipopin = as.integer(ipopin),
                 ihdens = as.integer(ihdens), ipopmult = as.integer(ipopmult),
                 hpopmult = hpopmult %||% rep(1, nhrd), counts = counts),
            class = "sv_population")
}

#' Write a SAVANNA population (`conspops`) file
#'
#' @param pop An `sv_population` (from [sv_read_population()] or [sv_population()]).
#' @param path Output path.
#' @return `path`, invisibly.
#' @seealso [sv_population()]
#' @export
sv_write_population <- function(pop, path) {
  num <- function(x) trimws(formatC(x, format = "fg", digits = 8, drop0trailing = TRUE))
  L <- c(
    paste(pop$nhrd, "                       // nhrd"),
    apply(pop$agesex, 1L, function(r)
      paste0(paste(num(r), collapse = ","), "   // initial age/sex distribution")),
    paste(pop$ipopin,   "  // ipopin (2=year,1=month,0=constant)"),
    paste(pop$ihdens,   "  // ihdens (0=total #, 1=#/km2)"),
    paste(pop$ipopmult, "  // ipopmult (apply hpopmult)"),
    paste(paste(num(pop$hpopmult), collapse = " "), "  // hpopmult"),
    apply(pop$counts, 1L, function(r)
      paste(c(as.integer(r[1]), num(r[-1])), collapse = "\t")))
  writeLines(L, path)
  invisible(path)
}


# ---- cull / removal series --------------------------------------------------
# File: npop; population indices; flag (1=numbers,2=rates); cullfloor; cullmult;
# then year + per-pop value + per-pop male-proportion.

#' Read a SAVANNA cull/removal data file
#'
#' @param path Path to a cull data file (`cullrate_*`/`cullnum_*`).
#' @return An `sv_cull` object: `herds`, `is_rate`, `cullfloor`, `cullmult`, and
#'   `series` (a data frame: `year`, a value column per herd, and a male-prop
#'   column per herd).
#' @seealso [sv_make_cull()]
#' @export
sv_read_cull <- function(path) {
  ln <- readLines(path, warn = FALSE); ln <- ln[nzchar(trimws(ln))]
  tok <- function(l) strsplit(trimws(sub("\\s*/.*$", "", l)), "[[:space:]]+")[[1]]
  npop <- as.integer(tok(ln[1])[1])
  herds <- as.integer(tok(ln[2])[1:npop])
  is_rate <- as.integer(tok(ln[3])[1]) == 2L
  cullfloor <- as.numeric(tok(ln[4])[1:npop])
  cullmult  <- as.numeric(tok(ln[5])[1:npop])
  mat <- do.call(rbind, lapply(ln[6:length(ln)], function(l)
    as.numeric(strsplit(trimws(l), "[[:space:]]+")[[1]][1:(1 + 2 * npop)])))
  series <- as.data.frame(mat)
  names(series) <- c("year", paste0("val", seq_len(npop)), paste0("malep", seq_len(npop)))
  series$year <- as.integer(series$year)
  structure(list(herds = herds, is_rate = is_rate, cullfloor = cullfloor,
                 cullmult = cullmult, series = series), class = "sv_cull")
}

#' Write a SAVANNA cull/removal data file
#'
#' Authors a per-year removal series for a set of herds (numbers or rates),
#' matching the layout the `method='observed'` management action and the legacy
#' cull-data flag read.
#'
#' @param series A data frame: `year`, then one value column per herd, then
#'   (optionally) one male-proportion column per herd (`-1` = proportional to
#'   abundance, the default if omitted).
#' @param herds Integer herd indices the columns correspond to.
#' @param is_rate `TRUE` for proportions (flag 2), `FALSE` for absolute numbers
#'   (flag 1).
#' @param cullfloor,cullmult Per-herd floor and scalar (defaults `0` / `1`).
#' @param out Output path.
#' @return `out`, invisibly.
#' @seealso [sv_read_cull()]
#' @export
sv_make_cull <- function(series, herds, is_rate = TRUE, cullfloor = NULL,
                         cullmult = NULL, out) {
  np <- length(herds)
  num <- function(x) trimws(formatC(x, format = "fg", digits = 8, drop0trailing = TRUE))
  vcols <- setdiff(names(series), "year")
  if (length(vcols) == np) {                       # values only -> add malep = -1
    for (h in seq_len(np)) series[[paste0("malep", h)]] <- -1
    vcols <- setdiff(names(series), "year")
  }
  cullfloor <- cullfloor %||% rep(0, np)
  cullmult  <- cullmult  %||% rep(1, np)
  L <- c(
    paste(np, "       /npop"),
    paste(paste(herds, collapse = " "), "   /population indices"),
    paste(if (is_rate) 2L else 1L, "       /1=numbers, 2=rates"),
    paste(paste(num(cullfloor), collapse = " "), "  /cullfloor"),
    paste(paste(num(cullmult),  collapse = " "), "  /cullmult"),
    apply(series, 1L, function(r)
      paste(c(as.integer(r[["year"]]), num(r[vcols])), collapse = "\t")))
  writeLines(L, out)
  invisible(out)
}


# ---- climate change (climchg.prm) -------------------------------------------
# Positional file: flag; 12 precip multipliers; 12 tmin deltas; 12 tmax deltas.

#' Write a climate-change adjustment file (`climchg.prm`)
#'
#' Authors the model's built-in climate lever: a monthly precipitation multiplier
#' and monthly tmin/tmax deltas applied on top of the weather record. Each
#' argument is a single number (all months) or a length-12 vector.
#'
#' @param precip_mult Monthly precip multiplier(s) (default `1` = unchanged).
#' @param tmin_delta,tmax_delta Monthly temperature deltas, degC (default `0`).
#' @param on Enable (`TRUE`, flag 1) or disable (`FALSE`, flag 0) the adjustment.
#' @param out Output path (a `climchg.prm`).
#' @return `out`, invisibly.
#' @seealso [sv_make_weather()]
#' @export
sv_write_climate <- function(precip_mult = 1, tmin_delta = 0, tmax_delta = 0,
                             on = TRUE, out) {
  num <- function(x) trimws(formatC(x, format = "fg", digits = 6, drop0trailing = TRUE))
  fld <- function(x) if (length(x) == 1L) paste0("12*", num(x)) else paste(num(x), collapse = " ")
  writeLines(c(
    paste0(if (on) "1" else "0", "/ flag to switch on (1) or off (0)"),
    paste0(fld(precip_mult), " / multiplier on precip by month"),
    paste0(fld(tmin_delta),  " / change to tmin by month"),
    paste0(fld(tmax_delta),  " / change to tmax by month")), out)
  invisible(out)
}
