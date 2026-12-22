# =============================================================================
# pop_response.R  --  the herd birth-and-death response of a free herd
# (ipopfix = 0), written down from the Fortran (ticket E-1, stage R1).
#
#   Popinage.f 79-132  read of the pop*.prm file; yearly survival -> monthly
#                      nominal death rate (120-131)
#   popdage.f  37-51   ageing in the first birth month
#              65-121  monthly death rate of each age-sex class
#              139-217 births
#   ALINT.F            the interpolation every table goes through
#
# The model computes in single precision (REAL*4). The arithmetic here rounds
# each intermediate result to single precision (.sv_f32) in the order the
# Fortran evaluates it, so rates and multipliers match the model's REAL*4
# values rather than a double-precision version of them.
# =============================================================================



# Helpers ------------------------------------------------------------------

# round a double to the nearest single-precision (REAL*4) value
.sv_f32 <- function(x) {
  if (length(x) == 0) return(numeric(0))
  out <- readBin(writeBin(as.numeric(x), raw(), size = 4), "numeric", size = 4, n = length(x))
  out[is.na(x)] <- NA_real_
  out
}

# ALINT.F: linear interpolation in single precision. `tx`, `ty` are the x and
# y points (x ascending). Flat beyond the first and last points; otherwise the
# first segment whose right end is >= x.
.sv_alint <- function(x, tx, ty) {
  tx  <- .sv_f32(tx)
  ty  <- .sv_f32(ty)
  imx <- length(tx)
  vapply(.sv_f32(x), function(xi) {
    if (xi <= tx[1])   return(ty[1])
    if (xi >= tx[imx]) return(ty[imx])
    k <- 1L
    for (i in seq_len(imx - 1L)) {
      if (xi <= tx[i + 1L]) { k <- i; break }
    }
    # data(2,k) + (data(2,k+1)-data(2,k))/(data(1,k+1)-data(1,k))*(x-data(1,k))
    dy    <- .sv_f32(ty[k + 1L] - ty[k])
    dx    <- .sv_f32(tx[k + 1L] - tx[k])
    slope <- .sv_f32(dy / dx)
    .sv_f32(ty[k] + .sv_f32(slope * .sv_f32(xi - tx[k])))
  }, numeric(1))
}

# age-sex cell -> srvmult / death-table class (Popinage 111-119, popdage 86-94):
# 1 newborn; 2 yearling female, 3 yearling male; 4 adult female, 5 adult male
.sv_pop_class <- function(age, sex) {
  dplyr::case_when(age == 1                      ~ 1L,
                   age == 2 & sex == "female"    ~ 2L,
                   age == 2 & sex == "male"      ~ 3L,
                   age >= 3 & sex == "female"    ~ 4L,
                   .default                      = 5L)
}

# split one record (line) of list-directed input into its value tokens, up to
# the first slash. Returns list(values = character, slash = logical).
.sv_ld_record <- function(line, line_no, file) {
  line  <- gsub("\t", " ", sub("\r$", "", line))
  slash <- regexpr("/", line, fixed = TRUE)
  data  <- if (slash > 0) substr(line, 1, slash - 1) else line
  where <- sprintf("%s, line %d", basename(file), line_no)

  # the forms this reader does not implement stop it
  if (grepl("['\"]", data))
    cli::cli_abort("{where}: quoted strings are not implemented in this reader.")
  if (grepl("^\\s*,", data) || grepl(",\\s*,", data))
    cli::cli_abort("{where}: a null value (an empty field between commas, or a leading comma) is not implemented in this reader.")

  tokens <- strsplit(trimws(data), "[,[:space:]]+")[[1]]
  tokens <- tokens[nzchar(tokens)]

  # expand r*c repeat counts
  values <- unlist(lapply(tokens, function(tok) {
    if (! grepl("*", tok, fixed = TRUE)) return(tok)
    m <- regmatches(tok, regexec("^([0-9]+)\\*(.*)$", tok))[[1]]
    if (length(m) == 0)
      cli::cli_abort("{where}: cannot read the repeat form {.val {tok}}.")
    if (! nzchar(m[3]))
      cli::cli_abort("{where}: the null repeat {.val {tok}} (r* with no value) is not implemented in this reader.")
    n_rep <- as.integer(m[2])
    if (n_rep < 1)
      cli::cli_abort("{where}: repeat count must be at least 1 in {.val {tok}}.")
    rep(m[3], n_rep)
  }), use.names = FALSE)

  list(values = if (is.null(values)) character(0) else values, slash = slash > 0)
}

# convert list-directed tokens to numbers; integers must look like integers
.sv_ld_convert <- function(tokens, integer, what, file) {
  ok_int  <- "^[+-]?[0-9]+$"
  ok_real <- "^[+-]?([0-9]+\\.?[0-9]*|\\.[0-9]+)([eEdD][+-]?[0-9]+)?$"
  filled  <- ! is.na(tokens)
  bad     <- filled & ! grepl(if (integer) ok_int else ok_real, tokens)
  if (any(bad))
    cli::cli_abort("{basename(file)}: {what}: cannot read {.val {tokens[bad]}} as {if (integer) 'an integer' else 'a real'}.")
  if (integer) as.integer(tokens) else as.numeric(sub("[dD]", "e", tokens))
}

# a cursor over the file's records; each call is one Fortran READ statement
.sv_ld_reader <- function(lines, file) {
  pos <- 1L
  function(n, what, integer = FALSE) {
    tokens <- rep(NA_character_, n)
    got    <- 0L
    repeat {
      if (pos > length(lines))
        cli::cli_abort("{basename(file)}: end of file while reading {what} ({got} of {n} values read).")
      rec <- .sv_ld_record(lines[pos], pos, file)
      pos <<- pos + 1L
      take <- min(n - got, length(rec$values))
      if (take > 0) tokens[got + seq_len(take)] <- rec$values[seq_len(take)]
      got <- got + take
      # READ satisfied (rest of record skipped) or a slash ended it
      if (got == n || rec$slash) break
    }
    .sv_ld_convert(tokens, integer, what, file)
  }
}



# Reader -------------------------------------------------------------------

#' Read a herd population parameter file as the model reads it
#'
#' Reads a `pop*.prm` file (e.g. `parm/popbison.prm`) the way `Popinage.f`
#' (lines 79-132) reads it for a herd with `ipopfix = 0`: one Fortran
#' list-directed `READ` per statement, in the code's order. Comments and labels
#' in the file play no part; only the READ statements decide what is read.
#'
#' @details
#' List-directed input as implemented here: each READ starts a new line; values
#' are separated by commas and/or blanks; a slash ends the READ; a READ that
#' needs more values than a line holds continues on the next line(s); values
#' beyond what the READ needs are ignored with the rest of the line; `r*c`
#' repeats `c` `r` times. Null values (`,,`, a leading comma, `r*`) and quoted
#' strings stop the reader with an error. Integer items must be written as
#' integers.
#'
#' An item a slash leaves unfilled keeps the model's previous value; here it is
#' returned as `NA` and named in the `unfilled` element. Only `monbirth[2]` may
#' be left unfilled: the model's COMMON value is then 0 at start (uninitialised
#' COMMON), which `Popinage.f` 229 and `popdage.f` 168 treat as "no second birth
#' month". Any other unfilled item is an error.
#'
#' Values are returned as written in the file (double precision). The nominal
#' monthly death rates are computed as Popinage 123-129 does it, in single
#' precision: `1 - min(1, (srvmult[class] * surv)^(1/12))`.
#'
#' @param path Path to the population parameter file.
#' @return A list: `file`; `monbirth` (2), `mongest` (12), `congestin`,
#'   `ipopinit`, `idemostoc`; the tables `effcbrth`, `dthcondnewbrn`,
#'   `dthcondfemale`, `dthcondmale` (4 points each) and `dthebal` (2 points),
#'   each a tibble of `x`, `y`; `srvmult` (5, by class); `dthrtstd`,
#'   `pmalebrth`, `nagemx`; `schedule`, a tibble of `age` (row position, which
#'   is what the model uses), `age_label` (the first value of the row, read
#'   into a dummy and ignored by the model), `surv_female`, `surv_male`
#'   (yearly survival) and `births_per_female` (yearly); `nominal`, a tibble of
#'   `age`, `sex`, `class`, `surv_yearly`, `srvmult` and `rate_nominal` (the
#'   monthly death rate); and `unfilled`, the items a slash left unset.
#' @seealso [sv_pop_response()], [sv_gest_condition()]
#' @examples
#' \dontrun{
#' pp <- sv_read_pop_parm("parm/popbison.prm")
#' pp$effcbrth
#' }
#' @export
sv_read_pop_parm <- function(path) {
  if (! file.exists(path)) cli::cli_abort("File not found: {.file {path}}.")
  read_items <- .sv_ld_reader(readLines(path, warn = FALSE), path)

  # a (x, y) table read as ((t(i,j), i=1,2), j=1,n)
  as_table <- function(v) tibble::tibble(x = v[c(TRUE, FALSE)], y = v[c(FALSE, TRUE)])

  # the READs in Popinage order (lines 80-98)
  monbirth      <- read_items(2,  "monbirth",  integer = TRUE)
  mongest       <- read_items(12, "mongest",   integer = TRUE)
  congestin     <- read_items(1,  "congestin")
  ipopinit      <- read_items(1,  "ipopinit",  integer = TRUE)
  idemostoc     <- read_items(1,  "idemostoc", integer = TRUE)
  effcbrth      <- read_items(8,  "effcbrth")
  srvmult       <- read_items(5,  "srvmult")
  dthcondnewbrn <- read_items(8,  "dthcondnewbrn")
  dthcondfemale <- read_items(8,  "dthcondfemale")
  dthcondmale   <- read_items(8,  "dthcondmale")
  dthebal       <- read_items(4,  "dthebal")
  dthrtstd      <- read_items(1,  "dthrtstd")
  pmalebrth     <- read_items(1,  "pmalebrth")
  nagemx        <- read_items(1,  "nagemx",    integer = TRUE)

  # unfilled items: only monbirth[2] may be left to its previous value
  unfilled <- c(if (is.na(monbirth[2])) "monbirth[2]")
  required <- list(monbirth = monbirth[1], mongest = mongest, congestin = congestin,
                   ipopinit = ipopinit, idemostoc = idemostoc, effcbrth = effcbrth,
                   srvmult = srvmult, dthcondnewbrn = dthcondnewbrn,
                   dthcondfemale = dthcondfemale, dthcondmale = dthcondmale,
                   dthebal = dthebal, dthrtstd = dthrtstd, pmalebrth = pmalebrth,
                   nagemx = nagemx)
  missing_req <- names(required)[vapply(required, anyNA, logical(1))]
  if (length(missing_req) > 0)
    cli::cli_abort("{basename(path)}: a slash left {.val {missing_req}} unfilled on the first read; the model would use an undefined value.")
  if (nagemx < 2) cli::cli_abort("{basename(path)}: nagemx = {nagemx}; the model ages animals from nagemx - 1.")

  # one READ per age: ndum, survfan, survman, brthrtage (Popinage 106-108)
  rows <- lapply(seq_len(nagemx), function(a) {
    v <- read_items(4, sprintf("schedule row %d", a))
    if (anyNA(v)) cli::cli_abort("{basename(path)}: a slash left schedule row {a} unfilled.")
    v
  })
  schedule <- tibble::tibble(
    age               = seq_len(nagemx),
    age_label         = vapply(rows, `[`, numeric(1), 1),
    surv_female       = vapply(rows, `[`, numeric(1), 2),
    surv_male         = vapply(rows, `[`, numeric(1), 3),
    births_per_female = vapply(rows, `[`, numeric(1), 4)
  )

  # yearly survival -> monthly death rate, single precision (Popinage 120-131)
  nominal <-
    tidyr::expand_grid(age = seq_len(nagemx), sex = c("female", "male")) |>
    dplyr::mutate(class       = .sv_pop_class(age, sex),
                  surv_yearly = dplyr::if_else(sex == "female",
                                               schedule$surv_female[age],
                                               schedule$surv_male[age]),
                  srvmult     = srvmult[class])
  one_12   <- .sv_f32(1 / 12)                                   # 1./12.
  surv_mo  <- .sv_f32(.sv_f32(.sv_f32(nominal$srvmult) * .sv_f32(nominal$surv_yearly))^one_12)
  surv_mo  <- pmin(1, surv_mo)                                  # amin1(1., ...)
  nominal$rate_nominal <- .sv_f32(1 - surv_mo)

  list(file          = normalizePath(path, winslash = "/"),
       monbirth      = monbirth,
       mongest       = mongest,
       congestin     = congestin,
       ipopinit      = ipopinit,
       idemostoc     = idemostoc,
       effcbrth      = as_table(effcbrth),
       srvmult       = srvmult,
       dthcondnewbrn = as_table(dthcondnewbrn),
       dthcondfemale = as_table(dthcondfemale),
       dthcondmale   = as_table(dthcondmale),
       dthebal       = as_table(dthebal),
       dthrtstd      = dthrtstd,
       pmalebrth     = pmalebrth,
       nagemx        = nagemx,
       schedule      = schedule,
       nominal       = nominal,
       unfilled      = unfilled)
}



# Response -----------------------------------------------------------------

#' The birth and death response of a free herd
#'
#' Computes what `popdage.f` computes in one month for a herd with
#' `ipopfix = 0`: the monthly death rate of every age-sex class with the term
#' that set it, and the birth multiplier and births of a birth month.
#'
#' @details
#' Deaths (popdage 78-121): for each class the nominal rate (the file's
#' schedule, clamped to \[0, 1\]), the condition-table rate (`dthcondnewbrn`
#' for newborns, `dthcondfemale` for females aged 2+, `dthcondmale` for males
#' aged 2+, interpolated at `cindx`) and the energy-balance rate (`dthebal` at
#' `ebal`). The rate used is the largest of the three, clamped to \[0, 1\].
#' `term` is the one that set it: 1 nominal, 2 condition, 3 energy balance; a
#' tie goes to the nominal rate, then to condition (popdage 110-116).
#'
#' Births (popdage 187-206): multiplier = `effcbrth` interpolated at
#' `gest_cond`; births = sum over ages 2 to `nagemx` of births per female x
#' multiplier x females. `females` are the numbers after the birth-month ageing
#' (popdage 37-51), as popdage uses them.
#'
#' Expected values only: when the file sets `idemostoc = 1` the model draws
#' integer births and deaths, and when `dthrtstd > 0` it adds a yearly random
#' term to the nominal rate. This function computes with that term at 0 and
#' warns (and sets attribute `stochastic`) when the file sets either.
#'
#' Arithmetic is in single precision, as the model's.
#'
#' @param parm A list from [sv_read_pop_parm()], or a path to a population file.
#' @param cindx Condition index (vector allowed). The model's runs 0 to 1.1.
#' @param ebal Energy-balance ratio (`ebalcurr(3)`), recycled to `cindx`.
#'   Default 0.
#' @param gest_cond Condition over the gestation window (see
#'   [sv_gest_condition()]), recycled to `cindx`. Default `cindx`.
#' @param females Optional numeric vector of length `nagemx`: females by age.
#' @return A list of two tibbles. `deaths`: one row per condition x age x sex,
#'   with `cindx`, `ebal`, `age`, `sex`, `class`, `rate_nominal`,
#'   `rate_condition`, `rate_ebal`, `rate` (the monthly rate used) and `term`.
#'   `births`: one row per condition, with `cindx`, `gest_cond`, `birth_mult`
#'   and `births` (`NA` when `females` is not given).
#' @seealso [sv_read_pop_parm()], [sv_gest_condition()]
#' @examples
#' \dontrun{
#' sv_pop_response("parm/popbison.prm", cindx = c(0, 0.5, 1))$births
#' }
#' @export
sv_pop_response <- function(parm, cindx, ebal = 0, gest_cond = cindx, females = NULL) {
  if (is.character(parm)) parm <- sv_read_pop_parm(parm)
  n_c <- length(cindx)
  if (n_c == 0) cli::cli_abort("{.arg cindx} is empty.")
  ebal      <- rep_len(ebal, n_c)
  gest_cond <- rep_len(gest_cond, n_c)
  if (! is.null(females) && length(females) != parm$nagemx)
    cli::cli_abort("{.arg females} must have length nagemx = {parm$nagemx}, not {length(females)}.")

  # say so when the file asks for randomness this function leaves out
  stochastic <- c(if (parm$idemostoc == 1) "idemostoc = 1 (integer births and deaths drawn at random)",
                  if (parm$dthrtstd > 0)   "dthrtstd > 0 (a yearly random term on the nominal rate)")
  if (length(stochastic) > 0)
    cli::cli_warn(c("The file sets randomness; these are expected values with the random terms at 0:",
                    stochastic))

  # deaths: one block per condition value (popdage 80-121)
  deaths <-
    purrr::map(seq_len(n_c), ~ {
      d_female  <- .sv_alint(cindx[.x], parm$dthcondfemale$x, parm$dthcondfemale$y)
      d_male    <- .sv_alint(cindx[.x], parm$dthcondmale$x,   parm$dthcondmale$y)
      d_newborn <- .sv_alint(cindx[.x], parm$dthcondnewbrn$x, parm$dthcondnewbrn$y)
      d_ebal    <- .sv_alint(ebal[.x],  parm$dthebal$x,       parm$dthebal$y)
      parm$nominal |>
        dplyr::transmute(cindx          = cindx[.x],
                         ebal           = ebal[.x],
                         age, sex, class,
                         # dthrndyr = 0, then clamp to [0, 1] (popdage 96-98)
                         rate_nominal   = pmin(1, pmax(0, rate_nominal)),
                         # condition table by class (popdage 99-105)
                         rate_condition = dplyr::case_when(class == 1           ~ d_newborn,
                                                           class %in% c(3L, 5L) ~ d_male,
                                                           .default             = d_female),
                         rate_ebal      = d_ebal)
    }) |>
    purrr::list_rbind() |>
    # largest term, capped then clamped (popdage 106, 117-120)
    dplyr::mutate(rate = pmax(0, pmin(1, pmax(rate_nominal, rate_condition, rate_ebal))),
                  # which term set it, ties to nominal then condition (popdage 110-116)
                  term = dplyr::case_when(rate_nominal >= rate_condition & rate_nominal >= rate_ebal ~ 1L,
                                          rate_condition >= rate_ebal                                 ~ 2L,
                                          .default                                                    = 3L))

  # births (popdage 190-206), single precision, summed over ages 2..nagemx
  birth_mult <- .sv_alint(gest_cond, parm$effcbrth$x, parm$effcbrth$y)
  births     <- vapply(birth_mult, function(effci) {
    if (is.null(females)) return(NA_real_)
    total <- 0
    for (a in 2:parm$nagemx) {
      brth  <- .sv_f32(.sv_f32(.sv_f32(parm$schedule$births_per_female[a]) * effci) * .sv_f32(females[a]))
      total <- .sv_f32(total + brth)
    }
    total
  }, numeric(1))

  out <- list(deaths = deaths,
              births = tibble::tibble(cindx      = cindx,
                                      gest_cond  = gest_cond,
                                      birth_mult = birth_mult,
                                      births     = births))
  attr(out, "stochastic") <- stochastic
  out
}

#' Condition over the gestation window
#'
#' The condition `popdage.f` (152-185) feeds to the birth table in a birth
#' month: the mean of the last `nmgest` monthly condition values, where
#' `nmgest` is the number of months flagged 1 in `mongest`. Only the count of
#' flags is used, not which months they are. With no flagged month the model
#' uses 0.
#'
#' @param cond Monthly condition values, oldest first, ending with the birth
#'   month.
#' @param mongest The 12 gestation flags (e.g. `sv_read_pop_parm(f)$mongest`),
#'   or a list from [sv_read_pop_parm()].
#' @return The mean condition over the window (single precision).
#' @seealso [sv_pop_response()]
#' @examples
#' sv_gest_condition(c(0.9, 0.8, 0.7, 0.6), mongest = c(0, 1, 1, 1, rep(0, 8)))
#' @export
sv_gest_condition <- function(cond, mongest) {
  if (is.list(mongest)) mongest <- mongest$mongest
  n_mgest <- sum(mongest == 1)
  if (n_mgest == 0) return(0)
  if (length(cond) < n_mgest)
    cli::cli_abort("{.arg cond} holds {length(cond)} months; the window needs {n_mgest}.")
  # congest(1) is the birth month, congest(n) n-1 months before (popdage 152-155)
  window <- rev(utils::tail(cond, n_mgest))
  total  <- 0
  for (v in window) total <- .sv_f32(total + .sv_f32(v))
  .sv_f32(total / n_mgest)
}
