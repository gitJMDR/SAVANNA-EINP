# =============================================================================
# savanna_mgmt.R  --  compose management-action ("cull") scenarios from R and
# drive the model end-to-end.
#
# Phase 3B SEED HELPER (throwaway).  This is deliberately minimal: it exists to
# author the management-action engine's input files (mgmt_actions.prm,
# mgmt_floor.prm, mgmt_max.prm), run a scenario, and read the per-action log
# (mgmt_actions.out) back.  It is the working sketch that the Phase 4 package
# formalises as the `sv_mgmt_*` API (see notes/08 section 15, notes/09 section 9);
# the run driver here is intentionally thin -- Phase 4 owns the isolated
# run-directory model (D-3).
#
# Engine + schema: notes/08_culling_redesign.md (section 13).  The Fortran reader
# resets every &mgmt_action field to its default before each read, so the writer
# below only emits the fields a scenario actually sets.
#
# Base R only (no dependencies) -- matches the rest of R/ and keeps the helper
# runnable on the bare MSYS2 setup that drives the model.
# =============================================================================


# ---- field schema -----------------------------------------------------------
# Maps each &mgmt_action field to how it is rendered into namelist text.
# type: "chr" -> single-quoted; "int"/"real" -> bare scalar; "intvec" -> space
# separated integers (herds=3 4); "realvec" likewise.  Order here = emit order.
.sv_mgmt_fields <- list(
  name         = "chr",
  herds        = "intvec",
  order        = "int",
  enabled      = "int",
  months       = "intvec",  # one distinct month per enabled action (A-7, notes/141)
  cadence      = "int",
  year_start   = "int",
  year_end     = "int",
  trigger      = "chr",
  trig_size    = "real",
  trig_var     = "chr",
  trig_pfg     = "intvec",
  trig_thresh  = "real",
  deadband     = "real",
  gain         = "real",
  trig_scope   = "chr",
  method       = "chr",
  target_size  = "real",
  compos_herd  = "int",
  rate         = "real",
  number       = "real",
  yfrac        = "real",
  sex          = "chr",
  age_min      = "int",
  age_max      = "int",
  series_ref   = "chr",
  area_id      = "int",
  area_mask    = "chr",
  floor        = "real",
  floor_scope  = "chr",
  cap          = "real",
  success      = "real",
  success_sd   = "real",
  disposition  = "chr",
  dest_herd    = "int",
  release_mon  = "int"
)


# ---- action constructor -----------------------------------------------------

#' Build one management action.
#'
#' Returns a named list holding only the fields you set (plus `name`); unset
#' fields fall to the engine's defaults.  Field names and meanings follow the
#' schema in `notes/12` (section 3.1) / `notes/08` section 13.3, as amended by
#' A-7 (`notes/141`) below.  `herds` and `trig_pfg` may be vectors.
#' Commonly-set fields include: `herds`, `months` (the one calendar month the
#' action fires in), `cadence` (fire every N years; `2` = biennial),
#' `year_start`/`year_end` (active calendar-year window -- offset two biennial
#' actions' `year_start` by 1 to fire in alternating years), `method`
#' (`"to_size"`, `"rate"`, `"fixed_number"`, ...), `target_size`/`rate`/`number`,
#' `cap` (absolute max removed per firing), and `success` (operational success
#' rate as a 0-1 fraction; `1` = 100%, `0.85` = 85% of the attempt actually
#' removed, drawn with SD `success_sd`).
#'
#' @section Using it in a run:
#' Give a list of actions to one run: `sv_config(mgmt = list(a, b))`. The list is
#' written into the run's own copy of the deck and **takes the place of the deck's
#' whole list**: the recorded removals of 1981 to 2025 are not in that run, and a
#' herd you do not name has none. The deck itself stays as it is. Do not write a
#' list into the shipped `parm/` with [sv_write_mgmt_actions()]: every later run
#' would be without the record. Only a free herd can lose animals (see "Fixed
#' herds"); in the deck as shipped those are the two bison herds.
#'
#' @section One month per action:
#' An action fires in one calendar month only. `months` takes a single month
#' (1-12); an enabled action listing more than one distinct month is an error
#' here, and the model refuses such a deck at start-up (exit status 1). For
#' removals in several months, write one action per month. The same month
#' written twice, or a disabled action (`enabled = 0`), is accepted, as the
#' model accepts it.
#'
#' @section Every removal needs its value:
#' An action without the value that sets its size is an error here, when the list is
#' written, when it is given to [sv_config()], and when a run is laid out (then also for a
#' list written by hand into the deck). The model itself would take a missing number as 0
#' and say nothing: `to_size` without a target removes the whole herd, as far as a cap or a
#' floor lets it.
#'
#' | `method` | value |
#' |---|---|
#' | `"to_size"`, `"to_composition"` | `target_size`, the animals to leave |
#' | `"rate"` | `rate`, the share of the herd to remove (0.2 is 20 %) |
#' | `"fixed_number"`, `"selective"` | `number`, the animals to remove |
#' | `"observed"` | `series_ref`, the file of recorded removals |
#' | any, with `trigger = "state_above"` or `"state_below"` | `trig_thresh`; the trigger sets the rate |
#' | any, with `trigger = "pop_above"` | the method's own value, and `trig_size`, the herd size above which the action removes animals |
#'
#' * A 0 written on purpose is accepted: `target_size = 0` removes the whole herd, and
#'   `trig_size = 0` holds the action back at no herd size. A target, rate or number below
#'   0 is an error.
#' * A rate is a share of the herd, from 0 to 1. A rate above 1, such as 20 written for
#'   20 %, is an error: the model would remove up to the whole herd.
#' * `year_end` before `year_start` is an error: the action would never act. The same year in
#'   both is one year.
#' * `cap = 0` is accepted, and the model reads it as no cap.
#' * A disabled action (`enabled = 0`) is not checked.
#'
#' @section Trigger scope:
#' `trig_scope` applies to the state triggers (`trigger = "state_above"` or
#' `"state_below"`). Its default, and the only value supported, is
#' `"park_wide"`: utilisation and forage are measured over the whole park, and
#' condition over the whole herd, whatever the action's area. Any other value
#' on a state trigger (for example `"in_area"`) is an error here, and the model
#' refuses it at start-up. Leave `trig_scope` out or set `"park_wide"`.
#'
#' @section Fixed herds:
#' A fixed (pinned, `ipopfix = 1`) herd follows its population file, so the
#' model removes nothing from it. At start-up the model prints one line per
#' enabled action and fixed herd it names ("mgmtaction: action ... skipped for
#' herd ...") and a count of such pairs; [sv_config()] also warns before the
#' run.
#'
#' @section When and how removals are applied:
#' * Within a month the model ages the herd (in its birth month), then applies
#'   deaths and births, and only then removals.
#' * Give a removal the calendar month and year in which it happened. A
#'   December removal in the winter of Y-1/Y belongs to year Y-1. The annual
#'   maximum (`mgmt_max.prm`) resets each January.
#' * The count methods (`fixed_number`, `selective`, and `observed` with a
#'   series of counts) spread the count over the sex and age classes in
#'   proportion to their abundance, unless the series gives a male share or
#'   the action a young fraction (`yfrac`, taken from age classes 1-2).
#' * If a class cannot supply its share, the shortfall is not moved to other
#'   classes. Whenever a count is not removed as asked (too few animals, `cap`,
#'   `success`, a floor or the annual maximum), the model prints a
#'   "count not met" line naming the action, herd, year, the count asked and
#'   the number removed.
#' * With the defaults and fractional animals (`idemostoc = 0` in the herd's
#'   population file, as for the shipped bison herds) a count is removed
#'   exactly. With whole-animal rounding on (`idemostoc = 1`) each class's
#'   removal is rounded to whole animals at random, so the total removed is
#'   not exact to the animal (it is off by a few animals in most firings).
#'
#' @section Taking young animals first (`yfrac`):
#' With `method = "to_size"` and `yfrac` from 0 to 1, that share of the removal
#' is taken from calves and yearlings (age classes 1-2) and the rest from older
#' animals, each group in proportion to the animals it holds. Left out, animals
#' are removed in proportion to the whole herd, as before.
#' * The number removed is settled first, as without `yfrac`: the target, then
#'   both limits, `success` and the floors. Only then is it shared out, so one
#'   action can hold a handling count and a share of the herd and still take
#'   young animals first.
#' * What the two limits are measured on. `cap` holds one action, each time it
#'   fires, for each herd it names; it is not a yearly total, and two actions
#'   with a cap of 300 can take 600. The share in `mgmt_max.prm` (mode 1) is a
#'   yearly total over all actions on the herd, reset each January (`observed`
#'   actions count towards it, but are held to it only with
#'   `apply_observed = 1`); it is a
#'   share of the herd in January, after that month's deaths and births and
#'   before any removal.
#' * If there are too few young animals, all of them go (all that the action may
#'   take: those in its area and above a floor set by age) and older animals make
#'   up the rest, so the number removed stays the same. With too few older
#'   animals it is the other way round. The model prints a "share of young not
#'   met" line in both cases.
#' * `mgmt_actions.out` then has up to two rows per sex: `ageclass` 1 is calves
#'   and yearlings together, 2 is older animals. Every other action, `observed`
#'   with `yfrac` included, has one row per sex, with `ageclass` 0 for all ages.
#' * The method `observed` reads `yfrac` too, but there a shortfall of young
#'   animals is not made up by older ones. With any other method, or with a
#'   state trigger, `yfrac` would do nothing, so it is refused here and by the
#'   model (unless the action is disabled).
#'
#' @examples
#'   # remove 15 % of the wood bison each February
#'   a <- sv_mgmt_action("wood_bison", herds = 2, months = 2, method = "rate",
#'                       rate = 0.15)
#'   \dontrun{
#'   # one run with this rule in place of the deck's list
#'   cfg <- sv_config(resolution = 500, horizon = 24, mgmt = list(a))
#'   }
#'
#'   # biennial cull of bison down to 400, 85% operational success
#'   sv_mgmt_action("bison_cull", herds = 1, months = 2, cadence = 2,
#'                  method = "to_size", target_size = 400, success = 0.85)
#'
#'   # two staggered biennial actions firing in alternating years
#'   a_even <- sv_mgmt_action("north", herds = 2, months = 2, cadence = 2,
#'                            year_start = 1983, method = "to_size",
#'                            target_size = 300)
#'   a_odd  <- sv_mgmt_action("south", herds = 5, months = 2, cadence = 2,
#'                            year_start = 1984, method = "to_size",
#'                            target_size = 300)
#'
#'   # down to 600, at most 300 animals, four in five of them calves or yearlings
#'   sv_mgmt_action("young_first", herds = 1, months = 2, cadence = 2,
#'                  method = "to_size", target_size = 600, cap = 300, yfrac = 0.8)
#' @param name Action label.
#' @param ... `&mgmt_action` fields to set (see `notes/12` 3.1, and the sections
#'   above for `months` and `trig_scope`); unset fields take the engine defaults.
#' @return A named list holding the set fields (an action spec).
#' @export
sv_mgmt_action <- function(name, ...) {
  a <- list(name = name, ...)
  unknown <- setdiff(names(a), names(.sv_mgmt_fields))
  if (length(unknown))
    stop("unknown &mgmt_action field(s): ", paste(unknown, collapse = ", "),
         call. = FALSE)
  .sv_check_mgmt_contract(a)
  if (is.null(a$method) && (is.null(a$trigger) || a$trigger != "always") &&
      is.null(a$series_ref))
    # not fatal -- the engine validates -- but a common omission worth flagging
    warning("action '", name, "' has no method set", call. = FALSE)
  a
}

# A-7 (notes/141), F-49 (notes/390): the contracts mgmtaction.f enforces at start-up, checked
# when an action is built or written so the deck fails in R, not in the model.
# They apply only to an enabled action (enabled != 0), as in the engine.
.sv_check_mgmt_contract <- function(action) {
  enabled <- suppressWarnings(as.numeric(action$enabled %||% 1))
  if (isTRUE(enabled[1] == 0)) return(invisible(action))
  name <- action$name %||% "(unnamed)"

  # one month per action: the engine fires an action in its first month only
  mon <- suppressWarnings(as.numeric(action$months))
  mon <- unique(mon[! is.na(mon) & mon > 0])
  if (length(mon) > 1)
    stop(sprintf(paste0("management action '%s' lists more than one month (%s): an action ",
                        "fires in one month only, so write one action per month."),
                 name, paste(mon, collapse = ", ")), call. = FALSE)

  # state triggers are measured park-wide; no other scope is implemented
  trg   <- action$trigger %||% "always"
  scope <- action$trig_scope
  if (trg[1] %in% c("state_above", "state_below") && ! is.null(scope) &&
      ! identical(sub("\\s+$", "", as.character(scope[1])), "park_wide"))
    stop(sprintf(paste0("management action '%s' has trig_scope = '%s': state triggers are ",
                        "measured over the whole park (utilization, forage) or the whole herd ",
                        "(condition), so set trig_scope = 'park_wide' or leave it out."),
                 name, scope[1]), call. = FALSE)

  # F-49 (notes/390): the share of young is read by two methods only, and a state trigger replaces the method
  yfrac <- suppressWarnings(as.numeric(action$yfrac %||% -1))[1]
  if (is.na(yfrac) || (yfrac != -1 && (yfrac < 0 || yfrac > 1 ||
                       ! trimws(action$method %||% "") %in% c("observed", "to_size") ||
                       trg[1] %in% c("state_above", "state_below"))))
    stop(sprintf(paste0("management action '%s' has yfrac = %s: the share of calves and yearlings is a ",
                        "number from 0 to 1, read by method 'to_size' or 'observed' without a state ",
                        "trigger; leave it out otherwise."), name, format(action$yfrac[1])), call. = FALSE)

  .sv_check_mgmt_value(action)
  invisible(action)
}

# I-23 (notes/481): the field that sets the size of a removal, by method, with what to write and what the
# model makes of a missing one (mgmtaction.f gives each a default of 0 and says nothing)
.sv_mgmt_values <- list(
  to_size        = list(field = "target_size", write = "target_size = the number of animals to leave (0 removes the whole herd)", missing = "take it as 0, without a word, and remove the whole herd, as far as a cap or a floor lets it"),
  to_composition = list(field = "target_size", write = "target_size = the number of animals to leave (0 removes the whole herd)", missing = "take it as 0, without a word, and remove the whole herd, as far as a cap or a floor lets it"),
  rate           = list(field = "rate",        write = "rate = the share of the herd to remove, such as 0.2 for 20 %",            missing = "take it as 0, without a word, and remove nothing"),
  fixed_number   = list(field = "number",      write = "number = the number of animals to remove",                                missing = "take it as 0, without a word, and remove nothing"),
  selective      = list(field = "number",      write = "number = the number of animals to remove",                                missing = "take it as 0, without a word, and remove nothing"),
  observed       = list(field = "series_ref",  write = "series_ref = the name of the file of recorded removals in the deck's folder", missing = "have no file to read"),
  state          = list(field = "trig_thresh", write = "trig_thresh = the level at which removals begin",                         missing = "take it as 0, without a word")
)

# I-23: a removal without its value, or with its last year before its first, is refused; so is a value below 0, as in the
# app. I-24 (notes/485): so is a rate above 1, as in the app, and the trigger pop_above without its size, which the app does
# not offer. A state trigger takes the method's place, so it needs its threshold and no rate. An action without a method, or with
# one the model does not know, is left to the model, which stops. `from`: the file it was read from, for the message.
.sv_check_mgmt_value <- function(action, from = NULL) {
  enabled <- suppressWarnings(as.numeric(action[["enabled"]] %||% 1))
  if (isTRUE(enabled[1] == 0)) return(invisible(action))
  first_of <- function(key) trimws(as.character(action[[key]] %||% ""))[1]
  number   <- function(key) suppressWarnings(as.numeric(action[[key]] %||% NA))[1]

  herds <- suppressWarnings(as.integer(action[["herds"]]))
  herds <- herds[herds %in% sv_herds()$herd]
  who   <- sprintf("%smanagement action '%s'%s", if (is.null(from)) "" else paste0(from, ": "), action[["name"]] %||% "(unnamed)",
                   if (length(herds)) sprintf(" (%s)", paste(sv_herds()$name[herds], collapse = ", ")) else "")

  state <- first_of("trigger") %in% c("state_above", "state_below")
  need  <- .sv_mgmt_values[[if (state) "state" else if (first_of("method") %in% setdiff(names(.sv_mgmt_values), "state")) first_of("method") else "none"]]
  if (! is.null(need)) {
    asks <- if (state) sprintf("trigger '%s'", first_of("trigger")) else sprintf("method '%s'", first_of("method"))
    none <- if (need$field == "series_ref") first_of("series_ref") %in% c("", NA) else ! is.finite(number(need$field))
    if (none)
      stop(sprintf("%s has no %s, which %s needs. The model would %s. Write %s.",
                   who, need$field, asks, need$missing, need$write), call. = FALSE)
    if (need$field %in% c("target_size", "rate", "number") && number(need$field) < 0)
      stop(sprintf("%s has %s = %s, which is below 0. Write %s.", who, need$field, format(number(need$field)), need$write), call. = FALSE)
    # as the package writes it, with 12 digits: a share worked out in R can be 1 but for rounding
    if (need$field == "rate" && signif(number("rate"), 12) > 1)
      stop(sprintf("%s has rate = %s, which is above 1. A rate is a share of the herd: the model would remove up to the whole herd. Write %s.",
                   who, format(number("rate"), digits = 15), need$write), call. = FALSE)
  }

  # this trigger comes before the method, whichever it is
  if (first_of("trigger") %in% "pop_above" && ! is.finite(number("trig_size")))
    stop(sprintf("%s has no trig_size, which trigger 'pop_above' needs. The model would take it as 0, without a word, and hold the action back at no herd size. Write trig_size = the herd size above which the action removes animals.",
                 who), call. = FALSE)

  years <- c(number("year_start"), number("year_end"))
  if (isTRUE(years[2] < years[1]))
    stop(sprintf("%s would never act: its last year (year_end = %s) lies before its first (year_start = %s). Write the earlier year as year_start; for one year only, write it in both.",
                 who, format(years[2]), format(years[1])), call. = FALSE)
  invisible(action)
}


# ---- namelist rendering -----------------------------------------------------

.sv_fmt_num <- function(x) {
  # compact, locale-independent number text (no scientific notation, no padding)
  trimws(formatC(x, format = "fg", digits = 12, drop0trailing = TRUE,
                 width = 1L))
}

# Coerce a namelist vector field to numeric, failing early and clearly rather than
# letting a bad entry become NA and be written as the literal token "NA".
.sv_chk_num <- function(value, key, whole = FALSE) {
  v <- suppressWarnings(as.numeric(value))
  bad <- is.na(v) & !is.na(value)
  if (any(bad) || anyNA(value))
    stop(key, " must be ", if (whole) "whole numbers" else "numeric",
         "; got \"", paste(value[is.na(v)], collapse = ", "), "\".", call. = FALSE)
  if (whole) {
    if (any(v != trunc(v)))
      stop(key, " must be whole numbers; got ",
           paste(v[v != trunc(v)], collapse = ", "), ".", call. = FALSE)
    v <- as.integer(v)
  }
  v
}

.sv_fmt_field <- function(key, value) {
  type <- .sv_mgmt_fields[[key]]
  rendered <- switch(type,
    chr     = sprintf("'%s'", value),
    int     = .sv_fmt_num(as.integer(value)),
    real    = .sv_fmt_num(as.numeric(value)),
    # A non-numeric entry used to coerce silently to NA and be written as the
    # literal token "NA" into the &mgmt_action namelist, which the Fortran reader
    # then misparses -- a late, cryptic failure. Reject it here instead.
    intvec  = paste(.sv_fmt_num(.sv_chk_num(value, key, whole = TRUE)), collapse = " "),
    realvec = paste(.sv_fmt_num(.sv_chk_num(value, key)), collapse = " ")
  )
  sprintf("%s=%s", key, rendered)
}

#' Render one action to a single `&mgmt_action ... /` namelist group.
#'
#' Checks the same contracts as [sv_mgmt_action()] (the value that sets the size of the
#' removal; years in order; one month per action; `yfrac` from 0 to 1 and only where the model reads it; a
#' state trigger's `trig_scope` is `"park_wide"`), so a hand-built action list
#' that the model would refuse fails here instead.
#' @param action An action spec from [sv_mgmt_action()].
#' @return A single `&mgmt_action ... /` namelist line (character).
#' @export
sv_format_mgmt_action <- function(action) {
  .sv_check_mgmt_contract(action)
  keys <- intersect(names(.sv_mgmt_fields), names(action))
  fields <- vapply(keys, function(k) .sv_fmt_field(k, action[[k]]), character(1))
  paste0("&mgmt_action ", paste(fields, collapse = ", "), " /")
}

#' Write a list of actions to a mgmt_actions.prm file.
#'
#' Each action is checked as in [sv_format_mgmt_action()]; if any breaks a
#' contract nothing is written.
#'
#' @inheritSection sv_mgmt_action Every removal needs its value
#' @inheritSection sv_mgmt_action One month per action
#' @inheritSection sv_mgmt_action Trigger scope
#' @inheritSection sv_mgmt_action When and how removals are applied
#' @param actions list of `sv_mgmt_action()` results (or one action).
#' @param file    output path.
#' @param header  optional comment line(s) written at the top.
#' @export
sv_write_mgmt_actions <- function(actions, file, header = NULL) {
  if (!is.null(actions$name)) actions <- list(actions)  # single action
  lines <- c(
    if (!is.null(header)) paste("!", header),
    vapply(actions, sv_format_mgmt_action, character(1))
  )
  writeLines(lines, file)
  invisible(file)
}


# I-23: the actions of a file as the model reads them: each group from &mgmt_action to the first / (or
# &end) outside quotes; what follows an ! or that / is not read. Only an ! makes a comment: a group with other text
# before it on its line is live. Returns a list of actions, every value as text; a value left empty (`rate= ,`) is
# not given. A last group that is not closed is not returned: the model drops it without a word.
.sv_read_mgmt_groups <- function(path) {
  quote <- "'[^']*'|\"[^\"]*\""
  start <- "^[^!&$]*[&$]mgmt_action\\b"
  out   <- list(); open <- FALSE
  for (line in iconv(readLines(path, warn = FALSE), "UTF-8", "UTF-8", sub = "?")) {
    if (! open) {
      if (! grepl(start, line, ignore.case = TRUE)) next
      line <- sub(start, "", line, ignore.case = TRUE)
      open <- TRUE; code <- character(); texts <- character()
    }
    # quoted texts are set aside first, so that a / , ! or = in one is no sign
    found <- regmatches(line, gregexpr(quote, line))
    regmatches(line, gregexpr(quote, line)) <- list(sprintf("<%d>", length(texts) + seq_along(found[[1]])))
    texts <- c(texts, substr(found[[1]], 2L, nchar(found[[1]]) - 1L))
    end   <- regexpr("[/!]|[&$]end\\b", line, ignore.case = TRUE)
    code  <- c(code, if (end > 0L) substr(line, 1L, end - 1L) else line)
    if (end > 0L && substr(line, end, end) != "!") {
      out  <- c(out, list(.sv_mgmt_group_fields(paste(code, collapse = " "), texts)))
      open <- FALSE
    }
  }
  out
}

# the fields of one group, with the quoted texts put back; of a repeated field the last one given counts
.sv_mgmt_group_fields <- function(code, texts) {
  at    <- gregexpr("[A-Za-z_]\\w*\\s*(\\([^)]*\\))?\\s*=", code)
  keys  <- tolower(sub("[(=[:space:]].*$", "", regmatches(code, at)[[1]]))
  given <- regmatches(code, at, invert = TRUE)[[1]][-1]
  out   <- list()
  for (i in seq_along(keys)) {
    x <- strsplit(trimws(sub(",\\s*$", "", given[i])), "\\s*,\\s*|\\s+")[[1]]
    # r*c is c, r times; 1.5D2 is 1.5E2
    x <- unlist(lapply(x, function(v) if (grepl("^[0-9]+[*]", v)) rep(sub("^[0-9]+[*]", "", v), min(as.numeric(sub("[*].*$", "", v)), 100)) else v))
    x <- ifelse(grepl("^<[0-9]+>$", x), texts[suppressWarnings(as.integer(gsub("[<>]", "", x)))], sub("^([-+0-9.]+)[dD]([-+0-9]+)$", "\\1e\\2", x))
    if (length(x) && nzchar(x[1])) out[[keys[i]]] <- if (keys[i] %in% "herds") c(out[["herds"]], x) else x
  }
  out
}

# I-23: the list of actions that the model will read from this deck (CULL.PRM's mgmtfile, with imgmt = 1) is judged as
# one written in R is. So a file written by hand, or by a `writers` function, is refused too.
.sv_check_mgmt_deck <- function(parm_dir) {
  cull <- tryCatch(sv_read_parm(file.path(parm_dir, "CULL.PRM")), error = function(e) NULL)
  if (is.null(cull) || ! isTRUE(as.integer(sv_get_parm(cull, "imgmt"))[1] == 1L)) return(invisible(0L))
  file    <- (sv_get_parm(cull, "mgmtfile") %||% "mgmt_actions.prm")[1]
  path    <- file.path(parm_dir, file)
  actions <- if (file.exists(path)) .sv_read_mgmt_groups(path)
  for (a in actions) .sv_check_mgmt_value(a, from = file)
  invisible(length(actions))
}


# ---- bound files (mgmt_floor.prm / mgmt_max.prm) -----------------------------

#' Write mgmt_floor.prm.  `floors` is a named/keyed list of per-herd MVP floors.
#' Each element is either a single number (mode 0, a total) or a data.frame with
#' columns age, female, male (mode 1, an age/sex table).  `names()` / a `herd`
#' field give the herd index.
#' @param floors Named/keyed list of per-herd floors (see above).
#' @param file Output path.
#' @param apply_observed `1` to also clamp `observed`-method removals.
#' @return `file`, invisibly.
#' @export
sv_write_mgmt_floor <- function(floors, file, apply_observed = 0L) {
  out <- c(as.character(as.integer(apply_observed)), as.character(length(floors)))
  herds <- if (!is.null(names(floors))) as.integer(names(floors)) else
           vapply(floors, function(f) as.integer(attr(f, "herd")), integer(1))
  for (i in seq_along(floors)) {
    f <- floors[[i]]; h <- herds[i]
    if (is.data.frame(f)) {
      out <- c(out, sprintf("%d 1 %d", h, nrow(f)),
               sprintf("   %d %s %s", f$age, .sv_fmt_num(f$female),
                       .sv_fmt_num(f$male)))
    } else {
      out <- c(out, sprintf("%d 0", h), sprintf("   %s", .sv_fmt_num(f)))
    }
  }
  writeLines(out, file); invisible(file)
}

#' Write mgmt_max.prm.  `maxes` is a keyed list (names = herd index); each element
#' is `c(mode, value)` -- mode 0 = absolute number/yr, mode 1 = proportion of the
#' year-start herd.
#' @param maxes Keyed list of per-herd annual-removal ceilings (see above).
#' @param file Output path.
#' @param apply_observed `1` to also clamp `observed`-method removals.
#' @return `file`, invisibly.
#' @export
sv_write_mgmt_max <- function(maxes, file, apply_observed = 0L) {
  out <- c(as.character(as.integer(apply_observed)), as.character(length(maxes)))
  herds <- as.integer(names(maxes))
  for (i in seq_along(maxes)) {
    m <- maxes[[i]]
    out <- c(out, sprintf("%d %d %s", herds[i], as.integer(m[1]),
                          .sv_fmt_num(m[2])))
  }
  writeLines(out, file); invisible(file)
}


# ---- read the per-action log ------------------------------------------------

#' Parse mgmt_actions.out into a data.frame (one row per logged removal).
#'
#' `ageclass` is 0 for all ages together; for a `to_size` action with a share of
#' young (`yfrac`), 1 is calves and yearlings together and 2 is older animals.
#' @param file Path to a `mgmt_actions.out`.
#' @return A data.frame, one row per logged removal.
#' @export
sv_read_mgmt_log <- function(file) {
  df <- utils::read.csv(file, stringsAsFactors = FALSE, strip.white = TRUE)
  names(df) <- trimws(names(df))
  for (col in c("action", "type", "sex")) if (col %in% names(df))
    df[[col]] <- trimws(df[[col]])
  df
}


# ---- drive a run ------------------------------------------------------------

#' Set imgmt in a CULL.PRM file (1 = management-action engine, 0 = legacy).
#' @param cull_prm Path to a `CULL.PRM` that already contains an `imgmt=` line.
#' @param value `1` = engine, `0` = legacy rules.
#' @return `cull_prm`, invisibly.
#' @export
sv_set_imgmt <- function(cull_prm, value = 1L) {
  ln <- readLines(cull_prm)
  i <- grep("^\\s*imgmt\\s*=", ln)
  repl <- sub("=\\s*[0-9]+", sprintf("= %d", as.integer(value)), ln[i])
  ln[i] <- repl
  writeLines(ln, cull_prm); invisible(cull_prm)
}

#' Run a management scenario end-to-end against a prepared parm deck.
#'
#' Writes the mgmt_*.prm files into `parm_dir`, switches the deck to the engine
#' (imgmt=1), and runs `exe` from `parm_dir` (so it finds svpaths.dat), returning
#' the parsed per-action log.  `out_dir` is where the model writes its outputs
#' (its svpaths `outpath`); default assumes the sibling `out/` of `parm_dir`.
#'
#' The model is launched in a child shell that `cd`s into `parm_dir` -- we do NOT
#' setwd() inside R nor capture the exe's stdout in R, because native R on this
#' Windows/MSYS setup can segfault on CWD drift + stdout redirect (notes/00).
#'
#' Thin by design -- Phase 4 replaces this with the isolated run-directory engine.
#'
#' As in [sv_run()], free elk give a warning (known flaw KF-27), kept in
#' `parm_dir/KNOWN_FLAWS.txt`. Nothing is run if a free herd would start with no animals,
#' or if the deck begins in January 2025 or later without a saved state of the month before,
#' made on its own vegetation map (see [sv_prepare_run()]).
#'
#' @inheritSection sv_mgmt_action One month per action
#' @inheritSection sv_mgmt_action When and how removals are applied
#' @param actions A list of [sv_mgmt_action()]s (or one action).
#' @param parm_dir Parameter directory to write the deck into and run from.
#' @param exe Path to the model executable.
#' @param out_dir Where the model writes outputs (default sibling `out/`).
#' @param floor,max Optional inputs for [sv_write_mgmt_floor()]/[sv_write_mgmt_max()].
#' @param header Optional comment line for `mgmt_actions.prm`.
#' @return A list: `status` (the exit code), `verdict` (the completion check
#'   [sv_run()] applies: `ok` is `TRUE` only with exit 0, a `Done!` line in
#'   `parm_dir/run.log`, and the final requested month reached; `reason` says why
#'   not), `out_dir`, and the parsed `log` (`NULL` if the run did not complete,
#'   with a warning, or if `mgmt_actions.out` is absent).
#' @export
sv_run_mgmt <- function(actions, parm_dir, exe,
                        out_dir = file.path(dirname(parm_dir), "out"),
                        floor = NULL, max = NULL, header = NULL) {
  parm_dir <- normalizePath(parm_dir, mustWork = TRUE)
  exe <- normalizePath(exe, mustWork = TRUE)
  out_dir <- normalizePath(out_dir, mustWork = FALSE)
  sv_write_mgmt_actions(actions, file.path(parm_dir, "mgmt_actions.prm"), header)
  if (!is.null(floor)) sv_write_mgmt_floor(floor, file.path(parm_dir, "mgmt_floor.prm"))
  if (!is.null(max))   sv_write_mgmt_max(max, file.path(parm_dir, "mgmt_max.prm"))
  sv_set_imgmt(file.path(parm_dir, "CULL.PRM"), 1L)
  # I-19 (notes/397): this launch does not pass through sv_prepare_run()
  .sv_check_start(parm_dir, record_dir = parm_dir)
  # I-20: a deck from 2025 on needs a state of the month before, on its own map
  .sv_check_future_start(parm_dir, parm_dir)

  if (.Platform$OS.type == "windows") {
    cmd <- sprintf('cd /d "%s" && "%s" > run.log 2>&1', parm_dir, exe)
    status <- shell(cmd)
  } else {
    cmd <- sprintf('cd "%s" && "%s" > run.log 2>&1', parm_dir, exe)
    status <- system(cmd)
  }
  # A-2: the D-187 completion rule, as sv_run() applies it -- the model's
  # console output is in parm_dir/run.log. An aborted run's action log is not
  # returned as if the scenario had finished.
  verdict <- .sv_run_verdict(status, file.path(parm_dir, "run.log"), parm_dir,
                             out_dir = out_dir)
  if (!verdict$ok) warning("sv_run_mgmt: RUN FAILED: ", verdict$reason, call. = FALSE)
  log <- file.path(out_dir, "mgmt_actions.out")
  list(status  = status,
       verdict = verdict,
       out_dir = out_dir,
       log     = if (verdict$ok && file.exists(log)) sv_read_mgmt_log(log) else NULL)
}


# ---- worked scenarios (the four notes/08 examples, as R) ---------------------
# These mirror the Fortran validation decks; sourcing this file only DEFINES
# them -- nothing runs until you call sv_run_mgmt().

#' Worked management-action example scenarios
#'
#' Returns a named list of example scenarios (each a list of [sv_mgmt_action()]s):
#' `EX1` (compound seasonal schedule), `EX2` (cross-herd state-triggered cull),
#' `AREA` (area-restricted cull), `HISTORIC` (observed replay then future rule).
#' Defining them runs nothing; pass one to [sv_run_mgmt()].
#'
#' @details
#' `EX1` and `EX2` cull bison with the method `to_composition`. In its month the
#' model compares each age and sex class of the herd with that class's share of the
#' target size and removes only the animals above it. A class that is short stays
#' short, so the herd ends at the target or below it: 6 to 11 % below in five culls
#' of a test at 500 m (the month's few natural deaths included).
#'
#' * `EX1`, plains bison: 15 bulls of age class 3 and over every October; and every
#'   second February, if there are more than 360 animals, a cull towards 310.
#' * `EX2`, plains bison and wood bison, each herd by itself: every February, if
#'   there are more than 330 animals, a cull towards 300. Then elk: in February each
#'   elk herd loses a share of its animals if all herds together ate more than 12 % of
#'   the upland grass in the season before; the share is twice the excess, and at least
#'   100 elk are left in each herd.
#'   A herd held to its population file loses none (see [sv_mgmt_action()], Fixed herds).
#'
#' The shares stand in `parm/cullcompos.prm`, one table for each bison herd. They are
#' the mix of ages and sexes that a herd with the deck's birth and death rates settles
#' to when nothing is removed (ticket F-32, notes/370): about as many bulls as cows of
#' two years and over (0.8 to 1.1 bulls a cow, by herd and set of rates). The table
#' before it, the same for both herds, had 0.36. The same target size therefore now
#' keeps more bulls and removes more cows. An action on several herds takes the table
#' of the first herd it names, unless `compos_herd` names another: write one action for
#' each herd, as `EX2` does.
#'
#' @return A named list of example action lists.
#' @export
sv_mgmt_examples <- function() list(

  # EX1: compound seasonal schedule on one herd -- fall bull harvest + biennial
  #      winter cull to a composition.
  EX1 = list(
    sv_mgmt_action("bison_fall_bulls", herds = 1, order = 1, months = 10,
                   cadence = 1, method = "selective", sex = "male",
                   age_min = 3, number = 15),
    sv_mgmt_action("bison_winter", herds = 1, order = 2, months = 2, cadence = 2,
                   trigger = "pop_above", trig_size = 360,
                   method = "to_composition", target_size = 310, floor = 50)
  ),

  # EX2: each bison herd to its own composition, THEN elk culled until prior-season upland-grass
  #      utilization <= threshold (proportional-deadband control law).
  EX2 = list(
    # one action for each herd: an action on both would cull wood bison to the plains table
    sv_mgmt_action("bison_comp_plains", herds = 1, order = 1, months = 2,
                   cadence = 1, trigger = "pop_above", trig_size = 330,
                   method = "to_composition", target_size = 300, compos_herd = 1),
    sv_mgmt_action("bison_comp_wood", herds = 2, order = 2, months = 2,
                   cadence = 1, trigger = "pop_above", trig_size = 330,
                   method = "to_composition", target_size = 300, compos_herd = 2),
    sv_mgmt_action("elk_util", herds = c(3, 4), order = 3, months = 2,
                   cadence = 1, trigger = "state_above", trig_var = "utilization",
                   trig_pfg = 1, trig_thresh = 0.10, deadband = 0.02, gain = 2,
                   method = "rate", floor = 100)
  ),

  # Area: a north-zone bison cull (area via the cullarea raster id, or an
  #       R-generated mask that overrides it).
  AREA = list(
    sv_mgmt_action("bison_north", herds = c(1, 2), area_id = 1, months = 2,
                   cadence = 1, method = "rate", rate = 0.20)
  ),

  # Historic -> future on one timeline: replay an observed removal series for the
  #       historic window, then a future rule-based action.
  HISTORIC = list(
    sv_mgmt_action("hist_elk", herds = c(3, 4), order = 1, year_start = 1983,
                   year_end = 1985, months = 2, cadence = 1, method = "observed",
                   series_ref = "removals_test.dat"),
    sv_mgmt_action("future_elk", herds = c(3, 4), order = 2, year_start = 1986,
                   year_end = 1999, months = 2, cadence = 1,
                   trigger = "pop_above", trig_size = 400, method = "to_size",
                   target_size = 400)
  )
)
