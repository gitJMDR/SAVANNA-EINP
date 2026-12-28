# =============================================================================
# run_is.R  --  I-7 (notes/453): the tables, figures, reports and prints of runs
# say which herds were free and which were held, and what must not be read from
# them. Without the words: the tidy/ files and GeoTIFFs of a run folder (its
# MANIFEST.dcf says it), the herd ledger (its column `fixed`), the tables of runs
# of sv_run_ensemble() and sv_run_scenarios() (their data has it), and the
# results of sensitivity and calibration.
#
# The app does so since I-6, from .sv_app_run_facts(). In R a result is a table
# that the user filters, binds to others and draws, so the words travel in it:
# sv_load() writes them to a text column, `run_is`. An attribute would not do:
# binding the tables of two runs keeps the first one's only.
# =============================================================================

# One run in one line, as at the foot of the app's figures: free and held herds,
# grid, years, and the known flaws that limit it. `run_dir` is a run folder or
# its outputs' folder; what neither manifest nor kept deck says is "not recorded".
.sv_run_is <- function(run_dir) {
  facts <- tryCatch(.sv_app_run_facts(.sv_app_run_dir(run_dir)), error = function(e) NULL)
  if (is.null(facts)) return("free and held herds not recorded.")
  if (! length(facts$limits)) return("free and held herds not recorded.")
  gsub("\n", " ", .sv_app_caption(list(facts), width = 10000L), fixed = TRUE)
}

.SV_NOT_RECORDED <- paste("Not recorded in this table: which herds were free or held, the grid and the years.",
                          "Tables read with sv_load() say it in their column run_is.")

# The lines for a table of one or more runs: one for each kind of run, with the
# names of its scenarios when there is more than one kind. Three in full; the
# rest by name, with every known flaw that limits them.
.sv_run_is_lines <- function(data) {
  if (! is.data.frame(data) || ! "run_is" %in% names(data)) return(.SV_NOT_RECORDED)
  scenario <- if ("scenario" %in% names(data)) as.character(data$scenario) else rep("", nrow(data))
  kinds    <- unique(data.frame(scenario, run_is = as.character(data$run_is)))
  kinds    <- kinds[! is.na(kinds$run_is), ]
  if (! nrow(kinds)) return(.SV_NOT_RECORDED)
  by_kind  <- split(kinds$scenario, factor(kinds$run_is, unique(kinds$run_is)))
  if (length(by_kind) == 1L) lines <- names(by_kind)
  else {
    named <- vapply(by_kind, function(x) paste0(paste(utils::head(x, 3L), collapse = ", "), if (length(x) > 3L) sprintf(" and %d more", length(x) - 3L)), "")
    lines <- paste0(ifelse(nzchar(named), paste0(named, ": "), ""), names(by_kind))
  }
  rest  <- utils::tail(names(by_kind), -3L)
  flaws <- unique(unlist(regmatches(rest, gregexpr("KF-[0-9]+", rest))))
  names <- unique(unlist(utils::tail(by_kind, -3L)))
  c(utils::head(lines, 3L),
    if (length(rest)) paste0("and ", length(rest), " more kinds of run", if (any(nzchar(names))) paste0(" (", paste(names, collapse = ", "), ")"),
                             if (length(flaws)) paste0(", see known flaws ", paste(flaws, collapse = ", ")), "."),
    if (anyNA(data$run_is)) "Some rows do not say what run they come from.")
}

# ... as the foot of a figure
.sv_run_is_caption <- function(data, width = 95L)
  paste(unlist(lapply(.sv_run_is_lines(data), strwrap, width = width)), collapse = "\n")

# ... and at a print
.sv_cat_run_is <- function(data)
  cat("What this is:", paste0("  ", unlist(lapply(.sv_run_is_lines(data), strwrap, width = 100L))), sep = "\n")

# Limits in words, one sentence each, for the prints of a run and of its posture
.sv_cat_limits <- function(limits) {
  if (length(limits))
    cat("  what not to read from it:", unlist(lapply(limits, strwrap, width = 100L, initial = "  - ", prefix = "    ")), sep = "\n")
}

# Carry the column through a summary by `by`: the runs a row was made from, joined
# by " | " where they are of more than one kind.
.sv_carry_run_is <- function(out, data, by) {
  if (! "run_is" %in% names(data) || "run_is" %in% names(out)) return(out)
  joined <- function(x) paste(unique(dplyr::coalesce(as.character(x), "free and held herds not recorded.")), collapse = " | ")
  if (dplyr::n_distinct(data$run_is) == 1L || ! length(by)) {
    out$run_is <- rep(joined(data$run_is), nrow(out))
    return(out)
  }
  kinds <- dplyr::summarise(data, run_is = joined(.data$run_is), .by = dplyr::all_of(by))
  dplyr::left_join(out, kinds, by = by)
}
