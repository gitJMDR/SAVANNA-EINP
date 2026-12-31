# =============================================================================
# inst/shiny/app.R  --  the SAVANNA GUI (Phase 6), launched by SAVANNA::sv_app().
#
# A thin Shiny layer over the sv_* API. Settings (project/exe/gis/runs_dir) are
# passed in by sv_app() via options(SAVANNA.app_settings = ...); a dev fallback
# lets the app be run directly from this directory during development.
#
# Package functions are reached through the loaded namespace (`ns`) so the app
# works under both an installed package and devtools::load_all().
# =============================================================================

library(shiny)

ns <- asNamespace("SAVANNA")
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a

.app_settings <- getOption(
  "SAVANNA.app_settings",
  default = ns$.sv_app_settings())              # dev fallback: package defaults

.placeholder <- function(unit)
  div(class = "text-muted", style = "padding:1rem;",
      sprintf("This panel is built in unit %s.", unit))

# Herd names for the per-herd controls (fall back to indices on any error).
.herd_names <- tryCatch(ns$sv_herds()$name, error = function(e) paste0("herd", 1:10))

# I-6 (notes/363): the Build-run tab opens on the values of the project's own deck
.first_deck <- ns$.sv_app_deck(.app_settings$parm_dir)
.grid_choices <- function(deck) {
  x <- stats::setNames(c("deck", "500", "100"),
                       c(sprintf("As in the deck (%s)", if (is.na(deck$resolution)) "grid not known" else paste(deck$resolution, "m")),
                         "500 m (fast)", "100 m"))
  x[! x %in% as.character(deck$resolution)]
}
.free_herds <- function(deck) as.character(which(deck$ipopfix == 0L))
.deck_years <- function(deck) if (is.null(deck$horizon)) NA else round(deck$horizon / 12, 2)
.on_off     <- function(x) if (isTRUE(x)) "on" else "off"
# I-22 (notes/477): where a run begins. "2025" is the package's start_from = 2025
.start_choices <- function(deck)
  stats::setNames(c("deck", "2025"), c(sprintf("As in the deck (%s)", deck$start_year %||% "year not known"),
                                       "From 2025: plants and soil of December 2024, maps of 2023 (100 m only)"))
# What stands beside a run that begins in 2025 or later, on top of the limits of
# every run: rows of docs/registers/known_flaws.csv in plain words, and notes/461.
# Whoever lifts or rewrites one of these rows changes this text in the same commit.
.limits_2025 <- c(
  start = paste0("The start state of December 2024 missed two of the marks set for it beforehand: soil nitrogen moved by more than 2 % in 44 of 12,373 cells, ",
         "where none was allowed, and tree crowns stand 82 hectares above the maps, where 38 were allowed. Do not read forest area, or the growth and nitrogen of marsh, ",
         "bog and fen, as the park's (known flaws KF-02 and KF-60)."),
  paste0("A run into the future is a projection, not a forecast. In its one test the model missed the bison counts five years ahead, for both herds, ",
         "and the cause is not known. One year ahead, told which animals were removed, it met the test: typically 9 % off for plains and 10 % for wood bison (for wood bison: ",
         "the two readings differ, so no claim rests on this row without this sentence). Do not give a number of bison for a named year (known flaw KF-66)."),
  "The model charges no animal for making milk or for growing. That errs toward more animals (known flaw KF-54).",
  paste0("Dry years: the model's upland grass falls far too little in one (known flaw KF-59), while a crowded free herd of bison loses about three animals ",
         "in ten after one dry summer, which nothing on file can test (known flaw KF-63). Claim nothing about forage in dry years, nor about what a dry year ",
         "or a drier climate costs a herd."))
# in place of the first, for a stored run that did not start on that state
.other_start <- paste0("This run did not begin on the saved state of December 2024 that comes with version 7, or which state it began on is not recorded. Look in its folder ",
                       "before you read its plants and soil as those of the year it begins in.")
# Where an action may burn: the maps of North and South on the grid of the run. The Elk
# Island deck has no list of burn units (cullmap in mapprm.prm is empty)
.fire_places <- function(gis_dir, grid, units = NULL) {
  half <- c("the North of the park" = "northmask_%d.rst", "the South of the park" = "southmask_%d.rst")
  half <- if (isTRUE(is.finite(grid))) stats::setNames(sprintf(half, as.integer(grid)), names(half))
  half <- half[file.exists(file.path(gis_dir %||% "", half))]
  c("(choose where to burn)" = "", if (length(half)) stats::setNames(half, sprintf("%s (%s)", names(half), half)),
    if (length(units)) stats::setNames(as.character(units), paste("burn unit", units)), "whole landscape: every cell the model simulates" = "0")
}
# the choice for an engine whose list on the tab is empty
.empty_choice <- function(id, what, engine)
  radioButtons(id, "With nothing set here",
               stats::setNames(c("deck", "off"), c(sprintf("leave the deck's own %s (%s)", what, .on_off(.first_deck$on[[engine]])),
                                                   sprintf("run without %s", what))))

# S144 (a first user's round through the app): what the page says beside a run that
# is being set up, and what is kept with it.
# the package's words for herds, as the guides say them
.plain <- function(x) {
  for (w in list(c("herds dynamic:", "free herds:"), c("pinned (replay):", "held at the counts:"), c("pinned herd", "held herd"), c("Unpin ", "Free ")))
    x <- gsub(w[1], w[2], x, fixed = TRUE)
  x
}
.plain_error <- function(x) {
  if (length(x) && grepl("horizon must be a positive number of MONTHS", x, fixed = TRUE)) "Horizon (years) must be at least one month: write a number above 0, such as 10." else x
}
.empty <- function(x) is.null(x) || ! length(x) || is.na(x[1])
# notices of this computer's clock are nothing to the user
.notable <- function(x) x[! grepl("unknown timezone", x, fixed = TRUE)]
# why an action can do nothing in a run (`span`: first year, first month, months), or
# NULL. Its cadence counts its own years, and it first acts when the count is full
# (mgmtaction.f): with 2, in its second year
.why_never <- function(span, months, from = NULL, to = NULL, cadence = 1L) {
  if (is.null(span)) return(NULL)
  i <- span$month - 1L + seq_len(span$months) - 1L
  year <- span$first + i %/% 12L; inside <- year >= (from %||% -Inf) & year <= (to %||% Inf)
  if (! any(inside)) return(sprintf("its years (%s to %s) lie outside the run (%d to %d)", from %||% "the start", to %||% "the end", min(year), max(year)))
  n <- length(unique(year[inside & (i %% 12L + 1L) %in% months]))
  if (! n) "its month does not come up in the run within its years"
  else if (n < cadence) sprintf("with a cadence of %d it first acts in the %s of its years, and the run has only %d of them", as.integer(cadence),
                                if (cadence == 2) "second" else if (cadence == 3) "third" else paste0(cadence, "th"), n)
}
# a list of seeds, and which of its entries are seeds: 0 (a fresh one) or a whole number
# from 2 on; 1 is a degenerate seed
.seed_words <- function(txt) { x <- strsplit(trimws(txt %||% ""), "[,[:space:]]+")[[1]]; x[nzchar(x)] }
.is_seed    <- function(x) grepl("^(0|[1-9][0-9]{0,8})$", x) & x != "1"
.bad_seeds  <- function(txt) { x <- .seed_words(txt); x[! .is_seed(x)] }
# the herds a deck has, as choices
.deck_herds <- function(parm_dir) {
  n <- tryCatch(as.integer(ns$sv_get_parm(ns$sv_read_parm(file.path(parm_dir, "simcon.prm")), "nspcon")[1]), error = function(e) NA)
  i <- seq_len(if (isTRUE(n >= 1L)) min(n, length(.herd_names)) else length(.herd_names))
  stats::setNames(as.character(i), .herd_names[i])
}
# the month in which each herd gives birth, from its own file (anfiles.prm names it:
# a line with the number of herds, then two files for each); NA where it cannot be read
.birth_months <- function(parm_dir) {
  first <- function(f, n) tryCatch(readLines(file.path(parm_dir, f), n = n, warn = FALSE), error = function(e) character(), warning = function(w) character())
  files <- sub("^\\s*'([^']*)'.*", "\\1", first("anfiles.prm", 21L)[2L * seq_along(.herd_names)])
  vapply(files, function(f) { m <- if (is.na(f)) character() else first(trimws(f), 1L)
    m <- suppressWarnings(as.integer(sub("^\\s*([0-9]+).*", "\\1", m))); if (length(m) && m %in% 1:12) m else NA_integer_ }, 0L, USE.NAMES = FALSE)
}
# how long a run takes, from the times in guide 0, section 1
.run_time <- function(grid, months) {
  if (! isTRUE(grid %in% c(100, 500)) || ! isTRUE(months > 0)) return(NULL)
  say <- function(s) if (s < 90) sprintf("%.0f seconds", s) else if (s < 5400) sprintf("%.0f minutes", s / 60) else sprintf("%.0f hours", s / 3600)
  sprintf("about %s to %s", say(months / 12 * if (grid == 100) 360 else 6), say(months / 12 * if (grid == 100) 720 else 15))
}

.running <- paste("Growth (Anpp, Bnpp), rain (Ppt in biom1.out; in biom2.out it is the rain of each week) and what was eaten (Offtk, names ending in _eaten) run up from zero each January:",
                  "the year's total is the value at the end of December, not the mean.")
.no_december <- "End of year needs December: pick it under Months."

# How a run differs from the deck, kept with it as config/app_changes.txt: a file of
# the app's own, which nothing else reads. In the working folder it stands at the top
.changes_file <- "app_changes.txt"
.write_changes <- function(dir, lines, id) {
  if (! length(dir) || ! dir.exists(dir)) return(invisible())
  if (dir.exists(file.path(dir, "config"))) dir <- file.path(dir, "config")
  writeLines(c("# How this run differs from the deck it was set up on, as the app said at its launch.", paste("# run:", id),
               if (length(lines)) lines else "nothing: the deck as it stands"), file.path(dir, .changes_file), useBytes = TRUE)
}
.read_changes <- function(run_dir) {                    # NULL where there is no record
  f <- Filter(file.exists, file.path(run_dir, c("config", "."), .changes_file))
  if (length(f)) grep("^#", readLines(f[1], warn = FALSE, encoding = "UTF-8"), invert = TRUE, value = TRUE)
}
# ... in short, for a figure and the library: without grid and length, which stand there
# already, the single actions, and the deck's own values
.short_changes <- function(x) {
  if (is.null(x)) return("not recorded")
  x <- x[! grepl("^(grid: |length: |removal '|burn '|burden of |predators: )", x)]
  if (length(x)) paste(sub(" \\(the deck: [^)]*\\)$", "", x), collapse = "; ") else "only the grid or the length"
}
# a run's working folder (.w...): what a run is made in, and what is left of one whose page was closed
.is_work <- function(run_dir) grepl("^\\.w", basename(run_dir))
.left_behind <- paste("Not stored: still running, or the page was closed before it ended. If the page is closed, the run is not stored, and the model may be stopped at any moment,",
                       "for instance when the page is opened again. What it wrote lies in this folder, in out/.")

# The maps: name and unit as stored beside them. The model writes animals and grazing
# pressure per km2 times ten (IMAGES.F, distrib.f), and leaves out the name of a plant
# that spacedat.prm lists only behind its comment sign
.plant_names <- function(run_dir) {
  f <- Filter(file.exists, file.path(run_dir, c("config/parm", "parm"), "spacedat.prm"))
  x <- if (length(f)) grep("^\\s*binname\\s*=", readLines(f[1], warn = FALSE), value = TRUE)
  if (length(x)) gsub("'", "", regmatches(x[1], gregexpr("'[^']*'", x[1]))[[1]])
}
.map_info <- function(run_dir, file) {
  v <- do.call(rbind, lapply(list.files(file.path(run_dir, "geotiff"), "^image[0-9]+_variables\\.csv$", full.names = TRUE),
                             function(f) { x <- utils::read.csv(f, stringsAsFactors = FALSE); if (is.null(x$descaled)) x$descaled <- FALSE
                               x[c("prefix", "var_index", "variable", "units", "file", "descaled")] }))
  v <- v[v$file %in% file, ]
  if (! NROW(v)) return(list(name = file, unit = "unit not recorded", times = 1, herd = FALSE))
  name <- trimws(v$variable[1]); unit <- trimws(v$units[1] %||% ""); times <- 1; herd <- grepl("^#/", unit)
  if (is.na(unit) || ! nzchar(unit)) unit <- "unit not recorded"
  if (grepl("-$", name)) {                              # image2: growth and offtake of each plant in turn
    slot <- (v$var_index[1] + 1L) %/% 2L; plant <- .plant_names(run_dir)[slot]
    name <- paste(name, if (is.na(plant %||% NA)) sprintf("plant %d, not named by the model", slot) else plant)
    unit <- "kg/ha"
  }
  if (unit == "#/km2*10") { unit <- "animals per km2"; if (! isTRUE(v$descaled[1])) times <- 10 }
  if (unit == "#/cell") unit <- "animals per cell"
  if (grepl("^AUM?/km2\\*1", unit)) { unit <- sub("/km2.*", " per km2", unit); if (! (isTRUE(v$descaled[1]) && grepl("*10", v$units[1], fixed = TRUE))) times <- 10 }     # the header may cut off the last 0; then `descaled` left it alone
  list(name = name, unit = unit, times = times, herd = herd)
}

# the last value of each year that has a December, of what runs up through the year
.year_end <- function(d) {
  if ("month" %in% names(d)) d <- d[is.na(d$month) | d$month == 12, , drop = FALSE]
  if (! nrow(d) || ! "year" %in% names(d)) return(d)
  when <- (if ("month" %in% names(d)) d$month else 0) * 10 + (if ("week" %in% names(d)) ifelse(is.na(d$week), 0, d$week) else 0)
  key  <- do.call(paste, c(unname(as.list(d[intersect(c("run", "scenario", "seed", "block", "file", "variable", "year"), names(d))])), sep = "|"))
  d[when == stats::ave(when, key, FUN = max), , drop = FALSE]
}

# ---- UI ---------------------------------------------------------------------
ui <- bslib::page_navbar(
  title = "SAVANNA",
  id = "nav",
  fillable = FALSE,                     # I-6: pages scroll; cards used to be squeezed out of sight in a small window
  theme = bslib::bs_theme(version = 5),
  header = list(
    tags$head(tags$style(HTML(paste0(
    ".sv-status-ok{color:#198754;} .sv-status-bad{color:#dc3545;}",
    # Guarantee only the active nav panel is visible. Without this, an async
    # run finishing while you switch tabs has been seen to leave a previous
    # panel (e.g. Project) rendered on top of the active one until restart.
    " .tab-content>.tab-pane:not(.active){display:none!important;}",
    " .sv-posture{padding:2px 14px;font-weight:600;color:#198754;}",
    " .sv-posture.sv-past-census{color:#b02a37;}")))),
    # the banner tells of the run being set up; a finished run's own facts stand
    # above its results on the Outputs tab (I-6)
    # v7 W0 0.12: the pinning posture banner -- which herds are dynamic vs
    # pinned (replayed fixed input), flagged when the horizon passes the census.
    shiny::uiOutput("posture_banner")),

  # ---- Project ----
  bslib::nav_panel(
    "Project",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 360, title = "Project",
        textInput("project_dir", "Project / analysis root directory",
                  value = .app_settings$project),
        helpText("Point this at the project / analysis root holding parm/, ",
                 "gis/, bin/ and statesv/. Everything cascades from here — the ",
                 "deck, GIS, executable, and the runs/ output folder; their ",
                 "presence is confirmed below."),
        actionButton("reload", "Reload deck", class = "btn-primary")),
      bslib::card(bslib::card_header("Paths"), tableOutput("paths")),
      bslib::layout_columns(
        col_widths = c(7, 5),
        bslib::card(bslib::card_header("Herds"), tableOutput("herds")),
        bslib::card(bslib::card_header("simcon.prm"), tableOutput("simcon"))),
      bslib::card(
        bslib::card_header("Deck validation (sv_validate_deck)"),
        tableOutput("deck")))),

  # ---- Build run ----
  bslib::nav_panel(
    "Build run",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 360, title = "Run configuration",
        textInput("scenario", "Scenario label", value = "baseline"),
        radioButtons("resolution", "Resolution",
                     choices = .grid_choices(.first_deck),
                     selected = ns$.sv_app_opens_on(.first_deck)),
        radioButtons("start_from", "Start of the run", choices = .start_choices(.first_deck), selected = "deck"),
        uiOutput("start_from_note"),
        checkboxInput("spinup", "Warm start: begin with the saved plants, soil and snow (spin-up state)", TRUE),
        uiOutput("start_year_ui"),
        numericInput("horizon", "Horizon (years)", value = .deck_years(.first_deck), min = 1, step = 1),
        uiOutput("horizon_note"),
        checkboxGroupInput("simulate", "Free herds (numbers worked out by the model)",
                           choices = .deck_herds(.app_settings$parm_dir),
                           selected = .free_herds(.first_deck)),
        div(class = "mb-2",
            actionLink("sim_all", "Select all"), " / ",
            actionLink("sim_none", "Clear")),
        helpText("The boxes open as the deck has them. A checked herd is free: the model works ",
                 "out its numbers. An unchecked herd is held at the ",
                 "counts in the population file (ipopfix = 1), and removals of it do nothing. ",
                 "Leave the elk held (known flaw KF-27)."),
        radioButtons("ipopstatesv", "Start herds from",
                     choices = c("Population input files" = "0",
                                 "Warm-start state: numbers + age/sex" = "1",
                                 "Warm-start state: age/sex structure only" = "2"),
                     selected = as.character(.first_deck$ipopstatesv)),
        helpText("Applies only with a warm start. The state file stores each ",
                 "herd's numbers + age/sex structure; the default reads starting ",
                 "numbers from the population input files instead."),
        uiOutput("start_notes"),
        checkboxInput("block_out", "Per-block (North/South) outputs", .first_deck$blocks),
        helpText("Adds a 'block' column (North/South/all) to the veg/system ",
                 "outputs, using the deck's N/S masks at the run resolution."),
        checkboxInput("encroach_on", "Trees and shrubs spread into open ground (iencroach)", .first_deck$encroach),
        numericInput("dispfac", "Rate of that spread for trees (dispfac)", value = .first_deck$dispfac,
                     min = 0, step = 1000),
        helpText("Trees (aspen, a little spruce) and shrubs move from their stands into the open ground ",
                 "next to them; shrubs have a rate of their own (dispfacsh). It is part of the park's setup: leave it on, unless the run is meant to ",
                 "show what the spread does. The deck's 18000 was set to add about 3.4 ",
                 "percentage points of woody cover a decade; a higher rate spreads faster."),
        actionButton("build", "Build / update config", class = "btn-primary"),
        helpText("Checks the run and shows its warnings. Launch does this by itself.")),
      uiOutput("deck_note"),
      bslib::card(
        bslib::card_header("Config"),
        verbatimTextOutput("config_print")),
      bslib::card(
        bslib::card_header("Equivalent R script (reproducible)"),
        verbatimTextOutput("script")))),

  # ---- Management ----
  bslib::nav_panel(
    "Management",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 360, title = "Add a management action",
        textInput("act_name", "Action label", value = "cull"),
        selectizeInput("act_herds", "Herds",
                       choices = .deck_herds(.app_settings$parm_dir),
                       multiple = TRUE),
        # A-7: an action fires in one month only (the model refuses more)
        numericInput("act_months", "Month (1-12; one month per action)", value = 2,
                     min = 1, max = 12, step = 1),
        numericInput("act_cadence", "Cadence (every how many years; 1 = each year)", value = 1,
                     min = 1, step = 1),
        selectInput("act_method", "Method",
                    c("to_size (remove to a target)" = "to_size",
                      "rate (remove a share: 0.2 is 20 %)" = "rate",
                      "fixed_number (remove a fixed count)" = "fixed_number"),
                    selected = "to_size"),
        numericInput("act_value", "Value (target / rate / number)", value = 400,
                     min = 0),
        bslib::layout_columns(
          col_widths = c(6, 6),
          numericInput("act_year_start", "Start year (blank = run start)",
                       value = NA, step = 1),
          numericInput("act_year_end", "End year (blank = none)",
                       value = NA, step = 1)),
        numericInput("act_success", "Success rate (%)", value = 100,
                     min = 0, max = 100, step = 5),
        numericInput("act_floor", "Floor: leave at least this many animals (optional)", value = NA,
                     min = 0),
        numericInput("act_cap", "Per-action cap, head (optional)", value = NA,
                     min = 0),
        actionButton("act_add", "Add action", class = "btn-primary"),
        actionButton("act_clear", "Clear all", class = "btn-outline-danger"),
        hr(),
        tags$strong("Annual removal ceiling (per herd)"),
        helpText("Works only on the actions you list on this tab: together they take no more ",
                 "than this from the herd in a year, whatever their targets. The deck's own ",
                 "removals are not held to it, so without an action it does nothing."),
        selectizeInput("max_herds", "Herd(s)",
                       choices = .deck_herds(.app_settings$parm_dir),
                       multiple = TRUE),
        radioButtons("max_mode", NULL,
                     c("% of year-start herd" = "1", "absolute head / yr" = "0"),
                     selected = "1"),
        numericInput("max_value", "Ceiling value", value = 30, min = 0),
        actionButton("max_add", "Set ceiling", class = "btn-sm"),
        actionButton("max_clear", "Clear ceilings", class = "btn-outline-danger btn-sm"),
        hr(),
        .empty_choice("mgmt_empty", "management removals", "mgmt"),
        actionButton("mgmt_apply", "Apply to config", class = "btn-success")),
      uiOutput("mgmt_idle"),
      bslib::card(
        bslib::card_header("Actions"),
        tableOutput("mgmt_table")),
      bslib::card(
        bslib::card_header("Annual ceilings (mgmt_max)"),
        tableOutput("mgmt_max_table")),
      bslib::card(
        bslib::card_header("Rendered mgmt_actions.prm"),
        verbatimTextOutput("mgmt_preview")),
      bslib::card(
        bslib::card_header("The deck's own removals"),
        helpText("Your list takes the place of all of these, for every herd. Removals of a herd that is held do nothing."),
        uiOutput("mgmt_deck")),
      bslib::card(
        class = "text-muted",
        "Advanced fields (state triggers, observed replay, area masks,",
        "transfers) are available from the sv_mgmt_action() API. ",
        "Actions listed here take the place of the deck's own list; with none ",
        "listed, the deck's own removals run unless you switch them off.")
    )),

  # ---- Fire ----
  bslib::nav_panel(
    "Fire",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 360, title = "Add a prescribed-fire action",
        textInput("fire_name", "Action label", value = "spring_burn"),
        selectInput("fire_area", "Where to burn", choices = .fire_places(NULL, NA)),
        uiOutput("fire_area_note"),
        textInput("fire_mask", "Or another map in gis/ that is 1 inside the unit (goes before the choice above)",
                  value = ""),
        textInput("fire_months", "Season month(s) (e.g. 4,5 spring or 9,10 fall)",
                  value = "4,5"),
        hr(),
        tags$strong("Prescription"),
        helpText("Burn only when the unit's fuel is in range (the physical ",
                 "fuel-moisture gate still decides which cells actually carry)."),
        numericInput("fire_fmdead", "Dead grass and litter no wetter than (dead-fuel moisture, %)", value = 22,
                     min = 0, max = 100, step = 1),
        numericInput("fire_cure", "Grass at least this dry and yellow (curing, %)", value = 50,
                     min = 0, max = 100, step = 5),
        numericInput("fire_fuel", "Min fuel load (g/m2; optional)", value = NA,
                     min = 0),
        hr(),
        selectInput("fire_mode", "Ignite mode",
                    c("whole unit" = "whole_unit",
                      "target area (driest cells)" = "target_area"),
                    selected = "whole_unit"),
        numericInput("fire_targ", "Target area (ha; target-area mode)",
                     value = NA, min = 0),
        hr(),
        tags$strong("Burn-day fire-weather (optional)"),
        helpText("Match a real burn day; blank = the model's monthly-mean / ",
                 "computed values."),
        numericInput("fire_wind", "Wind (km/h)", value = 15, min = 0),
        numericInput("fire_ffmc", "FFMC, the fire-weather index of how dry fine fuel is (85-92 = EINP window)", value = NA,
                     min = 0, max = 101),
        numericInput("fire_fbbulk", "Weight of all fuel on the ground under trees and shrubs, in a m3 of its layer (fuel-bed density, g/m3)", value = NA,
                     min = 0),
        hr(),
        tags$strong("Logistics (optional)"),
        numericInput("fire_cadence", "Cadence (every how many years; 1 = each year)", value = 1,
                     min = 1, step = 1),
        numericInput("fire_anncap", "Annual area cap (ha)", value = NA, min = 0),
        numericInput("fire_maxwk", "Max ignitions per week", value = NA,
                     min = 0, step = 1),
        bslib::layout_columns(
          col_widths = c(6, 6),
          numericInput("fire_y0", "Start year", value = NA, step = 1),
          numericInput("fire_y1", "End year", value = NA, step = 1)),
        actionButton("fire_add", "Add action", class = "btn-primary"),
        actionButton("fire_clear", "Clear all", class = "btn-outline-danger"),
        hr(),
        actionButton("fire_apply", "Apply to config", class = "btn-success")),
      bslib::card(
        bslib::card_header("Fire actions"),
        tableOutput("fire_table")),
      bslib::card(
        bslib::card_header("Rendered fire_actions.prm"),
        verbatimTextOutput("fire_preview")),
      bslib::card(
        class = "text-muted",
        "An action in the list turns on the prescribed-fire action engine (ifiremgmt = 1) and ",
        "switches the fire-effects model to computed behaviour (ifiremod = 4, ",
        "Rothermel/Byram/Van Wagner). Leave the ",
        "burn-day weather and the caps blank to use none.")
    )),

  # ---- Burden: un-modeled mortality / fecundity (disease/parasite/predation) ----
  bslib::nav_panel(
    "Burden",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 360, title = "Add an un-modeled burden",
        helpText("Extra mortality and/or reduced fecundity for losses the model ",
                 "doesn't simulate — disease/parasite (e.g. giant liver fluke), ",
                 "predation, or a forage-artifact stand-in. Acts on free herds only ",
                 "(ipopfix = 0). Add MULTIPLE entries on one herd for different ",
                 "periods (e.g. fluke from 2000 + bear predation from 2020 — they ",
                 "compound). An entry acts in its own month only, so it lowers births only if that ",
                 "is the month in which the herd gives birth."),
        selectInput("bd_herd", "Herd",
                    choices = .deck_herds(.app_settings$parm_dir)),
        bslib::layout_columns(
          col_widths = c(6, 6),
          numericInput("bd_y0", "Start year", value = 2000, step = 1),
          numericInput("bd_y1", "End year", value = 2025, step = 1)),
        numericInput("bd_month", "Month in which the entry acts (1-12)", value = 6,
                     min = 1, max = 12, step = 1),
        numericInput("bd_mort", "Extra mortality (%/yr)", value = 10,
                     min = 0, max = 100, step = 1),
        numericInput("bd_fec", "Births times (fecundity multiplier; 1 = no effect)", value = 1,
                     min = 0, max = 1, step = 0.05),
        uiOutput("bd_birth_note"),
        actionButton("bd_add", "Add burden", class = "btn-primary"),
        actionButton("bd_clear", "Clear all", class = "btn-outline-danger"),
        actionButton("bd_defaults", "Load from deck (burden.prm)",
                     class = "btn-outline-secondary btn-sm"),
        hr(),
        .empty_choice("bd_empty", "burden", "burden"),
        actionButton("bd_apply", "Apply to config", class = "btn-success")),
      uiOutput("bd_idle"),
      bslib::card(
        bslib::card_header("Burden entries"),
        tableOutput("bd_table")),
      bslib::card(
        bslib::card_header("Rendered burden.prm"),
        verbatimTextOutput("bd_preview")),
      bslib::card(
        class = "text-muted",
        "Entries listed here take the place of the deck's own when applied. \"Load ",
        "from deck\" copies the deck's own entries into the list, to change them."),
      bslib::card(
        bslib::card_header("The deck's own entries (burden.prm)"),
        uiOutput("bd_deck"))
    )),

  # ---- Predator: wolf + black-bear engine (counterfactual / diagnostic) ----
  bslib::nav_panel(
    "Predator",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 360, title = "Wolf + black-bear engine",
        helpText("Wolves and black bears kill free herds only (ipopfix = 0); of a held ",
                 "herd they report kills and change nothing. The park is fenced and its ",
                 "herds are kept down by removals, so other predator numbers than the ",
                 "deck's are a what-if."),
        .empty_choice("pd_empty", "predators", "predator"),
        checkboxInput("pd_enable", "Set predator numbers here, in place of the deck's",
                      value = FALSE),
        bslib::layout_columns(
          col_widths = c(6, 6),
          numericInput("pd_wolves", "Wolves", value = 5, min = 0, step = 1),
          numericInput("pd_bears", "Black bears", value = 50, min = 0, step = 1)),
        checkboxInput("pd_wolf_dyn", "Let the model work out the wolf numbers from their prey", value = FALSE),
        helpText(tags$em("Keep black bears prescribed: their numbers track vegetation/",
                 "mast, not ungulate biomass, so the engine's numerical response is the ",
                 "wrong regulator. To represent the increasing EINP bear population, use ",
                 "a rising predpop.dat trajectory (sv_write_predpop) — see guide 5.10.")),
        actionButton("pd_apply", "Apply to config", class = "btn-success"),
        actionButton("pd_clear", "Clear what is set here", class = "btn-outline-danger btn-sm")),
      bslib::card(
        bslib::card_header("Predator setup"),
        verbatimTextOutput("pd_preview")),
      bslib::card(
        class = "text-muted",
        "Numbers set here run the engine (ipredmodl = 1) with the shipped ",
        "parameterization (pred.prm: wolf + black bear; prey bison/elk/deer/moose). ",
        "Wolves stand at the number given, or are worked out from their prey. Bears ",
        "always stand at the number given. After a run, sv_read_predator() tidies predator.out ",
        "(numbers + per-prey kills)."),
      bslib::card(
        bslib::card_header("The deck's own numbers (predpop.dat)"),
        uiOutput("pd_deck"))
    )),

  # ---- Weather: ClimateNA observed weather + SSP climate setup ----
  bslib::nav_panel(
    "Weather",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 360, title = "Weather setup",
        tags$strong("Location (single point)"),
        bslib::layout_columns(
          col_widths = c(6, 6),
          numericInput("cna_lat", "Latitude", value = 53.6, step = 0.01),
          numericInput("cna_lon", "Longitude", value = -112.85, step = 0.01)),
        numericInput("cna_elev", "Elevation (m)", value = 715, min = 0),
        hr(),
        checkboxInput("cna_climate_change",
                      "Include climate-change weather trends (SSP: scenarios of future emissions)", FALSE),
        # Observed-weather source -- shared by both modes (no duplicate input id).
        checkboxInput("cna_use_historic",
                      "Observed weather of the SSP climate ensemble: use ClimateNA historic (instead of the deck file); a single run keeps the deck's own",
                      FALSE),

        # ---- No climate change: observed / random weather ----
        conditionalPanel(
          "!input.cna_climate_change",
          checkboxInput("random_weather",
                        "Random (stochastic) weather from the observed record", FALSE),
          helpText("Model-driven resampling of observed weather years (iranw = 1) ",
                   "for ordinary single/seed runs.")),

        # ---- Climate change: ClimateNA + SSP interface ----
        conditionalPanel(
          "input.cna_climate_change",
          tags$strong("Historic (observed) window"),
          bslib::layout_columns(
            col_widths = c(6, 6),
            numericInput("cna_hist_y0", "Historic start (= start year)",
                         value = 1983, step = 1),
            numericInput("cna_hist_y1", "Historic end / crossover",
                         value = 2020, step = 1)),
          tags$strong("Future (SSP) window"),
          bslib::layout_columns(
            col_widths = c(6, 6),
            numericInput("cna_y0", "Future start / crossover", value = 2020,
                         step = 1),
            numericInput("cna_y1", "Future end (= start + horizon)", value = 2083,
                         step = 1)),
          helpText("Historic start follows the Build-run start year and future end ",
                   "= start + horizon. Historic end and future start are the single ",
                   "crossover where observed weather hands off to the SSP projection."),
          checkboxGroupInput("cna_ssps", "SSP scenarios",
                             choices = c("ssp126", "ssp245", "ssp370", "ssp585"),
                             selected = c("ssp245", "ssp585")),
          bslib::layout_columns(
            col_widths = c(6, 6),
            numericInput("cna_ktemp", "k_temp: year-to-year swings of temperature, times", value = 1, min = 0,
                         step = 0.1),
            numericInput("cna_kprecip", "k_precip: the same for rain and snow", value = 1, min = 0, step = 0.1)),
          numericInput("cna_block", "Resampling block (yrs)", value = 1, min = 1,
                       step = 1),
          helpText("Block-bootstrap length: consecutive observed years drawn ",
                   "together per future trajectory. 1 = independent years; > 1 keeps ",
                   "multi-year sequences (droughts / wet spells) intact.")),

        hr(),
        actionButton("cna_download", "Download ClimateNA", class = "btn-primary"),
        actionButton("cna_apply", "Apply to config", class = "btn-success")),
      bslib::card(bslib::card_header("ClimateNA data"),
                  verbatimTextOutput("cna_dl_status")),
      bslib::card(bslib::card_header("Equivalent R script"),
                  verbatimTextOutput("cna_script")),
      bslib::card(
        class = "text-muted",
        "Set up the climate/SSP weather here, then run it from the ",
        tags$b("Run & monitor"), " tab (mode = \"SSP climate ensemble\"). The run ",
        "uses the config from the Build-run tab (resolution, spin-up, management, ",
        "fire) -- build one there first. Download is incremental: it fetches only ",
        "periods not already in parm/weather/cna_<lat>_<lon>.csv and appends ",
        "(throttle 10/hr, 100/day -- re-click to resume a large historic pull). ",
        "Results write standard run ",
        "folders -- see the Runs library / Outputs tabs.")
    )),

  # ---- Inputs ----
  bslib::nav_panel(
    "Deltas",
    bslib::navset_card_tab(
      bslib::nav_panel(
        "Climate deltas",
        bslib::layout_sidebar(
          sidebar = bslib::sidebar(
            width = 320, title = "Climate change deck",
            checkboxInput("clim_on", "Attach a climchg.prm to runs", FALSE),
            helpText("Climate deltas change the weather as the model reads it (climchg.prm). ",
                     "Both tabs make the same kind of change: set one of them. With both, the changes add up."),
            uiOutput("clim_twice"),
            numericInput("clim_precip", "Precip multiplier", value = 1,
                         min = 0, step = 0.05),
            numericInput("clim_tmin", "Tmin change (degC)", value = 0, step = 0.5),
            numericInput("clim_tmax", "Tmax change (degC)", value = 0, step = 0.5),
            actionButton("clim_apply", "Apply to config", class = "btn-success")),
          bslib::card(
            bslib::card_header("Climate"),
            verbatimTextOutput("clim_summary")))),
      bslib::nav_panel(
        "Weather deltas",
        bslib::layout_sidebar(
          sidebar = bslib::sidebar(
            width = 320, title = "Weather generator",
            checkboxInput("wth_on", "Rewrite the weather series", FALSE),
            helpText("Weather deltas rewrite the run's weather file before the model starts. ",
                     "Both tabs make the same kind of change: set one of them. With both, the changes add up."),
            uiOutput("wth_twice"),
            numericInput("wth_precip", "Precip multiplier", value = 1,
                         min = 0, step = 0.05),
            numericInput("wth_tmin", "Tmin change (degC)", value = 0, step = 0.5),
            numericInput("wth_tmax", "Tmax change (degC)", value = 0, step = 0.5),
            actionButton("wth_apply", "Apply to config", class = "btn-success")),
          bslib::card(bslib::card_header("Weather"),
                      verbatimTextOutput("wth_summary")))),
      bslib::nav_panel(
        "Population deltas",
        bslib::layout_sidebar(
          sidebar = bslib::sidebar(
            width = 320, title = "Population density",
            checkboxInput("pop_on", "Apply a density multiplier", FALSE),
            numericInput("pop_mult", "Density multiplier (e.g. 0.5 / 1 / 2)",
                         value = 1, min = 0, step = 0.25),
            actionButton("pop_apply", "Apply to config", class = "btn-success")),
          bslib::card(bslib::card_header("Population"),
                      verbatimTextOutput("pop_summary")))))),

  # ---- Rasters ----
  bslib::nav_panel(
    "Rasters",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 340, title = "GeoTIFF -> model raster",
        fileInput("gis_upload", "GeoTIFF to ingest", accept = ".tif"),
        selectInput("gis_ref", "Reference grid (GIS .rst)",
                    choices = character()),
        radioButtons("gis_type", "Type",
                     c("auto", "real", "integer", "byte"), inline = TRUE),
        textInput("gis_out", "Output .rst name", value = "ingested.rst"),
        actionButton("gis_convert", "Convert", class = "btn-primary")),
      bslib::card(bslib::card_header("Conversion"),
                  verbatimTextOutput("gis_summary")))),

  # ---- Run & monitor ----
  bslib::nav_panel(
    "Run & monitor",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 340, title = "Launch",
        uiOutput("run_cfg_summary"),
        radioButtons("run_mode", "Mode",
                     c("Single run" = "single", "Seed ensemble" = "ensemble",
                       "SSP climate ensemble" = "ssp")),
        conditionalPanel(
          "input.run_mode == 'single'",
          numericInput("single_seed", "Seed (blank = deck; >= 2 fixes weather)",
                       value = NA, min = 0, step = 1)),
        conditionalPanel(
          "input.run_mode == 'ensemble' && !input.random_weather",
          helpText("These runs are no repeats: without Random weather (Weather tab) every seed has the ",
                   "recorded weather and gives the same herds, so in a plot one line hides the others.")),
        conditionalPanel(
          "input.run_mode == 'ssp'",
          helpText("Runs the climate/SSP setup from the Weather tab (Apply it ",
                   "there first). Seeds below = the ensemble members per SSP.")),
        conditionalPanel(
          "input.run_mode != 'single'",
          numericInput("n_seeds", "# of random seeds", value = 4,
                       min = 1, max = 64, step = 1),
          actionButton("gen_seeds", "Generate random seeds", class = "btn-sm"),
          textInput("ens_seeds", "Seeds (comma-separated, each >= 2)",
                    value = "2, 3, 4"),
          uiOutput("seed_note"),
          helpText("Click Generate for random 4-digit seeds, or type them in."),
          numericInput("workers", "Max concurrent runs", value = 2,
                       min = 1, step = 1)),
        checkboxInput("overwrite", "Overwrite existing run dirs", FALSE),
        actionButton("launch", "Launch", class = "btn-success"),
        actionButton("cancel", "Cancel all", class = "btn-outline-danger"),
        helpText("A new launch clears the table. To compare with an earlier run: Runs library tab, ",
                 "choose both, Open selected in Outputs. A label used before is stored with _2 behind it.")),
      bslib::card(bslib::card_header("Runs"), tableOutput("run_table")))),

  # ---- Outputs ----
  bslib::nav_panel(
    "Outputs",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 340, title = "Outputs",
        selectizeInput("out_run", "Run(s)", choices = character(),
                       multiple = TRUE,
                       options = list(plugins = list("remove_button"))),
        helpText("Select one or more runs to overlay (e.g. all seeds of an ",
                 "ensemble); set \"Colour by\" to seed to separate replicates."),
        actionButton("out_refresh", "Refresh runs", class = "btn-sm"),
        hr(),
        selectInput("out_category", "Variable category (.out file)",
                    choices = character()),
        uiOutput("out_category_desc"),
        selectInput("out_vars", "Variable(s)", choices = character(),
                    multiple = TRUE, selectize = FALSE, size = 8),
        helpText("Shift/Ctrl-click to select several variables at once."),
        selectInput("out_color", "Colour by",
                    choices = c("seed", "scenario", "ssp", "run", "block",
                                "(none)" = ""),
                    selected = "scenario"),
        selectInput("out_agg", "Time resolution",
                    choices = c("As the model wrote it (weekly or monthly)" = "none", "Annual mean" = "mean",
                                "Annual max" = "max", "Annual min" = "min", "End of year (for running totals)" = "end"),
                    selected = "none"),
        helpText(.running),
        selectizeInput("out_months", "Months",
                       choices = stats::setNames(1:12, month.abb),
                       selected = 1:12, multiple = TRUE,
                       options = list(plugins = list("remove_button"))),
        helpText("Restrict the series to certain months (all = no filter)."),
        checkboxInput("out_fixed_y", "Fixed y-axis across variables", TRUE),
        selectInput("out_block", "Block", choices = c("all")),
        downloadButton("out_png", "Download plot (PNG)", class = "btn-sm"),
        hr(),
        actionButton("extract_geotiffs", "Extract GeoTIFFs", class = "btn-sm"),
        helpText("Builds GeoTIFFs (geotiff/) for all selected runs, for the ",
                 "Maps tab and sv_geotiff_* analysis. In the files a map of a herd or of grazing pressure ",
                 "holds ten times the number per km2; the Maps tab and its download divide by ten."),
        downloadButton("map_png", "Download map (PNG)", class = "btn-sm")),
      uiOutput("out_facts"),
      bslib::navset_card_tab(
        bslib::nav_panel("Time series", plotOutput("out_plot", height = "460px")),
        bslib::nav_panel("Summary table", tableOutput("out_summary"), uiOutput("out_end_note"), helpText(.running)),
        bslib::nav_panel(
          "Maps",
          bslib::layout_columns(
            col_widths = c(3, 3, 6),
            selectInput("map_runs", "Run(s)", choices = character(),
                        multiple = TRUE, selectize = FALSE, size = 5),
            tagList(
              selectInput("map_vars", "Variable(s)", choices = character(),
                          multiple = TRUE, selectize = FALSE, size = 5),
              checkboxInput("map_shared", "Shared colour scale (per variable)",
                            FALSE)),
            bslib::layout_columns(           # time mode beside its options
              col_widths = c(6, 6),
              radioButtons("map_time_mode", "Time",
                           c("Reduce over time" = "reduce",
                             "Specific timestep(s)" = "band",
                             "All months of a year" = "year",
                             "Month(s) across replicates" = "repmonth"),
                           selected = "reduce"),
              div(
                conditionalPanel(
                  "input.map_time_mode == 'reduce'",
                  radioButtons("map_stat", "Reduction",
                               c("mean", "slope", "min", "max"))),
                conditionalPanel(
                  "input.map_time_mode == 'band'",
                  selectInput("map_bands", "Timestep(s)", choices = character(),
                              multiple = TRUE, selectize = FALSE, size = 4)),
                conditionalPanel(
                  "input.map_time_mode == 'year'",
                  selectInput("map_year", "Year (-> 12 monthly panels)",
                              choices = character())),
                conditionalPanel(
                  "input.map_time_mode == 'repmonth'",
                  selectInput("map_repyear", "Year", choices = character()),
                  selectizeInput("map_repmonths", "Month(s)",
                                 choices = stats::setNames(1:12, month.abb),
                                 selected = 6, multiple = TRUE,
                                 options = list(plugins = list("remove_button"))))))),
          helpText("Use \"Extract GeoTIFFs\" first for each run you want to map. ",
                   "Panels are every Run × Variable × time selection. ",
                   "\"Reduce over time\" collapses each variable's monthly stack ",
                   "to one value per pixel (mean/min/max, or \"slope\" = the ",
                   "per-pixel linear trend) within each run. \"All months of a ",
                   "year\" gives 12 monthly panels; \"Month(s) across replicates\" ",
                   "panels the chosen month(s) for every selected run. ",
                   "Shared colour scale uses one legend range per variable so ",
                   "panels are directly comparable."),
          helpText("A herd map gives animals per km2 (to one tenth), in the last week of the month. A free herd is drawn as it ",
                   "stands before that month's births, deaths and removals are counted: with the numbers of pop.out for the month before. ",
                   "Maps of growth (ANPP), of what was eaten (offtake) and of grazing pressure run up from January, so take the ",
                   "timestep of December for the year's total; their mean over time is no yearly figure."),
          plotOutput("out_map", height = "560px"))))),

  # ---- Runs library ----
  bslib::nav_panel(
    "Runs library",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 320, title = "Library",
        actionButton("lib_refresh", "Refresh", class = "btn-sm"),
        selectInput("lib_run", "Run(s)", choices = character(),
                    multiple = TRUE, selectize = FALSE, size = 12),
        helpText("Shift/Ctrl-click to pick several runs."),
        actionButton("lib_open", "Open selected in Outputs", class = "btn-primary"),
        actionButton("lib_open_all", "Open ALL in Outputs",
                     class = "btn-outline-primary")),
      bslib::card(
        bslib::card_header("Runs in the working directory"),
        tableOutput("lib_table")))),

  # ---- Assistant ----
  bslib::nav_panel(
    "Assistant",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 300, title = "SAVANNA assistant",
        uiOutput("chat_key_status"),
        selectInput("chat_model", "Model",
                    c("claude-sonnet-4-6", "claude-opus-4-8", "claude-haiku-4-5"),
                    selected = "claude-sonnet-4-6"),
        helpText(HTML(
          "<strong>Sonnet</strong> is the recommended default — fast, inexpensive, ",
          "and ample for this grounded Q&A (the model reads + cites the corpus rather ",
          "than reasoning hard). Switch to <strong>Opus</strong> only for an occasional ",
          "hard, multi-part question (most capable, ~2× the cost); <strong>Haiku</strong> ",
          "is the cheapest for quick lookups.")),
        actionButton("chat_clear", "Clear conversation", class = "btn-sm"),
        helpText("Grounded on the SAVANNA guides + dictionaries via sv_chat().")),
      bslib::card(
        bslib::card_header("Conversation"),
        bslib::card_body(uiOutput("chat_log"), min_height = "300px")),
      bslib::card(
        textAreaInput("chat_msg", NULL, width = "100%", rows = 3,
                      placeholder = "Ask about SAVANNA, the deck, or a workflow..."),
        actionButton("chat_send", "Ask", class = "btn-primary")))))

# ---- server -----------------------------------------------------------------
server <- function(input, output, session) {

  rv <- reactiveValues(
    config = NULL, values = NULL, mgmt = list(), mgmt_max = list(),
    fire = list(), burden = list(), climate = NULL, predator = NULL,
    pop_spec = NULL, weather_spec = NULL,
    chat_history = NULL, chat_corpus = NULL,
    pending = list(), active = list(), finished = list(),
    active_run = FALSE, workers = 1L, overwrite = FALSE, last_out = NULL,
    stored = 0L,                      # counts runs stored over one already read
    kept = 0L)                        # counts runs of this session put into the runs folder
  showNotification("The page opens on the deck's own settings: nothing set on an earlier visit is kept. Runs made before are on the Runs library tab.",
                   type = "message", duration = 15)

  # Active weather/population input specs (each yields a writer + script code).
  gather_specs <- function() {
    specs <- list()
    if (!is.null(rv$pop_spec))     specs <- c(specs, list(rv$pop_spec))
    if (!is.null(rv$weather_spec)) specs <- c(specs, list(rv$weather_spec))
    specs
  }

  settings <- reactive({
    input$reload
    s <- ns$.sv_app_settings_for(.app_settings, input$project_dir)   # keeps what sv_app() was given
    ns$.sv_save_last_project(s$project)   # remember a valid root for next launch
    s
  })

  # I-6: the deck's own values, and the widgets set to them when another deck is
  # opened (or this one was edited and reloaded)
  deck <- reactive(ns$.sv_app_deck(settings()$parm_dir))
  shown_deck <- .first_deck
  observeEvent(deck(), {
    d <- deck()
    # not while a folder's name is being typed
    if (identical(d, shown_deck) || ! file.exists(file.path(settings()$parm_dir, "simcon.prm"))) return()
    shown_deck <<- d
    updateRadioButtons(session, "resolution", choices = .grid_choices(d), selected = ns$.sv_app_opens_on(d))
    updateRadioButtons(session, "start_from", choices = .start_choices(d), selected = "deck")
    updateNumericInput(session, "horizon", value = .deck_years(d))
    if (! is.null(d$start_year)) updateNumericInput(session, "start_year", value = d$start_year)
    herds <- .deck_herds(settings()$parm_dir)
    updateCheckboxGroupInput(session, "simulate", choices = herds, selected = .free_herds(d))
    for (id in c("act_herds", "max_herds")) updateSelectizeInput(session, id, choices = herds, selected = character())
    updateSelectInput(session, "bd_herd", choices = herds)
    updateRadioButtons(session, "ipopstatesv", selected = as.character(d$ipopstatesv))
    updateCheckboxInput(session, "block_out", value = d$blocks)
    updateCheckboxInput(session, "encroach_on", value = d$encroach)
    updateNumericInput(session, "dispfac", value = d$dispfac)
    for (e in list(c("mgmt_empty", "management removals", "mgmt"), c("bd_empty", "burden", "burden"), c("pd_empty", "predators", "predator")))
      updateRadioButtons(session, e[1], selected = "deck", choices = stats::setNames(
        c("deck", "off"), c(sprintf("leave the deck's own %s (%s)", e[2], .on_off(d$on[[e[3]]])), sprintf("run without %s", e[2]))))
    showNotification("The Build run tab now shows the values of this deck.", type = "message", duration = 5)
  })

  # ---- Project tab ----
  output$paths <- renderTable({
    p <- ns$.sv_app_check_paths(settings())
    p$exists <- ifelse(p$exists, "yes", "MISSING")
    p
  })
  output$herds <- renderTable({
    h <- ns$sv_herds(); own <- deck()$ipopfix
    data.frame(herd = h$herd, name = h$name, species = h$species,
               `in this deck` = if (is.null(own)) "not known" else ifelse(own[h$herd] %in% 0L, "free", "held"), check.names = FALSE)
  })
  output$simcon <- renderTable(ns$.sv_app_simcon_summary(settings()$parm_dir))
  output$deck <- renderTable({
    s <- settings()
    if (!dir.exists(s$parm_dir))
      return(data.frame(check = "parm directory", status = "error",
                        detail = s$parm_dir))
    tryCatch(as.data.frame(ns$sv_validate_deck(s$parm_dir, quiet = TRUE)),
             error = function(e) data.frame(check = "validation",
                                            status = "error",
                                            detail = conditionMessage(e)))
  })

  # ---- Build-run tab ----
  # Select-all / clear shortcuts for the "simulate population dynamics" list.
  observeEvent(input$sim_all, {
    updateCheckboxGroupInput(session, "simulate",
                             selected = unname(.deck_herds(settings()$parm_dir)))
  })
  observeEvent(input$sim_none, {
    updateCheckboxGroupInput(session, "simulate", selected = character(0))
  })

  # I-22: the choice of the start. The app hands it to the package, which sets year,
  # start state and maps, and says why where it cannot
  from_2025 <- reactive(identical(input$start_from, "2025"))
  output$start_from_note <- renderUI({
    if (! from_2025()) return(if (identical(input$resolution, "500") || identical(input$resolution, "deck") && identical(deck()$resolution, 500L))
      helpText("From 2025 works at 100 m only: there is no start state of December 2024 at 500 m."))
    shiny::tagList(
      if (is.null(live()$value)) shiny::tags$div(class = "alert alert-danger", paste("This run cannot be made:", live()$error)),
      # the climate runs draw their weather another way
      if (isTRUE(input$random_weather) && ! (isTRUE(input$cna_climate_change) && identical(input$run_mode, "ssp"))) shiny::tags$div(class = "alert alert-warning",
        "Random weather draws from the years of the weather file from the start year on. From 2025 that is 2025 alone: every year of the run would have its weather."),
      helpText(ns$.SV_START_FROM_SAYS))
  })

  # Collect the flat UI values, NULL where a widget still shows the deck's own;
  # mgmt actions and a climate writer are folded in from the authoring tabs.
  collect_values <- function() {
    writers <- list()
    if (!is.null(rv$climate))
      writers <- c(writers, list(ns$.sv_app_climate_writer(
        rv$climate$precip_mult, rv$climate$tmin_delta, rv$climate$tmax_delta)))
    for (sp in gather_specs())
      writers <- c(writers, list(ns$.sv_app_writer_from_spec(sp)))
    empty <- c(mgmt = input$mgmt_empty, burden = input$bd_empty, predator = input$pd_empty)
    c(ns$.sv_app_from_widgets(list(
        scenario = input$scenario, seed = input$single_seed, resolution = input$resolution,
        start_year = input$start_year, years = input$horizon,
        random_weather = input$random_weather, spinup = input$spinup,
        simulate = input$simulate, n_herds = length(.deck_herds(settings()$parm_dir)), ipopstatesv = input$ipopstatesv,
        blocks = input$block_out, encroach = input$encroach_on, dispfac = input$dispfac), deck()),
      list(start_from = if (from_2025()) 2025,
           mgmt = if (length(rv$mgmt)) rv$mgmt,
           mgmt_max = if (length(rv$mgmt_max)) rv$mgmt_max,
           fire = if (length(rv$fire)) rv$fire,
           burden = if (length(rv$burden)) rv$burden,
           predator = rv$predator,
           off = names(empty)[empty == "off"],
           writers = writers))
  }

  # S144: what stands beside the choices. The run as set up now: first year and month, months
  # (a climate run begins at the crossover and ends with the future window, as launch_configs() has it)
  climate_mode <- function() identical(input$run_mode, "ssp")
  span_of <- function(vals) {
    if (climate_mode()) {
      v <- rv$ssp %||% cna_values()
      if (.empty(v$year0) || .empty(v$year1) || v$year1 < v$year0) return(NULL)
      return(list(first = as.integer(v$year0), month = if (is.null(vals$start_from)) deck()$start_month else 1L, months = 12L * (as.integer(v$year1) - as.integer(v$year0) + 1L)))
    }
    first <- if (! is.null(vals$start_from)) 2025L else vals$start_year %||% deck()$start_year
    n     <- vals$horizon %||% deck()$horizon
    if (isTRUE(is.finite(first)) && isTRUE(n >= 1)) list(first = as.integer(first), month = if (is.null(vals$start_from)) deck()$start_month else 1L, months = as.integer(n))
  }
  births_in <- reactive(.birth_months(settings()$parm_dir))
  # burden.f lowers births only when the entry's month is the herd's birth month: does it? NA, not known
  births_fall <- function(b) if (b$fec_mult == 1) FALSE else births_in()[b$herd] == b$month
  not_in_deck <- function(herds) {
    out <- setdiff(herds, as.integer(.deck_herds(settings()$parm_dir)))
    if (length(out)) showNotification(sprintf("Not added: this deck has no %s.", paste(.herd_names[out], collapse = ", ")), type = "warning", duration = 10)
    length(out) > 0L
  }
  grid_of <- function(vals) tryCatch(ns$.sv_app_resolution(settings(), vals), error = function(e) NA_integer_)
  # Actions that can do nothing in the run, by name; `none` when no removal is left at all
  idle_notes <- function(vals) {
    span <- span_of(vals); fixed <- vals$ipopfix %||% deck()$ipopfix
    herd <- function(i) paste(.herd_names[i], collapse = ", ")
    is_held <- function(i) ! is.na(fixed[i]) & fixed[i] != 0L
    held    <- function(i) all(is_held(i))
    shut    <- function(i) vapply(as.character(i), function(h) isTRUE(vals$mgmt_max[[h]][2] <= 0), NA, USE.NAMES = FALSE)     # a yearly ceiling of 0
    acts_on <- function(a) a$herds[! is_held(a$herds) & ! shut(a$herds)]
    culls <- lapply(vals$mgmt, function(a) c(
      if (held(a$herds)) sprintf("the run holds %s at the counts", herd(a$herds))
      else if (! length(acts_on(a))) sprintf("the yearly ceiling of %s is 0", herd(a$herds[! is_held(a$herds)])),
      if (isTRUE(a$rate == 0) || isTRUE(a$number == 0) || isTRUE(a$success == 0)) "it asks for no animals",
      .why_never(span, a$months, a$year_start, a$year_end, a$cadence %||% 1L)))
    whole <- vapply(vals$mgmt, function(a) isTRUE(a$target_size == 0) || isTRUE(a$rate == 1), NA)
    say   <- function(what, name, why) if (length(why)) sprintf("%s '%s' will do nothing in this run: %s.", what, name, paste(why, collapse = "; "))
    # an entry on a herd of which one part is left alone
    partly <- unlist(Map(function(a, why) if (! length(why)) {
      no <- a$herds[is_held(a$herds)]; zero <- setdiff(a$herds[shut(a$herds)], no)
      c(if (length(no)) sprintf("Removal '%s' does nothing to %s, which the run holds at the counts.", a$name, herd(no)),
        if (length(zero)) sprintf("Removal '%s' does nothing to %s: the yearly ceiling is 0.", a$name, herd(zero)))
    }, vals$mgmt, culls))
    # an entry acts in its own month only (burden.f): deaths and births both
    birth  <- lapply(vals$burden, function(b) if (b$fec_mult != 1 && ! isTRUE(births_fall(b))) {
      m <- births_in()[b$herd]
      if (is.na(m)) "births are lowered only if its month is the one in which the herd gives birth, which could not be read"
      else sprintf("births are not lowered: it acts in month %d, and the herd gives birth in month %d", b$month, m)
    })
    burden <- Map(function(b, no_birth) c(if (held(b$herd)) "the run holds the herd at the counts", .why_never(span, b$month, b$year_start, b$year_end),
                                          if (b$mort_rate == 0 && isFALSE(births_fall(b))) no_birth), vals$burden, birth)
    grid <- grid_of(vals)
    fire <- lapply(vals$fire, function(a) c(.why_never(span, a$months, a$year_start, a$year_end),
      if (length(a$area_mask) && isTRUE(grid %in% c(100, 500)) && grepl(sprintf("_%d\\.rst$", 600L - grid), a$area_mask))
        sprintf("its map %s is not on the grid of the run (%d m)", a$area_mask, grid)))
    list(span = span, none = length(vals$mgmt) > 0L && all(lengths(culls) > 0L),
         mgmt = c(unlist(Map(function(a, why) say("Removal", a$name, why), vals$mgmt, culls)),
                  unlist(Map(function(a, w, why) if (w && ! length(why)) sprintf("Removal '%s' takes the whole herd (%s), save what a floor, a cap, a ceiling or a success rate below 100 %% leaves.", a$name, herd(acts_on(a))),
                             vals$mgmt, whole, culls)), partly,
                  if (length(vals$mgmt_max) && ! length(vals$mgmt)) "A yearly ceiling is set and no action is listed: the ceiling does nothing. It works only on actions listed on the Management tab."),
         burden = c(unlist(Map(function(b, why) say("The burden of", .herd_names[b$herd], why), vals$burden, burden)),
                    unlist(Map(function(b, why, no_birth) if (length(no_birth) && ! length(why))
                      sprintf("The burden of '%s': %s.%s", .herd_names[b$herd], no_birth, if (b$mort_rate > 0 && isFALSE(births_fall(b))) " Only its extra mortality acts." else ""), vals$burden, burden, birth))),
         fire   = unlist(Map(function(a, why) if (length(why)) sprintf("Burn '%s' cannot work in this run: %s.", a$fname, paste(why, collapse = "; ")), vals$fire, fire)))
  }
  .none_left <- "Nothing is removed at all in this run: your list takes the place of all of the deck's own removals, and none of its actions can act."
  idle_box <- function(notes, none = FALSE) tagList(
    if (none) tags$div(class = "alert alert-danger", .none_left),
    if (length(notes)) tags$div(class = "alert alert-warning", lapply(notes, tags$div)))

  # How the run differs from the deck, one phrase each: the box on Build run, and what is kept with the run
  changes <- function(vals = collect_values(), d = deck()) {
    delta <- function(x) sprintf("rain and snow x %s, lowest temperature %+g degC, highest %+g degC", format(x$precip_mult), x$tmin_delta, x$tmax_delta)
    years <- function(a) sprintf("%s to %s", a$year_start %||% "start", a$year_end %||% "end")
    climate <- climate_mode()
    if (climate) {
      # it has its own start, length and seeds, and reads future weather in place of the deck's file
      span <- span_of(vals); vals["seed"] <- list(NULL); vals$random_weather <- FALSE
      vals["start_year"] <- list(if (is.null(vals$start_from) && ! is.null(span) && ! identical(span$first, as.integer(d$start_year))) span$first)
      vals["horizon"]    <- list(if (! is.null(span) && ! identical(span$months, as.integer(d$horizon))) span$months)
    }
    c(if (! is.null(vals$start_from)) sprintf("start: January 2025, on the plants and soil of December 2024 and the maps of 2023 (the deck: %s)", d$start_year %||% "not known"),
      sub("^encroachment rate", "rate of spread of trees", sub("^aspen encroachment", "spread of trees and shrubs",
          setdiff(ns$.sv_app_departures(vals, d), "changed weather, climate or population input"))),
      if (! is.null(rv$climate)) paste("climate deltas:", delta(rv$climate)),
      if (! is.null(rv$weather_spec) && ! climate) paste("weather deltas:", delta(rv$weather_spec)),
      if (! is.null(rv$pop_spec)) sprintf("herd densities x %s", format(rv$pop_spec$hpopmult[1])),
      vapply(vals$mgmt, function(a) sprintf("removal '%s': %s, month %d, %s, %s %s%s", a$name, paste(.herd_names[a$herds], collapse = ", "), a$months[1], years(a),
                                            a$method, format(a$rate %||% a$target_size %||% a$number), if ((a$cadence %||% 1L) > 1L) sprintf(", every %d years", a$cadence) else ""), ""),
      if (length(vals$mgmt)) unlist(lapply(names(vals$mgmt_max), function(h) { m <- vals$mgmt_max[[h]]
        sprintf("yearly ceiling: %s, %s", .herd_names[as.integer(h)], if (m[1] == 1) sprintf("%g %% of the herd", 100 * m[2]) else sprintf("%g animals", m[2])) })),
      vapply(vals$fire, function(a) sprintf("burn '%s': %s, months %s, %s", a$fname, a$area_mask %||% if ((a$area_id %||% 0L) == 0L) "whole landscape" else paste("area", a$area_id),
                                            paste(a$months, collapse = " "), years(a)), ""),
      vapply(vals$burden, function(b) sprintf("burden of %s: %g %% a year%s, %d to %d", .herd_names[b$herd], 100 * b$mort_rate,
        if (isTRUE(births_fall(b))) sprintf(", births x %g", b$fec_mult) else if (is.na(births_fall(b))) sprintf(", births x %g if its month is the birth month", b$fec_mult) else "", b$year_start, b$year_end), ""),
      if (inherits(vals$predator, "sv_predator")) sprintf("predators: %g wolves%s, %g black bears", vals$predator$wolves, if (isTRUE(vals$predator$wolf_dynamic)) " at the start" else "", vals$predator$bears))
  }

  # the configuration of these values, or why there is none, in the page's words
  try_config <- function(vals) {
    got <- ns$.sv_app_catch(ns$.sv_app_build_config(settings(), vals))
    got$error <- .plain_error(got$error); got$warnings <- .plain(.notable(got$warnings))
    got
  }

  # Single config-assembly path, shared by the Build / Management / Inputs tabs.
  rebuild_config <- function(notify = TRUE) {
    vals <- collect_values()
    got  <- try_config(vals)
    cfg  <- got$value
    if (! is.null(got$error)) showNotification(paste("Config error:", got$error), type = "error", duration = NULL, id = "config_error")
    else removeNotification("config_error")
    # I-6: these used to reach the R console only
    idle <- if (! is.null(cfg)) ns$.sv_app_idle_removals(vals$mgmt, cfg$posture$ipopfix)
    if (length(idle) && grepl("Elk", idle)) idle <- sub("Tick it under", "Leave the elk held (known flaw KF-27); another herd: tick it under", idle, fixed = TRUE)
    for (w in c(got$warnings, idle)) showNotification(w, type = "warning", duration = 20)
    rv$values <- vals
    rv$config <- cfg
    if (notify && !is.null(cfg))
      showNotification("Config updated.", type = "message", duration = 3)
    cfg
  }

  observeEvent(input$build, rebuild_config())
  # I-6: what the tabs describe at this moment; the banner, the Config and script
  # panels and the summary beside Launch used to wait for the Build button
  live <- reactive(try_config(collect_values()))

  # I-6: the deck, or how the choices leave it
  output$deck_note <- renderUI({
    vals <- collect_values(); d <- deck()
    left <- changes(vals, d); idle <- idle_notes(vals)
    lines <- vapply(c("mgmt", "burden", "predator", "fire"), ns$.sv_app_engine_says, character(1), values = vals, deck = d)
    if (! is.null(vals$start_from) && d$fires)
      lines["fire"] <- sub("The fires on the deck's own schedule burn in either case.",
                           "Of the fires on the deck's own schedule only those from 2025 on burn; the Elk Island deck has none after 2024.", lines["fire"], fixed = TRUE)
    tagList(idle_box(unlist(idle[c("mgmt", "burden", "fire")]), idle$none), shiny::tags$div(class = paste("alert", if (length(left)) "alert-info" else "alert-success"),
      tags$b(if (length(left)) "This run differs from the deck in:" else "This run is the deck as it stands."),
      if (length(left)) tags$ul(lapply(left, tags$li)),
      tags$small(lapply(unname(lines), tags$div))))
  })
  output$mgmt_idle <- renderUI({ idle <- idle_notes(collect_values()); idle_box(idle$mgmt, idle$none) })
  output$bd_birth_note <- renderUI({
    m <- births_in()[as.integer(input$bd_herd %||% 1L)]
    helpText(paste0("Births fall only if the month above is the herd's birth month", if (is.na(m)) "." else sprintf(": month %d for %s.", m, .herd_names[as.integer(input$bd_herd %||% 1L)])))
  })
  output$bd_idle   <- renderUI(idle_box(idle_notes(collect_values())$burden))
  output$horizon_note <- renderUI({
    h <- input$horizon; span <- span_of(collect_values())
    if (.empty(h)) helpText(sprintf("Empty: the run has the deck's length, %s years.", .deck_years(deck()) %||% "?"))
    else if (isTRUE(h > 100)) tags$div(class = "alert alert-warning", sprintf("%g years is a very long run%s. The counts end in %d and the weather record of the deck a little later: what comes after is no record.",
      h, if (is.null(time <- .run_time(grid_of(collect_values()), span$months))) "" else sprintf(" (%s)", time), ns$.SV_CENSUS_END))
  })

  # I-19 (notes/397): under the choice of start herds, what the run would say: that a
  # free herd would start with no animals (it is then not launched), or that elk are free
  start_notes <- function(vals) {
    notes <- ns$.sv_app_start_notes(settings(), vals)
    # I-22: that reads the state of 1983; a run from 2025 has another
    if (! is.null(vals$start_from)) {
      folder <- live()$value$spinup_from
      notes["stop"] <- list(if (! is.null(folder)) ns$.sv_empty_herds(as.integer(vals$ipopfix %||% deck()$ipopfix), as.integer(vals$ipopstatesv %||% deck()$ipopstatesv),
                                                                      2L, file.path(folder, "statesvout.bin")))
    }
    notes
  }
  output$start_notes <- renderUI({
    notes  <- start_notes(collect_values())
    limits <- c(ns$.sv_app_free_limits(settings(), collect_values()), if (from_2025()) .limits_2025)
    shiny::tagList(
      if (! is.null(notes$stop)) shiny::tags$div(class = "alert alert-danger", notes$stop),
      if (! is.null(notes$flaw)) shiny::tags$div(class = "alert alert-warning", notes$flaw),
      if (length(limits)) shiny::tags$div(class = "small text-muted", lapply(limits, shiny::tags$p)))
  })

  # Populate the ensemble seeds field with N random 4-digit seeds (1000-9999;
  # all valid -- never the degenerate 1 or the fresh-seed 0). Manual entry stays.
  observeEvent(input$gen_seeds, {
    n <- suppressWarnings(as.integer(input$n_seeds))
    if (is.na(n) || n < 1L) n <- 4L
    seeds <- sample(1000:9999, min(n, 9000L))
    updateTextInput(session, "ens_seeds", value = paste(seeds, collapse = ", "))
  })

  output$config_print <- renderPrint({
    if (is.null(live()$value)) cat("This run cannot be made:", live()$error)
    else cat(.plain(utils::capture.output(print(live()$value))), sep = "\n")
  })

  # v7 W0 0.12: the pinning posture banner (same string as the run print method
  # and MANIFEST.dcf), flagged red when the horizon runs past the observed census
  # -- pinned herds past it are a fixed input, not a projection.
  output$posture_banner <- renderUI({
    cfg <- live()$value
    if (is.null(cfg) || is.null(cfg$posture)) return(NULL)
    past <- tryCatch(isTRUE(cfg$posture$end_year > ns$.SV_CENSUS_END),
                     error = function(e) FALSE)
    if (past)
      shiny::tags$div(class = "sv-posture sv-past-census",
        sprintf("Being set up: %s -- the run goes past the counts, which end in %d: held herds are a fixed input, NOT a projection.",
                .plain(cfg$posture$label), ns$.SV_CENSUS_END))
    else
      shiny::tags$div(class = "sv-posture", paste("Being set up:", .plain(cfg$posture$label)))
  })

  # The "equivalent R" text -- shown in the Build-run tab AND saved verbatim as
  # each run's config/reproduce.R, so the two are identical.
  build_script <- function() {
    # S144: numbers as the run has them; seven digits, R's custom, moved the wind speed
    old <- options(digits = 15); on.exit(options(old))
    vals <- collect_values()
    seeds <- if (identical(input$run_mode, "ensemble"))
      .parse_seeds(input$ens_seeds) else NULL
    base <- ns$.sv_app_script(settings(), vals, tidy = TRUE, ensemble_seeds = seeds,
                      mgmt = if (length(rv$mgmt)) rv$mgmt else NULL,
                      mgmt_max = if (length(rv$mgmt_max)) rv$mgmt_max else NULL,
                      fire = if (length(rv$fire)) rv$fire else NULL,
                      burden = if (length(rv$burden)) rv$burden else NULL,
                      predator = rv$predator,
                      climate = rv$climate, inputs = gather_specs(),
                      workers = if (!is.null(seeds)) input$workers else NULL)
    # SSP mode ran a ClimateNA download + an SSP x seed ensemble (see the run path
    # at `if (identical(input$run_mode, "ssp"))` below), but this script only
    # special-cased "ensemble" -- so the saved reproduce.R was a plain single
    # sv_run of the base config, silently dropping the whole SSP setup. Append the
    # CNA + SSP block, which .sv_app_climatena_script() emits for exactly this
    # (it deliberately emits no config block, so it composes onto `base`).
    # A launch takes the setup as last applied on the Weather tab, and the seeds and workers as they stand now.
    if (identical(input$run_mode, "ssp")) {
      now  <- cna_values()
      base <- paste(base, ns$.sv_app_climatena_script(utils::modifyList(rv$ssp %||% now, now[c("seeds", "workers")])), sep = "\n\n")
    }
    base
  }
  output$script <- renderText(build_script())

  # ---- Management tab ----
  observeEvent(input$act_add, {
    # A-7: one month per action, a whole number 1-12
    mon <- input$act_months
    if (is.null(mon) || length(mon) != 1L || is.na(mon) || mon != round(mon) ||
        mon < 1 || mon > 12) {
      showNotification(paste("Set one month (1-12). An action fires in one month only;",
                             "for removals in several months, add one action per month."),
                       type = "warning", duration = 8)
      return()
    }
    fields <- list(
      name = input$act_name %||% "cull",
      herds = as.integer(input$act_herds),
      months = as.integer(mon),
      cadence = as.integer(input$act_cadence %||% 1L),
      method = input$act_method)
    # S144: the model takes a missing target as 0, the whole herd, and a missing rate or
    # number as nothing to remove (mgmtaction.f)
    val <- input$act_value
    refuse <- function(...) showNotification(paste0("Not added: ", ...), type = "warning", duration = 10)
    if (.empty(val) || val < 0) {
      refuse("the value is empty or below 0. Write ", switch(input$act_method, rate = "the share to remove, such as 0.2 for 20 %.",
             to_size = "the number of animals to leave. 0 removes the whole herd.", "the number of animals to remove."))
      return()
    }
    if (.empty(input$act_cadence) || input$act_cadence < 1) { refuse("the cadence is empty. Write 1 for every year, 2 for every second one."); return() }
    if (! .empty(input$act_year_start) && ! .empty(input$act_year_end) && input$act_year_end < input$act_year_start) {
      refuse(sprintf("the end year (%d) lies before the start year (%d).", as.integer(input$act_year_end), as.integer(input$act_year_start))); return()
    }
    if (! .empty(input$act_cap) && input$act_cap <= 0) { refuse("a cap of 0 is no cap for the model. Leave it empty for none, or write how many animals the action may take at most."); return() }
    fields[[switch(input$act_method, rate = "rate", to_size = "target_size", fixed_number = "number")]] <- val
    if (!is.null(input$act_year_start) && !is.na(input$act_year_start))
      fields$year_start <- as.integer(input$act_year_start)
    if (!is.null(input$act_year_end) && !is.na(input$act_year_end))
      fields$year_end <- as.integer(input$act_year_end)
    # success rate: % in the UI -> 0-1 fraction the engine expects (100% = no-op)
    if (!is.null(input$act_success) && !is.na(input$act_success) &&
        input$act_success != 100)
      fields$success <- input$act_success / 100
    if (!is.null(input$act_floor) && !is.na(input$act_floor))
      fields$floor <- input$act_floor
    if (!is.null(input$act_cap) && !is.na(input$act_cap))
      fields$cap <- input$act_cap
    if (!length(fields$herds)) {
      showNotification("Pick at least one herd.", type = "warning"); return()
    }
    if (not_in_deck(fields$herds)) return()
    if (isTRUE(fields$rate > 1)) {
      showNotification("Not added: a rate is a share of the herd, between 0 and 1. Write 0.2 for 20 %.", type = "warning", duration = 8)
      return()
    }
    a <- tryCatch(do.call(ns$sv_mgmt_action, fields),
                  error = function(e) {
                    showNotification(conditionMessage(e), type = "error",
                                     duration = 8); NULL })
    if (is.null(a)) return()
    cur <- rv$mgmt; cur[[length(cur) + 1L]] <- a; rv$mgmt <- cur
    showNotification(sprintf("Added action '%s'.", a$name), type = "message",
                     duration = 3)
    # what this action, the last of the list, will not do, or that it takes all
    now <- collect_values(); now$mgmt <- list(a)
    for (n in idle_notes(now)$mgmt) showNotification(n, type = "warning", duration = 15)
  })

  # the box starts with a number of animals, which is no rate
  observeEvent(input$act_method, {
    if (identical(input$act_method, "rate") && isTRUE(input$act_value > 1)) updateNumericInput(session, "act_value", value = 0.1)
  }, ignoreInit = TRUE)

  observeEvent(input$act_clear, {
    rv$mgmt <- list()
    showNotification("Cleared actions.", type = "message", duration = 3)
  })

  # Per-herd annual removal ceiling (mgmt_max): keyed list herd -> c(mode, value);
  # mode 1 = proportion of year-start herd (UI % -> fraction), mode 0 = absolute.
  observeEvent(input$max_add, {
    herds <- as.integer(input$max_herds)
    if (!length(herds)) {
      showNotification("Pick at least one herd.", type = "warning"); return()
    }
    if (not_in_deck(herds)) return()
    mode <- as.integer(input$max_mode)
    v <- input$max_value
    if (is.null(v) || is.na(v)) {
      showNotification("Enter a ceiling value.", type = "warning"); return()
    }
    value <- if (mode == 1L) v / 100 else v          # % -> fraction for proportion
    cur <- rv$mgmt_max %||% list()
    for (h in herds) cur[[as.character(h)]] <- c(mode, value)
    rv$mgmt_max <- cur
    showNotification(sprintf("Set ceiling on herd(s) %s.",
                             paste(herds, collapse = " ")),
                     type = "message", duration = 3)
  })

  observeEvent(input$max_clear, {
    rv$mgmt_max <- list()
    showNotification("Cleared annual ceilings.", type = "message", duration = 3)
  })

  output$mgmt_max_table <- renderTable({
    mm <- rv$mgmt_max %||% list()
    if (!length(mm)) return(data.frame(ceiling = "(none set)"))
    do.call(rbind, lapply(names(mm), function(h) {
      v <- mm[[h]]
      data.frame(herd = .herd_names[as.integer(h)],
                 limit = if (v[1] == 1) sprintf("%.0f%% of year-start herd", 100 * v[2])
                         else sprintf("%g head / yr", v[2]),
                 stringsAsFactors = FALSE)
    }))
  })

  observeEvent(input$mgmt_apply, {
    rebuild_config()
    showNotification(
      ns$.sv_app_engine_says("mgmt", rv$values, deck()),
      type = "message", duration = 4)
  })

  output$mgmt_deck <- renderUI(.lines(c(paste0("Switched ", .on_off(deck()$on[["mgmt"]]), " in this deck."), ns$.sv_app_deck_removals(settings()$parm_dir))))

  output$mgmt_table <- renderTable({
    if (!length(rv$mgmt)) return(data.frame(action = "(no actions yet)"))
    do.call(rbind, lapply(rv$mgmt, function(a) data.frame(
      action = a$name,
      herds = paste(.herd_names[a$herds], collapse = ", "),
      months = paste(a$months, collapse = " "),
      cadence = a$cadence %||% 1L,
      years = sprintf("%s-%s", a$year_start %||% "start", a$year_end %||% "end"),
      method = a$method %||% "",
      value = a$rate %||% a$target_size %||% a$number %||% NA,
      success = sprintf("%g%%", 100 * (a$success %||% 1)),
      stringsAsFactors = FALSE)))
  })

  output$mgmt_preview <- renderText({
    if (!length(rv$mgmt)) return("(add actions to preview mgmt_actions.prm)")
    paste(vapply(rv$mgmt, ns$sv_format_mgmt_action, character(1)),
          collapse = "\n")
  })

  # ---- Burden tab (un-modeled mortality / fecundity) ----
  observeEvent(input$bd_add, {
    wrong <- c(if (.empty(input$bd_y0) || .empty(input$bd_y1)) "the start or the end year is empty."
               else if (input$bd_y1 < input$bd_y0) sprintf("the end year (%d) lies before the start year (%d).", as.integer(input$bd_y1), as.integer(input$bd_y0)),
               if (.empty(input$bd_month) || ! input$bd_month %in% 1:12) "the month must be a whole number from 1 to 12.",
               if (.empty(input$bd_mort) || input$bd_mort < 0 || input$bd_mort > 100) "the extra mortality must be from 0 to 100 % a year.",
               if (.empty(input$bd_fec) || input$bd_fec < 0) "the births multiplier must be 0 or more (1 = no effect).")
    if (length(wrong)) { showNotification(paste("Not added:", paste(wrong, collapse = " ")), type = "warning", duration = 10); return() }
    if (not_in_deck(as.integer(input$bd_herd))) return()
    b <- tryCatch(ns$sv_burden(as.integer(input$bd_herd),
                               as.integer(input$bd_y0), as.integer(input$bd_y1),
                               month = as.integer(input$bd_month),
                               mort_rate = (input$bd_mort %||% 0) / 100,
                               fec_mult = input$bd_fec %||% 1),
                  error = function(e) { showNotification(conditionMessage(e),
                    type = "error", duration = 8); NULL })
    if (is.null(b)) return()
    cur <- rv$burden; cur[[length(cur) + 1L]] <- b; rv$burden <- cur
    showNotification("Added burden entry.", type = "message", duration = 3)
    now <- collect_values(); now$burden <- list(b)
    for (n in idle_notes(now)$burden) showNotification(n, type = "warning", duration = 15)
  })

  observeEvent(input$bd_clear, {
    rv$burden <- list()
    showNotification("Cleared burden entries.", type = "message", duration = 3)
  })

  # Load entries from the project deck's burden.prm (the single source of truth, so
  # edits to that file propagate here); fall back to the built-in defaults only if
  # the deck has no burden.prm.
  observeEvent(input$bd_defaults, {
    f <- file.path(settings()$parm_dir, "burden.prm")
    if (file.exists(f)) {
      df <- tryCatch(ns$sv_read_burden(f), error = function(e) NULL)
      if (!is.null(df) && nrow(df)) {
        rv$burden <- lapply(seq_len(nrow(df)), function(i)
          ns$sv_burden(df$herd[i], df$year_start[i], df$year_end[i],
                       month = df$month[i], mort_rate = df$mort_rate[i],
                       fec_mult = df$fec_mult[i]))
        showNotification(sprintf("Loaded %d entr%s from the deck's burden.prm.",
                                 nrow(df), if (nrow(df) == 1L) "y" else "ies"),
                         type = "message", duration = 3)
        return()
      }
    }
    showNotification("The deck lists no burden (burden.prm): nothing to load.",
                     type = "warning", duration = 6)
  })

  observeEvent(input$bd_apply, {
    rebuild_config()
    showNotification(
      ns$.sv_app_engine_says("burden", rv$values, deck()),
      type = "message", duration = 4)
  })

  output$bd_table <- renderTable({
    if (!length(rv$burden)) return(data.frame(burden = "(none yet)"))
    do.call(rbind, lapply(rv$burden, function(b) data.frame(
      herd = .herd_names[b$herd], years = sprintf("%d-%d", b$year_start, b$year_end),
      month = b$month, `mort_%/yr` = sprintf("%.1f", 100 * b$mort_rate),
      fec_mult = b$fec_mult, check.names = FALSE, stringsAsFactors = FALSE)))
  })

  output$bd_preview <- renderText({
    if (!length(rv$burden)) return("(add entries to preview burden.prm)")
    f <- tempfile(); on.exit(unlink(f))
    ns$sv_write_burden(rv$burden, f); paste(readLines(f), collapse = "\n")
  })

  # ---- Predator tab ----
  observeEvent(input$pd_apply, {
    rv$predator <- if (isTRUE(input$pd_enable)) ns$sv_predator(
      wolves = input$pd_wolves %||% 5, bears = input$pd_bears %||% 50,
      wolf_dynamic = isTRUE(input$pd_wolf_dyn), bear_dynamic = FALSE)
    rebuild_config()
    showNotification(ns$.sv_app_engine_says("predator", rv$values, deck()), type = "message", duration = 4)
  })

  observeEvent(input$pd_clear, {
    rv$predator <- NULL
    updateCheckboxInput(session, "pd_enable", value = FALSE)
    rebuild_config()
    showNotification(ns$.sv_app_engine_says("predator", rv$values, deck()), type = "message", duration = 4)
  })

  .lines <- function(x) tagList(lapply(x, tags$div))
  output$bd_deck <- renderUI(tagList(tags$div(sprintf("Switched %s in this deck.", .on_off(deck()$on[["burden"]]))),
                                     .lines(ns$.sv_app_deck_burden(settings()$parm_dir))))
  output$pd_deck <- renderUI(tagList(tags$div(sprintf("Switched %s in this deck.", .on_off(deck()$on[["predator"]]))),
                                     .lines(ns$.sv_app_deck_predators(settings()$parm_dir))))
  output$pd_preview <- renderText({
    p <- rv$predator
    if (is.null(p)) return(ns$.sv_app_engine_says("predator", collect_values(), deck()))
    sprintf(paste0("ipredmodl = 1\n",
                   "wolves = %g (%s)\n", "bears  = %g (as given)\n\n",
                   "Bears stand at the number given. For a changing bear population, apply\n",
                   "a rising predpop.dat via sv_write_predpop() (guide 5.10). Predation\n",
                   "removes only free prey (ipopfix = 0)."),
            p$wolves, if (p$wolf_dynamic) "then worked out from their prey" else "as given", p$bears)
  })

  # ---- Fire tab ----
  # Build one sv_fire_action() from the widgets. The UI collects friendly units
  # (% moisture/curing, km/h wind, FFMC); we convert to the engine's native units
  # (moisture fraction, m/s wind) so the stored spec -- and the equivalent R
  # script -- match what the model reads.
  # where it may burn: the maps on the grid of the run
  # the cells of a map that mapprm.prm names; NULL where it names none or it cannot be read
  map_cells <- function(key) tryCatch({
    chosen <- ns$.sv_app_opt(collect_values()$resolution)
    prm    <- ns$sv_read_parm(file.path(settings()$parm_dir, if (is.null(chosen)) "mapprm.prm" else sprintf("mapprm%d.prm", as.integer(chosen))))
    map    <- trimws(ns$sv_get_parm(prm, key)[1])
    if (nzchar(map) && tolower(map) != "none") terra::values(terra::rast(file.path(settings()$gis_dir, map)))
  }, error = function(e) NULL, warning = function(w) NULL)
  burn_units <- reactive({ x <- sort(unique(as.vector(map_cells("cullmap")))); x[x > 0] })
  observe({
    places <- .fire_places(settings()$gis_dir, grid_of(collect_values()), burn_units()); chosen <- isolate(input$fire_area)
    updateSelectInput(session, "fire_area", choices = places, selected = if (isTRUE(chosen %in% places)) chosen else "")
  })
  # km2 of the cells that hold vegetation, which are those simulated
  landscape_km2 <- reactive(if (! is.null(x <- map_cells("vegmap"))) sum(x > 0, na.rm = TRUE) * (grid_of(collect_values()) / 1000)^2)
  whole_place <- function() isTRUE(as.character(input$fire_area) == "0") && ! nzchar(input$fire_mask %||% "")
  whole_says  <- function() sprintf("Whole landscape: the action may set light to all%s that the model simulates, in every year and month it is allowed. In a trial one such action burned nearly all of it in each of two years.",
                                    if (is.null(landscape_km2())) " the ground" else sprintf(" %.0f km2", landscape_km2()))
  output$fire_area_note <- renderUI(if (whole_place()) tags$div(class = "alert alert-warning", whole_says())
                                    else if (! length(burn_units())) helpText("This deck names no burn units (cullmap in mapprm.prm is empty). The maps shown are those of North and South on the grid of the run."))
  observeEvent(input$fire_add, {
    refuse <- function(...) showNotification(paste0("Not added: ", ...), type = "warning", duration = 10)
    months <- .parse_ints(input$fire_months)
    if (!length(months)) {
      showNotification("Set at least one season month.", type = "warning"); return()
    }
    fields <- list(name = input$fire_name %||% "burn", months = months)
    if (!is.null(input$fire_mask) && nzchar(input$fire_mask))
      fields$area_mask <- input$fire_mask
    else
      if (.empty(input$fire_area) || ! nzchar(input$fire_area)) { refuse("choose where to burn: one of the maps, a map of your own, or the whole landscape."); return() }
      else if (grepl("\\.rst$", input$fire_area)) fields$area_mask <- input$fire_area
      else fields$area_id <- as.integer(input$fire_area)
    if (!is.null(input$fire_fmdead) && !is.na(input$fire_fmdead))
      fields$fmdead_max <- input$fire_fmdead / 100                # % -> fraction
    if (!is.null(input$fire_cure) && !is.na(input$fire_cure) && input$fire_cure > 0)
      fields$cure_min <- input$fire_cure
    if (!is.null(input$fire_fuel) && !is.na(input$fire_fuel))
      fields$fueltot_min <- input$fire_fuel
    fields$ignite_mode <- input$fire_mode %||% "whole_unit"
    # without its hectares the model burns the whole unit (firemgmt.f)
    if (identical(fields$ignite_mode, "target_area") && (.empty(input$fire_targ) || input$fire_targ <= 0)) { refuse("give the target area in hectares, or choose the whole unit."); return() }
    if (! .empty(input$fire_y0) && ! .empty(input$fire_y1) && input$fire_y1 < input$fire_y0) {
      refuse(sprintf("the end year (%d) lies before the start year (%d).", as.integer(input$fire_y1), as.integer(input$fire_y0))); return()
    }
    if (identical(fields$ignite_mode, "target_area") &&
        !is.null(input$fire_targ) && !is.na(input$fire_targ))
      fields$target_ha <- input$fire_targ
    if (!is.null(input$fire_wind) && !is.na(input$fire_wind))
      fields$pburnwind <- input$fire_wind / 3.6                   # km/h -> m/s
    if (!is.null(input$fire_ffmc) && !is.na(input$fire_ffmc))
      fields$pburnfmdead <- ns$sv_ffmc_to_moisture(input$fire_ffmc)
    if (!is.null(input$fire_fbbulk) && !is.na(input$fire_fbbulk))
      fields$pfbbulk <- input$fire_fbbulk
    if (!is.null(input$fire_cadence) && !is.na(input$fire_cadence))
      fields$cadence <- as.integer(input$fire_cadence)
    if (!is.null(input$fire_anncap) && !is.na(input$fire_anncap))
      fields$annual_area_cap <- input$fire_anncap
    if (!is.null(input$fire_maxwk) && !is.na(input$fire_maxwk))
      fields$max_per_week <- as.integer(input$fire_maxwk)
    if (!is.null(input$fire_y0) && !is.na(input$fire_y0))
      fields$year_start <- as.integer(input$fire_y0)
    if (!is.null(input$fire_y1) && !is.na(input$fire_y1))
      fields$year_end <- as.integer(input$fire_y1)
    a <- tryCatch(do.call(ns$sv_fire_action, fields),
                  error = function(e) {
                    showNotification(conditionMessage(e), type = "error",
                                     duration = 8); NULL })
    if (is.null(a)) return()
    cur <- rv$fire; cur[[length(cur) + 1L]] <- a; rv$fire <- cur
    showNotification(sprintf("Added fire action '%s'.", a$fname),
                     type = "message", duration = 3)
    now <- collect_values(); now$fire <- list(a)
    for (n in c(if (whole_place()) whole_says(), idle_notes(now)$fire)) showNotification(n, type = "warning", duration = 15)
  })

  observeEvent(input$fire_clear, {
    rv$fire <- list()
    showNotification("Cleared fire actions.", type = "message", duration = 3)
  })

  observeEvent(input$fire_apply, {
    rebuild_config()
    showNotification(
      ns$.sv_app_engine_says("fire", rv$values, deck()),
      type = "message", duration = 4)
  })

  output$fire_table <- renderTable({
    if (!length(rv$fire)) return(data.frame(action = "(no fire actions yet)"))
    do.call(rbind, lapply(rv$fire, function(a) data.frame(
      action = a$fname,
      unit = if (!is.null(a$area_mask)) a$area_mask
             else as.character(a$area_id %||% 0L),
      months = paste(a$months, collapse = " "),
      fmdead_max = a$fmdead_max %||% NA,
      cure_min = a$cure_min %||% NA,
      ignite = a$ignite_mode %||% "whole_unit",
      target_ha = a$target_ha %||% NA,
      wind_ms = round(a$pburnwind %||% NA, 2),
      stringsAsFactors = FALSE)))
  })

  output$fire_preview <- renderText({
    if (!length(rv$fire)) return("(add actions to preview fire_actions.prm)")
    paste(vapply(rv$fire, ns$sv_format_fire_action, character(1)),
          collapse = "\n")
  })

  # ---- Inputs: Climate ----
  observeEvent(input$clim_apply, {
    rv$climate <- if (isTRUE(input$clim_on))
      list(precip_mult = input$clim_precip %||% 1,
           tmin_delta = input$clim_tmin %||% 0,
           tmax_delta = input$clim_tmax %||% 0) else NULL
    rebuild_config()
    showNotification(
      if (is.null(rv$climate)) "Climate off." else "Climate deck attached.",
      type = "message", duration = 3)
  })

  # S144: the same warming on both tabs counts twice
  twice <- function() if (! is.null(rv$climate) && ! is.null(rv$weather_spec)) tags$div(class = "alert alert-warning",
    "Climate deltas and Weather deltas are both applied: the run has the two changes on top of each other. Untick one and press its Apply, unless you mean that.")
  output$clim_twice <- renderUI(twice()); output$wth_twice <- renderUI(twice())
  output$clim_summary <- renderText({
    if (is.null(rv$climate))
      return("No climate change attached. Tick the box and Apply to add a climchg.prm to every run.")
    sprintf("precip x %s, tmin %+g degC, tmax %+g degC (written as climchg.prm)",
            rv$climate$precip_mult, rv$climate$tmin_delta, rv$climate$tmax_delta)
  })

  # ---- Weather / Climate (SSP): ClimateNA setup; run from Run & monitor ----
  # Setup lives here; the SSP x seed members are queued into the Run & monitor run
  # pool (via launch_configs(), below), so they appear in the Runs table like any
  # seed-ensemble run.
  cna_data <- reactiveVal(NULL)      # parm/weather/ CSV cache path
  cna_msg  <- reactiveVal("No ClimateNA data downloaded yet.")

  # Climate-tab inputs; seeds + workers come from the Run & monitor tab.
  cna_values <- reactive({
    list(lat = input$cna_lat, lon = input$cna_lon, elev = input$cna_elev,
         climate_change = isTRUE(input$cna_climate_change),
         ssps = input$cna_ssps, year0 = input$cna_y0, year1 = input$cna_y1,
         use_historic = isTRUE(input$cna_use_historic),
         hist_y0 = input$cna_hist_y0, hist_y1 = input$cna_hist_y1,
         k_temp = input$cna_ktemp, k_precip = input$cna_kprecip,
         block = input$cna_block,
         seeds = .parse_seeds(input$ens_seeds), workers = input$workers)
  })

  # The Weather-tab script shows only the ClimateNA download + SSP-ensemble code;
  # it references the `config` built on the Build-run tab (no config block here, so
  # editing weather options no longer re-renders / blocks the Build-run script).
  output$cna_script <- renderText({
    v <- cna_values()
    if (! v$climate_change && ! v$use_historic) if (isTRUE(input$random_weather)) "This run draws its weather years at random from the deck's own record. The script is on the Build run tab."
      else "Off: this run uses the deck's own weather. Tick one of the boxes to set up other weather."
    else if (v$climate_change && isTRUE(v$year1 < v$year0)) .short_run(v)
    else { old <- options(digits = 15); on.exit(options(old)); ns$.sv_app_climatena_script(v) }
  })
  .short_run <- function(v) sprintf("The run ends in %d, before the future weather begins (%d). Make the run longer on the Build run tab, or the crossover earlier.", as.integer(v$year1), as.integer(v$year0))
  output$cna_dl_status <- renderText(cna_msg())

  observeEvent(input$cna_download, {
    v   <- cna_values()
    csv <- ns$.sv_app_climatena_csv_path(settings(), v)
    existing <- if (file.exists(csv))
      tryCatch(unique(utils::read.csv(csv, stringsAsFactors = FALSE)$prd),
               error = function(e) character()) else character()
    target  <- ns$.sv_app_climatena_target_prds(v)
    missing <- ns$.sv_app_climatena_missing_prds(existing, target)
    if (!length(missing)) {
      cna_data(csv)
      cna_msg(sprintf("All %d requested period(s) already cached.\n%s",
                      length(target), csv))
      showNotification("Already downloaded; nothing new to fetch.",
                       type = "message", duration = 3); return()
    }
    acc <- if (file.exists(csv))
      tryCatch(utils::read.csv(csv, stringsAsFactors = FALSE), error = function(e) NULL)
      else NULL
    dir.create(dirname(csv), recursive = TRUE, showWarnings = FALSE)
    # Bail out cleanly if the cache file is locked (e.g. open in Excel) -- before
    # spending any throttled API calls.
    if (file.exists(csv)) {
      con <- suppressWarnings(tryCatch(file(csv, open = "a"), error = function(e) NULL))
      if (is.null(con)) {
        cna_msg(sprintf("Cannot write %s\nIt looks open in another program (e.g. Excel) -- close it and try again.",
                        csv))
        showNotification("Weather CSV is locked (open in Excel?). Close it and try again.",
                         type = "error", duration = 10); return()
      }
      close(con)
    }
    got <- 0L; stopped <- NULL; locked <- FALSE
    withProgress(message = "Downloading ClimateNA (throttled)...", value = 0, {
      for (p in missing) {
        one <- tryCatch(sv_download_climatena(v$lat, v$lon, v$elev, p, quiet = TRUE),
                        error = function(e) { stopped <<- conditionMessage(e); NULL })
        if (is.null(one)) break
        new_acc <- rbind(acc, as.data.frame(one))
        if (!tryCatch({ utils::write.csv(new_acc, csv, row.names = FALSE); TRUE },
                      error = function(e) { locked <<- TRUE; FALSE })) break
        acc <- new_acc
        got <- got + 1L
        incProgress(1 / length(missing), detail = p)
      }
    })
    if (locked) {
      cna_msg(sprintf("Stopped after %d period(s): cannot write %s\nClose it (e.g. in Excel) and re-download to resume.",
                      got, csv))
      showNotification("Weather CSV is locked (open in Excel?). Close it and try again.",
                       type = "error", duration = 10); return()
    }
    if (got > 0L) cna_data(csv)
    cna_msg(sprintf("Fetched %d of %d new period(s)%s.\n%s",
                    got, length(missing),
                    if (!is.null(stopped)) " -- stopped (likely throttled; re-click to resume)" else "",
                    csv))
    showNotification(
      sprintf("Fetched %d period(s)%s.", got,
              if (!is.null(stopped)) "; throttled -- re-click later" else ""),
      type = if (is.null(stopped)) "message" else "warning", duration = 5)
  })

  # Apply the climate/SSP setup to the run config (used by Run & monitor, SSP mode).
  observeEvent(input$cna_apply, {
    v <- cna_values()
    if (! v$climate_change && ! v$use_historic) {
      showNotification("Nothing to apply: neither climate change nor ClimateNA weather is ticked. Random weather counts as soon as it is ticked.", type = "message", duration = 8)
      return()
    }
    csv <- cna_data()
    if (is.null(csv)) {
      cand <- ns$.sv_app_climatena_csv_path(settings(), v)
      if (file.exists(cand)) csv <- cand
    }
    v$csv <- csv
    rv$ssp <- v
    showNotification(
      if (is.null(csv))
        "Applied -- but no ClimateNA data yet; click Download (or it loads from parm/weather/ at run)."
      else "Applied. Run it from the Run & monitor tab (mode = SSP climate ensemble).",
      type = "message", duration = 5)
  })

  # Build the (SSP x seed) member configs from the applied Weather setup, to be
  # queued into the run pool by launch_configs() (so each shows up in the Runs
  # table like a seed-ensemble member). Stops with a message on any problem
  # (caught by the Launch observer). Trajectories are generated R-side at launch.
  ssp_member_configs <- function() {
    if (is.null(rv$config)) stop("Build a config on the Build-run tab first.")
    if (is.null(rv$ssp)) stop("Apply a Weather config first (Weather tab).")
    v <- rv$ssp
    seeds <- .parse_seeds(input$ens_seeds)
    if (!length(seeds)) stop("Enter ensemble seeds (each >= 2).")
    csv <- v$csv
    if (is.null(csv)) {
      cand <- ns$.sv_app_climatena_csv_path(settings(), v)
      if (file.exists(cand)) csv <- cand
    }
    if (is.null(csv) || !file.exists(csv))
      stop("Download ClimateNA on the Weather tab first.")
    cna <- utils::read.csv(csv, stringsAsFactors = FALSE)
    cna$month <- as.integer(cna$month); cna$value <- as.numeric(cna$value)
    hist <- isTRUE(v$use_historic)
    deltas <- ns$sv_climate_deltas(
      cna, baseline = if (hist) "historic_year" else "historic_normal")
    ssps <- intersect(v$ssps %||% unique(deltas$scenario), unique(deltas$scenario))
    if (!length(ssps)) stop("No SSP scenarios in the downloaded ClimateNA data.")
    if (isTRUE(v$year1 < v$year0)) stop(.short_run(v))
    years <- as.integer(v$year0):as.integer(v$year1)
    if (hist) {
      h <- cna[cna$kind == "historic_year" &
               cna$variable %in% c("tmin", "tmax", "prec"), ]
      if (!nrow(h)) stop("No annual historic data downloaded yet; click Download.")
      obs <- data.frame(year = as.integer(h$period), variable = h$variable,
                        month = h$month, value = h$value)
    } else {
      # D-135: the fallback must not be weather1983-2020.dat (shuffled year
      # labels + -99 sentinels); it becomes the SSP change-factor baseline.
      obs <- file.path(settings()$parm_dir,
                       deck_file("wthfile", "weather1901-2025.dat"))
    }
    co2map <- ns$.sv_resolve_co2(NULL, ssps, years)
    scen <- ns$.sv_climate_scenarios_build(
      obs, deltas, ssps, seeds, years, v$k_temp %||% 1, v$k_precip %||% 1,
      as.integer(v$block %||% 1), NULL, "weather_future.dat",
      co2map = co2map, mwthfile = "weather.prm")
    # Keep the Build-run scenario name and tag the SSP: run id (and tidy split)
    # become "<scenario>_<ssp>_seed<n>" + an `ssp` column, retaining the name.
    base_scen <- rv$config$scenario %||% "unnamed"
    lapply(scen, function(sc) {
      cfg <- ns$.sv_apply_scenario(rv$config, sc)
      cfg$scenario <- paste0(base_scen, "_", sc$name)
      cfg
    })
  }

  # The deck's weather/population filenames (from simcon.prm).
  deck_file <- function(key, default) {
    p <- file.path(settings()$parm_dir, "simcon.prm")
    if (!file.exists(p)) return(default)
    v <- tryCatch(ns$sv_get_parm(ns$sv_read_parm(p), key),
                  error = function(e) NULL)
    if (is.null(v) || !length(v)) default else as.character(v[1])
  }

  # Start year: defaults to the deck's nystrt; with a warm start it is LOCKED to
  # the warm-start year (deck nystrt = first year after the spin-up state), since
  # the saved state is that year's condition and the weather record begins there.
  was_2025 <- FALSE
  output$start_year_ui <- renderUI({
    deck_ny <- if (from_2025()) 2025L else suppressWarnings(as.integer(deck_file("nystrt", NA)))
    left_2025 <- was_2025 && ! from_2025()             # the 2025 the box was locked at is not a choice
    was_2025 <<- from_2025()
    if (isTRUE(input$spinup)) {
      ni <- numericInput("start_year", "Start year (locked to warm-start year)",
                         value = deck_ny, step = 1)
      ni$children <- lapply(ni$children, function(ch) {
        if (!is.null(ch$name) && identical(ch$name, "input"))
          ch$attribs$disabled <- "disabled"
        ch
      })
      ni
    } else {
      cur <- isolate(input$start_year)
      numericInput("start_year", "Start year",
                   value = if (!is.null(cur) && is.finite(cur) && ! (left_2025 && cur == 2025)) cur else deck_ny,
                   step = 1)
    }
  })

  # The weather timeline is tied to the Build-run config: historic start = start
  # year, future end = start year + horizon, and historic end == future start is
  # the single crossover where observed weather hands off to the SSP projection.
  eff_horizon_yrs <- function() {
    h <- input$horizon
    if (!is.null(h) && is.finite(h) && h > 0) return(as.integer(h))
    nm <- suppressWarnings(as.integer(deck_file("nmnths", NA)))   # deck default
    if (!is.na(nm) && nm > 0) as.integer(round(nm / 12)) else NA_integer_
  }
  start_yr <- function() {
    if (from_2025()) return(2025L)
    s <- input$start_year
    if (!is.null(s) && is.finite(s)) return(as.integer(s))
    suppressWarnings(as.integer(deck_file("nystrt", NA)))
  }
  observe({                                          # historic start = start year
    # I-22: a run from 2025 keeps the observed record from the deck's year on; from
    # its own start year on there would be one year of it
    s <- if (from_2025()) suppressWarnings(as.integer(deck_file("nystrt", NA))) else start_yr()
    if (!is.na(s) && !identical(as.integer(input$cna_hist_y0 %||% NA_integer_), s))
      updateNumericInput(session, "cna_hist_y0", value = s)
  })
  observe({                                          # future end = start + horizon
    s <- start_yr(); h <- eff_horizon_yrs()
    if (!is.na(s) && !is.na(h) &&
        !identical(as.integer(input$cna_y1 %||% NA_integer_), s + h))
      updateNumericInput(session, "cna_y1", value = s + h)
  })
  # I-22: a climate run from 2025 begins at the crossover, which goes there with the
  # start, and back to what it was
  crossover <- NULL
  observeEvent(from_2025(), {
    if (from_2025()) crossover <<- input$cna_y0
    to <- if (from_2025()) 2025L else crossover
    if (! is.null(to)) for (id in c("cna_hist_y1", "cna_y0")) updateNumericInput(session, id, value = to)
    if (! is.null(rv$ssp)) {                           # applied for the other start: its years are no longer those shown
      rv$ssp <- NULL
      showNotification("The start of the run has changed, and with it the years of the climate runs. Press Apply to config on the Weather tab again.", type = "warning", duration = 10)
    }
  }, ignoreInit = TRUE)
  observeEvent(input$cna_hist_y1, {                  # crossover: future start mirrors
    v <- input$cna_hist_y1
    if (!is.null(v) && is.finite(v) && !identical(input$cna_y0, v))
      updateNumericInput(session, "cna_y0", value = v)
  })
  observeEvent(input$cna_y0, {                       # crossover: historic end mirrors
    v <- input$cna_y0
    if (!is.null(v) && is.finite(v) && !identical(input$cna_hist_y1, v))
      updateNumericInput(session, "cna_hist_y1", value = v)
  })

  # ---- Inputs: Weather ----
  observeEvent(input$wth_apply, {
    rv$weather_spec <- if (isTRUE(input$wth_on))
      list(kind = "weather", file = deck_file("wthfile", "weather.txt"),
           precip_mult = input$wth_precip %||% 1, tmin_delta = input$wth_tmin %||% 0,
           tmax_delta = input$wth_tmax %||% 0) else NULL
    rebuild_config()
    showNotification(
      if (is.null(rv$weather_spec)) "Weather generator off." else
        "Weather series will be regenerated for each run.",
      type = "message", duration = 3)
  })
  output$wth_summary <- renderText({
    if (is.null(rv$weather_spec))
      return("No weather generation. Tick the box and Apply to rewrite the deck weather file per run.")
    s <- rv$weather_spec
    sprintf("rewrite %s: precip x %s, tmin %+g, tmax %+g",
            s$file, s$precip_mult, s$tmin_delta, s$tmax_delta)
  })

  # ---- Inputs: Population ----
  observeEvent(input$pop_apply, {
    rv$pop_spec <- if (isTRUE(input$pop_on))
{
      # one value for each herd of the file, as the model reads them and the script needs them
      file <- deck_file("hpopfile", "conspops.txt")
      n    <- if (file.exists(from <- file.path(settings()$parm_dir, file))) ns$sv_read_population(from)$nhrd else length(.herd_names)
      list(kind = "population", file = file, hpopmult = rep(input$pop_mult %||% 1, n))
    } else NULL
    rebuild_config()
    showNotification(
      if (is.null(rv$pop_spec)) "Density multiplier off." else
        sprintf("Density x %s applied (ipopmult = 1).", input$pop_mult),
      type = "message", duration = 3)
  })
  output$pop_summary <- renderText({
    if (is.null(rv$pop_spec))
      return("No density change. Tick the box and Apply to scale herd densities (the 0.5x/1x/2x sweep).")
    sprintf("density x %s on %s (ipopmult = 1, hpopmult set)",
            rv$pop_spec$hpopmult[1], rv$pop_spec$file)
  })

  # ---- Inputs: Raster ingest (converter utility) ----
  observe({
    refs <- list.files(settings()$gis_dir, pattern = "\\.rst$",
                       full.names = TRUE)
    updateSelectInput(session, "gis_ref",
                      choices = stats::setNames(refs, basename(refs)))
  })
  gis_msg <- reactiveVal(
    "Upload a GeoTIFF, pick a reference grid, and Convert to write a model-ready .rst/.rdc into the GIS folder.")
  observeEvent(input$gis_convert, {
    up <- input$gis_upload
    if (is.null(up)) { showNotification("Upload a GeoTIFF first.",
                                        type = "warning"); return() }
    ref <- input$gis_ref
    if (is.null(ref) || !file.exists(ref)) {
      showNotification("Pick a reference grid.", type = "warning"); return() }
    out <- file.path(settings()$gis_dir, basename(input$gis_out %||% "ingested.rst"))
    msg <- tryCatch({
      withProgress(message = "Converting raster...", value = 0.5,
        ns$sv_geotiff_to_input(up$datapath, out = out, reference = ref,
                               type = input$gis_type))
      showNotification("Conversion done.", type = "message", duration = 4)
      sprintf("Wrote %s (+ .rdc) using reference %s.\nValidate with a real-run round-trip before relying on it.",
              out, basename(ref))
    }, error = function(e) {
      showNotification("Conversion failed.", type = "error", duration = 6)
      paste("Conversion error:", conditionMessage(e)) })
    gis_msg(msg)
  })
  output$gis_summary <- renderText(gis_msg())

  # ---- Assistant tab ----
  output$chat_key_status <- renderUI({
    if (nzchar(Sys.getenv("ANTHROPIC_API_KEY")))
      div(class = "text-success small", "API key detected.")
    else
      div(class = "text-warning small",
          "Set ANTHROPIC_API_KEY to enable the assistant.")
  })

  observeEvent(input$chat_send, {
    msg <- trimws(input$chat_msg %||% "")
    if (!nzchar(msg)) return()
    if (!nzchar(Sys.getenv("ANTHROPIC_API_KEY"))) {
      showNotification("No ANTHROPIC_API_KEY set.", type = "error",
                       duration = 6); return()
    }
    if (is.null(rv$chat_corpus))
      rv$chat_corpus <- tryCatch(ns$sv_chat_corpus(),
                                 error = function(e) NA_character_)
    res <- tryCatch(
      withProgress(message = "Asking SAVANNA...", value = 0.5,
        ns$sv_chat(message = msg, history = rv$chat_history,
                   model = input$chat_model, corpus = rv$chat_corpus,
                   quiet = TRUE)),
      error = function(e) {
        showNotification(paste("Chat error:", conditionMessage(e)),
                         type = "error", duration = 8); NULL })
    if (is.null(res)) return()
    rv$chat_history <- res$history
    updateTextAreaInput(session, "chat_msg", value = "")
  })

  observeEvent(input$chat_clear, { rv$chat_history <- NULL })

  output$chat_log <- renderUI({
    turns <- ns$.sv_app_chat_turns(rv$chat_history)
    if (!nrow(turns))
      return(div(class = "text-muted", "Ask a question to begin."))
    lapply(seq_len(nrow(turns)), function(i) {
      is_user <- turns$role[i] == "user"
      div(class = "mb-3",
          tags$b(if (is_user) "You" else "SAVANNA"),
          tags$div(style = "white-space:pre-wrap;", turns$text[i]))
    })
  })

  # ---- Run & monitor tab ----
  output$run_cfg_summary <- renderUI({
    c <- live()$value
    if (is.null(c)) return(div(class = "text-danger", paste("This run cannot be made:", live()$error)))
    idle <- idle_notes(collect_values()); grid <- c$resolution %||% deck()$resolution; months <- (if (climate_mode()) idle$span$months) %||% c$horizon %||% deck()$horizon
    tagList(idle_box(unlist(idle[c("mgmt", "burden", "fire")]), idle$none), tags$small(HTML(sprintf(
      "<b>scenario</b> %s<br><b>resolution</b> %s<br><b>horizon</b> %s<br><b>spin-up</b> %s<br><b>expected time</b> %s",
      htmltools::htmlEscape(c$scenario), paste(grid, "m"), sprintf("%s months", months), if (isTRUE(c$spinup)) "yes" else "no", .run_time(grid, months) %||% "not known"))))
  })
  output$seed_note <- renderUI(if (length(bad <- .bad_seeds(input$ens_seeds)))
    tags$div(class = "alert alert-warning", sprintf("Left out, not a seed: %s. A seed is a whole number, 0 (a new one each time) or 2 and above.", paste(bad, collapse = ", "))))

  # Assemble the list of configs to launch from the current config + mode.
  launch_configs <- function() {
    base <- rv$config
    if (identical(input$run_mode, "ssp")) {
      ssp_member_configs()            # one config per SSP x seed member
    } else if (identical(input$run_mode, "ensemble")) {
      seeds <- .parse_seeds(input$ens_seeds)
      if (!length(seeds)) stop("no valid seeds (each must be 0 or >= 2)")
      lapply(seeds, function(s) { cfg <- base; cfg$seed <- s; cfg })
    } else list(base)
  }

  # What is kept with a run is fixed at its launch and travels with it: the page may be
  # set up for the next run by the time this one ends. A climate run has its future weather on top
  with_record <- function(cfg, lines, label) structure(cfg, app_changes = c(lines, if (climate_mode()) paste("climate run:", sub(paste0(label, "_"), "", cfg$scenario, fixed = TRUE))))
  record_of   <- function(cfg) as.character(attr(cfg, "app_changes"))

  observeEvent(input$launch, {
    if (isTRUE(rv$active_run)) {
      showNotification("A run is already in progress.", type = "warning")
      return()
    }
    # I-6: a seed or a choice made after the last Build used to be ignored. What
    # the tabs show is what runs (writers are functions and are not compared)
    before <- rv$values
    if (is.null(rebuild_config(notify = FALSE))) return()
    plain  <- function(v) v[names(v) != "writers"]
    if (! is.null(before) && ! identical(plain(before), plain(rv$values)))
      showNotification("Settings changed since the last Build: this launch uses what the tabs show now.", type = "message", duration = 8)
    cfgs <- tryCatch(launch_configs(), error = function(e) {
      showNotification(conditionMessage(e), type = "error", duration = 8); NULL
    })
    if (is.null(cfgs)) return()
    # a run is kept under its label and seed: two of one name would share a folder
    twice <- vapply(cfgs, ns$.sv_app_runid, "")
    twice <- unique(twice[duplicated(twice)])
    if (length(twice)) {
      showNotification(sprintf("Not launched: more than one run would be called %s. Give each seed once.", paste(twice, collapse = ", ")),
                       type = "error", duration = NULL)
      return()
    }
    # I-19: the same words before a run as under the choice on the Build-run tab
    notes <- start_notes(rv$values)
    idle  <- idle_notes(rv$values)
    for (n in c(if (idle$none) .none_left, idle$mgmt, idle$burden, idle$fire)) showNotification(n, type = if (identical(n, .none_left)) "error" else "warning", duration = NULL)
    if (input$run_mode != "single" && length(bad <- .bad_seeds(input$ens_seeds)))
      showNotification(sprintf("Left out, not a seed: %s.", paste(bad, collapse = ", ")), type = "warning", duration = NULL)
    if (! is.null(notes$flaw)) showNotification(notes$flaw, type = "warning", duration = NULL)
    if (! is.null(notes$stop)) {
      showNotification(paste("Not launched:", notes$stop), type = "error", duration = NULL)
      return()
    }
    lines <- changes(rv$values)
    if (input$run_mode != "single") lines <- grep("^seed ", lines, invert = TRUE, value = TRUE)     # each member has its own
    rv$pending  <- lapply(cfgs, with_record, lines = lines, label = rv$config$scenario %||% "unnamed")
    rv$active   <- list()
    rv$finished <- list()
    rv$repro_script <- tryCatch(build_script(), error = function(e) NULL)
    rv$overwrite <- isTRUE(input$overwrite)
    rv$workers  <- if (input$run_mode %in% c("ensemble", "ssp"))
      max(1L, as.integer(input$workers %||% 1L)) else 1L
    rv$active_run <- TRUE
    showNotification(sprintf("Launching %d run(s).", length(cfgs)),
                     type = "message", duration = 3)
  })

  observeEvent(input$cancel, {
    gone <- rv$finished
    for (h in rv$active) {
      tryCatch(if (h$proc$is_alive()) h$proc$kill(), error = function(e) NULL)
      gone <- ns$.sv_app_keep_row(gone, h$run_id, ns$.sv_app_unfinished(
        "cancelled", paste("stopped by you; its unfinished files are in", h$paths$run_dir), proc.time()[["elapsed"]] - h$t0))
    }
    for (cfg in rv$pending)
      gone <- ns$.sv_app_keep_row(gone, ns$.sv_app_runid(cfg), ns$.sv_app_unfinished("not started", "you cancelled before its turn"))
    rv$finished <- gone
    rv$active <- list(); rv$pending <- list(); rv$active_run <- FALSE
    showNotification("Cancelled.", type = "message", duration = 3)
  })

  # The async pool: reap finished processes, fill free worker slots. Re-armed by
  # invalidateLater() while any run is active or queued.
  observe({
    if (!isTRUE(rv$active_run)) return()
    invalidateLater(1000, session)
    isolate({
      active <- rv$active; pending <- rv$pending; finished <- rv$finished
      keep <- list()
      for (id in names(active)) {
        h <- active[[id]]
        if (h$proc$is_alive()) { keep[[id]] <- h; next }
        status <- h$proc$get_exit_status()
        elapsed <- proc.time()[["elapsed"]] - h$t0
        got <- ns$.sv_app_catch(ns$.sv_app_finalize(h, status, elapsed))
        res <- got$value
        if (! is.null(res)) .write_changes(res$run_dir, record_of(h$config), h$run_id)
        for (w in .notable(got$warnings)) showNotification(w, type = "warning", duration = 20)
        entry <- if (is.null(res))
          ns$.sv_app_unfinished("failed", paste0("the run ended but could not be stored (", got$error, "); its files are in ", h$paths$run_dir), elapsed, status)
        else list(handle = h, status = status, elapsed = elapsed, result = res)
        finished <- ns$.sv_app_keep_row(finished, id, entry)
        if (! is.null(res)) { forget_run(res); rv$kept <- rv$kept + 1L }
        # A-2: "finished" means the D-187 verdict is ok, not just exit 0
        if (ns$.sv_app_finished_ok(entry) && is.null(rv$last_out))
          rv$last_out <- res$out_dir
      }
      active <- keep
      while (length(active) < rv$workers && length(pending) > 0L) {
        cfg <- pending[[1L]]; pending <- pending[-1L]
        got <- ns$.sv_app_catch(ns$.sv_app_launch_one(cfg, overwrite = rv$overwrite,
                                                      reproduce = rv$repro_script))
        for (w in .plain(.notable(got$warnings))) showNotification(w, type = "warning", duration = 20)
        if (is.null(got$error)) {
          active[[got$value$run_id]] <- got$value
          .write_changes(got$value$paths$run_dir, record_of(cfg), got$value$run_id)      # stays if the page is closed
        }
        else {
          showNotification(paste("Launch failed:", got$error), type = "error", duration = NULL)
          finished <- ns$.sv_app_keep_row(finished, ns$.sv_app_runid(cfg), ns$.sv_app_unfinished("failed", got$error))
        }
      }
      rv$active <- active; rv$pending <- pending; rv$finished <- finished
      if (!length(active) && !length(pending)) {
        rv$active_run <- FALSE
        end <- ns$.sv_app_end_notice(finished)
        showNotification(end$text, type = if (end$ok) "message" else "error", duration = if (end$ok) 4 else NULL)
      }
    })
  })

  # A tidy status table across queued/active/finished runs.
  output$run_table <- renderTable({
    if (length(rv$active)) invalidateLater(1000, session)   # tick elapsed
    rows <- list()
    for (id in names(rv$finished)) {
      f <- rv$finished[[id]]
      # A-2: state comes from the completion verdict, not exit status alone
      kept <- basename(f$result$run_dir %||% id)         # a label used before gets a number behind it
      rows[[length(rows) + 1L]] <- data.frame(
        run = if (kept == id) id else sprintf("%s (stored as %s)", id, kept), state = ns$.sv_app_finished_state(f),
        elapsed_s = round(f$elapsed), exit = f$status,
        reason = ns$.sv_app_finished_reason(f), stringsAsFactors = FALSE)
    }
    for (id in names(rv$active)) {
      h <- rv$active[[id]]
      rows[[length(rows) + 1L]] <- data.frame(
        run = id, state = "running",
        elapsed_s = round(proc.time()[["elapsed"]] - h$t0),
        exit = NA_integer_, reason = "", stringsAsFactors = FALSE)
    }
    for (cfg in rv$pending)
      rows[[length(rows) + 1L]] <- data.frame(
        run = ns$.sv_app_runid(cfg), state = "queued",
        elapsed_s = NA_real_, exit = NA_integer_, reason = "",
        stringsAsFactors = FALSE)
    if (!length(rows)) return(data.frame(run = "(no runs yet)", state = "",
                                         elapsed_s = NA, exit = NA, reason = ""))
    do.call(rbind, rows)
  })

  # ---- Outputs tab ----
  # Successful finished runs (this session) -> out-dir choices.
  out_runs <- reactive({
    input$out_refresh
    fin <- rv$finished
    # A-2: only runs that passed the completion verdict are offered
    ok <- Filter(ns$.sv_app_finished_ok, fin)
    if (!length(ok)) return(character())
    stats::setNames(
      vapply(ok, function(f) f$result$out_dir, character(1)),
      sprintf("%s (%.0fs)", names(ok),
              vapply(ok, function(f) f$elapsed, numeric(1))))
  })
  manual_runs <- reactiveVal(character())   # out-dirs added from the library
  # Keep the Run(s) choices current as runs finish / are opened from the library,
  # but DON'T auto-select finished in-session runs -- selecting them
  # programmatically didn't reliably trigger the Variable-category cascade, and
  # leaving the box blank (the user adds runs manually) does. We do auto-select
  # library-opened runs (an explicit "Open in Outputs" action) and preserve any
  # selection the user already made.
  observe({
    ch <- c(out_runs(), manual_runs())
    sel <- union(intersect(isolate(input$out_run), unname(ch)),
                 unname(manual_runs()))
    updateSelectizeInput(session, "out_run", choices = ch, selected = sel)
  })

  # Per-run load cache: sv_load() is ~10 s per run (~1M rows), and an archived
  # run's outputs never change, so each out-dir is read at most once. Re-selecting
  # (or overlaying) previously-loaded runs is then instant instead of re-freezing
  # the (single-threaded) session. `NA` marks a run that failed/empty.
  run_cache <- new.env(parent = emptyenv())
  cache_key <- function(p) normalizePath(p, winslash = "/", mustWork = FALSE)
  # I-6: a run stored in the place of one already read (Overwrite) is read again
  forget_run <- function(res) {
    old <- cache_key(as.character(c(res$out_dir, res$run_dir)))
    old <- c(intersect(old, ls(run_cache)), intersect(old, ls(facts_cache)))
    rm(list = intersect(old, ls(run_cache)), envir = run_cache)
    rm(list = intersect(old, ls(facts_cache)), envir = facts_cache)
    if (length(old)) rv$stored <- rv$stored + 1L
  }
  load_run_cached <- function(p) {
    key <- normalizePath(p, winslash = "/", mustWork = FALSE)
    hit <- run_cache[[key]]
    if (!is.null(hit)) return(if (is.data.frame(hit)) hit else NULL)
    sc <- ns$.sv_app_run_scenario(p)            # sv_load defaults to "unnamed"
    d <- tryCatch(ns$sv_load(p, scenario = sc), error = function(e) NULL)
    if (is.null(d) || !nrow(d)) { run_cache[[key]] <- NA; return(NULL) }
    d$run <- basename(ns$.sv_app_run_dir(p))
    run_cache[[key]] <- d
    d
  }

  # I-6: what the runs on view are, from their own manifests, above every result
  # and at the foot of every figure
  facts_cache <- new.env(parent = emptyenv())
  # I-22: did the run start on the state that start_from = 2025 names? By the header kept with the run
  on_state_2025 <- function(run_dir) {
    kept <- Filter(file.exists, file.path(run_dir, c("config/statesv", "statesv"), "statesvout.hdr"))
    ours <- file.path(ns$.sv_resolve_paths(settings()$project)$statesv, "start_2025/statesvout.hdr")
    length(kept) > 0L && file.exists(ours) && identical(unname(tools::md5sum(kept[1])), unname(tools::md5sum(ours)))
  }
  facts_of <- function(dirs) lapply({ rv$stored; unique(cache_key(dirs)) }, function(d) {
    if (is.null(facts_cache[[d]])) {
      f <- ns$.sv_app_run_facts(d)
      if (isTRUE(suppressWarnings(as.integer(sub(" to .*", "", f$years))) >= 2025L))
        f$limits <- c(f$limits, if (on_state_2025(d)) .limits_2025 else c(.other_start, .limits_2025[names(.limits_2025) != "start"]))
      # S144: in the sentence on the switches, by which runs are told apart
      kept <- .read_changes(d)
      f$engines <- paste(c(f$engines, if (is.null(kept)) "How its settings differ from the deck: not recorded." else sprintf("Differs from the deck in: %s.", paste(kept, collapse = "; ")),
                           if (.is_work(d)) .left_behind), collapse = " ")
      f$changed <- .short_changes(kept)
      facts_cache[[d]] <- f
    }
    facts_cache[[d]]
  })
  # the foot of a figure: the package's line, and what was changed
  foot_of <- function(facts) {
    groups <- ns$.sv_app_group_facts(facts)
    if (! length(groups)) return(NULL)
    said <- vapply(utils::head(groups, 3L), function(f) paste0(if (length(groups) > 1L) paste0(f$runs[1], ": "), "differs from the deck in: ", f$changed, "."), "")
    paste(c(ns$.sv_app_caption(facts), strwrap(said, width = 95L)), collapse = "\n")
  }
  out_facts <- reactive({
    od <- input$out_run
    od <- od[! is.na(od) & nzchar(od)]
    if (! length(od)) return(list())
    facts_of(vapply(od[dir.exists(od)], ns$.sv_app_run_dir, ""))
  })
  output$out_facts <- renderUI({
    groups <- ns$.sv_app_group_facts(out_facts())
    if (! length(groups)) return(tags$p(class = "text-muted", "Choose one or more finished runs under Run(s), on the left (Refresh runs if it is empty). A run of an earlier day: Runs library tab, Open selected in Outputs."))
    card <- function(f) bslib::card(
      fill = FALSE, bslib::card_header(paste("What this is:", paste(f$runs, collapse = ", "))),
      tags$div(class = "small", if (! is.null(f$stopped)) tags$div(class = "alert alert-danger", f$stopped),
               .lines(c(f$herds, f$past, f$run_is, f$engines, f$build))),
      if (length(f$limits)) tags$div(class = "small alert alert-warning mb-0", tags$strong("What not to read from it:"), lapply(f$limits, tags$p, class = "mb-1")))
    tagList(lapply(groups, card))
  })

  # Combine one or more selected runs into one tidy frame (seed/herd names auto-
  # detected per run; a `run` column tags the source so plots can overlay them).
  out_data <- reactive({
    od <- input$out_run; rv$stored
    od <- od[!is.na(od) & nzchar(od)]
    req(length(od) >= 1)          # bail before dir.exists() sees NULL/empty
    od <- od[dir.exists(od)]
    req(length(od) >= 1)
    uncached <- sum(vapply(od, function(p) is.null(
      run_cache[[normalizePath(p, winslash = "/", mustWork = FALSE)]]), logical(1)))
    frames <- withProgress(
      message = if (uncached) sprintf("Loading %d run(s)...", uncached)
                else "Preparing...", value = 0.5,
      lapply(od, load_run_cached))
    frames <- frames[!vapply(frames, is.null, logical(1))]
    req(length(frames) >= 1)
    do.call(rbind, frames)
  })

  # Two-level variable picker: the Category selector is the source .out file name
  # (e.g. "pop.out"); its dictionary description shows below once chosen, and the
  # Variable(s) list (multi-select) is filtered to that file.
  var_cats <- reactive(ns$.sv_app_var_categories(out_data()))
  observeEvent(var_cats(), {
    cats <- var_cats(); req(length(cats))
    sel <- isolate(input$out_category)
    if (is.null(sel) || !(sel %in% names(cats)))
      sel <- ns$.sv_app_default_category(cats)   # prefer pop.out
    updateSelectInput(session, "out_category", choices = names(cats), selected = sel)
    blocks <- unique(out_data()$block)
    updateSelectInput(session, "out_block",
                      choices = c("all", setdiff(blocks, "all")))
  })   # I-6: ignoreInit here swallowed the first list, so the first run opened showed nothing
  observeEvent(list(input$out_category, var_cats()), {
    cats <- var_cats(); req(length(cats))
    cat_sel <- input$out_category
    if (! isTRUE(cat_sel %in% names(cats))) cat_sel <- ns$.sv_app_default_category(cats)
    vars <- cats[[cat_sel]] %||% character()
    updateSelectInput(session, "out_vars", choices = vars,
                      selected = ns$.sv_app_default_vars(vars, cat_sel))
  })
  output$out_category_desc <- renderUI({
    desc <- ns$.sv_app_file_desc(out_data())[input$out_category %||% ""]
    d <- out_data(); d <- d[d$file %in% input$out_category, , drop = FALSE]
    units <- unique(d$file_units); units <- units[! is.na(units) & nzchar(units)]
    rain  <- if (length(units) && "Ppt" %in% d$variable && ! any(grepl("mm", units))) "; Ppt in mm"
    if (is.na(desc)) desc <- ""
    if (! nzchar(desc) && ! length(units)) return(NULL)
    tagList(if (nzchar(desc)) helpText(gsub("the SMS/author", "the model's author", desc, fixed = TRUE)),
            if (length(units)) helpText(tags$b("Units: "), paste0(paste(units, collapse = "; "), rain)))
  })

  # one name can stand in several files (Ppt is a running total in biom1.out and a week's rain
  # in biom2.out): the rows of the file chosen under Variable category, and no others
  chosen_rows <- function(d) {
    d <- d[d$variable %in% input$out_vars, , drop = FALSE]
    if (nzchar(input$out_category %||% "") && "file" %in% names(d)) d <- d[d$file %in% input$out_category, , drop = FALSE]
    validate(need(nrow(d) > 0, "No data for the selected variables in this file."))
    d
  }
  has_december <- function() ! length(input$out_months) || "12" %in% as.character(input$out_months)

  # The plot object (shared by the on-screen render and the PNG download). Block
  # filter + optional annual aggregation are applied before sv_plot().
  out_plot_obj <- reactive({
    d <- out_data(); req(input$out_vars)
    if (!is.null(input$out_block) && input$out_block != "all" &&
        "block" %in% names(d))
      d <- d[d$block == input$out_block, , drop = FALSE]
    d <- ns$.sv_app_months(chosen_rows(d), input$out_months)   # month filter before aggregation
    if (identical(input$out_agg, "end")) validate(need(has_december(), .no_december))
    if (identical(input$out_agg, "end")) d <- ns$.sv_app_annual(.year_end(d), "mean")
    else d <- ns$.sv_app_annual(d, input$out_agg %||% "none")
    validate(need(any(d$variable %in% input$out_vars),
                  "No data for the selected variables and months."))
    color <- if (nzchar(input$out_color %||% "")) input$out_color else NULL
    ns$sv_plot(d, variables = input$out_vars, color = color,
               free_y = !isTRUE(input$out_fixed_y)) +
      ggplot2::labs(caption = foot_of(out_facts())) +
      ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0), panel.spacing.x = ggplot2::unit(1.5, "lines"))
  })
  output$out_plot <- renderPlot(out_plot_obj())
  output$out_png <- downloadHandler(
    filename = function() {
      agg <- input$out_agg %||% "none"
      sprintf("savanna_timeseries%s.png",
              if (agg == "none") "" else paste0("_annual-", agg))
    },
    content = function(file)
      ggplot2::ggsave(file, plot = out_plot_obj(), width = 2250, height = 1250,
                      units = "px", dpi = 150))

  output$out_end_note <- renderUI(if (! has_december()) helpText(.no_december))
  output$out_summary <- renderTable({
    d <- out_data(); req(input$out_vars)
    d <- chosen_rows(d)
    by   <- c("scenario", "block", "variable", "year")
    last <- ns$sv_summarise(.year_end(d), by = by, stats = "mean")
    d    <- ns$sv_summarise(d, by = by, stats = c("mean", "min", "max"))
    key  <- function(x) do.call(paste, c(unname(as.list(x[intersect(by, names(x))])), sep = "|"))
    d$end_of_year <- if (has_december()) last$mean[match(key(d), key(last))] else NA_real_
    d[setdiff(names(d), "run_is")]                 # said above the table (I-7)
  }, na = "")

  # Maps read the runs' already-extracted GeoTIFFs; "Extract GeoTIFFs" builds
  # them for every selected run (GeoTIFFs are opt-in, as for sv_run). gt_trigger
  # refreshes after an extraction. The grid panels every Run x Variable x time.
  gt_trigger <- reactiveVal(0)
  MAX_MAP_PANELS <- 20L
  # Run dirs (among those selected in Outputs) that already have a geotiff/ stack.
  map_run_dirs <- reactive({
    gt_trigger()
    od <- input$out_run
    od <- od[!is.na(od) & nzchar(od)]      # guard before dir.exists() sees NULL
    if (!length(od)) return(character())
    od <- od[dir.exists(od)]
    if (!length(od)) return(character())
    rd <- unique(vapply(od, function(p) ns$.sv_app_run_dir(p), character(1)))
    rd[dir.exists(file.path(rd, "geotiff")) &
       vapply(rd, function(d)
         length(list.files(file.path(d, "geotiff"), pattern = "\\.tif$")) > 0L,
         logical(1))]
  })
  observeEvent(input$extract_geotiffs, {
    od <- input$out_run
    od <- od[!is.na(od) & nzchar(od)]
    od <- if (length(od)) od[dir.exists(od)] else character()
    if (!length(od)) {
      showNotification("Select one or more runs first.", type = "warning"); return()
    }
    n <- withProgress(message = "Extracting GeoTIFFs...", value = 0.5, {
      tot <- 0L
      for (p in od) tot <- tot + length(tryCatch(ns$.sv_app_geotiffs(p),
        error = function(e) { showNotification(conditionMessage(e),
          type = "error", duration = 8); character() }))
      tot
    })
    showNotification(sprintf("Extracted %d GeoTIFF variable(s) across %d run(s).",
                             n, length(od)), type = "message")
    gt_trigger(gt_trigger() + 1L)
  })
  # Populate Run / Variable / Timestep choices from the runs with geotiffs.
  observe({
    rd <- map_run_dirs()
    updateSelectInput(session, "map_runs",
                      choices = stats::setNames(rd, basename(rd)),
                      selected = utils::head(rd, 1L))
  })
  observe({
    rd <- if (length(input$map_runs)) input$map_runs else map_run_dirs()
    req(length(rd) >= 1)
    vars <- sort(unique(unlist(lapply(rd, function(d)
      basename(list.files(file.path(d, "geotiff"), pattern = "\\.tif$"))))))
    names(vars) <- vapply(vars, function(v) {
      has <- rd[file.exists(file.path(rd, "geotiff", v))][1]; m <- .map_info(has, v); sprintf("%s (%s)", m$name, m$unit)
    }, "")
    updateSelectInput(session, "map_vars", choices = vars,
                      selected = utils::head(vars, 1L))
  })
  observe({
    rd <- input$map_runs; v <- input$map_vars
    req(length(rd) >= 1, length(v) >= 1)
    f <- file.path(rd[1L], "geotiff", v[1L])
    req(file.exists(f))
    n <- terra::nlyr(terra::rast(f))
    updateSelectInput(session, "map_bands",
      choices = stats::setNames(as.character(seq_len(n)),
                                ns$.sv_app_band_labels(n)))
    yrs <- as.character(seq_len(ceiling(n / 12)))      # 12 bands = 1 model year
    updateSelectInput(session, "map_year", choices = yrs)
    updateSelectInput(session, "map_repyear", choices = yrs)
  })
  # Build one single-layer SpatRaster (+ var tag + title) per Run x Variable x
  # time slice. Time modes: reduce (one temporal stat), band (chosen timesteps),
  # year (the 12 months of a year), repmonth (chosen month(s) x every run).
  map_panels <- reactive({
    rds <- input$map_runs; vars <- input$map_vars
    req(length(rds) >= 1, length(vars) >= 1)
    mode <- input$map_time_mode
    yr <- function(x) as.integer(x %||% "1")
    panels <- list()
    for (rd in rds) for (v in vars) {
      f <- file.path(rd, "geotiff", v); if (!file.exists(f)) next
      info <- .map_info(rd, v)
      r <- terra::rast(f); if (info$times != 1) r <- r / info$times
      nl <- terra::nlyr(r)
      labs <- ns$.sv_app_band_labels(nl); tag <- sprintf("%s | %s", basename(rd), info$name)
      if (mode == "reduce") {
        panels <- c(panels, list(list(
          rast = ns$sv_geotiff_trend(r, stat = input$map_stat), var = v,
          unit = if (identical(input$map_stat, "slope")) paste("change a month,", info$unit) else info$unit,
          title = sprintf("%s | %s", tag, input$map_stat))))
        next
      }
      bands <- switch(mode,
        band     = as.integer(input$map_bands),
        year     = (yr(input$map_year) - 1L) * 12L + 1:12,
        repmonth = (yr(input$map_repyear) - 1L) * 12L +
                     as.integer(input$map_repmonths))
      bands <- bands[!is.na(bands) & bands >= 1 & bands <= nl]
      for (b in bands)
        panels <- c(panels, list(list(
          rast = r[[b]], var = v, unit = info$unit, title = sprintf("%s | %s", tag, labs[b]))))
    }
    panels
  })
  # Draw the panel grid (shared = one legend range per variable). Base graphics,
  # so it is reused verbatim by the on-screen render and the PNG download.
  draw_map <- function(panels, shared) {
    n <- length(panels); nc <- ceiling(sqrt(n)); nr <- ceiling(n / nc)
    ranges <- NULL
    if (isTRUE(shared)) {
      mm <- lapply(panels, function(p)
        suppressWarnings(range(terra::values(p$rast), na.rm = TRUE)))
      ranges <- lapply(split(mm, vapply(panels, function(p) p$var, character(1))),
                       function(l) suppressWarnings(range(unlist(l), na.rm = TRUE)))
    }
    foot <- foot_of(facts_of(input$map_runs))
    rows <- if (is.null(foot)) 0 else lengths(strsplit(foot, "\n"))
    op <- graphics::par(mfrow = c(nr, nc), mar = c(2, 2, 3, 4), oma = c(rows + 0.5, 0, 0, 0))
    on.exit(graphics::par(op))
    for (p in panels) {
      p$title <- paste0(p$title, "\n", p$unit)
      rg <- if (!is.null(ranges)) ranges[[p$var]] else NULL
      if (!is.null(rg) && all(is.finite(rg)) && rg[1] != rg[2])
        terra::plot(p$rast, main = p$title, mar = c(2, 2, 3, 4), range = rg)
      else terra::plot(p$rast, main = p$title, mar = c(2, 2, 3, 4))
    }
    if (rows) graphics::mtext(foot, side = 1, outer = TRUE, line = rows - 0.8, adj = 0, cex = 0.8)
  }
  # Cap the panel set (with a one-time notice) so a huge cross-product can't hang.
  capped_panels <- function(notify = FALSE) {
    panels <- map_panels()
    if (length(panels) > MAX_MAP_PANELS) {
      if (notify)
        showNotification(sprintf("Showing the first %d of %d panels.",
                                 MAX_MAP_PANELS, length(panels)), type = "warning")
      panels <- panels[seq_len(MAX_MAP_PANELS)]
    }
    panels
  }
  output$out_map <- renderPlot({
    panels <- capped_panels(notify = TRUE)
    validate(need(length(panels) >= 1,
                  "Pick run(s) and variable(s) (extract GeoTIFFs first)."))
    draw_map(panels, input$map_shared)
  })
  output$map_png <- downloadHandler(
    filename = function() sprintf("savanna_map_%s.png", input$map_time_mode %||% "x"),
    content = function(file) {
      panels <- capped_panels()
      req(length(panels) >= 1)
      n <- length(panels); nc <- ceiling(sqrt(n)); nr <- ceiling(n / nc)
      grDevices::png(file, width = 2250, height = round(2250 * nr / nc),
                     res = 150)
      on.exit(grDevices::dev.off())
      draw_map(panels, input$map_shared)
    })

  # ---- Runs library tab ----
  lib_runs <- reactive({
    input$lib_refresh; rv$kept
    ns$.sv_app_runs(settings()$runs_dir)
  })
  output$lib_table <- renderTable({
    r <- lib_runs()
    if (!nrow(r)) return(data.frame(run = "(no runs in this directory)"))
    # A-2: `complete` is the completion verdict (NA = unknown); `status` is
    # only the exit code, which is 0 for an aborted run too
    dirs   <- file.path(settings()$runs_dir, r$run)
    r$changed <- vapply(dirs, function(d) .short_changes(.read_changes(d)), "")
    going  <- vapply(rv$active, function(h) basename(h$paths$run_dir), "")
    r$reason <- ifelse(r$run %in% going, "running now", ifelse(.is_work(dirs), .left_behind, r$reason))
    r[, c("run", "scenario", "seed", "horizon", "resolution", "free_herds", "changed", "status",
          "complete", "reason", "elapsed_s", "generated", "has_outputs")]
  })
  observe({
    r <- lib_runs()
    updateSelectInput(session, "lib_run", choices = r$run, selected = intersect(isolate(input$lib_run), r$run))
  })
  # Resolve a library run id to its loadable output dir (native/ or out/),
  # or NA if it has no readable .out files.
  lib_outdir <- function(rid) {
    if (is.null(rid) || !nzchar(rid)) return(NA_character_)
    base <- file.path(settings()$runs_dir, rid)
    od <- if (dir.exists(file.path(base, "native"))) file.path(base, "native")
          else file.path(base, "out")
    if (!dir.exists(od) || !length(list.files(od, pattern = "\\.out$")))
      return(NA_character_)
    normalizePath(od)
  }
  # Add one or more library runs (named by id) to the manual selection; the
  # out_run select-all observe then surfaces and selects them in Outputs.
  add_lib_runs <- function(rids) {
    cur <- manual_runs()
    added <- 0L
    for (rid in rids) {
      od <- lib_outdir(rid)
      if (is.na(od)) next
      cur[[sprintf("%s (library)", rid)]] <- od
      added <- added + 1L
    }
    manual_runs(cur)
    added
  }
  observeEvent(input$lib_open, {
    rids <- input$lib_run
    rids <- rids[!is.na(rids) & nzchar(rids)]
    if (!length(rids)) {
      showNotification("Select one or more runs first.", type = "warning")
      return()
    }
    if (add_lib_runs(rids) < 1L) {
      showNotification("Selected run(s) have no loadable outputs.", type = "warning")
      return()
    }
    bslib::nav_select("nav", "Outputs")
  })
  observeEvent(input$lib_open_all, {
    rids <- lib_runs()$run
    if (!length(rids)) {
      showNotification("No runs in this directory.", type = "warning")
      return()
    }
    n <- add_lib_runs(rids)
    if (n < 1L) {
      showNotification("No runs have loadable outputs.", type = "warning")
      return()
    }
    showNotification(sprintf("Opened %d run(s) in Outputs.", n), type = "message")
    bslib::nav_select("nav", "Outputs")
  })
}

# Parse a comma/space separated string into an integer vector (drops non-ints).
.parse_ints <- function(txt) {
  if (is.null(txt) || !nzchar(trimws(txt))) return(integer())
  v <- suppressWarnings(as.integer(strsplit(trimws(txt), "[,[:space:]]+")[[1]]))
  v[!is.na(v)]
}

# Parse a comma/space separated seed string into a valid integer vector
# (0 = fresh seed, or >= 2; the degenerate seed 1 is dropped).
.parse_seeds <- function(txt) {
  x <- .seed_words(txt)
  as.integer(x[.is_seed(x)])
}

shinyApp(ui, server)
