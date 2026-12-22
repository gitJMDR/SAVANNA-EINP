# The fixed pair report (ticket W-6, runs/W6/SPEC.md).
#
# sv_pair_report() compares two run folders (a control and a candidate) and,
# when given, a noise arm (the control's model under another seed). It writes
# the same tables for every pair of runs of the same model layout:
#   T1 files, T2 ledger residuals, T3 production, biomass and cover, T4 soil,
#   T5 herds (and T5_herd_flags), T6 fire years, T7 noise, T8 predictions
#   (stage B), and SUMMARY.txt.
# Every output is read by position against the Fortran WRITE that makes it
# (cited beside each reader), never by its header line; the three ledgers and
# the herd ledger are read with the package's own readers.



# Shared format ------------------------------------------------------------

# the columns of tables 2 to 6, in order
.sv_pr_cols <- c("row_id", "table", "measure", "unit", "basis", "source", "period",
                 "control", "candidate", "diff", "pct", "noise", "noise_diff", "beyond_noise")

# the files the report writes
.sv_pr_files_out <- c(T1 = "T1_files.csv", T2 = "T2_ledger_residuals.csv",
                      T3 = "T3_production_biomass_cover.csv", T4 = "T4_soil.csv",
                      T5 = "T5_herds.csv", T5f = "T5_herd_flags.csv",
                      T6 = "T6_fire_years.csv", T7 = "T7_noise.csv",
                      T8 = "T8_predictions.csv", T8u = "T8_unpredicted.csv",
                      T8ua = "T8_unpredicted_all.csv", HEADLINE = "HEADLINE.csv")

# The headline set: the fixed, small set of rows (each in the periods
# "first10" and "all") over which T8_unpredicted.csv lists unpredicted moves
# and which HEADLINE.csv shows, in this order. "herdNN" stands for every herd
# of the control's deck (herd01, herd02, ...).
.sv_pr_headline <- c(
  # T2 ledger residuals
  "T2.n.MODEL", "T2.c.MODEL", "T2.w.MODEL",
  "T2.n.MODEL.pct_flow", "T2.c.MODEL.pct_flow", "T2.w.MODEL.pct_flow",
  "T2.n.UNB", "T2.c.UNB", "T2.w.UNB",
  "T2.n.check_failures", "T2.c.check_failures", "T2.w.check_failures",
  # T3 production, biomass, cover
  "T3.c.REP_ANPP_H", "T3.c.REP_ANPP_S", "T3.c.REP_ANPP_T",
  "T3.c.G_H", "T3.c.G_S", "T3.c.G_T",
  "T3.c.plant_stock_H", "T3.c.plant_stock_S", "T3.c.plant_stock_T",
  "T3.multirun.hbanpp", "T3.multirun.shanpp", "T3.multirun.tranpp",
  "T3.biom1.S2a",
  "T3.cover.TreeCvr", "T3.cover.ShrbCvr", "T3.cover.UShbCvr",
  "T3.cover.TreeCvr.max_abs_month_diff", "T3.cover.ShrbCvr.max_abs_month_diff",
  "T3.cover.UShbCvr.max_abs_month_diff",
  # T4 soil
  "T4.n.mineral_N", "T4.c.SOM", "T4.n.MIN_NET_L", "T4.n.N_LCH3", "T4.n.N_UPT",
  "T4.w.SOIL_mean", "T4.w.W_DRN_total", "T4.w.W_TRAN", "T4.w.streamflow.unit1",
  # T5 herds
  "T5.herdNN.n_dec", "T5.herdNN.removals_mgmt", "T5.herdNN.HCd", "T5.herdNN.kills_predator",
  "T5.offtake.hrbofftk", "T5.offtake.shofftk", "T5.offtake.trofftk")

# the headline rows (row_id, period) of a report, in the constant's order
.sv_pr_headline_rows <- function(df, herds) {
  ids <- unlist(purrr::map(.sv_pr_headline, function(id) {
    if (! grepl("herdNN", id, fixed = TRUE)) return(id)
    purrr::map_chr(herds, ~ sub("herdNN", sprintf("herd%02d", .x), id, fixed = TRUE))
  }))
  key <- tidyr::expand_grid(row_id = ids, period = c("first10", "all"))
  hit <- match(paste(key$row_id, key$period), paste(df$row_id, df$period))
  df[hit[! is.na(hit)], , drop = FALSE]
}

# One block of rows for one arm: the description of each row (meta) and its
# values by period. `df_y` holds row_id, year, value; a row's yearly values
# become one row per full year plus "first10" (mean of the first ten full
# years) and "all" (mean of all full years).
.sv_pr_periods <- function(df_y, years) {
  df_y <- df_y[df_y$year %in% years, , drop = FALSE]
  first <- utils::head(sort(years), 10L)
  df_year <- tibble::tibble(row_id = df_y$row_id, period = as.character(df_y$year), value = df_y$value)
  df_mean <-
    df_y |>
    dplyr::summarise(first10 = mean(.data$value[.data$year %in% first]),
                     all     = mean(.data$value),
                     .by = "row_id") |>
    tidyr::pivot_longer(c("first10", "all"), names_to = "period", values_to = "value")
  dplyr::bind_rows(df_year, df_mean)
}

# a meta row set; `prod` marks the production rows that get a worst-year row
.sv_pr_meta <- function(row_id, table, measure, unit, basis, source, prod = FALSE) {
  tibble::tibble(row_id = row_id, table = table, measure = measure, unit = unit,
                 basis = basis, source = source, prod = prod)
}

# Write a tibble at full precision: write.csv prints doubles with 15
# significant digits, the precision the spec asks for; nothing is rounded.
.sv_pr_write <- function(df, out_dir, key) {
  utils::write.csv(as.data.frame(df), file.path(out_dir, .sv_pr_files_out[[key]]),
                   row.names = FALSE, na = "NA")
}



# Run folders --------------------------------------------------------------

# Find the output folder and the parameter folder of a run: the Phase C
# layout (out/, parm/) or an archived sv_run() folder (native/, config/parm/).
.sv_pr_layout <- function(run, what) {
  if (is.null(run) || ! dir.exists(run))
    stop(what, " folder not found: ", run, call. = FALSE)
  run <- normalizePath(run, winslash = "/", mustWork = TRUE)
  if (dir.exists(file.path(run, "out")) && dir.exists(file.path(run, "parm"))) {
    return(list(run = run, out = file.path(run, "out"), parm = file.path(run, "parm")))
  }
  if (dir.exists(file.path(run, "native")) && dir.exists(file.path(run, "config", "parm"))) {
    return(list(run = run, out = file.path(run, "native"), parm = file.path(run, "config", "parm")))
  }
  stop(what, " folder ", run, " fits neither run layout: it needs out/ and parm/ ",
       "(a Phase C run) or native/ and config/parm/ (an archived sv_run() folder)", call. = FALSE)
}

# The value of a namelist key in a deck file (last assignment wins, comment
# after "!" dropped, quotes stripped); NA when the key is absent.
.sv_pr_nml <- function(file, key) {
  ln <- sub("!.*$", "", readLines(file, warn = FALSE))
  hit <- grep(sprintf("^\\s*%s\\s*=", key), ln, ignore.case = TRUE, value = TRUE)
  if (! length(hit)) return(NA_character_)
  v <- trimws(sub("^[^=]*=", "", hit[length(hit)]))
  v <- sub("^['\"]", "", sub("['\"]\\s*,?\\s*$", "", v))
  trimws(v)
}



# Readers of the .out reports ---------------------------------------------

# Read a comma-delimited report written as datestr (a9 = "month,week,year")
# followed by numbers: the header line is skipped, never read; each data line
# is split on commas and a trailing empty field dropped. Returns a numeric
# matrix, one column per field position. Stops when a line has another field
# count or a field does not read as a number (an f-format overflow prints
# asterisks).
.sv_pr_read_csv_out <- function(file, n_fields = NULL) {
  if (! file.exists(file)) stop("missing output file: ", file, call. = FALSE)
  ln <- readLines(file, warn = FALSE)[-1]
  ln <- ln[nzchar(trimws(ln))]
  tk <- strsplit(sub(",\\s*$", "", ln), ",", fixed = TRUE)
  n  <- lengths(tk)
  if (length(unique(n)) != 1L)
    stop(basename(file), ": data lines hold ", paste(sort(unique(n)), collapse = "/"),
         " fields; one count expected", call. = FALSE)
  if (! is.null(n_fields) && n[1] < n_fields)
    stop(basename(file), ": ", n[1], " fields per line, at least ", n_fields, " expected", call. = FALSE)
  m <- suppressWarnings(matrix(as.numeric(unlist(tk)), ncol = n[1], byrow = TRUE))
  if (anyNA(m)) stop(basename(file), ": a field does not read as a number (overflow?)", call. = FALSE)
  m
}

# multirun1.out: one row a year. Svland.f:1605-1609, format 930 (Svland.f:1614)
# = (i2,',',i4,',',50(f7.2,',')): 1 numrun, 2 nyear, 3 yppt, 4-6 yrfganpp(1:3)
# (herb, shrub, tree ANPP), 7-9 yrfgoffw(1:3) (offtake by plant group), 10-12
# fgbiopk(1:3) (peak biomass), 13..12+nspcon hpopt/simkm2 (herd density),
# 13+nspcon..12+2*nspcon avgcond/12 (herd condition).
.sv_pr_read_multirun <- function(out, nspcon) {
  m <- .sv_pr_read_csv_out(file.path(out, "multirun1.out"))
  if (ncol(m) != 12L + 2L * nspcon)
    stop("multirun1.out: ", ncol(m), " fields per line, ", 12L + 2L * nspcon,
         " expected for ", nspcon, " herds (Svland.f:1605)", call. = FALSE)
  m
}

# biom1.out: one row a week. Svland.f:1185-1198, format 1201 (Svland.f:1450,
# f9.1 fallback 1221): 1-3 datestr (month, week, year), 4 yppt, 5-7
# yrfganpp(1:3), 8-10 yrfgbnpp(1:3), 11-13 yrfgoffw(1:3), 14-16 syscon(1:3).
# Fields 5-10 are year-to-date sums: read at December, last week.
.sv_pr_read_biom1 <- function(out) {
  m <- .sv_pr_read_csv_out(file.path(out, "biom1.out"))
  if (ncol(m) != 16L) stop("biom1.out: ", ncol(m), " fields per line, 16 expected (Svland.f:1185)", call. = FALSE)
  m
}

# wdycvr.out: one row per print step. Trsysout.f:332-335 (nsubar 1) and
# :343-346 (nsubar 2), format 111 = (a9,',',50(f7.5,',')): 1-3 datestr,
# 4 syscvrtr (TreeCvr), 5 syscvrsh (ShrbCvr), 6 syscvrshu (UShbCvr), fractions.
.sv_pr_read_wdycvr <- function(out) {
  .sv_pr_read_csv_out(file.path(out, "wdycvr.out"), n_fields = 6L)
}

# pptsnfire.out: one row a week. Svland.f:1228-1230, format 1205
# (Svland.f:1453): 1-3 datestr, 4 yppt, 5 sysppt, 6 ypet, 7 syspet, 8 sysppt3,
# 9 sysppt12, 10 sysnw, 11 sysnwt, 12 avgcrst, 13 burnareat (cells burned in
# the step x cellsz, km2; reset after each write), 14 firenumt, 15 firesize.
.sv_pr_read_pptsnfire <- function(out) {
  .sv_pr_read_csv_out(file.path(out, "pptsnfire.out"), n_fields = 15L)
}

# nppcell.out: one row per simulated cell (nstp(1,narea) != 0; masked cells
# are left out) in each month with maccum = 1. Svland.f:1566-1568, format 9300
# = (i4,2x,i5,2x,i5,2x,4(f9.1,2x)): 1 nyear, 2 narea (the model's cell index),
# 3 pptimg, 4-7 hbnpp, shnpp, trnpp, tnpp / 10 (anppimg is kg/ha, so g/m2).
.sv_pr_read_nppcell <- function(out) {
  f <- file.path(out, "nppcell.out")
  if (! file.exists(f)) stop("missing output file: ", f, call. = FALSE)
  tk <- strsplit(trimws(readLines(f, warn = FALSE)), "\\s+")
  tk <- tk[lengths(tk) > 0 & nzchar(vapply(tk, `[`, "", 1L))]
  if (any(lengths(tk) != 7L)) stop("nppcell.out: a line without 7 fields (Svland.f:1566)", call. = FALSE)
  m <- suppressWarnings(matrix(as.numeric(unlist(tk)), ncol = 7L, byrow = TRUE))
  if (anyNA(m)) stop("nppcell.out: a field does not read as a number", call. = FALSE)
  tibble::tibble(year = as.integer(m[, 1]), cell = as.integer(m[, 2]),
                 herb = m[, 4], shrub = m[, 5], tree = m[, 6])
}

# diagrpt.out, "Hydro Unit Flows" (Svland.f:1661-1731; the logic of
# analysis/code/C9a_infiltration_gap.R lines 1027-1056): written once a year
# (ihydro = 1, maccum(month) = 1) as the title, a header line, then one line
# per stream-output unit, write(11,1101) at Svland.f:1713, format 1101 =
# (i2,1x,13(f7.1,1x)); field 13 = streamannmm, mm over the unit's cells. The
# block of a year follows that year's "End of Month 12 Year" line.
.sv_pr_read_hydro <- function(out) {
  f <- file.path(out, "diagrpt.out")
  if (! file.exists(f)) return(tibble::tibble(year = integer(), unit_no = integer(), streamflow = numeric()))
  ln  <- readLines(f, warn = FALSE)
  h   <- grep("Hydro Unit Flows", ln, fixed = TRUE)
  eom <- grep("End of Month\\s+12\\s+Year", ln)
  purrr::map(h, ~ {
    i <- .x + 2L
    rows <- character()
    while (i <= length(ln) && nzchar(trimws(ln[i]))) {
      rows <- c(rows, ln[i])
      i <- i + 1L
    }
    tk <- strsplit(trimws(rows), "\\s+")
    if (! length(tk) || any(lengths(tk) != 13L))
      stop("diagrpt.out: a Hydro Unit Flows line without 13 fields", call. = FALSE)
    m <- suppressWarnings(matrix(as.numeric(unlist(tk)), ncol = 13L, byrow = TRUE))
    if (anyNA(m)) stop("diagrpt.out: a Hydro Unit Flows field does not read as a number", call. = FALSE)
    yl <- as.integer(regmatches(ln[max(eom[eom < .x])], regexpr("\\d{4}\\s*$", ln[max(eom[eom < .x])])))
    tibble::tibble(year = yl, unit_no = as.integer(m[, 1]), streamflow = m[, 13])
  }) |>
    purrr::list_rbind()
}

# An Idrisi raster as the model reads it (Mapread.f:80-110): the values in
# file order (row 0 at the top), with its rows and columns from the .rdc.
.sv_pr_read_rst <- function(file) {
  rdc <- list.files(dirname(file), full.names = TRUE,
                    pattern = sprintf("^%s\\.rdc$", sub("\\.rst$", "", basename(file), ignore.case = TRUE)),
                    ignore.case = TRUE)
  if (! file.exists(file) || ! length(rdc)) stop("raster or its .rdc not found: ", file, call. = FALSE)
  h <- readLines(rdc[1], warn = FALSE)
  get_key <- function(k) trimws(sub("^[^:]*:", "", grep(sprintf("^%s\\s*:", k), h, value = TRUE)[1]))
  nr <- as.integer(get_key("rows"))
  nc <- as.integer(get_key("columns"))
  ty <- get_key("data type")
  v <- switch(ty,
              byte    = readBin(file, "integer", nr * nc, size = 1L, signed = FALSE),
              integer = readBin(file, "integer", nr * nc, size = 2L, signed = TRUE),
              real    = readBin(file, "numeric", nr * nc, size = 4L),
              stop("raster data type not read: ", ty, call. = FALSE))
  if (length(v) != nr * nc) stop("raster ", file, " holds ", length(v), " values, not ", nr * nc, call. = FALSE)
  list(v = v, nrow = nr, ncol = nc)
}

# The model's cell index of each raster value. Mapdata.f:454-466 turns the
# deck's Idrisi window (irowcol = 1: row 0 at the top) into Cartesian rows
# (row 1 at the bottom); Mapdata.f:484-493 numbers the cells row by row from
# the window's bottom row (south to north), west to east; Mapread.f:87-100
# puts file record nrec (row nrr from the top) into Cartesian row nrow-nrr+1.
# NA for a value outside the window.
.sv_pr_cell_index <- function(parm, nrow, ncol) {
  sd <- file.path(parm, "spacedat.prm")
  key <- function(k) suppressWarnings(as.integer(strsplit(.sv_pr_nml(sd, k), "[ ,]+")[[1]][1]))
  irowcol <- key("irowcol")
  if (! is.na(key("iruncells")) && key("iruncells") == 1L)
    stop("spacedat.prm runs a subset of cells (iruncells = 1): cell numbering not derived", call. = FALSE)
  nfrow <- key("nfrow")
  nlrow <- key("nlrow")
  nfcol <- key("nfcol")
  nlcol <- key("nlcol")
  if (identical(irowcol, 1L)) {
    rb <- nrow - nlrow
    rt <- nrow - nfrow
    nfrow <- rb
    nlrow <- rt
    nfcol <- nfcol + 1L
    nlcol <- nlcol + 1L
  } else if (identical(irowcol, 2L)) {
    rb <- nrow - nlrow + 1L
    rt <- nrow - nfrow + 1L
    nfrow <- rb
    nlrow <- rt
  } else if (! identical(irowcol, 0L)) {
    stop("spacedat.prm: irowcol = ", irowcol, " not read", call. = FALSE)
  }
  i  <- seq_len(nrow * ncol)
  nr <- nrow - (i - 1L) %/% ncol             # Cartesian row (1 at the bottom)
  nc <- (i - 1L) %% ncol + 1L                # column (1 at the left)
  in_win <- nr >= nfrow & nr <= nlrow & nc >= nfcol & nc <= nlcol
  idx <- (nr - nfrow) * (nlcol - nfcol + 1L) + (nc - nfcol) + 1L
  list(narea = ifelse(in_win, idx, NA_integer_), irowcol = irowcol,
       window = c(nfrow = nfrow, nlrow = nlrow, nfcol = nfcol, nlcol = nlcol))
}



# One arm: every value of T2 to T6 -----------------------------------------

.sv_pr_arm <- function(lay, use = NULL) {
  out  <- lay$out
  parm <- lay$parm
  meta <- list()
  vals <- list()
  aux  <- list()

  # ledgers (sv_read_ledger reads by name against src/ledger_gen/columns_*.csv)
  lg <- purrr::map(c(n = "n", c = "c", w = "w"), ~ sv_read_ledger(out, .x))
  an <- purrr::map(lg, ~ sv_ledger_annual(.x))
  land <- purrr::map(an, ~ .x[.x$scope == 0L & .x$facet == 0L, , drop = FALSE])
  # full years: all 48 weekly steps in every account's landscape row
  full <- purrr::map(land, ~ .x$year[.x$n_steps == 48L])
  years_lg <- sort(Reduce(intersect, full))
  if (! length(years_lg)) stop("no full year (48 steps) in the ledgers of ", lay$run, call. = FALSE)
  # a year inside the run that is not full: the period means would skip it,
  # so the summary flags it
  aux$year_gaps <- setdiff(seq(min(years_lg), max(years_lg)), years_lg)
  aux$ledger_rows <- purrr::map_int(lg, ~ sum(.x$step >= 1L))

  # the other files the period means read, and the full years each holds
  herds  <- .sv_pr_herds(out, parm)
  nspcon <- nrow(herds$names)
  mr     <- .sv_pr_read_multirun(out, nspcon)
  b1     <- .sv_pr_read_biom1(out)
  last_wk <- max(b1[b1[, 1] == 12, 2])
  b1d    <- b1[b1[, 1] == 12 & b1[, 2] == last_wk, , drop = FALSE]
  wc     <- .sv_pr_read_wdycvr(out)
  hy     <- .sv_pr_read_hydro(out)
  wk_n   <- table(as.integer(wc[, 3]))
  hl_n   <- table(herds$ledger$year)
  src_years <- list(
    ledger     = years_lg,
    multirun1  = unique(as.integer(mr[, 2])),
    biom1      = unique(as.integer(b1d[, 3])),
    wdycvr     = as.integer(names(wk_n)[wk_n == max(wk_n)]),
    herdledger = as.integer(names(hl_n)[hl_n == 12L * nspcon]),
    diagrpt    = unique(as.integer(hy$year)))
  # a file's full years within the ledgers' full years (the run's years)
  src_years[-1] <- purrr::map(src_years[-1], ~ sort(intersect(years_lg, .x)))
  aux$src_years <- src_years
  # the years each file's period means use: the arm's own, or, when the
  # arms differ, the years every arm has (sv_pair_report() reads again)
  eff <- if (is.null(use)) src_years else use
  aux$use <- eff
  years <- eff$ledger
  aux$years <- years

  # helper: yearly values of ledger columns of one account, as long rows
  ledger_y <- function(a, cols, ids) {
    d <- land[[a]]
    purrr::map2(cols, ids, ~ tibble::tibble(row_id = .y, year = d$year, value = rowSums(as.matrix(d[, .x, drop = FALSE])))) |>
      purrr::list_rbind()
  }

  ## T2 ledger residuals ----------------------------------------------------
  acc_flow <- list(
    n = list(cols = "MIN_NET_L", id = "MIN_NET_L", what = "net mineralisation MIN_NET_L"),
    c = list(cols = NULL, id = "G_sum", what = "production: sum of the G_* growth items"),
    w = list(cols = c("W_RAIN", "W_SNOWF"), id = "precip", what = "precipitation W_RAIN + W_SNOWF"))
  unit_of <- c(n = "g N/m2", c = "g C/m2", w = "mm")
  for (a in c("n", "c", "w")) {
    lt   <- .sv_lg_layout(a, ver = attr(lg[[a]], "ledger_version"))
    dict <- lt$dict
    unb  <- names(lt$ua)[lt$ua != 0]
    fl   <- acc_flow[[a]]
    if (a == "c") {
      fl$cols <- dict$name[dict$group == "item" & grepl("^G_", dict$name)]
      if (! length(fl$cols)) stop("carbon ledger: no G_* growth items", call. = FALSE)
      fl$what <- sprintf("production: sum of the %d G_* growth items", length(fl$cols))
    }
    src  <- sprintf("ledger_%s.out (sv_read_ledger, by name; columns_%s.csv), landscape row (scope 0, facet 0), yearly sum of weekly steps", a, a)
    items <- c("MODEL", "UNB", unb)
    ids   <- sprintf("T2.%s.%s", a, items)
    flow_id <- sprintf("T2.%s.flow.%s", a, fl$id)
    unb_id  <- sprintf("T2.%s.UNB_from_items", a)
    # each unbooked item as its signed effect on MODEL (ua x booked amount,
    # as sv_ledger_budget() computes it), so the items add up to the residual
    ua_of <- stats::setNames(c(1, 1, unname(lt$ua[unb])), ids)
    df_v <- ledger_y(a, as.list(items), ids)
    df_v$value <- df_v$value * unname(ua_of[df_v$row_id])
    df_v <- dplyr::bind_rows(
      df_v,
      # their sum, beside the printed UNB
      tibble::tibble(row_id = unb_id, year = land[[a]]$year,
                     value = rowSums(cbind(0, as.matrix(land[[a]][, unb, drop = FALSE]) %*% diag(unname(lt$ua[unb]), length(unb))))),
      ledger_y(a, list(fl$cols), flow_id))
    df_p <- .sv_pr_periods(df_v, years)
    # shares: ratio of the period means (a year's share is its own ratio)
    df_flow <- df_p[df_p$row_id == flow_id, c("period", "value")]
    df_share <-
      df_p |>
      dplyr::filter(.data$row_id %in% ids[items != "UNB"]) |>
      dplyr::left_join(dplyr::rename(df_flow, flow = "value"), dplyr::join_by("period")) |>
      dplyr::mutate(row_id = paste0(.data$row_id, ".pct_flow"),
                    value  = dplyr::if_else(.data$flow == 0, NA_real_, 100 * .data$value / .data$flow)) |>
      dplyr::select("row_id", "period", "value")
    # the checker's verdict on the whole ledger
    ck <- suppressMessages(sv_check_ledger(lg[[a]]))
    ok <- ! is.na(ck$pass)
    # rows of the whole ledger (every scope and facet, step >= 1) where an
    # unbooked item is not zero
    whole <- lg[[a]][lg[[a]]$step >= 1L & lg[[a]]$year %in% years, unb, drop = FALSE]
    n_rows <- nrow(whole)
    df_nz <- tibble::tibble(row_id = sprintf("T2.%s.%s.rows_nonzero", a, unb), period = "all",
                            value = as.numeric(colSums(as.matrix(whole) != 0)))
    vals[[length(vals) + 1L]] <- dplyr::bind_rows(
      df_p, df_share,
      tibble::tibble(row_id = sprintf("T2.%s.check_%s", a, c("comparisons", "failures")), period = "all",
                     value = c(sum(ck$n_compared[ok]), sum(ck$n_fail[ok]))),
      df_nz)
    desc <- dict$description[match(items, dict$name)]
    meas <- sprintf("%s: %s", items, desc)
    meas[-(1:2)] <- sprintf("%s; effect on MODEL: ua = %+d x booked amount", meas[-(1:2)], as.integer(lt$ua[unb]))
    meta[[length(meta) + 1L]] <- dplyr::bind_rows(
      .sv_pr_meta(ids, "T2", meas, sprintf("%s per year", unit_of[[a]]), "state", src),
      .sv_pr_meta(unb_id, "T2", "sum of the unbooked items' signed effects on MODEL (to set beside the printed UNB)",
                  sprintf("%s per year", unit_of[[a]]), "state",
                  sprintf("%s; ua x booked amount of %s", src, if (length(unb)) paste(unb, collapse = ", ") else "no unbooked item")),
      .sv_pr_meta(flow_id, "T2", fl$what, sprintf("%s per year", unit_of[[a]]), "state",
                  sprintf("%s; columns %s", src, paste(fl$cols, collapse = "+"))),
      .sv_pr_meta(paste0(ids[items != "UNB"], ".pct_flow"), "T2",
                  sprintf("%s as a share of %s (ratio of period means)",
                          c("MODEL", sprintf("%s's signed effect on MODEL (ua x booked amount)", unb)), fl$what),
                  "percent", "state", src),
      .sv_pr_meta(sprintf("T2.%s.check_%s", a, c("comparisons", "failures")), "T2",
                  c("sv_check_ledger(): comparisons, sum(n_compared[!is.na(pass)])",
                    "sv_check_ledger(): failures, sum(n_fail[!is.na(pass)])"),
                  "count", "state", sprintf("ledger_%s.out, sv_check_ledger(), whole ledger", a)),
      .sv_pr_meta(sprintf("T2.%s.%s.rows_nonzero", a, unb), "T2",
                  sprintf("rows of the whole ledger where %s is not zero", unb), "count of rows", "state",
                  sprintf("ledger_%s.out, every scope and facet, step >= 1 (step-0 rows, the opening stocks, are left out), in the full years of the period means; out of %d rows", a, n_rows)))
  }

  ## T3 production, standing biomass, cover --------------------------------
  dict_c <- .sv_lg_layout("c", ver = attr(lg$c, "ledger_version"))$dict
  src_c  <- "ledger_c.out (sv_read_ledger), landscape row (scope 0, facet 0)"
  grp    <- c("H", "S", "T")
  rep_cols <- sprintf("REP_ANPP_%s", grp)
  g_cols   <- purrr::map(grp, ~ dict_c$name[dict_c$group == "item" & grepl("^G_", dict_c$name) & dict_c$plant_group %in% .x])
  st_cols  <- purrr::map(grp, ~ dict_c$name[dict_c$group == "stock" & dict_c$plant_group %in% .x])
  vals[[length(vals) + 1L]] <- .sv_pr_periods(dplyr::bind_rows(
    ledger_y("c", as.list(rep_cols), sprintf("T3.c.%s", rep_cols)),
    ledger_y("c", g_cols, sprintf("T3.c.G_%s", grp)),
    ledger_y("c", st_cols, sprintf("T3.c.plant_stock_%s", grp))), years)
  meta[[length(meta) + 1L]] <- dplyr::bind_rows(
    .sv_pr_meta(sprintf("T3.c.%s", rep_cols), "T3",
                sprintf("above-ground production as the model reports it, %s (information item)", c("herbs", "shrubs", "trees")),
                "g C/m2/yr", "output routine", sprintf("%s, %s, yearly sum", src_c, rep_cols), prod = TRUE),
    .sv_pr_meta(sprintf("T3.c.G_%s", grp), "T3",
                sprintf("ledger production (G_* growth items), %s", c("herbs", "shrubs", "trees")),
                "g C/m2/yr", "state", sprintf("%s, yearly sum of %s", src_c, purrr::map_chr(g_cols, ~ paste(.x, collapse = "+"))), prod = TRUE),
    .sv_pr_meta(sprintf("T3.c.plant_stock_%s", grp), "T3",
                sprintf("plant carbon stock at year end, %s", c("herbs", "shrubs", "trees")),
                "g C/m2", "state", sprintf("%s, last step of the year, %s", src_c, purrr::map_chr(st_cols, ~ paste(.x, collapse = "+")))))

  # multirun1.out (Svland.f:1605), one row a year (read above)
  mr_y <- as.integer(mr[, 2])
  mr_col <- function(pos, id) tibble::tibble(row_id = id, year = mr_y, value = mr[, pos])
  src_mr <- "multirun1.out, Svland.f:1605 format 930, field"
  mr_prod <- c(hbanpp = 4L, shanpp = 5L, tranpp = 6L)
  mr_pk   <- c(PkBHrb = 10L, PkBShb = 11L, PkBWdy = 12L)
  vals[[length(vals) + 1L]] <- .sv_pr_periods(dplyr::bind_rows(
    purrr::map2(mr_prod, sprintf("T3.multirun.%s", names(mr_prod)), mr_col) |> purrr::list_rbind(),
    purrr::map2(mr_pk, sprintf("T3.multirun.%s", names(mr_pk)), mr_col) |> purrr::list_rbind()), eff$multirun1)
  meta[[length(meta) + 1L]] <- dplyr::bind_rows(
    .sv_pr_meta(sprintf("T3.multirun.%s", names(mr_prod)), "T3",
                sprintf("ANPP as multirun1.out reports it (yrfganpp), %s", c("herbaceous", "shrub", "tree")),
                "g/m2/yr (f7.2)", "output routine", sprintf("%s %d (yrfganpp(%d))", src_mr, mr_prod, 1:3), prod = TRUE),
    .sv_pr_meta(sprintf("T3.multirun.%s", names(mr_pk)), "T3",
                sprintf("peak biomass (fgbiopk), %s", c("herbaceous", "shrub", "woody")),
                "g/m2 (f7.2)", "output routine", sprintf("%s %d (fgbiopk(%d))", src_mr, mr_pk, 1:3)))

  # biom1.out at December, last week (year-to-date sums at year end; read above)
  b1_pos <- c(AnppHrb = 5L, AnppShb = 6L, AnppWdy = 7L, BnppHrb = 8L, BnppShb = 9L, BnppWdy = 10L)
  vals[[length(vals) + 1L]] <- .sv_pr_periods(dplyr::bind_rows(
    purrr::map2(b1_pos, sprintf("T3.biom1.%s", names(b1_pos)),
                ~ tibble::tibble(row_id = .y, year = as.integer(b1d[, 3]), value = b1d[, .x])) |> purrr::list_rbind(),
    tibble::tibble(row_id = "T3.biom1.S2a", year = as.integer(b1d[, 3]), value = rowSums(b1d[, 5:10, drop = FALSE]))), eff$biom1)
  src_b1 <- sprintf("biom1.out, Svland.f:1185 format 1201, December week %d row (year-to-date), field", last_wk)
  meta[[length(meta) + 1L]] <- dplyr::bind_rows(
    .sv_pr_meta(sprintf("T3.biom1.%s", names(b1_pos)), "T3",
                c("ANPP herbaceous (S1)", "ANPP shrub", "ANPP woody", "BNPP herbaceous", "BNPP shrub", "BNPP woody"),
                "g/m2/yr (f7.1)", "output routine", sprintf("%s %d", src_b1, b1_pos), prod = TRUE),
    .sv_pr_meta("T3.biom1.S2a", "T3", "S2(a): sum of above- and below-ground NPP, all groups",
                "g/m2/yr", "output routine", sprintf("%s 5 to 10, summed", src_b1), prod = TRUE))

  # wdycvr.out: cover is a state, so the mean of the year's weekly rows (read above)
  cv_pos <- c(TreeCvr = 4L, ShrbCvr = 5L, UShbCvr = 6L)
  df_cv <- purrr::imap(cv_pos, ~ tibble::tibble(col = .y, year = as.integer(wc[, 3]), month = as.integer(wc[, 1]), value = wc[, .x])) |>
    purrr::list_rbind()
  aux$cover_month <- dplyr::summarise(df_cv, value = mean(.data$value), .by = c("col", "year", "month"))
  vals[[length(vals) + 1L]] <-
    df_cv |>
    dplyr::summarise(value = mean(.data$value), .by = c("col", "year")) |>
    dplyr::mutate(row_id = sprintf("T3.cover.%s", .data$col)) |>
    dplyr::select("row_id", "year", "value") |>
    .sv_pr_periods(eff$wdycvr)
  meta[[length(meta) + 1L]] <- .sv_pr_meta(
    sprintf("T3.cover.%s", names(cv_pos)), "T3",
    sprintf("%s cover, landscape (syscvr%s), mean of the year's weekly rows", c("tree", "shrub", "understorey shrub"), c("tr", "sh", "shu")),
    "fraction", "state", sprintf("wdycvr.out, Trsysout.f:332 format 111, field %d", cv_pos))

  ## T4 soil ----------------------------------------------------------------
  dict_n <- .sv_lg_layout("n", ver = attr(lg$n, "ledger_version"))$dict
  dict_w <- .sv_lg_layout("w", ver = attr(lg$w, "ledger_version"))$dict
  min_cols <- dict_n$name[dict_n$group == "stock" & grepl("^mineral N", dict_n$description)]
  som_cols <- dict_c$name[dict_c$group == "stock" & grepl("organic matter", dict_c$description)]
  n_flows <- list(N_LCH3 = "N_LCH3", N_UPT = c("N_UPT1", "N_UPT2", "N_UPT3"), MIN_NET_L = "MIN_NET_L")
  w_flows <- list(W_DRNR = "W_DRNR", W_DRN3 = "W_DRN3", W_DRN_total = c("W_DRNR", "W_DRN3"), W_INF1 = "W_INF1",
                  W_BSEV = "W_BSEV", W_FLDEL = "W_FLDEL", W_WTUP = "W_WTUP", W_TRAN = c("W_TRAN1", "W_TRAN2", "W_TRAN3"))
  # water in soil: mean of every weekly step of the period
  lw <- lg$w[lg$w$scope == 0L & lg$w$facet == 0L & lg$w$step >= 1L & lg$w$year %in% years, , drop = FALSE]
  sw_cols <- c(SOIL_mean = "SOIL", SW1_mean = "SW1", SW2_mean = "SW2", SW3_mean = "SW3")
  df_sw <- purrr::imap(sw_cols, ~ tibble::tibble(row_id = sprintf("T4.w.%s", .y), year = lw$year, value = lw[[.x]])) |>
    purrr::list_rbind()
  df_sw_p <- dplyr::bind_rows(
    dplyr::summarise(df_sw, value = mean(.data$value), .by = c("row_id", "year")) |>
      dplyr::transmute(.data$row_id, period = as.character(.data$year), .data$value),
    dplyr::summarise(df_sw, first10 = mean(.data$value[.data$year %in% utils::head(years, 10L)]),
                     all = mean(.data$value), .by = "row_id") |>
      tidyr::pivot_longer(c("first10", "all"), names_to = "period", values_to = "value"))
  vals[[length(vals) + 1L]] <- dplyr::bind_rows(
    .sv_pr_periods(dplyr::bind_rows(
      ledger_y("n", list(min_cols), "T4.n.mineral_N"),
      ledger_y("c", list(som_cols), "T4.c.SOM"),
      ledger_y("c", list("SOIL"), "T4.c.SOIL"),
      ledger_y("n", unname(n_flows), sprintf("T4.n.%s", names(n_flows))),
      ledger_y("w", unname(w_flows), sprintf("T4.w.%s", names(w_flows)))), years),
    # diagrpt.out (read above)
    .sv_pr_periods(tibble::tibble(row_id = sprintf("T4.w.streamflow.unit%d", hy$unit_no), year = hy$year, value = hy$streamflow),
                   eff$diagrpt),
    df_sw_p)
  src_n <- "ledger_n.out (sv_read_ledger), landscape row (scope 0, facet 0)"
  src_w <- "ledger_w.out (sv_read_ledger), landscape row (scope 0, facet 0)"
  meta[[length(meta) + 1L]] <- dplyr::bind_rows(
    .sv_pr_meta("T4.n.mineral_N", "T4", "soil mineral N at year end", "g N/m2", "state",
                sprintf("%s, last step of the year, %s", src_n, paste(min_cols, collapse = "+"))),
    .sv_pr_meta("T4.c.SOM", "T4", "soil organic carbon (organic matter pools) at year end", "g C/m2", "state",
                sprintf("%s, last step of the year, %s", src_c, paste(som_cols, collapse = "+"))),
    .sv_pr_meta("T4.c.SOIL", "T4", "litter and soil carbon (the ledger's SOIL total) at year end", "g C/m2", "state",
                sprintf("%s, last step of the year, SOIL", src_c)),
    .sv_pr_meta(sprintf("T4.n.%s", names(n_flows)), "T4",
                c("nitrogen leaching from the lower layer", "plant N uptake", "net mineralisation"),
                "g N/m2/yr", "state", sprintf("%s, yearly sum of %s", src_n, purrr::map_chr(n_flows, ~ paste(.x, collapse = "+")))),
    .sv_pr_meta(sprintf("T4.w.%s", names(w_flows)), "T4",
                c("water routed through the profile (W_DRNR)", "drainage out of layer 3", "total drainage",
                  "infiltration into layer 1", "bare-soil evaporation", "lateral inflow delivered",
                  "transpiration supplied by the water table (information item)", "transpiration from the soil layers"),
                "mm/yr", "state", sprintf("%s, yearly sum of %s", src_w, purrr::map_chr(w_flows, ~ paste(.x, collapse = "+")))),
    .sv_pr_meta("T4.w.SOIL_mean", "T4", "water in soil (layers 1-3), mean of every weekly step of the period", "mm", "state",
                sprintf("%s, SOIL (= SW1+SW2+SW3), steps >= 1", src_w)),
    .sv_pr_meta(sprintf("T4.w.SW%d_mean", 1:3), "T4",
                sprintf("water in soil layer %d, mean of every weekly step of the period", 1:3), "mm", "state",
                sprintf("%s, SW%d, steps >= 1", src_w, 1:3)),
    .sv_pr_meta(sprintf("T4.w.streamflow.unit%d", sort(unique(hy$unit_no))), "T4",
                sprintf("streamflow of stream-output unit %d", sort(unique(hy$unit_no))), "mm/yr over the unit's cells",
                "output routine", "diagrpt.out, Hydro Unit Flows, Svland.f:1713 format 1101, field 13 (streamannmm)"))

  ## T5 herds ---------------------------------------------------------------
  hl <- herds$ledger
  aux$herd_month <- hl[, c("herd", "year", "month", "n_end", "fixed")]
  hl_y <- hl[hl$year %in% eff$herdledger, , drop = FALSE]
  death_cols <- grep("^deaths_", names(hl), value = TRUE)
  hl_y$deaths <- rowSums(as.matrix(hl_y[, death_cols, drop = FALSE]))
  hid <- function(k, what) sprintf("T5.herd%02d.%s", k, what)
  # herdledger.out rows on its years, multirun1.out rows on its own
  df_h <- dplyr::bind_rows(
    dplyr::filter(hl_y, .data$month == 12L) |> dplyr::transmute(row_id = hid(.data$herd, "n_dec"), .data$year, value = .data$n_end),
    dplyr::summarise(hl_y, removals_mgmt = sum(.data$removals_mgmt), births = sum(.data$births), deaths = sum(.data$deaths),
                     kills_predator = sum(.data$kills_predator), newborns_burden = sum(.data$newborns_burden),
                     .by = c("herd", "year")) |>
      tidyr::pivot_longer(c("removals_mgmt", "births", "deaths", "kills_predator", "newborns_burden"), names_to = "what") |>
      dplyr::transmute(row_id = hid(.data$herd, .data$what), .data$year, .data$value))
  df_hm <- dplyr::bind_rows(
    purrr::map(seq_len(nspcon), ~ tibble::tibble(row_id = hid(.x, "HCd"), year = mr_y, value = mr[, 12L + nspcon + .x])) |> purrr::list_rbind(),
    purrr::map(seq_len(nspcon), ~ tibble::tibble(row_id = hid(.x, "HDn"), year = mr_y, value = mr[, 12L + .x])) |> purrr::list_rbind(),
    purrr::map2(7:9, sprintf("T5.offtake.%s", c("hrbofftk", "shofftk", "trofftk")), mr_col) |> purrr::list_rbind())
  vals[[length(vals) + 1L]] <- dplyr::bind_rows(.sv_pr_periods(df_h, eff$herdledger), .sv_pr_periods(df_hm, eff$multirun1))
  hn <- herds$names
  src_hl <- "herdledger.out (sv_read_herd_ledger)"
  meta[[length(meta) + 1L]] <- dplyr::bind_rows(purrr::map(seq_len(nspcon), function(k) {
    nm <- hn$herd_name[k]
    .sv_pr_meta(hid(k, c("n_dec", "removals_mgmt", "births", "deaths", "kills_predator", "newborns_burden", "HCd", "HDn")), "T5",
                sprintf("%s: %s", nm, c("animals at the end of December", "management removals", "births",
                                       sprintf("deaths (sum of %s; predator kills, newborns lost to burden and removals are separate rows)",
                                               paste(death_cols, collapse = ", ")),
                                       "kills by predators", "newborns removed by the burden fecundity multiplier",
                                       "herd condition (avgcond/12)", "herd density (hpopt/simkm2)")),
                c("animals", "animals/yr", "animals/yr", "animals/yr", "animals/yr", "animals/yr",
                  "condition index summed over the year's prints / 12", "animals/km2"),
                c("state", "state", "state", "state", "state", "state", "output routine", "output routine"),
                c(sprintf("%s, n_end at month 12", src_hl), sprintf("%s, removals_mgmt, yearly sum", src_hl),
                  sprintf("%s, births, yearly sum", src_hl),
                  sprintf("%s, %s, yearly sum", src_hl, paste(death_cols, collapse = "+")),
                  sprintf("%s, kills_predator, yearly sum", src_hl),
                  sprintf("%s, newborns_burden, yearly sum", src_hl),
                  sprintf("%s %d (HCd%d)", src_mr, 12L + nspcon + k, k %% 10L),
                  sprintf("%s %d (HDn%d)", src_mr, 12L + k, k %% 10L)))
  }),
  .sv_pr_meta(sprintf("T5.offtake.%s", c("hrbofftk", "shofftk", "trofftk")), "T5",
              sprintf("offtake by plant group, landscape (yrfgoffw), %s", c("herbaceous", "shrub", "tree")),
              "g/m2/yr (f7.2)", "output routine", sprintf("%s %d (yrfgoffw(%d))", src_mr, 7:9, 1:3)))
  aux$herds <- hn
  aux$hcd <- purrr::map(seq_len(nspcon), ~ tibble::tibble(herd = .x, year = mr_y, hcd = mr[, 12L + nspcon + .x])) |> purrr::list_rbind()
  aux$prints_per_year <- nrow(b1) / length(unique(b1[, 3]))

  ## T6 fire years (values filled per arm from the control's cell groups) ---
  aux$nppcell <- .sv_pr_read_nppcell(out)
  pf <- .sv_pr_read_pptsnfire(out)
  aux$burn_area <- tibble::tibble(year = as.integer(pf[, 3]), value = pf[, 13]) |>
    dplyr::summarise(value = sum(.data$value), .by = "year")

  list(meta = dplyr::bind_rows(meta), vals = dplyr::bind_rows(vals), aux = aux, lay = lay)
}

# Herd names and the herd ledger of a run (names from consume.prm through the
# package's herd ledger reader)
.sv_pr_herds <- function(out, parm) {
  hl <- sv_read_herd_ledger(out, consume_path = file.path(parm, "consume.prm"))
  hn <- dplyr::distinct(hl, .data$herd, .data$herd_name) |> dplyr::arrange(.data$herd)
  list(ledger = hl, names = hn)
}



# T6: burned and unburned cells --------------------------------------------

# The cell groups of each fire year, from the control's staged deck: the
# fire schedule (sv_read_fire_schedule) and the burn maps it names, found
# under the deck's gispath (svpaths.dat) the way Mapread.f opens them. Two
# control asserts on the cell numbering: the ledger's hand-budget cells
# (row, col in the deck's numbering against the model's cell index), and every
# cell nppcell.out writes must lie on the vegetation map (value > 0).
.sv_pr_fire_cells <- function(arm) {
  parm  <- arm$lay$parm
  years <- arm$aux$years
  res <- list(ok = FALSE, why = "", groups = NULL, schedule = NULL, evidence = character(), gis = NA_character_)
  sched <- tryCatch(sv_read_fire_schedule(parm), error = function(e) NULL)
  if (is.null(sched)) {
    res$why <- "no fire schedule could be read from the deck"
    return(res)
  }
  sched <- sched[sched$year %in% years, , drop = FALSE]
  res$schedule <- sched
  if (! nrow(sched)) {
    res$ok <- TRUE
    return(res)
  }
  gis <- .sv_pr_nml(file.path(parm, "svpaths.dat"), "gispath")
  gis <- gsub("\\\\", "/", gis)
  res$gis <- gis
  if (is.na(gis) || ! dir.exists(gis)) {
    res$why <- sprintf("the deck's gispath (%s) is not a folder on this computer", gis)
    return(res)
  }
  veg_name <- .sv_pr_nml(file.path(parm, "mapprm.prm"), "vegmap")
  r_veg <- tryCatch(.sv_pr_read_rst(file.path(gis, veg_name)), error = function(e) NULL)
  if (is.null(r_veg)) {
    res$why <- sprintf("the vegetation map %s could not be read", veg_name)
    return(res)
  }
  ci <- tryCatch(.sv_pr_cell_index(parm, r_veg$nrow, r_veg$ncol), error = function(e) conditionMessage(e))
  if (is.character(ci)) {
    res$why <- ci
    return(res)
  }
  # assert 1: hand-budget cells of the water ledger (row, col in the deck's
  # Idrisi numbering) carry the model's cell index the numbering gives
  lgw <- sv_read_ledger(arm$lay$out, "w")
  hb  <- unique(lgw[lgw$scope > 0L, c("cell", "row", "col")])
  if (identical(ci$irowcol, 1L) && nrow(hb)) {
    file_i <- hb$row * r_veg$ncol + hb$col + 1L     # Idrisi row 0 at the top, col 0 at the left
    a1 <- all(ci$narea[file_i] == hb$cell)
    res$evidence <- c(res$evidence, sprintf("hand-budget cells: %d of %d carry the derived index (%s)",
                                            sum(ci$narea[file_i] == hb$cell), nrow(hb),
                                            paste(sprintf("row %d col %d -> cell %d", hb$row, hb$col, hb$cell), collapse = "; ")))
  } else {
    a1 <- TRUE
    res$evidence <- c(res$evidence, "hand-budget cell assert not made (no hand-budget cell or irowcol not 1)")
  }
  # assert 2: every cell nppcell.out writes lies on the vegetation map, and
  # the raster order taken as the cell order (the trap) does not
  np_cells <- unique(arm$aux$nppcell$cell)
  on_veg   <- ci$narea[r_veg$v > 0]
  flip     <- seq_along(r_veg$v)[r_veg$v > 0]
  a2 <- all(np_cells %in% on_veg)
  res$evidence <- c(res$evidence, sprintf(
    "nppcell.out cells on the vegetation map (value > 0): %d of %d by the model's numbering; %d of %d if the raster order were the cell order",
    sum(np_cells %in% on_veg), length(np_cells), sum(np_cells %in% flip), length(np_cells)))
  if (! (a1 && a2)) {
    res$why <- "the cell-numbering asserts failed"
    return(res)
  }
  # burned cells per fire year: any of the year's maps > 0
  maps <- split(sched$map, sched$year)
  res$groups <- purrr::imap(maps, function(m, y) {
    r_burn <- purrr::map(m, ~ .sv_pr_read_rst(file.path(gis, trimws(.x))))
    # a burn map of other dimensions would be recycled against the cell index
    for (k in seq_along(r_burn)) {
      if (r_burn[[k]]$nrow != r_veg$nrow || r_burn[[k]]$ncol != r_veg$ncol)
        stop(sprintf("burn map %s is %d rows x %d columns, the vegetation map %s is %d x %d: T6 cannot match its cells",
                     trimws(m[k]), r_burn[[k]]$nrow, r_burn[[k]]$ncol, veg_name, r_veg$nrow, r_veg$ncol), call. = FALSE)
    }
    burned <- Reduce(`|`, purrr::map(r_burn, ~ .x$v > 0))
    b_cells <- ci$narea[burned & ! is.na(ci$narea)]
    list(year = as.integer(y), maps = m, burned = intersect(np_cells, b_cells),
         unburned = setdiff(np_cells, b_cells), burned_off_run = length(setdiff(b_cells, np_cells)),
         md5 = unname(tools::md5sum(file.path(gis, trimws(m)))))
  })
  res$ok <- TRUE
  res
}

# T6 rows of one arm, on the control's cell groups
.sv_pr_t6_arm <- function(arm, fc) {
  years <- arm$aux$years
  sched <- fc$schedule
  if (is.null(sched) || ! nrow(sched)) return(list(meta = NULL, vals = NULL))
  fy <- sort(unique(sched$year))
  ba <- arm$aux$burn_area
  vals <- list(tibble::tibble(row_id = sprintf("T6.fire%d.burn_area", fy), period = as.character(fy),
                              value = ba$value[match(fy, ba$year)]))
  meta <- list(.sv_pr_meta(sprintf("T6.fire%d.burn_area", fy), "T6", "area burned in the fire year",
                           "km2 (burnareat x cellsz, REASONED)", "output routine",
                           "pptsnfire.out, Svland.f:1228 format 1205, field 13 (burnareat), yearly sum of weekly rows"))
  if (fc$ok) {
    np <- arm$aux$nppcell
    for (g in fc$groups) {
      for (grp_name in c("burned", "unburned")) {
        cells <- g[[grp_name]]
        id <- sprintf("T6.fire%d.%s", g$year, grp_name)
        yy <- intersect(c(g$year, g$year + 1L), years)
        sub <- np[np$cell %in% cells & np$year %in% yy, , drop = FALSE]
        # one row per year even when the group has no cell (value NA): rows are never dropped
        df_m <-
          dplyr::summarise(sub, herb = mean(.data$herb), shrub = mean(.data$shrub), tree = mean(.data$tree), .by = "year") |>
          dplyr::right_join(tibble::tibble(year = yy), dplyr::join_by("year"))
        vals[[length(vals) + 1L]] <- dplyr::bind_rows(
          tibble::tibble(row_id = paste0(id, ".n_cells"), period = as.character(g$year), value = length(cells)),
          tidyr::pivot_longer(df_m, c("herb", "shrub", "tree"), names_to = "what") |>
            dplyr::transmute(row_id = sprintf("%s.%s", id, .data$what), period = as.character(.data$year), .data$value))
        src <- sprintf("nppcell.out, Svland.f:1566 format 9300, fields 4-6 (hbnpp, shnpp, trnpp / 10), mean over the %s cells; burn maps %s (md5 %s)",
                       grp_name, paste(trimws(g$maps), collapse = "+"), paste(substr(g$md5, 1, 8), collapse = "+"))
        meta[[length(meta) + 1L]] <- dplyr::bind_rows(
          .sv_pr_meta(paste0(id, ".n_cells"), "T6", sprintf("%s cells in the fire year %d (simulated cells only; %d burned cells off the run)",
                                                           grp_name, g$year, g$burned_off_run),
                      "cells", "state", sprintf("burn maps %s > 0 against the cells nppcell.out writes", paste(trimws(g$maps), collapse = "+"))),
          .sv_pr_meta(sprintf("%s.%s", id, c("herb", "shrub", "tree")), "T6",
                      sprintf("mean %s ANPP of the %s cells, fire year %d and the year after", c("herbaceous", "shrub", "tree"), grp_name, g$year),
                      "g/m2/yr", "output routine", src))
      }
    }
  }
  list(meta = dplyr::bind_rows(meta), vals = dplyr::bind_rows(vals))
}



# T1 files -----------------------------------------------------------------

.sv_pr_list_files <- function(dir) {
  p <- list.files(dir, recursive = TRUE, all.files = TRUE, no.. = TRUE)
  f <- file.path(dir, p)
  tibble::tibble(path = p, size = file.size(f), md5 = unname(tools::md5sum(f)))
}

# The lines of a text file, byte for byte: split at each line feed only, so a
# carriage return stays in its line; a NUL byte (run.log holds some) becomes
# the token "<NUL>" so it neither ends the line nor equals a space; and
# whether the file ends in a line feed is returned beside the lines.
.sv_pr_read_lines_raw <- function(file) {
  b <- readBin(file, "raw", file.size(file))
  final_lf <- length(b) > 0L && b[length(b)] == as.raw(10L)
  nul <- b == as.raw(0L)
  if (any(nul)) {
    tok  <- charToRaw("<NUL>")
    lens <- ifelse(nul, length(tok), 1L)
    at   <- cumsum(lens) - lens + 1L
    nb   <- raw(sum(lens))
    nb[at[! nul]] <- b[! nul]
    nb[as.vector(outer(seq_along(tok) - 1L, at[nul], `+`))] <- rep(tok, sum(nul))
    b <- nb
  }
  s <- rawToChar(b)
  Encoding(s) <- "bytes"
  list(lines = strsplit(s, "\n", fixed = TRUE, useBytes = TRUE)[[1]], final_lf = final_lf)
}

# Files compared by their bytes alone (any difference is content): rasters,
# images, binaries and archives, and any file holding control bytes other
# than tab, line feed, carriage return, form feed and NUL.
.sv_pr_is_binary <- function(path, file) {
  if (grepl("\\.(img|bin|rst|rds|rda|exe|dll|o|zip|gz|png|jpg|jpeg|tif|tiff|pdf|parquet|xlsx|docx)$", path, ignore.case = TRUE))
    return(TRUE)
  b <- as.integer(readBin(file, "raw", file.size(file)))
  any(b < 32L & ! b %in% c(0L, 9L, 10L, 12L, 13L))
}

# An arm's own run location, as literal strings: the run folder itself and the
# working folder the model ran in, as the arm's own staged svpaths.dat records
# it (`workpath`; the model writes its paths under it, and that folder is
# removed after the run, so it cannot be listed). Longest first, so a root
# inside another is never replaced before it.
.sv_pr_roots <- function(run) {
  run <- normalizePath(run, winslash = "/", mustWork = FALSE)
  sv  <- file.path(run, c("parm/svpaths.dat", "config/parm/svpaths.dat", "config/svpaths.dat"))
  wp  <- unlist(purrr::map(sv[file.exists(sv)], ~ .sv_pr_nml(.x, "workpath")))
  r   <- sub("[\\\\/]+$", "", gsub("\\\\", "/", c(run, wp[! is.na(wp) & nzchar(wp)])))
  r   <- unique(r[nzchar(r)])
  r[order(nchar(r), decreasing = TRUE)]
}

# Replace each root, written with "/" or "\" and in any case, by "<RUN>" when
# the whole root is present and is followed by a path separator, a quote, a
# space, a comma or the end of the line: the root is matched as an escaped
# literal, so no character outside it is taken.
.sv_pr_replace_roots <- function(s, roots) {
  esc <- function(x) gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x)
  for (r in roots) {
    for (v in unique(c(r, gsub("/", "\\\\", r)))) {
      s <- gsub(sprintf("(?i)%s(?=[\\\\/'\"\\s,]|$)", esc(v)), "<RUN>", s, perl = TRUE, useBytes = TRUE)
    }
  }
  s
}

# The lines the model writes that hold a wall-clock or elapsed time and
# nothing else that can differ, found by comparing real runs of one model
# (two runs of the same executable, a run against its noise arm, at 500 m
# and 100 m, in the out/ and the archived native/ layout; runs/W6/survey_T1.R):
# run.log's elapsed-time line and six lines of runtime.out. A differing pair of
# lines is a time pair only when both match the same entry. Every other line
# of these files, "months simulated" and "grid-cells simulated" included, is
# content.
.sv_pr_num <- "[-+]?[0-9]*\\.?[0-9]+([Ee][-+]?[0-9]+)?"
.sv_pr_time_lines <- list(
  list(file = "(^|/)run\\.log$",
       line = sprintf("^ *Elapsed Time \\(seconds\\) +%s *$", .sv_pr_num)),
  list(file = "(^|/)(out|native)/runtime\\.out$",
       line = sprintf("^ *%s +%s *$", .sv_pr_num,
                      c("seconds total elapsed", "minutes total", "hours total", "minutes per year",
                        "seconds per month", "seconds per grid-cell per month"))))

.sv_pr_is_time_pair <- function(path, x, y) {
  pats <- unlist(purrr::map(purrr::keep(.sv_pr_time_lines, ~ grepl(.x$file, path, ignore.case = TRUE)), "line"))
  if (! length(pats)) return(rep(FALSE, length(x)))
  purrr::map2_lgl(x, y, function(a, b) any(vapply(pats, function(p)
    grepl(p, a, perl = TRUE, useBytes = TRUE) && grepl(p, b, perl = TRUE, useBytes = TRUE), logical(1))))
}

# Two differing text files differ "in paths or times only" when every line
# that differs is either (a) a time pair (.sv_pr_time_lines), or (b) a path
# pair: the arm's own root (.sv_pr_roots) is present in at least one of the
# two lines, and the lines are equal once each arm's roots are replaced by
# "<RUN>" and, on those lines only, runs of spaces are collapsed (the model
# writes a path right-justified in a fixed-width field, so a root of another
# length shifts the padding). Any other difference is content: the file
# "differs". When in doubt the answer is "differs".
.sv_pr_paths_times_only <- function(f1, f2, path, roots1, roots2) {
  if (.sv_pr_is_binary(path, f1) || .sv_pr_is_binary(path, f2)) return(FALSE)
  r1 <- .sv_pr_read_lines_raw(f1)
  r2 <- .sv_pr_read_lines_raw(f2)
  # a final line feed in one file only, or another line count, is content
  if (r1$final_lf != r2$final_lf) return(FALSE)
  l1 <- r1$lines
  l2 <- r2$lines
  if (length(l1) != length(l2)) return(FALSE)
  d <- which(l1 != l2)
  # the files differ by md5, so equal lines mean a byte this reading cannot
  # tell apart: content
  if (! length(d)) return(FALSE)
  x <- l1[d]
  y <- l2[d]
  # the model ends its lines with CR LF on Windows: a time pair is matched
  # without the carriage return, and both lines must have it or lack it
  cr <- function(s) grepl("\r$", s, useBytes = TRUE)
  no_cr <- function(s) sub("\r$", "", s, useBytes = TRUE)
  is_time <- .sv_pr_is_time_pair(path, no_cr(x), no_cr(y)) & cr(x) == cr(y)
  rx <- .sv_pr_replace_roots(x, roots1)
  ry <- .sv_pr_replace_roots(y, roots2)
  # only runs of spaces are collapsed (the model pads a path with spaces), so
  # a tab, a carriage return or a NUL token still counts
  squeeze <- function(s) sub("^ +", "", sub(" +$", "", gsub(" {2,}", " ", s, useBytes = TRUE), useBytes = TRUE), useBytes = TRUE)
  is_path <- (rx != x | ry != y) & squeeze(rx) == squeeze(ry)
  all(is_time | is_path)
}

.sv_pr_t1 <- function(ctl, cand) {
  roots_ctl  <- .sv_pr_roots(ctl)
  roots_cand <- .sv_pr_roots(cand)
  a <- .sv_pr_list_files(ctl)
  b <- .sv_pr_list_files(cand)
  df <- dplyr::full_join(dplyr::rename(a, size_control = "size", md5_control = "md5"),
                         dplyr::rename(b, size_candidate = "size", md5_candidate = "md5"),
                         dplyr::join_by("path"))
  df$identical <- ! is.na(df$md5_control) & ! is.na(df$md5_candidate) & df$md5_control == df$md5_candidate
  df$kind <- dplyr::case_when(is.na(df$md5_candidate) ~ "only in control",
                              is.na(df$md5_control)   ~ "only in candidate",
                              df$identical            ~ "identical",
                              .default = "differs")
  for (i in which(df$kind == "differs")) {
    if (.sv_pr_paths_times_only(file.path(ctl, df$path[i]), file.path(cand, df$path[i]), df$path[i], roots_ctl, roots_cand))
      df$kind[i] <- "differs in paths or times only"
  }
  df[order(df$path), c("path", "size_control", "size_candidate", "md5_control", "md5_candidate", "identical", "kind")]
}



# Pair stage ---------------------------------------------------------------

# Join the arms' values by row and period and add the shared columns.
.sv_pr_join <- function(meta, v_ctl, v_cand, v_noise) {
  df <-
    dplyr::full_join(dplyr::rename(v_ctl, control = "value"), dplyr::rename(v_cand, candidate = "value"),
                     dplyr::join_by("row_id", "period"))
  df <- if (is.null(v_noise)) dplyr::mutate(df, noise = NA_real_) else
    dplyr::left_join(df, dplyr::rename(v_noise, noise = "value"), dplyr::join_by("row_id", "period"))
  df |>
    dplyr::left_join(meta, dplyr::join_by("row_id")) |>
    dplyr::mutate(diff         = .data$candidate - .data$control,
                  pct          = dplyr::if_else(.data$control == 0, NA_real_, 100 * .data$diff / abs(.data$control)),
                  noise_diff   = .data$noise - .data$control,
                  beyond_noise = abs(.data$diff) > abs(.data$noise_diff))
}

# A row whose yearly values cover other years in one arm than in another
# (a year missing on that row only, within years every file holds) gets its
# period means again on the years every arm has for it. A share row
# (`.pct_flow`, a ratio of period means) cannot be rebuilt from its yearly
# ratios, so its period values become NA. Returns the table and the row ids.
.sv_pr_align_rows <- function(df) {
  yearly <- df[grepl("^[0-9]{4}$", df$period), , drop = FALSE]
  has_noise <- any(! is.na(df$noise))
  ids <- unique(df$row_id[df$period %in% c("first10", "all")])
  yrs <- function(r, col) as.integer(r$period[! is.na(r[[col]])])
  bad <- purrr::keep(ids, function(id) {
    r <- yearly[yearly$row_id == id, , drop = FALSE]
    if (! nrow(r)) return(FALSE)
    ! setequal(yrs(r, "control"), yrs(r, "candidate")) || (has_noise && ! setequal(yrs(r, "control"), yrs(r, "noise")))
  })
  for (id in bad) {
    r <- yearly[yearly$row_id == id, , drop = FALSE]
    common <- sort(Reduce(intersect, purrr::map(c("control", "candidate", if (has_noise) "noise"), ~ yrs(r, .x))))
    for (per in c("first10", "all")) {
      use <- if (per == "first10") utils::head(common, 10L) else common
      i <- which(df$row_id == id & df$period == per)
      for (col in c("control", "candidate", if (has_noise) "noise")) {
        df[[col]][i] <- if (grepl("[.]pct_flow$", id) || ! length(use)) NA_real_ else
          mean(r[[col]][as.integer(r$period) %in% use])
      }
    }
  }
  if (length(bad)) {
    i <- df$row_id %in% bad & df$period %in% c("first10", "all")
    df$diff[i]         <- df$candidate[i] - df$control[i]
    df$pct[i]          <- dplyr::if_else(df$control[i] == 0, NA_real_, 100 * df$diff[i] / abs(df$control[i]))
    df$noise_diff[i]   <- df$noise[i] - df$control[i]
    df$beyond_noise[i] <- abs(df$diff[i]) > abs(df$noise_diff[i])
  }
  list(df = df, rows = bad)
}

# Rows computed from two arms at once. Each is written so that a run compared
# with itself gives diff 0:
# - <row>.worst_year_pct: diff = the yearly pct with the largest absolute
#   value (signed), the year in `source`; noise_diff = the same for the noise
#   arm against the control.
# - T3.cover.<col>.max_abs_month_diff: diff = the largest absolute difference
#   of the monthly mean cover, in percentage points.
# - T5.herdNN.months_identical: control = months compared, candidate = months
#   with n_end exactly equal, diff = minus the months that differ.
.sv_pr_pair_rows <- function(df, meta, ctl, cand, noise) {
  out <- list()
  yearly <- df[grepl("^[0-9]{4}$", df$period) & df$row_id %in% meta$row_id[meta$prod], , drop = FALSE]
  worst <- function(p, yr) {
    if (all(is.na(p))) return(c(NA_real_, NA_real_))
    i <- which.max(abs(p))
    c(p[i], yr[i])
  }
  df_w <-
    yearly |>
    dplyr::mutate(npct = dplyr::if_else(.data$control == 0, NA_real_, 100 * (.data$noise - .data$control) / abs(.data$control))) |>
    dplyr::summarise(w   = worst(.data$pct, as.integer(.data$period))[1],
                     wy  = worst(.data$pct, as.integer(.data$period))[2],
                     nw  = worst(.data$npct, as.integer(.data$period))[1],
                     .by = c("row_id", "table"))
  out$worst <- tibble::tibble(
    row_id = paste0(df_w$row_id, ".worst_year_pct"), table = df_w$table,
    measure = sprintf("worst year of %s: the yearly pct with the largest absolute value (signed), in diff", df_w$row_id),
    unit = "percent of control", basis = meta$basis[match(df_w$row_id, meta$row_id)],
    source = sprintf("yearly rows of %s; year %s", df_w$row_id, df_w$wy),
    period = "all", control = NA_real_, candidate = NA_real_, diff = df_w$w, pct = NA_real_,
    noise = NA_real_, noise_diff = if (is.null(noise)) NA_real_ else df_w$nw)

  # cover by month
  cm <- function(arm) dplyr::rename(arm$aux$cover_month, v = "value")
  df_c <- dplyr::inner_join(dplyr::rename(cm(ctl), c = "v"), dplyr::rename(cm(cand), k = "v"), dplyr::join_by("col", "year", "month"))
  df_c <- if (is.null(noise)) dplyr::mutate(df_c, z = NA_real_) else
    dplyr::left_join(df_c, dplyr::rename(cm(noise), z = "v"), dplyr::join_by("col", "year", "month"))
  df_c <- dplyr::filter(df_c, .data$year %in% ctl$aux$use$wdycvr)
  df_cm <- dplyr::summarise(df_c, d = max(abs(100 * (.data$k - .data$c))), nd = max(abs(100 * (.data$z - .data$c))),
                            n = dplyr::n(), .by = "col")
  out$cover <- tibble::tibble(
    row_id = sprintf("T3.cover.%s.max_abs_month_diff", df_cm$col), table = "T3",
    measure = sprintf("largest absolute difference between the arms of the monthly mean %s (in diff)", df_cm$col),
    unit = "percentage points (fraction x 100)", basis = "state",
    source = sprintf("wdycvr.out, monthly means of the weekly rows, over %d months", df_cm$n),
    period = "all", control = NA_real_, candidate = NA_real_, diff = df_cm$d, pct = NA_real_,
    noise = NA_real_, noise_diff = if (is.null(noise)) NA_real_ else df_cm$nd)

  # herd months identical
  hm <- function(arm) arm$aux$herd_month[arm$aux$herd_month$year %in% ctl$aux$use$herdledger, c("herd", "year", "month", "n_end")]
  df_h <- dplyr::inner_join(dplyr::rename(hm(ctl), c = "n_end"), dplyr::rename(hm(cand), k = "n_end"), dplyr::join_by("herd", "year", "month"))
  df_h$z <- if (is.null(noise)) NA_real_ else
    dplyr::left_join(df_h, dplyr::rename(hm(noise), z = "n_end"), dplyr::join_by("herd", "year", "month"))$z
  df_hm <- dplyr::summarise(df_h, months = dplyr::n(), same = sum(.data$c == .data$k), nsame = sum(.data$c == .data$z), .by = "herd")
  hn <- ctl$aux$herds
  out$herd <- tibble::tibble(
    row_id = sprintf("T5.herd%02d.months_identical", df_hm$herd), table = "T5",
    measure = sprintf("%s: months with n_end exactly equal between the arms (candidate), out of the months compared (control); diff = minus the months that differ",
                      hn$herd_name[match(df_hm$herd, hn$herd)]),
    unit = "months", basis = "state", source = sprintf("herdledger.out (sv_read_herd_ledger), n_end; %d months", df_hm$months),
    period = "all", control = as.numeric(df_hm$months), candidate = as.numeric(df_hm$same),
    diff = as.numeric(df_hm$same - df_hm$months), pct = NA_real_,
    noise = if (is.null(noise)) NA_real_ else as.numeric(df_hm$nsame),
    noise_diff = if (is.null(noise)) NA_real_ else as.numeric(df_hm$nsame - df_hm$months))

  # herd: the largest monthly difference of n_end between the arms, and when
  ym <- function(y, m) sprintf("%d-%02d", y, m)
  df_hx <-
    df_h |>
    dplyr::summarise(d    = max(abs(.data$k - .data$c)),
                     when = ym(.data$year, .data$month)[which.max(abs(.data$k - .data$c))],
                     nd   = if (all(is.na(.data$z))) NA_real_ else max(abs(.data$z - .data$c)),
                     months = dplyr::n(), .by = "herd")
  out$herd_max <- tibble::tibble(
    row_id = sprintf("T5.herd%02d.n_max_abs_month_diff", df_hx$herd), table = "T5",
    measure = sprintf("%s: largest absolute difference of n_end between the arms over all months (in diff)",
                      hn$herd_name[match(df_hx$herd, hn$herd)]),
    unit = "animals", basis = "state",
    source = sprintf("herdledger.out (sv_read_herd_ledger), n_end; %s; %d months",
                     dplyr::if_else(df_hx$d > 0, sprintf("largest in %s", df_hx$when), "no month differs"), df_hx$months),
    period = "all", control = NA_real_, candidate = NA_real_, diff = df_hx$d, pct = NA_real_,
    noise = NA_real_, noise_diff = df_hx$nd)

  dplyr::bind_rows(out) |>
    dplyr::mutate(beyond_noise = abs(.data$diff) > abs(.data$noise_diff))
}

# The flag table of the herds: pinned, and condition at its ceiling.
# Ceiling: CONDINDX.F:16-22 bounds the body weight at bwst = bwmx +
# 0.1 (bwmx - bwmn), so cond <= 1.1; multirun1.out prints avgcond/12
# (Svland.f:1608), where avgcond adds cond at every print step (Svland.f:1079,
# inside the print block that also writes biom1.out, Svland.f:994-1463). The
# cap of HCd is then 1.1 x prints a year / 12 (4.4 with weekly prints).
.sv_pr_herd_flags <- function(ctl, cand) {
  hm  <- ctl$aux$herd_month
  cap <- 1.1 * ctl$aux$prints_per_year / 12
  yrs <- ctl$aux$use$multirun1
  at_cap <- function(arm) {
    arm$aux$hcd |>
      dplyr::filter(.data$year %in% yrs) |>
      dplyr::summarise(n = sum(abs(.data$hcd - cap) <= 0.005 + 1e-9), n_years = dplyr::n(), .by = "herd")
  }
  a_ctl <- at_cap(ctl)
  a_cnd <- at_cap(cand)
  ctl$aux$herds |>
    dplyr::left_join(dplyr::summarise(hm, pinned = all(.data$fixed), .by = "herd"), dplyr::join_by("herd")) |>
    dplyr::left_join(dplyr::select(a_ctl, "herd", years_at_cap_control = "n", "n_years"), dplyr::join_by("herd")) |>
    dplyr::left_join(dplyr::select(a_cnd, "herd", years_at_cap_candidate = "n"), dplyr::join_by("herd")) |>
    dplyr::mutate(condition_cap   = cap,
                  at_ceiling      = .data$years_at_cap_control >= .data$n_years / 2,
                  pair_cannot_see = dplyr::case_when(.data$pinned     ~ "pinned: numbers follow the population file",
                                                     .data$at_ceiling ~ "condition at its ceiling",
                                                     .default = "")) |>
    dplyr::select("herd", "herd_name", "pinned", "condition_cap", "years_at_cap_control",
                  "years_at_cap_candidate", "n_years", "at_ceiling", "pair_cannot_see")
}



# T8 predictions -----------------------------------------------------------

# the columns of a predictions file, in order, and the values allowed
.sv_pr_pred_cols <- c("row_id", "period", "measure", "resolution", "direction", "low", "high",
                      "scale", "noise_arm", "whose", "wrong_if")
.sv_pr_pred_allowed <- list(direction = c("up", "down", "none"), scale = c("diff", "pct"),
                            resolution = c("500", "100"))

# Read and check a predictions file: refused, naming the row, when a column
# is missing or a value is outside its allowed set.
.sv_pr_read_predictions <- function(file) {
  if (! file.exists(file)) stop("predictions file not found: ", file, call. = FALSE)
  df <- utils::read.csv(file, colClasses = "character", na.strings = character(),
                        check.names = FALSE, strip.white = TRUE)
  miss <- setdiff(.sv_pr_pred_cols, names(df))
  if (length(miss))
    stop("predictions file ", basename(file), " lacks column(s) ", paste(miss, collapse = ", "),
         "; it needs ", paste(.sv_pr_pred_cols, collapse = ", "), call. = FALSE)
  df <- tibble::as_tibble(df[, .sv_pr_pred_cols])
  # a blank period means first10
  df$period[! nzchar(df$period)] <- "first10"
  where <- function(i) sprintf("line %d (row_id '%s', period '%s')", i + 1L, df$row_id[i], df$period[i])
  for (k in names(.sv_pr_pred_allowed)) {
    bad <- which(! df[[k]] %in% .sv_pr_pred_allowed[[k]])
    if (length(bad))
      stop("predictions file ", basename(file), ", ", where(bad[1]), ": ", k, " '", df[[k]][bad[1]],
           "' is not one of ", paste(.sv_pr_pred_allowed[[k]], collapse = ", "), call. = FALSE)
  }
  bad <- which(! nzchar(df$row_id))
  if (length(bad)) stop("predictions file ", basename(file), ", ", where(bad[1]), ": row_id is blank", call. = FALSE)
  for (k in c("low", "high")) {
    v <- suppressWarnings(as.numeric(df[[k]]))
    bad <- which(is.na(v))
    if (length(bad))
      stop("predictions file ", basename(file), ", ", where(bad[1]), ": ", k, " '", df[[k]][bad[1]],
           "' is not a number", call. = FALSE)
    df[[k]] <- v
  }
  bad <- which(df$low > df$high)
  if (length(bad)) stop("predictions file ", basename(file), ", ", where(bad[1]), ": low is above high", call. = FALSE)
  df
}

# Score each prediction against the report's rows (`df`, tables 2 to 6) at
# the pair's resolution (`res`, from the staged decks; NA when unknown).
.sv_pr_score <- function(pred, df, res) {
  hit <- match(paste(pred$row_id, pred$period), paste(df$row_id, df$period))
  r   <- df[hit, , drop = FALSE]
  # the row's change and the noise arm's on the prediction's scale
  on_pct <- pred$scale == "pct"
  value  <- dplyr::if_else(on_pct, r$pct, r$diff)
  nd     <- dplyr::if_else(on_pct, dplyr::if_else(r$control == 0, NA_real_, 100 * r$noise_diff / abs(r$control)), r$noise_diff)
  dir_ok <- dplyr::case_when(pred$direction == "up"   ~ value > 0,
                             pred$direction == "down" ~ value < 0,
                             .default = pred$low <= value & value <= pred$high)
  in_rng <- pred$low <= value & value <= pred$high
  reason <- dplyr::case_when(
    is.na(hit)                       ~ "row_id and period not in tables 2 to 6",
    is.na(res)                       ~ "the pair's resolution is not known from the staged decks",
    pred$resolution != as.character(res) ~ sprintf("prediction for %s m, the pair runs at %s m", pred$resolution, res),
    is.na(value)                     ~ sprintf("the row's %s is NA", pred$scale),
    .default = "")
  verdict <- dplyr::case_when(nzchar(reason) ~ "not scored",
                              dir_ok & in_rng ~ "held",
                              dir_ok          ~ "failed in size",
                              .default = "failed in direction")
  dplyr::mutate(pred, value = value, noise_diff = nd, verdict = verdict, reason = reason)
}

# Rows of tables 2 to 6 that moved without a prediction: beyond the noise arm,
# or (without one) any diff other than 0.
.sv_pr_unpredicted <- function(df, pred, has_noise) {
  moved <- if (has_noise) df$beyond_noise %in% TRUE else ! is.na(df$diff) & df$diff != 0
  named <- if (is.null(pred)) character() else paste(pred$row_id, pred$period)
  df[moved & ! paste(df$row_id, df$period) %in% named, , drop = FALSE]
}



# The report ---------------------------------------------------------------

#' The fixed pair report: one control run against one candidate run
#'
#' Compares two run folders of the same model layout and writes a fixed set
#' of tables (one CSV each) and a short `SUMMARY.txt` to `out_dir`. The row
#' set depends only on the ledger layout and the deck's herds, so two pairs of
#' the same model give the same rows; no row is dropped because it is zero.
#'
#' * `T1_files.csv`: every file under both folders (recursive), its size and
#'   md5 in each, and whether it is identical, differs, differs in paths or
#'   times only, or is in one folder only. "Paths or times only" means every
#'   differing line is one of two kinds. (a) A time line: both lines match the
#'   same entry of a fixed list of lines the model writes with a wall-clock or
#'   elapsed time and nothing else that can differ: `run.log`'s
#'   "Elapsed Time (seconds)" line, and the six lines of `out/runtime.out`
#'   (or `native/runtime.out`) giving seconds total elapsed, minutes total,
#'   hours total, minutes per year, seconds per month and seconds per
#'   grid-cell per month. (b) A path line: the arm's own run location appears
#'   in it, and the two lines are equal once each arm's location is replaced
#'   (as a literal string, any case, either slash, ending at a separator,
#'   quote, space, comma or the line's end) and runs of spaces on such a line
#'   are collapsed (the model writes a path right-justified in a fixed field).
#'   An arm's own location is its run folder and the working folder its staged
#'   `svpaths.dat` records (`workpath`). Every other difference is content:
#'   another map, deck or executable folder, any other line of `run.log` or
#'   `runtime.out` ("months simulated" included), any number on a line that
#'   merely contains a time word. Files are compared byte for byte: a NUL
#'   byte, a carriage return or a final line feed in one file only is content,
#'   and rasters, images and other binary files differ by any byte.
#' * `T2_ledger_residuals.csv`: for the nitrogen, carbon and water ledgers,
#'   landscape row, per full year, the mean of the first ten full years
#'   (`first10`) and of all full years (`all`). For every table the years of
#'   a period mean are the full years that every arm holds in that row's own
#'   file (the ledgers, `multirun1.out`, `biom1.out`, `wdycvr.out`,
#'   `herdledger.out`, `diagrpt.out`), within the ledgers' full years; when an
#'   arm lacks a year another has, `SUMMARY.txt` and a warning name the file
#'   and the years. A row whose yearly values cover other years in one arm
#'   than another is averaged on the years every arm has for it, and the
#'   summary and a warning name it (a share row then has no period value). T2
#'   holds: `MODEL`, `UNB`, every unbooked
#'   item as its signed effect on `MODEL` (`ua` x the booked amount, as
#'   [sv_ledger_budget()] computes it), their sum `UNB_from_items` beside the
#'   printed `UNB`, the flow each is judged against (net mineralisation; the
#'   sum of the `G_*` growth items; rain plus snowfall), the shares of it (the
#'   ratio of the period means), the verdict of [sv_check_ledger()] on the whole ledger file and the
#'   count of ledger rows (step 1 on, in the period's full years) where each unbooked item is not zero.
#' * `T3_production_biomass_cover.csv`: production from the carbon ledger,
#'   `multirun1.out` and `biom1.out` (year end), plant carbon stocks, peak
#'   biomass, landscape cover, the worst year of each production row and the
#'   largest monthly cover difference.
#' * `T4_soil.csv`: mineral nitrogen and soil organic carbon at year end,
#'   nitrogen and water flows, mean soil water (all layers, `SOIL` =
#'   `SW1+SW2+SW3`, and each layer), streamflow per stream unit.
#' * `T5_herds.csv` and `T5_herd_flags.csv`: per herd, animals in December,
#'   removals, births, deaths (the `deaths_*` columns), kills by predators,
#'   newborns lost to burden, months identical between the arms, the largest
#'   monthly difference of animals between the arms, condition and density;
#'   offtake by plant group; and per herd whether it is pinned
#'   and whether its condition sits at the model's ceiling.
#' * `T6_fire_years.csv`: per fire year of the staged deck inside the run, the
#'   burned and unburned cells and their mean production in the fire year and
#'   the year after, and the area burned.
#' * `T7_noise.csv`: tables 2 to 6 stacked.
#' * `T8_predictions.csv`: the predictions file scored row by row (see the
#'   section below); no rows without one.
#' * `HEADLINE.csv`: the headline rows (see the section below) in the shared
#'   format, in the headline set's order; written every time.
#' * `T8_unpredicted.csv`: every headline row that no prediction names (by
#'   `row_id` and `period`) and that moved: `beyond_noise` is `TRUE`, or,
#'   without a noise arm, `diff` is not 0 (the threshold is then zero, and the
#'   summary says so).
#' * `T8_unpredicted_all.csv`: the same over every row of tables 2 to 6, for
#'   reference.
#'
#' Tables 2 to 6 share the columns `row_id, table, measure, unit, basis,
#' source, period, control, candidate, diff, pct, noise, noise_diff,
#' beyond_noise`, where `diff = candidate - control`, `pct = 100 * diff /
#' abs(control)`, `noise_diff = noise - control` and `beyond_noise =
#' abs(diff) > abs(noise_diff)`. Rows computed from both arms at once
#' (`*.worst_year_pct`, `*.max_abs_month_diff`, `*.months_identical`,
#' `*.n_max_abs_month_diff`) carry their statistic in `diff`, so a run
#' compared with itself gives 0 in every `diff`; see `measure`.
#'
#' Every output is read by position against the Fortran WRITE that produces
#' it, never by its header; the ledgers and the herd ledger with
#' [sv_read_ledger()] and [sv_read_herd_ledger()].
#'
#' @section Known limits:
#' T1 reads a NUL byte as the text `<NUL>`, so a NUL byte in one file and the
#' literal text `<NUL>` at the same place in the other read as equal (no model
#' output writes that text). A year of `wdycvr.out` counts as full only when
#' it holds as many weekly rows as the arm's fullest year, so a file with one
#' year holding a row more than the others has every other year treated as
#' missing: the report warns, and the cover rows' period means then rest on
#' that one year (no such file has been seen).
#'
#' @section Headline rows:
#' The headline set is fixed in the code (`.sv_pr_headline`): each row below
#' in the periods `first10` and `all` (rows that have only `all`, such as
#' `*.max_abs_month_diff` and the check counts, in that period), for every
#' herd of the control's deck where `herdNN` is written.
#'
#' * T2: `T2.<a>.MODEL`, `T2.<a>.MODEL.pct_flow`, `T2.<a>.UNB`,
#'   `T2.<a>.check_failures`, for `<a>` = `n`, `c`, `w`.
#' * T3: `T3.c.REP_ANPP_<g>`, `T3.c.G_<g>`, `T3.c.plant_stock_<g>` for `<g>` =
#'   `H`, `S`, `T`; `T3.multirun.hbanpp`, `shanpp`, `tranpp`; `T3.biom1.S2a`;
#'   `T3.cover.TreeCvr`, `ShrbCvr`, `UShbCvr` and their `.max_abs_month_diff`.
#' * T4: `T4.n.mineral_N`, `T4.c.SOM`, `T4.n.MIN_NET_L`, `T4.n.N_LCH3`,
#'   `T4.n.N_UPT`, `T4.w.SOIL_mean`, `T4.w.W_DRN_total`, `T4.w.W_TRAN`,
#'   `T4.w.streamflow.unit1`.
#' * T5: `T5.herdNN.n_dec`, `removals_mgmt`, `HCd`, `kills_predator`;
#'   `T5.offtake.hrbofftk`, `shofftk`, `trofftk`.
#'
#' The project stops a ticket on an unpredicted move beyond the noise arm, so
#' that list is kept to this set; a move elsewhere is listed in
#' `T8_unpredicted_all.csv` and does not count there. A prediction may still
#' name any row of tables 2 to 6.
#'
#' @section Predictions file:
#' A CSV with a header line and these columns (other columns are ignored; a
#' missing column refuses the file):
#'
#' * `row_id`: the `row_id` of one row of tables 2 to 6, e.g. `T2.n.MODEL`.
#' * `period`: that row's period: a year (`"1984"`), `first10` or `all`; blank
#'   means `first10`. `row_id` and `period` together name one row.
#' * `measure`: free text, what the row is.
#' * `resolution`: `500` or `100` (metres), the resolution the prediction was
#'   made for.
#' * `direction`: `up`, `down` or `none`.
#' * `low`, `high`: the range of the predicted change on `scale` (numbers,
#'   `low <= high`).
#' * `scale`: `diff` (candidate minus control, in the row's unit) or `pct`
#'   (percent of control, the row's `pct`).
#' * `noise_arm`: free text, the noise arm the row is judged against (for the
#'   record).
#' * `whose`: free text, who made the prediction (e.g. `orchestrator`, `lead`).
#' * `wrong_if`: free text, the result that would show the idea wrong.
#'
#' A file with a missing column, a blank `row_id`, a `direction`, `scale` or
#' `resolution` outside the values above, a `low` or `high` that is not a
#' number, or `low` above `high` is refused, and the error names its line and
#' row.
#'
#' Scoring: `T8_predictions.csv` holds the file's rows plus `value` (the row's
#' `diff` or `pct`, on `scale`), `noise_diff` (the noise arm's change on the
#' same scale), `verdict` and `reason`. The pair's resolution is read from the
#' staged decks of both arms (the `mapprm` variant that `mapprm.prm` is a byte
#' copy of, as [sv_posture()] reads it).
#'
#' * `not scored`, with the cause in `reason`: the `row_id` and `period` name
#'   no row of tables 2 to 6; the pair's resolution is not known or the arms
#'   differ; the prediction's `resolution` is not the pair's; or `value` is NA
#'   (e.g. `pct` where the control is 0).
#' * Otherwise the direction is right when `up`: `value > 0`; `down`:
#'   `value < 0`; `none`: `low <= value <= high`. Then `held` when the
#'   direction is right and `low <= value <= high`; `failed in size` when the
#'   direction is right and the value is outside the range; `failed in
#'   direction` otherwise. A `none` row has no size failure.
#'
#' An example:
#'
#' ```
#' row_id,period,measure,resolution,direction,low,high,scale,noise_arm,whose,wrong_if
#' T2.n.MODEL.pct_flow,first10,N residual share,500,down,-2,-0.5,diff,SEED33,lead,share rises
#' T3.multirun.hbanpp,all,herb ANPP,500,none,-1,1,pct,SEED33,orchestrator,moves over one percent
#' T5.herd01.n_dec,1990,bison in December,100,up,0,50,diff,SEED100,lead,herd falls
#' ```
#'
#' @param control,candidate Run folders: `out/` and `parm/` (a Phase C run)
#'   or `native/` and `config/parm/` (an archived [sv_run()] folder).
#' @param noise A run of the control's model under another seed, or `NULL`.
#' @param predictions Path to a predictions file (see the section
#'   "Predictions file"), or `NULL`.
#' @param out_dir Folder to write the tables to (created if needed).
#' @param label Free text written into the summary.
#' @return Invisibly, a named list of the tables (tibbles).
#' @export
sv_pair_report <- function(control, candidate, noise = NULL, predictions = NULL, out_dir, label = NULL) {
  t0 <- proc.time()[["elapsed"]]
  # read the predictions first, so a malformed file stops before the long reads
  pred <- if (is.null(predictions)) NULL else .sv_pr_read_predictions(predictions)
  l_ctl  <- .sv_pr_layout(control, "control")
  l_cand <- .sv_pr_layout(candidate, "candidate")
  l_nse  <- if (is.null(noise)) NULL else .sv_pr_layout(noise, "noise")
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  # read each arm
  ctl  <- .sv_pr_arm(l_ctl)
  cand <- .sv_pr_arm(l_cand)
  nse  <- if (is.null(l_nse)) NULL else .sv_pr_arm(l_nse)
  # a period mean must rest on the same years in every arm: for each file the
  # report reads, the years every arm holds in full. When an arm lacks a year
  # another has, every arm is read again on the shared years, and the summary
  # and a warning name the file and the years.
  arms   <- purrr::compact(list(control = ctl, candidate = cand, noise = nse))
  srcs   <- names(ctl$aux$src_years)
  common <- purrr::map(rlang::set_names(srcs), ~ sort(Reduce(intersect, purrr::map(arms, function(a) a$aux$src_years[[.x]]))))
  if (! length(common$ledger)) stop("the arms share no full year in their ledgers", call. = FALSE)
  file_of <- c(ledger = "ledger_n/c/w.out", multirun1 = "multirun1.out", biom1 = "biom1.out",
               wdycvr = "wdycvr.out", herdledger = "herdledger.out", diagrpt = "diagrpt.out")
  short <- unlist(purrr::map(srcs, function(s) {
    every <- sort(Reduce(union, purrr::map(arms, ~ .x$aux$src_years[[s]])))
    purrr::imap_chr(arms, function(a, nm) {
      miss <- setdiff(every, a$aux$src_years[[s]])
      if (length(miss)) sprintf("%s: the %s lacks %s", file_of[[s]], nm, paste(miss, collapse = ", ")) else NA_character_
    })
  }))
  short <- unname(short[! is.na(short)])
  if (length(short)) {
    warning("the arms' full years differ (", paste(short, collapse = "; "),
            "): period means use only the years every arm has", call. = FALSE)
    ctl  <- .sv_pr_arm(l_ctl, use = common)
    cand <- .sv_pr_arm(l_cand, use = common)
    nse  <- if (is.null(l_nse)) NULL else .sv_pr_arm(l_nse, use = common)
  }
  ctl$aux$year_mismatch <- short

  # T6 on the control's cell groups
  fc <- .sv_pr_fire_cells(ctl)
  t6 <- purrr::map(list(ctl = ctl, cand = cand, nse = nse), ~ if (is.null(.x)) NULL else .sv_pr_t6_arm(.x, fc))

  meta <- dplyr::bind_rows(ctl$meta, t6$ctl$meta)
  meta <- meta[! duplicated(meta$row_id), , drop = FALSE]
  v <- function(arm, t) if (is.null(arm)) NULL else dplyr::bind_rows(arm$vals, t$vals)
  df <- .sv_pr_join(meta, v(ctl, t6$ctl), v(cand, t6$cand), v(nse, t6$nse))
  al <- .sv_pr_align_rows(df)
  df <- al$df
  ctl$aux$row_gaps <- al$rows
  if (length(al$rows))
    warning("the arms' years differ on ", length(al$rows), " row(s) (", paste(utils::head(al$rows, 5L), collapse = ", "),
            if (length(al$rows) > 5L) ", ..." else "", "): their period means use the years every arm has", call. = FALSE)
  df <- dplyr::bind_rows(df, .sv_pr_pair_rows(df, meta, ctl, cand, nse))
  df <- df[, .sv_pr_cols]
  # fixed order: table, then the meta order, then period
  ord_id <- c(meta$row_id, setdiff(unique(df$row_id), meta$row_id))
  df <- df[order(df$table, match(df$row_id, ord_id), suppressWarnings(as.integer(df$period)), df$period), , drop = FALSE]

  tabs <- list()
  tabs$T1 <- .sv_pr_t1(l_ctl$run, l_cand$run)
  for (t in c("T2", "T3", "T4", "T5", "T6")) tabs[[t]] <- df[df$table == t, , drop = FALSE]
  tabs$T5f <- .sv_pr_herd_flags(ctl, cand)
  tabs$T7 <- df
  # T8: the pair's resolution from the staged decks (both arms must agree)
  res <- c(.sv_posture_resolution(l_ctl$parm), .sv_posture_resolution(l_cand$parm))
  res <- if (anyNA(res) || res[1] != res[2]) NA_integer_ else res[1]
  pred_empty <- tibble::tibble(row_id = character(), period = character(), measure = character(),
                               resolution = character(), direction = character(), low = numeric(),
                               high = numeric(), scale = character(), noise_arm = character(),
                               whose = character(), wrong_if = character())
  tabs$T8  <- .sv_pr_score(if (is.null(pred)) pred_empty else pred, df, res)
  # the headline set (.sv_pr_headline): HEADLINE.csv, and the unpredicted
  # rows over it; T8_unpredicted_all.csv lists them over every row
  tabs$HEADLINE <- .sv_pr_headline_rows(df, ctl$aux$herds$herd)
  tabs$T8u  <- .sv_pr_unpredicted(tabs$HEADLINE, pred, ! is.null(nse))
  tabs$T8ua <- .sv_pr_unpredicted(df, pred, ! is.null(nse))
  for (k in names(tabs)) .sv_pr_write(tabs[[k]], out_dir, k)

  # summary
  wall <- proc.time()[["elapsed"]] - t0
  writeLines(.sv_pr_summary(tabs, df, list(ctl = l_ctl, cand = l_cand, nse = l_nse), ctl, fc, label, wall,
                            res = res, has_pred = ! is.null(pred)),
             file.path(out_dir, "SUMMARY.txt"))
  invisible(tabs)
}

# md5 of an output folder's listing (relative path, size and md5 per file)
.sv_pr_listing_md5 <- function(dir) {
  f <- .sv_pr_list_files(dir)
  tmp <- tempfile()
  on.exit(unlink(tmp))
  writeBin(charToRaw(paste(sprintf("%s %.0f %s", f$path, f$size, f$md5), collapse = "\n")), tmp)
  unname(tools::md5sum(tmp))
}

.sv_pr_summary <- function(tabs, df, lays, ctl, fc, label, wall, res = NA_integer_, has_pred = FALSE) {
  t1 <- tabs$T1
  fmt <- function(x) format(x, digits = 6)
  pr <- function(id, per) {
    r <- df[df$row_id == id & df$period == per, , drop = FALSE]
    if (! nrow(r)) return(sprintf("  %-26s %-7s (no row)", id, per))
    sprintf("  %-26s %-7s ctl %s  cand %s  diff %s  pct %s", id, per, fmt(r$control), fmt(r$candidate), fmt(r$diff), fmt(r$pct))
  }
  ptk <- t1$path[t1$kind == "differs in paths or times only"]
  hdr <- c(
    sprintf("SAVANNA pair report%s", if (is.null(label)) "" else paste0(": ", label)),
    sprintf("control   %s (out/ listing md5 %s)", lays$ctl$run, .sv_pr_listing_md5(lays$ctl$out)),
    sprintf("candidate %s (out/ listing md5 %s)", lays$cand$run, .sv_pr_listing_md5(lays$cand$out)),
    if (is.null(lays$nse)) "noise     none: no noise arm given" else
      sprintf("noise     %s (out/ listing md5 %s)", lays$nse$run, .sv_pr_listing_md5(lays$nse$out)),
    sprintf("T1: %d of %d files identical; %d differ in paths or times only (%s); %d differ; %d in one folder only",
            sum(t1$kind == "identical"), nrow(t1), length(ptk), paste(ptk, collapse = ", "),
            sum(t1$kind == "differs"), sum(grepl("^only", t1$kind))),
    "Ledger checks (comparisons / failures), control | candidate:")
  ck <- purrr::map_chr(c("n", "c", "w"), function(a) {
    r <- df[df$row_id %in% sprintf("T2.%s.check_%s", a, c("comparisons", "failures")), , drop = FALSE]
    sprintf("  %s: %s / %s | %s / %s", a, r$control[1], r$control[2], r$candidate[1], r$candidate[2])
  })
  heads <- c(unlist(purrr::map(c("first10", "all"), function(per) c(
    sprintf("Headline rows, %s:", per),
    purrr::map_chr(c("T2.n.MODEL", "T2.n.MODEL.pct_flow", "T2.c.MODEL", "T2.c.MODEL.pct_flow", "T2.w.MODEL",
                     "T2.w.MODEL.pct_flow", "T3.multirun.hbanpp", "T3.multirun.shanpp", "T3.multirun.tranpp"), ~ pr(.x, per))))))
  fl <- tabs$T5f
  herd_line <- sprintf("Herds: pinned %s; condition at its ceiling (cap %s) in the control: %s",
                       paste(fl$herd_name[fl$pinned], collapse = ", "), fmt(fl$condition_cap[1]),
                       if (any(fl$at_ceiling)) paste(fl$herd_name[fl$at_ceiling], collapse = ", ") else "none")
  nz <- if (is.null(lays$nse)) "no noise arm given" else
    sprintf("rows beyond the noise arm: %d of %d", sum(df$beyond_noise %in% TRUE), sum(! is.na(df$beyond_noise)))
  fire <- if (fc$ok) sprintf("T6: %d fire years in the run; cell numbering: %s", length(fc$groups), paste(fc$evidence, collapse = " | ")) else
    sprintf("T6: burned cells not identified (%s); only the fire years and the area burned are given. %s", fc$why, paste(fc$evidence, collapse = " | "))
  t8 <- tabs$T8
  n_v <- function(v) sum(t8$verdict == v)
  pred_line <- if (! has_pred) "Predictions: no predictions file given" else
    sprintf("Predictions (pair at %s m): %d rows: held %d, failed in size %d, failed in direction %d, not scored %d",
            if (is.na(res)) "unknown" else res, nrow(t8), n_v("held"), n_v("failed in size"),
            n_v("failed in direction"), n_v("not scored"))
  thr <- if (is.null(lays$nse)) "zero, no noise arm given: any diff other than 0" else "beyond the noise arm"
  u <- tabs$T8u
  unp_line <- c(
    sprintf("Unpredicted headline rows that moved (T8_unpredicted.csv): %d of %d headline rows (threshold: %s)%s",
            nrow(u), nrow(tabs$HEADLINE), thr,
            if (nrow(u)) paste0(": ", paste(sprintf("%s [%s]", u$row_id, u$period), collapse = ", ")) else ""),
    sprintf("Unpredicted rows that moved, all of tables 2 to 6 (T8_unpredicted_all.csv, for reference): %d of %d",
            nrow(tabs$T8ua), nrow(df)))
  # the map folder T6 read, and the candidate's when its deck names another
  gis_of <- function(l) gsub("\\\\", "/", .sv_pr_nml(file.path(l$parm, "svpaths.dat"), "gispath"))
  g_ctl  <- gis_of(lays$ctl)
  g_cand <- gis_of(lays$cand)
  map_line <- sprintf("T6 map folder: %s (the control's deck, gispath in svpaths.dat)%s", g_ctl,
                      if (! identical(tolower(sub("/$", "", g_ctl)), tolower(sub("/$", "", g_cand))))
                        sprintf("; the candidate's staged deck names another map folder, %s: T6 uses the control's burned cells for both arms", g_cand) else "")
  # a year inside the run that is not full, and rows whose yearly values do
  # not cover every full year: their period means rest on fewer years
  yrs <- ctl$aux$years
  has_mean <- unique(df$row_id[df$period == "first10"])
  short <- purrr::keep(has_mean, ~ ! all(as.character(yrs) %in% df$period[df$row_id == .x]))
  gap_line <- sprintf("Full years: %d (%d-%d)%s%s%s%s", length(yrs), min(yrs), max(yrs),
                      if (length(ctl$aux$year_gaps)) sprintf("; WARNING: year(s) %s inside the run are not full and are left out of first10 and all",
                                                             paste(ctl$aux$year_gaps, collapse = ", ")) else "; no year inside the run is missing",
                      if (length(short)) sprintf("; WARNING: %d row(s) lack a full year, so their period means use fewer years: %s",
                                                 length(short), paste(utils::head(short, 10L), collapse = ", ")) else "",
                      if (length(ctl$aux$year_mismatch)) sprintf("; WARNING: the arms' full years differ (%s): period means use only the years every arm has",
                                                                 paste(ctl$aux$year_mismatch, collapse = "; ")) else "",
                      if (length(ctl$aux$row_gaps)) sprintf("; WARNING: the arms' years differ on %d row(s) (%s): their period means use the years every arm has",
                                                            length(ctl$aux$row_gaps), paste(utils::head(ctl$aux$row_gaps, 10L), collapse = ", ")) else "")
  c(hdr, ck, gap_line, heads, herd_line, fire, map_line, sprintf("Noise: %s", nz), pred_line, unp_line,
    sprintf("Rows: T2 %d, T3 %d, T4 %d, T5 %d, T6 %d", nrow(tabs$T2), nrow(tabs$T3), nrow(tabs$T4), nrow(tabs$T5), nrow(tabs$T6)),
    sprintf("Wall time of the report: %.1f s", wall))
}
