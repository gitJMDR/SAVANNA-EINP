# The grid of a run: which files belong to a resolution, and whether a staged
# deck, its maps and its start state are all of one grid (ticket I-15, notes/362).
#
# The deck ships each grid file once per resolution (mapprm100.prm,
# mapprm500.prm, ...) and the model reads the plain name (mapprm.prm). Copying
# only some of them, or starting from the state of the other grid, used to give
# a warning or nothing at all.



# The files of a resolution ------------------------------------------------

# staged name -> the shipped variant copied over it. The ONE list: run.R (the
# swap and the fence check) and arms.R read it.
.sv_grid_files <- function(resolution) {
  r <- as.integer(resolution)
  c("mapprm.prm"     = sprintf("mapprm%d.prm", r),
    "spacedat.prm"   = sprintf("spacedat%d.prm", r),
    "rangemaps.prm"  = sprintf("rangemaps_roads_%d.prm", r),
    "predranges.prm" = sprintf("predranges%d.prm", r))
}
.SV_RESOLUTIONS <- c(100L, 500L)



# Reading a grid -----------------------------------------------------------

# the lines of a deck file as the model reads them: comments off, and nothing
# after the "/" that ends a namelist (dead text may stand there, parm.R). A file
# without a namelist is read value by value, and there "/" ends each line's list.
.sv_live_lines <- function(path, group = NULL) {
  ln <- readLines(path, warn = FALSE)
  if (is.null(group)) {
    end <- vapply(ln, function(l) tryCatch(as.integer(.sv_group_end(l)), error = function(e) NA_integer_), integer(1), USE.NAMES = FALSE)
    ln  <- ifelse(is.na(end), ln, substr(ln, 1L, end - 1L))
  } else {
    end <- tryCatch(.sv_group_terminator(ln, group), error = function(e) NA_integer_)
    if (! is.na(end)) {
      ln <- ln[seq_len(end)]
      ln[end] <- substr(ln[end], 1L, attr(end, "col") - 1L)
    }
  }
  sub("!.*$", "", ln, useBytes = TRUE)
}

# the window spacedat.prm simulates: first and last row and column, counted from
# 0 at the top left, and the rows and columns that makes. The deck may count from
# 0 (irowcol = 1) or from 1 (irowcol = 2). NULL if it does not say, or counts
# from the bottom (any other irowcol), which is not read here.
.sv_window_grid <- function(path) {
  if (! file.exists(path)) return(NULL)
  ln  <- .sv_live_lines(path, "spacedat")
  val <- function(key) {
    m <- regmatches(ln, regexec(sprintf("^\\s*%s\\s*=\\s*([0-9]+)", key), ln, ignore.case = TRUE, useBytes = TRUE))
    m <- Filter(length, m)
    if (length(m)) as.integer(m[[length(m)]][2]) else NA_integer_
  }
  v <- vapply(c("nfrow", "nlrow", "nfcol", "nlcol"), val, integer(1))
  from <- val("irowcol")
  if (anyNA(v) || ! from %in% 1:2) return(NULL)
  v <- v - (from - 1L)
  c(v, rows = v[["nlrow"]] - v[["nfrow"]] + 1L, cols = v[["nlcol"]] - v[["nfcol"]] + 1L)
}

# rows and columns of an Idrisi map, from its .rdc, and its cell size in metres:
# `said` is what the file declares (most of ours say "unknown"), `cell` that or
# else the width over the columns. NULL if rows or columns are not given.
.sv_map_grid <- function(path) {
  rdc <- sub("\\.rst$", ".rdc", path, ignore.case = TRUE)
  if (! file.exists(rdc)) return(NULL)
  ln  <- readLines(rdc, warn = FALSE)
  val <- function(key) {
    hit <- grep(sprintf("^\\s*%s\\s*:", key), ln, ignore.case = TRUE, value = TRUE, useBytes = TRUE)
    if (length(hit)) suppressWarnings(as.numeric(trimws(sub("^[^:]*:", "", hit[1], useBytes = TRUE)))) else NA_real_
  }
  rows <- val("rows"); cols <- val("columns"); said <- val("resolution")
  if (is.na(rows) || is.na(cols)) return(NULL)
  if (! is.na(said) && said <= 0) said <- NA_real_
  c(rows = rows, cols = cols, said = said, cell = if (is.na(said)) (val("max\\. x") - val("min\\. x")) / cols else said)
}

# a saved state's grid, from lines 2 to 4 of its .hdr: rows and columns of the
# maps, then the window it was saved for, turned to our count (the model counts
# rows from 1 at the bottom, Mapdata.f). NULL if unreadable
.sv_state_grid <- function(hdr) {
  if (! file.exists(hdr)) return(NULL)
  two <- function(l) { v <- suppressWarnings(as.integer(strsplit(trimws(l), "\\s+")[[1]])); if (length(v) == 2L) v else c(NA_integer_, NA_integer_) }
  ln  <- readLines(hdr, n = 4L, warn = FALSE)
  v   <- vapply(ln[2:4], function(l) if (is.na(l)) c(NA_integer_, NA_integer_) else two(l), integer(2), USE.NAMES = FALSE)
  if (anyNA(v[, 1])) return(NULL)
  c(rows = v[1, 1], cols = v[2, 1], nfrow = v[1, 1] - v[2, 2], nlrow = v[1, 1] - v[1, 2], nfcol = v[1, 3] - 1L, nlcol = v[2, 3] - 1L)
}

# the header of the state a staged run will start from, or NULL if it reads none:
# istatesv 2, 3 and 5 read one, 4 takes its answer from statesv.prm (Mainprog.f).
# Read from the staged files, so that a changed istatesv or path counts.
.sv_state_read <- function(parm_dir) {
  if (! isTRUE(.sv_state_mode(parm_dir) %in% c(2L, 3L, 5L))) return(NULL)
  sc <- sv_read_parm(file.path(parm_dir, "simcon.prm"))
  file.path(.sv_deck_path(parm_dir, sv_get_parm(sc, "statesvpath") %||% ""), "statesvout.hdr")
}

# the istatesv a staged run works with; NULL without a simcon.prm
.sv_state_mode <- function(parm_dir) {
  sc <- tryCatch(sv_read_parm(file.path(parm_dir, "simcon.prm")), error = function(e) NULL)
  if (is.null(sc)) return(NULL)
  ist <- as.integer(sv_get_parm(sc, "istatesv") %||% 0L)[1]
  mid <- file.path(parm_dir, "statesv.prm")
  if (isTRUE(ist == 4L) && file.exists(mid))
    ist <- suppressWarnings(as.integer(sub("^\\s*([0-9]+).*$", "\\1", readLines(mid, n = 1L, warn = FALSE), useBytes = TRUE)))
  ist
}

# a path as the staged deck gives it: relative ones start at the deck's folder,
# where the model runs
.sv_deck_path <- function(parm_dir, path) {
  path <- sub("(.)/+$", "\\1", gsub("\\", "/", path, fixed = TRUE))
  if (grepl("^([A-Za-z]:|/)", path)) path else file.path(parm_dir, path)
}

# the maps a deck file names, among the lines the model reads
.sv_maps_named <- function(path) {
  if (! file.exists(path)) return(character())
  group <- regmatches(basename(path), regexpr("^(mapprm|rangemaps)", basename(path), ignore.case = TRUE))
  ln <- .sv_live_lines(path, if (length(group)) tolower(group))
  unique(unlist(regmatches(ln, gregexpr("[A-Za-z0-9_.-]+\\.rst", ln, ignore.case = TRUE, useBytes = TRUE))))
}

# Which resolution's window file spacedat.prm is: its four numbers are those of
# exactly one variant in the folder. NA if none (or both). The counts alone will
# not do: a 45 by 23 block of the 100 m grid has the size of the 500 m grid.
.sv_window_twin <- function(parm_dir, win) {
  same <- vapply(.SV_RESOLUTIONS, function(r)
    identical(.sv_window_grid(file.path(parm_dir, .sv_grid_files(r)[["spacedat.prm"]])), win), logical(1))
  if (sum(same) == 1L) .SV_RESOLUTIONS[same] else NA_integer_
}

# The resolution of a staged deck, or NA: the one answer that the console, the
# manifest and the reports give. mapprm.prm is a byte copy of a variant; or (a
# fire schedule was edited, a map repointed) spacedat.prm is a variant's window;
# or the maps' own cell size, found through the deck's svpaths.dat.
.sv_deck_resolution <- function(parm_dir) {
  live <- file.path(parm_dir, "mapprm.prm")
  if (! file.exists(live)) return(NA_integer_)
  md5 <- unname(tools::md5sum(live))
  for (r in .SV_RESOLUTIONS) {
    v <- file.path(parm_dir, .sv_grid_files(r)[["mapprm.prm"]])
    if (file.exists(v) && identical(unname(tools::md5sum(v)), md5)) return(r)
  }
  win <- .sv_window_grid(file.path(parm_dir, "spacedat.prm"))
  if (! is.null(win) && ! is.na(twin <- .sv_window_twin(parm_dir, win))) return(twin)
  gis <- tryCatch(sv_get_parm(sv_read_parm(file.path(parm_dir, "svpaths.dat")), "gispath"), error = function(e) NULL)
  if (is.null(gis)) return(NA_integer_)
  for (m in .sv_maps_named(live)) {
    g <- .sv_map_grid(file.path(.sv_deck_path(parm_dir, gis), m))
    if (! is.null(g) && ! is.na(g[["cell"]])) return(as.integer(round(g[["cell"]])))
  }
  NA_integer_
}



# The check ----------------------------------------------------------------

# Stops when the staged deck, its maps and its start state are not of one grid,
# or not of the resolution asked for. Returns the resolution, the window if it is
# smaller than the maps (else NULL), and `unchecked`: what could not be read,
# which is never taken as good.
.sv_check_grid <- function(parm_dir, gis_dir, resolution = NULL) {
  txt <- function(g) sprintf("%d rows by %d columns", as.integer(g[["rows"]]), as.integer(g[["cols"]]))
  bad <- character(); todo <- character(); unchecked <- character(); part <- NULL
  add <- function(what, do) { bad <<- c(bad, what); todo <<- unique(c(todo, do)) }
  # what to do about the grid files depends on whether they were set together
  do_set <- if (is.null(resolution))
    paste0("give sv_config() resolution = 100 or resolution = 500, so that all four grid files (", paste(names(.sv_grid_files(100L)), collapse = ", "), ") are set together")
  else sprintf("the four grid files were set together for %g m, so the wrong map or window came from the shipped %g m files themselves, or from `params`, `writers` or an arm: correct the file named above", resolution, resolution)
  do_mask  <- "name masks of this run's grid in blockout.prm (the deck has northmask_100.rst and southmask_100.rst, and the same two for 500), or leave iblockout at 0"
  do_state <- "start from a state saved on this grid and window (`statesv_dir` or `spinup_from`), or make one with sv_spinup()"

  # every map the grid files name; the predators' and the block masks only when
  # the model reads those files. The maps' folder is the staged deck's own answer
  flag  <- function(key) tryCatch(as.integer(sv_get_parm(sv_read_parm(file.path(parm_dir, "simcon.prm")), key))[1], error = function(e) NA_integer_)
  files <- names(.sv_grid_files(100L))
  if (isTRUE(flag("ipredmodl") == 0L)) files <- setdiff(files, "predranges.prm")
  if (isTRUE(flag("iblockout") == 1L)) files <- c(files, "blockout.prm")
  gone  <- files[! file.exists(file.path(parm_dir, files))]
  if (length(gone)) unchecked <- c(unchecked, paste(gone, "(missing)"))
  gis   <- tryCatch(sv_get_parm(sv_read_parm(file.path(parm_dir, "svpaths.dat")), "gispath"), error = function(e) NULL)
  if (! is.null(gis) && dir.exists(.sv_deck_path(parm_dir, gis))) gis_dir <- .sv_deck_path(parm_dir, gis)
  maps <- do.call(rbind, lapply(files, function(f) {
    m <- .sv_maps_named(file.path(parm_dir, f))
    if (length(m)) data.frame(file = f, map = m) else NULL
  }))
  grids <- if (is.null(maps)) list() else lapply(file.path(gis_dir, maps$map), .sv_map_grid)
  ok    <- ! vapply(grids, is.null, logical(1))
  if (! any(ok)) unchecked <- c(unchecked, "the maps") else if (! all(ok))
    unchecked <- c(unchecked, sprintf("%d of %d maps (%s)", sum(! ok), length(ok), paste(utils::head(maps$map[! ok], 3), collapse = ", ")))
  grid <- NULL
  if (any(ok)) {
    maps <- maps[ok, ]
    grid <- as.data.frame(do.call(rbind, grids[ok]))
    # as the model judges them (Mapread.f): rows and columns, and the cell size
    # to 0.1 % where a map declares one
    size <- paste(grid$rows, "rows by", grid$cols, "columns")
    said <- grid$said[! is.na(grid$said)]
    rest <- maps$file != "blockout.prm"
    if (length(unique(size)) > 1L)
      add(sprintf("the maps are of different grids: %s",
                            paste(vapply(unique(size), function(k) sprintf("%s in %s (for example %s)", k,
                              paste(unique(maps$file[size == k]), collapse = " and "), maps$map[size == k][1]), character(1)), collapse = "; ")),
          if (length(unique(size[rest])) == 1L) do_mask else do_set)
    else if (length(said) && max(said) - min(said) > 1e-3 * min(said))
      add(sprintf("the maps declare different cell sizes, from %g to %g m", min(said), max(said)), do_set)
    cell <- grid$cell[! is.na(grid$cell)]
    if (! is.null(resolution) && length(cell) && any(abs(cell - resolution) > 0.01 * resolution)) {
      k <- which(! is.na(grid$cell) & abs(grid$cell - resolution) > 0.01 * resolution)[1]
      add(sprintf("resolution = %g was asked for, but %s, named in %s, has %g m cells", resolution, maps$map[k], maps$file[k], grid$cell[k]),
          if (maps$file[k] == "blockout.prm") do_mask else do_set)
    }
    grid <- if (length(unique(size)) == 1L) grid[1, ] else NULL
  }

  # The simulated window. One smaller than the maps is allowed, and said; one
  # that is the whole-grid window of the other resolution is a half-swapped deck.
  win <- .sv_window_grid(file.path(parm_dir, "spacedat.prm"))
  if (is.null(win)) unchecked <- c(unchecked, "spacedat.prm") else if (! is.null(grid)) {
    if (win[["nlrow"]] >= grid$rows || win[["nlcol"]] >= grid$cols)
      add(sprintf("spacedat.prm simulates up to row %d and column %d (counted from 0), but the maps hold only %s",
                  win[["nlrow"]], win[["nlcol"]], txt(grid)), do_set)
    else if (win[["rows"]] != grid$rows || win[["cols"]] != grid$cols) {
      twin <- .sv_window_twin(parm_dir, win)
      if (is.na(twin)) part <- win
      else add(sprintf("spacedat.prm is the %d m file (%s), but the maps have %s", twin, txt(win), txt(grid)), do_set)
    }
  }

  # the start state: the model takes it only if its maps and its window are both
  # those of the run (Statesv.f, staterd)
  hdr <- .sv_state_read(parm_dir)
  if (! is.null(hdr)) {
    st  <- .sv_state_grid(hdr)
    at  <- c("nfrow", "nlrow", "nfcol", "nlcol")
    say <- function(w) sprintf("rows %d to %d and columns %d to %d", w[["nfrow"]], w[["nlrow"]], w[["nfcol"]], w[["nlcol"]])
    ref <- if (is.null(grid)) win else grid
    if (is.null(st) || is.null(ref)) unchecked <- c(unchecked, "the start state")
    else if (st[["rows"]] != ref[["rows"]] || st[["cols"]] != ref[["cols"]])
      add(sprintf("the start state was saved on another grid: %s, but this run has %s", txt(st), txt(ref)), do_state)
    else if (is.null(win) || anyNA(st[at])) unchecked <- c(unchecked, "the window of the start state")
    else if (any(st[at] != win[at]))
      add(sprintf("the start state was saved for %s (counted from 0), but spacedat.prm simulates %s", say(st), say(win)), do_state)
  }

  if (length(bad))
    stop("the run was not started, because its files are not all of one grid:\n",
         paste0("  - ", bad, collapse = "\n"), "\n  What to do:\n", paste0("  - ", todo, collapse = "\n"), call. = FALSE)
  list(resolution = .sv_deck_resolution(parm_dir), part = part, unchecked = unchecked)
}
