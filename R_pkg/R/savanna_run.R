# =============================================================================
# savanna_run.R  --  harvest a finished SAVANNA run into a self-contained,
# reproducible run folder with a provenance manifest.
#
# Part of the Phase 3 output post-processor. After the model finishes (writing to
# its `outpath`), this packages everything needed to understand and reproduce
# that run into runs/<run_id>/ :
#
#   runs/<run_id>/
#     native/            copied native model outputs (.out, .img/.hdr, .bin)
#     config/parm/       snapshot of the FULL parameter deck (set-integrity:
#                        a run is only meaningful as its complete co-tuned set)
#     config/svpaths.dat snapshot of the path config
#     tidy/              derived tidy long CSVs (savanna_io.R)
#     geotiff/           derived per-variable GeoTIFFs (savanna_spatial.R)
#     MANIFEST.dcf       provenance (scenario, seed, horizon, git commit, ...)
#     file_inventory.csv every archived file with size + md5
#     gis_inventory.csv  every file in the run's map folder (gis_dir) with size +
#                        md5; MANIFEST.dcf carries its one-field summary, GisHash
#                        (identifies the whole folder, not the maps a run opened)
#
# Base R only (the GeoTIFF step uses terra if present). DCF is human-readable
# and machine-readable in base R via read.dcf().
# =============================================================================

# (In the package, the savanna_io.R / savanna_spatial.R helpers are part of the
# same namespace -- no source() needed; collation is handled by the loader.)


# ---- provenance helpers -----------------------------------------------------

# Git info for the model/source tree. Returns all-NA fields when `repo` is not a
# git work tree (e.g. a relocated bundle, or the GUI's working directory) or git
# is unavailable -- quietly. (system2(stdout=TRUE) raises a *warning* on a non-zero
# exit such as git's 128 "not a repository"; we suppress and catch it so it never
# leaks to the console: provenance is optional, a run is unaffected.)
#
# `repo` is any folder inside the work tree: git -C finds the tree from there, so
# the deck's own folder (`parm_dir`) names the model repository wherever R runs.
# A-3: each git call reports whether it succeeded. A failed `git status` gives
# dirty = NA (unknown), never FALSE (clean): an empty listing and a failed call
# both used to read as "no changes".
#
# W-13: a folder a deck was copied into (an arm's own root, say under runs/) lies in
# no work tree, or in another one than the deck came from. savanna_mark_source()
# writes beside the copied deck which commit it is; that mark, in `repo` or in the
# folder above it, is the answer here. A mark in the top folder of a work tree (it
# holds .git) is a mistake and is never believed over Git; an unreadable one means
# that the commit is unknown.
savanna_git_info <- function(repo = ".") {
  na <- list(commit = NA_character_, short = NA_character_,
             branch = NA_character_, dirty = NA)
  is_tree <- function(d) file.exists(file.path(d, ".git"))
  dirs <- if (is_tree(repo)) character() else
    c(repo, dirname(normalizePath(repo, winslash = "/", mustWork = FALSE)))
  mark <- file.path(dirs, .savanna_source_mark)[!vapply(dirs, is_tree, logical(1))]
  mark <- mark[file.exists(mark)]
  if (length(mark)) {
    m <- tryCatch(read.dcf(mark[1], fields = c("Commit", "Short", "Branch", "Dirty")),
                  error = function(e) NULL)
    if (is.null(m) || !nrow(m)) return(na)
    m <- m[1, ]
    m[m %in% "NA"] <- NA_character_
    return(list(commit = m[["Commit"]], short = m[["Short"]], branch = m[["Branch"]],
                dirty = as.logical(m[["Dirty"]])))
  }
  run_git <- function(args) {
    out <- tryCatch(
      suppressWarnings(system2("git", c("-C", repo, args),
                               stdout = TRUE, stderr = FALSE)),
      error = function(e) structure(character(), status = -1L))
    # system2() sets a `status` attribute only on a non-zero exit
    list(ok = is.null(attr(out, "status")), out = as.character(out))
  }
  inside <- run_git(c("rev-parse", "--is-inside-work-tree"))
  if (!inside$ok || !length(inside$out) || !identical(trimws(inside$out[1]), "true"))
    return(na)
  g <- function(a) {
    v <- run_git(a)
    if (!v$ok || !length(v$out)) NA_character_ else trimws(paste(v$out, collapse = " "))
  }
  status <- run_git(c("status", "--porcelain"))
  list(commit = g(c("rev-parse", "HEAD")),
       short  = g(c("rev-parse", "--short", "HEAD")),
       branch = g(c("rev-parse", "--abbrev-ref", "HEAD")),
       dirty  = if (status$ok) length(status$out) > 0L else NA)
}

# W-13: write into `root`, a folder that a deck (parm/) was copied into, the commit and
# the state of the tree it was copied `from`. Call it when the root is made: the mark
# says nothing of what is changed in the root afterwards (an arm's DeckMd5 does).
.savanna_source_mark <- "SOURCE_COMMIT.dcf"
savanna_mark_source <- function(root, from) {
  if (file.exists(file.path(root, ".git")))
    stop("'", root, "' is a work tree of Git, not a folder a deck was copied into: not marked", call. = FALSE)
  g <- savanna_git_info(from)
  v <- c(Commit = g$commit, Short = g$short, Branch = g$branch, Dirty = as.character(g$dirty),
         CopiedFrom = normalizePath(from, winslash = "/", mustWork = FALSE))
  v[is.na(v)] <- "NA"                     # write.dcf() leaves an NA field out
  write.dcf(as.data.frame(as.list(v), stringsAsFactors = FALSE), file.path(root, .savanna_source_mark))
  invisible(g)
}

# A-3: the map folder a run was given. Lists every file under `gis_dir`
# (relative name, bytes, md5), sorted by name, leaving out operating-system
# litter (desktop.ini, Thumbs.db). `GisHash` is the md5 of the sorted "name:md5"
# lines, each ended by "\n" and written as bytes (no CRLF translation). It
# identifies the CONTENTS OF THE WHOLE FOLDER, not the maps a run opened: two
# runs with equal GisHash were given identical map folders (a 500 m and a 100 m
# run on one folder carry the same hash). A missing, unreadable or empty folder
# warns and returns NA fields -- never a silent blank.
.savanna_os_litter <- c("desktop.ini", "thumbs.db")
.savanna_gis_inventory <- function(gis_dir) {
  na <- list(dir = if (is.null(gis_dir)) NA_character_ else as.character(gis_dir),
             files = NA_integer_, hash = NA_character_, table = NULL)
  if (is.null(gis_dir) || is.na(gis_dir) || ! dir.exists(gis_dir)) {
    warning("map provenance not recorded: gis_dir ",
            if (is.null(gis_dir)) "was not given" else
              sprintf("'%s' does not exist", gis_dir), call. = FALSE)
    return(na)
  }
  gis_dir <- normalizePath(gis_dir, winslash = "/", mustWork = TRUE)
  rel <- sort(list.files(gis_dir, recursive = TRUE, all.files = TRUE, no.. = TRUE))
  # operating-system litter is not a map: leave it out, so Explorer writing
  # desktop.ini or Thumbs.db into the folder cannot change GisHash
  rel <- rel[! tolower(basename(rel)) %in% .savanna_os_litter]
  if (! length(rel)) {
    warning(sprintf("map provenance not recorded: gis_dir '%s' is empty", gis_dir),
            call. = FALSE)
    na$dir <- gis_dir
    return(na)
  }
  fs  <- file.path(gis_dir, rel)
  inv <- data.frame(file  = rel,
                    bytes = file.size(fs),
                    md5   = unname(tools::md5sum(fs)),
                    stringsAsFactors = FALSE)
  list(dir = gis_dir, files = nrow(inv), hash = .savanna_lines_md5(
         paste0(inv$file, ":", inv$md5)), table = inv)
}

# md5 of character lines, each ended by "\n", hashed as raw bytes
.savanna_lines_md5 <- function(lines) {
  tmp <- tempfile("svhash")
  on.exit(unlink(tmp), add = TRUE)
  writeBin(charToRaw(paste0(paste0(lines, "\n"), collapse = "")), tmp)
  unname(tools::md5sum(tmp))
}

# A-3: the gis folder a hand-launched deck reads -- `gispath` in the deck's own
# svpaths.dat. The model runs from its parameter folder, so a relative gispath
# is resolved against `parm_dir`. NULL when there is no svpaths.dat or gispath.
.savanna_deck_gis_dir <- function(parm_dir) {
  if (is.null(parm_dir)) return(NULL)
  f <- file.path(parm_dir, "svpaths.dat")
  if (! file.exists(f)) return(NULL)
  ln <- grep("^\\s*gispath\\s*=", readLines(f, warn = FALSE), value = TRUE,
             ignore.case = TRUE)
  if (! length(ln)) return(NULL)
  p <- trimws(sub("^[^']*'([^']*)'.*$", "\\1", ln[1]))
  # drop the trailing separator the model needs; file tests on Windows reject it
  p <- sub("[/\\\\]+$", "", p)
  if (! nzchar(p)) return(NULL)
  absolute <- grepl("^([A-Za-z]:|[/\\\\])", p)
  if (absolute) p else file.path(parm_dir, p)
}

# Parse selected scalar fields from a simcon.prm namelist (key= value !comment).
savanna_read_simcon_meta <- function(simcon_path,
                                     keys = c("nystrt", "nmnths", "ndtmn", "mstrt",
                                              "iseed", "nspcon", "ispatial",
                                              "ifiref", "istatesv", "iprweek",
                                              "wthfile", "hpopfile")) {
  if (!file.exists(simcon_path)) return(stats::setNames(rep(NA, length(keys)), keys))
  ln <- readLines(simcon_path, warn = FALSE)
  getv <- function(k) {
    hit <- grep(paste0("^\\s*", k, "\\s*="), ln, ignore.case = TRUE, value = TRUE)
    if (!length(hit)) return(NA_character_)
    v <- sub("^[^=]*=\\s*", "", hit[1])      # drop 'key='
    v <- sub("\\s*!.*$", "", v)              # drop trailing !comment
    v <- trimws(sub("//.*$", "", v))         # drop // comment if any
    v <- gsub("^'|'$", "", trimws(v))        # unquote strings
    v
  }
  stats::setNames(vapply(keys, getv, character(1)), keys)
}


# ---- harvest ----------------------------------------------------------------

# Copy a set of files matching patterns from `src` into `dest` (created).
.savanna_copy <- function(src, dest, patterns) {
  dir.create(dest, showWarnings = FALSE, recursive = TRUE)
  files <- unlist(lapply(patterns, function(p)
    list.files(src, pattern = p, full.names = TRUE)))
  files <- files[!file.info(files)$isdir]
  if (length(files)) file.copy(files, dest, overwrite = TRUE)
  basename(files)
}

# Build a file inventory (relative path, kind, bytes, md5) for a harvested run.
.savanna_inventory <- function(run_dir) {
  fs <- list.files(run_dir, recursive = TRUE, full.names = TRUE)
  fs <- fs[!file.info(fs)$isdir]
  # full.names paths are "<run_dir>/<rel>" with a forward slash; strip the
  # prefix by position (no regex, so odd path chars can't break it).
  rel <- substring(fs, nchar(run_dir) + 2L)
  kind <- ifelse(grepl("^native/", rel), "native",
          ifelse(grepl("^config/", rel), "config",
          ifelse(grepl("^tidy/", rel), "tidy",
          ifelse(grepl("^geotiff/", rel), "geotiff", "meta"))))
  data.frame(file = rel, kind = kind,
             bytes = file.info(fs)$size,
             md5 = unname(tools::md5sum(fs)),
             stringsAsFactors = FALSE)
}

# Identify a warm-start INPUT folder by content: md5 + bytes + first 8 bytes
# (hex) of each staged `.bin` (StatesvHash, StatesvBytes, StatesvHead). The
# state is a positional binary of 4-byte records beside a text `.hdr`; it has
# been re-seated repeatedly, so a published number is only reproducible given
# the exact blob -- hash what the run actually opened (the staged copy), never
# a later dump. The hash identifies the file; it says nothing of its format,
# which .savanna_statesv_format() reads from the `.hdr` (StatesvFormat,
# StatesvStamp). Returns NA strings when nothing is staged (a cold run).
.savanna_statesv_id <- function(statesv_dir) {
  bins <- character()
  if (!is.null(statesv_dir) && dir.exists(statesv_dir))
    bins <- sort(list.files(statesv_dir, pattern = "\\.bin$", full.names = TRUE))
  if (!length(bins))
    return(list(hash = "NA", bytes = "NA", head = "NA"))
  list(hash  = paste(unname(tools::md5sum(bins)), collapse = ":"),
       bytes = paste(as.character(file.size(bins)), collapse = ":"),
       head  = paste(vapply(bins, function(b)
                 paste(as.character(readBin(b, "raw", n = 8L)), collapse = ""),
                 character(1), USE.NAMES = FALSE), collapse = ":"))
}

# C-13 (notes/218, M-255): the format and stamp of each staged state, read from
# the `.hdr` of the same base name as each `.bin` that .savanna_statesv_id()
# hashes (same files, same order, collapsed with ":" in the same way).
#   format "1"       : a state header of 8 lines of numbers, nothing after
#                      them but blank lines (no version, date or stamp)
#   format "2", "3"  : the first non-blank line after line 8 is
#                      `format_version 2` or `format_version 3` (as the
#                      model's own reader decides). Format 3 (C-13b) has every
#                      line format 2 has, plus three more `section` lines
#   a later number   : `format_version 4` and up gives "4" and up, with no
#                      stamp (the model refuses a version newer than it knows)
#   format "unknown" : anything else (no `.hdr`, fewer than 8 lines, lines 1
#                      to 8 not numbers, a line 9 that is not a version line)
#   "NA"             : nothing staged (a cold run)
# The stamp, for formats 2 and 3 only (else "NA"), the same for both, joins the header's stamp lines in
# one string with no spaces; a line that is missing or unreadable gives NA in
# its place:
#   state_end_of=1987-12;run_start=1983-01;months=60;iseed=6972;
#   checksum=<a>,<b>;written=<yyyymmdd>,<hhmmss>;made_by_istatesv=<n>;
#   input_state=<format>,<a>,<b>;vegmap=<base name>
# made_by_istatesv is the istatesv of the run that made the state; input_state
# is the format and checksum of the state that run restored (0,0,0 for none);
# vegmap is the base name on the `map vegmap` line of each subarea, joined with
# "," and with every character other than a letter, a digit, ".", "_" or "-"
# replaced by "_" (":" and ";" separate things in this field). A header written
# before those lines existed gives NA for the three.
# It reads the `.hdr` only: the binary is neither read nor checked here (the
# model checks a format-2 or format-3 pair on reading and stops on any fault). It never
# stops or warns, whatever the files hold.
.savanna_statesv_format <- function(statesv_dir) {
  bins <- character()
  if (!is.null(statesv_dir) && dir.exists(statesv_dir))
    bins <- sort(list.files(statesv_dir, pattern = "\\.bin$", full.names = TRUE))
  if (!length(bins))
    return(list(format = "NA", stamp = "NA"))
  # the format and stamp of one `.hdr`
  read_hdr <- function(hdr) {
    unknown <- list(format = "unknown", stamp = "NA")
    if (!file.exists(hdr) || dir.exists(hdr)) return(unknown)
    # a format-2 header has 36 lines at one subarea, format 3 has 39 (6 more
    # `map` lines for each further subarea); 200 is ample and bounds a stray big file
    ln <- readLines(hdr, n = 200L, warn = FALSE, skipNul = TRUE)
    if (length(ln) < 8L) return(unknown)
    # lines 1 to 8 of a state header: integers separated by blanks
    is_num <- grepl("^[[:space:]]*-?[0-9]+([[:space:]]+-?[0-9]+)*[[:space:]]*$",
                    ln[1:8], useBytes = TRUE)
    if (!all(is_num)) return(unknown)
    rest <- ln[-(1:8)]
    rest <- rest[grepl("[^[:space:]]", rest, useBytes = TRUE)]
    if (!length(rest)) return(list(format = "1", stamp = "NA"))
    # the first non-blank line after line 8 must give the version
    tok <- function(x) strsplit(trimws(x), "[[:space:]]+", useBytes = TRUE)[[1]]
    first <- tok(rest[1])
    if (length(first) < 2L || first[1] != "format_version" ||
        !grepl("^[0-9]+$", first[2], useBytes = TRUE))
      return(unknown)
    version <- as.integer(first[2])
    if (is.na(version) || version < 2L) return(unknown)
    if (version > 3L) return(list(format = as.character(version), stamp = "NA"))
    # formats 2 and 3 (same stamp lines): the values of a keyed line, NA when the line or a value is absent
    keys <- vapply(rest, function(x) tok(x)[1], character(1), USE.NAMES = FALSE)
    vals <- function(key, n) {
      i <- which(keys == key)
      if (length(i) != 1L) return(rep(NA_character_, n))
      v <- tok(rest[i])[1 + seq_len(n)]
      ifelse(grepl("^-?[0-9]+$", v, useBytes = TRUE), v, NA_character_)
    }
    ym <- function(v) {
      if (anyNA(v)) return("NA")
      sprintf("%s-%02d", v[1], as.integer(v[2]))
    }
    # no spaces: write.dcf() folds a long value at spaces, and read.dcf() would
    # give the stamp back with a line break inside it
    both <- function(v) if (anyNA(v)) "NA" else paste(v, collapse = ",")
    # the vegetation map of each subarea: `map vegmap <subarea> <flag> <a> <b>
    # <base name>`, the name being the rest of the line after six tokens
    vegmap <- function() {
      i <- which(keys == "map")
      i <- i[vapply(rest[i], function(x) identical(tok(x)[2], "vegmap"), logical(1),
                    USE.NAMES = FALSE)]
      if (!length(i)) return("NA")
      sub_no <- vapply(rest[i], function(x) as.integer(tok(x)[3]), integer(1),
                       USE.NAMES = FALSE)
      nm <- vapply(rest[i], function(x) {
        if (length(tok(x)) < 7L) return("NA")
        n <- sub("^([^[:space:]]+[[:space:]]+){6}", "", trimws(x), useBytes = TRUE)
        gsub("[^A-Za-z0-9._-]", "_", n, useBytes = TRUE)
      }, character(1), USE.NAMES = FALSE)
      paste(nm[order(sub_no, na.last = TRUE)], collapse = ",")
    }
    stamp <- paste0("state_end_of=",       ym(vals("state_end_of", 2)),
                    ";run_start=",         ym(vals("run_start", 2)),
                    ";months=",            both(vals("months_simulated", 1)),
                    ";iseed=",             both(vals("iseed", 1)),
                    ";checksum=",          both(vals("checksum", 2)),
                    ";written=",           both(vals("written", 2)),
                    ";made_by_istatesv=",  both(vals("made_by_istatesv", 1)),
                    ";input_state=",       both(vals("input_state", 3)),
                    ";vegmap=",            vegmap())
    list(format = as.character(version), stamp = stamp)
  }
  one <- lapply(bins, function(b)
    tryCatch(suppressWarnings(read_hdr(sub("\\.bin$", ".hdr", b))),
             error = function(e) list(format = "unknown", stamp = "NA")))
  list(format = paste(vapply(one, function(x) x$format, character(1)), collapse = ":"),
       stamp  = paste(vapply(one, function(x) x$stamp, character(1)), collapse = ":"))
}

# Harvest a finished run.
#   out_dir   : the model's output folder (its `outpath`) just produced
#   scenario  : scenario label (goes in the manifest and the tidy `scenario` col)
#   parm_dir  : the run's parameter folder (snapshotted; simcon read for seed/meta)
#   dest_root : parent for run folders (default "runs")
#   run_id    : run folder name (default "<scenario>_seed<seed>"; de-duplicated)
#   crs       : CRS for GeoTIFFs
#   gis_dir   : the run's map folder (inventoried + hashed into the manifest);
#               default: the gispath of parm_dir's svpaths.dat
#   repo      : any folder inside the model's git work tree (default: parm_dir,
#               else the working directory)
#   git       : the savanna_git_info() read when the run was staged (sv_run()
#               passes it), so that a commit made while the model ran is not
#               recorded as the run's (W-13); NULL asks `repo` now, which is
#               right only for a harvest of a run whose start nobody recorded
#   extra     : named list of additional manifest fields (e.g. the wrapper
#               version + exe identity + pinning posture from sv_run()).
#               The effective posture (Posture* fields, A-4) is read from
#               parm_dir itself.
# Returns the run directory path (invisibly).
savanna_harvest_run <- function(out_dir, scenario = "unnamed",
                                parm_dir = NULL, statesv_dir = NULL,
                                gis_dir = NULL,
                                dest_root = "runs",
                                run_id = NULL, crs = "EPSG:26912",
                                descale = FALSE, geotiff = TRUE,
                                repo = parm_dir %||% ".", git = NULL, verbose = TRUE,
                                extra = list()) {
  if (!dir.exists(out_dir)) stop("out_dir not found: ", out_dir)
  simcon <- if (!is.null(parm_dir)) file.path(parm_dir, "simcon.prm") else NULL
  seed <- if (!is.null(simcon) && file.exists(simcon))
            savanna_read_iseed(simcon) else NA_integer_

  if (is.null(run_id))
    run_id <- paste0(gsub("[^A-Za-z0-9._-]+", "_", scenario),
                     if (!is.na(seed)) paste0("_seed", seed) else "")
  run_dir <- file.path(dest_root, run_id)
  if (dir.exists(run_dir)) {                 # de-duplicate
    i <- 2L
    while (dir.exists(paste0(run_dir, "_", i))) i <- i + 1L
    run_dir <- paste0(run_dir, "_", i)
  }
  dir.create(run_dir, showWarnings = FALSE, recursive = TRUE)

  # 1. native outputs
  nat <- .savanna_copy(out_dir, file.path(run_dir, "native"),
                       c("\\.out$", "\\.img$", "\\.hdr$", "\\.bin$"))
  # 2. config snapshot (full parm deck + path file)
  cfg <- character()
  if (!is.null(parm_dir) && dir.exists(parm_dir)) {
    cfg <- .savanna_copy(parm_dir, file.path(run_dir, "config", "parm"),
                         c("\\.prm$", "\\.dat$", "\\.txt$", "\\.PRM$"))
    # A-3 review: the path file the model read is the one in its own parameter
    # folder. A recursive search under dirname(parm_dir) took the first match,
    # which from the repo root is bin/svpaths.dat (still absolute paths).
    sv <- file.path(parm_dir, "svpaths.dat")
    if (file.exists(sv)) file.copy(sv, file.path(run_dir, "config"), overwrite = TRUE)
  }
  # 2b. spin-up state snapshot (the restore input the run used)
  state <- character()
  if (!is.null(statesv_dir) && dir.exists(statesv_dir))
    state <- .savanna_copy(statesv_dir, file.path(run_dir, "config", "statesv"),
                           c("\\.bin$", "\\.hdr$"))
  # CI-4 (v7 W0 0.17): content-identify the warm-start INPUT (the staged copy,
  # not a later dump) so warm-state provenance travels with every manifest.
  sid <- .savanna_statesv_id(statesv_dir)
  # C-13: and the format and stamp its header states (read, not checked)
  sfm <- .savanna_statesv_format(statesv_dir)

  # 3. derived: tidy + (optional) geotiff (read from the archived native copy)
  native_dir <- file.path(run_dir, "native")
  consume_path <- if (!is.null(parm_dir)) file.path(parm_dir, "consume.prm") else NULL
  savanna_run_to_tidy(native_dir, scenario = scenario, seed = seed,
                      out_dir = file.path(run_dir, "tidy"),
                      consume_path = consume_path, verbose = verbose)
  if (geotiff && requireNamespace("terra", quietly = TRUE)) {
    savanna_images_to_geotiff(native_dir, out_dir = file.path(run_dir, "geotiff"),
                              crs = crs, descale = descale, verbose = verbose)
  } else if (geotiff && verbose) {
    message("note: 'terra' not installed - GeoTIFF step skipped")
  }

  # 4. manifest
  meta <- savanna_read_simcon_meta(if (!is.null(simcon)) simcon else "")
  git  <- git %||% savanna_git_info(repo)
  # A-3: the maps, inventoried in their own file beside file_inventory.csv
  gis  <- .savanna_gis_inventory(gis_dir %||% .savanna_deck_gis_dir(parm_dir))
  if (! is.null(gis$table))
    utils::write.csv(gis$table, file.path(run_dir, "gis_inventory.csv"), row.names = FALSE)
  inv  <- .savanna_inventory(run_dir)
  utils::write.csv(inv, file.path(run_dir, "file_inventory.csv"), row.names = FALSE)

  man <- c(
    Scenario = scenario, RunID = basename(run_dir),
    Seed = if (is.na(seed)) "NA" else as.character(seed),
    Created = format(Sys.time(), "%Y-%m-%d %H:%M:%S %z"),
    StartYear = meta[["nystrt"]], Months = meta[["nmnths"]],
    StartMonth = meta[["mstrt"]], StepsPerMonth = meta[["ndtmn"]],
    WeeklyOut = meta[["iprweek"]],
    NHerds = meta[["nspcon"]], Spatial = meta[["ispatial"]],
    Fires = meta[["ifiref"]], Istatesv = meta[["istatesv"]],
    WeatherFile = meta[["wthfile"]], PopFile = meta[["hpopfile"]],
    ModelCommit = git$commit, ModelShort = git$short,
    ModelBranch = git$branch,
    ModelTreeDirty = if (is.na(git$dirty)) "NA" else tolower(as.character(git$dirty)),
    SourceOutDir = normalizePath(out_dir, winslash = "/", mustWork = FALSE),
    ParmDir = if (is.null(parm_dir)) "NA" else
                normalizePath(parm_dir, winslash = "/", mustWork = FALSE),
    CRS = crs,
    RVersion = paste(R.version$major, R.version$minor, sep = "."),
    TerraVersion = if (requireNamespace("terra", quietly = TRUE))
                     as.character(utils::packageVersion("terra")) else "absent",
    NativeFiles = as.character(length(nat)),
    ConfigFiles = as.character(length(cfg)),
    StateFiles = as.character(length(state)),
    StatesvHash = sid$hash, StatesvBytes = sid$bytes, StatesvHead = sid$head,
    StatesvFormat = sfm$format, StatesvStamp = sfm$stamp,
    GisDir = if (is.na(gis$dir)) "NA" else gis$dir,
    GisFiles = if (is.na(gis$files)) "NA" else as.character(gis$files),
    GisHash = if (is.na(gis$hash)) "NA" else gis$hash,
    TidyCSVs = as.character(sum(inv$kind == "tidy")),
    GeoTIFFs = as.character(sum(grepl("\\.tif$", inv$file)))
  )
  # A-4: the effective posture, read from the deck the model read (after every
  # sv_prepare_run() step), beside the config-side PinningPosture in `extra`
  man <- c(man, unlist(.sv_posture_manifest(parm_dir)), extra)
  # I-19 (notes/397): the known flaw a run with free elk falls under; a run with
  # elk held has no such field
  man <- c(man, KnownFlaws = .sv_elk_flaw(.sv_deck_ipopfix(parm_dir)))
  write.dcf(as.data.frame(as.list(man), stringsAsFactors = FALSE),
            file.path(run_dir, "MANIFEST.dcf"))

  if (verbose) {
    message(sprintf("\nHarvested run -> %s", run_dir))
    message(sprintf("  scenario=%s seed=%s | native=%d config=%d tidy=%d geotiff=%d",
                    scenario, man[["Seed"]], length(nat), length(cfg),
                    as.integer(man[["TidyCSVs"]]), as.integer(man[["GeoTIFFs"]])))
    message(sprintf("  model commit=%s dirty=%s", git$short, man[["ModelTreeDirty"]]))
  }
  invisible(run_dir)
}
