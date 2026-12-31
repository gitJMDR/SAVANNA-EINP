# =============================================================================
# read_count.R  --  does each parameter line hold as many values as the model reads?
#
# Most parameter files are read "list-directed" (`read(2,*)a,b,c`). When a line
# holds fewer values than the read asks for, the model says nothing:
#   * with a `/` after the last value, the read ends there and every value not
#     given keeps what it had (0, unless an earlier line set it);
#   * without a `/`, the read goes on into the next line, and all that follows
#     is read from the wrong line.
# This file walks each parameter file with the model's own reads, in the same
# order and under the same conditions, and notes the lines that fall short. It
# only looks: nothing is written, and no fault in it can stop a run (R-1223).
#
# Each .sv_rc_<file>() below mirrors the routine of src/ver5c/ it names. When a
# read is added to that routine or taken away, change it here too.
# =============================================================================

# Files the engine opens that are not walked, and why.
.SV_RC_NOT_COVERED <- c(
  "simcon.prm, plfile.prm, spacedat.prm, mapprm.prm, rangemaps.prm, CULL.PRM" =
    "namelists: values are given by name, not by place",
  "mgmt_actions*.prm, fire_actions.prm" = "namelists (lists of actions)",
  "mgmt_floor.prm, mgmt_max.prm"        = "management lists",
  "ledger.prm"                          = "the model checks each line itself and stops (ledger.f)",
  "place.prm"                           = "read only with iprfpl = 1; the model checks it itself and stops (place.f)",
  "geotemp.prm, crackflw.prm, multcull.prm, enbal.prm, rangeexp.prm, probdist.prm, mahalanobis.prm, anmaskcats.prm, statesv.prm" =
    "behind switches that are off, and not in the shipped deck",
  "*.dat"                               = "yearly data and tables, not parameter lines"
)
# the same in short, for the message of each run
.SV_RC_NOT_CHECKED <- "files read by name (simcon, plfile, spacedat, mapprm, rangemaps, CULL), lists of management and fire actions, yearly data and tables (*.dat), and place, ledger and other files behind a switch that the shipped deck has off"


# ---- the reader -------------------------------------------------------------

# One item of a list-directed record: a quoted string or anything up to a
# separator, with an optional `N*` in front; a comma; or `/` and all after it.
# (.sv_pos_tokens() finds the numbers to edit; it does not see text without
# quotes or a value left out between two commas, which count here.)
.SV_RC_ITEM_RX <- "(?:[0-9]+\\*)?(?:'(?:[^']|'')*'?|\"[^\"]*\"?)|,|/.*|[^\\s,/]+"
.SV_RC_NUM_RX  <- "^[-+]?([0-9]+\\.?[0-9]*|\\.[0-9]+)([eEdD][-+]?[0-9]+|[-+][0-9]+)?$"

.sv_rc_number <- function(x) {
  x <- gsub("[dDE]", "e", x)
  as.numeric(sub("^([-+]?[0-9.]+)([-+][0-9]+)$", "\\1e\\2", x))
}

# The values of a line as they stand: all before the `/`, spaces made single
.sv_rc_values <- function(x) trimws(gsub("\\s+", " ", sub("/.*$", "", x, useBytes = TRUE), useBytes = TRUE))

# Walks the lines of one file. `rd(n, item)` is one `read(2,*)` of n values and
# returns them (NA for a value not given); `more` gives the number of further
# values of the same read, for a list whose length is itself on the line.
# `line()` is a read that takes one line whatever it holds.
.sv_rc_reader <- function(path, file = basename(path)) {
  lines <- readLines(path, warn = FALSE)
  at    <- 0L
  reads <- 0L
  rows  <- list()

  note <- function(line, item, n, holds, kind, place = NA_character_)
    rows[[length(rows) + 1L]] <<- data.frame(file = file, line = as.integer(line), item = item, reads = as.integer(n),
                                             holds = as.integer(holds), kind = kind, place = place,
                                             values = .sv_rc_values(c(lines, "")[max(line, 1L)]), stringsAsFactors = FALSE)
  # the model itself would stop here, so the walk of this file ends
  halt <- function() stop(structure(class = c("sv_rc_halt", "error", "condition"), list(message = "", call = NULL)))

  line <- function(item = "") {
    reads <<- reads + 1L
    if (at >= length(lines)) { note(length(lines), item, 1L, 0L, "end of file"); halt() }
    at <<- at + 1L
    lines[at]
  }

  rd <- function(n, item, text = FALSE, more = NULL) {
    if (n == 0) { line(item); return(if (text) character() else numeric()) }
    reads    <<- reads + 1L
    got      <- character()
    first    <- NA_integer_      # the line that ran out of values without a `/`
    held     <- 0L               # and how many it held
    want_val <- TRUE             # a comma met now stands for a value left out
    ended    <- FALSE
    while (length(got) < n && ! ended) {
      if (at >= length(lines)) {
        note(if (is.na(first)) length(lines) else first, item, n, if (is.na(first)) 0L else held, "end of file")
        halt()
      }
      at    <<- at + 1L
      items <- regmatches(lines[at], gregexpr(.SV_RC_ITEM_RX, lines[at], perl = TRUE, useBytes = TRUE))[[1]]
      for (x in items) {
        if (startsWith(x, "/")) { ended <- TRUE; break }
        if (x == ",") {
          if (want_val) got <- c(got, NA)
          want_val <- TRUE
        } else {
          times <- if (grepl("^[0-9]+\\*", x)) as.integer(sub("\\*.*$", "", x)) else 1L
          value <- sub("^[0-9]+\\*", "", x)
          if (! nzchar(value)) value <- NA
          if (! text && ! is.na(value) && ! grepl(.SV_RC_NUM_RX, value, useBytes = TRUE)) {
            # met after running on from a short line: that one is the fault
            if (is.na(first)) note(at, item, n, length(got), "not a number") else note(first, item, n, held, "next line")
            halt()
          }
          got      <- c(got, rep(value, min(times, n)))  # never more than are read
          want_val <- FALSE
        }
        if (length(got) >= n && ! is.null(more)) { n <- n + more(.sv_rc_number(got)); more <- NULL }
        if (length(got) >= n) break
      }
      # a blank line is passed over by the model; it is not a short line
      if (length(got) < n && ! ended && is.na(first) && length(got)) { first <- at; held <- length(got) }
    }
    # a place left empty between two commas is a value the line does not hold
    got   <- got[seq_len(min(n, length(got)))]
    empty <- which(is.na(got))
    place <- if (length(empty)) paste(empty, collapse = ", ") else NA_character_
    if (! is.na(first))       note(first, item, n, held, "next line", place)
    else if (length(got) < n) note(at, item, n, length(got) - length(empty), "slash", place)
    else if (length(empty))   note(at, item, n, n - length(empty), "empty place", place)
    got <- got[seq_len(n)]
    if (text) gsub("^['\"]|['\"]$", "", got) else .sv_rc_number(got)
  }

  list(rd = rd, line = line,
       # several reads in a row: names are the items, values how many each reads
       seq = function(what, at = NULL) {
         items <- if (is.null(at)) names(what) else sprintf("%s (%s)", names(what), at)
         stats::setNames(Map(rd, what, items), names(what))
       },
       # burden.f, bskip: pass over blank lines and lines that begin with `!`
       skip_comments = function()
         while (at < length(lines) && grepl("^\\s*(!|$)", lines[at + 1L], useBytes = TRUE)) at <<- at + 1L,
       # the files that end with a -999 line show whether the walk kept its place
       endmark = function() {
         if (! startsWith(line("the end mark -999"), "-999") && ! any(vapply(rows, function(r) r$kind == "next line", NA)))
           stop("the line after the last parameter is not the end mark -999")
       },
       # after a line that ran on into the next, losing the way is its doing
       unfollowed = function(why) if (! any(vapply(rows, function(r) r$kind == "next line", NA))) note(at, why, NA, NA, "not followed"),
       result = function() list(rows = rows, walked = data.frame(file = file, reads = reads, lines = at, stringsAsFactors = FALSE)))
}

# A value that sizes a loop or picks a branch; the walk cannot go on without it.
.sv_rc_need <- function(x, what) {
  if (length(x) != 1L || is.na(x)) stop("no value for ", what)
  x
}
# `do i=1,n`
.sv_rc_loop <- function(n, what) seq_len(max(0, .sv_rc_need(n, what)))


# ---- plants -----------------------------------------------------------------

# plinit.f, plinit: the biomass file of one plant type. Returns nwdysp
# (0 herb, 1 shrub, 2 tree)
.sv_rc_plant <- function(r) {
  r$line("plname")
  form <- .sv_rc_need(r$rd(1, "nwdysp"), "nwdysp")
  herb <- form == 0
  wood <- form >= 1
  annual <- herb && .sv_rc_need(r$rd(1, "nannsp"), "nannsp") == 1
  r$seq(c(
    prgbinit = 1, if (herb) c(plht = 1), proot = 3, rzbot = 3,
    pnetmx = 1, pslfnb = 1, "csfixa, csfixb" = 2, tcsm = 3, eco2ps = 6,
    splwt = 1, if (wood) c(rprojlai = 1), if (herb) c(spwwt = 1), widlf = 1, alpha = 1, radk = 1,
    ewgr = 4, esrp = 4,
    resplvs = 6, resprts = 1, respstm = 1, if (wood) c(respwd = 1), resprtmp = 1, respmps = 1, respgr = 1,
    if (herb) c(prflowerseed = 4, "prseed, prflower, prfruit" = 3),
    if (wood) c(icagcalc = 1, rlfstcag = 1, prlfgcag = 1, gballocmx = 1),
    if (herb) c(prlf = 4, efprlfall = 4, shootrt = 1, stmperr = 1, shootalloc = 6, ewal = 4,
                enal = 4, icrowns = 1, rtcrwn = 4),
    if (wood) c(prwdlf = 1, prwdbr = 1, prwdrt = 1, ewal = 4, ewwgr = 4, ewdcvrgr = 8),
    trnmx = 1, rsrv_shtrt = 4, rsrv_effgr = 4, rootrad = 1, splrt = 1,
    "seednb, flowernb, fruitnb" = 3, leafn_age = 4, eplnlfn = 4, dlnb = 1, "rtnb, drnb" = 2, "stemnb, dwnb" = 2,
    if (herb) c("crwnnb, dcrwnnb" = 2), if (wood) c(cwrnc = 1, cagnc = 1), rtrnloss = 1,
    drwatl = 4, drwats = 4, drwatr = 4, if (wood) c(ewcwdth = 4, drcwdsiz = 6),
    drtmpl = 4, drtmps = 4, drtmpr = 4, if (herb) c(drcrwn = 1), if (annual) c(drsdsht = 4), drwatrlog = 1,
    if (wood) c(jdaydorm = 2, dayldorm = 1, drphen = 1),
    falr = 1, if (herb) c(snowdeadfall = 4), flowerseedfall = 1, "seeddecay, fruitdecay" = 2,
    gdigst = 4, "ddigst, cdigst, wdigst" = 3, upnkm = 1, efwnup = 4, upwtblw = 4,
    fltlig = 1, frtlig = 1, fbrlig = 1, cbrlig = 1, crtlig = 1))
  r$endmark()
  form
}

# plinit.f, plinit (its last loop over plant types): population file of a herb
.sv_rc_pop_herb <- function(r)
  r$seq(c(exog_seed_repro = 1, hbgerm = 1, ewgrmb = 4, ehrbeb = 4, elitreb = 4, plkillhb = 4))

# Wdinit.f, wdinit: population file of a shrub or tree
.sv_rc_pop_wood <- function(r) {
  r$seq(c(
    ievrgrn = 1, germrt = 6, sckrt = 6, cutsckrt = 6, ewdcvrsck = 4, etgrmt = 4, ewgrmt = 4, ewdlaigrm = 4,
    ewdcvrgrm = 6, ehrbet = 4, drintr = 6, dincrmn = 1, drslowgr = 1, drwatw = 4, drtmpsd = 4,
    iplkillwd = 1, plkillhb = 4, seedlingkill = 4, brkillhb = 4,
    cantop = 6, canbot = 6, cdiam = 6, rtbiodens = 6, rdiam = 6, rtcrrat = 6, sdiam = 6, dincrmx = 6,
    sbsize = 6, rbsize = 6, "sbsizesdlg, rbsizesdlg" = 2, "sbsizersprt, rbsizersprt" = 2,
    bleaf = 6, fbsize = 6, frsize = 6, brnchlai = 6, spbrwt = 6, rplfratio = 6,
    "prseed, prflower, prfruit" = 3, canoverlap = 1, contagn = 1, prsapwd = 1, nform = 1, ageint = 1,
    iwdagesiz = 1, icntnage1 = 1))
  r$endmark()
}

# trninit.f, trninit
.sv_rc_wdysizdis <- function(r) {
  kind <- .sv_rc_need(r$rd(1, "iwdysizdis"), "iwdysizdis")
  if (kind == 1) for (h in 1:6) r$rd(6, sprintf("htdis (height class %d)", h))
  if (kind == 2) {
    n <- r$rd(2, "nv, nt")
    for (v in .sv_rc_loop(n[1], "nv")) for (p in .sv_rc_loop(n[2], "nt"))
      r$rd(7, sprintf("sppsizdis (vegetation type %d, plant type %d)", v, p))
  }
}

# Fireresp.f, fireresp. `forms`: nwdysp of each plant type
.sv_rc_fireresp <- function(r, forms) {
  sev <- .sv_rc_need(r$rd(2, "nsevt, npt")[1], "nsevt")
  mod <- .sv_rc_need(r$rd(1, "ifiremod"), "ifiremod")
  if (mod != 4) r$rd(sev, "fburn")
  if (mod == 4 && .sv_rc_need(r$rd(1, "ifirespread"), "ifirespread") == 2)
    r$seq(c(ignition_rate = 12, effmoistig = 6, burndays_avg = 1, ihugecells = 1))
  mort   <- .sv_rc_need(r$rd(1, "itreemort"), "itreemort")
  litter <- .sv_rc_need(r$rd(1, "ilittercmb"), "ilittercmb")
  r$seq(c(if (mod == 2) c(scrchhtclass = sev, flamehtclass = sev),
          if (mod == 3) c(pgrnsev = 4, scrchht = 4, flameht = 4),
          fcmbnash = 1, fcmbcash = 1,
          if (litter == 1) c(fltrcmb = sev), if (litter == 2) c(fltrcmbfuel = 4), fcrscmb = sev))
  for (p in seq_along(forms)) {
    form <- .sv_rc_need(forms[p], sprintf("the life form of plant type %d", p))
    r$seq(c(if (form == 0) c(lfloss = sev, frdth = sev),
            if (form >= 1 && mod > 1) c(firesckr = 6, firegrm = 6, if (mort == 1) c(frdr = 4), if (mort == 2) c(barkcm = 1),
                                        if (mod != 4) c(icrownburn = 1)),
            if (form >= 1 && mod == 1) c(pstfirewdycvr = sev, inumcov = 1, prfirecovgerm = sev)),
          sprintf("plant type %d", p))
  }
}

# Fireresp.f, fireresp (with isuckmodl = 1)
.sv_rc_suckering <- function(r, forms) {
  r$rd(1, "npts")
  for (p in seq_along(forms))
    if (.sv_rc_need(forms[p], sprintf("the life form of plant type %d", p)) >= 1)
      r$seq(c(esckrsv = 4, esckrfli = 6, fsckrcost = 1), sprintf("plant type %d", p))
}


# ---- animals ----------------------------------------------------------------

# The head of a species block: the number of herds, then which. The first herd
# is the one the block's values are read for.
.sv_rc_herds <- function(r, block) {
  n <- .sv_rc_need(r$rd(1, sprintf("nherd (species block %d)", block)), "nherd")
  .sv_rc_need(r$rd(n, sprintf("nspherd (species block %d)", block))[1], "nspherd")
}

# consume.f, consume (init = 1): what each species prefers
.sv_rc_diet <- function(r) {
  n <- r$rd(2, "nsppc, npt")
  for (s in .sv_rc_loop(n[1], "nsppc")) {
    herd <- sprintf("herd %g", .sv_rc_herds(r, s))
    for (p in .sv_rc_loop(n[2], "npt")) r$rd(2, sprintf("prfsp, prefmax (%s, plant type %d)", herd, p))
    r$seq(c("prfgr 1" = 1, "prfdl 1" = 1, "prfst 1" = 1, "prfgr 2" = 1, "prfdl 2" = 1, "prfcg 2" = 1, "prfbr 2" = 1), herd)
  }
  r$endmark()
}

# consume.f, consume (init = 1): how each species eats
.sv_rc_consume <- function(r) {
  n     <- r$rd(2, "nsppc, npt")
  names <- vapply(.sv_rc_loop(r$rd(1, "nhrd"), "nhrd"), function(h) r$rd(1, sprintf("hbname (herd %d)", h), text = TRUE), "")
  for (s in .sv_rc_loop(n[1], "nsppc")) {
    first <- .sv_rc_herds(r, s)
    if (! first %in% seq_along(names)) stop("herd ", first, " is not one of the ", length(names), " herds named")
    herd  <- sprintf("herd %g, %s", first, names[first])
    for (p in .sv_rc_loop(n[2], "npt")) r$rd(2, sprintf("crmxsp, waste (%s, plant type %d)", herd, p))
    r$seq(c("frkmt, frkmgh, frkmdh, frkmcg, frkmwd" = 5, ungz = 1, edintk = 4, dmdmod = 4, reachht = 1,
            esnwfr = 6, fcrst = 1, istemcut = 1), herd)
  }
  r$endmark()
}

# Popinage.f, popinage: the names of the animal files. The second line of each
# herd names a table of ages (*.dat), which is not walked. Returns the first ones
.sv_rc_anfiles <- function(r)
  vapply(.sv_rc_loop(r$rd(1, "nhrd"), "nhrd"), function(h) {
    f <- r$rd(1, sprintf("anparmfile (herd %d)", h), text = TRUE)
    r$rd(1, sprintf("aninitfile (herd %d)", h), text = TRUE)
    f
  }, "")

# Popinage.f, popinage: one animal file; a held herd reads its first three lines
.sv_rc_animal <- function(r, free) {
  r$seq(c(monbirth = 2, mongest = 12, congest = 1))
  if (! free) return(invisible())
  v <- r$seq(c(ipopinit = 1, idemostoc = 1, effcbrth = 8, srvmult = 5, dthcondnewbrn = 8, dthcondfemale = 8,
               dthcondmale = 8, dthebal = 4, dthrtstd = 1, pmalebrth = 1, nagemx = 1))
  for (a in .sv_rc_loop(v$nagemx, "nagemx")) r$rd(4, sprintf("age, survfan, survman, brthrtage (age class %d)", a))
}

# ENBUDGT.F, enbudgt (init = 1)
.sv_rc_enbudgt <- function(r) {
  for (s in .sv_rc_loop(r$rd(1, "nsppc"), "nsppc")) {
    herd <- .sv_rc_herds(r, s)
    r$seq(c(
      irqop = 1, igestop = 1, imlkop = 1, igrwthop = 1, itrvop = 1, isnwop = 1, ithermop = 1,
      "bwtmn, bwtmx" = 2, bodsiz = 5, cond = 1, "wtlrmx, wtgrmx" = 2, emetab = 1, ienrequnit = 1,
      "enusemn, enusemx" = 2, enuseinrat = 6, "mgestf, mgestl" = 2, gestcost = 12, pregnrt = 1, emilk = 12,
      lactcost = 1, "mlactf, mlactl" = 2, grwthcost = 2, crittemp = 2, thermcond = 2, thermregf = 1, frbed = 1,
      "trvcsh, trvcsv" = 2, ientrvunit = 1, dstrvm = 12, perslp = 1, tvdswt = 4, trvhour = 12, eathour = 12,
      "walkrtmv, walkrtfd" = 2, briskh = 1, "snwtrvu, snwtrvb, snwtrvn" = 3), sprintf("herd %g", herd))
  }
  r$endmark()
}

# ENBUDGT.F, enbudgt (init = 1)
.sv_rc_hay <- function(r, nspcon) {
  r$rd(nspcon, "hayfl")
  for (n in .sv_rc_loop(r$rd(1, "ns"), "ns")) r$seq(c(nscx = 1, haymon = 12, hay = 1), sprintf("block %d", n))
}

# distrib.f, distrib (init = 1). Returns ihdzone
.sv_rc_distrib <- function(r, nspcon) {
  v <- r$seq(c(nsppc = 1, "idnoise, xmnns, xmxns" = 3, iuniform = 1, ihdfd = 1, ihdme = 1, ihdwt = 1, ihdwc = 1, ihdsl = 1,
               ihdel = 1, ihdfc = 1, ihdzone = 1, ihdpr = 1, ihden = 1, ihsnw = 1, ihgreen = 1, ihdead = 1, ihtemp = 1,
               ihrngexp = 1, ihemmigr = 1, hsipower = 1, itgrzsp = nspcon, anunit = nspcon, iauacc = 1))
  for (s in .sv_rc_loop(v$nsppc, "nsppc")) {
    herd <- sprintf("herd %g", .sv_rc_herds(r, s))
    if (.sv_rc_need(r$rd(1, sprintf("imahan (%s)", herd)), "imahan") == 1) next
    r$seq(c(pforage = 6, emetintk = 4, watreq = 1, rqmnrl = 1, pdisw = 6, pdiswmon = 12, pshcv = 4, pthcv = 4, pslope = 6,
            pelev = 2, pelevmn = 12, pelevmx = 12, prfgmn = 1, prefam = 2, hdenmx = 12, hdenmn = 12, psnow = 6,
            pgreenhb = 4, pdeadhb = 4, ptemper = 8, esnowemmig = 4, ecrustemmig = 4), herd)
  }
  r$endmark()
  v$ihdzone
}

# distrib.f, distrib (init = 1): how alike the herds are in where they go
.sv_rc_ansimilr <- function(r, nspcon)
  for (h in .sv_rc_loop(r$rd(1, "nsppc"), "nsppc")) r$rd(1 + nspcon, sprintf("herd, ansimilar (row %d)", h))

# distrib.f, distrib (with ihdzone = 1)
.sv_rc_zonemap <- function(r)
  for (n in .sv_rc_loop(r$rd(1, "nzonet"), "nzonet")) r$rd(3, sprintf("nscn, nz, wtzone (row %d)", n))

# predpreydist.f, predpreydist. Returns the number of groups of each predator
.sv_rc_predranges <- function(r)
  vapply(.sv_rc_loop(r$rd(1, "nspprd"), "nspprd"), function(p) {
    n <- r$rd(1, sprintf("ngroups (predator %d)", p))
    r$rd(1, sprintf("predrangemap (predator %d)", p), text = TRUE)
    n
  }, 0)

# predator.F, predator (init = 1). `groups` is from predranges.prm, as in the model
.sv_rc_pred <- function(r, groups) {
  n    <- length(groups)
  prey <- r$seq(c(nspprd = 1, nsppc = 1, "nspreddia, ngpreddia" = 2, ipredfix = n, ipredyng = n))$nsppc
  for (p in seq_len(n)) {
    r$seq(c(ngroups = 1, inunits = 1, wdin = .sv_rc_need(groups[p], "ngroups"), wlfdmx = 6, predlambda = 6, tconsmax = 1,
            preddensmin = 1, prdisp = 1, frdispin = 1), sprintf("predator %d", p))
    for (s in .sv_rc_loop(prey, "nsppc")) {
      herd <- .sv_rc_herds(r, s)
      r$rd(4, sprintf("fmaxw, wprey0, refuge, preypref (predator %d, herd %g)", p, herd))
    }
  }
  r$line("the line between predators and prey")
  for (s in .sv_rc_loop(prey, "nsppc")) {
    herd <- .sv_rc_herds(r, s)
    r$seq(c(prcomp = 1, preybodywt = 1, "preyyngwt, preymatwt" = 2, predible = 1, "myng, mold" = 2,
            "vyng, vfem, vmal, voldf, voldm" = 5), sprintf("herd %g", herd))
  }
}

# burden.f, burden (init = 1)
.sv_rc_burden <- function(r) {
  r$skip_comments()
  for (n in .sv_rc_loop(r$rd(1, "nburden"), "nburden")) {
    r$skip_comments()
    r$rd(6, sprintf("b_herd, b_y0, b_y1, b_mon, b_mort, b_fec (row %d)", n))
  }
}

# Cullage.f, cullpopage (imgmt = 0), or mgmtaction.f for an action that culls to
# a composition (imgmt = 1)
.sv_rc_cullcompos <- function(r, note = "") {
  for (s in .sv_rc_loop(r$rd(1, "nsp"), "nsp")) {
    v <- r$rd(2, paste0("nscn, nages", note))
    for (a in .sv_rc_loop(v[2], "nages")) r$rd(3, sprintf("age, cullcompage (herd %g, age class %d)%s", v[1], a, note))
  }
}

# Cullage.f, cullpopage (imgmt = 0, a herd with icull = 2 and cullrule of 5 or more)
.sv_rc_cullage <- function(r)
  for (s in .sv_rc_loop(r$rd(1, "nsp"), "nsp")) {
    v    <- r$rd(2, "nscn, nages")
    herd <- sprintf("herd %g", v[1])
    r$seq(c(cullstd = 1, cullratemult = 4), herd)
    for (a in .sv_rc_loop(v[2], "nages")) r$rd(3, sprintf("age, prcullage (%s, age class %d)", herd, a))
  }

# TRANSPOP.F, transpop (init = 1)
.sv_rc_transpop <- function(r)
  for (n in .sv_rc_loop(r$rd(1, "nsrcpop"), "nsrcpop")) {
    from  <- sprintf("source %d", n)
    sinks <- r$seq(c(npopsrc = 1, "nmntrns, nyrtrns" = 2, "nmntrnsend, nyrtrnsend" = 2, effcemm = 8, nsnkpop = 1), from)$nsnkpop
    for (m in .sv_rc_loop(sinks, "nsnkpop")) r$seq(c(npopsnk = 1, rtransf = 5), sprintf("%s, sink %d", from, m))
  }

# OUTMIGRT.F, outmigrate (init = 1)
.sv_rc_migrate <- function(r)
  for (n in .sv_rc_loop(r$rd(1, "ns"), "ns")) r$seq(c(nscn = 1, condimm = 1, rmigrate = 12), sprintf("block %d", n))

# immigrat.f, immigrat (init = 1)
.sv_rc_immigrat <- function(r)
  for (n in .sv_rc_loop(r$rd(1, "ns"), "ns")) {
    v <- r$seq(c(nscn = 1, numevent = 1), sprintf("block %d", n))
    for (e in .sv_rc_loop(v$numevent, "numevent"))
      r$rd(5, sprintf("immigryr, immigrmon, immigrf, immigrm, immigrage (block %d, event %d)", n, e))
  }


# ---- weather, snow, soil, water ---------------------------------------------

# Init.f, init: the file named by mwthfile
.sv_rc_weather <- function(r)
  r$seq(c(trelev = 1, tlapsd = 12, tlapsn = 12, baselat = 1, yshift = 1, relh = 12, wind = 12,
          "nregmin, rsqmin, slpmin" = 3, "nptinter, npower" = 2, distmax = 1, pptelev_slp = 12, iradcalc = 1, irad0calc = 1,
          radgl = 12, co2ppm = 1, ipetcalc = 1, ptcoef = 1, penveght = 1, strmn = 2, tminavg = 12, tmaxavg = 12, pptavg = 12))

# Init.f, init
.sv_rc_climchg <- function(r)
  if (.sv_rc_need(r$rd(1, "iclimchg"), "iclimchg") == 1) r$seq(c(pptchg = 12, tmnchg = 12, tmxchg = 12))

# Init.f, init
.sv_rc_snow <- function(r, nspcon) {
  v <- r$seq(c(rmltsn = 1, psntmp = 4, "tmltmnit, tmltmday" = 2, etsnwev = 4, isnowden = 1, snodenmon = 12, sdnswe = 8,
               sdntmp = 4, iredissnow = 1, snwredisasp = 10, snwredisslp = 4, slpaspmod = 12, slpaspmodmx = 1, indcrst = 1,
               pcrustm = 12, pcrustt = 10, iprogcrust = 1))
  if (.sv_rc_need(v$iprogcrust, "iprogcrust") == 1)
    for (n in .sv_rc_loop(r$rd(1, "nevents"), "nevents"))
      r$seq(c("nyrcrust, moncrust" = 2, nrangecrst = nspcon), sprintf("event %d", n))
}

# Init.f, init
.sv_rc_decomp <- function(r)
  r$seq(c(tmaxd = 1, toptd = 1, tshr = 1, tshl = 1, dec1 = 2, dec2 = 2, dec3 = 2, dec4 = 1, dec5 = 1, decw1 = 1, decw2 = 1,
          decw3 = 1, decinvrt = 2, fecesfr = 1, feclig = 1, urinevol = 1, vlossg = 1, vlosse = 1, pptnfxa = 2, pptnfxs = 2,
          iplantfx = 1, inlossgn = 1, fltrmix = 1))

# Init.f, init: one line for each soil type
.sv_rc_soil <- function(r) {
  n   <- r$rd(2, "nsoildat, nlay")[1]
  opt <- .sv_rc_need(r$rd(1, "isoilopt"), "isoilopt")
  r$seq(c(icrack = 1, biogood = 1, wdreten = 1))
  for (s in .sv_rc_loop(n, "nsoildat")) {
    if (opt == 0) r$rd(11, sprintf("soil number to cona (row %d)", s))
    if (opt == 1) r$rd(17, sprintf("soil number to cona (row %d)", s))
  }
}

# Init.f, init
.sv_rc_wtable <- function(r) {
  opt <- .sv_rc_need(r$rd(1, "iwtable"), "iwtable")
  if (opt <= 0) return(invisible())
  r$rd(1, "iwtablemap")
  for (n in .sv_rc_loop(r$rd(1, "ndat"), "ndat")) r$rd(13, sprintf("water table unit, wtable (row %d)", n))
  if (opt == 2) {
    r$line("the line before nfunct")
    for (n in .sv_rc_loop(r$rd(1, "nfunct"), "nfunct"))
      r$seq(c("nfunc, nst, nunit" = 3, wtablestream = 6), sprintf("function %d", n))
  }
}

# Init.f, init (with iredisrunoff on)
.sv_rc_baseflow <- function(r) r$seq(c(baseflowrt = 1, fsrcdrnbase = 1, frunfreeze = 4))

# Init.f, init
.sv_rc_intercep <- function(r, nptyp) {
  r$seq(c(nspp = 1, elitrevap = 4, tltintc = 2))
  for (p in seq_len(nptyp)) r$rd(3, sprintf("number, plinterc (plant type %d)", p))
}

# Init.f, init (with ihydro on): the second value says how many units follow it
.sv_rc_streamflowout <- function(r)
  for (n in .sv_rc_loop(r$rd(1, "nstrmflwout"), "nstrmflwout"))
    r$rd(2, sprintf("number, nstrmout, nunitout (row %d)", n), more = function(v) .sv_rc_need(v[2], "nstrmout"))

# blockout.f, blockout_init (with iblockout = 1)
.sv_rc_blockout <- function(r)
  for (n in .sv_rc_loop(r$rd(1, "nblk"), "nblk")) r$rd(2, sprintf("label, mask (block %d)", n), text = TRUE)


# ---- the whole deck ---------------------------------------------------------

# The walk itself; .sv_check_parm_lines() guards it.
.sv_rc_walk_deck <- function(parm_dir) {
  rows   <- list()
  walked <- list()
  absent <- character()
  # one file; NULL when it is missing (it is named; the model stops by itself), when the
  # model would stop inside it, or when it cannot be followed (one row says so)
  walk <- function(file, mirror, ...) {
    path <- file.path(parm_dir, file)
    if (is.na(file) || ! nzchar(trimws(file))) return(NULL)
    if (! file.exists(path)) { absent <<- c(absent, file); return(NULL) }
    r   <- .sv_rc_reader(path, file)
    out <- tryCatch(mirror(r, ...), sv_rc_halt = function(e) NULL,
                    error = function(e) { r$unfollowed(conditionMessage(e)); NULL })
    res    <- r$result()
    rows   <<- c(rows, res$rows)
    walked <<- c(walked, list(res$walked))
    out
  }
  done <- function() {
    none <- data.frame(file = character(), line = integer(), item = character(), reads = integer(), holds = integer(),
                       kind = character(), place = character(), values = character(), stringsAsFactors = FALSE)
    out  <- tibble::as_tibble(do.call(rbind, c(list(none), rows)))
    attr(out, "walked") <- do.call(rbind, walked)
    attr(out, "absent") <- unique(absent)
    out
  }

  # the switches, by name; a key the deck leaves out is 0 in the model
  nml <- function(file) {
    path <- file.path(parm_dir, file)
    if (file.exists(path)) sv_read_parm(path) else { absent <<- c(absent, file); NULL }
  }
  key <- function(parm, name, default = 0) {
    v <- if (! is.null(parm)) sv_get_parm(parm, name)
    if (length(v)) v else default
  }
  whole  <- function(parm, name) suppressWarnings(as.numeric(key(parm, name)[1]))
  simcon <- nml("simcon.prm")
  if (is.null(simcon)) return(done())
  mapprm <- nml("mapprm.prm")
  nspcon <- .sv_rc_need(whole(simcon, "nspcon"), "nspcon")
  if (whole(simcon, "idistrd") == 1) {
    rows <- list(data.frame(file = "simcon.prm", line = NA_integer_, reads = NA_integer_, holds = NA_integer_, kind = "not followed", place = NA_character_, values = NA_character_,
                            item = "a run of the animal distribution alone (idistrd = 1) is not walked", stringsAsFactors = FALSE))
    return(done())
  }

  # plants (Init.f, plinit.f, Wdinit.f, Fireresp.f)
  plfile <- nml("plfile.prm")
  nptyp  <- whole(plfile, "nptyp")
  named  <- function(array) vapply(seq_len(nptyp), function(n) {
    hit <- grep(sprintf("^\\s*%s\\s*\\(\\s*%d\\s*\\)\\s*=\\s*'", array, n), plfile$lines, ignore.case = TRUE, value = TRUE)
    if (length(hit)) sub("^[^']*'([^']*)'.*$", "\\1", hit[length(hit)]) else NA_character_
  }, "")
  forms <- vapply(named("nppfile"), function(f) as.numeric(walk(f, .sv_rc_plant) %||% NA), 0, USE.NAMES = FALSE)
  pops  <- named("trpopfile")
  for (p in seq_len(nptyp)) {
    if (is.na(forms[p])) next
    if (forms[p] == 0) walk(pops[p], .sv_rc_pop_herb)
    else if (whole(nml("spacedat.prm"), "nfacet") >= 2) walk(pops[p], .sv_rc_pop_wood)
  }
  if (nptyp > 0) {
    if (whole(nml("spacedat.prm"), "nfacet") >= 2) walk("wdysizdis.prm", .sv_rc_wdysizdis)
    walk("intercep.prm", .sv_rc_intercep, nptyp = nptyp)
    walk("fireresp.prm", .sv_rc_fireresp, forms = forms)
    if (whole(simcon, "isuckmodl") == 1) walk("suckering.prm", .sv_rc_suckering, forms = forms)
  }

  # animals (Mainprog.f, from the call of popdatin to that of predator)
  if (nspcon > 0) {
    held  <- .sv_deck_ipopfix(parm_dir)[seq_len(nspcon)]
    free  <- is.na(held) | held == 0
    files <- walk("anfiles.prm", .sv_rc_anfiles)
    # two herds may share a file: it is walked once, in full if either is free
    for (f in unique(files)) walk(f, .sv_rc_animal, free = any(free[which(files == f)], na.rm = TRUE))
    if (any(free)) {
      walk("transpop.prm", .sv_rc_transpop)
      cull <- nml("CULL.PRM")
      if (whole(cull, "imgmt") == 1) {
        walk("cullcompos.prm", .sv_rc_cullcompos, note = "; read only for an action that culls to a composition")
      } else if (! is.null(cull)) {
        walk("cullcompos.prm", .sv_rc_cullcompos)
        if (any(key(cull, "icull")[seq_len(nspcon)] == 2 & key(cull, "cullrule")[seq_len(nspcon)] >= 5, na.rm = TRUE)) walk("cullage.prm", .sv_rc_cullage)
      }
      walk("immigrat.prm", .sv_rc_immigrat)
    }
    walk("migrate.prm", .sv_rc_migrate)
    walk("ansimilr.prm", .sv_rc_ansimilr, nspcon = nspcon)
    zones <- walk("distrib.prm", .sv_rc_distrib, nspcon = nspcon)
    if (identical(zones, 1)) walk("zonemap.prm", .sv_rc_zonemap)
    walk("diet.prm", .sv_rc_diet)
    walk("consume.prm", .sv_rc_consume)
    walk("enbudgt.prm", .sv_rc_enbudgt)
    walk("hay.prm", .sv_rc_hay, nspcon = nspcon)
  }
  if (whole(simcon, "iburden") == 1) walk("burden.prm", .sv_rc_burden)
  predators <- whole(simcon, "ipredmodl")
  if (predators >= 1) {
    groups <- walk("predranges.prm", .sv_rc_predranges)
    if (predators %in% c(1, 3) && ! is.null(groups)) walk("pred.prm", .sv_rc_pred, groups = groups)
  }

  # weather, snow, soil and water (Init.f)
  walk(as.character(key(simcon, "mwthfile", NA)[1]), .sv_rc_weather)
  walk("climchg.prm", .sv_rc_climchg)
  walk("snow.prm", .sv_rc_snow, nspcon = nspcon)
  walk("decomp.prm", .sv_rc_decomp)
  walk("soil.prm", .sv_rc_soil)
  walk("wtable.prm", .sv_rc_wtable)
  if (whole(mapprm, "iredisrunoff") > 0) walk("baseflow.prm", .sv_rc_baseflow)
  if (whole(mapprm, "ihydro") > 0) walk("streamflowout.prm", .sv_rc_streamflowout)
  if (whole(simcon, "iblockout") == 1) walk("blockout.prm", .sv_rc_blockout)
  done()
}

# Every parameter line of a deck that holds fewer values than the model reads
# from it: file, line, item, reads, holds and kind, which is one of
#   "slash"         a `/` ends the line: values not given keep what they had
#   "empty place"   nothing between two commas: that value keeps what it had
#   "next line"     no `/`: the read goes on into the next line
#   "not a number"  text where a number is read: the model stops
#   "end of file"   the file ends before the value: the model stops
#   "not followed"  the walk of this file could not go on; `item` says why
# `place` says which values are left empty between commas, if any;
# `values` is the line as it stands, up to its `/`.
# The attribute "walked" gives the reads and lines walked in each file, "absent"
# the files that the model would read and the deck does not hold.
# Never stops and changes no file.
.sv_check_parm_lines <- function(parm_dir)
  tryCatch(.sv_rc_walk_deck(parm_dir), error = function(e)
    tibble::tibble(file = "simcon.prm", line = NA_integer_, item = conditionMessage(e), reads = NA_integer_,
                   holds = NA_integer_, kind = "not followed", place = NA_character_, values = NA_character_))


# ---- in words ---------------------------------------------------------------

# The short lines of the shipped deck, each looked up in the deck and the source
# (R-1223). `counts`: the missing value is used in a run. A line is known by its
# file, what is read from it, and its values as they stand (all before the `/`),
# not by its number: with any value changed it is a new line, and is warned of.
.SV_RC_KNOWN <- utils::read.table(header = TRUE, sep = "|", strip.white = TRUE, stringsAsFactors = FALSE, na.strings = "",
                                  colClasses = c(values = "character"), quote = "", comment.char = "", text = "
  file             | item                       | values                                 | counts | register | means
  consume.prm      | esnwfr (herd 5, NorthDeer) | 15.,1.,42.,57.,0.                      | TRUE   | KF-68    | the deer find nothing to eat under more than 15 cm of snow
  enbudgt.prm      | crittemp (herd 1)          | -40                                    | FALSE  | R-483    | critical temperature of a lying plains bison is 0 C; it acts only below -40 C
  enbudgt.prm      | crittemp (herd 2)          | -40                                    | FALSE  | R-483    | critical temperature of a lying wood bison is 0 C; it acts only below -40 C
  enbudgt.prm      | crittemp (herd 3)          | -10                                    | TRUE   | R-493    | critical temperature of a lying elk is 0 C; it acts below -10 C
  enbudgt.prm      | crittemp (herd 5)          | -10                                    | TRUE   | -        | critical temperature of a lying deer is 0 C; it acts below -10 C
  enbudgt.prm      | crittemp (herd 7)          | -30                                    | FALSE  | -        | critical temperature of a lying moose is 0 C; it acts below -30 C
  enbudgt.prm      | trvhour (herd 1)           | 1.2,2.,2.2,2.9,1.5, 4*2.,1.5,1.5, ,1.2 | TRUE   | R-484    | plains bison travel 0 hours in December
  enbudgt.prm      | trvhour (herd 2)           | 1.2,2.,2.2,2.9,1.5, 4*2.,1.5,1.5, ,1.2 | TRUE   | R-484    | wood bison travel 0 hours in December
  enbudgt.prm      | gestcost (herd 1)          | 4*.053,3*0.,4*.053                     | FALSE  | -        | December is 0; not used while igestop is 1
  enbudgt.prm      | gestcost (herd 2)          | 4*.053,3*0.,4*.053                     | FALSE  | -        | December is 0; not used while igestop is 1
  distrib.prm      | itgrzsp                    | 1,1,1,1,1,1,1,1                        | FALSE  | -        | the beaver herds are left out of the grazing pressure map
  distrib.prm      | anunit                     | .94 1.1 .53 .53 .26 .26 .69 .69        | FALSE  | -        | not used for the beaver herds while their itgrzsp is 0
  popbison.prm     | monbirth                   | 5                                      | FALSE  | -        | 0 means no second month of birth
  popwoodbison.prm | monbirth                   | 5                                      | FALSE  | -        | 0 means no second month of birth
  popelk.prm       | monbirth                   | 5                                      | FALSE  | -        | 0 means no second month of birth
  popdeer.prm      | monbirth                   | 5                                      | FALSE  | -        | 0 means no second month of birth
  popmoose.prm     | monbirth                   | 5                                      | FALSE  | -        | 0 means no second month of birth
  popbeaver.prm    | monbirth                   | 5                                      | FALSE  | -        | 0 means no second month of birth
  popaspen.prm     | rtbiodens                  | -99                                    | FALSE  | -        | 0 means not given, as -99 does; rdiam is used
  hay.prm          | hayfl                      | 0,0,0,0,0,0                            | FALSE  | -        | herds 7 to 10 have no hay, as the first six
")

# For each row of .sv_check_parm_lines(), its row in .SV_RC_KNOWN, or NA
.sv_rc_known <- function(x) {
  k <- match(paste(x$file, x$item, x$values, sep = "|"), paste(.SV_RC_KNOWN$file, .SV_RC_KNOWN$item, .SV_RC_KNOWN$values, sep = "|"))
  k[! x$kind %in% c("slash", "empty place")] <- NA     # the `/` lost: it runs on
  k
}

.SV_RC_THEN <- c(
  "slash"        = "A `/` ends these lines, so the model takes no more from them, and each value not given keeps what it had (0, unless an earlier line set it):",
  "empty place"  = "These lines leave a place empty between two commas, so that value keeps what it had (0, unless an earlier line set it):",
  "next line"    = "No `/` ends these lines, so the model takes the missing values from the next line, and what follows in the file is read from the wrong line:",
  "not a number" = "These lines hold text where the model reads a number; the model will stop there:",
  "end of file"  = "These files end before the model has read all it needs; the model will stop there:")

# The known lines in words: how many, in which files, and those that count
.sv_rc_say_known <- function(k) {
  has  <- function(item) k[startsWith(k$item, item) & k$counts, ]
  cold <- c("3" = "elk", "5" = "deer")[sub("^.*herd ([0-9]+).*$", "\\1", has("crittemp")$item)]
  acts <- c(if (nrow(has("trvhour"))) "the bison travel 0 hours in December (walking while they feed is counted)",
            if (length(cold)) sprintf("in weeks colder than -10 C a lying %s is charged for warmth from 0 C down, because the second critical temperature is not given (nor for bison and moose, but their first values, -40 and -30 C, are colder than the mean of any month of the shipped weather file)",
                                      sub(", ([a-z]+)$", " or \\1", paste(cold, collapse = ", "))),
            if (any(k$register == "KF-68")) "the deer find nothing to eat under more than 15 cm of snow (known flaw KF-68)")
  paste0(sprintf("%d known lines hold fewer values than the model reads (%s); for a value not given it keeps what was there before, which is 0 in a single run.",
                 nrow(k), paste(unique(k$file), collapse = ", ")),
         if (length(acts)) paste0(" What counts in a run with the shipped switches: ", paste(acts, collapse = "; "), "."))
}

# What .sv_check_parm_lines() found, as texts: `message` always (what was walked,
# the known lines, what was not walked), `short` for a warning on all other short
# lines, or NULL, `known_list`, a line for each known one, or NULL, and
# `complete`: something was read, no file was missing and none was left part way
.sv_rc_say <- function(x) {
  walked <- attr(x, "walked")
  row    <- .sv_rc_known(x)
  known  <- ! is.na(row)
  k      <- .SV_RC_KNOWN[row[known], ]
  unread <- x$kind == "not followed"
  short  <- x[! known & ! unread, ]
  # after a line that ran on into the next, the rest of that file is out of
  # step: say the first such line and count those that follow from it
  first  <- vapply(split(seq_len(nrow(short)), short$file), function(i) {
    ran_on <- i[short$kind[i] == "next line"]
    if (length(ran_on)) ran_on[1] else i[length(i)]
  }, 0L)
  after  <- seq_len(nrow(short)) > first[short$file]
  rest   <- table(short$file[after])
  one    <- sprintf("  %s line %d, %s: holds %d, the model reads %d%s%s", short$file, short$line, short$item, short$holds, short$reads,
                    ifelse(is.na(short$place), "", sprintf(" (empty: place %s)", short$place)),
                    ifelse(seq_len(nrow(short)) %in% first & short$file %in% names(rest),
                           sprintf(" (%d more short lines in this file may follow from it)", as.integer(rest[short$file])), ""))
  said   <- unlist(lapply(names(.SV_RC_THEN), function(kind) {
    i <- short$kind == kind & ! after
    if (any(i)) c(.SV_RC_THEN[[kind]], one[i])
  }))
  list(
    complete   = sum(walked$reads) > 0 && ! any(unread) && ! length(attr(x, "absent")),
    message    = paste(c(
      sprintf("parameter lines: %d reads in %d files followed, %s.", as.integer(sum(walked$reads)), NROW(walked),
              if (nrow(short)) "new short lines found (see the warning)" else if (sum(walked$reads) == 0) "so nothing is known of them" else "no new short line"),
      if (any(known)) paste(.sv_rc_say_known(k), "sv_validate_deck() lists them."),
      if (any(unread)) paste0("Not followed to the end: ", paste0(x$file[unread], " (", x$item[unread], ")", collapse = "; "), "."),
      if (length(attr(x, "absent"))) paste0("Not in the deck, so not counted: ", paste(attr(x, "absent"), collapse = ", "), "."),
      paste0("Not checked: ", .SV_RC_NOT_CHECKED, ".")), collapse = "\n"),
    short      = if (length(said)) paste(c("the parameter files hold lines with fewer values than the model reads from them. The run goes on, and no file was changed.",
                                           said), collapse = "\n"),
    known_list = if (any(known)) paste(sprintf("  %s line %d, %s: holds %d of %d; %s%s", k$file, x$line[known], k$item, x$holds[known], x$reads[known], k$means,
                                               ifelse(k$register == "-", "", sprintf(" (%s)", k$register))), collapse = "\n"))
}

# Last step of sv_prepare_run(): one message, and one warning if a short line is
# not a known one. Returns both for the run's manifest: ASCII, on one line, since
# a blank line there would begin a second record. A fault must not stop a run.
.sv_warn_parm_lines <- function(parm_dir) {
  said <- tryCatch(.sv_rc_say(.sv_check_parm_lines(parm_dir)),
                   error = function(e) list(message = paste("parameter lines not checked:", conditionMessage(e))))
  message(said$message)
  if (! is.null(said$short)) warning(said$short, call. = FALSE)
  text <- paste(c(said$message, if (! is.null(said$short)) paste("WARNING:", said$short)), collapse = " ")
  invisible(trimws(gsub("[[:space:]]+", " ", iconv(text, to = "ASCII", sub = "?"))))
}
