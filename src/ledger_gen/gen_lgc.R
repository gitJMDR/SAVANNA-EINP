# gen_lgc.R -- generate the ledgers' Fortran and column dictionaries
# (tickets A-13 and A-14; notes/153, notes/154)
#
# Reads the three item tables (lgc_items.spec for carbon, lgn_items.spec for
# nitrogen, lgw_items.spec for water; one line per ledger column or family of
# columns) and the four hand-written parts in parts/, and writes:
#   ledger.f       = parts/ledger_a.f + generated routines + parts/ledger_b.f
#                    (generated: lgctab, the item table; lgcacs, the account
#                    layout; lgchdr, the three header lines; lgcnfm, the map
#                    from a carbon family to its nitrogen family)
#   lgc.inc        = parts/lgc_head.inc + item-code parameters + parts/lgc_tail.inc
#   items.csv      = the carbon item table as data (code,name,kind,src,dst,xc,cv,pw),
#                    unchanged from A-13 (columns_c.csv supersedes it for new code)
#   columns_c.csv, columns_n.csv, columns_w.csv
#                  = one row per output column of ledger_c.out, ledger_n.out and
#                    ledger_w.out, in file order: the column dictionaries,
#                    with (since A-LGH) the mapping between columns: each stock
#                    column's pool and functional group, each item's source
#                    and destination stock columns, each total's stock columns
# The item codes, the item table, the headers written by lgchdr and the
# dictionaries all come from the same specs and account tables below, so
# they cannot disagree.
#
# Usage (from the repo root, in PowerShell or cmd, not MSYS bash):
#   Rscript src/ledger_gen/gen_lgc.R              # writes into a new temp folder
#   Rscript src/ledger_gen/gen_lgc.R <out folder> # writes into <out folder>
#   Rscript src/ledger_gen/gen_lgc.R --write      # overwrites src/ver5c/ledger.f,
#                                                 # src/ver5c/lgc.inc, items.csv
#                                                 # and columns_*.csv in this folder
# The inputs are always read from the folder this script is in. Without
# --write the script never touches src/ver5c/.
#
# All files are written with LF line endings and a final newline.



# Setup --------------------------------------------------------------------

# routine numbers of the brackets (BR_<name> columns; the _RT columns print
# these numbers). An account prints a BR column for each routine it brackets.
ROUTINES <- c("consume", "producer", "hrbshoot", "wdestab", "treepop", "decomp",
              "bupdate", "nupdate", "vegmgmt", "fireresp", "woodycvr", "ndvi",
              "pnuptake", "ptmpvars", "excesspn", "swupdate", "nleach",
              "diffusemin", "water", "watertable", "rediswater", "fertilise")

ROUTINE_DESC <- c(
  consume    = "consume (herbivore intake; flows only)",
  producer   = "producer (photosynthesis, allocation, death flows)",
  hrbshoot   = "hrbshoot (seed rain, herb germination)",
  wdestab    = "wdestab (woody establishment, via wdyestabn and newplants)",
  treepop    = "treepop (woody death, extinction, resprouts)",
  decomp     = "decomp (litter inputs, decomposition, N gains and losses; whole cell)",
  bupdate    = "bupdate (applies the plant biomass flows)",
  nupdate    = "nupdate (applies the plant N flows; faeces and urine)",
  vegmgmt    = "vegmgmt cutting (off in the deck)",
  fireresp   = "fireresp (fire effects, facet transfer, cover recalculation; whole cell)",
  woodycvr   = "woodycvr (facet cover recalculation; whole cell)",
  ndvi       = "ndviread (NDVI forcing; off in the deck)",
  pnuptake   = "pnuptake (plant N uptake)",
  ptmpvars   = "ptmpvars (plant N:C ratios, N reset; both calls)",
  excesspn   = "excesspn (excess plant N to mineral N)",
  swupdate   = "swupdate (infiltration, transpiration, evaporation, drainage, diffusion)",
  nleach     = "nleach (mineral N leaching)",
  diffusemin = "diffusemin (mineral N diffusion between facets; whole cell)",
  water      = "water (snow, interception, surface partition; whole cell)",
  watertable = "water-table additions (Svland.f)",
  rediswater = "rediswater (lateral redistribution of runoff and drainage; landscape)",
  fertilise  = "vegmgmt fertilising (Mainprog.f, monthly; off in the deck)")

GROUPS      <- c("H", "S", "T")   # herb, shrub, tree
GROUP_DESC  <- c("herbaceous", "shrubs", "trees")

# Fortran declares item names character*12
NAME_MAX <- 12

# the accounts: pools, units, files, routines, totals
# ver: the row layout version written first in every row of the account's file
# (lgc_ver, set by lgcacs); ver_note, if given, is added to the ver key's
# description in the dictionary. Carbon is 2 from ticket C-5 (notes/210):
# INV1 and INV2 changed from xc 0 to xc -1. Carbon is 3 from ticket C-5b
# (notes/236): P_NET, P_RG and P_AV of shrubs and trees leave out the growth
# the canopy-cover brake and size-class caps refused (M-116). Carbon is 4 from
# ticket C-27 (notes/258): the new seedlings NS_* are booked as an external
# input (xc 0 to xc 1), and the woody litter credits are carbon at 0.4.
ACCOUNTS <- list(
  c = list(
    letter = "c", index = 1L, unit = 43L, file = "ledger_c.out", spec = "lgc_items.spec",
    unit_label = "g C/m2",
    ver = 4L,
    ver_note = paste("written from ticket C-27 on (notes/258); version 3 rows have the same columns,",
                     "but there the new seedlings NS_* had xc 0, so their carbon counted in MODEL as",
                     "created carbon, and the woody litter credits L_FW, L_CW, L_CR, FL_FW, FL_CW and",
                     "FL_CR were made at 0.5 of the biomass debited at 0.4;",
                     "version 3 was written from ticket C-5b on (notes/236); version 2 rows have the same columns",
                     "and coefficients, but there P_NET, P_RG and P_AV of shrubs and trees included",
                     "the growth the brake and caps refused (M-116), which counted in MODEL as",
                     "destroyed carbon; version 1 rows also had the invertebrate decay INV1 and",
                     "INV2 going to no pool (xc 0, not -1)"),
    plant = c("LF", "ST", "CW", "FR", "CR", "CN", "RS", "SD", "FS", "FT", "SB"),
    plant_desc = c("leaves (gbiom)", "stems and live wood (wood)", "coarse wood (woodcrs)",
                   "fine roots (root)", "coarse roots (rootcrs)", "herb crowns (crown)",
                   "reserves (rsrvs)", "standing dead (dedb)", "flowers and seeds (flowerseed)",
                   "fruit on the ground (fruit)", "seed bank (seedbank)"),
    soil = c("MET1", "MET2", "STR1", "STR2", "SOM1_1", "SOM1_2", "SOM2", "SOM3", "FBL", "CWL", "CRL"),
    soil_desc = c("metabolic litter, surface (smetcis 1)", "metabolic litter, soil (smetcis 2)",
                  "structural litter, surface (sstrcis 1)", "structural litter, soil (sstrcis 2)",
                  "active organic matter, surface (ssom1ci 1)", "active organic matter, soil (ssom1ci 2)",
                  "slow organic matter (ssom2ci)", "passive organic matter (ssom3ci)",
                  "dead fine branches (sfbrwdc 1)", "coarse wood litter (scrswdc 1)",
                  "dead coarse roots (scrswdc 2)"),
    orphan = "OR", orphan_desc = "orphan account: plant carbon in bins whose plant type slot is 0",
    node = character(0), groups = TRUE,
    cv = c(b = "0.4d0", c = "1.0d0"), cv_csv = c(b = "0.4", c = "1.0"),
    cv_desc = c(b = "model amount is biomass, x 0.4", c = "model amount is carbon, x 1"),
    fam_cv = "b",
    totals = c("PLANT", "SOIL", "SYS", "SYS_OR", "PLANT0", "SOIL0", "OR0"),
    totals_desc = c("plant carbon, active bins (sum of the plant stock columns)",
                    "litter and soil carbon (sum of the soil stock columns)",
                    "PLANT + SOIL", "PLANT + SOIL + OR",
                    "PLANT at the start of the step", "SOIL at the start of the step",
                    "OR at the start of the step"),
    routines = 1:12, nA = 11L, nB = 11L),
  n = list(
    letter = "n", index = 2L, unit = 44L, file = "ledger_n.out", spec = "lgn_items.spec",
    unit_label = "g N/m2", ver = 1L,
    plant = c("PN", "DN", "FSN", "FTN", "SBN"),
    plant_desc = c("live plant N (plantn)", "standing dead N (dedn)", "flower and seed N (flowerseedn)",
                   "fruit N (fruitn)", "seed bank N (seedbankn)"),
    soil = c("MIN1", "MIN2", "MIN3", "METN1", "METN2", "STRN1", "STRN2", "S1N1", "S1N2",
             "S2N", "S3N", "FBLN", "CWLN", "CRLN"),
    soil_desc = c("mineral N, surface litter layer (sminerl 1)", "mineral N, top soil layer (sminerl 2)",
                  "mineral N, lower soil layer (sminerl 3)",
                  "metabolic litter N, surface (smetabe 1)", "metabolic litter N, soil (smetabe 2)",
                  "structural litter N, surface (sstruce 1)", "structural litter N, soil (sstruce 2)",
                  "active organic N, surface (ssom1e 1)", "active organic N, soil (ssom1e 2)",
                  "slow organic N (ssom2e)", "passive organic N (ssom3e)",
                  "dead fine-branch N (sfbrwde 1)", "coarse wood litter N (scrswde 1)",
                  "dead coarse-root N (scrswde 2)"),
    orphan = "ORN", orphan_desc = "orphan account: plant N in bins whose plant type slot is 0",
    node = character(0), groups = TRUE,
    cv = c(n = "1.0d0"), cv_csv = c(n = "1.0"), cv_desc = c(n = "model amount is g N, x 1"),
    fam_cv = "n",
    totals = c("PLANT", "SOIL", "SYS", "SYS_OR", "PLANT0", "SOIL0", "OR0"),
    totals_desc = c("plant N, active bins (sum of the plant stock columns)",
                    "litter, organic and mineral soil N (sum of the soil stock columns)",
                    "PLANT + SOIL", "PLANT + SOIL + ORN",
                    "PLANT at the start of the step", "SOIL at the start of the step",
                    "ORN at the start of the step"),
    routines = c(1:15, 17L, 18L, 22L), nA = 5L, nB = 14L),
  w = list(
    letter = "w", index = 3L, unit = 45L, file = "ledger_w.out", spec = "lgw_items.spec",
    unit_label = "mm", ver = 1L,
    plant = character(0), plant_desc = character(0),
    soil = c("SW1", "SW2", "SW3", "SNOW", "FLOWIN"),
    soil_desc = c("soil water, layer 1 (swatr 1)", "soil water, layer 2 (swatr 2)",
                  "soil water, layer 3 (swatr 3)", "snowpack water (snowat)",
                  "lateral inflow in transit (flowinmm), set by rediswater, used by water next step"),
    orphan = NULL, node = "SURF",
    node_desc = "surface partition node (not a model variable; stock 0 by construction)",
    groups = FALSE,
    cv = c(w = "1.0d0"), cv_csv = c(w = "1.0"), cv_desc = c(w = "model amount is mm, x 1"),
    fam_cv = "w",
    totals = c("SOIL", "SURFACE", "SYS", "SOIL0", "SURFACE0"),
    totals_desc = c("soil water, layers 1-3", "snowpack + water in transit (SNOW + FLOWIN)",
                    "SOIL + SURFACE", "SOIL at the start of the step",
                    "SURFACE at the start of the step"),
    routines = c(10L, 11L, 16L, 19L, 20L, 21L), nA = 3L, nB = 2L)
)

# the pools each total sums (in the order of `totals`), and the totals that
# are taken at the start of the step (the stocks at the end of the previous
# step). Used only for the dictionaries' `sums` and `sums_at` columns.
ACCOUNTS$c$total_pools <- with(ACCOUNTS$c, list(
  PLANT = plant, SOIL = soil, SYS = c(plant, soil), SYS_OR = c(plant, soil, orphan),
  PLANT0 = plant, SOIL0 = soil, OR0 = orphan))
ACCOUNTS$n$total_pools <- with(ACCOUNTS$n, list(
  PLANT = plant, SOIL = soil, SYS = c(plant, soil), SYS_OR = c(plant, soil, orphan),
  PLANT0 = plant, SOIL0 = soil, OR0 = orphan))
ACCOUNTS$w$total_pools <- with(ACCOUNTS$w, list(
  SOIL = soil[1:3], SURFACE = soil[4:5], SYS = soil, SOIL0 = soil[1:3], SURFACE0 = soil[4:5]))
ACCOUNTS$c$start_totals <- c("PLANT0", "SOIL0", "OR0")
ACCOUNTS$n$start_totals <- c("PLANT0", "SOIL0", "OR0")
ACCOUNTS$w$start_totals <- c("SOIL0", "SURFACE0")
for (k in names(ACCOUNTS))
  if (! identical(names(ACCOUNTS[[k]]$total_pools), ACCOUNTS[[k]]$totals))
    stop("total_pools of account ", k, " does not name its totals in order")
for (k in names(ACCOUNTS))
  if (! (is.integer(ACCOUNTS[[k]]$ver) && length(ACCOUNTS[[k]]$ver) == 1L && ACCOUNTS[[k]]$ver >= 1L))
    stop("account ", k, " has no layout version (ver)")

# the pools of an account in pool-number order, and its counts
acct_pools <- function(a) {
  c(a$plant, a$soil, if (!is.null(a$orphan)) a$orphan, a$node)
}
acct_pool_desc <- function(a) {
  c(a$plant_desc, a$soil_desc, if (!is.null(a$orphan)) a$orphan_desc, if (length(a$node)) a$node_desc)
}
acct_np     <- function(a) length(acct_pools(a))
acct_nst    <- function(a) length(a$plant) * (if (a$groups) 3 else 1) + length(a$soil) + (!is.null(a$orphan))
acct_orphan <- function(a) if (is.null(a$orphan)) 0L else length(a$plant) + length(a$soil) + 1L
acct_node   <- function(a) if (length(a$node)) acct_np(a) else 0L
# the stock columns of a pool: one per functional group for a plant pool of an
# account split by group, none for the surface node, else the pool's own
acct_pool_cols <- function(a, p) {
  if (p %in% a$node) character(0)
  else if (a$groups && p %in% a$plant) paste0(p, "_", GROUPS)
  else p
}
# active pools: all but the orphan account (the node counts as active: its
# stock is 0, but items through it must enter UNB and CLOSE_A alike)
acct_nact   <- function(a) acct_np(a) - (!is.null(a$orphan))

# the two generated comment lines
COMMENT_PARAMS <- "c item codes (generated from src/ledger_gen/*_items.spec by gen_lgc.R)"
COMMENT_TABLE  <- c("c item table (generated from src/ledger_gen/*_items.spec by gen_lgc.R):",
                    "c   code, column name, kind, source pool, destination pool,",
                    "c   coefficient in MODEL's external-flux sum, conversion, pre-weighted,",
                    "c   account (1 carbon, 2 nitrogen, 3 water)")

KIND_DESC <- c(T = "transfer", D = "decrement", C = "increment", U = "unbooked change",
               F = "facet move", X = "external flux", I = "information")



# Functions ----------------------------------------------------------------

## Read a spec -------------------------------------------------------------

# Expand one account's spec into one row per ledger column (items) and one row
# per named item code (params: the code of the first column a spec line made).
# code0 is the number of columns of the accounts before this one. The spec's
# column meanings are documented at the top of each spec and in README.md.
read_spec <- function(spec_path, acct = ACCOUNTS$c, code0 = 0L) {
  # strip comments and blank lines
  lines <- readLines(spec_path, warn = FALSE)
  lines <- trimws(sub("#.*$", "", lines))
  lines <- lines[lines != ""]

  plant   <- acct$plant
  pools   <- acct_pools(acct)
  orphan  <- acct_orphan(acct)
  pdesc   <- acct_pool_desc(acct)

  # collect items and params as lists of rows, bound once at the end
  items  <- list()
  params <- list()
  pairs  <- list()
  # grp: the functional group (H, S, T) of a column made per group, else ""
  add_item <- function(name, kind, src, dst, xc, cv, pw, desc, grp = "") {
    items[[length(items) + 1]] <<- data.frame(name = name, kind = kind,
                                              src  = as.integer(src), dst = as.integer(dst),
                                              xc   = as.numeric(xc),  cv  = cv,
                                              pw   = as.integer(pw),  desc = desc,
                                              grp  = grp)
    code0 + length(items)
  }
  add_param <- function(param, code) {
    params[[length(params) + 1]] <<- data.frame(param = param, code = code)
  }

  for (line in lines) {
    # the description follows the first |
    parts <- strsplit(line, "|", fixed = TRUE)[[1]]
    desc  <- if (length(parts) > 1) trimws(paste(parts[-1], collapse = "|")) else ""
    tok   <- strsplit(trimws(parts[1]), "[[:space:]]+")[[1]]

    if (tok[1] == "NPAIR") {
      # NPAIR <carbon family param> <this account's family param> <its PN param or ->:
      # the family booked beside the carbon family at the same save-and-difference site
      if (length(tok) != 4) stop("NPAIR line does not have 4 fields: ", line)
      pairs[[length(pairs) + 1]] <- data.frame(cfam = tok[2], fam = tok[3], pn = tok[4])
      next
    }

    if (tok[1] == "FAM") {
      # one column per plant pool: kind U books an unbooked change to pool p;
      # kind O moves pool p to the orphan account (written as kind T).
      # An optional fifth field is the xc of a kind U family (default 0):
      # NS is booked as an external input (xc 1) from ticket C-27 (notes/258)
      param <- tok[2]; prefix <- tok[3]; kind <- tok[4]
      if (length(tok) > 5 || (length(tok) == 5 && kind != "U"))
        stop("FAM line has an xc field for a kind other than U, or too many fields: ", line)
      fxc <- if (length(tok) == 5) as.numeric(tok[5]) else 0
      if (is.na(fxc)) stop("FAM line's xc field is not a number: ", line)
      codes <- integer(0)
      for (p in seq_along(plant)) {
        nm <- paste0(prefix, "_", plant[p])
        d  <- paste0(desc, ": ", pdesc[p])
        codes <- c(codes,
                   if (kind == "U") add_item(nm, "U", 0, p, fxc, acct$fam_cv, 0, d)
                   else             add_item(nm, "T", p, orphan, 0, acct$fam_cv, 0, d))
      }
      add_param(param, codes[1])
      next
    }

    if (tok[1] == "FAMTS") {
      # one facet-move column per pool except the orphan account (and node);
      # carbon: plant pools are biomass, the rest carbon
      param <- tok[2]; prefix <- tok[3]
      codes <- integer(0)
      nfam  <- length(plant) + length(acct$soil)
      for (p in seq_len(nfam)) {
        cv <- if (acct$letter == "c") (if (p <= length(plant)) "b" else "c") else acct$fam_cv
        codes <- c(codes, add_item(paste0(prefix, "_", pools[p]), "F", 0, p, 0, cv, 0,
                                   paste0(desc, ": ", pdesc[p])))
      }
      add_param(param, codes[1])
      next
    }

    if (tok[1] == "FAMW") {
      # one unbooked-change column per stock pool (water: cover change), pre-weighted
      param <- tok[2]; prefix <- tok[3]
      codes <- integer(0)
      for (p in seq_along(acct$soil)) {
        codes <- c(codes, add_item(paste0(prefix, "_", pools[p]), "U", 0, p, 0, acct$fam_cv, 1,
                                   paste0(desc, ": ", pdesc[p])))
      }
      add_param(param, codes[1])
      next
    }

    if (tok[1] == "PN") {
      # two information columns, the positive and the negative part
      param <- tok[2]; prefix <- tok[3]
      code <- add_item(paste0(prefix, "_POS"), "I", 0, 0, 0, acct$fam_cv, 0,
                       paste0(desc, ": sum of the positive changes"))
      add_item(paste0(prefix, "_NEG"), "I", 0, 0, 0, acct$fam_cv, 0,
               paste0(desc, ": sum of the negative changes"))
      add_param(param, code)
      next
    }

    # an ordinary line: param name kind src dst xc cv pw g
    if (length(tok) != 9) stop("spec line does not have 9 fields: ", line)
    param <- tok[1]; name <- tok[2]; kind <- tok[3]; src <- tok[4]; dst <- tok[5]
    xc    <- tok[6]; cv   <- tok[7]; pw   <- tok[8]; g   <- tok[9]
    if (!cv %in% names(acct$cv)) stop("conversion '", cv, "' not known in account ", acct$letter, ": ", line)
    if (!kind %in% names(KIND_DESC)) stop("unknown kind: ", line)
    if (as.integer(src) > length(pools) || as.integer(dst) > length(pools)) stop("pool out of range: ", line)
    if (g == "1") {
      # one column per functional group
      codes <- vapply(seq_along(GROUPS), function(k)
        add_item(paste0(name, "_", GROUPS[k]), kind, src, dst, xc, cv, pw,
                 paste0(desc, ", ", GROUP_DESC[k]), GROUPS[k]), integer(1))
      first <- codes[[1]]
    } else {
      first <- add_item(name, kind, src, dst, xc, cv, pw, desc)
    }
    # "-" means the column gets no named code
    if (param != "-") add_param(param, first)
  }

  df_items  <- do.call(rbind, items)
  df_items  <- cbind(code = code0 + seq_len(nrow(df_items)), df_items)
  df_params <- do.call(rbind, params)

  if (any(nchar(df_items$name) > NAME_MAX)) stop("item name longer than ", NAME_MAX, " characters")
  if (anyDuplicated(df_items$name))         stop("duplicate item name in ", spec_path)
  df_pairs <- if (length(pairs)) do.call(rbind, pairs) else
                data.frame(cfam = character(0), fam = character(0), pn = character(0))
  if (!all(c(df_pairs$fam, setdiff(df_pairs$pn, "-")) %in% df_params$param))
    stop("NPAIR names a family that the spec does not declare: ", spec_path)

  list(items = df_items, params = df_params, pairs = df_pairs)
}

# all three accounts, codes running on from one account to the next
read_specs <- function(gen_dir) {
  out   <- list()
  code0 <- 0L
  for (k in names(ACCOUNTS)) {
    s <- read_spec(file.path(gen_dir, ACCOUNTS[[k]]$spec), ACCOUNTS[[k]], code0)
    s$items$acct <- ACCOUNTS[[k]]$index
    out[[k]] <- s
    code0 <- code0 + nrow(s$items)
  }
  all_params <- do.call(rbind, lapply(out, `[[`, "params"))
  if (anyDuplicated(all_params$param)) stop("duplicate item code name across specs: ",
                                            paste(all_params$param[duplicated(all_params$param)], collapse = ", "))
  out
}


## The column dictionary of one account ----------------------------------

# one row per output column, in file order; the header written by lgchdr is
# the name column joined by commas
build_columns <- function(acct, spec) {
  ul   <- acct$unit_label
  area <- if (acct$letter == "w") "as mm over the simulated area (landscape row) or over the cell (hand-budget rows)" else
            "per m2 of simulated area (landscape row) or of the cell (hand-budget rows)"
  rows <- list()
  # the last six fields map the columns onto each other (A-LGH): a stock
  # column's pool and functional group; the stock columns an item's source and
  # destination pool stand for ("+" between them: their sum); the stock
  # columns a total sums, and whether at the end of this step or the previous
  add <- function(name, group, desc, unit = "", code = NA_integer_, kind = "", src = "", dst = "",
                  xc = NA_real_, conversion = "", weighted = "", pool = "", plant_group = "",
                  src_cols = "", dst_cols = "", sums = "", sums_at = "") {
    rows[[length(rows) + 1]] <<- data.frame(name = name, group = group, code = code, kind = kind,
                                            src_pool = src, dst_pool = dst, xc = xc,
                                            conversion = conversion, weighted = weighted,
                                            unit = unit, description = desc, pool = pool,
                                            plant_group = plant_group, src_cols = src_cols,
                                            dst_cols = dst_cols, sums = sums, sums_at = sums_at)
  }
  pools <- acct_pools(acct)
  pname <- function(p) if (p == 0) "" else pools[p]
  # the stock columns an item's pool p stands for: the group's own column for
  # an item made per group on a plant pool, else every column of the pool
  pcols <- function(p, grp) {
    if (p == 0) return("")
    if (nzchar(grp) && acct$groups && pools[p] %in% acct$plant) return(paste0(pools[p], "_", grp))
    paste(acct_pool_cols(acct, pools[p]), collapse = "+")
  }

  # keys
  add("ver", "key", paste0("ledger file version (", acct$ver, ")",
                           if (is.null(acct$ver_note)) "" else paste0(": ", acct$ver_note)))
  add("year", "key", "calendar year (nyear)")
  add("month", "key", "month 1-12")
  add("week", "key", "sub-step of the month (ntim), 1-ndtmn; 0 in the step-0 rows")
  add("step", "key", "weekly step counter since the run start; 0 = opening stocks, no flows")
  add("scope", "key", "0 = landscape row; k = k-th hand-budget cell (1 = the deck's diagnostic cell)")
  add("cell", "key", "model cell index (0 for the landscape row)")
  add("row", "key", "map row in the deck's numbering (irowcol, as nrdiag in spacedat*.prm); 0 for the landscape")
  add("col", "key", "map column in the deck's numbering; 0 for the landscape")
  add("facet", "key", "1-3 = a facet row of the cell (1 open, 2 tree, 3 shrub); 0 = the cell or the landscape")
  add("cover", "cover", "facet cover x sub-area cover of a facet row (cvrfac x subcvr, at the end of the step); sub-area cover for a cell row; 1 for the landscape", "fraction")

  # stocks
  if (acct$groups) {
    for (g in seq_along(GROUPS)) for (p in seq_along(acct$plant)) {
      add(paste0(acct$plant[p], "_", GROUPS[g]), "stock",
          paste0(acct$plant_desc[p], ", ", GROUP_DESC[g], ", at the end of the step, ", area), ul,
          pool = acct$plant[p], plant_group = GROUPS[g])
    }
  }
  wnote <- if (acct$letter == "w") " (depth x facet cover x sub-area cover)" else ""
  for (p in seq_along(acct$soil)) {
    add(acct$soil[p], "stock", paste0(acct$soil_desc[p], wnote, ", at the end of the step, ", area), ul,
        pool = acct$soil[p])
  }
  if (!is.null(acct$orphan)) add(acct$orphan, "stock", paste0(acct$orphan_desc, ", at the end of the step, ", area), ul,
                                 pool = acct$orphan)

  # totals
  for (k in seq_along(acct$totals)) {
    tt <- acct$totals[k]
    add(tt, "total", paste0(acct$totals_desc[k], ", ", area), ul,
        sums = paste(unlist(lapply(acct$total_pools[[tt]], function(p) acct_pool_cols(acct, p))), collapse = "+"),
        sums_at = if (tt %in% acct$start_totals) "end of the previous step" else "end of this step")
  }

  # items
  it <- spec$items
  for (i in seq_len(nrow(it))) {
    add(it$name[i], "item", paste0(it$desc[i], " [", KIND_DESC[[it$kind[i]]], "]"), ul,
        code = it$code[i], kind = it$kind[i], src = pname(it$src[i]), dst = pname(it$dst[i]),
        xc = it$xc[i], conversion = acct$cv_csv[[it$cv[i]]],
        weighted = if (it$pw[i] == 1) "already weighted" else
                     if (acct$letter == "w") "x facet cover x sub-area cover" else "x sub-area cover",
        plant_group = it$grp[i], src_cols = pcols(it$src[i], it$grp[i]),
        dst_cols = pcols(it$dst[i], it$grp[i]))
  }

  # residuals
  add("COMPLETE", "residual", "sum over pools of (stock change over the step - the change the routine brackets measured): 0 unless a pool changed outside every bracket", ul)
  add("COMPLETE_MAX", "residual", "largest |stock change - bracket-measured change| over the pools", ul)
  add("CLOSE", "residual", "sum over all pools of (stock change - the effect of every item): single-precision rounding of the model's own updates; a missed or wrong item shows here", ul)
  add("CLOSE_A", "residual", if (is.null(acct$orphan)) "CLOSE (this account has no orphan pool)" else "CLOSE over the active pools only (orphan account excluded)", ul)
  add("CLOSE_MAX", "residual", "largest |stock change - item effect| over the pools: sees an item booked on the wrong pool", ul)
  add("MODEL", "residual", "change of the active pools - sum of xc x item over the items: what the model creates (+) or destroys (-) with no external counterpart", ul)
  add("UNB", "residual", "sum of ua x item, ua = (+1 if the item adds to an active pool) - (1 if it takes from one) - xc: the itemised unbooked terms; MODEL = UNB + CLOSE_A", ul)

  # bracket residuals
  for (r in acct$routines) {
    add(paste0("BR_", ROUTINES[r]), "routine",
        paste0("bracket of ", ROUTINE_DESC[[ROUTINES[r]]], ": its measured change minus the items booked inside it, summed over pools"), ul)
  }

  # diagnostics and counters
  add("BR_MAX", "diagnostic", "largest |per-pool bracket residual| in the step", ul)
  add("BR_MAX_RT", "diagnostic", "routine number of BR_MAX (1-22, in the order of the BR_ list in notes/154)")
  add("BR_MAX_PL", "diagnostic", "pool number of BR_MAX")
  add("BR_ULP", "diagnostic", "largest per-pool bracket residual in half-spacings of the single-precision numbers involved: residual / (2**-24 x (pool size + amounts booked on it) + 2**-149 x conversion x weight per booking on it), the pool size being the sum of the magnitudes of its bins' values (bins of opposite sign would cancel in their sum); half the spacing near x is at most 2**-24 x |x| for a normal number and exactly 2**-150 for a subnormal one (|x| < 2**-126), and each booking carries two such roundings (its amount and the pool update)", "half-spacings")
  add("BR_ULP_RT", "diagnostic", "routine number of BR_ULP")
  add("BR_ULP_PL", "diagnostic", "pool number of BR_ULP")
  add("NNAN", "counter", "non-finite values met in this account's stock snapshots in the step", "count")
  add("NNANI", "counter", "non-finite item amounts met (not booked) in the step", "count")
  add("NBADLOC", "counter", "bookings at an unknown location, bracket nesting errors, bad plant groups in the step", "count")

  out <- do.call(rbind, rows)
  cbind(pos = seq_len(nrow(out)), out)
}


## Render the generated pieces ---------------------------------------------

# the item-code parameters (middle of lgc.inc)
render_params <- function(specs, cols) {
  n  <- vapply(specs, function(s) nrow(s$items), integer(1))
  pr <- do.call(rbind, lapply(specs, `[[`, "params"))
  # the longest data record: columns after the 10 integer keys
  nrv <- max(vapply(cols, function(x) nrow(x) - 10L, integer(1)))
  c(COMMENT_PARAMS,
    "      integer lgc_ni",
    sprintf("      parameter(lgc_ni=%d)", sum(n)),
    "      integer lgc_nic,lgc_nin,lgc_niw,lgc_nrvmx",
    sprintf("      parameter(lgc_nic=%d,lgc_nin=%d,lgc_niw=%d,lgc_nrvmx=%d)",
            n[["c"]], n[["n"]], n[["w"]], nrv),
    as.vector(rbind(sprintf("      integer lgc_%s", pr$param),
                    sprintf("      parameter(lgc_%s=%d)", pr$param, pr$code))))
}

# the item table: one call to lgcde per column
render_table <- function(specs) {
  body <- unlist(lapply(names(specs), function(k) {
    it <- specs[[k]]$items
    a  <- ACCOUNTS[[k]]
    sprintf("      call lgcde(%d,'%s','%s',%d,%d,%.1fd0,%s,%d,%d)",
            it$code, it$name, it$kind, it$src, it$dst, it$xc, a$cv[it$cv], it$pw, a$index)
  }))
  c("      subroutine lgctab",
    "      include 'arraysiz.inc'",
    "      include 'lgc.inc'",
    COMMENT_TABLE,
    body,
    "      return",
    "      end")
}

# the account layout
render_acs <- function(specs) {
  out <- c("      subroutine lgcacs",
           "c the layout of each account (generated from the account tables in gen_lgc.R)",
           "      include 'arraysiz.inc'",
           "      include 'lgc.inc'",
           "      integer a,r",
           "      do a=1,lgc_na",
           "        do r=1,lgc_nr",
           "          lgc_rm(r,a)=0",
           "          lgc_rta(r,a)=0",
           "        end do",
           "      end do")
  for (k in names(ACCOUNTS)) {
    a  <- ACCOUNTS[[k]]
    i  <- a$index
    it <- specs[[k]]$items
    out <- c(out,
             sprintf("c account %d: %s", i, a$file),
             sprintf("      lgc_unt(%d)=%d", i, a$unit),
             sprintf("      lgc_ver(%d)=%d", i, a$ver),
             sprintf("      lgc_npa(%d)=%d", i, acct_np(a)),
             sprintf("      lgc_nsta(%d)=%d", i, acct_nst(a)),
             sprintf("      lgc_npl(%d)=%d", i, length(a$plant)),
             sprintf("      lgc_nso(%d)=%d", i, length(a$soil)),
             sprintf("      lgc_nor(%d)=%d", i, acct_orphan(a)),
             sprintf("      lgc_nnd(%d)=%d", i, acct_node(a)),
             sprintf("      lgc_nact(%d)=%d", i, acct_nact(a)),
             sprintf("      lgc_nta(%d)=%d", i, a$nA),
             sprintf("      lgc_ntb(%d)=%d", i, a$nB),
             sprintf("      lgc_ia1(%d)=%d", i, min(it$code)),
             sprintf("      lgc_ia2(%d)=%d", i, max(it$code)),
             sprintf("      lgc_nrta(%d)=%d", i, length(a$routines)))
    for (j in seq_along(a$routines)) {
      out <- c(out, sprintf("      lgc_rta(%d,%d)=%d", j, i, a$routines[j]),
               sprintf("      lgc_rm(%d,%d)=1", a$routines[j], i))
    }
  }
  c(out, "      return", "      end")
}

# split a header into Fortran literal pieces of at most n characters
split_literal <- function(s, n = 60) {
  out <- character(0)
  while (nchar(s) > n) {
    out <- c(out, substr(s, 1, n))
    s   <- substr(s, n + 1, nchar(s))
  }
  c(out, s)
}

# the header lines: one write per piece, the last ends the record
render_hdr <- function(cols) {
  out <- c("      subroutine lgchdr(a)",
           "c the header line of account a (generated: the names are the column",
           "c dictionaries' name column, src/ledger_gen/columns_*.csv, in order)",
           "      include 'arraysiz.inc'",
           "      include 'lgc.inc'",
           "      integer a")
  for (k in names(ACCOUNTS)) {
    a   <- ACCOUNTS[[k]]
    hdr <- paste(cols[[k]]$name, collapse = ",")
    pcs <- split_literal(hdr)
    out <- c(out, sprintf("      if(a.eq.%d)then", a$index))
    for (j in seq_along(pcs)) {
      adv <- if (j < length(pcs)) ",advance='no'" else ""
      out <- c(out, sprintf("        write(%d,'(a)'%s)", a$unit, adv),
               sprintf("     -  '%s'", pcs[j]))
    }
    out <- c(out, "      end if")
  }
  c(out, "      return", "      end")
}

# the map from a carbon family (by its first code) to the nitrogen family and
# its positive/negative pair, for the shared save-and-difference sites
render_nfm <- function(specs) {
  pairs <- specs$n$pairs
  if (!all(pairs$cfam %in% specs$c$params$param)) stop("NPAIR names an unknown carbon family")
  out <- c("      subroutine lgcnfm(ifam,jfam,jpn)",
           "c the nitrogen family (jfam) and its _POS/_NEG pair (jpn) booked beside the",
           "c carbon family ifam at the same save-and-difference site (0 if none)",
           "      include 'arraysiz.inc'",
           "      include 'lgc.inc'",
           "      integer ifam,jfam,jpn",
           "      jfam=0",
           "      jpn=0")
  for (j in seq_len(nrow(pairs))) {
    jpn <- if (pairs$pn[j] == "-") "0" else paste0("lgc_", pairs$pn[j])
    out <- c(out, sprintf("      if(ifam.eq.lgc_%s)then", pairs$cfam[j]),
             sprintf("        jfam=lgc_%s", pairs$fam[j]),
             sprintf("        jpn=%s", jpn),
             "      end if")
  }
  c(out, "      return", "      end")
}

# the carbon item table as data (unchanged from A-13)
render_csv <- function(spec) {
  it <- spec$items
  c("code,name,kind,src,dst,xc,cv,pw",
    sprintf("%d,%s,%s,%d,%d,%s,%s,%d",
            it$code, it$name, it$kind, it$src, it$dst,
            sprintf("%g", it$xc), ifelse(it$cv == "b", "0.4", "1.0"), it$pw))
}

# a dictionary as csv text (quoted strings, numbers bare)
render_columns <- function(cols) {
  q <- function(x) ifelse(is.na(x) | x == "", "", paste0('"', gsub('"', '""', x), '"'))
  n <- function(x) ifelse(is.na(x), "", format(x, scientific = FALSE, trim = TRUE))
  c("pos,name,group,code,kind,src_pool,dst_pool,xc,conversion,weighted,unit,description,pool,plant_group,src_cols,dst_cols,sums,sums_at",
    paste(cols$pos, q(cols$name), q(cols$group), n(cols$code), q(cols$kind),
          q(cols$src_pool), q(cols$dst_pool), n(cols$xc), q(cols$conversion),
          q(cols$weighted), q(cols$unit), q(cols$description), q(cols$pool),
          q(cols$plant_group), q(cols$src_cols), q(cols$dst_cols), q(cols$sums),
          q(cols$sums_at), sep = ","))
}


## Assemble and write ------------------------------------------------------

# read a hand-written part as lines
read_part <- function(gen_dir, file) {
  readLines(file.path(gen_dir, "parts", file), warn = FALSE)
}

# all outputs, as character vectors of lines
build_outputs <- function(gen_dir) {
  specs <- read_specs(gen_dir)
  cols  <- lapply(names(ACCOUNTS), function(k) build_columns(ACCOUNTS[[k]], specs[[k]]))
  names(cols) <- names(ACCOUNTS)
  list(ledger.f      = c(read_part(gen_dir, "ledger_a.f"),
                         render_table(specs), "", "",
                         render_acs(specs), "", "",
                         render_hdr(cols), "", "",
                         render_nfm(specs), "", "",
                         read_part(gen_dir, "ledger_b.f")),
       lgc.inc       = c(read_part(gen_dir, "lgc_head.inc"), render_params(specs, cols),
                         read_part(gen_dir, "lgc_tail.inc")),
       items.csv     = render_csv(specs$c),
       columns_c.csv = render_columns(cols$c),
       columns_n.csv = render_columns(cols$n),
       columns_w.csv = render_columns(cols$w))
}

# write lines with LF endings and a final newline (binary connection, so
# Windows does not turn LF into CRLF)
write_lf <- function(lines, path) {
  con <- file(path, open = "wb")
  on.exit(close(con))
  writeLines(lines, con, sep = "\n", useBytes = TRUE)
}



# Run ----------------------------------------------------------------------

# only when called by Rscript, not when sourced
if (sys.nframe() == 0) {
  # locate this script's folder (the inputs live beside it)
  file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  gen_dir  <- normalizePath(dirname(sub("^--file=", "", file_arg[1])), winslash = "/")
  args     <- commandArgs(trailingOnly = TRUE)

  outputs <- build_outputs(gen_dir)

  if ("--write" %in% args) {
    # overwrite the committed generated files
    repo_root <- normalizePath(file.path(gen_dir, "..", ".."), winslash = "/")
    targets   <- c(ledger.f = file.path(repo_root, "src", "ver5c", "ledger.f"),
                   lgc.inc  = file.path(repo_root, "src", "ver5c", "lgc.inc"))
    for (f in setdiff(names(outputs), names(targets))) targets[[f]] <- file.path(gen_dir, f)
  } else {
    # write into the folder given, or a new temp folder
    out_dir <- setdiff(args, "--write")
    out_dir <- if (length(out_dir) > 0) out_dir[1] else tempfile("ledger_gen_")
    dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
    targets <- setNames(file.path(out_dir, names(outputs)), names(outputs))
  }

  for (f in names(outputs)) write_lf(outputs[[f]], targets[[f]])

  n_cols <- vapply(c("columns_c.csv", "columns_n.csv", "columns_w.csv"),
                   function(f) length(outputs[[f]]) - 1L, integer(1))
  cat("columns (carbon, nitrogen, water):", n_cols, "\n")
  cat("written to:\n")
  cat(paste0("  ", targets, "\n"), sep = "")
}
