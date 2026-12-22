# =============================================================================
# savanna_audit_ledger.R  --  the carbon, nitrogen and water audit ledgers
# (ledger_c.out, ledger_n.out, ledger_w.out; tickets A-13 and A-14,
# notes/153_A-13_carbon_ledger.md and notes/154_A-14_nitrogen_water_ledgers.md).
#
# The model writes these files only when a ledger.prm is in the run's parameter
# folder (sv_config(ledger = ...) puts one there). This file is the R surface:
#   sv_ledger_dictionary() : the column dictionary of an account
#   sv_read_ledger()       : one ledger file -> tibble, read strictly
#   sv_check_ledger()      : arithmetic checks from the printed columns alone
#   sv_ledger_budget()     : a pool-by-pool and a system budget for one scope
#                            and period, to be followed with a calculator
#   sv_ledger_annual()     : flows summed and stocks at year end, per year
# and the ledger.prm writer behind sv_config(ledger = ...).
#
# The column dictionaries (inst/extdata/ledger_columns_<a>.csv) are byte copies
# of the generated src/ledger_gen/columns_<a>.csv; test-ledger-audit.R keeps
# them identical. They describe each account's current layout version; the
# older versions still read are written as differences in .SV_LG_LEGACY
# (ticket C-5). Base R for the file I/O, as the other model-output readers.
# =============================================================================



# Accounts -----------------------------------------------------------------

.SV_LG_FILES <- c(c = "ledger_c.out", n = "ledger_n.out", w = "ledger_w.out")
.SV_LG_NAMES <- c(c = "carbon", n = "nitrogen", w = "water")
.SV_LG_KEYS  <- c("ver", "year", "month", "week", "step", "scope", "cell", "row",
                  "col", "facet")

# The pools of each account and which pools each total sums. Since A-LGH the
# dictionary states the mapping itself (each stock column's `pool`, each
# total's `sums`, each item's `src_cols` and `dst_cols`), and the layout is
# built from it; this table is kept as an independent second statement of the
# same layout, and of which pool is the orphan account (the dictionary does
# not mark it). It copies the ACCOUNTS table of src/ledger_gen/gen_lgc.R
# (also listed in src/ledger_gen/README.md, "Pools, by account");
# .sv_lg_layout() refuses a dictionary that disagrees with it in any stock
# column, total, item pool or mapping.
.sv_lg_account_table <- function() {
  c_plant <- c("LF", "ST", "CW", "FR", "CR", "CN", "RS", "SD", "FS", "FT", "SB")
  c_soil  <- c("MET1", "MET2", "STR1", "STR2", "SOM1_1", "SOM1_2", "SOM2", "SOM3",
               "FBL", "CWL", "CRL")
  n_plant <- c("PN", "DN", "FSN", "FTN", "SBN")
  n_soil  <- c("MIN1", "MIN2", "MIN3", "METN1", "METN2", "STRN1", "STRN2", "S1N1",
               "S1N2", "S2N", "S3N", "FBLN", "CWLN", "CRLN")
  w_soil  <- c("SW1", "SW2", "SW3")
  w_surf  <- c("SNOW", "FLOWIN")
  list(
    c = list(plant = c_plant, soil = c_soil, orphan = "OR", node = character(),
             groups = TRUE,
             totals = list(PLANT = c_plant, SOIL = c_soil, SYS = c(c_plant, c_soil),
                           SYS_OR = c(c_plant, c_soil, "OR")),
             starts = list(PLANT0 = c_plant, SOIL0 = c_soil, OR0 = "OR"),
             system = "SYS_OR"),
    n = list(plant = n_plant, soil = n_soil, orphan = "ORN", node = character(),
             groups = TRUE,
             totals = list(PLANT = n_plant, SOIL = n_soil, SYS = c(n_plant, n_soil),
                           SYS_OR = c(n_plant, n_soil, "ORN")),
             starts = list(PLANT0 = n_plant, SOIL0 = n_soil, OR0 = "ORN"),
             system = "SYS_OR"),
    w = list(plant = character(), soil = c(w_soil, w_surf), orphan = character(),
             node = "SURF", groups = FALSE,
             totals = list(SOIL = w_soil, SURFACE = w_surf, SYS = c(w_soil, w_surf)),
             starts = list(SOIL0 = w_soil, SURFACE0 = w_surf),
             system = "SYS"))
}

# item kinds (src/ledger_gen/README.md): which pool an item takes from (-1) and
# which it adds to (+1). X (external flux) and I (information) touch no pool.
.SV_LG_TAKES <- c("T", "D")
.SV_LG_ADDS  <- c("T", "C", "U", "F")
.SV_LG_KINDS <- c("T", "D", "C", "U", "F", "X", "I")

# the account letter, checked
.sv_lg_account <- function(account) {
  if (! is.character(account) || length(account) != 1L || ! account %in% names(.SV_LG_FILES))
    stop("account must be one of \"c\" (carbon), \"n\" (nitrogen) or \"w\" (water)",
         call. = FALSE)
  account
}



# Layout versions ----------------------------------------------------------

# The layout version each account's ledger is written with today: the `ver`
# key that begins every row (src/ledger_gen/gen_lgc.R, ACCOUNTS). The shipped
# dictionary describes this version.
.SV_LG_VER <- c(c = 4L, n = 1L, w = 1L)

# The older layouts the package still reads, written as their differences
# from the shipped dictionary: one row per item whose classing (xc) or
# description differed. The columns themselves (names, order, kinds, pools)
# are the same in every version; `ua` is derived from `xc` in .sv_lg_layout(),
# so it follows. A version that is neither the account's current one nor
# named here is refused. A later layout change adds its rows here.
#   carbon, version 1 (every ledger_c.out written before ticket C-5,
#   notes/210): invertebrate decay of structural litter (INV1, INV2) went to
#   no pool (M-200), so it counted in MODEL as destroyed carbon (xc 0); from
#   version 2 it is respired carbon (xc -1). The excess-reserve credit XRS_C
#   was the biomass amount, credited one for one (M-198); its classing is
#   the same in both versions, only its meaning in the file differs.
#   carbon, versions 1 and 2 (every ledger_c.out written before ticket C-5b,
#   notes/236): the net photosynthate, growth respiration and photosynthate
#   left for growth of shrubs and trees (P_NET, P_RG, P_AV, _S and _T)
#   included the wood and coarse-root growth the canopy-cover brake and
#   size-class caps refused (M-116), so it counted in MODEL as destroyed
#   carbon; from version 3 it is booked as never fixed. No item's classing
#   changed (xc as in the shipped dictionary): these rows put back only the
#   older descriptions, for all nine columns (the herbaceous ones too, whose
#   text changed with the shared wording).
.SV_LG_PRODUCER_OLD <- data.frame(
  name        = c("P_NET_H", "P_NET_S", "P_NET_T", "P_RG_H", "P_RG_S", "P_RG_T",
                  "P_AV_H", "P_AV_S", "P_AV_T"),
  xc          = c(1L, 1L, 1L, -1L, -1L, -1L, 0L, 0L, 0L),
  description = c("net daytime photosynthate (pstotdt, producer.f), herbaceous [external flux]",
                  "net daytime photosynthate (pstotdt, producer.f), shrubs [external flux]",
                  "net daytime photosynthate (pstotdt, producer.f), trees [external flux]",
                  "growth respiration (rgrowth, producer.f), herbaceous [external flux]",
                  "growth respiration (rgrowth, producer.f), shrubs [external flux]",
                  "growth respiration (rgrowth, producer.f), trees [external flux]",
                  "photosynthate left for growth (grt, producer.f), herbaceous [information]",
                  "photosynthate left for growth (grt, producer.f), shrubs [information]",
                  "photosynthate left for growth (grt, producer.f), trees [information]"),
  stringsAsFactors = FALSE)
#   carbon, versions 1 to 3 (every ledger_c.out written before ticket C-27,
#   notes/258): the new seedlings NS_* counted in MODEL as created carbon
#   (xc 0); from version 4 they are booked as an external input (xc 1). The
#   woody litter credits L_FW, L_CW, L_CR, FL_FW, FL_CW and FL_CR were made at
#   0.5 of the biomass debited at 0.4; from version 4 at 0.4. Their classing
#   is the same in every version; these rows put back the older descriptions.
.SV_LG_C27_OLD <- data.frame(
  name        = c(paste0("NS_", c("LF", "ST", "CW", "FR", "CR", "CN", "RS", "SD", "FS", "FT", "SB")),
                  "L_FW", "L_CW", "L_CR", "FL_FW", "FL_CW", "FL_CR"),
  xc          = c(rep(0L, 11), rep(0L, 6)),
  description = c(paste0("new seedlings made by newplants: ",
                         c("leaves (gbiom)", "stems and live wood (wood)", "coarse wood (woodcrs)",
                           "fine roots (root)", "coarse roots (rootcrs)", "herb crowns (crown)",
                           "reserves (rsrvs)", "standing dead (dedb)", "flowers and seeds (flowerseed)",
                           "fruit on the ground (fruit)", "seed bank (seedbank)"),
                         " [unbooked change]"),
                  "wood to dead fine branches, credit (decomp.f, x 0.5 of biomass) [increment]",
                  "coarse wood to coarse wood litter, credit (decomp.f, x 0.5) [increment]",
                  "coarse roots to dead coarse roots, credit (decomp.f, x 0.5) [increment]",
                  "fire: wood to dead fine branches, credit (x 0.5) [increment]",
                  "fire: coarse wood to coarse wood litter, credit (x 0.5) [increment]",
                  "fire: coarse roots to dead coarse roots, credit (x 0.5) [increment]"),
  stringsAsFactors = FALSE)
.SV_LG_LEGACY <- rbind(
  data.frame(
    account     = "c",
    ver         = 1L,
    name        = c("INV1", "INV2", "XRS_C"),
    xc          = c(0L, 0L, 0L),
    description = c("invertebrate decay of structural litter, surface; goes nowhere (M-200) [decrement]",
                    "invertebrate decay of structural litter, soil; goes nowhere (M-200) [decrement]",
                    "excess reserves, credit to metabolic litter as the model makes it (x 1) [increment]"),
    stringsAsFactors = FALSE),
  data.frame(account = "c", ver = 1L, .SV_LG_PRODUCER_OLD, stringsAsFactors = FALSE),
  data.frame(account = "c", ver = 2L, .SV_LG_PRODUCER_OLD, stringsAsFactors = FALSE),
  data.frame(account = "c", ver = 1L, .SV_LG_C27_OLD, stringsAsFactors = FALSE),
  data.frame(account = "c", ver = 2L, .SV_LG_C27_OLD, stringsAsFactors = FALSE),
  data.frame(account = "c", ver = 3L, .SV_LG_C27_OLD, stringsAsFactors = FALSE))

# the layout versions an account's ledger may carry, oldest first
.sv_lg_versions <- function(account) {
  sort(unique(c(.SV_LG_LEGACY$ver[.SV_LG_LEGACY$account == account], .SV_LG_VER[[account]])))
}

# a layout version of an account, checked (NULL: the current one)
.sv_lg_ver <- function(account, ver = NULL) {
  if (is.null(ver)) return(.SV_LG_VER[[account]])
  ok <- .sv_lg_versions(account)
  if (length(ver) != 1L || is.na(ver) || ! ver %in% ok)
    stop(sprintf("layout version %s is not one the package reads for the %s ledger (%s)",
                 paste(ver, collapse = ", "), .SV_LG_NAMES[[account]], paste(ok, collapse = " or ")),
         call. = FALSE)
  as.integer(ver)
}

# The layout version of a ledger tibble: its `ver` column, one version for
# every row, agreeing with the attribute the reader set (when there is one).
.sv_lg_ledger_ver <- function(ledger, account) {
  v  <- unique(ledger$ver)
  ok <- .sv_lg_versions(account)
  if (length(v) != 1L)
    stop("the ledger mixes layout versions (ver ", paste(sort(v), collapse = ", "),
         "); a ledger is read with one layout, so it is refused", call. = FALSE)
  if (is.na(v) || ! v %in% ok)
    stop(sprintf("the ledger's layout version (ver) is %s; the %s ledger is read in version %s only",
                 v, .SV_LG_NAMES[[account]], paste(ok, collapse = " or ")), call. = FALSE)
  at <- attr(ledger, "ledger_version")
  if (! is.null(at) && ! identical(as.integer(at), as.integer(v)))
    stop(sprintf("the ledger's ver column is %d but it was read as layout version %d; read the file again",
                 as.integer(v), as.integer(at)), call. = FALSE)
  as.integer(v)
}



# Dictionary and layout ----------------------------------------------------

.sv_lg_cache <- new.env(parent = emptyenv())

# the shipped dictionary file of an account
.sv_lg_dict_file <- function(account) {
  f <- system.file("extdata", sprintf("ledger_columns_%s.csv", account), package = "SAVANNA")
  if (! nzchar(f)) stop("the column dictionary ledger_columns_", account,
                        ".csv is not installed with the package", call. = FALSE)
  f
}

#' The column dictionary of an audit ledger
#'
#' Returns the dictionary of one ledger file (`ledger_c.out`, `ledger_n.out` or
#' `ledger_w.out`): one row per column, in file order, as generated with the
#' model's ledger code (`src/ledger_gen/columns_<a>.csv`; `notes/154` §4.4).
#'
#' @param x An account letter (`"c"`, `"n"` or `"w"`), or a ledger read by
#'   [sv_read_ledger()].
#' @return A tibble: `pos`, `name`, `group` (`key`, `cover`, `stock`, `total`,
#'   `item`, `residual`, `routine`, `diagnostic` or `counter`), `code` (the
#'   item code), `kind` (`T` transfer, `D` decrement, `C` increment, `U`
#'   unbooked change, `F` facet move, `X` external flux, `I` information),
#'   `src_pool`, `dst_pool`, `xc` (the item's coefficient in `MODEL`'s
#'   external-flux sum), `conversion`, `weighted`, `unit`, `description`. The
#'   item fields are `NA` for other groups. Then the mapping between columns
#'   (added in ticket A-LGH), from which a closure per pool or a total can be
#'   recomputed with the file and the dictionary alone:
#'   * `pool`: for a stock column, the pool it belongs to (`PN` for `PN_H`,
#'     `PN_S` and `PN_T`; the soil pools and the orphan account are their own
#'     column).
#'   * `plant_group`: `H`, `S` or `T` (herbs, shrubs, trees) for a stock
#'     column of a plant pool and for an item written once per functional
#'     group (the carbon items `P_*`, `G_*`, `R_*`, `REP_*`); else `NA`.
#'   * `src_cols`, `dst_cols`: for an item with a source (destination) pool,
#'     the stock columns that pool stands for, joined by `+` when the item
#'     moves their sum: an item made per group names its group's column
#'     (`G_LF_H` adds to `LF_H`), any other item on a plant pool names all
#'     three (`N_UPT2` adds to `PN_H+PN_S+PN_T`). Empty for the water
#'     account's surface node `SURF`, which has no stock column (stock 0).
#'   * `sums`: for a total, the stock columns it sums, joined by `+`;
#'     `sums_at`: `"end of this step"`, or `"end of the previous step"` for the
#'     start totals (`PLANT0`, `SOIL0`, `OR0`; water `SOIL0`, `SURFACE0`).
#'
#'   No nitrogen or water item is written per functional group, so a closure
#'   of one functional group's plant nitrogen cannot be made from the file:
#'   every nitrogen item on a plant pool moves the sum of its three columns.
#'
#' @section Layout versions: Every row of a ledger begins with its layout
#'   version, `ver`. The carbon ledger is written in version 4 since ticket
#'   C-27 (`notes/258`); the nitrogen and water ledgers are in version 1. The
#'   shipped dictionary describes the current version. An older version has
#'   the same columns, and differs only in how some items are classed or
#'   described: in a carbon ledger of version 1 (every file written before
#'   C-5, `notes/210`) the invertebrate decay of structural litter, `INV1`
#'   and `INV2`, went to no pool and counts in `MODEL` as destroyed carbon
#'   (`xc` 0), where from version 2 it is respired carbon (`xc` -1). In
#'   versions 1 and 2 (every file written before C-5b) `P_NET`, `P_RG` and
#'   `P_AV` of shrubs and trees included the wood and coarse-root growth the
#'   canopy-cover brake and size-class caps refused (M-116), which counted in
#'   `MODEL` as destroyed carbon; from version 3 it is booked as never fixed.
#'   No `xc` changed with version 3, only those items' descriptions, so a
#'   carbon residual from before and after C-5b are different quantities that
#'   the check cannot tell apart by version. In versions 1 to 3 (every file
#'   written before C-27) the new seedlings `NS_*` counted in `MODEL` as
#'   created carbon (`xc` 0); from version 4 they are an external input
#'   (`xc` 1). Version 4 also re-describes the woody litter credits `L_FW`,
#'   `L_CW`, `L_CR`, `FL_FW`, `FL_CW` and `FL_CR`, made at 0.4 of the biomass
#'   debited from C-27 on, at 0.5 before. The dictionary of a ledger
#'   read by [sv_read_ledger()] is that of its version, and
#'   [sv_check_ledger()], [sv_ledger_budget()] and [sv_ledger_annual()] use
#'   it.
#'
#' @param ver The layout version, when `x` is an account letter: `NULL` (the
#'   default) for the current one (carbon 3, nitrogen 1, water 1), or `1` or
#'   `2` for the carbon ledger's older layouts. When `x` is a ledger, its own version
#'   is used and `ver` must be `NULL` or the same.
#' @seealso [sv_read_ledger()]
#' @export
sv_ledger_dictionary <- function(x, ver = NULL) {
  account <- if (is.data.frame(x)) attr(x, "ledger_account") else x
  if (is.null(account))
    stop("x is not a ledger read by sv_read_ledger() (no account attribute); ",
         "pass the account letter instead", call. = FALSE)
  account <- .sv_lg_account(account)
  if (is.data.frame(x)) {
    v <- .sv_lg_ledger_ver(x, account)
    if (! is.null(ver) && ! identical(as.integer(ver), v))
      stop("ver = ", ver, " given for a ledger of layout version ", v, call. = FALSE)
    ver <- v
  }
  .sv_lg_layout(account, ver = .sv_lg_ver(account, ver))$dict
}

# The layout of an account, built once per session and version from the
# dictionary and the account table, and checked against each other: the stock
# columns and their pools, the totals, the items and their effect on each
# pool. An older layout version (`ver`) is the shipped dictionary with the
# rows of .SV_LG_LEGACY for that version put in, before anything is derived.
.sv_lg_layout <- function(account, file = NULL, ver = NULL) {
  ver <- .sv_lg_ver(account, ver)
  key <- paste0(account, ver)
  # a dictionary file other than the shipped one (tests) is never cached
  if (is.null(file) && ! is.null(.sv_lg_cache[[key]])) return(.sv_lg_cache[[key]])
  f <- file %||% .sv_lg_dict_file(account)
  d <- utils::read.csv(f, colClasses = "character", na.strings = character(),
                       check.names = FALSE)
  need <- c("pos", "name", "group", "code", "kind", "src_pool", "dst_pool", "xc",
            "conversion", "weighted", "unit", "description", "pool", "plant_group",
            "src_cols", "dst_cols", "sums", "sums_at")
  if (! identical(names(d), need))
    stop("the column dictionary ", basename(f), " does not have the columns ",
         paste(need, collapse = ","), call. = FALSE)
  # an older layout: its items' classing and description, from the legacy table
  leg <- .SV_LG_LEGACY[.SV_LG_LEGACY$account == account & .SV_LG_LEGACY$ver == ver, , drop = FALSE]
  if (nrow(leg)) {
    at <- match(leg$name, d$name)
    if (anyNA(at) || any(d$group[at] != "item"))
      stop("the legacy layout table names ", paste(leg$name[is.na(at) | d$group[at] != "item"], collapse = ", "),
           ", which the column dictionary ", basename(f), " does not hold as items", call. = FALSE)
    d$xc[at]          <- as.character(leg$xc)
    d$description[at] <- leg$description
  }
  blank <- function(v) ifelse(nzchar(v), v, NA_character_)
  dict <- tibble::tibble(pos = as.integer(d$pos), name = d$name, group = d$group,
                         code = as.integer(blank(d$code)), kind = blank(d$kind),
                         src_pool = blank(d$src_pool), dst_pool = blank(d$dst_pool),
                         xc = as.integer(blank(d$xc)), conversion = blank(d$conversion),
                         weighted = blank(d$weighted), unit = blank(d$unit),
                         description = d$description, pool = blank(d$pool),
                         plant_group = blank(d$plant_group), src_cols = blank(d$src_cols),
                         dst_cols = blank(d$dst_cols), sums = blank(d$sums),
                         sums_at = blank(d$sums_at))
  bad <- function(...) stop("ledger dictionary ", basename(f), ": ", ..., call. = FALSE)
  if (! identical(dict$pos, seq_len(nrow(dict)))) bad("pos is not 1, 2, ... in order")
  if (anyDuplicated(dict$name)) bad("duplicated column name ", dict$name[anyDuplicated(dict$name)])
  if (! identical(dict$name[seq_along(.SV_LG_KEYS)], .SV_LG_KEYS) ||
      any(dict$group[seq_along(.SV_LG_KEYS)] != "key") || sum(dict$group == "key") != length(.SV_LG_KEYS))
    bad("the first columns are not the keys ", paste(.SV_LG_KEYS, collapse = ","))

  acc   <- .sv_lg_account_table()[[account]]
  pools <- c(acc$plant, acc$soil, acc$orphan, acc$node)
  # the stock columns of each pool (none for the surface node)
  pool_cols <- lapply(pools, function(p) {
    if (p %in% acc$node) character()
    else if (acc$groups && p %in% acc$plant) paste0(p, c("_H", "_S", "_T"))
    else p
  })
  names(pool_cols) <- pools
  stock_cols <- dict$name[dict$group == "stock"]
  if (! setequal(stock_cols, unlist(pool_cols)) || anyDuplicated(unlist(pool_cols)))
    bad("its stock columns (", paste(stock_cols, collapse = ","), ") are not the pools ",
        "of the account table in R (", paste(unlist(pool_cols), collapse = ","), ")")
  total_cols <- dict$name[dict$group == "total"]
  if (! setequal(total_cols, c(names(acc$totals), names(acc$starts))))
    bad("its totals (", paste(total_cols, collapse = ","), ") are not those of the ",
        "account table in R")

  # the dictionary's own mapping (A-LGH) against the account table: each
  # mapping field only where it belongs, each stock column's pool and group,
  # each total's stock columns and step
  only_on <- list(pool = "stock", plant_group = c("stock", "item"), src_cols = "item",
                  dst_cols = "item", sums = "total", sums_at = "total")
  for (k in names(only_on)) {
    stray <- which(! is.na(dict[[k]]) & ! dict$group %in% only_on[[k]])
    if (length(stray)) bad("column ", dict$name[stray[1]], " (", dict$group[stray[1]], ") has a ", k,
                           " ('", dict[[k]][stray[1]], "'), which only a ", paste(only_on[[k]], collapse = " or "),
                           " column has")
  }
  st <- dict[dict$group == "stock", ]
  want_pool <- stats::setNames(rep(names(pool_cols), lengths(pool_cols)), unlist(pool_cols))[st$name]
  want_grp  <- ifelse(acc$groups & want_pool %in% acc$plant, sub("^.*_", "", st$name), NA_character_)
  wrong <- which(is.na(st$pool) | st$pool != want_pool | ! mapply(identical, st$plant_group, unname(want_grp)))
  if (length(wrong))
    bad("stock column ", st$name[wrong[1]], " is given pool '", st$pool[wrong[1]], "' and plant group '",
        st$plant_group[wrong[1]], "' where the account table in R has '", want_pool[[wrong[1]]], "' and '",
        want_grp[[wrong[1]]], "'")
  tt <- dict[dict$group == "total", ]
  want_sums <- vapply(tt$name, function(k) paste(unlist(pool_cols[c(acc$totals, acc$starts)[[k]]]),
                                                 collapse = "+"), "")
  want_at   <- ifelse(tt$name %in% names(acc$starts), "end of the previous step", "end of this step")
  wrong <- which(is.na(tt$sums) | tt$sums != want_sums | is.na(tt$sums_at) | tt$sums_at != want_at)
  if (length(wrong))
    bad("total ", tt$name[wrong[1]], " is given as the sum of '", tt$sums[wrong[1]], "' at the '",
        tt$sums_at[wrong[1]], "' where the account table in R has '", want_sums[[wrong[1]]], "' at the '",
        want_at[[wrong[1]]], "'")

  # stock column -> pool membership, from the dictionary's pool column (the
  # same as the account table's, checked above)
  P <- matrix(0, length(stock_cols), length(pools), dimnames = list(stock_cols, pools))
  P[cbind(match(st$name, stock_cols), match(st$pool, pools))] <- 1

  # items: kinds, pools and the effect matrix (items x pools)
  it <- dict[dict$group == "item", ]
  if (any(! it$kind %in% .SV_LG_KINDS)) bad("unknown item kind ", it$kind[! it$kind %in% .SV_LG_KINDS][1])
  if (anyNA(it$xc) || any(! it$xc %in% c(-1L, 0L, 1L))) bad("an item's xc is not -1, 0 or 1")
  has_src <- ! is.na(it$src_pool); has_dst <- ! is.na(it$dst_pool)
  want_src <- it$kind %in% .SV_LG_TAKES; want_dst <- it$kind %in% .SV_LG_ADDS
  wrong <- which(has_src != want_src | has_dst != want_dst)
  if (length(wrong))
    bad("item ", it$name[wrong[1]], " of kind ", it$kind[wrong[1]], " has source '",
        it$src_pool[wrong[1]], "' and destination '", it$dst_pool[wrong[1]],
        "', which the kind does not allow")
  unknown <- setdiff(c(it$src_pool[has_src], it$dst_pool[has_dst]), pools)
  if (length(unknown)) bad("item pool(s) ", paste(unknown, collapse = ","),
                           " are not pools of the account table in R")
  # an item's columns: its group's column for an item made per group on a plant
  # pool, else every column of the pool, joined by + (none for the node)
  bad_grp <- which(! is.na(it$plant_group) &
                     (! it$plant_group %in% c("H", "S", "T") | ! endsWith(it$name, paste0("_", it$plant_group))))
  if (length(bad_grp)) bad("item ", it$name[bad_grp[1]], " has plant group '", it$plant_group[bad_grp[1]],
                           "', which its name does not end with")
  item_cols <- function(p, g) {
    if (is.na(p)) return(NA_character_)
    if (! is.na(g) && acc$groups && p %in% acc$plant) return(paste0(p, "_", g))
    if (! length(pool_cols[[p]])) NA_character_ else paste(pool_cols[[p]], collapse = "+")
  }
  for (side in c("src", "dst")) {
    want <- mapply(item_cols, it[[paste0(side, "_pool")]], it$plant_group, USE.NAMES = FALSE)
    have <- it[[paste0(side, "_cols")]]
    wrong <- which(! mapply(identical, have, want))
    if (length(wrong))
      bad("item ", it$name[wrong[1]], " has ", side, "_cols '", have[wrong[1]], "' where its ", side,
          " pool ", it[[paste0(side, "_pool")]][wrong[1]], " stands for '", want[wrong[1]], "'")
  }
  E <- matrix(0, nrow(it), length(pools), dimnames = list(it$name, pools))
  for (i in which(has_src)) E[i, it$src_pool[i]] <- E[i, it$src_pool[i]] - 1
  for (i in which(has_dst)) E[i, it$dst_pool[i]] <- E[i, it$dst_pool[i]] + 1

  active <- setdiff(pools, acc$orphan)
  # ua (notes/153 s4.4): +1 if the item adds to an active pool, -1 if it takes
  # from one, minus xc
  ua <- (has_dst & it$dst_pool %in% active) - (has_src & it$src_pool %in% active) - it$xc
  names(ua) <- it$name
  xc <- stats::setNames(it$xc, it$name)

  res_cols  <- dict$name[dict$group == "residual"]
  sum_res   <- setdiff(res_cols, grep("_MAX$", res_cols, value = TRUE))
  lay <- list(account = account, ver = ver, dict = dict, acc = acc, pools = pools, active = active,
              pool_cols = pool_cols, stock_cols = stock_cols, P = P,
              total_cols = total_cols, items = it$name, item_kind = stats::setNames(it$kind, it$name),
              E = E, xc = xc, ua = ua,
              flow_cols = c(it$name, sum_res, dict$name[dict$group == "routine"]),
              counter_cols = dict$name[dict$group == "counter"],
              cover_col = dict$name[dict$group == "cover"],
              unit = unique(stats::na.omit(dict$unit[dict$group == "stock"])))
  if (is.null(file)) assign(key, lay, envir = .sv_lg_cache)
  lay
}



# Reader -------------------------------------------------------------------

# The ledger file of an account: the file itself, or ledger_<a>.out in a folder
# (a run's out/ or native/), or in the folder's native/ or out/ (a run folder).
.sv_lg_path <- function(path, account) {
  fn <- .SV_LG_FILES[[account]]
  if (! is.character(path) || length(path) != 1L) stop("path must be one file or folder", call. = FALSE)
  if (dir.exists(path)) {
    cand <- file.path(path, c(fn, file.path("native", fn), file.path("out", fn)))
    hit  <- cand[file.exists(cand)]
    if (! length(hit))
      stop(fn, " not found in ", path, " (nor in its native/ or out/). The model writes it ",
           "only when ledger.prm is in the run's parameter folder (sv_config(ledger = ...)), ",
           "and only for the accounts that file names", call. = FALSE)
    path <- hit[1]
  }
  if (! file.exists(path)) stop("ledger file not found: ", path, call. = FALSE)
  path
}

# stop with a header and up to five located problems
.sv_lg_refuse <- function(file, what, where) {
  n <- length(where)
  stop(sprintf("%s: %s in %d place(s); refusing to read it. First: %s", file, what, n,
               paste(utils::head(where, 5L), collapse = "; ")), call. = FALSE)
}

#' Read an audit ledger file
#'
#' Reads one of the audit ledgers the model writes when `ledger.prm` is in the
#' run's parameter folder (tickets A-13 and A-14; `notes/153`, `notes/154`):
#' `ledger_c.out` (carbon, g C/m²), `ledger_n.out` (nitrogen, g N/m²) or
#' `ledger_w.out` (water, mm). Switch the ledgers on with
#' `sv_config(ledger = TRUE)`.
#'
#' @section What the file holds: Comma-separated, one header line, then for
#'   each weekly step (step 0 holds the opening stocks and no flows) one
#'   landscape row (`scope = 0`: per m² of simulated area) and, for each
#'   hand-budget cell `k` (`scope = k`; 1 is the deck's diagnostic cell), one
#'   row per facet (`facet` 1 open, 2 tree, 3 shrub: the facet's share of the
#'   cell, not a density per m² of facet) and a cell row (`facet = 0`). Values
#'   are printed to 10 significant digits. Every column is described by
#'   [sv_ledger_dictionary()].
#'
#' @section Strict reading: These files are audit evidence, so the reader
#'   refuses anything it cannot read exactly, and never re-aligns or guesses:
#'   * the header must be exactly the dictionary's column names in order (the
#'     error names the first mismatch);
#'   * every row must have exactly one field per column;
#'   * every key must be a whole number and every other field a finite number
#'     (the error names the line of the file, the column and the text);
#'   * every step must hold the same rows as step 0: one landscape row and, for
#'     each hand-budget cell, its three facet rows and its cell row, with one
#'     date per step, steps numbered 0, 1, 2, ... in file order;
#'   * every row must carry the same layout version `ver`, one the package
#'     reads for the account: 1, 2 or 3 for carbon (3 since ticket C-5b), 1 for
#'     nitrogen and water. A file mixing versions is refused.
#'
#' @section Layout versions: A carbon ledger of version 1 (written before
#'   ticket C-5, `notes/210`) is read as before: its invertebrate decay
#'   `INV1`, `INV2` counts in `MODEL` as carbon that went to no pool. In
#'   version 2 it is respired carbon. A carbon ledger of version 1 or 2
#'   (written before ticket C-5b, `notes/236`) keeps its older descriptions
#'   of `P_NET`, `P_RG` and `P_AV`. The version is kept with the result
#'   (attribute `ledger_version`), and the checker, the budget and the annual
#'   table use the dictionary of that version (see [sv_ledger_dictionary()]).
#'
#' @param path A ledger file, or a folder holding `ledger_<account>.out` (a
#'   run's `out/` or `native/`, or a run folder).
#' @param account `"c"` (carbon, the default), `"n"` (nitrogen) or `"w"`
#'   (water).
#' @return A tibble with the file's columns, unrenamed: the ten keys as
#'   integers, every other column as double. Attributes `ledger_account`,
#'   `ledger_version` (the file's layout version) and `ledger_file`; the
#'   dictionary is [sv_ledger_dictionary()] of the result.
#' @examples
#' \dontrun{
#'   res <- sv_run(sv_config(horizon = 24, resolution = 500, ledger = TRUE))
#'   lc  <- sv_read_ledger(res$out_dir, "c")
#'   sv_check_ledger(lc)
#' }
#' @seealso [sv_check_ledger()], [sv_ledger_budget()], [sv_ledger_annual()],
#'   [sv_ledger_dictionary()]
#' @export
sv_read_ledger <- function(path, account = c("c", "n", "w")) {
  .sv_lg_read(path, .sv_lg_account(match.arg(account)))
}

# The reader. With excerpt = TRUE (tests: a few steps cut from a real file)
# the file may start at any step; every other rule holds, with its first step
# standing in for step 0.
.sv_lg_read <- function(path, account, excerpt = FALSE) {
  file    <- .sv_lg_path(path, account)
  lay     <- .sv_lg_layout(account)
  cols    <- lay$dict$name
  nc      <- length(cols)
  fname   <- basename(file)

  ln <- readLines(file, warn = FALSE)
  if (! length(ln)) stop(fname, " is empty: ", file, call. = FALSE)
  # count fields by separators, so an empty trailing field is still a field
  n_fields <- function(s) nchar(s) - nchar(gsub(",", "", s, fixed = TRUE)) + 1L

  # header: exactly the dictionary's names, in order
  hdr <- strsplit(ln[1], ",", fixed = TRUE)[[1]]
  if (n_fields(ln[1]) > length(hdr)) hdr <- c(hdr, rep("", n_fields(ln[1]) - length(hdr)))
  k <- seq_len(min(length(hdr), nc))
  mis <- which(hdr[k] != cols[k])
  if (length(mis)) {
    i <- mis[1]
    stop(sprintf(paste0("%s: the header does not match the column dictionary at column %d: ",
                        "expected '%s', found '%s' (header has %d columns, dictionary %d). ",
                        "The file was written by another build, or has been edited; it is not read."),
                 fname, i, cols[i], hdr[i], length(hdr), nc), call. = FALSE)
  }
  if (length(hdr) != nc)
    stop(sprintf(paste0("%s: the header has %d columns, the dictionary %d (the first %d agree; ",
                        "%s). The file was written by another build, or has been edited; it is not read."),
                 fname, length(hdr), nc, length(k),
                 if (length(hdr) > nc) paste0("extra: '", hdr[nc + 1L], "'")
                 else paste0("missing: '", cols[length(hdr) + 1L], "'")), call. = FALSE)
  body <- ln[-1L]
  if (! length(body)) stop(fname, " has a header and no rows: ", file, call. = FALSE)

  # every row: one field per column
  nf  <- n_fields(body)
  bad <- which(nf != nc)
  if (length(bad))
    .sv_lg_refuse(fname, sprintf("a row without exactly %d fields", nc),
                  sprintf("line %d has %d", bad + 1L, nf[bad]))

  # every field: a whole number (keys) or a finite number
  txt <- scan(text = body, what = "", sep = ",", quiet = TRUE, strip.white = TRUE,
              na.strings = character(), quote = "", comment.char = "",
              blank.lines.skip = FALSE)
  m <- matrix(txt, nrow = length(body), ncol = nc, byrow = TRUE, dimnames = list(NULL, cols))
  is_key <- cols %in% .SV_LG_KEYS
  key_ok <- grepl("^-?[0-9]+$", m[, is_key, drop = FALSE])
  num_rx <- "^[-+]?([0-9]+\\.?[0-9]*|\\.[0-9]+)([Ee][-+]?[0-9]+)?$"
  val_ok <- grepl(num_rx, m[, ! is_key, drop = FALSE])
  where_bad <- function(okv, sub) {
    idx <- which(! matrix(okv, nrow = length(body)), arr.ind = TRUE)
    idx <- idx[order(idx[, 1], idx[, 2]), , drop = FALSE]
    sprintf("line %d, column %s: '%s'", idx[, 1] + 1L, cols[sub][idx[, 2]],
            m[, sub, drop = FALSE][idx])
  }
  if (! all(key_ok))
    .sv_lg_refuse(fname, "a key that is not a whole number", where_bad(key_ok, which(is_key)))
  if (! all(val_ok)) {
    vals <- m[, ! is_key, drop = FALSE]
    nonfin <- grepl("^[-+]?(nan|inf|infinity)$", vals, ignore.case = TRUE)
    if (any(nonfin & ! val_ok))
      .sv_lg_refuse(fname, "a non-finite value (NaN or Infinity)",
                    where_bad(! nonfin, which(! is_key)))
    .sv_lg_refuse(fname, "a field that is not a number", where_bad(val_ok, which(! is_key)))
  }

  df <- as.data.frame(lapply(stats::setNames(cols, cols), function(cc)
    if (cc %in% .SV_LG_KEYS) as.integer(m[, cc]) else as.numeric(m[, cc])),
    check.names = FALSE)
  if (any(! is.finite(as.matrix(df[! is_key]))))         # e.g. 1E+999
    .sv_lg_refuse(fname, "a value that overflows a double", "a field beyond the range of a double")

  .sv_lg_check_rows(df, fname, excerpt, account)
  out <- tibble::as_tibble(df)
  attr(out, "ledger_account") <- account
  attr(out, "ledger_version") <- df$ver[1]
  attr(out, "ledger_file")    <- normalizePath(file, winslash = "/")
  out
}

# The row structure of a ledger: one layout version, one the account is read
# in, on every row; every step holds the rows of step 0, in the same order;
# step 0 has one landscape row and, per hand-budget cell, facets 1, 2, 3 and
# the cell row; one date per step; steps 0, 1, ... in file order.
.sv_lg_check_rows <- function(df, fname, excerpt, account) {
  fail <- function(...) stop(fname, ": ", ..., "; refusing to read it", call. = FALSE)
  ok_ver <- .sv_lg_versions(account)
  if (any(! df$ver %in% ok_ver))
    fail("layout version (ver) is not ", paste(ok_ver, collapse = " or "), " on line ",
         which(! df$ver %in% ok_ver)[1] + 1L)
  if (any(df$ver != df$ver[1]))
    fail("it mixes layout versions: line 2 is version ", df$ver[1], ", line ",
         which(df$ver != df$ver[1])[1] + 1L, " is version ", df$ver[df$ver != df$ver[1]][1])
  st <- df$step
  if (st[1] != 0L && ! excerpt) fail("the first row is step ", st[1], ", not step 0")
  jump <- which(diff(st) != 0L & diff(st) != 1L)
  if (length(jump)) fail("the steps are not 0, 1, 2, ... in file order (line ", jump[1] + 2L,
                         " is step ", st[jump[1] + 1L], " after step ", st[jump[1]], ")")
  sig <- paste(df$scope, df$cell, df$row, df$col, df$facet)
  s0  <- sig[st == st[1]]
  d0  <- df[st == st[1], , drop = FALSE]
  land <- d0$scope == 0L
  if (sum(land) != 1L || d0$facet[land] != 0L || d0$cell[land] != 0L)
    fail("step 0 does not hold exactly one landscape row (scope 0, facet 0, cell 0)")
  for (k in setdiff(unique(d0$scope), 0L)) {
    dk <- d0[d0$scope == k, , drop = FALSE]
    if (! identical(sort(dk$facet), 0:3) || length(unique(dk$cell)) != 1L)
      fail("hand-budget scope ", k, " in step 0 does not hold facets 1, 2, 3 and one cell row of one cell")
  }
  if (! identical(sort(unique(d0$scope)), 0:max(d0$scope)))
    fail("the hand-budget scopes in step 0 are not 1, 2, ... in order")
  # every step: the rows of step 0, in the same order
  by_step <- split(sig, st)
  n_rows  <- lengths(by_step)
  odd <- which(n_rows != length(s0) | ! vapply(by_step, identical, logical(1), s0))
  if (length(odd)) {
    s <- as.integer(names(by_step)[odd[1]])
    have <- by_step[[odd[1]]]
    miss <- setdiff(s0, have); extra <- setdiff(have, s0)
    fail(sprintf("step %d holds %d rows where step 0 holds %d%s%s%s (%d step(s) differ)",
                 s, length(have), length(s0),
                 if (length(miss)) paste0("; missing (scope cell row col facet): ", paste(miss, collapse = " | ")) else "",
                 if (length(extra)) paste0("; not in step 0: ", paste(extra, collapse = " | ")) else "",
                 if (! length(miss) && ! length(extra)) "; the same rows in another order or repeated" else "",
                 length(odd)))
  }
  date <- paste(df$year, df$month, df$week)
  nd   <- tapply(date, st, function(x) length(unique(x)))
  if (any(nd != 1L)) fail("step ", names(nd)[nd != 1L][1], " has more than one date")
  invisible(TRUE)
}

# a ledger tibble with its account: read it when given a path
.sv_lg_input <- function(ledger, account = NULL) {
  if (is.character(ledger)) return(sv_read_ledger(ledger, account %||% "c"))
  if (! is.data.frame(ledger)) stop("ledger must be a ledger from sv_read_ledger() or a path", call. = FALSE)
  a <- account %||% attr(ledger, "ledger_account")
  if (is.null(a))
    stop("the ledger has no account attribute (was it read by sv_read_ledger()?); give account = ",
         "\"c\", \"n\" or \"w\"", call. = FALSE)
  a <- .sv_lg_account(a)
  lay  <- .sv_lg_layout(a)
  miss <- setdiff(lay$dict$name, names(ledger))
  if (length(miss)) stop("the ledger lacks column(s) ", paste(utils::head(miss, 5), collapse = ", "),
                         " of the ", .SV_LG_NAMES[[a]], " dictionary", call. = FALSE)
  # the layout version travels with the ledger: from its ver column, which
  # must be one version, agreeing with what the reader recorded
  .sv_lg_check_complete(ledger)
  v <- .sv_lg_ledger_ver(ledger, a)
  attr(ledger, "ledger_account") <- a
  attr(ledger, "ledger_version") <- v
  ledger
}

# A ledger tibble handed to the checker, the budget or the annual table must
# hold, for each scope present, all its rows (the landscape row; a cell's three
# facets and its cell row) over one run of consecutive steps, the same for
# every row: a tibble filtered across a gap would otherwise be read as if the
# steps were adjacent.
.sv_lg_check_complete <- function(ledger) {
  fail <- function(...) stop("the ledger is not complete: ", ..., ". Filter whole steps (a run of consecutive ",
                             "steps) and whole scopes, or read the file again with sv_read_ledger()", call. = FALSE)
  if (! nrow(ledger)) fail("it has no rows")
  for (k in unique(ledger$scope)) {
    want <- if (k == 0L) 0L else 0:3
    have <- sort(unique(ledger$facet[ledger$scope == k]))
    if (! identical(as.integer(have), want)) fail("scope ", k, " holds facet(s) ", paste(have, collapse = ", "),
                                                  " where it needs ", paste(want, collapse = ", "))
  }
  by_row <- split(ledger$step, paste(ledger$scope, ledger$facet))
  ref <- sort(by_row[[1]])
  if (anyDuplicated(ref) || any(diff(ref) != 1L))
    fail("its steps are not consecutive (", paste(utils::head(setdiff(seq(min(ref), max(ref)), ref), 3), collapse = ", "),
         " missing) or repeated")
  same <- vapply(by_row, function(x) identical(sort(x), ref), logical(1))
  if (! all(same)) fail("scope and facet ", names(by_row)[! same][1], " hold other steps than ", names(by_row)[1])
  invisible(TRUE)
}



# Checks -------------------------------------------------------------------

# One comparison per row: discrepancy d, scale s (the sum of the magnitudes of
# the printed numbers that enter it) and the number of terms n. The tolerance
# is s * (print_rel + n * double epsilon): every printed value is within
# print_rel of its own magnitude of the number the model held, and the sums,
# in the model and here, add at most one double rounding per term.
.sv_lg_cmp <- function(check, rows, d, s, n, print_rel, column = NA_character_, tol = NULL,
                       n_cmp = 1L, n_bad = NULL) {
  if (is.null(tol)) tol <- s * (print_rel + n * .Machine$double.eps)
  # a comparison that cannot be made (NA or NaN on either side) is a failure
  if (is.null(n_bad)) n_bad <- as.integer(! ((abs(d) <= tol) %in% TRUE))
  data.frame(check = check, row = rows, d = d, s = s, tol = tol, column = column,
             n_cmp = n_cmp, n_bad = n_bad, stringsAsFactors = FALSE)
}

#' Check an audit ledger's arithmetic and its validity as an instrument
#'
#' Recomputes, from the printed columns of a ledger and its dictionary alone,
#' the identities the ledger must satisfy, for every scope, facet and step,
#' and compares them with the printed values; and checks the ledger's own
#' bracket diagnostic against a bound written before the runs. Both judge
#' whether the ledger is a valid instrument, not whether the model has a
#' fault. It classes nothing: an item the model books as created or destroyed
#' mass is arithmetic here, not a fault.
#'
#' @section The checks: Stock change dS(p) of a pool is its end stock in the
#'   step less its end stock in the previous step of the same scope and facet
#'   (plant pools summed over the functional groups `_H`, `_S`, `_T`; the
#'   water account's surface node `SURF` has stock 0). The effect of an item
#'   follows its kind in the dictionary: a transfer takes its amount from the
#'   source pool and adds it to the destination; a decrement takes; an
#'   increment, an unbooked change or a facet move adds (signed); an external
#'   flux or an information item has no effect (`notes/153` §4.4).
#'   * `continuity`: each start total of a step (`PLANT0`, `SOIL0`, `OR0`;
#'     water `SOIL0`, `SURFACE0`) equals the sum of its stock columns at the
#'     end of the previous step. (Summing the stock columns, not the printed
#'     end total, means a damaged stock also breaks continuity; the printed
#'     totals are checked by `totals`.)
#'   * `totals`: each end total (`PLANT`, `SOIL`, `SYS`, `SYS_OR`; water
#'     `SOIL`, `SURFACE`, `SYS`) equals the sum of its stock columns.
#'   * `closure_CLOSE`, `closure_CLOSE_A`, `closure_CLOSE_MAX`: the sum over
#'     all pools (over the active pools; the largest absolute value over the
#'     pools) of dS(p) less the effect of every item on p, against the printed
#'     `CLOSE` (`CLOSE_A`, `CLOSE_MAX`).
#'   * `rounding_pool`, `rounding_CLOSE`, `rounding_CLOSE_A` (ticket A-LGH
#'     part 3, `notes/160`): the size of those residuals. Every pool's
#'     residual (dS(p) less the effects on p; the largest is `CLOSE_MAX`), and
#'     the printed `CLOSE` and `CLOSE_A`, are at most `close_ulp`
#'     single-precision half-ulps of their scale: 2^-24 times the magnitudes
#'     of the start and end stocks and of every item effect on the pool (or
#'     the pools the sum runs over), plus 2^-149 (two subnormal half-spacings
#'     of 2^-150) per item booked on the pool and two more (the units of
#'     `BR_ULP`). The
#'     per-pool comparison also allows the print tolerance of its terms. A
#'     booking lost in the model, with the residuals printed to match, fails
#'     them while it passes the `closure_*` checks.
#'   * `model`: the change of the active pools (all but the orphan account)
#'     less the sum of `xc` x item over the items, against the printed `MODEL`.
#'     `xc` is that of the ledger's layout version (a carbon ledger of
#'     version 1 has `INV1`, `INV2` at 0, of versions 2 and 3 at -1; see
#'     [sv_ledger_dictionary()]), so a file is checked with the classing it
#'     was written with.
#'   * `facet_sum`: in each hand-budget cell, the cell row of every stock,
#'     total and item column equals the sum of its three facet rows. For every
#'     account the facet rows are the facets' shares of the cell (carbon and
#'     nitrogen per m² of cell; water as depth x the facet's cover x sub-area
#'     cover, `notes/154` §4.1), so the cell is their plain sum: no cover
#'     weight is applied here.
#'   * `counters`: `NNAN`, `NNANI` and `NBADLOC` are exactly 0.
#'   * `complete`: `COMPLETE` and `COMPLETE_MAX` are at most `complete_rel`
#'     times the row's system stock (`SYS_OR`; water `SYS`).
#'   * `bracket_ulp`: the printed `BR_ULP` (the step's largest per-pool bracket
#'     residual, in single-precision half-ulps of the pool's size plus the
#'     amounts booked on it) is at most `ulp_max`. On the landscape row it is
#'     the step's largest anywhere in the landscape (`notes/154` §6.5).
#'   * `mineralisation` (nitrogen only; ticket A-LGH, `notes/160`): the
#'     ledger's own mineralisation sums, which are information items booked on
#'     no pool, so that no other check sees them, against the items that are
#'     booked on the pools, in every row: `MIN_GROSS_L` equals the sum of the
#'     transfers from an organic soil pool into mineral N (the `_GM` columns
#'     and `N_INV1-2`), `MIN_IMM_L` the sum of the transfers from mineral N
#'     into an organic soil pool (the `_I` columns), and `MIN_NET_L`, the
#'     denominator of the nitrogen budget row, equals `MIN_GROSS_L` less
#'     `MIN_IMM_L` plus the unbooked changes of mineral N (`DTN_K*`, `DWN*_K`).
#'     The sets are taken from the dictionary by kind and pool. The first two
#'     are sums of the same amounts and are held to the print tolerance below;
#'     `MIN_NET_L` is the model's own single-precision change of mineral N for
#'     most decay steps, so it is allowed `mineral_rel` of its scale besides
#'     (the real ledgers reach 0.18 of it).
#'   * `size_CLOSE`, `size_pool_residual` (information only; `pass` and
#'     `n_fail` are `NA`): the largest absolute value, with its step, of the
#'     recomputed `CLOSE` and of the largest per-pool residual (dS(p) less the
#'     effects on p; `worst_column` names the pool). The notes give no bound
#'     for these stated per account and per scope in absolute units
#'     (`notes/153` §6.2 states one for the carbon landscape row only), so no
#'     verdict is attached here; their size relative to the rounding is
#'     judged by the `rounding_*` rows.
#'   * `finite` (ticket LEDGER-NAN): every non-key numeric column, whether
#'     a check uses it or not, holds finite values only. The row is present
#'     only when a ledger holds a non-finite value (`NaN`, `NA`, `Inf`,
#'     `-Inf`); the reader refuses those in a file, so it concerns a ledger
#'     altered or built in memory. It then fails in every scope that holds
#'     one, with `n_fail` the number of non-finite values and `worst_column`
#'     naming each column that holds one with its count, for example
#'     `"MODEL (1), UNB (2)"`. In every judged row a comparison that cannot be
#'     made (an `NA` or `NaN` on either side) counts as failed, so no judged
#'     row's `pass` is `NA`. The message gives the number of numeric fields
#'     looked at. A ledger tibble with a column that is not numeric (a
#'     column set to `NA` becomes logical) or a key column (`year`, `step`,
#'     `cell`, ...) holding a non-finite value is refused with an error, as a
#'     missing column or step is. Nothing changes for a ledger holding only
#'     finite numbers.
#'   The comparisons that need a previous step are made for steps 1 on.
#'
#' @section What the checks can and cannot see:
#'   * `MODEL` is the measurement, not a validity check: a large `MODEL`
#'     printed consistently with the stocks and items always passes `model`.
#'     So do the itemised unbooked terms.
#'   * The closure comparisons check that the printed `CLOSE`, `CLOSE_A` and
#'     `CLOSE_MAX` are those of the printed stocks and items. A ledger whose
#'     own residuals are large but consistently printed passes them; since
#'     A-LGH part 3 it fails the `rounding_*` rows. A lost booking of an item
#'     on a pool (an external input or output, a transfer, an increment,
#'     decrement, unbooked change or facet move) shows in `rounding_pool` if
#'     it is larger than the pool's tolerance in that step; a transfer between
#'     two active pools cancels in `CLOSE` and `CLOSE_A`.
#'   * The tolerance is per step and in proportion to the pool's size, so on
#'     a large pool with a small flux a large part of a week's flux can be
#'     lost unseen. On the 100 m baseline (B100_fix, landscape row) slow soil
#'     carbon `SOM3` (about 33,400 g C/m²) is allowed 0.255 g C/m² a step,
#'     about 12.2 g C/m² a year or 1.8 % of production if lost every step,
#'     and slow soil nitrogen `S3N` (about 1,770 g N/m²) 1.35e-2 g N/m² a
#'     step, 0.65 a year or 4.5 % of net mineralisation; every other active
#'     pool is allowed under 1 % of its denominator a year (the next are
#'     intermediate soil nitrogen `S2N` 0.8 % and `SOM2` 0.3 %; `notes/160`
#'     part 3). This does not weaken the budget rows' `MODEL`: no item with
#'     an outside counterpart (`xc` not 0) is booked on `SOM3` or `S3N`, and
#'     for those that are booked on a pool a loss below detection moves
#'     `MODEL` by less than 1e-3 of the nitrogen denominator and 3e-5 of the
#'     carbon one. A loss kept up over a run would show far sooner in the
#'     run's cumulative residual of the pool, which no check sums yet.
#'     An amount changed inside a routine with no item, or an item booked on
#'     the wrong pool, also shows in `bracket_ulp`, except on the water
#'     account's surface node `SURF`, which the brackets do not measure
#'     (`ledger.f` `lgccls`), so a lost booking on it is seen only by the
#'     `rounding_*` rows.
#'   * A lost booking of an item on no pool (kinds `X` and `I`, for example
#'     photosynthate `P_NET` or faeces nitrogen `N_FEC`) changes no stock and
#'     no residual; it moves `MODEL` and `UNB` together, and no check can see
#'     it from the file alone (except the nitrogen mineralisation sums,
#'     checked by `mineralisation`).
#'   * `COMPLETE` cannot be recomputed from the file (the bracket sums are not
#'     printed); `complete` only bounds the printed value, so a change outside
#'     every bracket is seen only through it.
#'   * A signed sum (`CLOSE`, `CLOSE_A`, `BR_<routine>`) cancels an amount
#'     booked on the wrong pool; `CLOSE_MAX`, `BR_MAX` and `BR_ULP` see it
#'     (`notes/154` §6.5).
#'   * An amount smaller than the clean runs' rounding (`CLOSE_MAX` up to about
#'     2e-3 g C, 1.2e-4 g N and 1.3e-5 mm per step, `BR_ULP` up to about 47) is
#'     invisible (`notes/154` §6.3, §6.5).
#'
#' @section Tolerances: A comparison passes when its discrepancy is at most
#'   `scale * (print_rel + n * .Machine$double.eps)`, where `scale` is the sum
#'   of the magnitudes of the printed numbers that enter it (each counted as
#'   often as it enters) and `n` their count. `print_rel = 5e-10` is half a unit
#'   in the tenth significant digit relative to the printed value, the
#'   rounding bound of the files' `es17.9e3` format (`notes/153` §4.2); the
#'   epsilon term allows one double rounding per term in each sum. The bound
#'   is strict: an arithmetic identity that holds in the model's double
#'   precision holds within it after printing. `complete_rel = 1e-9` is the
#'   bound written before the A-13 runs (`notes/153` §6.2,
#'   `runs/A4/logs/prediction.txt`); the measured values are below 1e-15 of
#'   the stock. `ulp_max = 64` is the `BR_ULP` bound written before the A-13
#'   runs (`notes/153` §6.2); clean runs reach about 13.5 for carbon, 47 for
#'   nitrogen (100 m) and 3 for water, the positive controls 1e6 or more
#'   (`notes/154` §6.3, §6.5). `mineral_rel = 2^-22` and `close_ulp = 64` are
#'   set from measurement rather than written before the runs (`notes/160`):
#'   over the four baseline ledgers of A-15 and A-LGH (every row of every
#'   step, three accounts) the largest per-pool residual is 8.5 half-ulps
#'   (0.13 of the bound) and the largest `CLOSE` 1.2 (0.02), while the
#'   positive controls with a booking lost reach 1.4e6 or more; 64 is also
#'   `BR_ULP`'s bound. None is to be loosened to make a check pass.
#'
#'   `n_compared` counts single comparisons (for `facet_sum`, cell rows times
#'   the columns compared in each); `n_fail` counts those outside tolerance.
#'
#' @param ledger A ledger from [sv_read_ledger()], or a path it accepts.
#' @param account The account, when `ledger` is a path (default `"c"`) or has
#'   lost its attribute.
#' @param print_rel Relative rounding bound of one printed value (default
#'   `5e-10`).
#' @param complete_rel Bound on `COMPLETE` relative to the system stock
#'   (default `1e-9`).
#' @param ulp_max Bound on the printed `BR_ULP`, in single-precision half-ulps
#'   (default `64`).
#' @param mineral_rel Allowance for single-precision rounding in the
#'   `MIN_NET_L` comparison of the `mineralisation` check, relative to the sum
#'   of the magnitudes of its terms (default `2^-22`, four half-ulps of single
#'   precision; set in A-LGH from the three A-15 baseline ledgers, whose
#'   largest discrepancy is 4.3e-8 of the scale, `notes/160`).
#' @param close_ulp Bound on the size of the closure residuals in the
#'   `rounding_*` checks, in single-precision half-ulps of their scale
#'   (default `64`; set in A-LGH part 3 from the baseline ledgers, whose
#'   largest is 8.5, `notes/160`). A single finite number above 0.
#' @return A tibble, one row per check and scope: `account, check, scope,
#'   n_compared, n_fail, max_abs` (the largest absolute discrepancy),
#'   `max_rel` (the largest discrepancy relative to its scale), and for the
#'   comparison with the largest discrepancy relative to its tolerance:
#'   `worst_step, worst_year, worst_month, worst_week, worst_facet,
#'   worst_column, worst_abs, worst_tol, worst_ratio` (discrepancy over
#'   tolerance), then `pass` (`NA` for the information rows `size_CLOSE`
#'   and `size_pool_residual` only, whose `worst_*` columns describe the
#'   largest absolute value). A message gives the counts, and the number of
#'   non-finite values among the numeric fields.
#' @seealso [sv_read_ledger()], [sv_ledger_budget()]
#' @export
sv_check_ledger <- function(ledger, account = NULL, print_rel = 5e-10, complete_rel = 1e-9,
                            ulp_max = 64, mineral_rel = 2^-22, close_ulp = 64) {
  stopifnot(is.numeric(print_rel), length(print_rel) == 1L, print_rel >= 0,
            is.numeric(complete_rel), length(complete_rel) == 1L, complete_rel >= 0,
            is.numeric(ulp_max), length(ulp_max) == 1L, ulp_max >= 0,
            is.numeric(mineral_rel), length(mineral_rel) == 1L, mineral_rel >= 0)
  # a bound of 0 would make a pool with nothing in it (scale 0, residual 0)
  # a comparison of 0 with 0, so it is refused rather than half-applied
  if (! is.numeric(close_ulp) || length(close_ulp) != 1L || ! is.finite(close_ulp) || close_ulp <= 0)
    stop("close_ulp must be a single finite number above 0 (a bound in single-precision half-ulps; ",
         "the default is 64)", call. = FALSE)
  if (is.data.frame(ledger)) .sv_lg_check_types(ledger)
  lg  <- .sv_lg_input(ledger, account)
  a   <- attr(lg, "ledger_account")
  lay <- .sv_lg_layout(a, ver = attr(lg, "ledger_version"))
  df  <- as.data.frame(lg)
  df  <- df[order(df$scope, df$facet, df$step), , drop = FALSE]
  rownames(df) <- NULL
  n   <- nrow(df)

  # the previous step of the same scope and facet
  prev <- c(NA_integer_, seq_len(n - 1L))
  same <- c(FALSE, df$scope[-1] == df$scope[-n] & df$facet[-1] == df$facet[-n] &
              df$step[-1] == df$step[-n] + 1L)
  prev[! same] <- NA_integer_
  i1 <- which(! is.na(prev)); i0 <- prev[i1]

  # 0. finite: the strict reader refuses a non-finite field, but a tibble
  # altered or built in memory can hold one (NaN, NA, Inf, -Inf), which would
  # turn comparisons into NA, or pass them against an infinite tolerance; so
  # every non-key numeric column is looked at, used by a check or not
  num_cols <- names(df)[! names(df) %in% .SV_LG_KEYS & vapply(df, is.numeric, logical(1))]
  nonfin   <- ! is.finite(as.matrix(df[num_cols]))
  n_nonfin <- sum(nonfin)
  out <- list()
  if (n_nonfin) {
    # per scope, the columns that hold one and how many, e.g. "MODEL (1), UNB (2)"
    scopes <- unique(df$scope)
    where  <- vapply(scopes, function(k) {
      nk <- colSums(nonfin[df$scope == k, , drop = FALSE])
      if (! any(nk > 0)) return("none")
      paste(sprintf("%s (%d)", num_cols[nk > 0], nk[nk > 0]), collapse = ", ")
    }, character(1))
    n_row <- rowSums(nonfin)
    out[[1]] <- .sv_lg_cmp("finite", seq_len(n), n_row, 0, 1, print_rel,
                           where[match(df$scope, scopes)], tol = rep(0, n),
                           n_cmp = length(num_cols), n_bad = as.integer(n_row))
  }

  S  <- as.matrix(df[lay$stock_cols])
  SP <- S %*% lay$P; SA <- abs(S) %*% lay$P               # pool stocks, magnitudes
  ns <- colSums(lay$P)                                    # stock columns per pool
  I  <- as.matrix(df[lay$items])
  EF <- I %*% lay$E; EA <- abs(I) %*% abs(lay$E)          # item effects per pool
  ni <- colSums(abs(lay$E))

  # 1. continuity: start totals of t against the stock columns at t - 1
  for (t0 in names(lay$acc$starts)) {
    pp <- lay$acc$starts[[t0]]
    rhs <- rowSums(SP[i0, pp, drop = FALSE]); lhs <- df[[t0]][i1]
    out[[length(out) + 1]] <- .sv_lg_cmp("continuity", i1, lhs - rhs,
      abs(lhs) + rowSums(SA[i0, pp, drop = FALSE]), 1 + sum(ns[pp]), print_rel, t0)
  }
  # 2. totals: end totals against their stock columns
  for (tt in names(lay$acc$totals)) {
    pp <- lay$acc$totals[[tt]]
    rhs <- rowSums(SP[, pp, drop = FALSE]); lhs <- df[[tt]]
    out[[length(out) + 1]] <- .sv_lg_cmp("totals", seq_len(n), lhs - rhs,
      abs(lhs) + rowSums(SA[, pp, drop = FALSE]), 1 + sum(ns[pp]), print_rel, tt)
  }
  # 3. closure: per pool, dS - item effects; summed, summed over active, max
  r  <- (SP[i1, , drop = FALSE] - SP[i0, , drop = FALSE]) - EF[i1, , drop = FALSE]
  sc <- SA[i1, , drop = FALSE] + SA[i0, , drop = FALSE] + EA[i1, , drop = FALSE]
  nt <- 2 * ns + ni
  act <- lay$active
  for (k in c("CLOSE", "CLOSE_A")) {
    pp  <- if (k == "CLOSE") lay$pools else act
    lhs <- df[[k]][i1]
    out[[length(out) + 1]] <- .sv_lg_cmp(paste0("closure_", k), i1, rowSums(r[, pp, drop = FALSE]) - lhs,
      rowSums(sc[, pp, drop = FALSE]) + abs(lhs), 1 + sum(nt[pp]), print_rel, k)
  }
  # the largest per-pool residual is off by at most the largest per-pool bound
  tol_p <- sweep(sc, 2, print_rel + nt * .Machine$double.eps, `*`)
  lhs   <- df$CLOSE_MAX[i1]
  rmax  <- apply(abs(r), 1, max)
  out[[length(out) + 1]] <- .sv_lg_cmp("closure_CLOSE_MAX", i1, rmax - lhs,
    apply(sc, 1, max) + abs(lhs), NA, print_rel, "CLOSE_MAX",
    tol = apply(tol_p, 1, max) + abs(lhs) * (print_rel + .Machine$double.eps))
  # 3b. rounding (A-LGH part 3): the closure residuals no larger than the
  # model's single-precision rounding can make them
  if (length(i1)) out <- c(out, .sv_lg_rounding(df, lay, i1, r, sc, nt, I, print_rel, close_ulp))
  # 4. MODEL: change of the active pools less the external fluxes
  dA  <- rowSums(SP[i1, act, drop = FALSE] - SP[i0, act, drop = FALSE])
  ext <- as.vector(I[i1, , drop = FALSE] %*% lay$xc)
  lhs <- df$MODEL[i1]
  out[[length(out) + 1]] <- .sv_lg_cmp("model", i1, dA - ext - lhs,
    rowSums(SA[i1, act, drop = FALSE] + SA[i0, act, drop = FALSE]) +
      as.vector(abs(I[i1, , drop = FALSE]) %*% abs(lay$xc)) + abs(lhs),
    1 + 2 * sum(ns[act]) + sum(lay$xc != 0), print_rel, "MODEL")
  # 5. facet sums: cell row = facet 1 + 2 + 3, stocks, totals and items
  fs <- .sv_lg_facet_sums(df, c(lay$stock_cols, lay$total_cols, lay$items), print_rel)
  if (! is.null(fs)) out[[length(out) + 1]] <- fs
  # 6. counters exactly 0; COMPLETE within complete_rel of the system stock
  for (k in lay$counter_cols)
    out[[length(out) + 1]] <- .sv_lg_cmp("counters", seq_len(n), df[[k]], abs(df[[k]]), 1,
                                         print_rel, k, tol = rep(0, n))
  sys <- abs(df[[lay$acc$system]])
  for (k in c("COMPLETE", "COMPLETE_MAX"))
    out[[length(out) + 1]] <- .sv_lg_cmp("complete", seq_len(n), df[[k]], sys, 1, print_rel, k,
                                         tol = complete_rel * sys)
  # 7. the printed bracket diagnostic against the bound written before the runs
  out[[length(out) + 1]] <- .sv_lg_cmp("bracket_ulp", seq_len(n), df$BR_ULP, abs(df$BR_ULP), 1, print_rel,
                                       sprintf("BR_ULP (routine %d, pool %d)", as.integer(df$BR_ULP_RT),
                                               as.integer(df$BR_ULP_PL)),
                                       tol = rep(ulp_max, n))
  # 8. nitrogen: the ledger's mineralisation sums against the items booked on
  # the pools (A-LGH; MIN_NET_L is the budget row's denominator and booked on
  # no pool, so no other check sees it)
  if (a == "n") out[[length(out) + 1]] <- .sv_lg_mineralisation(df, lay, print_rel, mineral_rel)
  # 9. information: the size of the recomputed residuals (no bound, no verdict)
  if (length(i1)) {
    out[[length(out) + 1]] <- .sv_lg_cmp("size_CLOSE", i1, rowSums(r), NA_real_, 1, print_rel,
                                         "CLOSE (recomputed)", tol = rep(NA_real_, length(i1)),
                                         n_bad = NA_integer_)
    out[[length(out) + 1]] <- .sv_lg_cmp("size_pool_residual", i1, rmax, NA_real_, 1, print_rel,
                                         colnames(r)[max.col(abs(r), ties.method = "first")],
                                         tol = rep(NA_real_, length(i1)), n_bad = NA_integer_)
  }

  cmp <- do.call(rbind, out)
  res <- .sv_lg_summarise_checks(cmp, df, a)
  judged <- ! is.na(res$pass)
  bad    <- judged & ! res$pass
  n_bad  <- sum(bad)
  n_cmp  <- format(sum(res$n_compared[judged]), big.mark = ",")
  n_fld <- format(length(nonfin), big.mark = ",")
  msg <- sprintf("%s: %d check(s) x %d scope(s), %s comparisons over %d steps; %s; %d information row(s); %s",
                 .SV_LG_FILES[[a]], length(unique(res$check[judged])), length(unique(res$scope)),
                 n_cmp, length(unique(df$step)),
                 if (n_bad) sprintf("%d of %d check rows FAIL, %s failed comparisons (first: %s, scope %d, step %d, %s)",
                                    n_bad, sum(judged), format(sum(res$n_fail[bad]), big.mark = ","),
                                    res$check[bad][1], res$scope[bad][1],
                                    res$worst_step[bad][1], res$worst_column[bad][1])
                 else sprintf("all %d check rows pass (0 failures in %s comparisons)", sum(judged), n_cmp),
                 sum(! judged),
                 if (n_nonfin) sprintf("%s of %s numeric fields are not finite (check row finite)",
                                       format(n_nonfin, big.mark = ","), n_fld)
                 else sprintf("0 non-finite values in %s numeric fields", n_fld))
  message(msg)
  res
}

# A ledger tibble handed to the checker (LEDGER-NAN): every column numeric and
# every key finite. These are faults of the table's form, like a missing
# column or a missing step, so they are refused, as .sv_lg_input() and
# .sv_lg_check_complete() refuse those; a non-finite value in a numeric
# non-key column is a value, and fails the check's finite row instead.
.sv_lg_check_types <- function(ledger) {
  not_num <- names(ledger)[! vapply(ledger, is.numeric, logical(1))]
  if (length(not_num))
    stop("the ledger's column(s) ",
         paste(sprintf("%s (%s)", not_num, vapply(ledger[not_num], function(x) class(x)[1], character(1))),
               collapse = ", "),
         " are not numeric; every ledger column is a number (was a value set to NA, which makes a column ",
         "logical, or a column added?)", call. = FALSE)
  keys    <- intersect(.SV_LG_KEYS, names(ledger))
  bad_key <- keys[vapply(ledger[keys], function(x) any(! is.finite(x)), logical(1))]
  if (length(bad_key))
    stop("the ledger's key column(s) ",
         paste(sprintf("%s (%d)", bad_key, vapply(ledger[bad_key], function(x) sum(! is.finite(x)), integer(1))),
               collapse = ", "),
         " hold a value that is not finite (NA, NaN or Inf); the keys place each row, so the ledger is refused",
         call. = FALSE)
  invisible(TRUE)
}

# the mineral nitrogen pools of the nitrogen account (sminerl 1-3)
.SV_LG_MINERAL <- c("MIN1", "MIN2", "MIN3")

# The nitrogen ledger's three mineralisation sums against the items booked on
# the pools, every row (src/ver5c/ledger.f lgcnmn and its callers):
#   MIN_GROSS_L = the transfers from an organic soil pool into mineral N
#                 (the _GM columns and N_INV1-2)
#   MIN_IMM_L   = the transfers from mineral N into an organic soil pool (_I)
#   MIN_NET_L   = MIN_GROSS_L - MIN_IMM_L + the unbooked changes of mineral N
#                 (declig's _K)
# The sets are taken from the dictionary by kind and pool, not by name. The
# first two are sums of the same amounts, so they hold at print precision. The
# third does not: for active, metabolic, slow and passive decay MIN_NET_L is
# the model's own single-precision mineral change, which differs from released
# less taken by the rounding of those single-precision terms; so it is allowed
# mineral_rel of its scale besides (default 2^-22, four half-ulps of single
# precision; notes/160).
.sv_lg_mineralisation <- function(df, lay, print_rel, mineral_rel) {
  it    <- lay$dict[lay$dict$group == "item", ]
  org   <- setdiff(lay$acc$soil, .SV_LG_MINERAL)
  gross <- it$name[it$kind == "T" & it$src_pool %in% org & it$dst_pool %in% .SV_LG_MINERAL]
  imm   <- it$name[it$kind == "T" & it$src_pool %in% .SV_LG_MINERAL & it$dst_pool %in% org]
  unb   <- it$name[it$kind == "U" & it$dst_pool %in% .SV_LG_MINERAL]
  need  <- c("MIN_GROSS_L", "MIN_IMM_L", "MIN_NET_L")
  if (! all(need %in% names(df)) || ! length(gross) || ! length(imm))
    stop("the nitrogen dictionary has no mineralisation sums (", paste(need, collapse = ", "),
         ") or no decomposition transfers through mineral N; the check cannot be made", call. = FALSE)
  rows <- seq_len(nrow(df))
  ssum <- function(cols) rowSums(as.matrix(df[cols]))
  sabs <- function(cols) rowSums(abs(as.matrix(df[cols])))
  eps  <- .Machine$double.eps
  cmp1 <- function(col, terms_d, terms, n, extra = 0) {
    s <- abs(df[[col]]) + sabs(terms)
    .sv_lg_cmp("mineralisation", rows, df[[col]] - terms_d, s, n, print_rel, col,
               tol = s * (print_rel + n * eps + extra))
  }
  rbind(cmp1("MIN_GROSS_L", ssum(gross), gross, 1 + length(gross)),
        cmp1("MIN_IMM_L", ssum(imm), imm, 1 + length(imm)),
        cmp1("MIN_NET_L", ssum(gross) - ssum(imm) + ssum(unb), c(gross, imm, unb),
             1 + length(c(gross, imm, unb)), mineral_rel))
}

# The size of the closure residuals (ticket A-LGH part 3, notes/160 part 3).
# The closure_* checks above compare the printed CLOSE, CLOSE_A and CLOSE_MAX
# with the file's own stocks and items, so a booking that is lost, with the
# residuals printed to match, passes them. Here the residuals themselves are
# held to what single-precision rounding can make, in the units BR_ULP uses
# (src/ver5c/ledger.f lgccls): half the spacing of single-precision numbers
# near x is at most 2^-24 x |x| for a normal number and 2^-150 for a
# subnormal one. Per row:
#   rounding_pool    : every pool's residual r_p (its stock change less the
#                      effects of the items on it, recomputed; the largest is
#                      the printed CLOSE_MAX, which closure_CLOSE_MAX ties to
#                      it) against close_ulp x (2^-24 x s_p + 2^-149 x
#                      (2 + the items booked on p)), s_p = the magnitudes of
#                      its start and end stocks and of every item effect on p
#   rounding_CLOSE   : the printed CLOSE against the same over all pools
#   rounding_CLOSE_A : the printed CLOSE_A against the same over the active
#                      pools (all but the orphan account)
# The per-pool comparison also allows the print tolerance of its terms, since
# r_p is recomputed from printed values. The real ledgers reach 8.5 of these
# half-ulps per pool and 1.2 on CLOSE (notes/160 part 3); a lost booking
# reaches 1e5 or more. A transfer between two pools cancels in CLOSE and is
# seen per pool; an item booked on no pool (kinds X and I) is seen by
# neither.
.sv_lg_rounding <- function(df, lay, i1, r, sc, nt, I, print_rel, close_ulp) {
  h24 <- 2^-24
  # items booked on each pool in the step: the subnormal floor, per booking
  nb  <- (I[i1, , drop = FALSE] != 0) %*% (abs(lay$E) > 0)
  fl  <- 2^-149 * (2 + nb)
  tol_p <- close_ulp * (h24 * sc + fl) + sweep(sc, 2, print_rel + nt * .Machine$double.eps, `*`)
  # the residual over its tolerance; a zero residual is 0 whatever the
  # tolerance, so no pool can give NA (0/0) and drop the row from the summary
  ratio <- ifelse(r == 0, 0, ifelse(tol_p > 0, abs(r) / tol_p, Inf))
  ratio[is.na(ratio)] <- Inf
  w  <- max.col(ratio, ties.method = "first")
  ix <- cbind(seq_along(i1), w)
  # a comparison that cannot be made (NA or NaN) counts as failed
  ok <- abs(r) <= tol_p
  ok[is.na(ok)] <- FALSE
  pool_row <- data.frame(check = "rounding_pool", row = i1, d = r[ix], s = sc[ix], tol = tol_p[ix],
                         column = colnames(r)[w], n_cmp = ncol(r), n_bad = rowSums(! ok),
                         stringsAsFactors = FALSE)
  sums <- lapply(c("CLOSE", "CLOSE_A"), function(k) {
    pp <- if (k == "CLOSE") lay$pools else lay$active
    s  <- rowSums(sc[, pp, drop = FALSE])
    .sv_lg_cmp(paste0("rounding_", k), i1, df[[k]][i1], s, NA, print_rel, k,
               tol = close_ulp * (h24 * s + rowSums(fl[, pp, drop = FALSE])))
  })
  c(list(pool_row), sums)
}

# cell row against the sum of its facet rows, per column; the worst column of
# each cell row is kept
.sv_lg_facet_sums <- function(df, cols, print_rel) {
  hb <- df[df$scope > 0L, , drop = FALSE]
  if (! nrow(hb)) return(NULL)
  key  <- paste(hb$scope, hb$step)
  cell <- which(df$scope > 0L)[hb$facet == 0L]
  kc   <- key[hb$facet == 0L]
  X    <- as.matrix(hb[cols])
  get_f <- function(f) {
    idx <- which(hb$facet == f)[match(kc, key[hb$facet == f])]
    X[idx, , drop = FALSE]
  }
  C  <- X[hb$facet == 0L, , drop = FALSE]
  F1 <- get_f(1L); F2 <- get_f(2L); F3 <- get_f(3L)
  D  <- C - (F1 + F2 + F3)
  Sc <- abs(C) + abs(F1) + abs(F2) + abs(F3)
  Tl <- Sc * (print_rel + 4 * .Machine$double.eps)
  ratio <- ifelse(Tl > 0, abs(D) / Tl, ifelse(D == 0, 0, Inf))
  # a comparison that cannot be made (NA or NaN) is the worst and counts as failed
  ratio[is.na(ratio)] <- Inf
  ok <- abs(D) <= Tl
  ok[is.na(ok)] <- FALSE
  w  <- max.col(ratio, ties.method = "first")
  ix <- cbind(seq_len(nrow(D)), w)
  data.frame(check = "facet_sum", row = cell, d = D[ix], s = Sc[ix], tol = Tl[ix],
             column = colnames(X)[w], n_cmp = ncol(X), n_bad = rowSums(! ok),
             stringsAsFactors = FALSE)
}

# per check and scope: counts, worst discrepancies, where, pass
.sv_lg_summarise_checks <- function(cmp, df, account) {
  cmp$scope <- df$scope[cmp$row]
  cmp$ratio <- ifelse(cmp$tol > 0, abs(cmp$d) / cmp$tol, ifelse(cmp$d == 0, 0, Inf))
  cmp$rel   <- ifelse(cmp$s > 0, abs(cmp$d) / cmp$s, ifelse(cmp$d == 0, 0, Inf))
  # the information rows are named, not inferred from their tolerances, so a
  # judged row whose tolerances are all NaN stays judged (and fails)
  info_chk  <- c("size_CLOSE", "size_pool_residual")
  # in a judged row a comparison that cannot be made (NA or NaN on either
  # side) is the worst; the information rows keep their NA (no tolerance, no
  # scale, by design)
  na_judged <- ! cmp$check %in% info_chk
  cmp$ratio[na_judged & is.na(cmp$ratio)] <- Inf
  cmp$rel[na_judged & is.na(cmp$rel)]     <- Inf
  order_chk <- c("finite", "continuity", "totals", "closure_CLOSE", "closure_CLOSE_A", "closure_CLOSE_MAX",
                 "rounding_CLOSE", "rounding_CLOSE_A", "rounding_pool", "model", "facet_sum", "counters", "complete", "bracket_ulp",
                 "mineralisation", "size_CLOSE", "size_pool_residual")
  grp <- split(cmp, list(factor(cmp$check, order_chk), cmp$scope), drop = TRUE)
  rows <- lapply(grp, function(g) {
    info <- g$check[1] %in% info_chk
    w <- if (info) which.max(replace(abs(g$d), is.na(g$d), Inf)) else which.max(g$ratio)
    r <- g$row[w]
    tibble::tibble(account = account, check = g$check[1], scope = g$scope[1],
                   n_compared = as.integer(sum(g$n_cmp)), n_fail = if (info) NA_integer_ else as.integer(sum(g$n_bad)),
                   max_abs = max(abs(g$d)), max_rel = max(g$rel),
                   worst_step = df$step[r], worst_year = df$year[r], worst_month = df$month[r],
                   worst_week = df$week[r], worst_facet = df$facet[r], worst_column = g$column[w],
                   worst_abs = abs(g$d[w]), worst_tol = g$tol[w], worst_ratio = g$ratio[w],
                   pass = if (info) NA else all((abs(g$d) <= g$tol) %in% TRUE))
  })
  out <- do.call(rbind, rows)
  out <- out[order(match(out$check, order_chk), out$scope), ]
  out
}



# Budgets ------------------------------------------------------------------

# the rows of one scope and facet for a period, and the row before it
.sv_lg_period <- function(df, scope, facet, steps, year, month, week) {
  stopifnot(length(scope) == 1L, length(facet) == 1L)
  d <- df[df$scope == scope & df$facet == facet, , drop = FALSE]
  if (! nrow(d)) stop(sprintf("no rows for scope %d, facet %d", scope, facet), call. = FALSE)
  d <- d[order(d$step), , drop = FALSE]
  if (is.null(steps)) {
    if (is.null(year)) stop("give the period as steps, or as a year (optionally with month and week)",
                            call. = FALSE)
    sel <- d$step >= 1L & d$year == year
    if (! is.null(month)) sel <- sel & d$month == month
    if (! is.null(week))  sel <- sel & d$week == week
    steps <- d$step[sel]
    if (! length(steps)) stop("no steps in that period", call. = FALSE)
  } else if (! is.null(year) || ! is.null(month) || ! is.null(week)) {
    stop("give either steps or year/month/week, not both", call. = FALSE)
  }
  steps <- sort(as.integer(steps))
  if (any(steps < 1L) || any(diff(steps) != 1L))
    stop("the period's steps must be consecutive steps from 1 on (step 0 holds only the opening stocks)",
         call. = FALSE)
  if (! all(c(steps[1] - 1L, steps) %in% d$step)) stop("the ledger does not hold all of those steps",
                                                      call. = FALSE)
  list(rows = d[match(steps, d$step), , drop = FALSE], before = d[d$step == steps[1] - 1L, , drop = FALSE])
}

#' A hand budget from an audit ledger
#'
#' Lays out the budget of one account for one scope (the landscape or one
#' hand-budget cell, optionally one facet) over a period, from the printed
#' columns and the dictionary only, so that a person can follow it with a
#' calculator.
#'
#' * `pools`: for each pool in the dictionary's pool order (plant pools summed
#'   over the functional groups): its start stock (the end of the step before
#'   the period), its end stock, the change, each item that touches the pool
#'   with its amount summed over the period and its signed effect (a transfer
#'   takes from its source and adds to its destination, a decrement takes, an
#'   increment, unbooked change or facet move adds), the sum of the effects and
#'   the residual (change less effects). The residual is the sum of the
#'   model's single-precision rounding over the period (`notes/153` §4.4).
#' * `pool_summary`: one row per pool with those totals.
#' * `system`: the change of the system's active stock (every pool but the
#'   orphan account), each external flux with its sign (`xc` x amount), the
#'   change less the external fluxes (`MODEL` recomputed), each unbooked item
#'   with its sign (`ua` x amount, `ua` = +1 if the item adds to an active pool,
#'   -1 if it takes from one, less `xc`), and the printed `MODEL`, `UNB` and
#'   `CLOSE_A` summed over the period. An external flux that is booked onto no
#'   pool (kind `X`, e.g. photosynthate `P_NET`) appears twice, as an external
#'   flux and, with the opposite sign, as unbooked: what it brings in is not
#'   in any pool until other items (e.g. growth `G_*`) put it there. `MODEL`
#'   recomputed less the unbooked sum is the rounding, `CLOSE_A`. `xc` and
#'   `ua` are those of the ledger's layout version ([sv_ledger_dictionary()]).
#' * `period`: what was budgeted.
#'
#' The function classes nothing: which unbooked items are faults is not its
#' business.
#'
#' @param ledger A ledger from [sv_read_ledger()], or a path it accepts.
#' @param scope `0` for the landscape (default), `k` for the k-th hand-budget
#'   cell (1 = the deck's diagnostic cell).
#' @param facet `0` (default) for the landscape or the whole cell; 1, 2 or 3
#'   for one facet of a hand-budget cell.
#' @param steps Consecutive step numbers (1 or more) to budget; or give the
#'   period as `year`, optionally with `month` and `week`.
#' @param year,month,week The period as a calendar year, month or week (the
#'   ledger's `week` 1-4).
#' @param account The account, when `ledger` is a path or has lost its
#'   attribute.
#' @param drop_zero Drop items whose amount over the period is exactly 0
#'   (default `TRUE`); they change no sum.
#' @return A list of tibbles: `period`, `pools`, `pool_summary`, `system`.
#' @seealso [sv_read_ledger()], [sv_check_ledger()], [sv_ledger_annual()]
#' @export
sv_ledger_budget <- function(ledger, scope = 0L, facet = 0L, steps = NULL, year = NULL,
                             month = NULL, week = NULL, account = NULL, drop_zero = TRUE) {
  lg  <- .sv_lg_input(ledger, account)
  a   <- attr(lg, "ledger_account")
  lay <- .sv_lg_layout(a, ver = attr(lg, "ledger_version"))
  df  <- as.data.frame(lg)
  if (scope == 0L && facet != 0L) stop("the landscape (scope 0) has no facet rows", call. = FALSE)
  pr  <- .sv_lg_period(df, scope, facet, steps, year, month, week)
  rows <- pr$rows

  start  <- as.vector(as.matrix(pr$before[lay$stock_cols]) %*% lay$P)
  end    <- as.vector(as.matrix(rows[nrow(rows), lay$stock_cols]) %*% lay$P)
  amt <- colSums(as.matrix(rows[lay$items]))
  names(start) <- names(end) <- lay$pools

  # pool by pool
  pool_rows <- list(); summ <- list()
  for (p in lay$pools) {
    e   <- lay$E[, p]
    hit <- names(e)[e != 0 & (! drop_zero | amt != 0)]
    eff <- e[hit] * amt[hit]
    chg <- end[[p]] - start[[p]]
    pool_rows[[p]] <- tibble::tibble(
      pool   = p,
      line   = c("start stock", "end stock", "change", rep("item", length(hit)),
                 "sum of item effects", "residual (change - effects)"),
      item   = c(NA, NA, NA, hit, NA, NA),
      kind   = c(NA, NA, NA, unname(lay$item_kind[hit]), NA, NA),
      booked = c(NA, NA, NA, unname(amt[hit]), NA, NA),
      sign   = c(NA, NA, NA, unname(e[hit]), NA, NA),
      value  = c(start[[p]], end[[p]], chg, unname(eff), sum(eff), chg - sum(eff)))
    summ[[p]] <- tibble::tibble(pool = p, start = start[[p]], end = end[[p]], change = chg,
                                effects = sum(eff), residual = chg - sum(eff),
                                n_items = sum(e != 0 & amt != 0))
  }

  # the system
  act  <- lay$active
  dS   <- sum(end[act]) - sum(start[act])
  ext  <- names(lay$xc)[lay$xc != 0 & (! drop_zero | amt != 0)]
  unb  <- names(lay$ua)[lay$ua != 0 & (! drop_zero | amt != 0)]
  sx   <- sum(lay$xc * amt); su <- sum(lay$ua * amt)
  psum <- function(k) sum(rows[[k]])
  system <- tibble::tibble(
    line  = c("start of active stock", "end of active stock", "change of active stock",
              rep("external flux", length(ext)), "sum of external fluxes",
              "MODEL recomputed (change - external fluxes)",
              rep("unbooked item", length(unb)), "sum of unbooked items",
              "rounding (MODEL recomputed - unbooked sum)",
              "MODEL printed, summed", "UNB printed, summed", "CLOSE_A printed, summed"),
    item  = c(NA, NA, NA, ext, NA, NA, unb, NA, NA, NA, NA, NA),
    kind  = c(NA, NA, NA, unname(lay$item_kind[ext]), NA, NA, unname(lay$item_kind[unb]),
              NA, NA, NA, NA, NA),
    booked = c(NA, NA, NA, unname(amt[ext]), NA, NA, unname(amt[unb]), NA, NA, NA, NA, NA),
    sign  = c(NA, NA, NA, unname(lay$xc[ext]), NA, NA, unname(lay$ua[unb]), NA, NA, NA, NA, NA),
    value = c(sum(start[act]), sum(end[act]), dS, unname(lay$xc[ext] * amt[ext]), sx, dS - sx,
              unname(lay$ua[unb] * amt[unb]), su, dS - sx - su,
              psum("MODEL"), psum("UNB"), psum("CLOSE_A")))

  first <- rows[1, ]; last <- rows[nrow(rows), ]
  period <- tibble::tibble(
    account = a, file = .SV_LG_FILES[[a]], unit = lay$unit, scope = scope, facet = facet,
    cell = first$cell, row = first$row, col = first$col,
    first_step = first$step, last_step = last$step, n_steps = nrow(rows),
    from = sprintf("%d-%02d week %d", first$year, first$month, first$week),
    to   = sprintf("%d-%02d week %d", last$year, last$month, last$week),
    cover_end = last[[lay$cover_col]])
  list(period = period, pools = do.call(rbind, pool_rows),
       pool_summary = do.call(rbind, summ), system = system)
}

#' Annual totals from an audit ledger
#'
#' Per scope, facet and calendar year: the sum over the year's steps of every
#' flow column (the items, the summed residuals `COMPLETE`, `CLOSE`,
#' `CLOSE_A`, `MODEL`, `UNB`, the routine residuals `BR_*`, and the counters),
#' the value at the year's last step of every stock column, end total and
#' `cover`, and the start totals (`PLANT0`, `SOIL0`, `OR0`; water `SOIL0`,
#' `SURFACE0`) at the year's first step, so they are the stocks at the start of
#' the year. The per-step maxima (`COMPLETE_MAX`, `CLOSE_MAX`) and the bracket
#' diagnostics (`BR_MAX`, `BR_ULP` and their routine and pool numbers) are not
#' summable and are left out. Step 0 (opening stocks, no flows) is left out;
#' `n_steps` says how many steps each year holds, so a part year is visible.
#'
#' @param ledger A ledger from [sv_read_ledger()], or a path it accepts.
#' @param account The account, when `ledger` is a path or has lost its
#'   attribute.
#' @return A tibble: `scope, facet, cell, row, col, year, n_steps`, then the
#'   columns in file order.
#' @seealso [sv_read_ledger()], [sv_ledger_budget()]
#' @export
sv_ledger_annual <- function(ledger, account = NULL) {
  lg  <- .sv_lg_input(ledger, account)
  lay <- .sv_lg_layout(attr(lg, "ledger_account"), ver = attr(lg, "ledger_version"))
  starts <- names(lay$acc$starts)
  ends   <- c(lay$stock_cols, names(lay$acc$totals), lay$cover_col)
  sums   <- c(lay$flow_cols, lay$counter_cols)
  keep   <- lay$dict$name[lay$dict$name %in% c(starts, ends, sums)]
  lg |>
    # flows only from step 1 on, in step order
    dplyr::filter(.data$step >= 1L) |>
    dplyr::arrange(.data$scope, .data$facet, .data$step) |>
    dplyr::summarise(cell    = dplyr::first(.data$cell),
                     row     = dplyr::first(.data$row),
                     col     = dplyr::first(.data$col),
                     n_steps = dplyr::n(),
                     dplyr::across(dplyr::all_of(starts), dplyr::first),
                     dplyr::across(dplyr::all_of(ends), dplyr::last),
                     dplyr::across(dplyr::all_of(sums), sum),
                     .by = c("scope", "facet", "year")) |>
    dplyr::select(dplyr::all_of(c("scope", "facet", "cell", "row", "col", "year", "n_steps", keep)))
}



# ledger.prm (sv_config(ledger = ...)) -------------------------------------

# Check and normalise sv_config()'s `ledger` argument. NULL stays NULL (off);
# otherwise list(accounts = <letters or NULL>, cells = data.frame(row, col)).
.sv_check_ledger_option <- function(ledger) {
  if (is.null(ledger)) return(NULL)
  fail <- function(...) stop("ledger: ", ..., call. = FALSE)
  if (isTRUE(ledger)) return(list(accounts = NULL, cells = data.frame(row = integer(), col = integer())))
  if (isFALSE(ledger)) fail("FALSE is not a setting; NULL (the default) leaves the ledgers off")
  if (is.data.frame(ledger)) ledger <- list(cells = ledger)
  if (! is.list(ledger) || is.null(names(ledger)) || any(! nzchar(names(ledger))))
    fail("give NULL (off), TRUE (all accounts, the diagnostic cell only), or a named list ",
         "with `accounts` (e.g. \"cn\") and/or `cells` (a data frame with columns row and col)")
  extra <- setdiff(names(ledger), c("accounts", "cells"))
  if (length(extra)) fail("unknown element(s) ", paste(extra, collapse = ", "),
                          "; the list takes `accounts` and `cells`")
  acc <- ledger$accounts
  if (! is.null(acc)) {
    if (! is.character(acc) || ! length(acc) || anyNA(acc)) fail("`accounts` must be letters c, n, w")
    letters_ <- unlist(strsplit(paste(acc, collapse = ""), ""))
    if (! length(letters_)) fail("`accounts` names no account")
    bad <- setdiff(letters_, c("c", "n", "w"))
    if (length(bad)) fail("\"", bad[1], "\" is not an account; use the letters c (carbon), n (nitrogen), w (water)")
    if (anyDuplicated(letters_)) fail("account \"", letters_[anyDuplicated(letters_)], "\" named twice")
    acc <- paste(letters_, collapse = "")
  }
  cells <- ledger$cells
  if (is.null(cells)) cells <- data.frame(row = integer(), col = integer())
  if (is.matrix(cells)) cells <- as.data.frame(cells)
  if (! is.data.frame(cells) || ! identical(sort(names(cells)), c("col", "row")))
    fail("`cells` must be a data frame with exactly the columns row and col (the deck's ",
         "numbering, as nrdiag and ncdiag in spacedat*.prm)")
  whole <- function(x) is.numeric(x) && ! anyNA(x) && all(is.finite(x)) && all(x == trunc(x)) && all(x >= 0) &&
                       all(x <= .Machine$integer.max)
  if (! whole(cells$row) || ! whole(cells$col)) fail("cell rows and columns must be whole numbers, 0 or more")
  if (nrow(cells) > 3L) fail("at most 3 cells besides the diagnostic cell (", nrow(cells), " given)")
  rc <- paste(cells$row, cells$col)
  if (anyDuplicated(rc)) fail("cell ", rc[anyDuplicated(rc)], " named twice")
  list(accounts = acc, cells = data.frame(row = as.integer(cells$row), col = as.integer(cells$col)))
}

# the text of ledger.prm (format version 2, notes/154 s3) for a checked setting
.sv_ledger_prm_lines <- function(spec) {
  c("! ledger.prm written by SAVANNA sv_config(ledger = ...): the audit ledgers, notes/153 and notes/154",
    "version 2",
    if (! is.null(spec$accounts)) paste("accounts", spec$accounts),
    if (nrow(spec$cells)) sprintf("cell %d %d", spec$cells$row, spec$cells$col))
}

# the manifest's account of the ledger: the effective lines of the staged
# ledger.prm, and where it came from; NULL when there is none
.sv_ledger_manifest <- function(parm_dir, spec) {
  f <- file.path(parm_dir, "ledger.prm")
  if (is.null(parm_dir) || ! file.exists(f)) return(NULL)
  ln <- sub("[!#].*$", "", readLines(f, warn = FALSE))
  ln <- gsub("\\s+", " ", trimws(ln))
  sprintf("on: %s (%s)", paste(ln[nzchar(ln)], collapse = " | "),
          if (is.null(spec)) "ledger.prm came with the deck or a writer, not from sv_config(ledger)"
          else "written by sv_config(ledger)")
}
