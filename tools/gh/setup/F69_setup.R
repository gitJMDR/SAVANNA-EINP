# F69_setup.R --------------------------------------------------------------
#
# Ticket F-69 (notes/428): set-up of one arm. What are four things worth to a free bison herd?
# One bison herd follows the model, the other nine follow the population file, no removals,
# January 1983 to December 2004. Only the arm's own copy of the deck is written. The arm's row:
#   herd     plains or wood: the free herd
#   start_n  its number in January 1983: 652 or 14000 for plains, 161 for wood (652 and 161 are the recorded ones)
#   change   none; no_elk; snow; green (plains only); milk or growth (candidate source only)

# text files keep the line ends they have
edit_lines <- function(parm_dir, file, edit) {
  path <- file.path(parm_dir, file)
  con  <- file(path, "rb"); x <- readLines(con, warn = FALSE); close(con)
  y    <- edit(sub("\r$", "", x))
  stopifnot(length(y) == length(x))
  con  <- file(path, "wb"); writeLines(paste0(y, ifelse(endsWith(x, "\r"), "\r", "")), con, sep = "\n"); close(con)
}

# obspops_1983-2150.dat: one line a year from 1983: year, ten herds, tab between them.
# Only the 22 lines the run reads are looked at
year_lines <- function(x) {
  y    <- suppressWarnings(as.integer(substr(x, 1, 4)))
  rows <- which(y %in% 1983:2004 & lengths(strsplit(x, "\t")) >= 11L)
  stopifnot(identical(y[rows], 1983:2004))
  rows
}

# the free herd's first number; the recorded one is checked first
write_start <- function(parm_dir, herd, n) edit_lines(parm_dir, "obspops_1983-2150.dat", function(x) {
  at  <- year_lines(x)[1]
  row <- strsplit(x[at], "\t")[[1]]
  k   <- match(herd, c("plains", "wood")) + 1L
  stopifnot(row[k] == c("652", "161")[k - 1L])
  row[k] <- format(n, scientific = FALSE)
  x[at]  <- paste(row, collapse = "\t")
  x
})

# no elk: 0 in both elk columns; the model reads 0 as a millionth of an animal (POPREAD.F)
no_elk <- function(parm_dir) edit_lines(parm_dir, "obspops_1983-2150.dat", function(x) {
  for (i in year_lines(x)) {
    row      <- strsplit(x[i], "\t")[[1]]
    row[4:5] <- "0"
    x[i]     <- paste(row, collapse = "\t")
  }
  x
})

# plains bison weigh green leaf, dead leaf and stem as wood bison do: 5, 1, 0.5 in place of 2, 5, 0.5
green <- function(parm_dir) edit_lines(parm_dir, "diet.prm", function(x) {
  weight <- function(i) as.numeric(sub("^([0-9.]+).*", "\\1", x[i]))
  stopifnot(grepl("prfgr herb leaf", x[c(19, 43)]), identical(weight(19:21), c(2, 5, 0.5)), identical(weight(43:45), c(5, 1, 0.5)))
  x[19:20] <- sub("^[0-9.]+", "", x[19:20])
  x[19:20] <- paste0(c("5.", "1."), x[19:20])
  x
})

# the snow curve of runs/F69/VALUES.md section A (md5 174f7e60), the same for both herds:
# full rate to 30 cm of snow, half at 50, none from 70. A bound that gives a size, no deck value
snow_line  <- "30.,1.,50.,.5,70.,0. / F-69 scratch arm only: a bound, not a deck value"
snow_lines <- c(plains = snow_line, wood = snow_line)
snow <- function(parm_dir) {
  edit_lines(parm_dir, "consume.prm", function(x) {
    stopifnot(startsWith(x[35], "50.,1.,75.,1.,100.,0."), startsWith(x[60], "50.,1.,85.,.15,150.,.0"))
    x[c(35, 60)] <- unname(snow_lines)
    x
  })
}

arm_args <- function(arm) {
  n <- as.integer(arm$start_n)
  stopifnot(as.integer(arm$months) == 264L,             # to December 2004, before any held-back year
            as.integer(arm$resolution) %in% c(100L, 500L), arm$herd %in% c("plains", "wood"),
            n %in% if (arm$herd == "plains") c(652L, 14000L) else 161L,
            arm$change %in% c("none", "no_elk", "snow", "green"), arm$change != "green" || arm$herd == "plains")
  # 1 holds a herd to the population file, 0 frees it
  fixed <- rep(1L, 10)
  fixed[match(arm$herd, c("plains", "wood"))] <- 0L
  edits <- list(if (n == 14000L) function(p) write_start(p, arm$herd, n),
                switch(arm$change, no_elk = no_elk, snow = snow, green = green))
  edits <- edits[! vapply(edits, is.null, logical(1))]
  list(random_weather = FALSE,
       params  = list("simcon.prm" = list(ipopfix = fixed), "CULL.PRM" = list(imgmt = 0L)),
       ledger  = list(accounts = NULL, cells = data.frame(row = integer(0), col = integer(0))),
       writers = if (length(edits) > 0L) edits else NULL)
}
