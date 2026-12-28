# I4E_setup.R --------------------------------------------------------------
#
# Ticket I-4: a pass of 24 months made the start state of January 1983 (100 m). A crowded bison herd has other numbers in its
# first ten years when the pass is 36 months long (I4D). What is left of that by December 2004?
# One set-up file for all arms; the table's column `kind` says which:
#   spin   the soil spin of the start-state recipe at 100 m, January 1950 to December 1979 (statesv/PROVENANCE.md, "The F-81 install")
#   pass   plants set anew on the maps of 1983 in January 1980, then 36 months to December 1982. As in I4D: the state's md5
#          must be a315a9ecb94a4dac2180452215266250
#   bison  one free bison herd (`herd`) from the high start in January 1983 (14,000 plains or 6,000 wood), nine herds held to
#          the population file, no removals, the deck's rates (P2), `appetite` 0.9, 1 or 1.1 times the ceiling of intake of
#          every forage of the free herd. The settings are those of the bison range's own arms
#          (analysis/code/bison_range/batch/setup/RANGE_setup.R). `costs` milk_growth: milk and growth of the young, on the
#          side copy of the source (analysis/code/F72/F72C.patch). 264 months, to December 2004 and not a month further
#   anew   as bison, but with the plants set anew once more in January 1983: a control that the comparison can see

# the files that go with this one: each is named in full, because send_batch.R sends the files it finds named so
sent <- c("tools/gh/setup/c7b_herds_1950.txt", "tools/gh/setup/c7b_herds_1981.txt",
          "tools/gh/setup/fire_79_spring.rst", "tools/gh/setup/fire_79_spring.RDC",
          "tools/gh/setup/fire_82_spring.rst", "tools/gh/setup/fire_82_spring.RDC")
put <- function(f) normalizePath(sent[match(f, basename(sent))], winslash = "/", mustWork = TRUE)

# text files keep the line ends they have
edit_lines <- function(parm_dir, file, edit) {
  path <- file.path(parm_dir, file)
  con  <- file(path, "rb"); x <- readLines(con, warn = FALSE); close(con)
  y    <- edit(sub("\r$", "", x))
  stopifnot(length(y) == length(x))
  con  <- file(path, "wb"); writeLines(paste0(y, ifelse(endsWith(x, "\r"), "\r", "")), con, sep = "\n"); close(con)
}

# the free herd's first number; the recorded one is checked first. Only the line of 1983 is looked at
write_start <- function(parm_dir, herd, n) edit_lines(parm_dir, "obspops_1983-2150.dat", function(x) {
  at  <- which(startsWith(x, "1983\t"))
  stopifnot(length(at) == 1L)
  row <- strsplit(x[at], "\t")[[1]]
  k   <- match(herd, c("plains", "wood")) + 1L
  stopifnot(length(row) >= 11L, row[k] == c("652", "161")[k - 1L])
  row[k] <- format(n, scientific = FALSE)
  x[at]  <- paste(row, collapse = "\t")
  x
})

# the plants must be built from the class map that the states belong to
check_map <- function(parm_dir) {
  x <- readLines(file.path(parm_dir, "mapprm.prm"), warn = FALSE)
  stopifnot(sum(grepl("^\\s*vegmap\\s*=\\s*'vegtype_avi1983_shores_100.rst'", x)) == 1)
}

make_state <- function(arm) {
  year   <- as.integer(arm$start_year)
  months <- as.integer(arm$months)
  stopifnot(if (arm$kind == "spin") year == 1950L && months == 360L else year == 1980L && months == 36L)
  old  <- readLines(put("c7b_herds_1950.txt"), warn = FALSE)          # 1950 to 1980
  late <- readLines(put("c7b_herds_1981.txt"), warn = FALSE)          # 1981 and 1982
  is_y <- function(x, y) startsWith(x, paste0(y, "\t"))
  if (arm$kind == "spin") herds <- old
  if (arm$kind == "pass") {
    # the row of 1980 as the spin has it, before those of 1981 and 1982; the 15 lines above the rows are the same in both files
    stopifnot(identical(old[1:15], late[1:15]), sum(is_y(old, 1980)) == 1L, is_y(late[16], 1981))
    herds <- c(late[1:15], old[is_y(old, 1980)], late[16:length(late)])
  }
  files <- if (arm$kind == "spin") c("fire_79_spring.rst", "fire_79_spring.RDC") else c("fire_82_spring.rst", "fire_82_spring.RDC")
  fires <- data.frame(year = if (arm$kind == "spin") 1979L else 1982L, month = 5L, week = 1L, map = files[1])
  add_maps <- function(parm_dir) {
    gis <- sub("/+$", "", gsub("\\", "/", sv_get_parm(sv_read_parm(file.path(parm_dir, "svpaths.dat")), "gispath"), fixed = TRUE))
    if (! dir.exists(gis)) gis <- file.path(parm_dir, gis)
    for (f in files) if (! file.exists(file.path(gis, f))) stopifnot(file.copy(put(f), file.path(gis, f)))
  }
  put_herds <- function(parm_dir) {
    con <- file(file.path(parm_dir, "conspops_hist.txt"), "wb"); on.exit(close(con))
    from <- c(spin = "c7b_herds_1950.txt", pass = "c7b_herds_1981.txt")[[arm$kind]]
    if (identical(herds, readLines(put(from), warn = FALSE))) writeBin(readBin(put(from), "raw", 1e5), con) else writeLines(herds, con, sep = "\n")
  }
  list(random_weather = FALSE,
       writers = list(put_herds,
                      function(parm_dir) {
                        sv_write_fire_schedule(fires, file.path(parm_dir, "mapprm.prm"))
                        sv_set_fire_model4(parm_dir)
                      },
                      add_maps,
                      check_map),
       params  = list("simcon.prm" = list(istatesv = 5L, ipopfix = rep(1L, 10), hpopfile = "conspops_hist.txt",
                                          wthfile = "weather1950-2020.dat", ifiref = 1L, ispatial = 1L, ipopstatesv = 2L)))
}

# the first number of the free herd's 15 forage rows, as the range's own arms write it
write_appetite <- function(parm_dir, herd, times) edit_lines(parm_dir, "consume.prm", function(x) {
  rows  <- list(plains = 15:29, wood = 40:54)[[herd]]
  first <- "^( *)([0-9]*[.][0-9]*)( .*)$"
  stopifnot(grepl(first, x[rows]), grepl("//1 drygrass", x[rows[1]]), grepl("//15 invasive forbs", x[rows[15]]))
  crmx    <- as.numeric(sub(first, "\\2", x[rows]))
  x[rows] <- paste0(sub(first, "\\1", x[rows]), format(crmx * times, scientific = FALSE, trim = TRUE, digits = 6), sub(first, "\\3", x[rows]))
  x
})

# milk, and growth of calves and yearlings, as the range's own arms write them (form 3 of growth: notes/431)
cost_mark <- "bison range, side copy only"
cost_at   <- list(plains = c(milk_on = 6L,  growth_on = 7L,  milk = 22L, growth = 25L),
                  wood   = c(milk_on = 44L, growth_on = 45L, milk = 60L, growth = 63L))
today     <- c(milk_on = "^ *0 ", growth_on = "^ *0 ", milk = "^ *12\\*0", growth = "^ *0\\.,0")
milk_MJ   <- c(plains = "5*0.,19.9,17.4,14.9,12.4,9.9,7.4,0.", wood = "5*0.,23.1,20.2,17.3,14.4,11.5,8.6,0.")
growth_MJ <- c(plains = "4.9,7.2,9.6,0.,0.,6,11", wood = "5.7,6.5,8.9,0.,0.,6,11")

write_costs <- function(parm_dir, herd) edit_lines(parm_dir, "enbudgt.prm", function(x) {
  at <- cost_at[[herd]]
  stopifnot(mapply(grepl, today, x[at[names(today)]]))
  new <- c(milk_on = " 1", milk = milk_MJ[[herd]], growth_on = " 3", growth = growth_MJ[[herd]])
  x[at[names(new)]] <- paste0(new, "   // ", names(new), " - ", cost_mark)
  x
})

run_bison <- function(arm) {
  high     <- c(plains = 14000L, wood = 6000L)
  appetite <- as.numeric(arm$appetite)
  stopifnot(as.integer(arm$months) == 264L, arm$herd %in% names(high), appetite %in% c(0.9, 1, 1.1),
            arm$costs %in% c("none", "milk_growth"), arm$source %in% c("control", "candidate"),
            (arm$costs == "none") == (arm$source == "control"))      # a cost on the released source would be misread
  fixed <- rep(1L, 10)
  fixed[match(arm$herd, names(high))] <- 0L
  edits <- list(check_map, function(p) write_start(p, arm$herd, high[[arm$herd]]))
  if (appetite != 1)        edits <- c(edits, list(function(p) write_appetite(p, arm$herd, appetite)))
  if (arm$costs != "none")  edits <- c(edits, list(function(p) write_costs(p, arm$herd)))
  list(random_weather = FALSE,
       params  = list("simcon.prm" = list(ipopfix = fixed, istatesv = if (arm$kind == "anew") 5L else 3L), "CULL.PRM" = list(imgmt = 0L)),
       writers = edits)
}

arm_args <- function(arm) {
  arm[] <- lapply(arm, as.character)
  stopifnot(arm$kind %in% c("spin", "pass", "bison", "anew"), arm$resolution == "100", arm$build == "checked")
  if (arm$kind %in% c("spin", "pass")) {
    stopifnot(arm$source == "control")
    make_state(arm)
  } else run_bison(arm)
}
