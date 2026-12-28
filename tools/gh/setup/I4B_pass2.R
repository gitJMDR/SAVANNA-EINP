# I4B_pass2.R ---------------------------------------------------------------
#
# Ticket I-4, second part (DEC-157): the start state of January 2025 on the corrected maps of 2023, and its test.
# The table's column `kind`:
#   pass   from the census chain's state (1983 maps): soil restored, plants set anew from the 2023 maps (istatesv 5), to December 2024
#   year   January to December 2025 from a pass's end state, everything restored (istatesv 3)
#   anew   the same year, plants set anew once more (istatesv 5): the control that shows the test can see an unsettled start
# All ten herds held to the population file, record weather, fires as scheduled, removals off. Nothing is installed.
# As the locked I4B_pass.R, with one thing more: the weather file of F-84 (A381), sent beside this one, in place of the deck's.
arm_args <- function(arm) {
  arm[] <- lapply(arm, as.character)
  stopifnot(arm$kind %in% c("pass", "year", "anew"), arm$resolution == "100", as.integer(arm$start_year) %in% (if (arm$kind == "pass") 2022:2023 else 2025L),
            as.integer(arm$start_year) * 12L + as.integer(arm$months) == (if (arm$kind == "pass") 2025L else 2026L) * 12L)
  # the four corrected maps, by md5 (F-70, ticket I-3): the deck must name them and the files must be these
  want <- c("vegmap"        = "67ecff07723748c9e22bd9c4708b78dc", "treehtmap(1)"  = "03bf01d2734c4e908741cf42d2601ad3",
            "trcancvmap(1)" = "bfa161afbb2ff7f2ff4816dd4a8a8625", "shcancvmap(1)" = "b8860609879de70c0e994cb6a374448d")
  check_deck <- function(parm_dir) {
    held <- as.integer(sv_get_parm(sv_read_parm(file.path(parm_dir, "simcon.prm")), "ipopfix"))
    if (! identical(held, rep(1L, 10))) stop("I-4 arm ", arm$arm, ": a herd is free", call. = FALSE)
    x   <- gsub("\\s", "", sub("!.*", "", readLines(file.path(parm_dir, "mapprm.prm"), warn = FALSE)))
    gis <- sub("/+$", "", gsub("\\", "/", sv_get_parm(sv_read_parm(file.path(parm_dir, "svpaths.dat")), "gispath"), fixed = TRUE))
    for (k in names(want)) {
      f <- sub("^[^']*'([^']*)'.*", "\\1", x[startsWith(x, paste0(k, "="))])
      if (length(f) != 1L || ! grepl("_avi2023_shores_100[.]rst$", f)) stop("I-4 arm ", arm$arm, ": ", k, " is not a corrected map of 2023", call. = FALSE)
      p <- file.path(gis, f)
      if (file.size(p) > 0 && unname(tools::md5sum(p)) != want[[k]]) stop("I-4 arm ", arm$arm, ": ", f, " is another file", call. = FALSE)   # size 0: a stand-in while the table is looked at
    }
    cat("I-4 arm ", arm$arm, ": ", arm$kind, ", ten herds held, four corrected maps of 2023\n", sep = "")
  }
  put_weather <- function(parm_dir) {
    to <- file.path(parm_dir, "weather1901-2025.dat")
    stopifnot(file.exists(to), identical(unname(tools::md5sum("tools/gh/setup/weather_new.dat")), "07bb48a256547ca3194c5f9e344b4e37"),
              file.copy("tools/gh/setup/weather_new.dat", to, overwrite = TRUE))
    cat("I-4 arm ", arm$arm, ": weather of F-84\n", sep = "")
  }
  list(random_weather = FALSE,
       params  = list("simcon.prm" = list(istatesv = if (arm$kind == "year") 3L else 5L, ipopfix = rep(1L, 10)), "CULL.PRM" = list(imgmt = 0L)),
       ledger  = list(accounts = "cnw", cells = data.frame(row = integer(0), col = integer(0))),
       writers = list(put_weather, sv_map_era_writer("2023", 100), check_deck))
}
