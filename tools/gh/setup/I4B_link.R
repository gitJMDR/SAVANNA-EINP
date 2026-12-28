# I4B_link.R ---------------------------------------------------------------
#
# Ticket I-4, second part: the links of the census chain that a changed weather file touches, from the state of December 2020 on.
# The settings are those of a link in tools/gh/chain.R (link_config()): twelve months, every herd held to the population file,
# removals off, the state read at the start and written at the end (istatesv 3), the deck's own seed (blank in the table).
# The table's column `weather`:
#   file   the deck's weather file as committed: the control, whose end states must equal the chain's by md5
#   new    the weather file sent beside this one, in the deck's file's place
NEW_MD5 <- "07bb48a256547ca3194c5f9e344b4e37"      # F-84, gauges in 2021, 2022, 2024 and 2025 (A381)

arm_args <- function(arm) {
  arm[] <- lapply(arm, as.character)
  stopifnot(arm$weather %in% c("file", "new"), as.integer(arm$months) == 12L, as.integer(arm$start_year) %in% 2021:2024, is.na(arm$seed) || ! nzchar(arm$seed))
  put_weather <- function(parm_dir) {
    to <- file.path(parm_dir, "weather1901-2025.dat")
    if (! file.exists(to)) stop("the deck has no weather1901-2025.dat", call. = FALSE)
    if (arm$weather == "new") {
      from <- "tools/gh/setup/weather_new.dat"
      if (! identical(unname(tools::md5sum(from)), NEW_MD5)) stop("I-4 arm ", arm$arm, ": weather_new.dat is not the file named here", call. = FALSE)
      old  <- readLines(to, warn = FALSE)
      stopifnot(file.copy(from, to, overwrite = TRUE))
      # nothing before 2021 may differ: the state of December 2020 stands on it
      new  <- readLines(to, warn = FALSE)
      year <- function(x) as.integer(vapply(strsplit(trimws(x), "\\s+"), `[`, "", 2))
      if (length(old) != length(new) || any(year(old)[old != new] < 2021L)) stop("I-4 arm ", arm$arm, ": the new weather file differs before 2021", call. = FALSE)
    }
    cat("I-4 arm ", arm$arm, ": link ", arm$start_year, ", weather ", arm$weather, "\n", sep = "")
  }
  list(random_weather = FALSE,
       params  = list("simcon.prm" = list(istatesv = 3L, ipopfix = rep(1L, 10)), "CULL.PRM" = list(imgmt = 0L)),
       writers = list(put_weather))
}
