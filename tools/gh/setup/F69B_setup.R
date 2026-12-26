# F69B_setup.R -------------------------------------------------------------
#
# Ticket F-69 (notes/428), group B: what the cost of milk and of growth is worth to a free bison
# herd. Needs the scratch source of runs/F69/srcB (register rows R-967, R-494): with the model's
# own source the new growth line would be misread. Posture and start numbers as in F69_setup.R.
#   change   none; zero (both costs on, all values 0, both herds); milk; growth (the arm's own herd)

# the full name below also tells send_batch.R to send that file with this one
shared <- "tools/gh/setup/F69_setup.R"
source(if (file.exists(shared)) shared else "runs/F69/setup/F69_setup.R", local = TRUE)
base_args <- arm_args

# parm/enbudgt.prm: the new text of a line and what the line must begin with today.
# Values: runs/F69/VALUES.md sections B and C (md5 174f7e60); lines: runs/F69/srcB/DECK_LINES.md
mark  <- "F-69 scratch arm only"
at    <- list(plains = c(milk_on = 6L, growth_on = 7L, milk = 22L, growth = 25L),
              wood   = c(milk_on = 44L, growth_on = 45L, milk = 60L, growth = 63L))
today <- c(milk_on = "^ *0 ", growth_on = "^ *0 ", milk = "^ *12\\*0", growth = "^ *0\\.,0")
milk_mj   <- c(plains = "5*0.,19.9,17.4,14.9,12.4,9.9,7.4,0.", wood = "5*0.,23.1,20.2,17.3,14.4,11.5,8.6,0.")
growth_mj <- c(plains = "4.9,7.2,9.6,2.7,7.7,6,11", wood = "5.7,6.5,8.9,3.3,9.1,6,11")

costs <- function(parm_dir, herds, change) edit_lines(parm_dir, "enbudgt.prm", function(x) {
  for (h in herds) {
    k <- at[[h]]
    stopifnot(mapply(grepl, today, x[k[names(today)]]))
    new <- switch(change,
                  zero   = c(milk_on = " 1", growth_on = " 2", growth = "0.,0.,0.,0.,0.,6,11"),
                  milk   = c(milk_on = " 1", milk = milk_mj[[h]]),
                  growth = c(growth_on = " 2", growth = growth_mj[[h]]))
    x[k[names(new)]] <- paste0(new, "   // ", names(new), " - ", mark)
  }
  x
})

arm_args <- function(arm) {
  change <- arm$change
  stopifnot(change %in% c("none", "zero", "milk", "growth"))
  arm$change <- "none"
  short      <- as.integer(arm$months) == 24L          # the zero-cost check only
  stopifnot(! short || change %in% c("none", "zero"))
  if (short) arm$months <- 264L
  out <- base_args(arm)
  if (change != "none") {
    herds <- if (change == "zero") c("plains", "wood") else arm$herd
    out$writers <- c(out$writers, list(function(p) costs(p, herds, change)))
  }
  out
}
