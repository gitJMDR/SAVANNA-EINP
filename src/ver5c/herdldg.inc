c herdldg.inc -- herd ledger accumulators (MBC2026 A-8L, notes/143).
c OUTPUT ONLY: the model never reads these. herdldg.f writes them to
c herdledger.out once per herd per month and zeroes them at the start of
c each run and of each month. Animals, double precision, per herd:
c   hl_nst    herd size at the start of the month (hldgn in herdldg.f)
c   hl_birth  newborns added (popdage.f)
c   hl_death  deaths (popdage.f) by the cause whose rate was the largest:
c             1 nominal age-specific rate, 2 body condition, 3 energy balance
c   hl_dbur   parasite-burden deaths (burden.f, mortality)
c   hl_fbur   newborns removed by the burden fecundity multiplier (burden.f)
c   hl_kill   predator kills taken from the herd (predator.F, applied kill)
c   hl_kexp   predator kills expected (predator.F tkill; information only)
c   hl_rem    management removals (mgmtaction.f; legacy Cullage.f)
c   hl_mvin   animals moved in (TRANSPOP.F, immigrat.f, Cullage.f release)
c   hl_mvout  animals moved out (TRANSPOP.F, Cullage.f holding)
c   hl_imp    change made by a direct overwrite of the herd's size
c             (POPREAD.F, OUTMIGRT.F; measured by herdldgsnap)
c   hl_cause  the death cause (1-3) of each age-sex class this month
c Included by: herdldg.f popdage.f burden.f Cullage.f mgmtaction.f
c predator.F TRANSPOP.F immigrat.f (each after arraysiz.inc)
      double precision hl_nst,hl_birth,hl_death,hl_dbur,hl_fbur,
     - hl_kill,hl_kexp,hl_rem,hl_mvin,hl_mvout,hl_imp
      integer hl_cause
      common/hldgacc/hl_nst(nsphx),hl_birth(nsphx),hl_death(3,nsphx),
     - hl_dbur(nsphx),hl_fbur(nsphx),hl_kill(nsphx),hl_kexp(nsphx),
     - hl_rem(nsphx),hl_mvin(nsphx),hl_mvout(nsphx),hl_imp(nsphx),
     - hl_cause(nagex,2,nsphx)
