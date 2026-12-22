      common /cndprm/bwtmn(nsphx),bwtmx(nsphx),digest(nsphx),
     -emetab(nsphx),wtlrmx(nsphx),wtgrmx(nsphx),trvcsh(nsphx),
     -trvcsv(nsphx),perslp(nsphx),bwtexp(nsphx),
     -bodsiz(nsphx,5),pagsx(nsphx,5),irqop(nsphx),imlkop(nsphx),
     -itrvop(nsphx),isnwop(nsphx),igestop(nsphx),igrwthop(nsphx),
     -ienrequnit(nsphx),ientrvunit(nsphx),grwthcost(2,nsphx),
     -briskh(nsphx),lactcost(nsphx),
     -snwtrvu(nsphx),snwtrvb(nsphx),snwtrvn(nsphx),
     -enuseinrat(2,3,nsphx),enusemn(nsphx),enusemx(nsphx),
     -ithermop(nsphx),thermcond(2,nsphx),thermregf(nsphx),
     -crittemp(2,nsphx),frbed(nsphx),walkrtfd(nsphx),walkrtmv(nsphx),
c dimension to nsphx,12
     -pergest(12,nsphx),gestcost(12,nsphx),pregnrt(nsphx),
     -emilk(12,nsphx),dstrvm(12,nsphx),lactmo(12,nsphx),
     -trvhour(12,nsphx),eathour(12,nsphx),
c dimension to 2,2,nsphx
     -tvdswt(2,2,nsphx)
      real lactcost
      integer lactmo
