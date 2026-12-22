      common/fuelmoist/fuelmoistcell,fuelmoist(nsubx,nfacx),extinctm,
     -herbmoist(nsubx,nfacx),woodymoist(nsubx,nfacx),
     -fueltotfac(nsubx,nfacx),fueltotcell,fueldep(nsubx,nfacx),
     -sav(nsubx,nfacx),fm1,fm10,fm100(ncellx),fm1000(ncellx),
     -fuelmoist_dead(nsubx,nfacx),firecarry(nsubx,nfacx),
     -curing(nsubx,nfacx),
c H-9 candidate D (F13): each cell's own fm1 and fm10, set in Svland.f's weekly
c cell loop and read back by fuelmoistall.f; appended, so offsets are unchanged
     -fm1c(ncellx),fm10c(ncellx)
c curing(nsub,nfac): herbaceous cured fraction (%) = 100 - live% (set in
c fuelmoistall when ifiremod=4); read by the F4 prescription engine (cure_min).
c Appended at the end of /fuelmoist/ so existing member offsets are unchanged.
  
