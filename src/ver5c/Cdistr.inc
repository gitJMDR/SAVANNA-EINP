      common/cdistr/prfgmn(nsphx),prfbmn(nsphx),prefam(2,nsphx),
     -reqf(nsphx),reqm(nsphx),rqmnrl(nsphx),dispr(nsphx),watreq(nsphx),
     -pslope(2,3,nsphx),pshcv(2,2,nsphx),pelev(2,2,nsphx),
     -pdisw(2,3,nsphx),pthcv(2,2,nsphx),pforage(2,3,nsphx),
     -psnow(2,3,nsphx),prdhb(nsphx),prdbr(nsphx),ptemper(2,4,nsphx),
     -pfire(2,3,nsphx),pgreenhb(2,2,nsphx),pdeadhb(2,2,nsphx),
     -hdenmx(12,nsphx),hdenmn(12,nsphx),eminr(nsphx,nwatrx),
c D-108 (S51): prfwtr is a per-WATER-TYPE scratch array -- it is written and
c read only as prfwtr(nw), nw=1,nwatr (distrib.f:1003,1005,1007,1017) -- so its
c bound is nwatrx, not the herbivore-species bound it was declared with. No-op
c today because nsphx and nwatrx are both 12; silent corruption of emetintk the
c moment either parameter changes.
     -prfwtr(nwatrx),emetintk(2,2,nsphx),pdiswmon(12,nsphx),
     -idnoise,xmnns,xmxns,
     -esnowemmig(2,2,nsphx),ecrustemmig(2,2,nsphx),
     -iauacc,anunit(nsphx),itgrzsp(nsphx),
     -wtzone(20,nsphx)
      integer rqmnrl
