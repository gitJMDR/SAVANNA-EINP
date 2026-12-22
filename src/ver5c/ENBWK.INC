c D-1 (print only): weekly energy-budget sums and condindx scalars, by herd,
c written to enbudwk.out (unit 151) by Svland.f after condindx. Nothing in
c the model reads them, so they change no result. Zeroed each week in Svland.f.
c   ebwk(k,n)   prpop-weighted sums for herd n over the week's cells (ENBUDGT.F):
c               1 prpop, 2 fme, 3 rqenm as first formed, 4 effc, 5 effi,
c               6 etrvf, 7 etrvh, 8 etrvv, 9 elac, 10 gescos, 11 grwcos,
c               12 thermcos, 13 rqenm total, 14 delwt before its clamp,
c               15 delwt after its clamp, 16 dry-matter intake kg/animal/d,
c               17 digest, 18 rnemem, 19 temper
c   cwkwt(k,n)  condindx scalars for herd n (CONDINDX.F): 1 cwtkg on entry,
c               2 cwtkg after adding delwtdt, 3 cwtkg after the clamps,
c               4 cwtkg final (rescaled), 5 delwtdt, 6 bwtexp, 7 bwmn, 8 bwmx,
c               9 bwst (6-9 as used in the clamps), 10 cond, 11 hpopt
c   effsatwk(n) satiation effect on intake for herd n (consume.f)
      integer nebwkf,ncwkwt
      parameter(nebwkf=19,ncwkwt=11)
      real ebwk,cwkwt,effsatwk
      common/enbwkc/ebwk(nebwkf,nsphx),cwkwt(ncwkwt,nsphx),
     -  effsatwk(nsphx)
