c D-4 (print only): each herd's weekly intake split by the snow depth of the
c facet it was eaten in, written to snowintk.out (unit 152) by Svland.f after
c the D-1 enbudwk.out rows. Nothing in the model reads these, so they change
c no result. snkwk is zeroed each week in Svland.f.
c   fbhsnw(nsp,nsub,nfac) herbaceous buried share fbury of the current cell
c               (SNOWBURY.F); zeroed at entry, so 0 where there is no snow
c   snkef(t,n), snkbu(t,n), snklm(t,n)  for herd n and its current plant:
c               effs, buried share and snow-limited share of tissue t
c               (1 g, 2 d, 3 w, 4 c, as gintkt, dintkt, wintkt, cintkt),
c               weighted by demand over browse size classes (consume.f)
c   isnkhb(n)   current plant of herd n: 1 herbaceous, 2 browse
c   ksnkcl(n)   snow-depth class 1-9 of the current facet for herd n
c   snkdp(n)    snow depth snodep of the current facet for herd n, cm
c   snkwk(k,j,n) weekly sums for herd n, j = 1 herbaceous, 2 browse:
c               1 intake, 2-10 intake by depth class, 11 intake x depth,
c               12 intake x effs, 13 intake x buried share, 14 snow-limited
c               intake (intake in g dry matter per step, herd total),
c               15-23 popfac by depth class, 24 popfac total
c   depth classes (cm): 0, (0,15], (15,30], (30,50], (50,65], (65,75],
c               (75,85], (85,100], over 100
      integer nsnkwk
      parameter(nsnkwk=24)
      integer isnkhb,ksnkcl
      real fbhsnw,snkef,snkbu,snklm,snkdp,snkwk
      common/snwikc/fbhsnw(nsppx,nsubx,nfacx),snkef(4,nsphx),
     -  snkbu(4,nsphx),snklm(4,nsphx),snkdp(nsphx),
     -  snkwk(nsnkwk,2,nsphx),isnkhb(nsphx),ksnkcl(nsphx)
