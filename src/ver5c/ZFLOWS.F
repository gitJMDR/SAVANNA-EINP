      subroutine zflows(nspmx,nlay,ifiref)
c zero out biomass and N flows to plants
      include 'arraysiz.inc'
      include 'tvars.inc'
c
      cmblitn=0.

      do 1 nsp=1,nspmx
c
c zero plant biomass flows
        glfgr(nsp)=0.
        grinwd(nsp)=0.
        grinrt(nsp)=0.
        wdgr(nsp)=0.
        rtgr(nsp)=0.
        flgr(nsp)=0.
        rsvgr(nsp)=0.
c
c zero herbivory biomass flows
        herbrg(nsp)=0.
        herbrw(nsp)=0.
        herbrc(nsp)=0.
        herbrd(nsp)=0.
        herbrs(nsp)=0.
c zero herbivory N flows
        herbrn(nsp)=0.
        herbrm(nsp)=0.
        herbrf(nsp)=0.

c
c zero flows to litter and standing dead
c  1-tissue death in producer
c  2-plant death in hrbdth,shrbdth,treepop
c  3-due to herbivory (wastage, plant killing)
c  4-due to fire
c
        kk=3
        if(ifiref.eq.1)kk=4
        do 2 k=1,kk
c fine wood
          dthfw(nsp,k)=0.
          dthnfw(nsp,k)=0.
c coarse wood
          dthcw(nsp,k)=0.
          dthncw(nsp,k)=0.
c current wood
          dthcg(nsp,k)=0.
          dthncg(nsp,k)=0.
c fine root
          dthfr(nsp,k)=0.
          dthnfr(nsp,k)=0.
c coarse root
          dthcr(nsp,k)=0.
          dthncr(nsp,k)=0.
c crown (herbaceous) - MBC2026 S49 (notes/55): the only death-flow pair that was
c never zeroed. dthcrw/dthncrw are (nsppx,4) per-cell scratch like every sibling
c above; the k=3 herbivory slot (set only in consrmv, consume.f:998) persisted and
c was re-applied in cells not grazed that step (decomp.f:114, Bupdate.f:141).
          dthcrw(nsp,k)=0.
          dthncrw(nsp,k)=0.
c live leaf to litter
          flbltb(nsp,k)=0.
          flnltn(nsp,k)=0.
c live leaf to standing dead
          flbdb(nsp,k)=0.
          flndn(nsp,k)=0.
c fine wood (or stems) to standing dead
          fwbdb(nsp,k)=0.
          fwndn(nsp,k)=0.
c standing dead to litter
          fdbltb(nsp,k)=0.
          fdnltn(nsp,k)=0.
2       continue

c repro to litter, fruit, seed
        frbltb(nsp)=0. 
        frnltn(nsp)=0.
        frbfruit(nsp)=0. 
        frnfruit(nsp)=0.
        frbseed(nsp)=0.
        frnseed(nsp)=0.
c fruit to litter, seed to litter
        ffbltb(nsp)=0.
        ffnltn(nsp)=0.
        fsbltb(nsp)=0.
        fsnltn(nsp)=0.


c N,water uptake
        do 3 l=1,nlay
          twupl(nsp,l)=0.
          tnupl(nsp,l)=0.
          uptkrt(nsp,l)=0.
3       continue
        excessn(nsp)=0.
c
1     continue
      return
      end
