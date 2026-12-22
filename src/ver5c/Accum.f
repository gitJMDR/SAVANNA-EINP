      subroutine accum(ncel,narea,nsub,nfac,nf)
c accumulate flows for diagnostic cell, or veg types
c ncel may be the value of a diag cell or veg type
      include 'arraysiz.inc'
      include 'paccum.inc'
      include 'faccum.inc'
      include 'tvars.inc'
      include 'watrfl.inc'
      include 'runcon.inc'
      include 'plprm.inc'
      include 'species.inc'
      include 'treegr.inc'
      include 'effnpp.inc'
      include 'grdvar1.inc'
      include 'grdvar3.inc'
      include 'state.inc'
      include 'pptwk.inc'
      include 'landhydr.inc'
      include 'snwprm.inc'
      integer ipptseas(12)
      data ipptseas/1,1,2,2,2,3,3,3,4,4,1,1/

 
c accumulators - for facets in subareas

        fppt(nsub,nfac,ncel)=fppt(nsub,nfac,ncel)+real(pptdt(narea))


        if(iredissnow.gt.0)then
          fblowsnw(nsub,nfac,ncel)=fblowsnw(nsub,nfac,ncel)+
     -     asnwredis(nsub,nfac)
        end if
        if(iredisrunoff.eq.1)then
          fflwin(nsub,nfac,ncel)=fflwin(nsub,nfac,ncel)+flowinmm(narea)
        end if
        fsnwev(nsub,nfac,ncel)=fsnwev(nsub,nfac,ncel)+
     -   asnwevap(nsub,nfac)
        fron(nsub,nfac,ncel)=fron(nsub,nfac,ncel)+runonw(nsub)
        fbsev(nsub,nfac,ncel)=fbsev(nsub,nfac,ncel)+bsevdm(nsub,nfac)
        fdrn(nsub,nfac,ncel)=fdrn(nsub,nfac,ncel)+
     -  (adrng(nsub,nfac,3)+draindt(nsub,nfac,3))
        frun(nsub,nfac,ncel)=frun(nsub,nfac,ncel)+arunoff(nsub,nfac)
        finterc(nsub,nfac,ncel)=finterc(nsub,nfac,ncel)
     -       +ainterc(nsub,nfac)
        fwtbluse(nsub,nfac,ncel)=fwtbluse(nsub,nfac,ncel)+
     -     wtbluse(nsub,nfac)
        if(nsub.eq.1.and.nfac.eq.1)then
          is=ipptseas(month)
          fssnppt(ncel,is)=fssnppt(ncel,is)+  real(pptdt(narea))
        end if

        do nsp=1,nspmx
          nspt=nspec(nsp,nf)
c accumulators - for species within facets in subareas
          if(nspt.gt.0)then
            anp=shgr(nsp)+flgr(nsp)+grinrt(nsp)
            fsnpp(nsp,nsub,nfac,ncel)=fsnpp(nsp,nsub,nfac,ncel)+anp
            fbnpp(nsp,nsub,nfac,ncel)=fbnpp(nsp,nsub,nfac,ncel)+
     -        blgr(nsp)
            fscagr(nsp,nsub,nfac,ncel)=fscagr(nsp,nsub,nfac,ncel)
     -       +grcag(nsp)
c cag?
            tcon=herbrg(nsp)+herbrw(nsp)+herbrd(nsp)+herbrs(nsp)+
     -        herbrc(nsp)
            fcons(nsp,nsub,nfac,ncel)=fcons(nsp,nsub,nfac,ncel)+
     -        tcon
            if(nwdysp(nspt).eq.0)then
              tbio=gbiom(nsp,nf)+wood(nsp,nf)+dedb(nsp,nf)
            else
              tbio=gbiom(nsp,nf)
            end if
            fpkbio(nsp,nsub,nfac,ncel)=
     -        amax1(tbio,fpkbio(nsp,nsub,nfac,ncel))
            do l=1,3
              fsptran(nsp,nsub,nfac,ncel)=fsptran(nsp,nsub,nfac,ncel)+
     -        twupl(nsp,l)
            end do
            fspwtbl(nsp,nsub,nfac,ncel)=fspwtbl(nsp,nsub,nfac,ncel)+
     -        wtblspp(nsp,nsub,nfac)

c for scaling up at end in vegrep routine to find WUE, mult by cvr here
            if(ivegacc.eq.3)then
              x=subcvr(nsub,narea)
              fsnpp(nsp,nsub,nfac,ncel)=fsnpp(nsp,nsub,nfac,ncel)*x
              fbnpp(nsp,nsub,nfac,ncel)=fbnpp(nsp,nsub,nfac,ncel)*x
              fcons(nsp,nsub,nfac,ncel)=fcons(nsp,nsub,nfac,ncel)*x
              fpkbio(nsp,nsub,nfac,ncel)=fpkbio(nsp,nsub,nfac,ncel)*x
              fsptran(nsp,nsub,nfac,ncel)=fsptran(nsp,nsub,nfac,ncel)*x
            end if


c accumulators for transpiration,
            do l=1,3
c   within facet
              ftran(nsub,nfac,ncel)=ftran(nsub,nfac,ncel)+
     -         twupl(nsp,l)
            end do 
          end if

        end do  
      return
      end
