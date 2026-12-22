      subroutine potnpp(narea,nf,nfac,nsub,nsp,nspt)
c calculate photosynthesis rate and corresponding stomatal conductance

      include 'arraysiz.inc'
      include 'effnpp.inc'
      include 'plprm.inc'
      include 'templit.inc'
      include 'grdvar1.inc'
      include 'grdvar3.inc'
      include 'state.inc'
      include 'runcon.inc'
      include 'paccum.inc'
      include 'wdprm.inc'
      include 'laindx.inc'
      include 'watrfl.inc'
      include 'snowdep.inc'


c estimate C assimilation rate - anet
c as affected by water, light, temperature, plant nitrogen

c effect of soil water
      
      efwp(nsp)=alint(wtrlvl(nsp),ewgr(1,1,nspt),2)
c effect of temperature
c temperature of herb when snow is at least <0
      if(nwdysp(nspt).eq.0.and.snowat(nf).gt.0.)then
        tdaypl=amin1(tday,0.)
      else
        tdaypl=tday
      end if
      eftp(nsp)=opttemp(1.,tdaypl,tcsm(1,nspt),tcsm(2,nspt),
     - tcsm(3,nspt))

c effect of leaf N
      eflfnp(nsp)=alint(plfnb(nsp),elfnps(1,1,nspt),2)

c effect of low plant nitrogen:biomass (excess C)
c      grlfn=plfnb(nsp)*gbiom(nsp,nf)
c      othrn=actvn(nsp)-grlfn 
c      othrnb=othrn/(wood(nsp,nf)+root(nsp,nf)+rsrvs(nsp,nf)+1.e-6)
c      efnp(nsp)=alint(othrnb,enps(1,1,nspt),2)
      efnp(nsp)=alint(actvbnc(nsp),enps(1,1,nspt),2)

c effect of CO2
      efco2(nsp)=alint(co2ppm,eco2ps(1,1,nspt),3)

c effect of shoot/root
      sr=gbiom(nsp,nf)/(root(nsp,nf)+1.e-6)
      efsrp(nsp)=alint(sr,esrp(1,1,nspt),2)

c herbaceous net assimilation rate - umolCO2/m2/sec
      if(nwdysp(nspt).eq.0)then

c light response curve 
c if par is in mmol photons/m2/sec and pnetmx is umolCO2/m2/s 
c alpha is umol CO2/mmol photons
c each of 4 canopy layers, .25 of lai in each
        anet(nsp)=0
        do nl=1,4
          parx=par*shdfacthb(nl)
          anlay=alpha(nspt)*
     -     parx/sqrt(1.+(alpha(nspt)*parx/pnetmx(nspt))**2)
          anet(nsp)=anet(nsp)+anlay*.25
        end do

        eflp(nsp)=anet(nsp)/pnetmx(nspt)

        effmult=amin1(efwp(nsp),efsrp(nsp))*eftp(nsp)*
     -   efco2(nsp)*efnp(nsp)

       anet(nsp)=anet(nsp)*effmult


c woody plant net assimilation rates - by size class and canopy layer
c .25 of lai in each layer
c also compute leaf-area weighted cs (for output purposes)
      else
        anet(nsp)=0
        eflp(nsp)=0

        effmult=amin1(efwp(nsp),efsrp(nsp))*eftp(nsp)*efco2(nsp)
     -   *efnp(nsp)
        do n=1,6
          anetsiz(n,nsp)=0
          nsiz=npsize(n,nsp,nfac,nsub)
c MBC2026 S52 (notes/60): effmult is a loop-invariant scalar set above the loop.
c Zeroing it in place for a snow-buried size class leaked the 0 forward into every
c LATER (taller, less-buried) size class of the same species. Apply the burial
c test to a per-size-class copy so each class is judged on its own cantop(nsiz).
          effmultn=effmult
          if(snodep(nsub,nfac).gt.cantop(nsiz,nspt))effmultn=0
          do nl=1,4
            if(frlai(n,nspt,nfac,nsub).gt.0.)then
              parx=par*shdfactsiz(nl,n,nsp)
              anlay= alpha(nspt)*parx /
     -         sqrt(1.+(alpha(nspt)*parx/pnetmx(nspt))**2)
              anetsiz(n,nsp)=anetsiz(n,nsp)+anlay*.25
              efl=anlay/pnetmx(nspt)
              frl=.25*frlai(n,nspt,nfac,nsub)
              eflp(nsp)=eflp(nsp) + efl*frl
            else
              anetsiz(n,nsp)=0
            end if
          end do
          anetsiz(n,nsp)=anetsiz(n,nsp)*effmultn
          anet(nsp)=anet(nsp)+anetsiz(n,nsp)*frlai(n,nspt,nfac,nsub)
        end do

      end if
      


c stomatal conductance mol/m2/sec
      if(nwdysp(nspt).eq.0)then 
        if(anet(nsp).gt.0.)then 
          cs(nsp)=csfixa(nspt) + csfixb(nspt) * 
     -          (anet(nsp)* relh(month) / co2ppm)
        else
          cs(nsp)=0.
        end if
      else
        cs(nsp)=0.
        xx=relh(month)/co2ppm
c MBC2020 if no Ps, don't allow cs >0
        do n=1,6
          if(anetsiz(n,nsp).gt.0.)then
            cssiz(n,nsp)=csfixa(nspt) + csfixb(nspt)*anetsiz(n,nsp)*xx
            cs(nsp)=cs(nsp)+frlai(n,nspt,nfac,nsub)*cssiz(n,nsp)
          else
            cssiz(n,nsp)=0.
          end if
        end do
      end if

      return
      end


