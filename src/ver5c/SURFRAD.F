      subroutine surfrad(narea)
c shading effects on radiation at soil surface and snow surface
c for soil PET and snowmelt
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'plprm.inc'
      include 'wdprm.inc'
      include 'templit.inc'
      include 'species.inc'
      include 'laindx.inc'
      include 'grdvar3.inc'
      include 'intercep.inc'
      include 'csom.inc'

      do nsub=1,nsubar
        if(subcvr(nsub,narea).gt.0.)then
          do nfac=1,nfacet
            nf=nfpnt(nfac,nsub,narea)
            cvr=cvrfac(nfac,nsub,narea) 
c overark = total k*lai for woody overstory
c totark = total k*lai for all plants
c grnark = green k*lai for all plants
            totark(nsub,nfac)=0.
            grnark(nsub,nfac)=0.
            grnarkov(nsub,nfac)=0.
            grnarkun(nsub,nfac)=0.
            overark(nsub,nfac)=0.
            herbark(nsub,nfac)=0.
            do nsp=1,nspmx
              nspt=nspec(nsp,nf)
              if(nspt.gt.0)then
                r=radk(nspt)*totlai(nsp,nsub,nfac)
                rgrn=radk(nspt)*grnlai(nsp,nsub,nfac)
c mix of clumped and dispersed woody plants where
c contagn is fraction in clumps on a subarea (not cell, assume subareas are spatially sep.)
c if trees are sparse and well-spaced, then understory and sides of tree will be fully lit from side
c for at least part of day, so the Beers law model of light penetrating straight down does not work
c if contagn=0 then lai facet = lai subarea
c contagn should not be 0, but perhaps somewhere between .05-1.0
c it could be quite low if a tall dense conical plant crown is well lit from the side
c and as tree cover gets low
c such plants would receive nearly full sunlight intensity
c  multiplying r by cvr converts lai from facet level to subarea basis
                if(nwdysp(nspt).ge.1)then
                  rdisp=r*cvr
                  rmix=r*contagn(nspt) + rdisp*(1.-contagn(nspt))
                  totark(nsub,nfac)=totark(nsub,nfac)+rmix
                  overark(nsub,nfac)=overark(nsub,nfac)+rmix

                  rdispgr=rgrn*cvr
                  rmixgr=rgrn*contagn(nspt)+rdispgr*(1.-contagn(nspt))
                  grnarksp(nsp,nsub,nfac)=rmixgr
                  grnark(nsub,nfac)=grnark(nsub,nfac)+
     -              grnarksp(nsp,nsub,nfac)
                  grnarkov(nsub,nfac)=grnarkov(nsub,nfac)+
     -              grnarksp(nsp,nsub,nfac)

                elseif(nwdysp(nspt).eq.0)then
                  totark(nsub,nfac)=totark(nsub,nfac)+r
                  herbark(nsub,nfac)=herbark(nsub,nfac)+r
                  grnarksp(nsp,nsub,nfac)=rgrn
                  grnark(nsub,nfac)=grnark(nsub,nfac)+
     -              grnarksp(nsp,nsub,nfac)
                  grnarkun(nsub,nfac)=grnarkun(nsub,nfac)+
     -              grnarksp(nsp,nsub,nfac)
                end if

              end if
            end do

c the "shade factors" calculated below are also called transmission coefficients
c they are the fractions of radiation passing through (not absorbed) by the canopy
c product of ext. coeff (k) and Lai (overark),

c woody overstory 
            x=amin1(overark(nsub,nfac),10.)
            ovshdfact(nsub,nfac)=exp(-x)
c herbaceous
            x=amin1(herbark(nsub,nfac),10.)
            hbshdfact(nsub,nfac)=exp(-x)

c total canopy - all leaf area
            x=amin1(totark(nsub,nfac),10.)
            canshdfact(nsub,nfac)=exp(-x)

 


c radiation reduction factor of total canopy and litter - for bare soil evap
c for comparison, the SPUR model uses a .75 mulch factor (minumum shdfac)
c litter biomass (mulch) - shade plus boundary layer effect
            biolit=(smetcis(1,nf)+sstrcis(1,nf))*2.5
            litshdfact(nsub,nfac)=alint(biolit,elitrevap,2)

          end do

        end if
      end do 

      return
      end
