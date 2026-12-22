C     Last change:  MBC  20 May 2003    9:38 pm
      subroutine water(narea,ntim)
c allocation of precipitation 
      include 'arraysiz.inc'
c MBC2026 A-14 (notes/154): ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'runcon.inc'
      include 'state.inc'
      include 'species.inc'
      include 'snowdep.inc'
      include 'snwprm.inc'
      include 'templit.inc'
      include 'laindx.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'csom.inc'
      include 'slprm.inc'
      include 'wdprm.inc'
      include 'plprm.inc'
      include 'watrfl.inc'
      include 'intercep.inc'
      include 'tvars.inc'
      include 'landhydr.inc'
      include 'geotherm.inc'
      include 'pptwk.inc'
      real runvoldt(nsubx)
      real snowred(nsubx,nfacx)
      real watr(nlay),watr0(nlay)



      integer mndy(12)
      data mndy/31,28,31,30,31,30,31,31,30,31,30,31/

      ndys=mndy(month)/ndtmn


c zero variables that could retain values from last area loop
c these are arrays!
      pdrain=0
      prunoff=0
      prevap=0
      bsevdm=0
      amelt=0
      pinterc=0
      intercpst=0
      runoffst=0
      runonst=0
      runon=0
      runonst=0
      arunon=0
      draindt=0
      arunoff=0
      adrng=0
      awinfl=0
      ainterc=0
      asnwredis=0
      apostrunwt=0
      pptsnwdt=0
      pptsnwst=0
      pptliqdt=0
      pptliqst=0

c precip per storm and per DT (week)
      pptstrm=real(pptst(narea))
      ppttotdt=real(pptdt(narea))

      nstrm=nstrmdt(narea)
      strmdt=float(nstrm)

c partition precip into snow and rain for storm and DT
      fday=dayln/24.
      fsnd=alint(tday,psntmp,2)
      fsnn=alint(tnite,psntmp,2)
      x=(fsnd*fday + fsnn*(1.-fday))
      pptsnwst=pptstrm * x
      pptliqst=pptstrm-pptsnwst
      pptsnwdt= ppttotdt * x
      pptliqdt=ppttotdt-pptsnwdt

c note - if there is snow on the ground and it is raining, the rain would actually
c go to the snowpack, however we will not model that because rain
c also has the opposite effect on snowpack, of accelerated melting, which is
c not modeled (ie heat of rain going to snowpack heat content, etc).
c at this time scale, just assume they offset so total liquid input from
c precip and melt is the same with rain and no snow as with rain on snow

c snow redistibution/modification due to slope/aspect
c interception by trees is handled elsewhere
      snowred=0
      if(iredissnow.gt.0.and.snowredis(narea).gt.0)then
        do nsub=1,nsubar
          if(subcvr(nsub,narea).gt.0.)then
            do nfac=1,nfacet
              snowred(nsub,nfac)=snowredis(narea)
              asnwredis(nsub,nfac)=asnwredis(nsub,nfac)+
     -         snowred(nsub,nfac)
            end do
          end if
        end do
      end if



c this section finds how precip in an average precip or snowmelt day is fractionated to
c runoff, bare soil evaporation, interception, and infiltration to different layers

c it bases everything on the mean precip in a precip day (storm size) for this DT (pptstrm)
c plus snowmelt per day


c interception - different rates for liquid and snow
c snow falls to ground, or melts and drips, or blows off
      if(pptstrm.gt.0.)then 
        frliq=pptliqst/(pptliqst+pptsnwst)

        do nsub=1,nsubar
        if(subcvr(nsub,narea).gt.0.)then
          do nfac=1,nfacet
            nf=nfpnt(nfac,nsub,narea)

            if(iredissnow.gt.0.and.snowred(nsub,nfac).gt.0.)then
              if(nstrm.gt.0)then
                snwredstrm=snowred(nsub,nfac)/strmdt
              else
                snwredstrm=snowred(nsub,nfac)
              end if
            else
              snwredstrm=0.
            end if

c loop over plants, calculating interception per storm based on lai
c for woody facets we will use the lai that accounts for contagion or lack thereof
c reasons - the rooted area may not be located under the canopy, but away from it
c         - and could get lateral influx from the sides
            hbint=0
            wdint=0 
            do nsp=1,nspmx
              nspt=nspec(nsp,nf)
              if(nspt.gt.0)Then
                if(nfac.gt.1.and.nwdysp(nspt).ge.1)then
                  tlaispp=tsublai(nsp,nsub)*(1.-contagn(nspt))+
     -                    totlai(nsp,nsub,nfac)*contagn(nspt)
                else
                  tlaispp=totlai(nsp,nsub,nfac)
                end if

c rain interception is in mm per storm = mm/lai * lai
                if(pptliqst.gt.0.)then
                  plintrn=plinterc(nspt,1)*tlaispp
                  plintrn=amin1(plintrn,pptliqst)
                else
                  plintrn=0.
                end if
c snow interception is in fraction of precip per lai
                snwt=pptsnwst+snwredstrm
                if(snwt.gt.0.)then
                  plintsn=snwt*plinterc(nspt,2)*tlaispp
                else
                  plintsn=0.
                end if
                plint=plintrn+plintsn

                if(nwdysp(nspt).eq.0)then
                  hbint=hbint+plint
                else 
                  wdint=wdint+plint
                end if
              end if
            end do
c litter - 2.5 converts C to B
            biolit=(smetcis(1,nf)+sstrcis(1,nf))*2.5
            biolit=biolit/cvrfac(nfac,nsub,narea)
c           frliq=pptliqst/(pptliqst+pptsnwst+snowred(nsub,nfac))
            tltint=(tltintc(1)*frliq+tltintc(2)*(1.-frliq))*biolit
c total interception per storm
            tint=hbint+wdint+tltint
            intercpst(nsub,nfac)=amin1(tint,pptstrm)
c fraction of precip that is intercepted per storm
            pinterc(nsub,nfac)=intercpst(nsub,nfac)/pptstrm 
          end do

        end if
        end do

      end if


c snow
c this is not a fractionation, it does actual changes in snowpack

c flag to indicate call to crusting model for gridcell
      icrcall=0

      tgeothrm=0.
c geothermal activity - increase temperature over whole cell
      if(igeotherm.eq.1)then
        if(geotherm(narea).gt.0)then
          tgeothrm=geotemp(geotherm(narea))
        end if
      end if

      do nsub=1,nsubar
        if(subcvr(nsub,narea).gt.0.)then
          do nfac=1,nfacet
            nf=nfpnt(nfac,nsub,narea)
            snodep(nsub,nfac)=0.
            amelt(nsub,nfac)=0.
            asnwevap(nsub,nfac)=0

            snwdt=pptsnwdt+snowred(nsub,nfac)
            if(lgc_onw.ne.0)call lgcb(lgc_wpsnw,pptsnwdt,nf)
            if(lgc_onw.ne.0)call lgcb(lgc_wsnrd,snowred(nsub,nfac),nf)
            if(snowat(nf).gt.0..or.snwdt.gt.0.)then

c subtract snow interception
              snowint=pinterc(nsub,nfac)*snwdt
              ainterc(nsub,nfac)=ainterc(nsub,nfac)+snowint
              snowthru=pptsnwdt-snowint
              if(lgc_onw.ne.0)call lgcb(lgc_wsnf,pptsnwdt,nf)
              if(lgc_onw.ne.0)call lgcb(lgc_wints,snowint,nf)
              if(lgc_onw.ne.0)call lgcwnf(nf)

c subtract blowing in certain habitats
c              snowthru=snowthru*1.

              call snowpak(dtmn,snowthru,tempermon,tday,tnite,
     -          dayln,pett,swrad,radgl(month),ovshdfact(nsub,nfac),
     -          tgeothrm,amelt(nsub,nfac),asnwevap(nsub,nfac),
     -          snowat(nf),snodep(nsub,nfac),snwdn)
              if(lgc_onw.ne.0)call lgcb(lgc_wmelt,amelt(nsub,nfac),nf)
              if(lgc_onw.ne.0)call lgcb(lgc_wsnev,asnwevap(nsub,nfac),nf)

c snow crusting - icrcall ensures called once per grid-cell only (ie on first facet)
              if(icrcall.eq.0)then
                icrcall=1
                call crust(narea)
              end if


            end if

c if snow has melted on any facet of the cell, set crust to 0
            if(snowat(nf).lt.0.1)ncrust(narea)=0

          end do
        end if
      end do


c fractionation again -  fractions to soil layers, to runoff

c the no run-off/run-on subareas

      do nsub=1,nsubar
        if(subcvr(nsub,narea).gt.0.)then

        nst=nstp(nsub,narea)
        if(irunof(nsub).eq.0)then
          do nfac=1,nfacet
            nf=nfpnt(nfac,nsub,narea)

            if(amelt(nsub,nfac).le.0.)then
              postrunwt=pptliqst -intercpst(nsub,nfac)
            else
              postrunwt=amelt(nsub,nfac)/dtmn
              if(strmdt.gt.0)then
                postrunwt=postrunwt+
     -           (pptliqst-intercpst(nsub,nfac))/strmdt
              end if
            end if
c MBC2026 C-9a (notes/229, M-227): the storm that sets the infiltration
c fractions includes the lateral water delivered this step, which the
c soil update below already adds to the water reaching the surface
            if(iredisrunoff.gt.0)then
              postrunwt=postrunwt+flowinmm(narea)/dtmn
            end if

            do l=1,nlay
              watr0(l)=swatr(l,nf)
            end do

            if(postrunwt.gt.0.)then
              call route(nf,nsub,nfac,nst,nlay,nldiag,postrunwt,watr)
            else
              watr=watr0
            end if

            call avgsoilwat(nf,nsub,nfac,nldiag,nlay,watr0,watr)
 
            prunoff(nsub,nfac)=0.
         end do   
        end if

      end if
      end do  

c get hydro unit (will be 1 if ihydro=0, see init)
      nunit=nhydunit(narea)


c the runoff subareas
      runvoltot=0.
      do nsub=1,nsubar

      if(subcvr(nsub,narea).gt.0.)Then
        nst=nstp(nsub,narea)

        if(irunof(nsub).eq.1)then
          runup=0.
          do nfac=1,nfacet
            nf=nfpnt(nfac,nsub,narea)
c prerunwt will be pre-runoff water input
c postrunwt will be post-runoff water input
c if snow melt is occurring, then use mean liquid water input to soil per day
c instead of per rainstorm
c amelt is per dt - convert to per day (ie. the storm day)
            if(amelt(nsub,nfac).le.0.)then
              prerunwt=pptliqst  - intercpst(nsub,nfac)
            else
              prerunwt=amelt(nsub,nfac)/dtmn
              if(strmdt.gt.0)then
                prerunwt=prerunwt+
     -           (pptliqst-intercpst(nsub,nfac))/strmdt
              end if
            end if

c if redistributing runoff, take amount from previous time-step,
c distribute evenly over time (to get an amt. per day for "storm"))
            if(iredisrunoff.gt.0)then
              prerunwt=prerunwt+flowinmm(narea)/dtmn
            end if

            do l=1,nlay
              watr0(l)=swatr(l,nf)
            end do


            if(prerunwt.gt.0.)then


              call runstrm(narea,nsub,nfac,nf,nst,prerunwt,
     -                     run)
               runoffst(nsub,nfac)=run
              postrunwt=prerunwt-runoffst(nsub,nfac)

              if(postrunwt.gt.0.)then
                call route(nf,nsub,nfac,nst,nlay,nldiag,postrunwt,watr)

c prunoff is fraction of total pre-runoff water inputs that runs off
                prunoff(nsub,nfac)=runoffst(nsub,nfac)/prerunwt
                runup=runup+runoffst(nsub,nfac)*cvrfac(nfac,nsub,narea)
              else
                watr=watr0
                prunoff(nsub,nfac)=0
              end if
            else
              watr=watr0
              prunoff(nsub,nfac)=0
            end if

            call avgsoilwat(nf,nsub,nfac,nldiag,nlay,watr0,watr)

          end do

c total volume per storm  m3 = mm * km2 * 1.e6m2/km2 * 1.e-3m/mm
c note cvrfac taken care of above, is in runup
          runvol=runup*cellsz*subcvr(nsub,narea)*1.e3
          runvoltot=runvoltot+runvol

        end if

      end if
      end do   

c total fraction of area that is runon
      areaon=0.
      irunonx=0
      do nsub=1,nsubar
        if(irunof(nsub).eq.2)then
          irunonx=1
          areaon=areaon+subcvr(nsub,narea)
        end if
      end do

c Runon Section

c do the runon areas
c distribute runon over runon areas in prop. to area
      if(areaon.gt.0.)then

        do nsub=1,nsubar
        if(subcvr(nsub,narea).gt.0.)then

          nst=nstp(nsub,narea)
          if(irunof(nsub).eq.2)then
            runonv=runvoltot*subcvr(nsub,narea)/areaon
c convert back to mm = m3 * 1/ (km2 * 1e6 m2/km2 * 1e-3m/mm)
            runonst(nsub)=runonv/(cellsz*subcvr(nsub,narea)*1.e3)

c determine proportion runoff for runon areas
c           expsub=0.
            do nfac=1,nfacet
              nf=nfpnt(nfac,nsub,narea)
              prerunwt=pptliqst+ runonst(nsub) + amelt(nsub,nfac)/dtmn
     -            - intercpst(nsub,nfac)

              if(amelt(nsub,nfac).le.0.)then
                prerunwt=pptliqst  - intercpst(nsub,nfac) +runonst(nsub)
              else
                prerunwt=runonst(nsub) + amelt(nsub,nfac)/dtmn
                if(strmdt.gt.0)then
                  prerunwt=prerunwt+
     -             (pptliqst-intercpst(nsub,nfac))/strmdt
                end if
              end if

c if redistributing runoff, take amount from previous time-step,
c distribute evenly over time (to get an amt. per day for "storm"))
              if(iredisrunoff.gt.0)then
                prerunwt=prerunwt+flowinmm(narea)/dtmn
              end if

              call runstrm(narea,nsub,nfac,nf,nst,prerunwt,
     -                     runoffst(nsub,nfac))
              postrunwt=prerunwt-runoffst(nsub,nfac)

              do l=1,nlay
                watr0(l)=swatr(l,nf)
              end do

              if(postrunwt.gt.0.)then
                call route(nf,nsub,nfac,nst,nlay,nldiag,postrunwt,watr)
                prunoff(nsub,nfac)=runoffst(nsub,nfac)/prerunwt
c               expsub=expsub+runoffst(nsub,nfac)*
c    -                cvrfac(nfac,nsub,narea)
              else
                watr=watr0
                prunoff(nsub,nfac)=0
              end if
  
              call avgsoilwat(nf,nsub,nfac,nldiag,nlay,watr0,watr)

            end do
c runoff - volume per storm (not used for anything from runon areas)
c note comment out expvol above
c           runvol= expsub*cellsz*subcvr(nsub,narea)*1.e3

          end if

        end if
        end do

      end if

c bare soil evap - fraction of post runoff water
 
c ndymx is number of days between storms (mean)
      dymx=float(ndys)/amax1(strmdt,1.)
      if(dymx.lt..35)then
        ndymx=0
      else if(dymx.gt..35.and.dymx.lt.1.)then
        ndymx=1
      else
        ndymx=dymx
      end if

      do nsub=1,nsubar
      if(subcvr(nsub,narea).gt.0.)then
        nst= nstp(nsub,narea)

        do nfac=1,nfacet
          nf=nfpnt(nfac,nsub,narea)
c bare soil evap (average storm) - none if snow + snow melt >0
          prerunwt=pptliqst + runonst(nsub) - intercpst(nsub,nfac)
          postrunwt=prerunwt-runoffst(nsub,nfac)
          if(postrunwt.gt.0.and.pets(nsub,nfac).gt.0..and.
     -      snowat(nf)+amelt(nsub,nfac).lt.0.001)then
            call bevap(nf,nst,ndymx,postrunwt,pets(nsub,nfac),evapst)
            prevap(nsub,nfac)=evapst/postrunwt
          end if
        end do

      end if
      end do


c ACTUAL FLOWS per DT based on proportions for precip EVENT

      do nsub=1,nsubar
      if(subcvr(nsub,narea).gt.0.)Then

        nst=nstp(nsub,narea)
        arunon(nsub)=runonst(nsub)*strmdt
        runvoldt(nsub)=0.

        do nfac=1,nfacet
          nf=nfpnt(nfac,nsub,narea)

c interception if rain, snow was handled above
c was subtracted from snowthru above before getting to snowpack
          rainint=pptliqdt*pinterc(nsub,nfac)
          ainterc(nsub,nfac)=ainterc(nsub,nfac)+rainint
          if(lgc_onw.ne.0)call lgcb(lgc_wrain,pptliqdt,nf)
          if(lgc_onw.ne.0)call lgcb(lgc_wintr,rainint,nf)
          if(lgc_onw.ne.0)call lgcb(lgc_wrnon,arunon(nsub),nf)

c net prerunoff precip and melt water input
          prerunwt=pptliqdt + arunon(nsub) + amelt(nsub,nfac)
     -          - rainint

c if redistributing runoff, take amount from previous time-step,
c here we use the whole amount per dt
          if(iredisrunoff.gt.0)then
            prerunwt=prerunwt+flowinmm(narea)
            if(lgc_onw.ne.0)call lgcb(lgc_wfdel,flowinmm(narea),nf)
            if(lgc_onw.ne.0)call lgcb(lgc_wfkp,flowinmm(narea),nf)
          end if

c subtract runoff to get actual post runoff water input to soil
          arunoff(nsub,nfac)=prunoff(nsub,nfac)*prerunwt
          apostrunwt(nsub,nfac)=prerunwt-arunoff(nsub,nfac)

c drainage

c reroute deep drainage to runoff instead, if soil is frozen
c some of the soil is frozen if there is still snowpack
c on frozen part, drainage will go to runoff
c as a way to simplify the code (drainage occurs when soil is saturated,
c so if frozen, the same quantity would runoff as would drain)
c MBC2026 C-8a (notes/230, M-223): the drainage is computed first; while
c snow lies on the facet, the share of the bottom layer's drainage given
c by the deck table frunfreeze becomes runoff. Before, the share was
c taken of the drainage before it was filled, and nothing was diverted.
          do l=1,3
            adrng(nsub,nfac,l)=apostrunwt(nsub,nfac)*
     -       pdrain(nsub,nfac,l)
          end do
          if(snowat(nf).gt.0.)then
            frzrun=adrng(nsub,nfac,3)*alint(snowat(nf),frunfreeze,2)
            adrng(nsub,nfac,3)=adrng(nsub,nfac,3)-frzrun
            arunoff(nsub,nfac)=arunoff(nsub,nfac)+frzrun
          end if
          if(lgc_onw.ne.0)call lgcb(lgc_wroff,arunoff(nsub,nfac),nf)
          if(lgc_onw.ne.0)call lgcb(lgc_wdrnr,adrng(nsub,nfac,3),nf)





          runvol=arunoff(nsub,nfac)*
     -     cellsz*cvrloc(nfac,nsub,narea)*1.e3
          runvoldt(nsub)=runvoldt(nsub)+runvol


c bare soil evap
          bsevdm(nsub,nfac)=prevap(nsub,nfac)*apostrunwt(nsub,nfac)



c find available water in each layer = swatr + ppt routed
          do l=1,nlay
            avlwat(nsub,nfac,l)=(swatr(l,nf)-wltp(l,nst))+
     -        apostrunwt(nsub,nfac)*pinfil(nsub,nfac,l)
            if(avlwat(nsub,nfac,l).lt.0.)avlwat(nsub,nfac,l)=0.
          end do

        end do

      end if

      end do


c compute total runoff plus deep drainage volume from grid-cell

      if(nunit.gt.0)then
        if(iredisrunoff.eq.1)then
          nb=nband(narea)
          isnk=isink(narea)
         else
          nb=1
          isnk=2
        end if

        if(isink(narea).gt.0)then

          do nsub=1,nsubar
            if(subcvr(nsub,narea).gt.0.)then

c drainage -
             do nfac=1,nfacet
               drnx=adrng(nsub,nfac,3)*cvrloc(nfac,nsub,narea)*1.e3*
     -          cellsz
               drnvolband(isnk,nb,nunit)=drnvolband(isnk,nb,nunit)+drnx
             end do

c note if runon subareas exist, only use runoff from those areas
c runoff from runoff subareas is all channeled to runon subareas
              if(irunonx.eq.0)Then
                runvolband(nb,nunit)=runvolband(nb,nunit)+
     -           runvoldt(nsub)
c if a sink cell, and in bottom band, runoff goes to stream
                if(isnk.eq.2.and.nb.eq.nbandsunit(nunit))then
                  runfrmsnk(nunit)=runfrmsnk(nunit)+runvoldt(nsub)
                end if
              else
                if(irunof(nsub).eq.2)then
                  runvolband(nb,nunit)=runvolband(nb,nunit)+
     -             runvoldt(nsub)
                  if(isnk.eq.2.and.nb.eq.nbandsunit(nunit))then
                    runfrmsnk(nunit)=runfrmsnk(nunit)+runvoldt(nsub)
                  end if
                end if
              end if
            end if
          end do

        end if


      end if

      return
      end


      subroutine swupdate(nf,nsub,nfac,narea)
c update soil water storage carryover to next time step
      include 'arraysiz.inc'
c MBC2026 A-14 (notes/154): ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'watrfl.inc'
      include 'tvars.inc'
      include 'state.inc'
      include 'runcon.inc'
      include 'species.inc'
      include 'landhydr.inc'
      include 'slprm.inc'
      include 'grdvar2.inc'
c dimension to nlayer
      dimension drn(3),tranl(3)

      nst=nstp(nsub,narea)


           
c infiltration and transpiration
      do l=1,nlay
        tranl(l)=0.
        do nsp=1,nspmx
          nspt=nspec(nsp,nf)
          if(nspt.ne.0)then
            tranl(l)=tranl(l)+twupl(nsp,l)
          end if
        end do  
        awinfl(nsub,nfac,l)=apostrunwt(nsub,nfac)*pinfil(nsub,nfac,l)
        swatr(l,nf)=swatr(l,nf)+awinfl(nsub,nfac,l)-tranl(l)
        if(lgc_onw.ne.0)call lgcb(lgc_winf+l-1,awinfl(nsub,nfac,l),nf)
        if(lgc_onw.ne.0)call lgcb(lgc_wtran+l-1,tranl(l),nf)
      end do

c remove bare soil evap from top soil
      swatr(1,nf)=swatr(1,nf)-bsevdm(nsub,nfac)
      if(lgc_onw.ne.0)call lgcb(lgc_wbsev,bsevdm(nsub,nfac),nf)
      if(lgc_onw.ne.0)call lgcwpg(nsub,nfac,nf)





c drain if still >fcap
c although precip was drained in route routine based on a single precip event, 
c there still may be excess water in soil at end of time step
c as total water input per dt may be greater that use
c this amount will be added to accumulator 'adrng' in accum
c swatr(1,nf) is passed as a pointer here
      call drain(nf,nst,nlay,swatr(1,nf),drn)
      if(lgc_onw.ne.0)call lgcwdr(drn,nf)
      do l=1,nlay
        draindt(nsub,nfac,l)=drn(l)
      end do

c add drainage to baseflow pool (m3)
      nunit=nhydunit(narea)
      if(nunit.gt.0)then
        basewater(nunit)=basewater(nunit)+
     -      draindt(nsub,nfac,3)*cvrloc(nfac,nsub,narea)*1.e3*cellsz
      end if

c MBC2026 C-8b (notes/231, M-229): diffusion moved no water; removed

      return
      end


      subroutine avgsoilwat(nf,nsub,nfac,nldiag,nlay,watr0,watr)
      include 'arraysiz.inc'
      include 'watrfl.inc'
      common /swdiags/swdiag(3),nswdiag

      real watr(nlay),watr0(nlay)

c mean water content for time step -
c mean of values right after infiltration and at begin of time step
c reason - due to long time step, infil water may be all used during the
c time step and not show up as getting into the layer when it really did
      do l=1,nlay
        swtravg(nsub,nfac,l)=(watr0(l)+watr(l))/2.
      end do
c mean for diagnostic location - accumulating over the month
      if(nf.eq.nldiag)then
        nswdiag=nswdiag+1
        do l=1,nlay
          swdiag(l)=swdiag(l)+swtravg(nsub,nfac,l)
        end do
      end if

      return
      end
