      subroutine snowpak(dtsnw,snowthru,tave,tday,tnite,dayln,
     -pet,swrslp,swrflt,shdfact,tgeothrm,ameltdt,evapdt,snowat,snodep,
     -snoden)
c a simple snowpack model
      include 'arraysiz.inc'
c MBC2026 A-14 (notes/154): ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'snwprm.inc'

      include 'runcon.inc'
      
c return amelt - melt per dt, evapdt - evap per dt (mm)
c determine the snow pack, melt snow, and evaporate from the snow pack
c precipitation will occur as snow when the average
c temperature is less then 0. deg c

c add precip to snowpack water
      snowat=snowat+ snowthru


      amelt=0.


c cooler temperatures due to overstory shade
c approx as used in MTCLIM for tiltfac effect
c 2deg for a 100% change in radiation
      tdel=(-2. + shdfact*2.)
      tdayfac=tday+tdel

c no effect on nite temp - store in new variable so as not to return
c a changed value for tnite
      tnitefac=tnite

c geothermal warming
      if(tgeothrm.gt.0.)then
        tdayfac=tdayfac+tgeothrm
        tnitefac=tnitefac+tgeothrm
      end if


c calculate day and night melt rates - mm/day
      
      if(tnitefac.gt.tmltmnit)then
        ameltn=rmltsn*(tnitefac-tmltmnit)
      else
        ameltn=0.
      end if
      if(tdayfac.gt.tmltmday)then
        ameltd=rmltsn*(tdayfac-tmltmday)
      else
        ameltd=0.
      end if

c total melt rate mm/d
      fday=dayln/24.
      amelt=(1.-fday)*ameltn + fday*ameltd


c determine fraction of melt from shortwave vs. longwave
c purpose to include a slope effect while using the simple model

      if(amelt.gt.0.)then
c use Swinbank linear eqn (99% accurate) 
c for longwave (see Monteith 73) W/m2 = J/m2/s
c though atmos emmisiv is <1, this leads to a 
c net emmision of radiation from snow even when temp>0
c if snow temp is 0 if melting then
c snow longwave: qlws=315.+5.*0.
c sky longwave:  qlwa=315.+5.*tave
c net:  qlwn=qlwa-qlws = 5.*tave
c do this for day and night
        qlwnn=5.*tnitefac
        qlwnn=amax1(0.,qlwnn)
        qlwnd=5.*tdayfac
        qlwnd=amax1(0.,qlwnd)
        qlwn=qlwnn*(1.-fday)+qlwnd*fday
c convert to MJ/m2/d = J/m2/s * s/day * MJ/J
        qlwn=qlwn*86400.*1.e-6
c shortwave absorbed MJ/m2/d - snow albedo of .7
        qsw=swrslp*.3*shdfact
c total and fractions
        trad=qlwn+qsw
        fsw=qsw/trad
        flw=1.-fsw
c increase that fraction of amelt that is shortwave due to tiltfact
        ameltsw=amelt*fsw
        ameltlw=amelt*flw
        tiltfac=swrslp/(swrflt+1.e-6)
        amelt=ameltlw+ameltsw*tiltfac
      end if

c   evaporate water from the snow pack (& sublimation) when pet >0 and Tday >-3
c   coeff .87 accounts for diff between latent heats of sublimation and vaporization
c   is ratio of latent heat of vaporization (2.48MJ/kg @20C) and sublimation (2.83MJ/kg)
      if(pet.gt.0..and.tave.gt.etsnwev(1,1) )then
        evap=shdfact*pet*.87 * alint(tave,etsnwev,2)
        amelt=amelt-evap
        amelt=amax1(0.,amelt)
        evapdt=evap*dtsnw
      else
        evapdt=0.
      end if

c update 
      ameltdt=amelt*dtsnw
      xloss=ameltdt+evapdt
      if(xloss.gt.snowat.and.xloss.gt.0.)then
        ameltdt=ameltdt/xloss * snowat
        evapdt=evapdt/xloss * snowat
      end if

      snowat=snowat - ameltdt -evapdt
      
      if(lgc_onw.ne.0)call lgcpre(snowat)
      snowat=amax1(snowat,0.)
      if(lgc_onw.ne.0)call lgcwsk(snowat)

c do not allow < .1mm snow water - very small amt of snow (eg 1.e-6) is
c unrealistic and leads to problems elsewhere in the model eg where
c plant temperature set to 0 when snow on ground
      if(snowat.lt..1)then
        ameltdt=ameltdt+snowat
        snowat=0
      end if
      



c depth snow in pack - convert to cm
c density (mm water/mm depth) depends on mean monthly temperature
c eihter a function of month and SWE or temperature
      if(isnowden.eq.1)then
        snoden=snodenmon(month)*alint(snowat,sdnswe,4)
      else
        snoden=alint(tave,sdntmp,2)
      endif
c cm snow = mm water * mm depth/mm water * cm/mm
      snodep=(snowat/snoden) *.1
     
        
      return

      end
