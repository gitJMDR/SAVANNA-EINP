      subroutine weather(narea,ntim)
c weather variables computed for grid-cell from elevation, etc.
      include 'arraysiz.inc'
      include 'templit.inc'
      include 'state.inc'
      include 'watrfl.inc' 
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'laindx.inc'
      include 'tvars.inc'
      include 'runcon.inc'
      include 'sppmix.inc'
      include 'vegmgmt.inc'
      dimension mfdy(12)
c stephan-boltzman constant W/m2/deg**4 = J/m2/s/deg**4
      data sigma/5.5668e-8/
      data mfdy/1,32,60,91,121,152,182,213,244,274,
     -307,335/

c radiation variables units
c     W/m2=J/m2/s - par, swradint, swradint24
c     MJ/m2/d - radsite, swrad


c esat in kPa - a statement function
c see Dilley(1968) J. Appl. Met. 7:717
      esat(t)=.61078*exp(17.27*t/(237.3+t))

c here is another one that corrects for atmos pressure (mb)
c     esat(t) = [1.0007 + (.00000346 * P)] * [.61121 exp[(17.502*T)/(T+240.97)]]




c daylength in hours and seconds, sun angles
      jday=mfdy(month)+dtmn*(ntim-1)
      alatdeg=float(latdeg(narea))/10
      call daylength(alatdeg,jday,dayln,dec,sinphi)

c use prescribed monthly global radiation values (daily MJ/m2)
      if(iradcalc.eq.0)then
        radsite=radgl(month)
      end if

c use calculated mean global radiation values
      if(iradcalc.eq.1)then
        radsite=radgbase(ntim,month)
      end if

c estimate cloudiness (tenths) based on monthly precip (mm) 
c and water vapor (Pa) using Nikolov and Zeller eqn.
c  - assumes atmos. water vapor is same as at main base
      pr=ppt(narea)
      nveg=vegtype(1,narea)
      if(irrigate(nveg).eq.1)pr=pr-waterrate(nveg,month)
      cldsite=10.-1.155* sqrt(ebase(month)/(pr+1.e-6))
      cldsite=amax1(0.,cldsite)

c calculate global radiation (daily MJ/m2) dynamically
      if(iradcalc.eq.2)then
c radiation is calculated from cloud cover
c estimate of radiation for site based on Bonan eqn and the extraterr. rad.
c  - assumes extraterr. rad is same as at main base
c  - for larger scales, will need to compute rad0 (extraterr) for each loc.
c  - could use the Nikolov and Zeller method (method 2 in solarmon) for speed
        radsite=rad0base(ntim,month)*(cldbeta-.03259*cldsite)-cldalpha
      end if



c calculate effect of slope/aspect on radiation and temp       
      aspdeg=aspect(narea)
      slpdeg=slope(narea)
      call sloperad(jday,radgl(month),dayln,alatdeg,dec,
     -              slpdeg,aspdeg,obscfac,tiltfac)

c radiation (MJ/m2) corrected for slope/aspect          
      swrad=radsite*tiltfac

 
c convert rad from MJ/m2/d to J/m2/s(=W/m2)
c (daily total to intensity during daylite hours)
c J/m2/s = MJ/m2/d * d/hr * hr/3600s * 1.e6J/MJ
      swradintday=swrad*1.e6/(3600.*dayln)
c mean intensity over 24 hours J/m2/s
      swradint24=swrad*1.e6/(3600.*24.)

c ratio of daily global to extra-terrestrial irradiance
c assume same all day long - see Spitters et al (1986)
      fsun=1.-cldsite/10.
      atmtr=0.20+.56*fsun
      if(atmtr.gt.0.75)fdiffrad=.23
      if(atmtr.le.0.75.and.atmtr.gt.0.35)fdiffrad=1.33-1.46*atmtr
      if(atmtr.le.0.35.and.atmtr.gt.0.07)fdiffrad=1.-2.3*(atmtr-0.07)**2
      if(atmtr.le.0.07)fdiffrad=1.0

c convert total SW radiation (MW/m2/day) to PAR intensity (mmol/m2/s)
c during daylight
c PAR will not be affected by tiltfac
c W/m2  = MW/m2/d * d/hr * hr/3600s * 1.e6W/MW = MW/m2/d * 1/dayln * 1.e6/3600
c to convert W/m2 to mmol photons/m2/s  PAR
c mmol/m2/s = W/m2 * .0045*.4
c 1e6/3.6e3 * .0045*.4 = .50 !
c note, daylength could be zero at high and low latitudes
      if(dayln.gt.0.)then
        cnvpar=.5/dayln 
        par=radsite*cnvpar
      else
        par=0.
      end if

c direct and diffuse par intensities on a horiz plane
      pardir=par*(1.-fdiffrad)
      pardiff=par*fdiffrad
c parsp is direct rad on surf. perp. to beam - mmol/m2 proj area/s
c sinphi is sine of mean sun elevation angle
      parsp=pardir/sinphi
         
c find temperatures
      call temperatures(narea,ntim)

c atmos pressure kPa - eqn in Appen. A10 Pearcy et al
      elevatn=float(elev(narea))
      press=101.325*(1.-(2.257e-5*elevatn))**5.2553

c vapor pressure at mean daily temp using mean daily relh (kPa)
      eair=relh(month)*esat(temper)

c wind m/s
      windsp=wind(month)

c air properties for 24 hour period
      call air(temper,eair,press,
     -  vdef,wdef,slpvpt,lambda,rho,gamma,esatair)
c air properties for daylight hours
      call air(tday,eair,press,
     -  vdefday,wdefday,slpvptday,lambdaday,rhoday,gammaday,esatairday)


c calculate windspeeds and aerodynamic resistances in each patch
      do nsub=1,nsubar
        if(subcvr(nsub,narea).gt.0.)then
          do nfac=1,nfacet
            nf=nfpnt(nfac,nsub,narea)
            call canht(nf,nfac,nsub,htcan,htsub,widlfav)
            call aerosimp(tday,windsp,press,widlfav,htcan,
     -         patchlai(nsub,nfac),htsub,racan(nfac,nsub),
     -         rasub(nfac,nsub),uc,ucan(nfac,nsub),
     -         usub(nfac,nsub))
   
          end do
        end if
      end do

c synoptic PET for grid-cell (mm/d)

c use Priestly-Taylor 
      if(ipetcalc.eq.1)then
c input rad as MJ/m2/d, output as mm/d
        call prstlr2(temper,swrad,ptcoef,pett)
c input rad as MW/m2, output as g/m2/s, convert to mm/d
c       call prstlr1(temper,swradint24,ptcoef,ptd)
c       pett=(ptd*24.)*3.6

c use Penman
      else if(ipetcalc.eq.2)then

        call canra(1,2.0,penveght,windsp,ra)


c net radiation - standard surface J/m2/s (W/m2)
c method used is hard coded here
        irad=3

c eqn from a forgotten source
        if(irad.eq.1)then
          radnet=.84*swradint24-94.
          if(radnet.lt.0.)radnet=0.
        end if

c Thornley p 148, from Jensen (.68 is just an empirical fraction of global SW)
        if(irad.eq.2)then
          radnet=.68*swradint24
        end if

c conventional - assume surface temp = day air temp
c must use an albedo value

        if(irad.eq.3)then

c estimate surface albedo
c method used is hard coded here
          ialbedo=2  

c use a standard value (that of a lawn) see pp 74-75 Monteith
          if(ialbedo.eq.1)then
            albedo=.23
          end if

c weight albedos of soil vs veg vs. snow
          if(ialbedo.eq.2)then
            albsoil=.32
            albveg=.23
            albsnw=.5
c MBC2026 S49 (notes/55): albedo was a plain scalar OVERWRITTEN each facet, so only
c the last facet of the last subarea survived to radnet (:247) -> Penman PET -> the
c whole cell water balance; iterations 1..N-1 were dead. Accumulate a cover-weighted
c mean instead, per the codebase convention (cvrfac sums to 1 over facets, subcvr
c over subareas; cf. SURFRAD.F:15-19, Sumsys.f:66).
            albedo=0.
            do nsub=1,nsubar
              do nfac=1,nfacet
               nf=nfpnt(nfac,nsub,narea)
               cvralb=cvrfac(nfac,nsub,narea)*subcvr(nsub,narea)
c  the shade factors are transmittances of the canopy and litter
c  use to calculate fraction of radiation falling on soil
               if(snowat(nf).le.0.)Then
                 frsoil=canshdfact(nsub,nfac)*litshdfact(nsub,nfac)
                 frsnow=0
                 albedo=albedo+(albveg*(1.-frsoil)+albsoil*frsoil)*cvralb
               elseif(snowat(nf).gt.0.)then
                 frsnow=ovshdfact(nsub,nfac)
                 frsoil=0
                 albedo=albedo+(albveg*(1.-frsnow)+albsnw*frsnow)*cvralb
               end if
             end do
           end do
          end if


          tair=temper

c eqn for sky emmissivity from Campbell eqns 5.13 5.14
c         emclear=.72+.005*tair
c for cloudy - dont use, wont work with tday<=0
c         emsky = emclear+(cldsite/10.)*(1.-emclear-4.*2./tair)
c eqn from Campbell - eqn 10.20
c         rlwnet =(emclear-.97)*sigma*tair**4

c sky effective temperature - (see Chen and Coughenour 95)
          tskyc=1.2*tair-21. + 273.2
          tskyo=tair-2. + 273.2
c total sky longwave - fraction clear plus fraction cloudy
c convert cloudiness tenths to fraction
c assuming surface temp = air temp
c assume surface emmis. is .97
          frcld=cldsite/10. 
          skylw=sigma*(tskyc**4)*frcld + sigma*(tskyo**4)*(1.-frcld)
          emit=.97*sigma*(tair+273.)**4
          rlwnet=skylw - emit

c net radiation is absorbed short plus net longwave
          radnet=(1.-albedo)*swradint24 + rlwnet

        end if

c       write(39,*)'Net radiation ',month,radnet
c      ,albedo,swradint24,rlwnet,skylw
c      ,frsoil,frsnow ,canshdfact(1,1),litshdfact(1,1)

        rs=0.
        call penmont(radnet,vdef,rs,ra,rho,gamma,lambda,slpvpt,petg)
c convert from g/m2/sec to mm/day
c g/m2/s * hr/d * 3600s/hr * 1cm3/g * 10-6m3/cm3 * 1000 mm/m * g/m2/s = mm/d
        pett=petg*24.*3.6

      end if

      pettcell(narea)=pett

c soil surface pet accounting for shading on each patch type
c this assumes pet there is mostly driven by radiation, reduction is due to
c less radiation, but could be a further reduction due to wind
      do nsub=1,nsubar
        if(subcvr(nsub,narea).gt.0.)then
          do nfac=1,nfacet
            pets(nsub,nfac)=pett*canshdfact(nsub,nfac)*
     -       litshdfact(nsub,nfac)
          end do
        end if
      end do

      return
      end


      subroutine temperatures(narea,ntim)
      include 'arraysiz.inc'
      include 'templit.inc'
      include 'runcon.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      real tmxnt(4),tmnnt(4)


c not spatially interpolating temps, just off of main base
      if(itemper.eq.1)then
c correct monthly ref. temp. for elev. w. lapse rate
c modify temperature from base elevation according to lapse rate for area
c different lapse rates for min and max
        elevatn=float(elev(narea))
        edif=elevatn-trelev
        tmxarea(narea)=tmax(month)-edif*tlapsd(month)
        tmnarea(narea)=tmin(month)-edif*tlapsn(month)
      end if

c smooth temporally within a month - use seasonal trend present in main base average
c this technique ensure the montly mean is the same as the observed
c have to calc. all 4 wks/month every week due to program structure
      ml=month-1
      if(ml.eq.0)ml=12
      mn=month+1
      if(mn.eq.13)mn=1
      tmxnt(1)=(tmaxavg(ml)*3.+tmaxavg(month))/4.
      tmnnt(1)=(tminavg(ml)*3.+tminavg(month))/4.
      tmxnt(2)=(tmaxavg(ml)+tmaxavg(month)*3.)/4.
      tmnnt(2)=(tminavg(ml)+tminavg(month)*3.)/4.
      tmxnt(3)=(tmaxavg(month)*3.+tmaxavg(mn))/4.
      tmnnt(3)=(tminavg(month)*3.+tminavg(mn))/4.
      tmxnt(4)=(tmaxavg(month)+tmaxavg(mn)*3.)/4.
      tmnnt(4)=(tminavg(month)+tminavg(mn)*3.)/4.
      tmxav=sum(tmxnt)/4.
      tmnav=sum(tmnnt)/4.

      tmxdf=tmxav-tmxarea(narea)
      tmndf=tmnav-tmnarea(narea)
      tmx=tmxnt(ntim)-tmxdf
      tmn=tmnnt(ntim)-tmndf
c the following can be used to verify that the new avg = observed
c     do n=1,4
c       tmxnt(n)=tmxnt(n)-tmxdf
c       tmnnt(n)=tmnnt(n)-tmndf
c     end do
c     tmxav2=sum(tmxnt)/4.
c     tmnav2=sum(tmnnt)/4.



c eqns. based on Parton and Logan 81  - also used by Running et al. 87
c weekly smoothed
      tday=.606*tmx+.394*tmn
      tnite=.394*tmx+.606*tmn

c month average
      tdaymon=.606*tmxarea(narea) + .394*tmnarea(narea)
      tnitemon=.394*tmxarea(narea) + .606*tmnarea(narea)

c correct day temperature for slope/aspect effect
c as in MTCLIM (Running et al 87) - an approximation
c add 2deg per 100% increase in radiation
c only other way is to do an energy balance
      tdel=(-2. + tiltfac*2.)
      tday=tday+tdel
      tdaymon=tdaymon+tdel

c correct max temp based on new day temp - invert eqn. above
      tmx=(tday-.394*tmn)/.606

c mean daily - depends on how long day vs nite is
      fday=dayln/24.
      temper=tday*fday+tnite*(1.-fday)
      meantemp(narea)=nint(temper)

      tempermon=tdaymon*fday+tnitemon*(1.-fday)

      return
      end


