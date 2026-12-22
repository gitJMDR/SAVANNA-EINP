      subroutine rad(day,hour,dayl,aclp,alat,dec,sinld,cosld,aob,zadeg,
     -avrad,sg,sb,sd,extrat)

c     this routine calculates radiation intensity by hour, daylength, sunrise
c     most of it comes from Kropf and van Laar 1993, and Spitters et al. 1986
c     also used this approach in the GRASS model (Coughenour and Chen 1997)

c output units depend onsolar constant below, but most likely J/m2/s=W/m2

      data pi/3.1415926/

c solar constant sp0 = 1.95 cal/cm2/sec = langleys
c     data sp0/1.950/
c = 1.37 kW/m2
c = 1370 J/m2/sec = W/m2
      data sp0/1370./

      
c
c solar hour angle
      sha=2.*pi/24.*(hour-12.)
c zenith angle - needed for light model
      a=cos(alat)*cos(dec)*cos(sha)+sin(alat)*sin(dec)
      ze=acos(a)
c     apparent zenith angle
      zdeg=ze*57.29578
      zadeg=(60.* zdeg+864.)/70.
c
c sine of solar elevation, integral of sinb (dsinb) and integral of
c sinb with correction for lower atmospheric transmission at low solar
c elevations (dsinbe)
      sinb=amax1(0.,sinld+cosld*cos(2.*pi*(hour+12.)/24.))
      dsinb=3600.*(dayl*sinld+24.*cosld*sqrt(1.-aob*aob)/pi)
      dsinbe=3600.*(dayl*(sinld+0.4*
     -             (sinld*sinld+cosld*cosld*0.5))+12.*cosld*
     -             (2.0+3.0*0.4*sinld)*sqrt(1.-aob*aob)/pi)
c same as : ------ (sinld*sinld+cosld*cosld*0.5))+24.*cosld*
c           ------ (1.0+1.5*0.4*sinld)*sqrt(1.-aob*aob)/pi)
c
c solar constant sc and daily extraterrestrial radiation angot
      sc = sp0*(1.+0.033*cos(2.*pi*day/365.))
      angot=sc*dsinb
c
c ratio of daily global to extra-terrestrial irradiance
c assume same all day long - see Spitters et al (1986)
      fsun=1.-aclp/100.
      sgs0=0.20+.56*fsun
      atmtr=sgs0
c
      if(atmtr.gt.0.75)frdif=.23
      if(atmtr.le.0.75.and.atmtr.gt.0.35)frdif=1.33-1.46*atmtr
      if(atmtr.le.0.35.and.atmtr.gt.0.07)frdif=1.-2.3*(atmtr-0.07)**2
      if(atmtr.le.0.07)frdif=1.0
c
c daily average global - avrad
      avrad=angot*atmtr
      
c
c instantaneous global - see Spitters 86
      sg=avrad*sinb*(1.+.4*sinb) / dsinbe
c diffuse global
      sd=sg*frdif 
c direct global
      sb=sg-sd   
c
c extraterr
      extrat=sg/atmtr
c
      return
      end
