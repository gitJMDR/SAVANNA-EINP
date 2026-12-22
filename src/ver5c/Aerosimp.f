      subroutine aerosimp(tref,uref,press,widlf,htcan,tlai,htsub,
     -racan,rasub,uc,ucmid,ucsub)
c
c     Wind profiles and aerodynamic resistances.
c     A simplified version of the GEMTM model routine, no allowance for unstable air
c     The units are SI (m,s,J), output resistances in s/m
c
      real lmix,lait
c
c
c inputs - tlai(m/m),tref,hcan(m),htsub(m),uref(m/s)
c outputs - racan,rasub (s/m), uc,ucmid,ucsol (m/s)
c
      data zs/2.0/
      data pi/3.14/
      data vkam/.41/,tint/1.2/
      data draglf/.45/
c
      ua=uref
      if (ua.le.0.1) ua=.1

c     Calculate canopy height zc, mixing length in canopy fmixl,
c     extinction coefficient of wind in canopy exwind, zero dispacement
c     d0, and roughness length z0.
c

c canopy height (mid) 
      zc=htcan+.001
      zcsub=htsub+.001

c canopy ht should not be above screen ref. ht
c ie ref ht should be located above canopy, for any weather station
c for grassland, a zs of 2.0 is OK, 
c if canopy ht > 2m, assume that the zs is hcan+1m
      if(zc.le.zs)then
        zref=zs
      else
        zref=zc+1.0
      end if

c
      lait=amax1(0.001,tlai)
      lait=amin1(15.,lait)

c     calculate mixing length within canopy eqn 4.45 of Goudriaan, p.109.

      
      lmix=sqrt(4*widlf*zc/pi/lait)
      tinmix=tint*lmix
c     calculate wind extinction coeff. in canopy based on eqn 4.49.
      exwind=sqrt(draglf*lait*zc/2/tinmix)
c     calculate zero-plane displacement d0 based on eqn 4.62
      d0=zc-sqrt(tinmix*zc/exwind)/vkam
c     calculate z0 based on eqn 4.61
      z0=(zc-d0)*exp(-zc/exwind/(zc-d0))
c
c
c     Calculate friction speed ustar for wind profile above canopy.
      aux=alog((zref-d0+z0)/z0)
      if (aux .le. 0.) then
        ustar=ua
      else
        ustar=vkam*ua/aux
      endif
c
c     wind speed at the top of canopy, uc.
      auxc=alog((zc-d0+z0)/z0)
      if (auxc .le. 0.) then
        uc=ua
      else
        uc=ustar/vkam*auxc
      endif
c
c     windspeed above canopy at ht htabv, where htabv>hcan
c     uabv=(ustar/vkam)*alog((htabv-d0+z0)/z0)

c
c     wind speed at soil surface, usl. wind speed in canopy
c     follows exponential distribution.
c     usl=uc*exp(-exwind)
c
c     wind speed at mid canopy, ucmid.
      ucmid=uc*exp(-exwind*.5)
c     wind speed at subcanopy 
      frsubcan=1.- (zcsub / zc )
      ucsub=uc*exp(-exwind*frsubcan)
c
c calculate aerodynamic resistances between different layers
c
c Overstory Canopy
c     resistance from the top of canopy to the reference height, ra0.
c     note if uc=0, which occurs at d0,
c     this is equiv. to ra=ua/ustar**2= (ln(z-d0)/zo))**2/((k**2)*ua)
c     see p. 98 Monteith
      ra0=(ua-uc)/ustar**2
c
c     resistance from the mid-canopy to the top canopy, ramctp.
      ramctp=zc/(tinmix*uc) *
     *  ( exp(exwind*.5) - 1.) / exwind
c
c     Total Resistance from mid-canopy to ref. height
      racan=ra0+ramctp

c Subcanopy
c     resistance from the mid-subcanopy to the top canopy
      ramctpsub=zcsub/(tinmix*ucsub) * 
     *  ( exp(exwind*frsubcan) - 1.) / exwind

c     Resistance from soil surface (dsoil) to the mid-canopy
c     raslmc=zc/(tinmix*uc) * 
c    *  ( exp(exwind*(1.-dsoil/zc)) * exp(exwind*.5)) / exwind
c
c     Total Resistance from mid sub-canopy to ref. ht.
      rasub=ra0+ramctpsub
c
c Soil bound. layer res.
c     rbsl=180.*sqrt(dsoil/usl)
c
      return
      end

