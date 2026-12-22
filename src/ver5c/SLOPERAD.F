      subroutine sloperad(jday,radin,dayl,alatdeg,dec,slpdeg,aspdeg,
     -                     obscfac,tiltfac)
c return a ratio of radiation on a slope to that on flat
c (tilt factor)
c input - julian date, daily global radiation (MJ/m2/d=W/d), daylength (hrs)
c         declination (unless .ne. 0, then will compute)
c         latitude, slope, aspect (degrees)

      data pi/3.1415926/,wrad/.017453292/
c extraterrestrial solar radiation flux (MJ/m2/s)
      data sp0/.001370/
c
c convert aspect from GIS (0-360 clockwise from N)
c to 0 at S, 0- +90 in W, 0- -90 in E
      aspdegx=aspdeg-180.

c convert to radians
      slp=slpdeg*wrad
      asp=aspdegx*wrad
      alat=alatdeg*wrad

c extraterr. radiation for daylight hours computed from MJ/m2/s (MJ/m2/d)
      solrad=sp0*dayl*3600.

c fraction diffuse - after Nikolov and Zeller (1992) Ecol. Model 61:149
      ft=radin/solrad
      if(ft.lt..75)then
        fdiff=1.0045 + .0435*ft - 3.5227*ft*ft + 2.6313*ft*ft*ft
      else 
        fdiff=.166
      end if  

c
c     declination - compute if 0 in
      if(dec.eq.0.)then 
        day=float(jday)
        dec=-asin(sin(23.45*wrad)*cos(2.*pi*(day+10.)/365.))
      end if
c
c hourly part - do 5 times a day
      sris=12.-dayl/2.

c things that do not vary hourly
      sinlat=sin(alat)
      sindec=sin(dec) 
      cosdec=cos(dec)
      coslat=cos(alat)
      efflat=alat-slp
      sinefflat=sin(efflat)
      cosefflat=cos(efflat)
      sinslp=sin(slp)
      cosslp=cos(slp) 

c tilt factor for diffuse
      td=(cos(slp/2.))**2

      cosaincsum=0.
      sinessum=0. 
      nobsc=0
      do nh=1,5
        frday=float(nh)/6.
        hr=sris+dayl*frday
c     
c solar hour angle
        h=(hr-12.)*2*pi/24.
c solar elevation
        es=asin(sinlat*sindec + coslat*cosdec*cos(h))
c azimuth
        x=cosdec*sin(h)/cos(es)
        if(x.gt.1.)then
          x=1.
        end if
        if(x.lt.-1.)then
          x=-1.
        end if
        az=asin(x)
c       az=asin(cosdec*sin(h)/cos(es))
c
c solar incidence angle
        if(slp.eq.0.)then
          ainc=acos(sin(es))
        else if(asp.eq.0.)then
          ainc=acos(sinefflat*sindec + cosefflat*cosdec*cos(h))
        else
          ainc=acos(cos(az-asp)*cos(es)*sinslp + sin(es)*cosslp)
        end if
c
c sum - only if sun is visible (ainc<90deg)
        if(ainc.le.1.571)then
          cosaincsum=cosaincsum+cos(ainc)
          sinessum=sinessum+sin(es)
        else
          nobsc=nobsc+1
        end if
c
      end do

      cosainc=cosaincsum/5.
      sines=sinessum/5. 
      if(sines.gt.0.)then
        tb=cosainc/sines
      else
        tb=0.
      end if

c total tilt factor
      tiltfac=tb*(1.-fdiff) + td*fdiff
c
c fraction of day direct beam loss due to obscure sun
      frobsc=float(nobsc)/5.
c obscuraction factor=frac not obscured*fraction direct + fract diffuse
      obscfac=(1.-frobsc)*(1.-fdiff) + fdiff

      
      return
      end


