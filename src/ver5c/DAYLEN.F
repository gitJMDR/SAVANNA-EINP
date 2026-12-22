      subroutine daylength(alatdeg,jday,dayl,dec,sinphi)

      include 'baseppt.inc'
      data pi/3.1415926/,wrad/.017453292/
c
      alat=alatdeg*wrad

c     declination
      day=float(jday)
c little diff in these, the second from Nikilov and Zeller
      dec=-asin(sin(23.45*wrad)*cos(2.*pi*(day+10.)/365.))
c     dec=asin(.39785*sin(4.868961+.017203*day+
c    -         .033446*sin(6.224111+.017201*day))) 
 
c
c     intermediate variables
      sinld=sin(alat)*sin(dec)
      cosld=cos(alat)*cos(dec)
      aob=sinld/cosld
c
c     daylength - hrs
      if(aob.gt.1.)aob=1.
      if(aob.lt.-1.)aob=-1.

      dayl=12.0*(1.+2.*asin(aob)/pi)
      dayl=amax1(0.,dayl) 

c calculate mean sine of solar elevation angle during daylight
      
      sris=12-dayl/2
      plsn=dayl/4
      sinphi=0
      do i=1,4
        t=sris+(float(i)-.5)*plsn
c .26 is 2*pi/24
        sha=.26*(t-12)
        sinphi=sinphi + (sinld + cosld*cos(sha))
      end do
      sinphi=sinphi/4.
       
      return
      end

