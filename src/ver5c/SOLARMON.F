      subroutine solarmon(ndtmn)
c - Calculate Solar Radiation and Cloudiness for 12 months, 4 time steps/month

      include 'templit.inc'

      data nhrpd/12/

c conver main base station latititude to radians
      alat=baselat*.017453292

c calculate mean monthly absolute humidity for main base (Pa)
      do m=1,12
        tave=(tminavg(m)+tmaxavg(m))/2.
        ebase(m)=relh(m)*610.78*exp(17.269*tave/(tave+237.3))
      end do
c calculate mean cloudiness (tenths) of main base station from mean radiation
c using eqns in Nikolov and Zeller 92 
      do m=1,12
        if(cloudavg(m).ge.0.)then
          cldbase(m)=cloudavg(m)/10.
        else
          cldbase(m)=10.-1.155*sqrt(ebase(m)/pptavg(m))
          cldbase(m)=amax1(cldbase(m),0.)
        end if
      end do

c parameters for estimating radiation from cloud cov.
c w. Bonan eqn 1988, see Nikolov and Zeller 1992
c the eqns in the Nikolov paper are apparently wrong,
c revised versions from pers. corr. with Nikolov (revised Pascal program)
      x=1.-1.3614*cos(abs(alat))
c      cldalpha=32.9835 - 64.884*x
c      cldbeta=0.715 - 0.3183*x
      cldbeta=.682-.3183*x
      cldalpha=18.-64.8*x
      cldbeta=amax1(.594,cldbeta)
      cldalpha=amax1(-7.,cldalpha)
c convert alpha from cal/m2/d to MJ/m2/d 
c MJ/m2/d = cal/cm2/d * 1.e-6MJ/J * 1.e4cm2/m2 * J/cal
      cldalpha=cldalpha * .01 * 4.174 


c over months, weeks in month
      dt=365./(12.*float(ndtmn))
      day=-dt/2.
      do 1 month=1,12
      do 1 ntim=1,ndtmn
        day = day+dt
        jday=nint(day)
        call daylength(baselat,jday,dayl,dec,sinphi)
c the method of dividing daylite period into nhrpd parts, 
c calculate instantaneous at each time, integrate over day
        if(irad0calc.eq.1)then

          sinld=sin(alat)*sin(dec)
          cosld=cos(alat)*cos(dec)
          aob=sinld/cosld

c convert to %
          cloud=cldbase(month)*10.


c     assume sunrise and sunset are symmetrical about noon
          sris=12.- dayl/2.

          hourdt=dayl/float(nhrpd)

          globtot=0.
          extratot=0
          do ihr=1,nhrpd
            hour=sris + (float(ihr)-.5) * dayl/float(nhrpd)
c calculate radiation intensity in J/m2/s = W/m2
            call rad(day,hour,dayl,cloud,alat,dec,sinld,cosld,
     -        aob,zadeg,avrad,sg,sb,sd,extrat)
c calculate total integrated radiation for period  MJ/m2
c MJ/m2 = J/m2/sec (W/m2) * 1.e-6MJ/J * 3600.sec/hour
c Total global per day  -globtot MJ/m2
c Total extraterrestrial -extratot  MJ/m2
            globtot=globtot+sg*hourdt *1.e-6*3600.
            extratot=extratot+extrat* hourdt *1.e-6*3600.
          end do
          rad0base(ntim,month)=extratot
          radgbase(ntim,month)=globtot

        end if

c The method of Klein 1977, as in Nikolov and Zeller 92 (and their Pascal program)
c eqns in paper differ from eqns in program, latter are used here (Nikolov, pers. comm.)
        if(irad0calc.eq.2)then
c solar hour angle at sunrise/sunset
          hs=acos(-tan(alat)*tan(dec))
c extraterrestrial - cal/cm2/day,  1.95 is solar const. cal/cm2/min
          r0=1.95*458.37*(1.+0.033*cos(0.017214206*day))*
     -     (cos(alat)*cos(dec)*sin(hs) +
     -     0.99999615*hs*sin(alat)*sin(dec))
c MJ/m2/d = cal/cm2/d * 1.e-6MJ/J * 1.e4cm2/m2 * J/cal
          rad0base(ntim,month) = r0 * .01 * 4.174 
c estimate of radiation for site based on Bonan eqn and the extrat. rad.
c  - assumes extrater. rad is same as at main base
          radgbase(ntim,month)=rad0base(ntim,month)*
     -     (cldbeta-.03259*cldbase(month))-cldalpha
        end if

1     continue

      return
      end
