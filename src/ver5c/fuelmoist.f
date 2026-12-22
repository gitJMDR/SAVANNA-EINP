
       subroutine fuelmoistinit(h,tmpc,nstrmsweek,fm100,fm1000)
c initialize 100 and 1000hr fuel moistures


c convert C to F
       tmp=1.8*tmpc+32.
c convert fraction to percent
       rh=h*100.

c equilbrium moisture content     
c MBC2026 S52 (notes/60): rh is converted to PERCENT on the line above, but
c the NFDRS regime breakpoints were still written as the FRACTIONS .11/.51.
c Any rh above 0.51 % -- i.e. essentially every timestep -- fell through to
c the third regime, so the first two equilibrium-moisture equations never
c ran. The NFDRS breakpoints are 10 % and 50 %. Latent: ifiremod=4 only,
c the deck ships ifiremod=2.
       if(rh.lt.10.)then
         emc=.03299+.281073*rh-.000578*rh*tmp
       elseif(rh.ge.10..and.rh.lt.50.)then
         emc=2.22749+.160107*rh-.01478*tmp
       elseif(rh.ge.50.)then
         emc=21.06060+.005565*rh*rh-.00035*rh*tmp-.483199*rh
       end if
c 10 hr fuel moisture
       fm10=1.28*emc
c init 100hr and 1000hr fuel moisture
c Fosberg et al 1981 approach to initialize 1000 hr fuel moisture
           fm100=fm10
           pptdays=nstrmsweek*4.
           fm1000=((24.*30.5- 27.9*pptdays)*emc + 762.*pptdays)
     -     /(24.*30.5)


      return
      end


      subroutine fuelmoisture(tmi,pptweekmm,
     -           tmxc0,tmnc0,cld,eair,dayln,
     -           nstrmsweek, fm1,fm10,fm100,fm1000)

c based on Brady et al. 1983 (NFDS)
c written to work on a weekly time step

c inputs
c tmxc,tmnc - max and min  temperature (C)
c dayln - daylength hrs
c cld - cloud cover (tenths)
c eair  - air water vapor pressure kPa
c pptday - mean daily precip in mm
c tmi - thornthwaite moisture index (ranges from about -100 to +200)
c fm100 - beginning 100hr fuel moisture
c fm1000 - beginning 1000hr fuel moisture
c pptweekmm - total mm of precip in the week
c nstrmsweek - number of storms in the week


c rainfall rate (inches/hr) 
       prd=.15+.002*tmi
       if(prd.lt..05)prd=.05
       if(prd.gt..25)prd=.25


c so as not to modify the actual temps
       tmxc=tmxc0
       tmnc=tmnc0

       
c adjust day temps for cloud cover (radiation)
       frcld=cld/10.
       if(frcld.lt..1)then
         tmxc=tmxc+13.8
c         rhmx=rhmx*.75
c         rhmn=rhmn*.75
       elseif(frcld.ge..1.and.frcld.lt..5)then
         tmxc=tmxc+10.6
c         rhmx=rhmx*.83
c         rhmn=rhmn*.83
       elseif(frcld.ge..5.and.frcld.lt..9)then
         tmxc=tmxc+6.7
c         rhmx=rhmx*.91
c         rhmn=rhmn*.91
       else
         tmxc=tmxc+2.8
       end if


       esatmx=.61078*exp(17.27*tmxc/(237.3+tmxc))
       esatmn=.61078*exp(17.27*tmnc/(237.3+tmnc))
       rhmn=eair/esatmn
       rhmx=eair/esatmx


c convert C to F
       tmn=1.8*tmnc+32.
       tmx=1.8*tmxc+32. 
c convert mm to inches
       pptweek=pptweekmm/25.4
c convert fraction to percent
       rhmn=rhmn*100
       rhmx=rhmx*100


c equilbrium moisture content - weighted daily average
c H-9 round 2 candidate a (R-752): humidity is in per cent here (rhmn,
c rhmx times 100 above), so the regime breakpoints are 10 and 50 per cent,
c as the cited method states them. Old tests: .11 and .51 (a fraction).
            
       if(rhmn.lt.10.)then
         emcmn=.03299+.281073*rhmn-.000578*rhmn*tmn
       elseif(rhmn.ge.10..and.rhmn.lt.50.)then
         emcmn=2.22749+.160107*rhmn-.01478*tmn
       elseif(rhmn.ge.50.)then
         emcmn=21.06060+.005565*rhmn*rhmn-.00035*rhmn*tmn
     -      -.483199*rhmn
       end if

       if(rhmx.lt.10.)then
         emcmx=.03299+.281073*rhmx-.000578*rhmx*tmx
       elseif(rhmx.ge.10..and.rhmx.lt.50.)then
         emcmx=2.22749+.160107*rhmx-.01478*tmx
       elseif(rhmx.ge.50.)then
         emcmx=21.06060+.005565*rhmx*rhmx-.00035*rhmx*tmx
     -      -.483199*rhmx
       end if
       emc=(emcmx*dayln+emcmn*(24.-dayln))/24.


c 1 hr fuel moisture
       fm1=1.03*emc

c 10 hr fuel moisture
       fm10=1.28*emc

c 100 hr fuel moisture
c daily precip on precip days
       if(nstrmsweek.gt.0)then
         pptday=pptweek/float(nstrmsweek)
         prainday=float(nstrmsweek)/7.
       else
         pptday=0.
         prainday=0.
       end if
c precip duration
       if(pptday.gt.0.)Then
         pd=(pptday+.02)/prd
         pd=amin1(pd,8.)
       else
         pd=0.
       end if
c boundary condition for 100hr on a precip day
       dppt100=( (24.-pd)*emc + (.5*pd+41.)*pd ) / 24.
c boundary condition for 1000 hr on a precip day
       dppt1000=( (24.-pd)*emc + (2.7*pd+76.)*pd ) / 24.

c iterate over days in week, select precip days at random
       davg=0
       do n=1,7
         call random_number(x)
         if(x.lt.prainday)then
           d100=dppt100
           d1000=dppt1000
         else
           d100=emc
           d1000=emc
         end if
c 100 hr fuel moisture
         fm100=fm100+(d100-fm100)*(1.-.87*exp(-.24))
c average 1000hr boundary condition
         davg=davg+d1000
       end do
       davg=davg/7.


c 1000 hr fuel moisture 
c note eqn in Bradshaw et al 1983 is wrong, in Fosberg et al 1981 is right
       fm1000=fm1000+(davg-fm1000)*
     -  (1.-.82*exp(-.168))


      return
      end


 