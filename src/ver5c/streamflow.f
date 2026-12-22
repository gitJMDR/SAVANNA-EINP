C     Last change:  MBC  25 Jun 2002    2:20 pm

      subroutine streamflow(ntim)
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'landhydr.inc'
      real strmflwout(20),strmannout(20),strmflwrtout(20)
      integer mndy(12)
      data mndy/31,28,31,30,31,30,31,31,30,31,30,31/




c streamflow
c MBC2026 S52 (notes/60): dtmn IS days-per-timestep (Svland.f:150,
c dtmn=mndy(month)/ndtmn), so seconds-per-timestep is dtmn*86400. Dividing
c the month length BY dtmn instead gave ndtmn*86400 -- too large by
c ndtmn**2/mndy (about 2x at weekly steps). Latent: secperdt feeds only
c path-gated streamflow rate outputs.
      secperdt=dtmn*86400.
      do nunit=1,nhydunitmx


c add drainage to baseflow pool (volume m3)
c if landscape redistribution, streamflow comes from from sink cell drainage (all)
c and from source cell drainage (the fraction fsrcdrnbase)
c source cell drainage goes to flowin of sink cells (in rediswater)
        do nb=1,nbandsunit(nunit)

          if(iredisrunoff.eq.1)then
            basewater(nunit)=basewater(nunit)+drnvolband(2,nb,nunit)
     -       + fsrcdrnbase*drnvolband(1,nb,nunit)
          else
            basewater(nunit)=basewater(nunit)+drnvolband(1,nb,nunit)+
     -       drnvolband(2,nb,nunit)
          end if

        end do



c from baseflow
        baseflw=basewater(nunit)*baseflowrt*dtmn
        baseflw=amin1(baseflw,basewater(nunit))
        basewater(nunit)=basewater(nunit)-baseflw
        streamvol=baseflw

c add runoff from sinks in lowest band
c even if no redistrib (no bands, no sinkcells) runoff will be in runfrmsnk
        streamvol=streamvol+runfrmsnk(nunit)


c sum flows for month and year
        streamflw(nunit)=streamflw(nunit)+streamvol
        streamann(nunit)=streamann(nunit)+streamvol
c flow rate for use in empirical water table functions in next dt
        streamflwrtdt(nunit)=streamvol/secperdt

      end do

c write to streamfl.out - select watersheds only
      if(ntim.eq.ndtmn)then
        if(istrmflwout.eq.1)then
          secpermon=float(mndy(month))*86400.
          strmflwout=0.
          strmannout=0.
          do nunit=1,nhydunitmx
            if(istrmout(nunit).gt.0)then
              n=istrmout(nunit)
c convert streamflow to m3/sec
              strmflwout(n)=strmflwout(n)+streamflw(nunit)/secpermon
              strmannout(n)=strmannout(n)+streamann(nunit)
            end if
          end do

c reset monthly streamflows
          streamflw=0

c write flow rate now, and cumulative volume annually
          write(85,1234)datestr,(strmflwout(n),
     -    strmannout(n), n=1,nstrmflwout)
1234       format(a9,',',40(e10.2,','))
          if(maccum(month).eq.1)then
            strmann=0
          end if
        end if

c write out streamflows for use in parameterizing empirical
c water table functions - select watersheds only
        if(istrmflwout.eq.2)then
          dat=float(nyear)+float(month-1)/12.+float(ntim)*dtmn/365.
          strmflwrtout=0.
          do nunit=1,nhydunitmx
            if(istrmout(nunit).gt.0)then
              n=istrmout(nunit)
              strmflwrtout(n)=strmflwrtout(n)+streamflwrtdt(nunit)
            end if
          end do
          write(85,1235)dat,month,ntim,(strmflwrtout(n),n=1,
     -     nstrmflwout)
1235      format(f7.2,',',i2,',',i1,',',20(e10.2,','))
        end if

      end if

      END subroutine

