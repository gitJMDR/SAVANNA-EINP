      subroutine yrweath
c read in 12 months of precip and temperature at beginning og each year
c data are read in mm/month of precip, and degrees C
c
      include 'arraysiz.inc'
      include 'templit.inc'
      include 'baseppt.inc'
      include 'runcon.inc'
      character*4 name
      common/climchg/pptchg(12),tmnchg(12),tmxchg(12),iclimchg
      real pptstd(12)
      data pptstd/.78,.73,.59,.52,.58,.60,.59,.74,.78,.78,.65,.86/
c
c single-base weather data
301   continue
c      read(1,100,end=300)(pptmon(mon),mon=1,12)
      read(1,*,end=300)name,iyr,(pptmon(mon),mon=1,12)
c      read(1,100,end=300)(tmin(mon),mon=1,12)
      read(1,*,end=300)name,iyr,(tmin(mon),mon=1,12)

c      read(1,100,end=300)(tmax(mon),mon=1,12)
      read(1,*,end=300)name,iyr,(tmax(mon),mon=1,12)

100   format(5x,4x,1x,12(1x,f6.1))
      go to 302

c error trap, for eof
300   continue
        write(*,*)
        write(*,*)'                End of main station weather file '//
     -  '- rewinding  '
        write(*,*)
        rewind(1)
        go to 301
302   continue

c search for missing values, attempt to fix
c no need to if using multibase data file with temperatures
      if(iwthr.eq.1.or.iwthr.eq.4.or.(iwthr.ge.2.and.itemper.eq.1))then
      do 200 mon=1,12
        if(tmin(mon).le.-99.or.tmax(mon).le.-99.)then
          if(mon.eq.1)mm=12
          if(mon.ne.1)mm=mon-1
          if(mon.eq.12)nn=1
          if(mon.ne.12)nn=mon+1
          if(tmin(mm).gt.-99.and.tmin(nn).gt.-99)then
            tmin(mon)=(tmin(mm)+tmin(nn))/2
            tmax(mon)=(tmax(mm)+tmax(nn))/2
          else if(tmin(mm).gt.-99.and.tmin(nn).le.-99)then
            tmin(mon)=tmin(mm)
            tmax(mon)=tmax(mm)
          else if(tmin(mm).le.-99.and.tmin(nn).gt.-99.)then
            tmin(mon)=tmin(nn)
c MBC2026 S49: was tmin(nn) -> filled TMAX from a MIN value (=> tmax<=tmin). The
c block fills tmin from tmin-neighbours and tmax from tmax-neighbours (see :48,
c :51); this was the lone tmax line taking a tmin. Byte-identical unless the
c weather series has a -99 temp gap in this prev-missing/next-present pattern. notes/55.
            tmax(mon)=tmax(nn)
          else
            write(*,*)'Three adjacent missing values for temperatures'
            write(*,*)'not permitted on weather file '
            stop 1
          end if
        end if
200   continue
      end if

c multi-base station precips
401   continue
      if(iwthr.eq.2.or.iwthr.eq.3.or.iwthr.eq.5)then
        do nbase=1,nbasest
c          read(4,100,end=400)(pptbase(nbase,mon),mon=1,12)
          read(4,*,end=400)name,iyr,(pptbase(nbase,mon),mon=1,12)
          if(itemper.eq.2)then
c            read(4,*,end=400)name,iyr,(tminbase(nbase,mon),mon=1,12)
            read(4,100,end=400)(tminbase(nbase,mon),mon=1,12)
c            read(4,*,end=400)name,iyr,(tmaxbase(nbase,mon),mon=1,12)
            read(4,100,end=400)(tmaxbase(nbase,mon),mon=1,12)

            do mon=1,12
              if(tminbase(nbase,mon).gt.80..or.
     -          tmaxbase(nbase,mon).gt.80.)then
                 write(*,*)'Bad temperature data point - '
     -           //'month, year, station ',mon,nyear,nbase
                 stop 1
              end if
            end do
          end if
c fill in missing values based on regression with main base data
c this should actually probably be done off-line
          if(ipptregr.eq.1)then
            do mon=1,12
              if(pptbase(nbase,mon).lt.0.)then
                if(pptmon(mon).ge.0.)then
                  pptbase(nbase,mon)=pptregint(nbase,mon)+
     -             pptregslp(nbase,mon)*pptmon(mon)
                  pptbase(nbase,mon)=amax1(0.,pptbase(nbase,mon))
                end if
              end if
            end do
          end if
        end do  
        go to 402

400     write(*,*)'                End of mult-station weather file -'
     -   ,' rewinding '
        write(*,*)
        write(*,*)
        rewind(4)
        go to 401
402     continue
      end if

c randomness to precip - hard wired option
      iaddrandppt=0
      if(iaddrandppt.eq.1)then
c all stations vary together by a fraction of the data value precip
        do m=1,12
          propadd=xnorm(0.,pptstd(m),0)
          if(pptmon(m).ge.0.)then
            pptmon(m)=pptmon(m) + pptmon(m)*propadd
            pptmon(m)=amax1(0.,pptmon(m))
          end if

          if(iwthr.eq.2.or.iwthr.eq.3.or.iwthr.eq.5)then
            do n=1,nbasest
              if(pptbase(n,m).ge.0.)then
                pptbase(n,m)=pptbase(n,m) + pptbase(n,m)*propadd
                pptbase(n,m)=amax1(0.,pptbase(n,m))
              end if
            end do
          end if
        end do
      end if


c climate change
      if(iclimchg.eq.1)then
        do m=1,12
          if(pptmon(m).ge.0.)then
            pptmon(m)=pptmon(m)*pptchg(m)
          end if
          if(tmin(m).gt.-90.)then
            tmin(m)=tmin(m)+tmnchg(m)
          end if
          if(tmax(m).gt.-90.)then
            tmax(m)=tmax(m)+tmxchg(m)
          end if
          do nb=1,nbasest
            if(pptbase(nb,m).ge.0.)then
              pptbase(nb,m)=pptbase(nb,m)*pptchg(m)
            end if
            if(tminbase(nb,m).gt.-90.)then
              tminbase(nb,m)=tminbase(nb,m)+tmnchg(m)
            end if
            if(tmaxbase(nb,m).gt.-90.)then
              tmaxbase(nb,m)=tmaxbase(nb,m)+Tmxchg(m)
            end if
          end do
        end do
      end if



      return

      end
