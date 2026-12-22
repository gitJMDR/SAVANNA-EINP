      subroutine ranweath(init,oldseed)

c random weather - using method of picking from weather files randomly
 

      include 'arraysiz.inc'
      include 'templit.inc'
      include 'baseppt.inc'
      include 'runcon.inc'
      integer pseed(10),old(10),oldseed(10)
      character*5 stnname
      save old

      if(init.eq.1)then
        old=oldseed
        return
      end if

c MBC2026 A-16 (notes/158, S88-5): consecutive redraws in this call (bounded
c below; was an endless loop if every draw failed). Draws no random number.
      nredraw=0

1     continue

c pick a random number between 0 and 1 and use it to pick a year of weather
      pseed=old
      rnum=randseq(0,pseed,old)
      xnum=rnum*float(nywthfile)
      n=int(xnum)+1

c skip ahead to the year picked and read the data
      rewind(1)
c MBC2026 A-RW (notes/136): the pool is the nywthfile years from the run's start
c year nystrt to the end of the file, as counted at Init.f:305-326, so the n-th
c year of the pool lies (nystrt-nfrst)+(n-1) years below the file's first year
c nfrst (read here as at Init.f:295-296). Was nskip=n-1, counted from the top of
c the file: a 1983 start drew only 1901-1943. Unit 4 is skipped n-1 years (below).
      read(1,*)stnname,nfrst
      backspace(1)
      nskip=(nystrt-nfrst)+(n-1)
      if(iwthr.eq.2.or.iwthr.eq.3.or.iwthr.eq.5)then
         rewind(4)
      end if

      if(nskip.gt.0)then
        nrec2=0
        nrec4=0 
        do m=1,nskip
          nrec2=nrec2+1
          read(1,101,end=2,err=4)
101       format(a4,1x,i4,1x,12(1x,f6.1))
          read(1,*)
          read(1,*)
c MBC2026 A-RW review (notes/136): unit 4 is skipped n-1 years, as at head. The
c multi-station file must hold exactly nywthfile years (Init.f:390-408), so it
c starts at the start year; only unit 1 carries the (nystrt-nfrst) offset.
          if((iwthr.eq.2.or.iwthr.eq.3.or.iwthr.eq.5).and.
     -       m.gt.(nystrt-nfrst))then
            do n=1,nbasest
              nrec4=nrec4+1
              read(4,101,end=5,err=6)
              if(itemper.eq.2)then
                nrec4=nrec4+1
                read(4,101,end=5,err=6)
                nrec4=nrec4+1
                read(4,101,end=5,err=6)
              end if
            end do
          end if
        end do
      end if

c error trap
c MBC2026 A-16 (notes/158, S88-5): end of file is a redraw, as before (the
c same draws in the same order); a read error stops (it went to 1 as well)
      go to 3
2     write(*,'(a,i0,a)')' Warning: random weather: the weather file'//
     -  ' (wthfile) ended while skipping ',nskip,' years to the year'//
     -  ' drawn; drawing a different year.'
      go to 7
4     write(*,'(a,i0,a)')' ERROR: random weather: the weather file'//
     -  ' (wthfile) cannot be read while skipping ',nskip,' years to'//
     -  ' the year drawn.'
      write(*,*)' A record that cannot be read must not be skipped;',
     -  ' check the file.'
      stop 1
5     write(*,'(a,i0,a)')' Warning: random weather: the multistation'//
     -  ' weather file (bpptfile) ended at record ',nrec4,
     -  '; drawing a different year.'
      go to 7
6     write(*,'(a,i0,a)')' ERROR: random weather: the multistation'//
     -  ' weather file (bpptfile) cannot be read at record ',nrec4,'.'
      write(*,*)' A record that cannot be read must not be skipped;',
     -  ' check the file.'
      stop 1
7     nredraw=nredraw+1
      if(nredraw.gt.1000)then
        write(*,'(a,i0,a)')' ERROR: random weather: ',nredraw,
     -    ' draws in a row (1000 redraws) found the end of a file.'
        write(*,*)' The weather files hold fewer years than the pool',
     -    ' counted at start-up (Init.f); check wthfile and bpptfile.'
        stop 1
      end if
      go to 1
3     continue

c read the data and rewind the files
      call yrweath
      rewind(1)
      if(iwthr.eq.2.or.iwthr.eq.3.or.iwthr.eq.5)then
         rewind(4)
      end if


      

c apply a small uniform random variance to the data
c  most of variance already introduced by picking at random

c temperature
      trangerand=1.
      do m=1,12
        tadd=trangerand * (rand(0)-.5)
        tmin(m)=tmin(m)+tadd
        tmax(m)=tmax(m)+tadd
        if(iwthr.eq.2.or.iwthr.eq.3.or.iwthr.eq.5)then
          if(itemper.eq.2)then
            do n=1,nbasest
              tminbase(n,m)=tminbase(n,m)+tadd
              tmaxbase(n,m)=tmaxbase(n,m)+tadd
            end do
          end if
        end if
      end do


c precip - all stations vary together by a fraction of the data value precip
      prangerand=.1
      do m=1,12
        propadd=prangerand * (rand(0)-.5)
        pptmon(m)=pptmon(m) + pptmon(m)*propadd
        if(iwthr.eq.2.or.iwthr.eq.3.or.iwthr.eq.5)then
          do n=1,nbasest
            pptbase(n,m)=pptbase(n,m) + pptbase(n,m)*propadd
          end do
        end if
      end do



      return
      end
