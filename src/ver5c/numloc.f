      subroutine numlocpin
c ---------------------------------------------------------------------------
c Numeric-locale guard (MBC2026 A-LOC, notes/147): numlocpin and numlocchk.
c
c Why it is needed. The model reads its parameter files, map headers and
c population and weather files as text. The gfortran runtime turns text such
c as "1.5" into a number with the C library, which reads decimals according
c to the process's numeric locale (LC_NUMERIC). In the neutral "C" locale the
c decimal mark is a point. The executable uses the gfortran runtime of
c GCC 16.1.0 (MSYS2 UCRT64, libgfortran-5.dll). On Windows that runtime has
c no per-thread locale, so around each formatted READ or WRITE it switches
c the whole process to "C" and back, guarded by a counter. That switch has
c two defects (diagnosed in ticket A-SEG; notes/147):
c  1. The C runtime frees the saved locale name during the switch to "C",
c     so the switch back reads freed memory. Usually that memory reads as an
c     empty name, which selects the Windows regional format; rarely it cannot
c     be read and the run dies at start-up with a segmentation fault (exit
c     status 3; notes/145 section 9).
c  2. The counter is raised only by formatted statements but lowered by every
c     data-transfer statement, so the first unformatted read (the first
c     raster, in Mapdata) takes it below zero for good. From then on the
c     runtime never switches again, and every later formatted read runs under
c     whatever locale the last faulty switch left: the regional format. Where
c     that format writes decimals with a comma (French, German and others),
c     "1.5" is read as 1.0, with no error.
c
c numlocpin is called first in the main program, before any formatted I/O.
c Eight unformatted WRITEs to a scratch file make the counter negative, so
c the runtime never switches the locale and the process keeps the "C" locale
c it starts in: no read of freed memory, no drift to the regional format.
c Eight rather than one, so that nested formatted I/O cannot bring the
c counter back to zero. This relies on the counter as GCC 16.1.0 has it.
c If the scratch file cannot be opened or written, a warning is printed and
c the run goes on: numlocchk still guards the numbers read, but the rare
c start-up crash is then possible again.
c
c numlocchk relies on standard Fortran only: it reads the text "1.5" both
c list-directed and with an F edit descriptor, and stops the run (exit
c status 1, the A-5 convention of notes/139) unless both give exactly 1.5,
c which a real holds exactly. Mainprog.f calls it after the pin, at the end
c of initialisation and at the start of every month. Silent when it passes.
c ---------------------------------------------------------------------------
      integer iu,ios,k,nbad

      open(newunit=iu,status='scratch',form='unformatted',
     -  access='sequential',iostat=ios)
      if(ios.ne.0)then
        write(*,'(a,i0,a)')' WARNING: numeric-locale pin not set: no'
     -    //' scratch file could be opened (iostat ',ios,').'
        write(*,*)' The decimal-number check still guards this run;'
     -    //' see notes/147.'
        return
      end if
      nbad=0
      do k=1,8
        write(iu,iostat=ios)k
        if(ios.ne.0)nbad=nbad+1
      end do
      close(iu,iostat=ios)
      if(nbad.gt.0)then
        write(*,'(a,i0,a)')' WARNING: numeric-locale pin may not be set:'
     -    //' ',nbad,' of 8 scratch-file writes failed.'
        write(*,*)' The decimal-number check still guards this run;'
     -    //' see notes/147.'
      end if

      return
      end



      subroutine numlocchk(place,month,nyear)
c ---------------------------------------------------------------------------
c Decimal-number self-check (MBC2026 A-LOC, notes/147); see numlocpin above.
c   place        where the check is made, for the message
c   month,nyear  the simulated month and year, or 0,0 outside the time loop
c ---------------------------------------------------------------------------
      character*(*) place
      integer month,nyear,ios1,ios2
      real x1,x2
      character*8 txt

      txt='     1.5'
      x1=-1.
      x2=-1.
      read(txt,*,iostat=ios1)x1
      read(txt,'(f8.0)',iostat=ios2)x2
      if(ios1.eq.0.and.ios2.eq.0.and.x1.eq.1.5.and.x2.eq.1.5)return

      write(*,*)
      if(month.gt.0)then
        write(*,'(3a,i0,a,i0,a)')' ERROR: decimal numbers are being'
     -    //' misread (check at ',place,', simulated month ',month,
     -    ' of ',nyear,').'
      else
        write(*,'(3a)')' ERROR: decimal numbers are being misread'
     -    //' (check at ',place,').'
      end if
      write(*,'(a,f8.4,a,i0,a,f8.4,a,i0,a)')'  The text "1.5" was read'
     -  //' as ',x1,' (list-directed, iostat ',ios1,') and as ',x2,
     -  ' (F8.0, iostat ',ios2,').'
      write(*,*)' The numeric locale of the C runtime is not the neutral'
     -  //' "C" one, so decimals are read with the wrong decimal mark.'
      write(*,*)' This happens when the Windows regional format uses a'
     -  //' decimal comma (for example French or German) and the'
      write(*,*)' gfortran runtime leaves that format in force'
     -  //' (notes/147).'
      write(*,*)' Numbers read in this run may have been cut at the'
     -  //' decimal point. No output of this run may be used.'
      stop 1

      end
