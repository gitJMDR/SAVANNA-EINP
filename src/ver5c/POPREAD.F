      subroutine popread(init)
c read population data at beginning of year or month, onoff by month
      include 'arraysiz.inc'
      include 'statep.inc'
      include 'stateh.inc'
      include 'popagev.inc'
      include 'cvars.inc'
      include 'cndprm.inc'
      include 'runcon.inc'
      include 'runmult.inc'
c MBC2026 A-16 (notes/158): the open file's name, for the end-of-file message
      character*512 popfnm

      irwnd=0
c MBC2026 A-8L (notes/143): herd ledger, output only. A change this call makes
c to a herd's size is the ledger's imposed term (herdldgsnap, herdldg.f).
      if(init.eq.0)call herdldgsnap(1)

1     continue

      inew=0

c note if init=1, then setting initial conditions here, backspace data file
c as will re-read when time starts running

c by year
      if(ipopin.eq.2)then
        if(month.eq.1.or.init.eq.1)then
           read(3,*,end=10,err=10)ndum,(hpopdn(nscn),nscn=1,nspcon)
 
c Experiments for EINP to see which animal causes forb overgrazing in the south
c bison in not OK  hpopdn(2)=10.
c elk in OK        hpopdn(4)=10.
c deer in OK       hpopdn(6)=10.
c moose in not OK  hpopdn(8)=10.

           inew=1
c MBC2026 C-13b option (notes/248): a run that starts after January keeps
c its start year's line read, so the next January reads the next year's line
c (was: backspaced, so that January read the start year again and every
c pinned herd ran a year late to the end of the run). A January start is
c unchanged: its first January step re-reads the start year's line.
           if(init.eq.1.and.mstrt.eq.1)backspace(3)
         else
           return
        end if

c or by month or week
      else if(ipopin.eq.1.or.ipopin.eq.3)Then
        read(3,*,end=10,err=10)dum1,ndum2,ndum3,
     -      (hpopdn(nscn),nscn=1,nspcon)


        if(init.eq.1)backspace(3)
        inew=1

c or constant for specified periods of years
c check if time to read new values
      else if(ipopin.eq.0)then
        if(nyear.ge.nyrpopchg.and.month.eq.1.or.init.eq.1)then
          inew=1
c MBC2026 A-16 (notes/158, M-066): end of file before a change year. At the
c start (init=1) the file has no period at all: stop. Later it means no
c further change year, so it goes where the end of file below goes (20).
          read(3,*,end=19)nyrpopchg
          read(3,*,end=20)(hpopdn(nscn),nscn=1,nspcon)
          if(init.eq.1)then
            backspace(3)
            backspace(3)
          end if
          go to 21
19        if(init.eq.1)then
            inquire(3,name=popfnm)
            write(*,'(3a)')' ERROR: ',trim(popfnm),
     -        ': ipopin = 0 but no change year follows the header.'
            write(*,*)' After the header, give a year, then a line of',
     -        ' herd numbers (the file is hpopfile on simcon.prm).'
            stop 1
          end if
20        write(*,*)'Warning - Date is past the next change year on'
     -    ,' animal population data file'
          write(*,*)'Proceeding with current population sizes '
          nyrpopchg=1000000
21        continue
        end if
      end if

      if(inew.eq.1)then

c apply multiplier if a multiple run 
        if(multitype.eq.1)then
          do nscn=1,nspcon
            hpopdn(nscn)=hpopdn(nscn)*hmult(nscn)
          end do
        end if

c use run specific levels if a multiple run
        if(multitype.eq.3)then
           do nscn=1,nspcon
              hpopdn(nscn)=hpoprun(nscn)
           end do
        end if

c apply multiplier if  ipopmult=1
        if(ipopmult.eq.1)then
          do nscn=1,nspcon
            hpopdn(nscn)=hpopdn(nscn)*hpopmult(nscn)
          end do
        end if

c advise that pop data values are being scaled
        if(init.eq.1)then
          if(ihdens.eq.0.and.hpopkm2.gt.0.)then
             write(*,*)
             write(*,*)'NOTE - animal population data inputs are'
             write(*,*)'       being scaled to size of simulated area '
             write(*,*)'hpopkm2=',hpopkm2, 'simkm2=',simkm2
             write(*,*)'scalar=',simkm2/hpopkm2
             write(*,*)'set hpopkm2 to 0 if do not want to do this '
             if(simkm2.gt.hpopkm2)then
               write(*,*)'warning - simkm2>hpopkm2 - is likely an error'
             end if
           end if
         end if

c calculate total numbers from density - species flagged in ipopfix
c or scale total number to simulated area (window)
c do this start of run even if ipopfix=0, for initial conditions
        do nscn=1,nspcon
          if(ipopfix(nscn).eq.1.or.init.eq.1)then
            if(ihdens.eq.1)hpopt(nscn)=hpopdn(nscn)*simkm2
            if(ihdens.eq.0)then
              if(hpopkm2.gt.0.)then
                hpopt(nscn)=hpopdn(nscn)*simkm2/hpopkm2
              else
                hpopt(nscn)=hpopdn(nscn)
              end if
            end if
          end if
        end do

c do not allow 0 pop values - numerical reasons, set to an extreme low value
        do nscn=1,nspcon
          hpopt(nscn)=amax1(1.e-6,hpopt(nscn))
        end do

c save total data value as hpopdat
        hpopdat=hpopt

      end if


c ascribe age/sex values - the fundamental state variables
c for species that are data driven


c the age/sex composition is invariantly stored as popage() if ipopfix=1
      do nscn=1,nspcon
        if(ipopfix(nscn).eq.1)then
          tot=0
          do nage=1,nagemx(nscn)
            do nsex=1,2
              tot=tot+popage(nage,nsex,nscn)
            end do
          end do

          do nage=1,nagemx(nscn)
            do nsex=1,2
              x=hpopt(nscn)* (popage(nage,nsex,nscn)/tot)
              if(idemostoc(nscn).eq.1)then
                popage(nage,nsex,nscn)=nint(x)
              else
                popage(nage,nsex,nscn)=x
              end if
            end do
          end do

        end if

      end do


c if rewound, have to call initialization process in migrate to get the right
c proportion of animals off the system at this time, same month as when init model (Jan)
      if(irwnd.eq.1)call outmigrate(1)

c MBC2026 A-8L (notes/143): herd ledger, output only (see the top)
      if(init.eq.0)call herdldgsnap(2)

      return

c Rewind file when necessary          
10    continue           
      write(*,*)
      write(*,*)'            End of herbivore population data file'
     -   //' reached - rewinding'
      write(*,*)
      write(*,*)
      rewind(3)
c skip past read of # spp and age/sex distributions
      read(3,*)
      do nscn=1,nspcon
        read(3,*)
      end do
      do i=1,4
       read(3,*)
      end do
      irwnd=1
      go to 1

c
      end
