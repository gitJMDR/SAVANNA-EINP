      subroutine popdatin

c open temporal population data file, read header, and position 

      include 'arraysiz.inc'
      include 'cvars.inc'
      include 'runcon.inc'
      include 'popagev.inc'
      include 'cndprm.inc'
      include 'filenam.inc'
      include 'pathname.inc'
      include 'anmsk.inc'
      real xmult(nsphx)
      
     


      if(nspcon.gt.0)then   

        open(3,file=adjustl(parmpath//hpopfile))
        if(iomsg.eq.1)then
          write(*,*)'Opening ',hpopfile
        end if

c always read simple age/sex distribution, need in case not simulating
c a population, for energy balance model
c read number of herds/populations
        read(3,*)nhrd
        if(nhrd.ne.nspcon)then
          write(*,*)
          write(*,*)'nhrd (number of herds) on ',hpopfile
          write(*,*)'and nspcon on simcon are not the same ' 
          write(*,*)'if a poponly run, nspcon is on poponly.prm'
          write(*,*)'nhrd nspcon ',nhrd,nspcon
          stop 1
        end if
c
c read initial population age/size/sex distributions and ensure normality
        do nscn=1,nhrd
          read(3,*)(pagsx(nscn,iage),iage=1,5)
          tot=0
          do iage=1,5
            tot=tot+pagsx(nscn,iage)
          end do
          do iage=1,5
            pagsx(nscn,iage)=pagsx(nscn,iage)/tot
          end do
        end do

        read(3,*)ipopin
        read(3,*)ihdens
        read(3,*)ipopmult
        read(3,*)(hpopmult(nscn),nscn=1,nhrd)

c write same info to header of anmask.out if using that option
        if(ioutanmask.eq.1)then
          write(88,*)nhrd,'  /nhrd'
          do nscn=1,nhrd
            write(88,880)(pagsx(nscn,iage),iage=1,5),nscn
880         format(4(f5.2,','),f5.2,' /pagsx-',i3)
          end do
          write(88,*)'3 /ipopin'
          write(88,*)'0 /ihdens'
          write(88,*)'1 /ipopmult '
          xmult=1.
          write(88,*)(xmult(n),n=1,nhrd),' /hmult'
        end if

c check start year on file and skip ahead if necessary
        if(ipopin.ge.1)then
          read(3,*)nfrst
          backspace(3)
          if(nyear.lt.nfrst)then
            write(*,*)' - Error - first year on herbivore population'
            write(*,*)'   data file > first year of the simulation '
            stop 1
          end if
          if(nyear.gt.nfrst)then
            write(*,*)'First year of simulation > first year on '
            write(*,*)'herbivore population file, skipping ahead '
            write(*,*)nyear,nfrst
c           pause
            do n=1,nyear-nfrst
              read(3,*)
            end do  
          end if
        end if


      end if

      return
      end
