      subroutine key
c check expiration date on a keyfile
      include 'pathname.inc'
      integer :: datenow(8)
      character (len=10) :: tdate,ttime,tzone

      open(2,file=parmpath//'key',access='direct',recl=4)
      read(2,rec=11)imonexp
      read(2,rec=25)idayexp
      read(2,rec=41)iyrexp
      iex=0
c     extra security
c     read(2,rec=1)i
c     read(2,rec=99)j
c     if((i+j).eq.ne.1000)iex=1
      call date_and_time (tdate,ttime,tzone,datenow)
      if(iyrexp.lt.datenow(1))iex=1
      if(iyrexp.eq.datenow(1))then
        if(imonexp.lt.datenow(2))iex=1
        if(imonexp.eq.datenow(2))then
          if(idayexp.lt.datenow(3))iex=1
        end if
      end if
      if(iex.eq.1)then
        write(*,*)'The key for the program has expired. '
        write(*,*)'Press Enter to exit and return. '
        read(*,*)
        k=0
        do 909 i=1,100
          write(2,rec=i)k
909     continue
        stop 1
      end if
      close(2)
      return
      end
