      subroutine systime(ntimer) 
c return system time in hundredths of a second since midnight as ntimer
      integer*4 ntimer
      integer idt(8)
c
c standard Fortran (replaces Lahey-specific 'call timer')
c date_and_time values: (5)=hour (6)=min (7)=sec (8)=millisec
      call date_and_time(values=idt)
      ntimer=((idt(5)*3600+idt(6)*60+idt(7))*100)+idt(8)/10
c
c microsoft powerstation version
c      call gettim(ihr,imin,isec,iless)
c      ntimer=(ihr*3600+imin*60+isec)*100 + ihless  
c
      return
      end 
