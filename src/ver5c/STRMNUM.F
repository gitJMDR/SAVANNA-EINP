      subroutine strmnum(pptt,nstrm)
      include 'templit.inc'
c estimate number of storms based on ppt, regression used
      xstrm=strmn(1)+strmn(2)*pptt
      nstrm=nint(xstrm)
      nstrm=max0(1,nstrm)
      nstrm=min0(30,nstrm)
      return
      end
