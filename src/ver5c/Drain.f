      subroutine drain(nf,nst,nlay,watr,drn)
c the tipping bucket model for drainage
c pass in an array of soil water, pass out new array after drainage
c field capacity and water table parameters come in the common block
      include 'arraysiz.inc'
      include 'slprm.inc'
      dimension drn(nlay),watr(nlay)

c drainage from top layers
      do l=1,nlay-1
        wtmax=fcap(l,nst)
c this would make it so that if layer below is saturated, this one can be as well
c       if(watr(l+1).ge..98*saturate(l+1,nst))
c    -   wtmax=saturate(l,nst)
        if(watr(l).gt.wtmax)then
          drn(l)=watr(l)-wtmax
          watr(l)=watr(l)-drn(l)
          watr(l+1)=watr(l+1)+drn(l)
        else
          drn(l)=0
        end if
      end do

c deep drainage from bottom layer
      drn(nlay)=0.
      wtmax=fcap(nlay,nst)
c this woudl allow bottom layer to fill to saturation, not just field capacity
c     wtmax=saturate(nlay,nst)
      if(watr(nlay).gt.wtmax)then
        drn(nlay)=watr(nlay)-wtmax
        watr(nlay)=wtmax
      end if

      return
      end

