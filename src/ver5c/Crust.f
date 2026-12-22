      subroutine crust(narea)
c determine if a crusting event should occur
      include 'arraysiz.inc'
      include 'state.inc'
      include 'templit.inc'
      include 'snwprm.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'runcon.inc'
      include 'cdiscnt.inc'
      include 'grdvar5.inc'

c if snow is already crusted, return
      if(ncrust(narea).eq.1)return

c programmed crusting - note return statement which skips random approach below
      if(iprogcrust.eq.1.and.iranw.eq.0)then
        if(icrustevent.eq.1)then
          if(ihdfc.eq.1)then
            icrst=0
            do nscn=1,nspcon
              if(force(nscn,narea).gt.0.and.
     -           nrangecrst(nscn,ncrustevent).eq.1)
     -        icrst=1
            end do
            if(icrst.eq.1)ncrust(narea)=1
          else
            ncrust(narea)=1
          end if
        end if
        return
      end if

c base probability modified by a temperature effect
c convert montly prob. to probablity per dt (week), since calling every dt
      x=alint(temper,pcrustt,5)
      pcrst=pcrustm(month)*x
      pcrst=pcrst/float(ndtmn)

c if synchronous - using same random number for all cells
      if(indcrst.eq.0)then
        if(rndcrst.le.pcrst)ncrust(narea)=1
      end if
c asynchronous, independent crusting among cells
      if(indcrst.eq.1)then
        rindep=rand(0)
        if(rindep.le.pcrst)ncrust(narea)=1
      end if

      return
      end
