       subroutine chkcover
c Check if total cover =1, sum species proportions=1
c
c Added note on cover inputs -
c Cant allow 0 tree or shrub cover, model will divide by 0 in many places
c  where it is defined that there ought to be a plant species there
c  If define that a woody species grows in facet 2 or 3 in sppmix.prm
c  then the model will try to simulate a plant there, but if cover is 0
c  then the pop. model will init 0 plants there, which causes problems
c The wdcvr and shcvr are checked and set to 1.e-6 in the mapread program
c
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'pathname.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'

      data ierx2/0/,ierx3/0/,ierx4/0/,ierx5/0/

c check that covers are OK
c it's OK if subcvr = 0 now (10/98)
      ier=0
      do narea=1,nareat

      if(nstp(1,narea).gt.0)then

        chk1=0.
        do nsub=1,nsubar
          if(subcvr(nsub,narea).gt.0.)then
            chk1=chk1+subcvr(nsub,narea)
            chk2=wdcvr(nsub,narea)+shcvr(nsub,narea)
            if(chk2.gt.1.0)then
              ier=1
              ierx2=ierx2+1
            end if
            if(shcvru(nsub,narea).gt.wdcvr(nsub,narea))then
              ier=1
              ierx3=ierx3+1
              shcvru(nsub,narea)=wdcvr(nsub,narea)
            end if
          end if
        end do   
        if(chk1.lt..99)then
          ier=1
          ierx4=ierx4+1
        end if
        if(chk1.gt.1.01)then
          ier=1
          ierx5=ierx5+1
        end if

      end if
      end do  

c write to error message file

      if(ier.eq.1)then
        if(iomsg.eq.1)write(*,*)'CHECK ERROR.OUT'
        open(2,file=adjustl(outpath//'error.out'),position='append')
        if(ierx2.gt.0)write(2,2011)ierx2
2011    format(' - Woody + overstory shrub cover was > 100% in ',i4,
     *  ' instances' )
        if(ierx3.gt.0)write(2,2012)ierx3
2012    format(' - Understory shrub cover was > woody Cover in ',i4,
     *  ' instances')
        if(ierx4.gt.0)write(2,2013)ierx4
2013    format(' - Total subarea cover was < 100% in ',i4,'instances ')
        if(ierx5.gt.0)write(2,2014)ierx5
2014    format(' - Total subarea cover was > 100% in ',i4,'instances ')
        close(2)
      end if

      return
      end
