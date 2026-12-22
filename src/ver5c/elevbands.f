      subroutine elevbands
c divide each watershed into at most 3 elevation bands of 300m
      include 'arraysiz.inc'
      include 'grdvar2.inc'
      include 'grdvar6.inc'
      include 'landhydr.inc'
      include 'runcon.inc'

      real elevmin(nhunit),elevmax(nhunit)


        elevmin= 10000
        elevmax=- 10000
        do narea=1,nareat
          nunit=nhydunit(narea)
c MBC2026 C-20: the range over simulated cells only, the cells the band loop below takes
          if(nunit.gt.0.and.nstp(1,narea).gt.0)then
            el=elev(narea)
            elevmin(nunit)=amin1(elevmin(nunit),el)
            elevmax(nunit)=amax1(elevmax(nunit),el)
          end if
        end do

        do nunit=1,nhydunitmx
          if(ncellhydunit(nunit).gt.0)then
            elrange=elevmax(nunit)-elevmin(nunit)
            if(elrange.le.300.)then
              nbandsunit(nunit)=1
            elseif(elrange.gt.300.and.elrange.le.600.)then
              nbandsunit(nunit)=2
            else
              nbandsunit(nunit)=3
            end if
          end if
        end do


        nband=0
        do narea=1,nareat
        if(nstp(1,narea).gt.0)then

          nunit=nhydunit(narea)
          if(nunit.gt.0)then
            elrange=elevmax(nunit)-elevmin(nunit)
            if(elrange.le.300.)then
              nband(narea)=1
            elseif(elrange.gt.300.and.elrange.le.600.)then
              b1=elevmin(nunit)+elrange*.5
              if(elev(narea).le.b1)then
                nband(narea)=2
              else
                nband(narea)=1
              end if
            else
              b1=elevmin(nunit)+elrange*.333
              b2=elevmin(nunit)+elrange*.666
              if(elev(narea).le.b1)then
                nband(narea)=3
              elseif(elev(narea).gt.b1.and.elev(narea).le.b2)then
                nband(narea)=2
              else
                nband(narea)=1
              end if
            end if



          end if

        end if
        end do

        return


      end

