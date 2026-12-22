      subroutine snowredist
      include 'arraysiz.inc'
      include 'pptwk.inc'
      include 'landhydr.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'grdvar6.inc'
      include 'runcon.inc'
      include 'snwprm.inc'


      real blowmm(3,nhunit)


c redistribute windblown snow

c calculate blowoff of each cell (to be subtracted from precip)
c do for each elevation band
      blowmm=0
      snowredis=0
      do narea=1,nareat
        nunit=nhydunit(narea)
        if(nstp(1,narea).gt.0.and.nunit.gt.0)then

          if(pptdt(narea).gt.0.)then
c estimate fraction of precip that is snow vs rain based on mean daily temp.

            tmp = (tmxarea(narea)+tmnarea(narea))/2.
            fsn = alint(tmp,psntmp,2)
            if(fsn.gt.0.)then
c windblow a function of elevation (windspeed) slope, aspect
c interception by trees is handled elsewhere
              fr=alinti2(aspect(narea),snwredisasp,5)
     -          *alinti2(slope(narea),snwredisslp,2)

              blowout=fr*real(pptdt(narea))*fsn
              iblowout=nint(blowout)
              snowredis(narea)=snowredis(narea)-iblowout
c total mm/cell for each band - same as total volume
              nb=nband(narea)
              blowmm(nb,nunit)=blowmm(nb,nunit)+iblowout

            end if

          end if
        end if
      end do

c distribute the blown snow in each band

      do narea=1,nareat
        nunit=nhydunit(narea)

        if(nstp(1,narea).gt.0.and.nunit.gt.0)then

           if(tsisnwband(narea).gt.0.)then
             nb=nband(narea)
             blowin=blowmm(nb,nunit)*tsisnwband(narea)
             snowredis(narea)=snowredis(narea)+blowin
           end if

        end if

      end do

      return
      end

