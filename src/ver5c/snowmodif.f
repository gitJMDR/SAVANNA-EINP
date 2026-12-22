       subroutine snowmodif

c effect of slope/aspect based on studies and model of Phil Farnes
c in Teton and Yellowstone N.P. (see reports)
       include 'arraysiz.inc'
       include 'grdvar1.inc'
       include 'grdvar2.inc'
       include 'grdvar3.inc'
       include 'pptwk.inc'
       include 'snwprm.inc'
       include 'runcon.inc'

      do narea=1,nareat
        if(nstp(1,narea).gt.0)then
          snowredis(narea)=0
          if(pptdt(narea).gt.0.)then
c estimate fraction of precip that is snow vs rain based on mean daily temp.
            tmp = (tmxarea(narea)+tmnarea(narea))/2.
            fsn = alint(tmp,psntmp,2)

            if(fsn.gt.0.)then

              asp=aspect(narea)
              if(asp.ge.15.and.asp.lt.45)then
                n=1
              else if(asp.ge.45.and.asp.lt.75)then
                n=2
              elseif(asp.ge.75.and.asp.lt.105)then
                n=3
              elseif(asp.ge.105.and.asp.lt.135)then
                n=4
              elseif(asp.ge.135.and.asp.lt.165)then
                n=5
              elseif(asp.ge.165.and.asp.lt.195)then
                n=6
              elseif(asp.ge.195.and.asp.lt.225)then
                n=7
              elseif(asp.ge.225.and.asp.lt.255)then
                n=8
              elseif(asp.ge.255.and.asp.lt.285)then
                n=9
              elseif(asp.ge.285.and.asp.lt.315)then
                n=10
              elseif(asp.ge.315.and.asp.lt.345)then
                n=11
              elseif(asp.ge.345.or.asp.lt.15)then
                n=12
              end if

c this is the modifier for open areas - will be affected by woody cover
c in water.f
              snowredis(narea)=amin1(slpaspmod(n),slpaspmodmx)*
     -         real(slope(narea)) * real(pptdt(narea))*fsn

              if(snowredis(narea).lt.0.)then
c MBC2026 S49 (notes/55): was monthly ppt, but snowredis is built from the TIMESTEP
c precip pptdt (:53) and the clamp below floors it at -pptdt (:57). Comparing a
c timestep flux against the monthly total under-triggers the clamp.
                 x=pptdt(narea)-snowredis(narea)
                 if(x.lt.0.)snowredis(narea)= -pptdt(narea)
              end if


c        if(snowredis(narea).gt.0)then
c      write(39,*)NAREA,snwopen,snowredis(narea),pptdt(narea),fsn,
c     -wcc,slpaspmod(n)
c      end if
            end if
          end if
        end if
      end do

      return
      end


