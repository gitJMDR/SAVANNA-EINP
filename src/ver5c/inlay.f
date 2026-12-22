      subroutine inlay(nsl,watrlaytop,watrlaybot,rdepth,smm)

c for a soil water layer, calculate mm of root layer that are in it
c the root layers are defined here as 0-200mm, 200-1000m, >1000mm

c watrlaytop and watrlaybot are depths of top and bottom of the soil layer

c smm() returns mm of the root layer in the soil layer

      real smm(3,3),rdepth(4)

      do lroot=1,3
        smm(nsl,lroot)=0.
        rtlaybot=rdepth(lroot+1)
        rtlaytop=rdepth(lroot)

c root layer totally above soil layer
        if(rtlaybot.lt.watrlaytop)then
          smm(nsl,lroot)=0.
        end if
c root layer totally below soil layer
        if(rtlaytop.gt.watrlaybot)then
          smm(nsl,lroot)=0.
        end if
c root layer totally includes soil layer
        if(rtlaybot.ge.watrlaybot.and.rtlaytop.le.watrlaytop)then
          smm(nsl,lroot)=watrlaybot-watrlaytop
        end if
c root layer partially above soil layer
        if(rtlaybot.lt.watrlaybot.and.rtlaybot.gt.watrlaytop.
     -     and.rtlaybot.lt.watrlaybot)then
          smm(nsl,lroot)=rtlaybot-watrlaytop
        end if
c root layer partially below model layer
        if(rtlaytop.gt.watrlaytop.and.rtlaytop.lt.watrlaybot.
     -     and.rtlaybot.gt.watrlaybot)then
          smm(nsl,lroot)=watrlaybot-rtlaytop
        end if
c root layer totally in soil layer
        if(rtlaytop.gt.watrlaytop.and.rtlaybot.lt.watrlaybot)then
          smm(nsl,lroot)=rtlaybot-rtlaytop
        end if
      end do

      return
      end
