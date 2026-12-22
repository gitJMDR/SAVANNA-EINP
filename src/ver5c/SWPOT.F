      function swpot(swv,fcp,wlt,i50)
c calculate soil water potential from vol. soil water content
c incoming - swv soil water volumtric
c          -fcp vol water content at 1/3 bar .033MPa
c          -wlt vol water content at either 15 or 50 bar (5MPa)
c          -i50 1 wltp is 50 bar, 2-is 15 bar

c     soil water retention curve parameters calculated
c     based on log-linear eqn running through two known points(fcap&wltp)
c     slope is rise/run = (log(3)-log(15))/(fcap-wltp)
c     log10(3)-log10(15) = -.477-1.17 = -1.65
c     log10(3)-log10(50) = -.477-1.69 = -2.17
c     intercept is b=y-mx = -.477-m*fcap

      if(i50.eq.1)then
        smrc2= -2.17 / (fcp-wlt)
      elseif(i50.eq.2)then
        smrc2= -1.65 / (fcp-wlt)
      end if

      smrc1= -.477 - smrc2*fcp

      swpot=10.**(smrc1 + smrc2*swv)
      swpot=amin1(300.,swpot)

      return
      end

