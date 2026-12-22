      subroutine canra(iresist,refht,ht,windsp,ra)
      data vkam/.41/

      z=refht

c aerodynamic resistance -
c note vegetation/canopy height is a parameter (penveght)
      if(iresist.eq.1)then
c most widely used eqn, as in Monteith p 88,90,94,98
c d0=zero plane displ., z0=roughness length
        d0=.63*ht
        z0=.13*ht
        ra=alog((z-d0)/z0)*alog((z-d0)/z0)/(vkam*vkam*windsp)
      end if
      if(iresist.eq.2)then
c form as in Cambell p 138, and Thornley p 131
        zm=.13*ht
        z0=.026*ht
        d0=.77*ht
        ra=alog((z-d0+z0)/z0)*alog((z-d0+zm)/zm)/(vkam*vkam*windsp)
      end if
      return
      end
