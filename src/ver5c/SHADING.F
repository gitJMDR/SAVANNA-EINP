      subroutine shading(ovstk,areak,shdflay)
      dimension frabv(4),shdflay(4)
      data frabv/.125,.375,.625,.875/

c compute fraction of incident light intensity
c within herb, shrub or tree layer canopy
c by finding values for 4 canopy layers

c shdflay is the transmittance of the total leaf area above
c ie. the fraction of incident radiation reaching this canopy layer 
c areak is LAI*k of the canopy 
c ovstk is LAI*k of an overstory, ie above this canopy 
c frabv is a fractionation of the canopy


c break canopy into 4 sublayers
      areak=amin1(10.,areak)
      do nl=1,4
        shdflay(nl) = exp(-areak*frabv(nl))
      end do  

c transmittance of overstory plus leaf area in this layer
c (fraction of incident radiation after overstory interception)
c note that exp(-areak)*exp(-ovstk)=exp(-(areak+ovstk))
      if(ovstk.gt.0.)then
        ok=amin1(10.,ovstk)
        ovtr=exp(-ok)
        shdflay=shdflay*ovtr
      end if

      return
      end
