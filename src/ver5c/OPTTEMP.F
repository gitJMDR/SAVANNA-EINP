      function opttemp(pmax,temp,tmax,tmin,topt)
c a bell-shaped temperature effect with an optimum
c pmax - y value at topt
c temp - temperature input
c tmax, tmin - temps where y value is 0
c topt - temp at max y
      if(temp.le.tmin)then
        opttemp=0.
        return
      end if
      q=(topt-tmin)/(tmax-topt)
      c1=(temp-tmin)/(topt-tmin)
      c2=(tmax-temp)/(tmax-topt)
      eff=pmax*c2*c1**q
      opttemp=amax1(0.,eff)
      return
      end
