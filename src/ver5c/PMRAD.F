      function pmrad(pml,alpha,rad)
c light response curve - used in both the GRASS and Savanna models
c rad is in mmol photons/m2/sec -
c alpha is umol CO2/mmol photons if pml is umolCO2/m2/s (as also in GRASS model)
c
      pmrad=alpha*rad/sqrt(1.+(alpha*rad/pml)**2)
      return
      end
