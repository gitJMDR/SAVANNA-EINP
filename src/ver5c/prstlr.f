      subroutine prstlr1(temper,rad,ptcoef,pet)
      real lambda
c daily PET (mm) from the Priestly-Taylor Eqn. 
c (Priestly&Taylor 1972, Mon Weath Rev 100:81)
c simplified as in Cambell 77
c input is T oC
c shortwave radiation flux rate - mean W/m2 for the period (usually 24hr)
c ptcoef is a value like .025 per oC 
c output in g/m2/s

c lambda in J/kg 
      lambda= 2501. - 2.408*temper

      pet=ptcoef*(temper+3.)*rad/lambda
      pet=amax1(pet,1.e-6)
      return
      end

      subroutine prstlr2(temper,rad,ptcoef,pet)
      real lambda
c daily PET (mm) from the Priestly-Taylor Eqn. 
c (Priestly&Taylor 1972, Mon Weath Rev 100:81)
c simplified as in Cambell 77
c input is T oC
c shortwave radiation flux - mean MJ/m2 for the period (usually 24hr)
c ptcoef is a value like .025 per oC 
c output in kg/m2 = mm (for the period)

c lambda in MJ/kg 
      lambda= 2.501 - .002408*temper

      pet=ptcoef*(temper+3.)*rad/lambda
      pet=amax1(pet,1.e-6)
      return
      end
