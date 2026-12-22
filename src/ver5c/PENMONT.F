      subroutine penmont(radnet,vpd,rs,rab,rho,gamma,lambda,slope,et)

c Penman-Monteith ET
c can be used to estimate Penman PET, if rs set to 0.

c output : transp in gH2O/m2/s where m2 is m2 of ground or of leaf, 
c          depending on what m stands for in units of radnet and rs

c inputs:
c slope- slope of sat vap press vs. temp kPa/oC
c gamma - psychrometer constant (kPa/oC)
c lambda - latent heat of vaporiz - J/g 
c rho - density of air kg/m3
c radnet - net radiation J/m2/s
c vpd - vapor pressure deficit kPa
c rs - stomatal resistance in s/m
c rab - atmos resistance in s/m (leaf bound + canopy bound)

      real lambda
c heat capacity of air 1012 J/kg/deg
      data cp/1012./

c if resist in s/m
c et = evap in g/m2/s
      x1 = slope*radnet + (rho*cp*vpd)/rab
      x2 = slope + gamma*(1.+ (rs/rab))
      et = x1/(lambda*x2)

c units of x1 = kPaJ/m2s
c units of x2 = kPa/deg
c units of et = kPaJ/m2s * kPa/deg * g/J = g/m2s 

      return
      end
 




