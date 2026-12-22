      subroutine air(tair,eair,press,
     -  vdef,wdef,slpvpt,lambda,rho,gamma,esatair)
c calculate temperature dependent properties of air
      real lambda

c esat in kPa (used in mb units in GRASS) - a statement function
c see Dilley(1968) J. Appl. Met. 7:717
      esat(t)=.61078*exp(17.27*t/(237.3+t))

c saturation vapor pressure kPa
      esatair=esat(tair)
c vapor pressure deficit - kPa
      vdef=esatair-eair
c convert vapor pressure deficit kPa to mole fraction mol/mol
c where press is kPa atmos press   - see eqn 8.2 in Pearcy et al.   
      wdef=vdef/press
c slope of sat vap press vs. temp kPa/oC
      t1=tair+.5
      t2=tair-.5
      slpvpt=esat(t1)-esat(t2)
c latent heat of vaporiz - J/g 
      lambda=2501.-2.408*tair
c density of air kg/m3 at 100kPa pressure
      rho = 1.292-0.00428*tair
c correct for pressure
      rho=rho*press/100
c psychrometer constant (kPa/oC)
c     gamma=(.646+.0006*tair)*.1
c psychrometer constant (kPa/oC) = cp*p/(lambda*epsilon)
c epsilon = .622=ratio of mol. wt. water vapor to air
c specific heat of air at 100kPa (1bar) = 1012 J/kg/oC
c J/kg/deg *.001kg/g * kPa * g/J  =  kPa/oC
      gamma=1012.*press/(lambda*.622)*.001
 
      return
      end

