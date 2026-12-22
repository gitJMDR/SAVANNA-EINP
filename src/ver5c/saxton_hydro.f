      subroutine saxton_hydro(sandpc,claypc,theta33,theta1500,theta5000,
     -thetasat)

c based on Saxton et al. 1986. Soil Sci. Soc. Amer Jour. 50:1031
c inputs sand and clay percents
c outputs are vol. water contents at field cap., wilt pt., saturation (pore space)

      a = exp( -4.396 -0.0715*claypc -4.88e-04*sandpc*sandpc 
     -  -4.285e-05*sandpc*sandpc*claypc) *100.

      b = -3.14 -2.22e-03*claypc*claypc -3.484e-05*sandpc*sandpc*claypc

c all in kPa , theta33 is FC (.33bars), theta1500 is WP (15 bars)
c     theta = (psi/a)**(1./b)
      theta33 = (33./a)**(1./b)
      theta5000 = (5000./a)**(1./b)
      theta1500 = (1500./a)**(1./b)


      thetasat= 0.332 - 7.252e-04*sandpc + 0.1276*alog10(claypc)

c      theta10 = exp(2.32-alog(-4.396)/-0.0715)

      return
      end

