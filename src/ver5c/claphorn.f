
        subroutine claphorn(nn,seta,psicm,skunsat)

        real setass(11),psiss(11),bsetas(11),ctais(11),SKS(11)
        

c inputs nn - soil texture code
c        seta - volumetric water content (cm/cm)
c outputs psibar - soil water potential bars
c         psicm  - SWP in cm
c         skunsat - unsaturated hydr cond. cm3/cm 

c-----------------------------------------------------------------------
c     Soil water matric potential-water content curves are described   |
c     by a two-section function with 4 parameters: SETASS(J),psiss(J), |
c     bsetas(J),ctais(J),and saturated hydraulic conductivity SKs,which |
c     are given for 11 soil types adopted from Clapp&Hornberger(1978),  |
c     and Cosby et al., (1984).                                        |
c       1) sand                            2) Loamy sand               |
c       3) Sandy loam                      4) Silt loam                |
c       5) Loam                            6) Snady clay loam          |
c       7) Silty clay loam                 8) Clay loam                |
c       9) Sandy clay                      10) Silty clay              |
c       11) Clay                                                       |
c-----------------------------------------------------------------------

c   saturated soil water content
c   units for setass is cm3/cm3
c       from Clapp&Hornberger (1974):CL
c       data setass/.395,.410,.435,.485,.451,.420,.477,.476,.426,.492,
c    -              .482/
c       from Cosby et al. (1984):CO
c       data setass/.339,.421,.434,.476,.439,.404,.464,.465,.406,.468,
c    -              .482/
c       average values
        data setass/.367,.416,.435,.481,.445,.412,.471,.471,.416,.480,
     -              .482/

c   units for psis is cm
c       data psiss /-12.1,-9.0,-21.8,-78.6,-47.8,-29.9,-35.6,-63.0,
c    -              -15.3,-49.0,-40.5/
c
c       data psiss /-2.32,-1.75,-3.16,-6.55,-4.71,-3.10,-5.99,-4.14,
c    -              -2.69,-4.53,-5.31/
        data psiss /-7.2, -5.4, -12.5,-42.6,-26.3,-16.5,-20.8,-33.6,
     -             -9.0, -26.8,-22.9/


c       data bsetas/4.05,4.38,4.90,5.30,5.39,7.12,7.75,8.52,10.4,10.4,
c    -              11.4/
c       data bsetas/2.79,4.26,4.74,5.33,5.25,6.77,8.72,8.17,10.73,
c    -              10.39,11.55/
        data bsetas/3.42,4.32,4.82,5.32,5.32,6.95,8.24,8.35,10.57,
     -              10.40,11.48/

c   ctais is seta/setas at inflection point of psi-seta/setas curve.
        data ctais /.92,.92,.92,.92,.92,.92,.92,.92,.92,.92,.92/


c    saturated conductivity
c    units of sks is cm/hr

c       data sks   /63.36,56.28,12.48,2.592,2.502,2.268,0.612,
c    -              0.882,0.780,0.372,0.462/
c       data sks  /5.767,3.429,2.230,1.703,1.844,2.080,1.480,1.603,
c    -             2.566,1.236,1.075/
        data sks /34.68,29.85,9.86,2.15,2.17,2.17,1.05,1.24,1.67,
     -            0.80,0.77/

         setas=setass(nn)
         bseta=bsetas(nn)
         psis=psiss(nn)
         sk=sks(nn)
         ctai=ctais(nn)

c D-53 guard: a transiently over-extracted (seta<=0) volumetric soil-water content is
c unphysical and makes the Clapp-Hornberger curve psis*y**(-b) return NaN (a fractional
c power of a NEGATIVE base) - the true origin of the cold-start encroachment soil-water
c NaN cascade (crushed herb layer over a dense fast-grown aspen canopy draws layer water
c negative). Treat such a cell as oven-dry: a bounded high suction with ~zero unsaturated
c conductivity. Every valid cell (seta>0) runs the original curve unchanged, so the
c off-state is byte-identical (rwc is already floored at 0 in watereffects).
         if(seta.le.0.)then
           psicm=-1.e5
           skunsat=0.
           return
         end if

         if(seta.le.setas)then
           y=seta/setas
         else
           y=1.
         end if

         if (y.le.ctai) then
           psicm=psis*(y**(-Bseta))
          else
           psii =psis*(ctai**(-bseta))
           auxm =psii/(1-ctai)**2 -
     -          (psii*Bseta)/(ctai*(1.-ctai))
           auxn =2*ctai-psii*bseta/(auxm*ctai)-1.
           psicm=-auxm*(y-auxn)*(y-1.)

         endif


c        if(psicm.ne.0.)then

c in this model, dont' allow WP < 1/3 bar or hydrcon gets to high for the timestep
            psicm=amin1(psicm,-336.)
            skunsat=sk*(psicm/psis)**(-2-3/bseta)
            if(skunsat.gt.sk)skunsat=sk

c        else
c          skunsat=sk
c        end if



      return

      end
