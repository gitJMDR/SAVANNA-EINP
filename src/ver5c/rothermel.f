       subroutine rothermel(fueldry,fueldep,sav,heatcont,packratio,
     -  fuelmoist,fuelmin,fuelmineff,windspeed,slopedeg,extinctmoist,
     -  react_intensity,spreadrate)
c Rothermel Fire Spread Model - Rothermel 1972
 
c inputs
c  fueldry - fuel load lb/ft2 
c  fueldep - ft
c  sav - surface to volume ratio 1/ft
c  heatcont - fuel heat content BTU/lb
c  packratio - packing ratio (=bulkdensity /partdensity)
c  fuelmoist - fuel moisture content lbwater/lbdrywt
c  fuelmin - fuel mineral content lb/lb
c  fuelmineff - effective fuel mineral content
c  windspeed - wind speed ft/min
c  slopedeg - slope in degrees
c  extinctmoist - moisture content of extinction

c outputs
c react_intensity - reaction intensity BTU/ft2/min
c spreadrate - spread rate ft/min


       vel_max=sav**1.5 * (1./(495+0.0594*sav**1.5))
       a=1./(4.77*sav**.1 - 7.27)
       packopt=3.348/(sav**.8189)
       pack=packratio/packopt
       vel_opt=vel_max*(pack**a) *
     -   exp(a*(1.-pack))

       ratiomoist=fuelmoist/extinctmoist
       dampmoist=1.-2.59*ratiomoist + 5.11*ratiomoist**2 -
     -   3.52*ratiomoist**3

       dampmoist=amax1(0.,dampmoist)

       dampmin=0.174/(fuelmineff**.19)

       fluxratio=(1./(192+.259*sav)) * 
     -   exp((0.792+0.681*sav**.5)*(packratio+.1))


       c=7.47*exp(-0.133*sav**.55)
       b=0.02526*sav**.54
       e=0.715*exp(-3.59e-4*sav)
       windfact=c*windspeed**b *(1./(pack**e))

       fuelnet=fueldry/(1.+fuelmin)

       slope=slopedeg*2*3.14159/360.
c slope factor uses the actual packing ratio (beta), per Rothermel 1972 /
c Albini 1976 (phi_s = 5.275 * beta^-0.3 * tan^2). Was 'pack' (=beta/beta_op).
       slopefact=5.275*(1./packratio**.3)*(tan(slope))**2

       bulkdens=fueldry/fueldep


       heatnum=exp(-138/sav)

       heat_preignition=250.+1116*fuelmoist

       react_intensity=vel_opt* fuelnet*heatcont*dampmin*dampmoist

       spreadrate=react_intensity*fluxratio*(1.+windfact+slopefact)/
     -    (bulkdens*heatnum*heat_preignition)

       return
       end   
