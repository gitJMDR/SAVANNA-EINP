      subroutine crownfire(crownmoist,canbot,fuel_kg,spreadrate_m,isi,
     -  crownbd,cantopavg,cfb,rsc,ros,icrown)

c crown fire behavior model of Van Wagner 1977,1992

      real iso,isi


c inputs
c     crownmoist - crown moisture content %
c     canbot=canopy bottom m
c     fueltot_kg - surface fuel kg/m2 
c     crownbd - crown bulk density kg/m3
c     spreadrate_m - spread rate in m/s
c     isi - initial spread index 

c outputs
c     cfb - fraction crown burned immature stand
c     rsc - crown fire spread rate m/min
c     ros - total fire spread rate m/min. immature and mature stand
c     icrown - 0- no crownfire, 1-passive, 2-active

c convert to m/min from m/s
      rss=spreadrate_m*60.

c critical surface intensity for starting crown fire
      h=460.+25.9*crownmoist
      iso=(.01*h*canbot)**1.5

c critical spread rate for starting crown fire
      rso=iso/(300.*fuel_kg)


c see if over critical rate, if not, return
      if(rss.lt.rso)then
        rsc=0
        ros=0
        cfb=0
        icrown=0
        return
      end if

c foliar moisture effect
      fme=1000.*(1.5-.00275*crownmoist)**4/h

c spread rate in crowns
      rsc=110.*(1.-exp(-.037*isi))**1.2

c crown fraction burned
      cfb1=1.-exp(-.238*(rss-rso))
      cfb2=1.-exp(-.108*(rss-rso))

c final rate of fire spread - Albini eqn
      if(rsc.gt.rss)then
        ros1=rss+cfb1*(rsc-rss)
        ros2=rss+cfb2*(rsc-rss)
      else
        ros1=rss
        ros2=rss
      end if

      if(cantopavg.gt.3.)then
        ros=ros2
        cfb=cfb2
      else
        ros=ros1
        cfb=cfb1
      end if

c critical spread rate (m/min) above which crown fire increases fire spread rate
      rac=.05/crownbd
c classify as passive, or active
      if(ros.lt.rac)then
        icrown=1
      else
        icrown=2
      end if


c convert to m/s
      rsc=rsc/60.
      ros=ros/60.



      return
      end







