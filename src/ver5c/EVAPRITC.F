      subroutine evapritch(nst,nd,aw,pet,es,es1,es2)
c compute soil evaporation based on Ritchies ET model
c (J.T. Ritchie, Water Resources Research, Vol.8, No.5). two constants
c (a,u) are needed. u=9*(a-3)**0.42. u has mm units and a has mm/day *.5 units.
c Ritchie's paper has suggested values of variables 
c
c this is strictly a daily model - a dt of one day is hard-coded
c
c pet is mm/d PET, aw is remaining mm of water avail. for evaporation
c
c nd is number of days passed since storm
c nd=0 if first call after a storm
c es is returned in mm
c
      include 'arraysiz.inc'
      include 'slprm.inc'
c the total state 1 and 2 evaps, and time of stage 2 evap
      save
c
      if(nd.eq.0)then
c first stage upper limit = u
c eqn in mm
        u=9.*(cona(nst)-3.)**.42
        s1=0.
        t=0.
      end if
c
c if avppt=0 we are in a second stage
c
      es1=0.
      es2=0.
c
c stage 1 soil evap = s1 - limited only by energy
      if(s1.lt.u)then
        es1=pet
        s1=s1+es1
        if(s1.gt.u)then
          es1=s1-u
        end if
        es1=amin1(aw,es1)
        es=es1
c stage 2 soil evap - limited by drying soil or energy
c increment time by one day
      else if(s1.ge.u)then
        t=t+1.
        es2 = cona(nst)*( sqrt(t)-sqrt(t-1.) )
        es2=amin1(es2,pet,aw)
        es=es2
      end if
c
      return
      end
