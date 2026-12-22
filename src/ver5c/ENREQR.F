      subroutine enreqr(init,nscn,iage,mo,bw,temper,
     - snodep,snoden,rqeng)

c complex energy budget, accounts for temperature etc
c uses equations out of Hobbs 1989 wildl. Monog. 101.

c all energy use in kcal/d/animal,
c total energy use returned as rqeng kcal/d/animal  METABOLIC ENERGY

c note - units are kcal per animal, not per kcal per kg

      save
      include 'arraysiz.inc'
      include 'enparm.inc'
      include 'pathname.inc'
      real lycost
c inputs
c init - =1 if initializing
c iage - age/sex of animal
c nscn - species of animal
c acthr - active time hr
c bedhr - bedded time hr
c lcta - lower critical temperature -active
c lctb - lower critical temperature - bedded
c trvhr -  travel time hr
c rumhr - ruminating time hr
c standc,standca - standing cost kcal/min/kg**.75  (.0627,.0750 doe,fawn)
c bw - body weight kg (60.,25. piceance doe, fawn)
c xin - x intercept heat prod. below low crit temp
c tcl - thermal conductance lying animal kcal/bw**.75/min/degC(.0027)
c tca - thermal conductance standing animal (.004)
c rmul - prop. travel time in untracked snow (.25)
c wlkrtc - walk rate - calves m/min
c wlkrta - walk rate - adults m/min
c snoden - snow density - g/cm3
c snodep - snow depth cm
c ndgest - number of days in gestation period
c temper - air temperature
c
      if(init.eq.1)then
c  initialize
        open(9,file=adjustl(parmpath//'enbal.prm'))
        read(9,*)nsp
        do 10 nn=1,nsp
          read(9,*)n
          read(9,*)lcta(n)
          read(9,*)lctb(n)
          read(9,*)tcl(n)
          read(9,*)tca(n)
          read(9,*)rmul(n)
          read(9,*)stanca(n),stancc(n)
          read(9,*)wlkrtc(n),wlkrta(n)
          read(9,*)wlkrtm(n)
          read(9,*)(briskht(iage,n),iage=1,5)
          read(9,*)(perges(n,m),m=1,12)
          read(9,*)(eathr(n,m),m=1,12)
          read(9,*)(trvhr(n,m),m=1,12)
          read(9,*)(bedhr(n,m),m=1,12)
          read(9,*)(rumhr(n,m),m=1,12)
10      continue
        close(9)
        return
      end if
c
c
      bw75=bw**.75
c
c estimate total energy expenditure
c
c bedded costs
c    lying cost
         if(iage.gt.1)lycost=(stanca(nscn)/1.33)*bw75
         if(iage.eq.1)lycost=(stancc(nscn)/1.33)*bw75
c    rumination cost
         rum=lycost*.02
c    lower critical temperature - lying
c    cost to thermoregulate while lying
         if(temper.ge.lctb(nscn))then
             eltr=0.
         else if(temper.lt.lctb(nscn))then
             eltr=(tcl(nscn)*(lctb(nscn)-temper))*bw75
         end if
c
c
c active costs
c
c    standing (posture)
         if(iage.gt.1)stncos=stanca(nscn)*bw75
         if(iage.eq.1)stncos=stancc(nscn)*bw75
c
c    added cost of travel due to snow
c    from Parker et al 1984
c        brisket heights - briskht, Parker et al. give for deer,elk
c        sinking depth
         rsd=(snodep/briskht(iage,nscn))*100.
         if(snoden.lt..3)sno=(.71*rsd*exp(.019*rsd))/100.
         if(snoden.ge..3)sno=(1.23*rsd*exp(.0223*rsd))/100.
         sno=sno*rmul(nscn)
c
c     locomotion costs - feeding
         trvmlt=2.97*(1./bw**.34)*bw
         if(iage.gt.1)dkmf=wlkrta(nscn)/1000.
         if(iage.eq.1)dkmf=wlkrtc(nscn)/1000.
         etfeed=trvmlt*dkmf * (1.+sno)
c     locomotion costs - moving
         dkmm=wlkrtm(nscn)/1000.
         etmove=trvmlt*dkmm * (1.+sno)
c
c    eating
         eatcos=.0053*bw
c    cost of cratering - parameters from Fancy and White 1985
         if(snoden.lt..3)crtcos=.0058*bw
         if(snoden.ge..3)crtcos=.0108*bw
c    add thermoreg
c    hobbs eqn
c        lcta(nscn)=-4.38- (((ea/actmin)/bw75)/tca(nscn))
c    or use read-in value
         if(temper.ge.lcta(nscn))then
            atr=0.
         else if(temper.lt.lcta(nscn))then
            atr=(tca(nscn)*(lcta(nscn)-temper))*bw75
         end if
c
c  gestation cost per day - the Robbins 1983 eqn for % of maintenance
c  is %=.000024*perges**3.13,  so this assumes maint. cost is 70*bw75
      if(iage.eq.4)then
        gescos=70.*bw75 * (.000024*(perges(nscn,mo)**3.13))/100.
      else
        gescos=0.
      end if
c

c activity budget
c
c  total expenditure
      restc=(eltr+lycost)*bedhr(nscn,mo)*60.
      rumc=rum*rumhr(nscn,mo)*60.
      actc=(atr+stncos)*(eathr(nscn,mo)+trvhr(nscn,mo))*60.
      trvc=etmove*trvhr(nscn,mo)*60.
c ratio of cratering time to eating time - after data in
c Collins and Smith on caribou, ratio=.1 at 40cm depth
      crthr=eathr(nscn,mo)*(.005*snodep)
      eatc=(eatcos+etfeed)*(eathr(nscn,mo)-crthr)*60.
      crtc=crtcos*crthr*60.

c  total energy outputs (requirements)
      rqeng=restc + rumc + actc + eatc + crtc + trvc + gescos
c
c      write(8,*)
c      write(8,*)'Class ',iage
c      write(8,*)'Resting ',restc
c      write(8,*)'Ruminating ',rumc
c      write(8,*)'Standing ',actc
c      write(8,*)'Foraging ',eatc
c      write(8,*)'Cratering ',crtc
c      write(8,*)'Travel ',trvc
c      write(8,*)'Gestation ',gescos
c      write(8,*)'Total ',rqeng
c
        return
c
        end
