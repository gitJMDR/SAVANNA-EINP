C     Last change:  MBC  20 May 2003   12:52 pm
      subroutine popdage

      include 'arraysiz.inc'
      include 'popagev.inc'
      include 'culldat.inc'
      include 'stateh.inc'
      include 'cvars.inc'
      include 'cndprm.inc'
      include 'runcon.inc'
      include 'burden.inc'
      include 'herdldg.inc'
      integer nbper(nsphx)
      real cindx(nsphx)

      common /dthrand/dthrndyr(nsphx)
      common /preymort/preydeath(nsphx)
c MBC2026 F-86 (notes/465): for delwtdth, the month's lean deaths (dlean) and animals
c left after this routine's deaths, before births, culls, burden, predators (ansurv).
c A lean death is the part of a class's deaths above its ordinary (age) rate, the
c part that the tables of condition and energy balance add.
      common /leandth/dlean(nsphx,5),ansurv(nsphx,5)
c the lean share of the applied rate, kept from where the rates are formed until
c the deaths, drawn as whole numbers or not, are subtracted
      real shlean(nagex,2,nsphx)


c MBC2026 F-86 (notes/465): zero at every call, before the early return below
      dlean=0.
      ansurv=0.

c sex/age class population model, equivalent to Leslie Matrix
c zero accumulator arrays at start of month of births
      do nscn=1,nspcon
        if(month.eq.monbirth(1,nscn))then
          birtht(nscn)=0.
          do n=1,6
            deatht(nscn,n)=0.
          end do
        end if
      end do

 
c The population model

c skip pop model if less than start time for it
      if(mtime.lt.mstrtp)return

c age animals, on month of first birth per year
c ageing should occur at beginning of this time step, since births are
c based on number of female animals of the age they are now, not last year
      do nscn=1,nspcon
        if(month.eq.monbirth(1,nscn).and.ipopfix(nscn).eq.0)then
          do nsex=1,2
            popage(nagemx(nscn),nsex,nscn)=
     -        popage(nagemx(nscn),nsex,nscn)+
     -        popage(nagemx(nscn)-1,nsex,nscn)
            do nage=nagemx(nscn)-1,2,-1
              popage(nage,nsex,nscn)=popage(nage-1,nsex,nscn)
            end do
            popage(1,nsex,nscn)=0.
          end do
        end if
      end do
        
c condition if some of popul has migrated out is weigted mean of residents and migrants
      do nscn=1,nspcon
        if(migrate(nscn).eq.1.and.ipopfix(nscn).eq.0.and.
     -     hpopt(nscn)+hpoptoff(nscn).gt.0.) then
          cindx(nscn)=(cond(nscn)*hpopt(nscn)+
     -      condimm(nscn)*hpoptoff(nscn))/(hpopt(nscn)+hpoptoff(nscn))
        else
          cindx(nscn)=cond(nscn)
        end if
      end do

c deaths

c annual variation in death rate
c convert to monthly rate
      if(month.eq.1)then
        do nscn=1,nspcon
          dthrndyr(nscn)=xnorm(0.,dthrtstd(nscn),0)/12.
        end do
      end if

      deathtot=0


      do nscn=1,nspcon
        if(ipopfix(nscn).eq.0)then
          dthcfemale=alint(cindx(nscn),dthcondfemale(1,1,nscn),4)
          dthcmale=alint(cindx(nscn),dthcondmale(1,1,nscn),4)
          dthcnewbrn=alint(cindx(nscn),dthcondnewbrn(1,1,nscn),4)
          dthe=alint(ebalcurr(3,nscn),dthebal(1,1,nscn),2)
          do nsex=1,2
             do nage=1,nagemx(nscn)
               if(nage.ge.3)then
                 if(nsex.eq.1)iage=4
                 if(nsex.eq.2)iage=5
               elseif(nage.eq.2)then
                 if(nsex.eq.1)iage=2
                 if(nsex.eq.2)iage=3
               elseif(nage.eq.1)then
                 iage=1
               end if

               dthnom=dthrtage(nage,nsex,nscn)+dthrndyr(nscn)
               dthnom=amax1(0.,dthnom)
               dthnom=amin1(1.,dthnom)
               if(iage.eq.1)then
                 dthci=dthcnewbrn
               elseif(iage.eq.3.or.iage.eq.5)then
                 dthci=dthcmale
               else
                 dthci=dthcfemale
               end if
               dthrx=amax1(dthnom,dthci,dthe)
c MBC2026 A-8L (notes/143): herd ledger, output only. The cause whose rate set
c dthrx: 1 nominal (age), 2 condition, 3 energy balance; a tie goes to the
c nominal rate, then to condition.
               if(dthnom.ge.dthci.and.dthnom.ge.dthe)then
                 hl_cause(nage,nsex,nscn)=1
               elseif(dthci.ge.dthe)then
                 hl_cause(nage,nsex,nscn)=2
               else
                 hl_cause(nage,nsex,nscn)=3
               end if
               dthrt=amin1(dthrx,1.)
c MBC2026 A-6 (notes/140, M-056): clamp the capped value; this line read dthrx,
c which discarded the cap above, so a table rate >1 drove a class negative.
               dthrt=amax1(dthrt,0.)
c MBC2026 F-86 (notes/465): the part of the applied rate above the ordinary rate,
c as a share of the applied rate; 0 where the ordinary rate sets the deaths
               shlean(nage,nsex,nscn)=0.
               if(dthrt.gt.0.)shlean(nage,nsex,nscn)=
     -          amax1(0.,dthrt-dthnom)/dthrt
               deathtot(nage,nsex,nscn)=dthrt*popage(nage,nsex,nscn)
             end do

c integer death only, handle demographic stochasticity
c the remainder from an integer value is a probability of a death
             if(idemostoc(nscn).eq.1)then
               do nage=1,nagemx(nscn)
                 ndth=int(deathtot(nage,nsex,nscn))
                 rem=deathtot(nage,nsex,nscn)-float(ndth)
                 x=rand(0)
                 if(x.lt.rem)ndth=ndth+1
                 xdth=float(ndth)
                 deathtot(nage,nsex,nscn)=xdth
               end do
             end if
          end do
        end if
      end do 
c births

      birthtot=0

      nbper=0

      do nscn=1,nspcon

c the next few lines are done for every population, even if using fixed values,
c to get output for congest

c running average condition index for calculating average condition 
c during pregnancy (conception on through)
        do i=12,2,-1
          congest(i,nscn)=congest(i-1,nscn)
        end do
        congest(1,nscn)=cindx(nscn)

c running average condition index - just for output now
        condav(nscn)=0.
        do i=1,3
          condav(nscn)=condav(nscn)+congest(i,nscn)
        end do
        condav(nscn)=condav(nscn)/3.
            
 
c test if it is a birth month for the species
c coded for max of 2 birth months/year now
        do nb=1,2
          if(month.eq.monbirth(nb,nscn))nbper(nscn)=1
        end do
        if(nbper(nscn).gt.0)then
          nmgest=0
          do m=1,12
            if(mongest(m,nscn).eq.1)nmgest=nmgest+1
          end do

          congestav(nscn)=0
          do n=1,nmgest
            congestav(nscn)=congestav(nscn)+congest(n,nscn)
          end do
          if(nmgest.gt.0)then
            congestav(nscn)=congestav(nscn)/float(nmgest)
          else
            congestav(nscn)=0
          end if
        end if

        if(ipopfix(nscn).eq.0)then

          if(nbper(nscn).gt.0)then
            effci=alint(congestav(nscn),effcbrth(1,1,nscn),4)

c reset lactation month - set=0 here, will be incremented below
            lacmo(nscn)=0
            do nage=2,nagemx(nscn)
              brth =brthrtage(nage,nscn)*effci* popage(nage,1,nscn)
c integer births only, demographic stochasticity
              if(idemostoc(nscn).eq.1)then
                nbrth=int(brth)
                xbrth=float(nbrth)
                rem=brth-xbrth
                x=rand(0)
                if(x.lt.rem)nbrth=nbrth+1
                brth=float(nbrth)
              end if
              birthtot(nscn)=birthtot(nscn)+brth
            end do
c save births in this variable, not to be reset until next birth period
c or by deaths of newborns
c gives number of females that gave birth last time and may be lactating
            births(nscn)=birthtot(nscn)
          end if
 
c advance lactation month
          lacmo(nscn)=lacmo(nscn)+1
 
        end if
      end do  


c call culling submodel
c      call cullpopage(0)


c update herds now
      do nscn=1,nspcon
        if(ipopfix(nscn).eq.0)then

c problem with this is culling is a one-shot event while deaths occur monthly
c correct deaths for removals, assume removals reduce deaths in proportion to removals
c note adding back in removal to as basis for the proportion
c          do nsex=1,2
c            do nage=1,nagemx(nscn)
c               if(popage(nage,nsex,nscn).gt.0)then
c                 fremove=cullage(nage,nsex,nscn)/
c     -            (popage(nage,nsex,nscn)+cullage(nage,nsex,nscn))
c
c                 deathtot(nage,nsex,nscn)=
c     -            deathtot(nage,nsex,nscn)*(1.-fremove)
c               end if
c            end do
c          end do

c subtract deaths
          do nsex=1,2
            do nage=1,nagemx(nscn)
              popage(nage,nsex,nscn)=popage(nage,nsex,nscn)-
     -         deathtot(nage,nsex,nscn)
c MBC2026 A-8L (notes/143): herd ledger, output only
              hl_death(hl_cause(nage,nsex,nscn),nscn)=
     -         hl_death(hl_cause(nage,nsex,nscn),nscn)+
     -         deathtot(nage,nsex,nscn)
c MBC2026 F-86 (notes/465): lean deaths, and the animals left, on and off the
c system, before births are added, by simple class
              iage=1
              if(nage.eq.2)iage=1+nsex
              if(nage.ge.3)iage=3+nsex
              dlean(nscn,iage)=dlean(nscn,iage)+
     -         shlean(nage,nsex,nscn)*deathtot(nage,nsex,nscn)
              ansurv(nscn,iage)=ansurv(nscn,iage)+
     -         popage(nage,nsex,nscn)
            end do
c subtract death of newborns from births, to reduce number lactating females
c this will not handle twins, assumes one newborn/adult female
            births(nscn)=births(nscn)-deathtot(1,nsex,nscn)
          end do


c add births - after ageing takes place
          if(nbper(nscn).eq.1)then
            popage(1,1,nscn)=popage(1,1,nscn)+
     -        (1.-pmalebrth(nscn))*birthtot(nscn)
            popage(1,2,nscn)=popage(1,2,nscn)+
     -        pmalebrth(nscn)*birthtot(nscn)
c MBC2026 A-8L (notes/143): herd ledger, output only: the two amounts added
            hl_birth(nscn)=hl_birth(nscn)+
     -        (1.-pmalebrth(nscn))*birthtot(nscn)+
     -        pmalebrth(nscn)*birthtot(nscn)
          end if

        end if
      end do

 
c call culling submodel
      call cullpopage(0)

c burden: un-modeled mortality/fecundity (gated; iburden=0 => never called)
      if(iburden.eq.1)call burden(0)

c calculate secondary variables used for output

c time accumulators and sums
      death=0
      do nscn=1,nspcon

        if(ipopfix(nscn).eq.0)then

          do nsex=1,2
            do nage=1,nagemx(nscn)

c determine simple class from complete class, class 2,3 are yearlings
              if(nage.ge.3)then
                if(nsex.eq.1)iage=4
                if(nsex.eq.2)iage=5
              elseif(nage.eq.2)then
                if(nsex.eq.1)iage=2
                if(nsex.eq.2)iage=3
              elseif(nage.eq.1)then
                iage=1
              end if
              deatht(nscn,iage)=deatht(nscn,iage)+
     -           deathtot(nage,nsex,nscn)
              death(nscn,iage)=death(nscn,iage)+deathtot(nage,nsex,nscn)
            end do
          end do
c total deaths across age/sex classes
          deatht(nscn,6)=0
          death(nscn,6)=0
          do iage=1,5
            death(nscn,6)=death(nscn,6)+death(nscn,iage)
            deatht(nscn,6)=deatht(nscn,6)+deatht(nscn,iage)
          end do


c accumulate mortalities for use in the predator model - compensatory mortality
          if(ipredmodl.eq.1.or.ipredmodl.eq.3)then
            do iage=1,5
              preydeath(nscn)=preydeath(nscn)+death(nscn,iage)
            end do
          end if


c births - this time step, and cumulative
          brthdt(nscn)=birthtot(nscn)
          birtht(nscn)=birtht(nscn)+birthtot(nscn)

c total population on and off system (popage)
          hpopt(nscn)=0.
          do nsex=1,2
            do nage=1,nagemx(nscn)
              hpopt(nscn)=hpopt(nscn)+popage(nage,nsex,nscn)
            end do
          end do

c subtract total population off system (popageoff)
          if(migrate(nscn).eq.1)then
            hpopt(nscn)=hpopt(nscn)-hpoptoff(nscn)
            hpopt(nscn)=amax1(0.,hpopt(nscn))
          end if

c summarize into 5-age/sex classes - even if using data
          ans(nscn,1)=popage(1,1,nscn)+popage(1,2,nscn)
          ans(nscn,6)=hpopt(nscn)
          do iage=2,5
            ans(nscn,iage)=0
          end do
          do nage=2,nagemx(nscn)
            if(nage.gt.2)then
              ans(nscn,4)=ans(nscn,4)+popage(nage,1,nscn)
              ans(nscn,5)=ans(nscn,5)+popage(nage,2,nscn)
            else
              ans(nscn,2)=ans(nscn,2)+popage(nage,1,nscn)
              ans(nscn,3)=ans(nscn,3)+popage(nage,2,nscn)
            end if
          end do
          do iage=1,5
            pagsx(nscn,iage)=ans(nscn,iage)/
     -       (hpopt(nscn)+hpoptoff(nscn)+1.e-6)
            pagsx(nscn,iage)=pagsx(nscn,iage)+1.e-6
          end do

        end if
      end do


      return
      end
      


