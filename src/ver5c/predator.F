C     Last change:  MBC  22 May 2003    2:27 pm
      subroutine predator(init)
c predation and predator population growth

      include 'arraysiz.inc'
      include 'pred.inc'
      include 'runcon.inc'
      include 'cvars.inc'
      include 'popagev.inc'
      include 'statec.inc'
      include 'pathname.inc'
      include 'herdldg.inc'

      common /preymort/ preydeath(nsphx)

      real prden(nsphx,ngrpx,nprdx)
      real tprden(nsphx),vul(2,nagex)


      real pryng(nsphx,ngrpx,nprdx),proldf(nsphx,ngrpx,nprdx),
     - proldm(nsphx,ngrpx,nprdx),prfem(nsphx,ngrpx,nprdx),
     - prmal(nsphx,ngrpx,nprdx)
       real pryngyr(nsphx,ngrpx,nprdx),proldfyr(nsphx,ngrpx,nprdx),
     - proldmyr(nsphx,ngrpx,nprdx),prfemyr(nsphx,ngrpx,nprdx),
     - prmalyr(nsphx,ngrpx,nprdx)

      real predmin(ngrpx,nprdx)
      real tkill(nsphx,ngrpx,nprdx),tkillyr(nsphx,ngrpx,nprdx)
      real tkillsp(nsphx,nprdx)
      real tconskg(ngrpx,nprdx),tconskgyr(nsphx,nprdx)
      real compmort(nsphx,ngrpx,nprdx),addmort(nsphx,ngrpx,nprdx)
      real tcompyr(nsphx,ngrpx,nprdx)
      real tadditvyr(nsphx,ngrpx,nprdx)
      real preybioden(ngrpx,nprdx),preybiodenyr(ngrpx,nprdx)
      real r(ngrpx,nprdx)
      real tmasskill(ngrpx,nprdx),tmasskillyr(ngrpx,nprdx)
      real tmasskillprey(nsphx,ngrpx,nprdx)
c MBC2026 E2-FK (notes/164): young share of the expected kill, for food value
      real pryngfood(nsphx,ngrpx,nprdx)
      integer nspherd(nsphx)
      real lambda(ngrpx,nprdx)
      real xdum(ngrpx,nprdx)
      real tdisp(nprdx),tavailk(nprdx),availk(ngrpx,nprdx)
      real prx(5)


      real wdin(ngrpx)


 
      if(init.eq.1)then

        open(2,file=adjustl(parmpath//'pred.prm'))

              
c total number of predator species
        read(2,*)nspprdx
        if(nspprdx.ne.nspprd)then
          write(*,*)'Number of pred. spp. on pred.prm ne'
     -     //'number on predranges.prm '
        end if

c total number of prey species
        read(2,*)nsppc

c diagnostic group and species
        read(2,*)nspreddia,ngpreddia

c fixed populations or simulated
        read(2,*)(ipredfix(n),n=1,nspprd)

c per-predator calf-only flag (D-45): 1 = this predator's kills are restricted to
c young (nage<=myng) -- black bears take neonate calves, not adults, but `vuln` is
c shared per-prey across predators, so this makes the age selection predator-specific.
        read(2,*)(ipredyng(n),n=1,nspprd)

c read params by pred spp
        do nsppr=1,nspprd

          read(2,*)ngroupsx
          if(ngroupsx.ne.ngroups(nsppr))then
            write(*,*)'Number of pred. groups on pred.prm ne.'
     -       //' predranges.prm, pred. spp. ',nsppr
            stop 1
          end if

c flag for units number(1) or density(2)
          read(2,*)inunits

c Initial numbers or densities for each group 
          read(2,*)(wdin(n),n=1,ngroups(nsppr))

c convert density units if needed
          do ngrp=1,ngroups(nsppr)
            if(inunits.eq.2)then
              predn(ngrp,nsppr)=wdin(ngrp)*predrange(ngrp,nsppr)
            else
              predn(ngrp,nsppr)=wdin(ngrp)
            end if
          end do

c Max density (inverse of territory size) as a function of prey density
          read(2,*)((wlfdmx(i,j,nsppr),i=1,2),j=1,3)

c annual R (aka lambda) for predator species as function of kg food intake /year
          read(2,*)((predlambda(i,j,nsppr),i=1,2),j=1,3)

c max kg intake rate per day
          read(2,*)tconsmax(nsppr)

c Min density by species
          read(2,*)preddensmin(nsppr)

c Dispersal rate
          read(2,*)prdisp(nsppr)

c Fraction dispersing internally
          read(2,*)frdispin(nsppr)

c Min number by group
          do ngrp=1,ngroups(nsppr)
            predmin(ngrp,nsppr)=preddensmin(nsppr)*predrange(ngrp,nsppr)
          end do

c parameters for each prey item for this predator species
          do nsp=1,nsppc
            read(2,*)nherd
            read(2,*)(nspherd(nh),nh=1,nherd)
            nscn=nspherd(1)
c The functional response parameters.
c The Type III eqn can be equated to the disc eqn
c F = Fm*N*N / (N0*N0 + N*N) =
c     A*Ni(Ni+Nj)/[1. + A*Ni*(Ni+Nj)]
c  fmaxw is max number of prey killed per pred per year
c  - scaled to prey body wt
c  prey0 is the prey density (animals/km2) at the inflection pt
            read(2,*)fmaxw(nscn,nsppr),wprey0(nscn,nsppr),
     -       refuge(nscn,nsppr),preypref(nscn,nsppr)
c convert annual predation rate to monthly
            fmaxw(nscn,nsppr)=fmaxw(nscn,nsppr)/12.

            if(nherd.gt.1)then
              do nh=2,nherd
                nscn2=nspherd(nh)
                fmaxw(nscn2,nsppr)=fmaxw(nscn,nsppr)
                wprey0(nscn2,nsppr)=wprey0(nscn,nsppr)
                refuge(nscn2,nsppr)=refuge(nscn,nsppr)
                preypref(nscn2,nsppr)=preypref(nscn,nsppr)
              end do
            end if
          end do

        end do


c prey characteristics
        read(2,*)
        nherdt=0
        do nsp=1,nsppc
          nherdt=nherdt+1
          read(2,*)nherd
          read(2,*)(nspherd(nh),nh=1,nherd)
          nscn=nspherd(1)
          read(2,*)prcomp(nscn)
          read(2,*)preybodywt(nscn)
          read(2,*)preyyngwt(nscn),preymatwt(nscn)
          read(2,*)predible(nscn)
          read(2,*)myng(nscn),mold(nscn)
          read(2,*)vyng(nscn),vfem(nscn),vmal(nscn),
     -       voldf(nscn),voldm(nscn)

          if(nherd.gt.1)then
            do nh=2,nherd
              nherdt=nherdt+1
              nscn2=nspherd(nh)
              prcomp(nscn2)=prcomp(nscn)
              preybodywt(nscn2)=preybodywt(nscn)
              preyyngwt(nscn2)=preyyngwt(nscn)
              preymatwt(nscn2)=preymatwt(nscn)
              predible(nscn2)=predible(nscn)
              myng(nscn2)=myng(nscn)
              mold(nscn2)=mold(nscn)
              vyng(nscn2)=vyng(nscn)
              vfem(nscn2)=vfem(nscn)
              vmal(nscn2)=vmal(nscn)
              voldf(nscn2)=voldf(nscn)
              voldm(nscn2)=voldm(nscn)
            end do
          end if
        end do

        if(nherdt.ne.nspcon)then
          write(*,*)'Number of consumer spp. in pred.prm '
     -      //'not equal nspcon '
          stop 1
        end if

        close(2)


        
        do nsppr=1,nspprd
          do nscn=1,nspcon
 
c Derive parameters in the disk eqn.
c  handling time T (min. time to attack and kill one prey) (Fm = 1/T)

          
            if(fmaxw(nscn,nsppr).gt.0.)Then
              handtm(nscn,nsppr)=1./fmaxw(nscn,nsppr)
            else
              handtm(nscn,nsppr)=0
            end if
          
c  attack rate A (knowing N0 = sqrt(1./(A*T))
c  (also known as the encounter rate or search rate)

c in simple case units are 1/(prey/km2 * year/prey) = km2/year
c but here there is a squared term

            if(handtm(nscn,nsppr).gt.0.)then
              attack(nscn,nsppr)=
     -        1./(wprey0(nscn,nsppr)*wprey0(nscn,nsppr)*                
     -        handtm(nscn,nsppr))
            else
              attack(nscn,nsppr)=0
            end if

          end do
        end do



c translate age/sex prey vulnerabilities from simple to full age/sex class values
        do nscn=1,nspcon
          do nsex=1,2
            do nage=1,nagemx(nscn)
              if(nage.le.myng(nscn))then
                vuln(nage,nsex,nscn)=vyng(nscn)
              else if(nage.ge.mold(nscn))then
                if(nsex.eq.1)then
                  vuln(nage,nsex,nscn)=voldf(nscn)
                else
                  vuln(nage,nsex,nscn)=voldm(nscn)
                end if
              else
                if(nsex.eq.1)then
                  vuln(nage,nsex,nscn)=vfem(nscn)
                else
                  vuln(nage,nsex,nscn)=vmal(nscn)
                end if
              end if
            end do
          end do
        end do

 




c zero preydeath accumulator
        preydeath=0
c annual accumulators
        preybiodenyr=0
        tkillyr=0
        tcompyr=0
        tadditvyr=0
        tmasskillyr=0
        tconskgyr=0
        pryngyr=0
        prfemyr=0
        prmalyr=0
        proldfyr=0
        proldmyr=0
        prx=0



c write out calculated parameter values
        open(9,file=adjustl(outpath//'predprm.out'))  
        write(9,*)'Calculated pred parameters '
        do nsppr=1,nspprd
          write(9,*)'nscn, handtm, attack'
          do nscn=1,nspcon
            write(9,*)nscn, handtm(nscn,nsppr), attack(nscn,nsppr)
          end do
        end do
        close(9)



c if using population data, open file and read it
        iprfix=0
        do n=1,nspprd
          if(ipredfix(n).eq.1)iprfix=1
        end do
        if(iprfix.eq.1)then
          open(92,file=adjustl(parmpath//'predpop.dat'))
          read(92,*)ny
          if(ny.lt.nyear)then
            nread=nyear-ny
            do i=1,nread
              read(92,*)ny
            end do
            backspace(92)
          elseif(ny.gt.nyear)then
            write(*,*)'Start year on predpop.dat > first year of run '
            stop 1
          else
            backspace(92)
          end if
c MBC2026 C-13b option (notes/248, Q8): a run that starts after January
c reads its start year's line now, as that year's January read would have,
c so the prescribed numbers hold from the first month and the next January
c reads the next year's line (was: pred.prm's numbers to December, then
c every line a year late to the end of the run). A January start skips it.
          if(mstrt.ne.1)then
            read(92,*,iostat=iosp)ny,
     -        ((xdum(ngrp,nsppr),ngrp=1,ngroups(nsppr)),nsppr=1,nspprd)
            if(iosp.ne.0.or.ny.ne.nyear)then
              write(*,'(a,i0,a)')' ERROR: predpop.dat: no readable line'
     -          //' for the start year ',nyear,'.'
              stop 1
            end if
            do nsppr=1,nspprd
              if(ipredfix(nsppr).eq.1)then
                do ngrp=1,ngroups(nsppr)
                  predn(ngrp,nsppr)=xdum(ngrp,nsppr)
                end do
              end if
            end do
          end if
        end if

        return

      end if


c end initialization

c begin model

c read data if necessary
      if(month.eq.1.and.iprfix.eq.1)then
c MBC2026 A-16 (notes/158, M-066): a missing or unreadable year stops the run
c (was unguarded: a runtime error past the file's last row)
         read(92,*,end=91,err=92)ny,
     -     ((xdum(ngrp,nsppr),ngrp=1,ngroups(nsppr)),nsppr=1,nspprd)
         go to 93
91       write(*,'(a,i0,a)')' ERROR: predpop.dat: no line for year ',
     -     nyear,' (end of file reached).'
         write(*,*)' The prescribed predator numbers must run to the',
     -     ' last year of the run.'
         stop 1
92       write(*,'(a,i0,a)')' ERROR: predpop.dat: the line for year ',
     -     nyear,' cannot be read.'
         write(*,*)' Each line must hold the year and one number per',
     -     ' predator group.'
         stop 1
93       continue
         do nsppr=1,nspprd
           if(ipredfix(nsppr).eq.1)then
             do ngrp=1,ngroups(nsppr)
               predn(ngrp,nsppr)=xdum(ngrp,nsppr)
             end do

           end if
         end do
      end if


      pryng=0
      proldf=0
      proldm=0
      prfem=0
      prmal=0

      prkill=0
      preybioden=0
      tmasskill=0
      tconskg=0
      r=0
      lambda=0
      prden=0

      do nsppr=1,nspprd 

        do ngrp=1,ngroups(nsppr)
c        if(predn(ngrp,nsppr).gt.0.)then



c functional response
c prkill is number prey killed per pred
c given prey density prden/km2 in the pred's territory

c hard-code method
          imethod=1

          tprden=0.
          do nscn=1,nspcon

            if(fmaxw(nscn,nsppr).gt.0..and.
     -      huntarea(nscn,ngrp,nsppr).gt.0.)then

              prden(nscn,ngrp,nsppr)=prey(nscn,ngrp,nsppr)/
     -          huntarea(nscn,ngrp,nsppr)  
     -          * preypref(nscn,nsppr)

              tprden(nscn)=tprden(nscn)+prden(nscn,ngrp,nsppr)

c alternate prey density - use their density in pred range, not hunt range of this prey
c a more precise approach would actually calculate the alt prey density in the overlap areas with this prey
c but would be complex to store all overlap areas and feed it to poponly, could make an option though
              do nalt=1,nspcon
                if(nalt.ne.nscn.and.fmaxw(nalt,nsppr).gt.0..and.
     -          huntarea(nalt,ngrp,nsppr).gt.0.)then
                  prdenalt=prey(nalt,ngrp,nsppr)/
     -             predrange(ngrp,nsppr) 
     -             * preypref(nalt,nsppr)
                  altden=prdenalt*preybodywt(nalt)/preybodywt(nscn)

                  tprden(nscn)=tprden(nscn)+altden
                end if
              end do

c Abrahms and Allison (1982) eqn. with prey using same refugia
c use prey densities of diff. spp. as if they were equiv.
              if(imethod.eq.1)then
                prkill(nscn,ngrp,nsppr)=(attack(nscn,nsppr)*
     -           prden(nscn,ngrp,nsppr)
     -           *tprden(nscn)) / (1. + attack(nscn,nsppr)
     -           *handtm(nscn,nsppr)*tprden(nscn)*tprden(nscn))

c this is equivalent to
c               prkill(nscn,ngrp,nsppr)=fmaxw(nscn,nsppr)*prden(nscn)*
c    -          tprden(nscn) / (wprey0(nscn,nsppr)*wprey0(nscn,nsppr)
c    -          + tprden(nscn)*tprden(nscn) )
              end if

c Abrahams and Allison eqn. for different refugia - must be very careful about how densities
c are calculated - use the area of the appropriate range for each species
              if(imethod.eq.2)then
                prkill(nscn,ngrp,nsppr)=(attack(nscn,nsppr)*
     -           prden(nscn,ngrp,nsppr)*
     -           prden(nscn,ngrp,nsppr)) / (1. + attack(nscn,nsppr)*
     -           handtm(nscn,nsppr)*(prden(nscn,ngrp,nsppr)**2+
     -           tprden(nscn)**2))
              end if

c eqn for a single species
              if(imethod.eq.3)then
                prkill(nscn,ngrp,nsppr)=(attack(nscn,nsppr)*
     -           prden(nscn,ngrp,nsppr)*
     -           prden(nscn,ngrp,nsppr)) / (1. + attack(nscn,nsppr) *
     -           handtm(nscn,nsppr)*prden(nscn,ngrp,nsppr)*
     -           prden(nscn,ngrp,nsppr))
c this is equivalent to
c               prkill(nscn,ngrp,nsppr)=fmax(nscn,nsppr)*prden(nscn)
c    -          *prden(nscn)/ (wprey0(nscn,nsppr)*wprey0(nscn,nsppr)
c    -          + prden(nscn)*prden(nscn))
              end if

              if(prden(nscn,ngrp,nsppr).le.refuge(nscn,nsppr))
     -         prkill(nscn,ngrp,nsppr)=0.

            end if
          end do


c if using eqns for single spp
c divide up predation in proportion to prey weight intake if
c focusing on one species - an allocation of effort or time
c could also do it based on handling time, but Fmax=1/H,
c and Fmax scales to body wt, so about same result
c prkill now is rate of kill for a single species in terms of #prey/#pred/month
c sum up total potential mass kill, and allocate effort
c in proportion to mass from each prey
          if(imethod.eq.3)then
            tpreywt=1.e-6
            do nscn=1,nspcon
              preywt=prkill(nscn,ngrp,nsppr)*preybodywt(nscn)
              tpreywt=tpreywt+preywt
c             tpreywt=tpreywt+prkill(nscn,ngrp,nsppr)*handtm(nscn,nsppr)
            end do
c note prkill(n) and not sum(prkill) is the multiplier
            do nscn=1,nspcon
              preywt=prkill(nscn,ngrp,nsppr)*preybodywt(nscn)
c             preywt=prkill(nscn,ngrp,nsppr)*handtm(nscn)
              prkill(nscn,ngrp,nsppr)=prkill(nscn,ngrp,nsppr)
     -         * preywt/tpreywt
            end do
          end if


          tpr=1.e-6
          do nscn=1,nspcon
            pr=prkill(nscn,ngrp,nsppr)*huntarea(nscn,ngrp,nsppr)
            tpr=tpr+pr
          end do


c now know rates of predation in #prey/predator/month, calculate total numbers eaten
c remove prey # = #prey/pred * #predators
          do nscn=1,nspcon

            tkill(nscn,ngrp,nsppr)=prkill(nscn,ngrp,nsppr)*
     -       predn(ngrp,nsppr)

c allocation of predation effort among different prey ranges
c only need to do this because using huntareas not predrange
            pr=prkill(nscn,ngrp,nsppr)*huntarea(nscn,ngrp,nsppr)
            tkill(nscn,ngrp,nsppr)=tkill(nscn,ngrp,nsppr)*pr/tpr



c subtract compensatory mortality from total kill, to give additive mortality
c as fraction of prey deaths
c           compmort(nscn,ngrp,nsppr)=prcomp(nscn)*preydeath(nscn)
c as fraction of kills, but limited by supply of prey deaths
            compmort(nscn,ngrp,nsppr)=prcomp(nscn)
     -       *tkill(nscn,ngrp,nsppr)
            compmort(nscn,ngrp,nsppr)=amin1(compmort(nscn,ngrp,nsppr),
     -       preydeath(nscn))

            addmort(nscn,ngrp,nsppr)=tkill(nscn,ngrp,nsppr)-
     -       compmort(nscn,ngrp,nsppr)

            addmort(nscn,ngrp,nsppr)=amax1(0.,addmort(nscn,ngrp,nsppr))


c MBC2026 S52 (notes/60): "done with it now" was true only for the FIRST
c predator. This sits inside the nsppr/ngrp loops opened at :350/:352, so
c predator 1 zeroed the accumulator and every later predator then saw
c preydeath=0, making compmort=amin1(prcomp*tkill,0)=0 -- i.e. ALL of its
c kills were counted as additive rather than partly compensatory mortality.
c The shipped deck runs ipredmodl=1 with two predators (wolf + black bear),
c so black-bear predation was fully additive. Zeroing moved to after the
c species/group loops close (:745).

c distribute kill over sex/age classes
            addmortint=0
            xshort=0.
c MBC2026 E2-FK (notes/164): capped expected additive kill, young and all
            xyngexp=0.
            xallexp=0.
            if(hpopt(nscn).gt.0.)then

c use vulnerability indices, normalize
              vult=0
              do nsex=1,2
                do nage=1,nagemx(nscn)

                  if(popage(nage,nsex,nscn).gt.0.)then
                    vul(nsex,nage)=popage(nage,nsex,nscn)
     -               *vuln(nage,nsex,nscn)
c calf-only predators (e.g. black bear, ipredyng=1) take only young age classes
                    if(ipredyng(nsppr).eq.1.and.nage.gt.myng(nscn))
     -                vul(nsex,nage)=0.
                    vult=vult+vul(nsex,nage)
                  else
                    vul(nsex,nage)=0
                  end if
                end do
              end do

c distribute additive mortality
              do nsex=1,2
                do nage=1,nagemx(nscn)

c max(vult,tiny) guards the calf-only case (ipredyng=1) when no young are present
c -> all vul=0 -> xkill=0 (no 0/0). Identical to /vult whenever vult>0.
                  xkill=addmort(nscn,ngrp,nsppr)*vul(nsex,nage)
     -               /max(vult,1.e-20)
                  xexp=xkill
c MBC2026 E2-FK part 1 (notes/164, decision S88-1; step 3 of A-8, notes/142
c section 5.1, M-059): whole animals only when the prey herd's demography is
c in whole animals (idemostoc=1): int(xkill), plus one more with probability
c equal to the fraction (no draw when there is none), the form mgmtaction.f
c uses for removals and popdage.f for deaths. Otherwise (idemostoc=0) the
c expected kill is taken as it is. This was nint(xkill) and, below 1, a draw,
c for every herd: an expected kill in [0.5,1) always took a whole animal
c (biased up), and an idemostoc=0 herd drew a random number for every class.
                  if(idemostoc(nscn).eq.1)then
                    nkill=int(xkill)
                    xfrac=xkill-float(nkill)
                    xkill=float(nkill)
                    if(xfrac.gt.0.)then
                      if(rand(0).lt.xfrac)xkill=xkill+1.
                    end if
                  end if
c MBC2026 A-8 (notes/142, M-059): a class cannot lose more animals than it
c holds. A whole-animal kill from a class holding a fraction left it negative.
c xshort sums, class by class, the part of the EXPECTED kill (xexp, before any
c whole-animal draw) that exceeds the animals in the class; it comes off the
c expected kill that is reported and eaten (tkill), below. The applied kill
c (xkill, whole animals if idemostoc=1) is capped separately on the line
c above, so tkill and addmort stay in their different units (expected and
c applied), as before.
                  xavail=amax1(0.,popage(nage,nsex,nscn))
                  xkill=amin1(xkill,xavail)
                  xshort=xshort+amax1(0.,xexp-xavail)
                  addmortint=addmortint+xkill
c MBC2026 E2-FK (notes/164): the same capped expected kill, before any draw
                  xallexp=xallexp+amin1(xexp,xavail)
                  if(nage.le.myng(nscn))xyngexp=xyngexp+amin1(xexp,xavail)

c do not reduce if prey pop size is fixed

                  if(ipopfix(nscn).eq.0)then
                    popage(nage,nsex,nscn)=popage(nage,nsex,nscn)-xkill
c MBC2026 A-8L (notes/143): herd ledger, output only (the applied kill)
                    hl_kill(nscn)=hl_kill(nscn)+xkill
                  end if

c summarize offtake by simple age/sex classes
                  if(nage.le.myng(nscn))then
                    pryng(nscn,ngrp,nsppr)=pryng(nscn,ngrp,nsppr)+xkill
                    pryngyr(nscn,ngrp,nsppr)=pryngyr(nscn,ngrp,nsppr)
     -               +xkill

                  else if(nage.ge.mold(nscn))then
                    if(nsex.eq.1)then
                      proldf(nscn,ngrp,nsppr)=proldf(nscn,ngrp,nsppr)
     -                 +xkill
                      proldfyr(nscn,ngrp,nsppr)=
     -                 proldfyr(nscn,ngrp,nsppr)+xkill
                    else
                      proldm(nscn,ngrp,nsppr)=proldm(nscn,ngrp,nsppr)  
     -                 +xkill
                      proldmyr(nscn,ngrp,nsppr)=
     -                 proldmyr(nscn,ngrp,nsppr)+xkill
                    end if
                  else
                    if(nsex.eq.1)then
                      prfem(nscn,ngrp,nsppr)=prfem(nscn,ngrp,nsppr)
     -                 +xkill
                      prfemyr(nscn,ngrp,nsppr)=prfemyr(nscn,ngrp,nsppr)
     -                 +xkill
                    else
                      prmal(nscn,ngrp,nsppr)=prmal(nscn,ngrp,nsppr)
     -                 +xkill
                      prmalyr(nscn,ngrp,nsppr)=prmalyr(nscn,ngrp,nsppr)
     -                 +xkill
                    end if
                  end if
 
                end do
              end do
              addmort(nscn,ngrp,nsppr)=addmortint
c MBC2026 A-8 (M-059): annual kills (tkillyr, predator.out) and the predators'
c intake (tmasskillprey) count the expected kill only up to the animals each
c class holds.
              tkill(nscn,ngrp,nsppr)=tkill(nscn,ngrp,nsppr)-xshort
            end if

c MBC2026 E2-FK (notes/164, decision S88-1): the food value of a kill. The
c mass a predator eats (tmasskillprey, below) is the expected kill tkill times
c a body weight mixed between preyyngwt and preymatwt by pryngfood, the young
c share of the EXPECTED additive kill (each class's capped expected kill, no
c random draw), not of the kill applied this month. pryng and the other
c shares stay the reported shares of the applied kill. The rule:
c (a) a herd with age classes and an expected kill: the young classes
c     (nage<=myng) over all classes;
c (b) no such kill to take a share of (a herd with no age classes, so every
c     fixed herd, or no vulnerable animal present) and a calf-only predator
c     (ipredyng=1): 1, so the kill is valued at preyyngwt, the deck's young
c     weight, an upper bound for a predator of newborns. A calf-only
c     predator with no young present still keeps its expected kill in
c     tkill although nothing is taken from the herd: a gap that predates
c     this ticket (notes/142 section 9), is not reached on the shipped deck
c     and is not intended here;
c (c) otherwise 0, the adult weight, as before (for a fixed herd an upper
c     bound: the model holds no age mix for it).
c Set here for every prey, group and predator in every month, before its use.
            if(xallexp.gt.0.)then
              pryngfood(nscn,ngrp,nsppr)=xyngexp/xallexp
            else if(ipredyng(nsppr).eq.1)then
              pryngfood(nscn,ngrp,nsppr)=1.
            else
              pryngfood(nscn,ngrp,nsppr)=0.
            end if


c accumulate total kill, comp and addit. mort over year
            tkillyr(nscn,ngrp,nsppr)=tkillyr(nscn,ngrp,nsppr)+
     -       tkill(nscn,ngrp,nsppr)
c MBC2026 A-8L (notes/143): herd ledger, output only (the expected kill, as
c summed into tkillyr; information, not part of the ledger's residual)
            hl_kexp(nscn)=hl_kexp(nscn)+tkill(nscn,ngrp,nsppr)
            tcompyr(nscn,ngrp,nsppr)=tcompyr(nscn,ngrp,nsppr)+
     -       compmort(nscn,ngrp,nsppr)
            tadditvyr(nscn,ngrp,nsppr)=tadditvyr(nscn,ngrp,nsppr)+
     -       addmort(nscn,ngrp,nsppr)

c only reduce prey numbers if pop size is not fixed
c note hpopt is not the fundamental state variable, popage is
c and hpopt is calculated in popdage as sum of popage
            if(ipopfix(nscn).eq.0)then
              hpopt(nscn)=hpopt(nscn) - addmort(nscn,ngrp,nsppr)
            end if


          end do


c calculation of prey biomass density,
c note we use entire predator range, not prey range here - only for use in calc. pred. K 
          do nscn=1,nspcon
            den=prey(nscn,ngrp,nsppr)/predrange(ngrp,nsppr) 
     -       *preypref(nscn,nsppr)
            preybioden(ngrp,nsppr)=preybioden(ngrp,nsppr)+
     -       den*preybodywt(nscn)   
          end do
c sum over the year
          preybiodenyr(ngrp,nsppr)=preybiodenyr(ngrp,nsppr)+
     -     preybioden(ngrp,nsppr)




c output variables

c proportion of addit. mort. in each prey sex/age class
      
          do n=1,nspcon
            x=addmort(n,ngrp,nsppr)+1.e-6
            if(x.gt.0.)then
             pryng(n,ngrp,nsppr)=pryng(n,ngrp,nsppr)/x
             proldf(n,ngrp,nsppr)=proldf(n,ngrp,nsppr)/x
             proldm(n,ngrp,nsppr)=proldm(n,ngrp,nsppr)/x
             prfem(n,ngrp,nsppr)=prfem(n,ngrp,nsppr)/x
             prmal(n,ngrp,nsppr)=prmal(n,ngrp,nsppr)/x
            end if
          end do
      

c kg mass killed per day
c MBC2026 E2-FK (notes/164): weights mixed by pryngfood (was pryng, the young
c share of the applied kill; see the rule above)

          do nscn=1,nspcon
            tmasskillprey(nscn,ngrp,nsppr)=tkill(nscn,ngrp,nsppr)*
     -       (pryngfood(nscn,ngrp,nsppr)*preyyngwt(nscn) +
     -       (1.-pryngfood(nscn,ngrp,nsppr))*preymatwt(nscn))
c convert to mass killed per predator per day
c MBC2026 A-8 (notes/142, M-402): a group with no predators eats nothing. This
c divided by predn unguarded; predpop.dat sets 0 bears in 1984, 1988 and 2003,
c tkill is then 0 too, and 0/0 = NaN reached amin1(.,tconsmax) below, so
c predator.out reported 0 bears eating the bear cap of 5 kg/day.
            if(predn(ngrp,nsppr).gt.0.)then
              tmasskillprey(nscn,ngrp,nsppr)=
     -         tmasskillprey(nscn,ngrp,nsppr)/30.4/predn(ngrp,nsppr)
            else
              tmasskillprey(nscn,ngrp,nsppr)=0.
            end if
c sum mass kill rate over all prey spp
            tmasskill(ngrp,nsppr)=tmasskill(ngrp,nsppr)+
     -       tmasskillprey(nscn,ngrp,nsppr)
c sum consumable kg of prey/day over all prey spp
            tconskg(ngrp,nsppr)=tconskg(ngrp,nsppr)+
     -        tmasskillprey(nscn,ngrp,nsppr)*predible(nscn)


          end do
c sum mass kill rate over year
          tmasskillyr(ngrp,nsppr)=tmasskillyr(ngrp,nsppr)+
     -      tmasskill(ngrp,nsppr)
c max intake possible (excess above max is surplus killing)
          tconskg(ngrp,nsppr)=amin1(tconskg(ngrp,nsppr),tconsmax(nsppr))
c sum intake rate over year to find average for year
          tconskgyr(ngrp,nsppr)=tconskgyr(ngrp,nsppr)+
     -     tconskg(ngrp,nsppr)



c______________________________________________________________________
c Predator Population model - annual

c MBC2026 E-14 (A47): the two divisions by 12 moved here from the
c ipredfix block below, so that December's yearly fields of
c diagpred.out (biodenyr, conskgyr) are the year's means for fixed
c predators too. Nothing between here and the block touches either
c sum, so the block's arithmetic reads the same values as before.
          if(month.eq.12)then
            preybiodenyr(ngrp,nsppr)=preybiodenyr(ngrp,nsppr)/12.
            tconskgyr(ngrp,nsppr)=tconskgyr(ngrp,nsppr)/12.
          end if

          if(month.eq.12.and.ipredfix(nsppr).eq.0)then

c maximal predator number - density * rangesize, with density a f(prey biomass density)

c MBC2026 S49: was wlfdmx (== wlfdmx(1,1,1), always predator 1's max-density
c curve). wlfdmx is (2,3,nprdx); the per-species slice is wlfdmx(1,1,nsppr),
c matching the predlambda(1,1,nsppr) twin at :688. Byte-identical today (only the
c wolf, species 1, reaches here: bear has ipredfix=1 so the :664 guard is false),
c a latent landmine the moment the bear is made dynamic. See notes/55.
            predk(ngrp,nsppr)=alint(preybiodenyr(ngrp,nsppr),
     -        wlfdmx(1,1,nsppr),3)*predrange(ngrp,nsppr)



c numerical response of the pred population

c logistic  N=N*exp(r)  where r=rmax*(1-N/K)
c exp(r) = lambda (finite rate of increase) = N/No
c so r= ln(lamda)
c         prednew=predn(ngrp,nsppr)*predlambda
c         diff=prednew-predn(ngrp,nsppr)
c so, substituting for prednew,
c         diff=predn*respnum - predn = predn*(respnum-1)

c the yearly mean of food intake was taken above the ipredfix block (E-14)

c lambda as a function of kg/predator/yr food intake
            lambda(ngrp,nsppr)=
     -        alint(tconskgyr(ngrp,nsppr),predlambda(1,1,nsppr),3)


c population change (increment or decrement)
            popchange = predn(ngrp,nsppr)*lambda(ngrp,nsppr) - 
     -       predn(ngrp,nsppr)

c impose logistic (carrying capacity, territory size) limitation only if population
c   is growing
            if(popchange.gt.0.)then
              popchange=popchange*
     -         (1.-predn(ngrp,nsppr)/predk(ngrp,nsppr))
            end if

c compute r for output purposes
c MBC2026 A-8 (notes/142, M-402): r is 0 for a group with no predators (was
c log(0/0)).
            if(predn(ngrp,nsppr).gt.0.)then
              r(ngrp,nsppr)=log((predn(ngrp,nsppr)+popchange)/
     -          predn(ngrp,nsppr))
            else
              r(ngrp,nsppr)=0.
            end if

c update population
            predn(ngrp,nsppr)=predn(ngrp,nsppr)+popchange

 
c dispersal of predators in excess of their K 
            if(predn(ngrp,nsppr).gt.predk(ngrp,nsppr))then
              excess=predn(ngrp,nsppr)-predk(ngrp,nsppr)
              disp=predn(ngrp,nsppr)*prdisp(nsppr)
              dispn=nint(disp)
              disp=dispn
              disppred(ngrp,nsppr)=amax1(excess,disp)
            else
              disppred(ngrp,nsppr)=predn(ngrp,nsppr)*prdisp(nsppr)
            end if

            disppred(ngrp,nsppr)=amin1(disppred(ngrp,nsppr),
     -       predn(ngrp,nsppr))
            predn(ngrp,nsppr)=predn(ngrp,nsppr)-disppred(ngrp,nsppr)


c minimum number of predators
            if(predn(ngrp,nsppr).lt.predmin(ngrp,nsppr))then
              predn(ngrp,nsppr)=predmin(ngrp,nsppr)
            end if

          end if

c end of population model
c _____________________________________________________________________


c        end if
        end do
      end do
c end of species and group loop

c MBC2026 S52 (notes/60): reset the preydeath accumulator for popdage.f here,
c once every predator species and group has had its chance to compensate
c against it. Was at :497, inside those loops.
      preydeath=0.


c dispersal to sink pops - annual,like pop model
c NB: guard on month only -- nsppr is the loop-terminal value (nspprd+1) here, so
c ipredfix(nsppr) was an out-of-bounds read; the inner do-loops re-scope nsppr per
c species and pinned species carry disppred=0, so this is a correct no-op for them.
      if(month.eq.12)then

        tdisp=0
        tavailk=1.e-6
        do nsppr=1,nspprd 
          do ngrp=1,ngroups(nsppr)
            tdisp(nsppr)=tdisp(nsppr)+disppred(ngrp,nsppr)
            availk(ngrp,nsppr)=predk(ngrp,nsppr)-predn(ngrp,nsppr)
            availk(ngrp,nsppr)=amax1(0.,availk(ngrp,nsppr))
            tavailk(nsppr)=tavailk(nsppr)+availk(ngrp,nsppr)
          end do
        end do
        do nsppr=1,nspprd
          do ngrp=1,ngroups(nsppr)
             pr=availk(ngrp,nsppr)/tavailk(nsppr)
             predn(ngrp,nsppr)=predn(ngrp,nsppr)+
     -          tdisp(nsppr)*pr*frdispin(nsppr)
          end do
        end do

      end if
     







c output section

c sum annual kills over all groups of each pred. species
      tkillsp=0
      do nsppr=1,nspprd
        do ngrp=1,ngroups(nsppr)
          do nscn=1,nspcon
            tkillsp(nscn,nsppr)=tkillsp(nscn,nsppr)+
     -        tkillyr(nscn,ngrp,nsppr)
          end do
        end do
      end do


      write(35,101)month,nyear,
     - ((predn(ngrp,nsppr),ngrp=1,ngroups(nsppr)),nsppr=1,nspprd),
     - ((preybioden(ngrp,nsppr),ngrp=1,ngroups(nsppr)),nsppr=1,nspprd),
     - ((tconskg(ngrp,nsppr),ngrp=1,ngroups(nsppr)),nsppr=1,nspprd),
     - ((tkillsp(nscn,nsppr),nscn=1,nspcon),nsppr=1,nspprd)

101   format(i2,',',i4,',',50(f7.1,','))


      nsppr=nspreddia
      ngrp=ngpreddia
      nscnd=nscdia(1)

      dens=predn(ngrp,nsppr)/predrange(ngrp,nsppr)

      if(nsppr.gt.0)then
  
         if(month.eq.12)then
           biodenyr=preybiodenyr(ngrp,nsppr)
           conskgyr=tconskgyr(ngrp,nsppr)
         else
           biodenyr=0
           conskgyr=0
         end if
         
        
         if(nscnd.gt.0)then
           if(month.eq.12)then
             x=pryngyr(nscnd,ngrp,nsppr)+prfemyr(nscnd,ngrp,nsppr)+
     -        prmalyr(nscnd,ngrp,nsppr)+proldfyr(nscnd,ngrp,nsppr)+
     -        proldmyr(nscnd,ngrp,nsppr)+1.e-6
             prx(1)=pryngyr(nscnd,ngrp,nsppr)/x
             prx(2)=prfemyr(nscnd,ngrp,nsppr)/x
             prx(3)=prmalyr(nscnd,ngrp,nsppr)/x
             prx(4)=proldfyr(nscnd,ngrp,nsppr)/x
             prx(5)=proldmyr(nscnd,ngrp,nsppr)/x
           end if
         end if
         

         write(90,100)month,nyear,
c pred pop vars (annual)
     -   dens,predn(ngrp,nsppr),r(ngrp,nsppr), lambda(ngrp,nsppr),
     -   predk(ngrp,nsppr),biodenyr,conskgyr,
c prey #/km2 of all prey
     -   (prden(nscn,ngrp,nsppr),nscn=1,nspcon),
c instantaneous kill rate of each prey (in #prey/#pred/year units)
     -   (prkill(nscn,ngrp,nsppr)*12.,nscn=1,nspcon),
c total prey killed (of all prey)
     -   (tkillyr(nscn,ngrp,nsppr),nscn=1,nspcon),
c total kg mass killed per predator per day
     -   (tmasskillprey(nscn,ngrp,nsppr),nscn=1,nspcon),
c total additive mortality of all prey
     -   (tadditvyr(nscn,ngrp,nsppr),nscn=1,nspcon),
c hunt area
     -   (huntarea(nscn,ngrp,nsppr),nscn=1,nspcon),

c distribution of kills among sex/age for diag. prey
     -   prx
c     -   pryngyr(nscnd,ngrp,nsppr)/x,
c     -   prfemyr(nscnd,ngrp,nsppr)/x,
c     -   prmalyr(nscnd,ngrp,nsppr)/x,
c     -   proldfyr(nscnd,ngrp,nsppr)/x,
c     -   proldmyr(nscnd,ngrp,nsppr)/x

        

c MBC2026 S57: (a) added the ',' after f6.0 -- biodenyr had no delimiter and
c merged with conskgyr into one CSV field; (b) 60->66 f7.2 slots so the 72
c value-columns fit ONE physical line (was overflowing onto a 2nd line every
c record). Field widths/values unchanged. See notes/71.
100     format(i2,',',i4,',',f5.3,',',f6.2,',',f5.3,',',f4.2,',',f6.2,',
     -  ',f6.0,',',66(f7.2,','))

      end if

      if(month.eq.12)then
        prkillyr=0
        tkillyr=0
        tcompyr=0
        tadditvyr=0
        tmasskillyr=0
        preybiodenyr=0
        tconskgyr=0
        pryngyr=0
        prfemyr=0
        prmalyr=0
        proldfyr=0
        proldmyr=0
      end if
 
      return
      end



