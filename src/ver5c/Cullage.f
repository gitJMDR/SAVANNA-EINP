      subroutine cullpopage(init)

c culling model

      include 'arraysiz.inc'
      include 'culldat.inc'
      include 'cullprm.inc'
      include 'stateh.inc'
      include 'cvars.inc'
      include 'popagev.inc'
      include 'runcon.inc'
      include 'filenam.inc'
      include 'pathname.inc'
      include 'runmult.inc'
      include 'statec.inc'
      include 'grdvar2.inc'
      include 'grdvar5.inc'
      include 'grdvar6.inc'
      include 'herdldg.inc'

      real culldat1(nsphx),culldat2(nsphx)
      real culldat(nsphx),cullmalep(nsphx)
      integer iflg(nsphx)
      integer nyrcull(nsphx)
      save nyrcull
c MBC2026 A-16 (notes/158, M-281): the cull-year flag, one per herd. It was a
c scalar set only in January or the herd's first cull month, so in other months
c a herd took the flag of the herd processed before it.
      integer icullyr(nsphx)
      save icullyr

      common/poponlyx/ipoponly,prcullarea(nsphx)


c initialization

      if(init.eq.1)then

c zero this array
        nyrcull=0
        icullyr=0

c management-action engine defaults (overridden by &cullprm if present)
        imgmt=0
        mgmtfile='mgmt_actions.prm'

        if(multitype.eq.0)then
          if(iomsg.eq.1)write(*,*)'Opening cull.prm'
          open(2,file=adjustl(parmpath//'cull.prm'))
        else
          if(multitype.eq.1)then
            if(iomsg.eq.1)write(*,*)'Opening cull.prm'
            open(2,file=adjustl(parmpath//'cull.prm'))
          elseif(multitype.eq.2)then
            if(iomsg.eq.1)write(*,*)'Opening ',cullfname
            open(2,file=adjustl(parmpath//cullfname))
          end if
        end if
        read(2,nml=cullprm)
        close(2)

c management-action engine: if enabled, hand off init and skip the legacy init
        if(imgmt.eq.1)then
          call mgmtaction(1)
          return
        end if


        do nscn=1,nspcon
          if(icull(nscn).eq.1)then
            if(monculllst(nscn).ne.moncullfrst(nscn))then
              write(*,*)'When using a cull data file, select'
     -          //'only one month for culling - see cull.prm'
            end if
          end if
        end do  

c read in target herd compositions
        open(2,file='cullcompos.prm')
        if(iomsg.eq.1)write(*,*)'Opening cullcompos.prm'
        open(2,file=adjustl(parmpath//'cullcompos.prm'))
        read(2,*)nsp
        iflg=0
        if(nsp.gt.0)then
          do nspp=1,nsp
            read(2,*)nscn,nages
            iflg(nscn)=1
            if(icullcompos(nscn).eq.0)then
              write(*,*)'a species/herd on cullcompos.prm has '
     -         //'icullcompos=0 on the cull.prm file'
              stop 1
            end if
            tot1=0.
            tot2=0.
            do n=1,nages
              read(2,*)idum,cullcompage(n,1,nscn),cullcompage(n,2,nscn)
              tot1=tot1+cullcompage(n,1,nscn)
              tot2=tot2+cullcompage(n,2,nscn)
            end do
c normalize to sum to 1.
            tot=tot1+tot2+1.e-6
            do n=1,nages
              cullcompage(n,1,nscn)=cullcompage(n,1,nscn)/tot
              cullcompage(n,2,nscn)=cullcompage(n,2,nscn)/tot
            end do
          end do
          close(2)
        end if
        do nspp=1,nsphx
          if(iflg(nspp).eq.0.and.icullcompos(nspp).eq.1)then
             write(*,*)'A herbv popul has icullcompos=1 on cull.prm'
             write(*,*)'but no data for cullcompos on cullcompos.prm'
             write(*,*)'species ',nspp
             stop 1
           end if
         end do
            


              

        if(icullperiods.gt.0)then
          open(2,file=adjustl(parmpath//'multcull.prm'))
          read(2,*)ncullperiods
          cullstartyr=100000
          cullendyr=0
          do n=1,ncullperiods
            read(2,*)periodstrt(n),periodend(n)
            cullstartyr=min0(cullstartyr,periodstrt(n))
            cullendyr=max0(cullendyr,periodend(n))
          end do
          read(2,*)nsppc
          do nsc=1,nsppc
            read(2,*)nscn
            do n=1,ncullperiods
              read(2,*)culltrig(nscn,n),
     -         cullresult(nscn,n),tarmalep(nscn,n),hefrrepl(nscn,n),
     -         bullrepl(nscn,n)
            end do
          end do
          close(2)
        end if


        ix=0
        do nscn=1,nspcon
          if(icull(nscn).eq.1)then
            icullfile=1
            if(cullrule(nscn).eq.3)then
c MBC2026 A-16 (notes/158, S88-5): a real stop (was a message, then the run
c went on)
              write(*,'(a,i0,a)')' ERROR: cull.prm: herd ',nscn,
     -          ' has icull = 1 (cull data file) with cullrule = 3.'
              write(*,*)' Cull rule 3 cannot be used with a cull data',
     -          ' file (and is not supported at all; use 1, 2 or 4-7).'
              stop 1
            end if
          end if

          if(icull(nscn).eq.1.and.(ipredmodl.eq.1.or.ipredmodl.eq.3).
     -       and.ix.eq.0)then
            write(*,*)'Warning - culling fixed numbers with a cull '
            write(*,*)'data file while simulating predators can be'
            write(*,*)'problematic '
            ix=1
          end if

        end do


c culling rates by age/sex class
        icall=0
        do nscn=1,nspcon
          if(icull(nscn).eq.2.and.cullrule(nscn).ge.5)icall=1
        end do
        if(icall.eq.1)then
          if(iomsg.eq.1)write(*,*)'Opening cullage.prm'
          open(2,file=adjustl(parmpath//'cullage.prm'))
          read(2,*)nsp
          do nspp=1,nsp
            read(2,*)nscn,nages
            read(2,*)cullstd(nscn)
            read(2,*)((cullratemult(i,j,nscn),i=1,2),j=1,2)
            do n=1,nages
               read(2,*)idum,prcullage(n,1,nscn),prcullage(n,2,nscn)
            end do
          end do
          close(2)
        end if

c the cull data file
        if(icullfile.eq.1)then
          open(37,file=adjustl(parmpath//cullfile))
          if(iomsg.eq.1)write(*,*)'Opening ',cullfile
          read(37,*)npopcull
          read(37,*)(ipopcull(i),i=1,npopcull)
          read(37,*)icullrate
          read(37,*)(cullfloor(i),i=1,npopcull)
          read(37,*)(cullmult(i),i=1,npopcull)
          
          read(37,*)nyr
          if(nyr.gt.nyear)Then
            write(*,*)'First year on cullfile > starting year '
            write(*,*)'cullfile',nyr,'start year',nyear
            stop 1
          end if

          if(nyr.eq.nyear)then
            backspace(37)
          end if

c skip ahead on cull data file if simul start yr > first year on cull file
          if(nyr.lt.nyear)then
311         read(37,*)nyr
            if(nyr.eq.nyear)then
              backspace(37)
              go to 310
            else
              go to 311
            end if
          end if
310       continue

c read first year data if starting on month>1, since only reads on month 1 below
          if(month.gt.1)then
            read(37,*)ny,(culldat(nscn),nscn=1,nspcon),
     -                   (cullmalep(nscn),nscn=1,nspcon)
          end if
        end if

        holdpop=0
        holdpopt=0

        return
      end if

c end initialization

c management-action engine: if enabled, hand off the monthly step
      if(imgmt.eq.1)then
        call mgmtaction(0)
        return
      end if

c read data for all species

      if(icullfile.eq.1.and.month.eq.1)then
        read(37,*,end=300,err=300)ny,(culldat1(n),n=1,npopcull),
     -   (culldat2(n),n=1,npopcull)

        go to 301

300     write(*,*)'       Rewinding cull data file '
        rewind(37)
        nrewind=nrewind+1
        if(nrewind.gt.10)then
          write(*,*)'Cull data file - '
          write(*,*)'Rewinds >10, something wrong with the file '
     -     //'such as not enough herds per line or not enough lines'
          write(*,*)'year ',nyear
          stop 1
        end if
        read(37,*)
        read(37,*)
        read(37,*)
        read(37,*)
        read(37,*,end=300,err=300)ny,(culldat1(n),n=1,npopcull),
     -   (culldat2(n),n=1,npopcull)
301     continue

        culldat=0.
        cullmalep=0.
        do n=1,npopcull
          nscn=ipopcull(n)
          culldat(nscn)=culldat1(n)
          cullmalep(nscn)=culldat2(n)
        end do


      end if

c find what culling period we are in - for rule-based
      if(icullperiods.gt.0)then
        nperiod=0
        do n=1,ncullperiods
          if(nyear.ge.periodstrt(n).and.nyear.le.periodend(n))
     -    nperiod=n

        end do
        if(nperiod.eq.0)then
          write(*,*)'Warning - cull period not defined, setting to 1'
          nperiod=1
        end if
      else
        nperiod=1
      end if

c zero cull amount (array)
      cullage=0
      cullt=0

      do 1 nscn=1,nspcon

        ididcull=0

        if(nyear.lt.cullstartyr(nscn).or.nyear.gt.cullendyr(nscn))
     -   go to 1
        if(moncullfrst(nscn).le.monculllst(nscn))then
          if(month.lt.moncullfrst(nscn).or.
     -    month.gt.monculllst(nscn))then
            go to 1
          end if
        else
          if(month.gt.monculllst(nscn).and.
     -     month.lt.moncullfrst(nscn))go to 1
        end if

c youngest cull age index depends on culling of young
        if(icullyng(nscn).eq.0)iyng=2
        if(icullyng(nscn).eq.1)iyng=1

c total males and females
        tmale=0
        tfemal=0
        do nage=iyng,nagemx(nscn)
          tfemal=tfemal+popage(nage,1,nscn)
          tmale=tmale+popage(nage,2,nscn)
        end do
        totavl=tmale+tfemal

c option 1 - use a cull data file
        if(icull(nscn).eq.1.and.culldat(nscn).gt.0..and.
     -  ipopfix(nscn).eq.0)then

c cull flag
          ididcull=1

c cull rate option
          if(icullrate.eq.2)then
             culldat(nscn)=culldat(nscn)*hpopt(nscn)
          end if

c keep population above a specified floor
          postpop=hpopt(nscn)-culldat(nscn)
          if(postpop.lt.cullfloor(nscn))then
            culldat(nscn)=hpopt(nscn)-cullfloor(nscn)
            culldat(nscn)=amax1(0.,culldat(nscn))
          end if

c apply scalar
          culldat(nscn)=culldat(nscn)*cullmult(nscn)


c cull a specified sex ratio
          if(cullmalep(nscn).ge.0.)then
c cull males -
            cullmale=culldat(nscn)*cullmalep(nscn)
            do nage=iyng,nagemx(nscn)
              if(tmale.gt.0.)then
                cullage(nage,2,nscn)=cullmale*popage(nage,2,nscn)/tmale
                cullage(nage,2,nscn)=amin1(cullage(nage,2,nscn),
     -           popage(nage,2,nscn))

               else
                cullage(nage,2,nscn)=0
              end if
            end do
c cull females
            cullfemal=culldat(nscn)*(1.-cullmalep(nscn))
            do nage=iyng,nagemx(nscn)
              if(tfemal.gt.0.)then
                cullage(nage,1,nscn)=
     -           cullfemal*popage(nage,1,nscn)/tfemal
                 cullage(nage,1,nscn)=amin1(cullage(nage,1,nscn),
     -           popage(nage,1,nscn))

              else
                cullage(nage,1,nscn)=0
              end if

            end do

          end if

c cull in proportion to abundance
          if(cullmalep(nscn).lt.0.)then
            do nsex=1,2
              do nage=1,nagemx(nscn)
                pr=popage(nage,nsex,nscn)/(totavl+1.e-6)
                cullage(nage,nsex,nscn)=culldat(nscn)*pr
                cullage(nage,nsex,nscn)=amin1(cullage(nage,nsex,nscn),
     -            popage(nage,nsex,nscn))
              end do
            end do
          end if


        end if


c option 2 - rule-based culls
        if(icull(nscn).eq.2)then

c determine if it is a new year and update number years since last cull
c allows for culling every cullinterv years
          if(month.eq.1.or.month.eq.moncullfrst(nscn))then
            nyrcull(nscn)=nyrcull(nscn)+1
            if(nyrcull(nscn).eq.cullinterv(nscn))then
              icullyr(nscn)=1
              nyrcull(nscn)=0
            else
              icullyr(nscn)=0
            end if
          end if


          if(icullyr(nscn).eq.0)go to 1

c cull to a size (cullresult), when population reaches a size (culltrig)

          if(cullrule(nscn).eq.1.or.cullrule(nscn).eq.4)then
            if(totavl.gt.culltrig(nscn,nperiod))then
              ididcull=1

c cull to an overall sex comp specified by tarmalep, not by ages
              if(icullcompos(nscn).eq.0)then
c cull males -
                excmale=tmale-
     -           tarmalep(nscn,nperiod)*cullresult(nscn,nperiod)
                excmale=amax1(0.,excmale)
                tmale=amax1(tmale,.01)
                do nage=iyng,nagemx(nscn)
                  cullage(nage,2,nscn)=excmale*popage(nage,2,nscn)/tmale
                end do
c cull females
                excfemal=tfemal-
     -           (1.-tarmalep(nscn,nperiod))*cullresult(nscn,nperiod)
                excfemal=amax1(0.,excfemal)
                tfemal=amax1(tfemal,.01)
                do nage=iyng,nagemx(nscn)
                  cullage(nage,1,nscn)=
     -              excfemal*popage(nage,1,nscn)/tfemal
                end do

c cull to specified age/sex comp
              elseif(icullcompos(nscn).eq.1)then
                do nage=iyng,nagemx(nscn)
                  excmale=popage(nage,2,nscn)-
     -              cullcompage(nage,2,nscn)*cullresult(nscn,nperiod)
                  excmale=amax1(0.,excmale)
                  cullage(nage,2,nscn)=excmale
                  excfemal=popage(nage,1,nscn)-
     -              cullcompage(nage,1,nscn)*cullresult(nscn,nperiod)
                  excfemal=amax1(0.,excfemal)
                  cullage(nage,1,nscn)=excfemal
                end do
              end if
 
c cull to achieve desired male/female ratio, even if total herd size is
c below the trigger for culling
              if(cullrule(nscn).eq.4)then
                ididcull=1
                 propermalenum=tfemal*
     -           tarmalep(nscn,nperiod)/(1.-tarmalep(nscn,nperiod))
                excmale=tmale-propermalenum
                excmale=amax1(0.,excmale)
                do nage=iyng,nagemx(nscn)
                  cullage(nage,2,nscn)=
     -             excmale*popage(nage,2,nscn)/tmale
                end do
              end if

            end if
          end if



c cull to a size (cullresult), when population reaches a size (culltrig)
c    take off sex/age classes in proportion to abundance
          if(icull(nscn).eq.2.and.cullrule(nscn).eq.2)then
            if(hpopt(nscn).gt.culltrig(nscn,nperiod))then
              ididcull=1
              cullx=totavl-cullresult(nscn,nperiod)
              cullx=amax1(0.,cullx)
              cullx=amin1(totavl,cullx)
              do nage=iyng,nagemx(nscn)
                do nsex=1,2
                  pr=popage(nage,nsex,nscn)/totavl
                  cullage(nage,nsex,nscn) = cullx*pr
                end do
              end do
            end if
          end if

c rule 3 - cull all immatures, except enough to replace mature females
c specify a 'heifer replacement rate' and a 'bull replacement rate'
          if(cullrule(nscn).eq.3)then
c Cull rule 3 was left half-implemented and mis-indexed in the original source
c (excess females written to the male slot; herd index used as an age index;
c no loop over young classes).  Unused at EINP and superseded by the
c management-action engine.  Disabled to prevent silent misuse - see
c notes/08_culling_redesign.md and notes/10_phase3b_engine_plan.md.
            write(*,*)'ERROR: cull rule 3 is not supported.'
            write(*,*)'  animal population ',nscn
            write(*,*)'  use the management-action engine, or rule 1/2/4-7.'
            stop 1
          end if

c rule 5 and 6 and 7 - cull at a rate, using specified
c   proportional distribution among sex/age
          if(cullrule(nscn).ge.5.and.hpopt(nscn).
     -     gt.cullfloor(nscn))then

            ididcull=1

c basic rate - all available for culling
            if(cullrule(nscn).eq.5)then
              cullprop=1.
            end if

c fraction available to cull is computed here
            if(cullrule(nscn).ge.6)then
              availcull=0.
              do narea=1,nareat
                if(nstp(1,narea).gt.0.and.force(nscn,narea).gt.0)then
                  if(cullarea(narea).eq.idcullarea(nscn).
     -             or.idcullarea(nscn).eq.0)then
                    availcull=availcull+hpop(nscn,narea)
                  end if
                end if
              end do
              cullprop=availcull/hpopt(nscn)
            end if

c fraction in the culling area is coming from outside data source 
c (prcullarea is coming from poponly in a poponly run)
            if(ipoponly.eq.1)then
              cullprop=prcullarea(nscn)
            end if

c multiplier as a function of population size
            cmult=alint(hpopt(nscn),cullratemult(1,1,nscn),2)


c total number for species
            if(cullrule(nscn).eq.7)then
              if(icullspp(nscn).eq.1)then
                popsp=hpopt(nscn)
                do nscn2=1,nspcon
                  if(nscn2.ne.nscn)then
                    if(nspphrd(nscn).eq.nspphrd(nscn2))
     -                popsp=popsp+hpopt(nscn2)
                  end if
                end do
              else
                popsp=hpopt(nscn)
              end if
            end if

   
c find total culled and total pop to distribute randomness proportionally
            ct=0
            pt=0
            holdpopt(nscn)=0

            do nsex=1,2
              do nage=1,nagemx(nscn)

c cull all at the specified rate
                if(cullrule(nscn).eq.5)then
                  cullage(nage,nsex,nscn)=prcullage(nage,nsex,nscn)*
     -             popage(nage,nsex,nscn)*cmult

c cull those in culling area at the specified rate                
                elseif(cullrule(nscn).eq.6)then
                  cullage(nage,nsex,nscn)=prcullage(nage,nsex,nscn)*
     -             popage(nage,nsex,nscn)*cmult*cullprop

c cull those in culling area at the rate if < culltrig, or cull all in cull area if >culltrig
                elseif(cullrule(nscn).eq.7)then
                  if(popsp.le.culltrig(nscn,nperiod))then
                    cullage(nage,nsex,nscn)=prcullage(nage,nsex,nscn)*
     -               popage(nage,nsex,nscn)*cmult*cullprop
                  else
                    cullage(nage,nsex,nscn)=popage(nage,nsex,nscn)*cmult
     -              *cullprop
                  end if

                end if

                cullage(nage,nsex,nscn)=amin1(cullage(nage,nsex,nscn),
     -           popage(nage,nsex,nscn))


c option to hold remaining fraction in captivity for later release
                if(ihold(nscn).eq.1.and.cullrule(nscn).ge.6)then
                  if(cullrule(nscn).eq.6)then
                   hold=(1.-prcullage(nage,nsex,nscn))*
     -              popage(nage,nsex,nscn)*cmult*cullprop
                  elseif(cullrule(nscn).eq.7)then
                    if(hpopt(nscn).le.culltrig(nscn,nperiod))then
                      hold=(1.-prcullage(nage,nsex,nscn))*
     -                 popage(nage,nsex,nscn)*cmult*cullprop
       

                    else
                      hold=0
                    end if
                  end if
                  popage(nage,nsex,nscn)=popage(nage,nsex,nscn)-hold
c MBC2026 A-8L (notes/143): herd ledger, output only (held in captivity)
                  hl_mvout(nscn)=hl_mvout(nscn)+hold
                  holdpop(nage,nsex,nscn)=holdpop(nage,nsex,nscn)+hold
                  holdpopt(nscn)=holdpopt(nscn)+holdpop(nage,nsex,nscn)
                end if

                ct=ct+cullage(nage,nsex,nscn)
                pt=pt+popage(nage,nsex,nscn)
              end do
            end do

c apply randomness to the cull
            if(cullstd(nscn).gt.0.)then  
              pc=ct/(cullprop*pt) +1.e-6
              xrand=xnorm(pc,cullstd(nscn),0)/pc
              xrand=amax1(0.,xrand)
              do nsex=1,2
                do nage=1,nagemx(nscn)
                  cullage(nage,nsex,nscn)=cullage(nage,nsex,nscn)*xrand
                end do
              end do
            end if

          end if


        end if
c end of block that implements culling rules


c take off the animals and add to accumulators
        if(month.eq.moncullfrst(nscn))then
          do iage=1,6
            cullt(nscn,iage)=0
          end do
        end if

        if(ididcull.eq.1)then
          do nage=iyng,nagemx(nscn)
            do nsex=1,2
              if(idemostoc(nscn).eq.1)then
                ncull=int(cullage(nage,nsex,nscn))
                xcull=float(ncull)
                rem=cullage(nage,nsex,nscn)-xcull
                cullage(nage,nsex,nscn)=xcull
                x=rand(0)
                if(x.le.rem)cullage(nage,nsex,nscn)=
     -           cullage(nage,nsex,nscn)+1
              end if
              popage(nage,nsex,nscn)=popage(nage,nsex,nscn)-
     -          cullage(nage,nsex,nscn)
c MBC2026 A-8L (notes/143): herd ledger, output only
              hl_rem(nscn)=hl_rem(nscn)+cullage(nage,nsex,nscn)

              if(nage.ge.3)then
                if(nsex.eq.1)iage=4
                if(nsex.eq.2)iage=5
              elseif(nage.eq.2)then
                if(nsex.eq.1)iage=2
                if(nsex.eq.2)iage=3
              elseif(nage.eq.1)then
                iage=1
              end if

              cullt(nscn,iage)=cullt(nscn,iage)+
     -         cullage(nage,nsex,nscn)
              cullt(nscn,6)=cullt(nscn,6)+cullage(nage,nsex,nscn)


            end do


          end do

        end if

1     continue

c release held animals
      do nscn=1,nspcon
        if(ihold(nscn).eq.1.and.month.eq.monrelease(nscn))then
          do nage=iyng,nagemx(nscn)
            do nsex=1,2
              popage(nage,nsex,nscn)=popage(nage,nsex,nscn)+
     -         holdpop(nage,nsex,nscn)
c MBC2026 A-8L (notes/143): herd ledger, output only (released from captivity)
              hl_mvin(nscn)=hl_mvin(nscn)+holdpop(nage,nsex,nscn)
              holdpop(nage,nsex,nscn)=0
            end do
          end do
          holdpopt(nscn)=0
        end if

      end do

      return
      end
