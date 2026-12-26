      subroutine enbudgt(init,nscn_in,narea)

c animal energy budgets and body weight calculations
c this is called for each grid cell (narea)

c energy balance calculated on a per-animal basis to yield MJ/animal
c and weight change in kg/animal

      include 'arraysiz.inc'
      include 'ENBWK.INC'
      include 'statec.inc'
      include 'cvars.inc'
      include 'cndprm.inc'
      include 'cdiscnt.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar5.inc'
      include 'runcon.inc'
      include 'templit.inc'
      include 'snowdep.inc'
      include 'snwprm.inc'
      include 'pathname.inc'
      include 'hayuse.inc'
      integer nspherd(nsphx)
      character*4 endmark
c F-69 scratch (R-494): growth cost form 2 (igrwthop=2). regrw = net energy
c retained in growth by age/sex class, MJ/animal/d (NOT per kg of body mass);
c mogrw = 1 in the months of growth. Used in this routine only.
      common/f69grw/regrw(5,nsphx),mogrw(12,nsphx)

c gross energy content of plant tissues (MJ/kg) (18.5 from McDonald et al. 1988)
      parameter (plantge=18.5)
c
      if(init.eq.1)then
          if(iomsg.eq.1)write(*,*)'Opening enbudgt.prm'
          open(2,file=adjustl(parmpath//'enbudgt.prm'))
          read(2,*)nsppc
          irqfl=0
          nherdt=0
c zero this array
          pergest=0
          lactmo=0

c read parameters for each species, using approp herd/consumer index
          do 1 nsp=1,nsppc

            nherdt=nherdt+1
            read(2,*)nherd
            read(2,*)(nspherd(nh),nh=1,nherd)
c init the first herd/consumer that is this species while reading
c init added herds below
            nscn=nspherd(1)
            if(nscn.gt.nsphx)then
              write(*,*)'Max # anim spp exceeded on enbudgt.prm',
     -        'species/herd ',nsp,nherd
              stop 1
            end if
c
c option to 1-use simple energy balance model
c           2-use detailed energy balance model
            read(2,*)irqop(nscn)
            if(irqop(nscn).eq.2)irqfl=1

c option to 1-gestation costs added
c           0-not added
            read(2,*)igestop(nscn)

c option to 1-lactation costs added - use specified milk yields
c           2-lactation costs added - use values from population model
c                     0-no added lactation costs
            read(2,*)imlkop(nscn)

c option to 1-body growth costs of young animals added
c F-69 scratch (R-494): 2-net energy of growth given for each age/sex class;
c           the growth line then holds 7 numbers. 0 and 1 are read as before.
            read(2,*)igrwthop(nscn)
c
c option to 1-travel costs based on specified travel distances,
c           2-travel costs based on distance to water
c           3-travel costs based on time traveling 
c           0-no added travel costs
            read(2,*)itrvop(nscn)
c 
c option to 1-add cost of travel in snow (only if itrvop=1)
c           0-no snow travel costs added
            read(2,*)isnwop(nscn)

c option to 1-add cost of thermoregulation
            read(2,*)ithermop(nscn)
c 
c ratios of min and max body weights to mean body wt.
            read(2,*)bwtmn(nscn),bwtmx(nscn)

c body wts by age/sex class
            read(2,*)(bodsiz(nscn,iage),iage=1,5)
c initial condition indices
            read(2,*)cond(nscn)
c max and min wt chg rates
            read(2,*)wtlrmx(nscn),wtgrmx(nscn)

c metabolizabilty of digestible forage
            read(2,*)emetab(nscn)

c energy requirements/d (MJ/kg body wt/d)
c first read if units are NE, ME, DE
            read(2,*)ienrequnit(nscn)
            read(2,*)enusemn(nscn),enusemx(nscn)
            read(2,*)((enuseinrat(i,j,nscn),i=1,2),j=1,3)
c
c read in simple energy requirement components
c
c  read in first and last months of gestation
            read(2,*)mgestf,mgestl
c  compute percent of gestation interval by month
            m=mgestf-1
            if(mgestl.lt.mgestf)then
              ngestm=mgestl+(12.-mgestf+1)
            else
              ngestm=mgestl-mgestf+1
            end if
            if(ngestm.gt.0)then
              do i=1,ngestm
                m=m+1
                if(m.eq.13)m=1
                pergest(m,nscn)=(float(i)-.5)/float(ngestm)*100.
              end do
            end if
c gestation energy cost multiplier (if igestop=2)
            read(2,*)(gestcost(m,nscn),m=1,12)
c pregn. rate
            read(2,*)pregnrt(nscn)

c milk (lactation) energy -  MJ/animal/d  by month (if imlkop=1)
            read(2,*)(emilk(m,nscn),m=1,12)
c laction cost fraction
            read(2,*)lactcost(nscn)
c first and last month of lactation
            read(2,*)mlactf,mlactl
c create array of lactation months
            do m=1,12
              lactmo(m,nscn)=0
            end do
            if(mlactl.ge.mlactf.and.mlactl.gt.0)then
              do m=mlactf,mlactl
                lactmo(m,nscn)=1
              end do
            end if

c read young animal body growth costs, as fraction of maintenance
c F-69 scratch (R-494): with igrwthop=2 the line holds five values of net
c energy retained (MJ/animal/d: calf, yearling female, yearling male, cow,
c bull) and the first and last month of growth. Zeroed first, and checked,
c so that a line in the old form stops the run instead of being misread.
            do i=1,5
              regrw(i,nscn)=0.
            end do
            do m=1,12
              mogrw(m,nscn)=0
            end do
            if(igrwthop(nscn).eq.2)then
              mgrwf=0
              mgrwl=0
              read(2,*)(regrw(i,nscn),i=1,5),mgrwf,mgrwl
              if(mgrwf.lt.1.or.mgrwl.gt.12.or.mgrwl.lt.mgrwf)then
                write(*,*)'enbudgt.prm: igrwthop=2 needs 5 values and',
     -          ' first,last month of growth; herd ',nscn,mgrwf,mgrwl
                stop 1
              end if
              do m=mgrwf,mgrwl
                mogrw(m,nscn)=1
              end do
            else
            read(2,*)grwthcost(1,nscn),grwthcost(2,nscn)
            end if

c thermoreg costs
            read(2,*)crittemp(1,nscn),crittemp(2,nscn)
            read(2,*)thermcond(1,nscn),thermcond(2,nscn)
            read(2,*)thermregf(nscn)
            read(2,*)frbed(nscn)
 
c travel costs J/kg/m, and units (1-DE,2-ME,3-NE)
            read(2,*)trvcsh(nscn),trvcsv(nscn)
            read(2,*)ientrvunit(nscn)

c  distance traveled by month (km/d) and percent slope
            read(2,*)(dstrvm(m,nscn),m=1,12)
            read(2,*)perslp(nscn)
c  actual distance traveled vs. distance to water
            read(2,*)((tvdswt(i,j,nscn),i=1,2),j=1,2)

c  time spent traveling and feeding
            read(2,*)(trvhour(m,nscn),m=1,12)
            read(2,*)(eathour(m,nscn),m=1,12)
c  walking rate while traveling and feeding
            read(2,*)walkrtmv(nscn),walkrtfd(nscn)

c  brisket height
            read(2,*)briskh(nscn)
c fraction travel in untracked and broken snow,no snow (or plowed)
            read(2,*)snwtrvu(nscn),snwtrvb(nscn),snwtrvn(nscn)



c for each species fill in other remaining herds
            if(nherd.gt.1)then
              do nh=2,nherd
                nherdt=nherdt+1
                nscn2=nspherd(nh)
                irqop(nscn2)=irqop(nscn)
                igestop(nscn2)=igestop(nscn)
                igrwthop(nscn2)=igrwthop(nscn)
                imlkop(nscn2)=imlkop(nscn)
                itrvop(nscn2)=itrvop(nscn)
                isnwop(nscn2)=isnwop(nscn)
                ithermop(nscn2)=ithermop(nscn)
                bwtmn(nscn2)=bwtmn(nscn)
                bwtmx(nscn2)=bwtmx(nscn)
                pregnrt(nscn2)=pregnrt(nscn)
                lactcost(nscn2)=lactcost(nscn)
                grwthcost(1,nscn2)=grwthcost(1,nscn)
                grwthcost(2,nscn2)=grwthcost(2,nscn)
                ienrequnit(nscn2)=ienrequnit(nscn)
                ientrvunit(nscn2)=ientrvunit(nscn)
                do iage=1,5
c F-69 scratch (R-494)
                  regrw(iage,nscn2)=regrw(iage,nscn)
                  bodsiz(nscn2,iage)=bodsiz(nscn,iage)
                  pagsx(nscn2,iage)=pagsx(nscn,iage)
                end do
                cond(nscn2)=cond(nscn)
                wtlrmx(nscn2)=wtlrmx(nscn)
                wtgrmx(nscn2)=wtgrmx(nscn)
                emetab(nscn2)=emetab(nscn)
                trvcsh(nscn2)=trvcsh(nscn)
                trvcsv(nscn2)=trvcsv(nscn)
                walkrtfd(nscn2)=walkrtfd(nscn)
                walkrtmv(nscn2)=walkrtmv(nscn)
                briskh(nscn2)=briskh(nscn)
                snwtrvu(nscn2)=snwtrvu(nscn)
                snwtrvb(nscn2)=snwtrvb(nscn)
                snwtrvn(nscn2)=snwtrvn(nscn)
                perslp(nscn2)=perslp(nscn)
                enusemn(nscn2)=enusemn(nscn)
                enusemx(nscn2)=enusemx(nscn)
                do i=1,2
                  crittemp(i,nscn2)=crittemp(i,nscn)
                  thermcond(i,nscn2)=thermcond(i,nscn)
                end do
                thermregf(nscn2)=thermregf(nscn)
                frbed(nscn2)=frbed(nscn)

                do m=1,12
                  emilk(m,nscn2)=emilk(m,nscn)
                  dstrvm(m,nscn2)=dstrvm(m,nscn)
                  lactmo(m,nscn2)=lactmo(m,nscn)
c F-69 scratch (R-494)
                  mogrw(m,nscn2)=mogrw(m,nscn)
                  gestcost(m,nscn2)=gestcost(m,nscn)
                  pergest(m,nscn2)=pergest(m,nscn)
                  eathour(m,nscn2)=eathour(m,nscn)
                  trvhour(m,nscn2)=trvhour(m,nscn)
                end do
                do i=1,2
                  do j=1,2
                    tvdswt(i,j,nscn2)=tvdswt(i,j,nscn)
                  end do
                  do j=1,3
                    enuseinrat(i,j,nscn2)=enuseinrat(i,j,nscn)
                  end do
                end do
              end do   
            end if

1         continue

          read(2,221)endmark
221       format(a4)
          if(endmark.ne.'-999')then
            write(*,*)'Wrong end of file for enbudgt.prm - Press enter '
            write(*,*)'There must be a -999 in cols 1-4 of last line'
            write(*,*)'Press Enter'
            read(*,*)
            stop 1
          end if
          close(2)
          if(nherdt.ne.nspcon)then
            write(*,*)nherdt, '=total # herds on enbudgt.prm ne nspcon'
     -       ,' on simcon.prm'
            stop 1
          end if

c
c compute expected mean body weight based on
c age/sex class distribution
        do nscn=1,nspcon
          bwtexp(nscn)=0.
          do iage=1,5
            bwtexp(nscn)=bwtexp(nscn) +
     -      pagsx(nscn,iage)*bodsiz(nscn,iage)
          end do
c calculate body wt based on condition index
          bwmn=bwtexp(nscn)*bwtmn(nscn)
          bwmx=bwtexp(nscn)*bwtmx(nscn)
          cwtkg(nscn)=bwmn+ cond(nscn)*(bwmx-bwmn)
        end do  

c detailed energy requirements - call the model to initialize it
c if any species were flagged
        if(irqfl.eq.1)then
          call enreqr(1,nscn,iage,mo,bw,temper,
     -    snwdep,snwdn,rqeng)
        end if
 

c option to simulate supplemental feeding by instantateous increase in wt.
        if(iomsg.eq.1)write(*,*)'Opening hay.prm'
        open(2,file=adjustl(parmpath//'hay.prm'))
        read(2,*)(hayfl(n),n=1,nspcon)
        read(2,*)ns
        if(ns.gt.0)then
          do n=1,ns
            read(2,*)nscx
            read(2,*)(haymon(nscx,m),m=1,12)
            read(2,*)hay(nscx)
          end do   
        end if
        close(2)

        return
      end if

c end initialization section
       
c BEGIN
 
      nscn=nscn_in

c convert g intake total animals/cell/dtmn to
c g/animal/dtmn = g/#animals
      tcons(nscn)=tcons(nscn)/hpop(nscn,narea)
      tconsn(nscn)=tconsn(nscn)/hpop(nscn,narea)
      tconsd(nscn)=tconsd(nscn)/hpop(nscn,narea)

c long-term accumulators (reset in consrep)
c accumulate a sum of intake rate (g per animal per day)
c to be weighted over prop. of population in this area (grid cell)
      if(hpopt(nscn).gt.0.)then
        prpop=hpop(nscn,narea)/hpopt(nscn)
      else
        prpop=0
      end if
      tintk(1,nscn)=tintk(1,nscn)+prpop
c to convert from total kg/animal/dtmn to kg/animal/d
      prdt=prpop/dtmn
      tintk(2,nscn)=tintk(2,nscn)+tcons(nscn)*prdt
      tintk(3,nscn)=tintk(3,nscn)+tconsn(nscn)*prdt
      tintk(4,nscn)=tintk(4,nscn)+tconsd(nscn)*prdt
 
c current diet digestibility at this cell =digestible g/total g

      digest(nscn)=tconsd(nscn)/(tcons(nscn)+1.e-6)
 
c total forage metabolic energy (ME)  MJ/dtmn =
c g forage/dtmn * kg/g * digestibility * GE content(MJ/kg) * metabolizability(MJ/MJ)

      fme=tcons(nscn) * 1.e-3 * digest(nscn) * plantge * emetab(nscn)

c MJ/d (ME) - used below

      fme=fme/dtmn

c mean temperature
c      temper=meantemp(narea)

c begin simple energy balance submodel
      if(irqop(nscn).eq.1)then



c ratio of NE/ME for maintenance and lactation or weight gain/loss
c NE is metabolizable energy minus the heat increment of food
c as in Coppock et al 86
        rnemem=.35*emetab(nscn)*digest(nscn)+.503
        rnemel=.35*emetab(nscn)*digest(nscn)+.420

c convert maintenance and max energy use to ME if necessary
c convert to ME from NE if enusemn inputted as NE
        if(ienrequnit(nscn).eq.1)then
           enusemn_me=enusemn(nscn)/rnemem
           enusemx_me=enusemx(nscn)/rnemem
c convert to ME from DE if enusemn inputted as DE
        elseif(ienrequnit(nscn).eq.3)then
           enusemn_me=enusemn(nscn)*emetab(nscn)
           enusemx_me=enusemx(nscn)*emetab(nscn)
c no conversion needed
        else
           enusemn_me=enusemn(nscn)
           enusemx_me=enusemx(nscn)
        end if

c effect of condition 
        effc = alint(cond(nscn),enuseinrat(1,1,nscn),3)

c effect of feeding
        relintk=fme/(enusemx_me*cwtkg(nscn))
        effi=amin1(1.,relintk)


c the basic costs (or all of them if not adding travel, gestation, lactation)
c ME requirements in MJ/d = kg * MJ/kg/d  as a function of energy intake
        rqenm=enusemn_me*cwtkg(nscn)+ 
     -     effi*(enusemx_me-enusemn_me)*cwtkg(nscn)
c D-1 (print only): rqenm as first formed, before added costs (ENBWK.INC)
        rqm0wk=rqenm
 

c travel cost

c travel distance specified by month
        if(itrvop(nscn).eq.1)then
          dish=dstrvm(month,nscn)
          disv=dish*perslp(nscn)/100.
          disw=0.
          disf=0.

c travel distance based on distance to water
        else if(itrvop(nscn).eq.2)then
c   minimum straight-line distance to water
c   encoded as *100 in integer array
          disw=float(dstrvw(nscn,narea))/100.
c   actual travel distance a function of minimum distance to water
          dish=alint(disw,tvdswt(1,1,nscn),2)
c   half of travel is uphill
          disv=dish*float(slope(narea))/100. /2.
          disf=0.


c based on time - Hobbs approach - km = m/min * hours * 60min/hr * km/1000m
c  feeding
        else if(itrvop(nscn).eq.3)then
          disf=walkrtfd(nscn)*eathour(month,nscn)*.06
c  moving
          dish=walkrtmv(nscn)*trvhour(month,nscn)*.06
          disv=0.
          disw=0.

        else
          dish=0
          disv=0
          disw=0
          disf=0
        end if


c ME travel cost MJ/d = km/d *  kg * J/kg/m * 1e3m/km * 1e-6MJ/J
        if(itrvop(nscn).gt.0)then

          if(itrvop(nscn).eq.1.or.itrvop(nscn).eq.2)then
c  horizontal component
            etrvh=dish*cwtkg(nscn)*trvcsh(nscn)*.001
c  vertical component
            etrvv=disv*cwtkg(nscn)*trvcsv(nscn)*.001
            etrvf=0.


          elseif(itrvop(nscn).eq.3)then
c (Parker et al 1984 JWM 48:478 Fig 2b) 2.97kcal/km/kg*W^-0.34 
c MJ/km/kg = 1MJ/238kcal = .012
            trvmlt=.012/(cwtkg(nscn)**.34)
c multiply by kg to get MJ/km
            trvmlt=trvmlt*cwtkg(nscn)
c multiply by km to gt MJ
            etrvf=trvmlt*disf 
            etrvh=trvmlt*dish 
            etrvv=0.
          end if


c  convert to ME if necessary
c  convert to ME from NE if inputted as NE
          if(ienrequnit(nscn).eq.1)then
            etrvh=etrvh/rnemem
c MBC2026 S49: was etrvh/rnemem (overwrote etrvv's vertical cost with etrvh);
c etrvv must self-convert, like etrvh (:446) and etrvf (:452). Byte-identical in
c the deck (ienrequnit=2=ME, so neither branch fires). notes/55.
            etrvv=etrvv/rnemem
c  convert to ME from DE if inputted as DE
          elseif(ienrequnit(nscn).eq.3)then
            etrvh=etrvh*emetab(nscn)
            etrvv=etrvv*emetab(nscn)
            etrvf=etrvf*emetab(nscn)
          end if


          if(isnwop(nscn).eq.1)then
c  added cost of travel in snow, as in Parker et al. 1984
c  assumed units are ME
c  (who would measure travel energy costs on a fasting animal?)
c  eqn. only based on data of rsd<100

c break into fraction time spent traveling 1-unbroken snow, 2- broken path, 3- snow free or plowed

c unbroken snow
            snwdepu=float(snwdp(narea))
            rsdu=(snwdepu/briskh(nscn))*100.
            rsdu=amin1(100.,rsdu)
            if(snwdn.lt..3)snou=(.71*rsdu*exp(.019*rsdu))/100.
            if(snwdn.ge..3)snou=(1.23*rsdu*exp(.0223*rsdu))/100.
c broken path - assume depth is 1/2 brisket ht
            snwdepb=amin1(snwdepu,briskh(nscn)*.5)
            rsdb=(snwdepb/briskh(nscn))*100.
            rsdb=amin1(100.,rsdb)
            if(snwdn.lt..3)snob=(.71*rsdb*exp(.019*rsdb))/100.
            if(snwdn.ge..3)snob=(1.23*rsdb*exp(.0223*rsdb))/100.
           

c snwtrvu is fraction travel in untracked snow (after Hobbs 1989)
c no need to include travel in no-snow (plowed) as it adds 0 cost
            sno=snou*snwtrvu(nscn) + snob*snwtrvb(nscn)
          
            etrvh=etrvh*(1.+sno)
            etrvv=etrvv*(1.+sno)
          end if

c no travel option used - implicit in enusemx, enusemn voluntary costs
        else
          etrvh=0
          etrvv=0
          etrvf=0
        end if
        
c lactation cost options
c 1 - Net energy in milk (emilk) is specified by month, all milk energy included
c 2 - a lactation cost is added as a fraction of minimum maintenance costs


        elac=0
        if(lactmo(month,nscn).eq.1)then
          if(imlkop(nscn).eq.1)then
c  MJ/d= MJ/animal/d * ME/NE 
c  note conversion from NE to ME, emilk is energy in the milk (MJ/animal/d)
c F-69 scratch (R-967): food energy the milk costs the cow (1/rnemel) less what
c the calf gets back from it (.93 = .97*.96, NRC 2001), as the calf is already
c charged its full need. Was emilk/rnemel/.84, then less 84% of that (below).
            elac=emilk(month,nscn)*(1./rnemel-.93)
          else if(imlkop(nscn).eq.2)then
c MJ/d = MJ/kg/d *kg * fraction  
            elac=enusemn_me*cwtkg(nscn)*lactcost(nscn)
          end if
c apply to fraction of herd lactating
c fraction of herd lactating is same as fraction of herd that is in calf stage
c assuming one calf per mother, some error if twinning occurs, but ignore for now
          prlact=pagsx(nscn,1)
          elac=elac*prlact

c a reasonable assumption is that milk energy supports part or all of
c energy demands of newborns,
c ie is that much energy that newborns do not require, yet newborn body mass included in maint cost calc
c thus milk energy should be deducted from total energy intake at herd level
c so just deduct it from the elac cost now
c again, efficiency of NE conversion to milk is .84
c F-69 scratch (R-967): option 2 only; option 1 has its deduction above
          if(imlkop(nscn).eq.2)elac=elac - elac*.84

c if pastoralist are taking some or all of the milk, the deduction should
c be reduced accordingly - to do

        end if
 
c gestation cost options
        gescos=0
        if(igestop(nscn).ne.0.and.pergest(month,nscn).gt.0.)then
c - based on Robbins 1983, cited in Hobbs 1985 Wild. Monog. 101
c - this is a fraction of basal maintenance costs as funtion of % into gestation
          if(igestop(nscn).eq.1)then
            gcos= .000024*(pergest(month,nscn)**3.13)/100.
c  convert to MJ/anim/d from fraction
            gescos=gcos*enusemn_me*cwtkg(nscn)
c - a fraction of minimum maintenance costs
c  where gestcost is by month of year, not month of pregnancy
c  MJ/anim/d = MJ/kg/d * kg/anim * fraction
          else if(igestop(nscn).eq.2)then
            gescos=enusemn_me*cwtkg(nscn)*gestcost(month,nscn)
          end if

c  apply to fraction of herd that is pregnant females
          gescos=gescos*pagsx(nscn,4)*pregnrt(nscn)


        end if

c costs of body growth of young - MJ/kg/d * kg/animal * fraction young
        if(igrwthop(nscn).eq.1)then
          grwcos=grwthcost(1,nscn)*bodsiz(nscn,1)*pagsx(nscn,1)
     -     +grwthcost(2,nscn)*bodsiz(nscn,2)*pagsx(nscn,2)
     -     +grwthcost(2,nscn)*bodsiz(nscn,3)*pagsx(nscn,3)
c F-69 scratch (R-494): net energy retained per animal of each class (MJ/d, not
c times body mass) * share of the class, to ME by the efficiency for gain (ARC
c 1980), in the months of growth only. Digestibility floor .40: it is 0 where
c an animal eats nothing.
        else if(igrwthop(nscn).eq.2.and.mogrw(month,nscn).eq.1)then
          grwcos=0.
          do iage=1,5
            grwcos=grwcos+regrw(iage,nscn)*pagsx(nscn,iage)
          end do
          grwcos=grwcos/
     -     (.78*emetab(nscn)*amax1(digest(nscn),.40)+.006)
        else
          grwcos=0
        end if

c thermoregulatory costs - sum for bedded and active periods
        if(ithermop(nscn).ge.1)then
          if(temper.ge.crittemp(1,nscn))then
            thermcos=0.
          else
            tdiffa=crittemp(1,nscn)-temper
            tdiffb=crittemp(2,nscn)-temper
            tdiffb=amax1(0.,tdiffb)
c using thermal conductance approach
            if(ithermop(nscn).eq.1)then
              x=thermcond(1,nscn)*tdiffa*(1.-frbed(nscn)) +
     -          thermcond(2,nscn)*tdiffb*frbed(nscn)
              thermcos=x*cwtkg(nscn)**.75
            else
c using a fraction of maint. reqr.
              x=thermregf(nscn)*tdiffa*(1.-frbed(nscn)) +
     -          thermregf(nscn)*tdiffb*frbed(nscn)
              thermcos=x*enusemn_me*cwtkg(nscn)
            end if
          end if
        else
          thermcos=0.
        end if
        

c sum up additional mandatory costs and add to requirements for ME
        addedcost=gescos+elac+grwcos+thermcos
        rqenm=rqenm+addedcost






c if no travel option used, added voluntary costs may still contribute here
c but total costs not to exceed enusemx
c        if(itrvop(nscn).eq.0)then
c          trvcostmx=enumsemx_me*cwtkg(nscn) - rqenm
c          trvcostmx=amax1(0.,trvcostmx)
c          trvcost= trvcostmx * effc
c          rqenm=rqenm+trvcost
c       end if

c if travel option used, add travel costs now
c apply effect of condition to travel as a voluntary cost
        if(itrvop(nscn).gt.0)then
          etrvh=etrvh*effc
          etrvv=etrvv*effc
          etrvf=etrvf*effc
          trvcost=etrvh+etrvv+etrvf
c alternatively, next 2 statements might not be used depending on how firmly want to stick to enusemx
c          trvcostmx=enusemx_me*cwtkg(nscn) - rqenm
c          trvcost=amin1(trvcost,trvcostmx)
          rqenm=rqenm+trvcost     
        end if

      end if

c end of simple energy balance model



c complex energy balance model, Hobbs'
c per-animal ME requirements for each age/sex class

      if(irqop(nscn).eq.2)then
        snwdep=float(snwdp(narea))
c sum up mean MJ/d/animal, weighting by herd composition (pagsx)
        rqenc=0.
      x=0
        do iage=1,5
          bw=bodsiz(nscn,iage)
          call enreqr(0,nscn,iage,month,bodsiz(nscn,iage),
     -    temper,snwdep,snwdn,rqener)
          rqenc=rqenc+rqener*pagsx(nscn,iage)
        end do  
c convert to MJ/d from Kcal/d
        rqenm=rqenc/238.
      end if



c energy surplus -
c  - 26 MJ NE/kg live weight (Coppock et al 83, ARC 1980)

      if(fme.ge.rqenm)then
c  amount of forage ME energy avail. for weight gain (mJ/animal/d)=
c  total in - amt for maint
         wtme=fme-rqenm
c  MJ ME/kg wt chg = NE/kg * ME/NE
         epkg=26./rnemem
c  wt change (kg/animal/d)
         delwt=wtme/epkg
c D-1 (print only): delwt before its clamp (ENBWK.INC)
         delwt0wk=delwt
         if(delwt.gt.wtgrmx(nscn))delwt=wtgrmx(nscn)
      end if

c energy deficit
c  - efficiency of body mass weight conversion to NE=.84 (Coppock et al 83, ARC 1980)
c  - 26 MJ NE/kg live weight (Coppock et al 83, ARC 1980)

      if(fme.lt.rqenm)then
c  NE deficit (MJ/animal/d) = (ME req. - forage ME) * NE/ME
         defne=(rqenm-fme)*rnemem
c  wt chg (kg/animal/d) = NE def. / (NE/kg * eff)
         delwt=-defne/(26.*.84)
c D-1 (print only): delwt before its clamp (ENBWK.INC)
         delwt0wk=delwt
         if(delwt.lt.wtlrmx(nscn))delwt=wtlrmx(nscn)
      end if

c change for time step (kg/anim/dt) is weighted by fraction of pop in this area

      del=prpop * delwt * dtmn

c add to body wt change for time step - integrated over system
c since integrating over all grid cells each time step
c change (kg/anim/dt) is weighted by fraction of pop in this area

      delwtdt(nscn)=delwtdt(nscn) + del


c short-term or .current energy balance expressed as
c ratio of intake relative to requirements, weighted by popul distrib
      ebalcurr(1,nscn)=ebalcurr(1,nscn)+fme*prpop
      ebalcurr(2,nscn)=ebalcurr(2,nscn)+rqenm*prpop

c accumulators for energy intake and requirements in MJ/kg/d - per plot interval
      fmekgt(1,nscn)=fmekgt(1,nscn)+(fme/cwtkg(nscn))*prpop
      fmekgt(2,nscn)=fmekgt(2,nscn)+(rqenm/cwtkg(nscn))*prpop
      fmekgt(3,nscn)=fmekgt(3,nscn)+prpop

c components of energy balance saved in long-term accumulators, for summary, in MJ/d

      rqtot(1,nscn)=rqtot(1,nscn)+prpop
      rqtot(2,nscn)=rqtot(2,nscn)+prpop*rqenm 
      rqtot(3,nscn)=rqtot(3,nscn)+prpop*(etrvh+etrvf)
      rqtot(4,nscn)=rqtot(4,nscn)+prpop*elac
      rqtot(5,nscn)=rqtot(5,nscn)+prpop*(dish+disf)
      rqtot(6,nscn)=rqtot(6,nscn)+prpop*disw
      rqtot(7,nscn)=rqtot(7,nscn)+prpop*fme
      rqtot(8,nscn)=rqtot(8,nscn)+prpop*gescos
      rqtot(9,nscn)=rqtot(9,nscn)+prpop*grwcos
      rqtot(10,nscn)=rqtot(10,nscn)+prpop*thermcos

c D-1 (print only): prpop-weighted weekly sums for enbudwk.out (ENBWK.INC),
c zeroed in Svland.f each week and written there after condindx. Fields 3-12
c and 18 are set only in the simple model (irqop=1).
      ebwk(1,nscn)=ebwk(1,nscn)+prpop
      ebwk(2,nscn)=ebwk(2,nscn)+prpop*fme
      ebwk(3,nscn)=ebwk(3,nscn)+prpop*rqm0wk
      ebwk(4,nscn)=ebwk(4,nscn)+prpop*effc
      ebwk(5,nscn)=ebwk(5,nscn)+prpop*effi
      ebwk(6,nscn)=ebwk(6,nscn)+prpop*etrvf
      ebwk(7,nscn)=ebwk(7,nscn)+prpop*etrvh
      ebwk(8,nscn)=ebwk(8,nscn)+prpop*etrvv
      ebwk(9,nscn)=ebwk(9,nscn)+prpop*elac
      ebwk(10,nscn)=ebwk(10,nscn)+prpop*gescos
      ebwk(11,nscn)=ebwk(11,nscn)+prpop*grwcos
      ebwk(12,nscn)=ebwk(12,nscn)+prpop*thermcos
      ebwk(13,nscn)=ebwk(13,nscn)+prpop*rqenm
      ebwk(14,nscn)=ebwk(14,nscn)+prpop*delwt0wk
      ebwk(15,nscn)=ebwk(15,nscn)+prpop*delwt
      ebwk(16,nscn)=ebwk(16,nscn)+prpop*(tcons(nscn)*1.e-3/dtmn)
      ebwk(17,nscn)=ebwk(17,nscn)+prpop*digest(nscn)
      ebwk(18,nscn)=ebwk(18,nscn)+prpop*rnemem
      ebwk(19,nscn)=ebwk(19,nscn)+prpop*temper

      return
      end
