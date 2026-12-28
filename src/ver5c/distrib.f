      subroutine distrib(init,ntim,idum)
c compute distribution among locations (cells) of a consumer in relation to
c habitat suitability, where hsi is based on forage and physical factors
      include 'arraysiz.inc'
      include 'state.inc'
      include 'statec.inc'
      include 'statew.inc'
      include 'stateh.inc'
      include 'runcon.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'grdvar4.inc'
      include 'grdvar5.inc'
      include 'grdvar6.inc'
      include 'grdvar7.inc'
      include 'grdvar8.inc'
      include 'grdvar9.inc'
      include 'imgmx.inc'
      include 'cvars.inc'
      include 'wdprm.inc'
      include 'species.inc'
      include 'plprm.inc'
      include 'sppmix.inc'
      include 'cdistr.inc'
      include 'cdiscnt.inc'
      include 'consprm.inc'
      include 'filenam.inc'
      include 'pathname.inc'
      include 'anmsk.inc'
      integer nspherd(nsphx)
      integer ifrcprb(nsphx)
      real ansimilar(nsphx,nsphx)
      real pelevmn(12,nsphx),pelevmx(12,nsphx)
      character*4 endmark
      real emmigrants(nsphx),displeft(nsphx)
 
      integer*2 shadecvr(ncellx),thickcvr(ncellx)

      integer imahan(nsphx),nseas(12)
      real xmeans(5),covar(5,5)
      real xmahan(5),xmeansmahan1(5,nsphx),xmeansmahan2(5,nsphx)
      real covarmahan1(5,5,nsphx),covarmahan2(5,5,nsphx)
      real xmeansmahanmon(12,5,nsphx),covarmahanmon(12,5,5,nsphx)
      real dev(5),tmpm(5)
      real chisq(100,10)
      real chisqbig(2,10),chisqbigx(10),chisqbigy(10,10)
      integer ichkmah(10)

      common/watsup/wsuplt,wdemt

      common/rangeknow/irangeexp(nsphx),prknow(nsphx),know(nsphx,ncellx)
      integer*2 know

      data ifrcprb/nsphx*0/

      
c initialization section
      
      if(init.eq.1)then

c initialize species similarities with respect to habitat
          if(iomsg.eq.1)write(*,*)'Opening ansimilr.prm'
          open(2,file=adjustl(parmpath//'ansimilr.prm'))
          read(2,*)nsppc
          if(nsppc.ne.nspcon)then
            write(*,*)'# species on ansimilr.prm ne. nspcon '
            stop 1
          end if
          do nscn=1,nsppc
            read(2,*)ndum,(ansimilar(nscn,nscn2),nscn2=1,nspcon)
          end do
          close(2)
c initialize total herbivore populations
          if(iomsg.eq.1)write(*,*)'Opening distrib.prm'
          open(2,file=adjustl(parmpath//'distrib.prm'))
c read number of consumer species 
          read(2,*)nsppc

c flag to add noise to distributions and min and max value of multiplier
          read(2,*)idnoise,xmnns,xmxns
c flag to override all with a uniform distribution
          read(2,*)iuniform
c initialize habitat preference functions by consumer species
c first, flag which ones are used
          read(2,*)ihdfd
          read(2,*)ihdme
          read(2,*)ihdwt
          read(2,*)ihdwc
          read(2,*)ihdsl
          read(2,*)ihdel
          read(2,*)ihdfc
          read(2,*)ihdzone
          read(2,*)ihdpr
          read(2,*)ihden
          read(2,*)ihsnw
          read(2,*)ihgreen
          read(2,*)ihdead  
          read(2,*)ihtemp
          read(2,*)ihrngexp
          read(2,*)ihemmigr
          read(2,*)hsipower
          if(hsipower.lt.0..or.hsipower.gt.0.)then
           ihpower=1
          else
           ihpower=0
          end if

          if(ispatial.eq.0)then
            write(*,*)'Nonspatial run - ignoring all options to use'
            write(*,*)'spatial data to calculate animal distribution'
            ihdfd=0
            ihdme=0
            ihdwt=0
            ihdwc=0
            ihdsl=0
            ihdel=0
            ihdfc=0
            ihden=0
            ihsnw=0
            ihgreen=0
            ihdead=0
            ihtemp=0
          end if
 
c parameters for reporting total grazing pressure
          read(2,*)(itgrzsp(nscn),nscn=1,nspcon)
          read(2,*)(anunit(nscn),nscn=1,nspcon)
          read(2,*)iauacc

          mahan=0

c read parameters for each species, using approp herd/consumer index
          nherdt=0
          do nsp=1,nsppc
            nherdt=nherdt+1
            read(2,*)nherd
            read(2,*)(nspherd(nh),nh=1,nherd)
            nscn=nspherd(1)
            if(nscn.gt.nsphx)then
              write(*,*)'Exceeding max number of animal pops ',nsphx,
     -        'on distrib.prm, species/herd-',nsp,nherd
            end if

c if using Mahalanobis Distance model
            read(2,*)imahan(nscn)
            if(imahan(nscn).eq.1)then
              mahan=1
              if(ihgreen.eq.0.and.ihdead.eq.0)then
                write(*,*)'if using Mahalanobis Distance, '
     -          //'ihgreen and/or ihdead must be set to 1 '
                write(*,*)'consumer species - ',nsp
                stop 1
              end if
              go to 3000
            end if

            read(2,*)((pforage(i,j,nscn),i=1,2),j=1,3)
            read(2,*)((emetintk(i,j,nscn),i=1,2),j=1,2)
            read(2,*)watreq(nscn)
            read(2,*)rqmnrl(nscn)
            read(2,*)((pdisw(i,j,nscn),i=1,2),j=1,3)
            read(2,*)(pdiswmon(i,nscn),i=1,12)

c the following 4 vars must range 0-1 since all in an amin1 function below
            read(2,*)((pshcv(i,j,nscn),i=1,2),j=1,2)
            read(2,*)((pthcv(i,j,nscn),i=1,2),j=1,2)
            do j=1,2
              if(pshcv(2,j,nscn).gt.1..or.pthcv(2,j,nscn).gt.1)then
                write(*,*)'pshcv or pthcv must be <=1 on distrib'
                stop 1
              end if
            end do

            read(2,*)((pslope(i,j,nscn),i=1,2),j=1,3)
            do j=1,3
              if(pslope(2,j,nscn).gt.1.)then
                write(*,*)'pslope must be <=1 on distrib'
                stop 1
              end if
            end do

            read(2,*)pelev(1,1,nscn),pelev(1,2,nscn)
            read(2,*)(pelevmn(m,nscn),m=1,12)
            read(2,*)(pelevmx(m,nscn),m=1,12)


            read(2,*)prfgmn(nscn)
            read(2,*)prefam(1,nscn),prefam(2,nscn)

            read(2,*)(hdenmx(m,nscn),m=1,12)
            read(2,*)(hdenmn(m,nscn),m=1,12)

            do m=1,12
              if(ihdwt.eq.2.and.hdenmx(m,nscn).le.0)then
               write(*,*)'Must specify an hdenmx if ihdwt=2 on distrib'
               write(*,*)'(ie if using water dischg, even if ihden=0)'
               write(*,*)'Animal species ',nscn
               stop 1
              end if
            end do
 
            read(2,*)((psnow(i,j,nscn),i=1,2),j=1,3)

            read(2,*)((pgreenhb(i,j,nscn),i=1,2),j=1,2)

            read(2,*)((pdeadhb(i,j,nscn),i=1,2),j=1,2)

            read(2,*)((ptemper(i,j,nscn),i=1,2),j=1,4)


            read(2,*)((esnowemmig(i,j,nscn),i=1,2),j=1,2)

            read(2,*)((ecrustemmig(i,j,nscn),i=1,2),j=1,2)

c do not allow zero values - set to a very low value 
c otherwise could simulate an area with all 0's, leaving no animals even though they are there
c in the normal case, the very low value will translate into essentially 0 animals
            ylow=1.e-6
            i=2
            do j=1,2
              emetintk(i,j,nscn)=amax1(emetintk(i,j,nscn),ylow)
              pgreenhb(i,j,nscn)=amax1(pgreenhb(i,j,nscn),ylow)
              pdeadhb(i,j,nscn)=amax1(pdeadhb(i,j,nscn),ylow)
              pshcv(i,j,nscn)=amax1(pshcv(i,j,nscn),ylow)
              pthcv(i,j,nscn)=amax1(pthcv(i,j,nscn),ylow)
              esnowemmig(i,j,nscn)=amax1(esnowemmig(i,j,nscn),ylow)
              ecrustemmig(i,j,nscn)=amax1(ecrustemmig(i,j,nscn),ylow)

            end do
            do j=1,3
              psnow(i,j,nscn)=amax1(psnow(i,j,nscn),ylow)
              pforage(i,j,nscn)=amax1(pforage(i,j,nscn),ylow)
              pslope(i,j,nscn)=amax1(pslope(i,j,nscn),ylow)
              pdisw(i,j,nscn)=amax1(pdisw(i,j,nscn),ylow)
            end do
            do j=1,4
              ptemper(i,j,nscn)=amax1(ptemper(i,j,nscn),ylow)
            end do
            do j=1,2
              pelev(i,j,nscn)=amax1(pelev(i,j,nscn),ylow)
            end do

c for each species fill in other remaining herds
            if(nherd.gt.1)then
              do nh=2,nherd
                nherdt=nherdt+1
                nscn2=nspherd(nh)
                watreq(nscn2)=watreq(nscn)
                rqmnrl(nscn2)=rqmnrl(nscn)
                prfgmn(nscn2)=prfgmn(nscn)
                imahan(nscn2)=imahan(nscn)
                do m=1,12
                  hdenmx(m,nscn2)=hdenmx(m,nscn)
                  hdenmn(m,nscn2)=hdenmn(m,nscn)
                end do
                prefam(1,nscn2)=prefam(1,nscn)
                prefam(2,nscn2)=prefam(2,nscn)

                do m=1,12
                  pdiswmon(m,nscn2)=pdiswmon(m,nscn)
                  pelevmn(m,nscn2)=pelevmn(m,nscn)
                  pelevmx(m,nscn2)=pelevmx(m,nscn)
                end do
                do i=1,2
                  do j=1,2
                    pshcv(i,j,nscn2)=pshcv(i,j,nscn)
                    pthcv(i,j,nscn2)=pthcv(i,j,nscn)
                    pgreenhb(i,j,nscn2)=pgreenhb(i,j,nscn)
                    pdeadhb(i,j,nscn2)=pdeadhb(i,j,nscn)
                    emetintk(i,j,nscn2)=emetintk(i,j,nscn)
                    esnowemmig(i,j,nscn2)=esnowemmig(i,j,nscn)
                    ecrustemmig(i,j,nscn2)=ecrustemmig(i,j,nscn)
                  end do
                  do j=1,3
                    psnow(i,j,nscn2)=psnow(i,j,nscn)
                    pdisw(i,j,nscn2)=pdisw(i,j,nscn)
                    pforage(i,j,nscn2)=pforage(i,j,nscn)
                    pslope(i,j,nscn2)=pslope(i,j,nscn) 
                  end do
                  do j=1,2
                    pelev(i,j,nscn2)=pelev(i,j,nscn)
                  end do
                  do j=1,2
                    ptemper(i,j,nscn2)=ptemper(i,j,nscn)
                  end do
                end do
              end do
            end if

3000        continue

          end do
          read(2,221)endmark
221       format(a4)
          if(endmark.ne.'-999')then
            write(*,*)'Wrong end of file mark for distrib.prm '
            write(*,*)'There must be a -999 in cols 1-4 of last line'
            write(*,*)'Press Enter'
            read(*,*)
            stop 1
          end if
          close(2)

c Mahalanobis Distance model parameters
          if(mahan.eq.1)then
            write(*,*)'Opening mahalanobis.prm' 
            open(2,file='mahalanobis.prm')
            read(2,*)nsppc

            read(2,*)imahansched

c seasonally - read season identifier for each month
            if(imahansched.eq.1)then
              read(2,*)(nseas(m),m=1,12)
            end if

            ichckmah=0
            do ns=1,nsppc
              read(2,*)nscn 
              ichkmah(nscn)=1
              if(imahan(nscn).eq.0)then
                write(*,*)'imahan=0 on distrib.prm for a species '
     '          //'that is on mahalanobis.prm             '
                stop 1
              end if

c seasonally
              if(imahansched.eq.1)then
c season 1
                do i=1,5
                  read(2,*)xmeansmahan1(i,nscn)
                end do
                do i=1,5
                  read(2,*)(covarmahan1(i,j,nscn),j=1,5) 
                end do
c season 2
                do i=1,5
                  read(2,*)xmeansmahan2(i,nscn)
                end do
                do i=1,5
                  read(2,*)(covarmahan2(i,j,nscn),j=1,5) 
                end do
              end if
c monthly
              if(imahansched.eq.2)then
                do mo=1,12
                  do i=1,5
                    read(2,*)xmeansmahanmon(mo,i,nscn)
                  end do
                  do i=1,5
                    read(2,*)(covarmahanmon(mo,i,j,nscn),j=1,5) 
                  end do
                end do
              end if

            end do
            close(2)

            do nscn=1,nspcon
              if(imahan(nscn).eq.1.and.ichkmah(nscn).eq.0)then
                write(*,*)'no parms on mahanalobis.prm for a species '
     -           //'with imahan=1 on distrib.prm - species- ',nscn
                stop 1
              end if
            end do

c read table of ChiSquare of the square root of X
            open(2,file='chisquared.dat')
            read(2,*)
            read(2,*)
            read(2,*)
            read(2,*)
            do i=1,100
              read(2,*)nx,(chisq(i,ndf),ndf=1,10)
            end do
            read(2,*)
            do i=1,10
              read(2,*)chisqbigx(i),(chisqbigy(i,ndf),ndf=1,10)
            end do
            close(2)
           

          end if


          if(nherdt.ne.nspcon)then
            write(*,*)'Number of consumer spp. in distrib.prm '
     -      //'not equal nspcon '
            stop 1
          end if




        if(ihdwt.ge.1.and.nwatr.eq.0)then
          write(*,*)'Water set to affect distrib. '
     -    //' but nwatr=0 on rangemaps.prm'
          stop 1
        end if
c calculate water preference factors due to mineral content,
c each animal type , each water type
c mineral preference (iminrw) ranges between 1 and 3
c 1- fresh ], 3-mineral only, in between-preferences but use both
        do nwt=1,nwatr
        do nscn=1,nspcon
          eminr(nscn,nwt)=1.
       
c if species must have, or only uses mineral water and this
c is fresh, exclude it
          if(rqmnrl(nscn).eq.3.and.iminrw(nwt).eq.1)eminr(nscn,nwt)=0.
c if species uses only fresh water and this is mineral, exclude it
          if(rqmnrl(nscn).eq.1.and.iminrw(nwt).eq.2)eminr(nscn,nwt)=0.
c if species has preference for one or other
          if(rqmnrl(nscn).gt.1.and.rqmnrl(nscn).lt.3)then
             prmn=(rqmnrl(nscn)-1.)/2.
             if(iminrw(nwt).eq.1)eminr(nscn,nwt)=1.-prmn
             if(iminrw(nwt).eq.2)eminr(nscn,nwt)=prmn
          end if
        end do
        end do

c read in maps of emmigration area
      do nscn=1,nspcon
        if(emmigareamap(nscn)(1:4).ne.'   '.and.
     -  emmigareamap(nscn)(1:4).ne.'NONE'.and.
     -  emmigareamap(nscn)(1:4).ne.'none')then
          if(iomsg.eq.1)write(*,*)'Opening emmigration areas map ',
     -    emmigareamap(nscn),nscn
          call mapread(emmigareamap(nscn))
          do narea=1,nareat
            emmigar(nscn,narea)=int(rarray(narea))
          end do  
        end if
      end do

c zonal maps
        if(ihdzone.eq.1)then
          open(2,file=adjustl(parmpath//'zonemap.prm'))
          if(iomsg.eq.1)write(*,*)'Opening zone map ', zonemap
          call mapread(zonemap)
          do narea=1,nareat
            nzone(narea)=int(rarray(narea))          
          end do
          wtzone=1.
          read(2,*)nzonet
          do n=1,nzonet
            read(2,*)nscn,nz,wtzone(nz,nscn)
          end do
        end if

        if(ihrngexp.eq.1)then
          call rangeexp(1)
        end if

        if(ihdfd.eq.4)then
          call logistic(1,0,0,0,prob)
        end if

c hard code uniform distribution
        if(iuniform.eq.1)then
          write(*,*)'Overriding distribution data in distrib.f to'
          write(*,*)'achieve uniform herbivore distributions '
        end if

c find initial force/range maps
        if(ihdfc.eq.1)then
          nfmap=0
          do nscn=1,nspcon
            do n=1,nfmapt(nscn)
              if(nfmap(nscn).eq.0)then
                if(nyear.ge.nyrfrc(1,n,nscn).and.
     -            nyear.le.nyrfrc(2,n,nscn))then
                  if(mstrt.ge.monthfrcstrt(n,nscn))then
                    nfmap(nscn)=n
                  end if
                end if
              end if
            end do
            if(nfmap(nscn).eq.0)then
              write(*,*)'no initial force map found for species',nscn
              write(*,*)'check monthfrcstrt relative to mstrt '
              write(*,*)'(first month of simulation)'
            end if
          end do
          do nscn=1,nspcon
            if(nfmap(nscn).gt.0)then
              if(iomsg.eq.1)write(*,*)'Opening inital force map ',
     -        nfmap(nscn),'herd ',nscn ,frcmap(nfmap(nscn),nscn)
              call mapread(frcmap(nfmap(nscn),nscn))
              do narea=1,nareat
                rarray(narea)=amax1(rarray(narea),0.)
                force(nscn,narea)=int(rarray(narea))
              end do
            else
              write(*,*)'warning- no force map for animal population ',
     -         nscn
            end if
          end do
        end if



        return

      end if
      

c end intialization
c ------------------------------------------------------------------------

c read data off a file if running distrib only
c store data in arrays that are not used in this kind of run
          if(idistrd.eq.1)then
            nrto=nlrow-nfrow+1
            nvarsv=nv_not_con3+2*nspcon
            do nr=nfrow,nlrow
                do nvar=1,nvarsv
                  nrec= (nrto*nvarsv*(nimgsv-1)) + (nvar-1)*nrto +
     -                  (nr-nfrow+1)
                  read(64,rec=nrec)(ldat3(nvar,nc),nc=nfcol,nlcol)
                end do
                do nc=nfcol,nlcol
                  na=idcel(nr,nc)
                  wdcvr(1,na)=ldat3(1,nc)/100.
                  shcvr(1,na)=ldat3(2,nc)/100.
                  shadecvr(na)=ldat3(1,nc)
                  thickcvr(na)=ldat3(2,nc)
                  snwdp(na)=ldat3(3,nc)
                  ncrust(na)=ldat3(4,nc)
                  gbiom(1,na)=ldat3(5,nc)
                  dedb(1,na)=ldat3(6,nc)
                  meantemp(na)=ldat3(7,nc)
                  do n=1,nspcon
                    tforage(n,na)=float(ldat3(nv_not_con3+n,nc))/10.
                    metabintk(n,na)=ldat3(nv_not_con3+nspcon+n,nc)
                  end do

                end do
             end do
          end if

c call range expansion monthly - at ntim=4 so works w. distrib-only run
          if(ihrngexp.eq.1)then
            if(ntim.eq.4)then
              call rangeexp(0)
            end if
          end if


c zero out the population spatial array
      hpop=0

c Loop over a single animal herd/species at a time


      do 1 nscn=1,nspcon

         if(hpopt(nscn).eq.0.)go to 1


c        if(ihdfc.eq.0)then
c          iforce=0
c        else
c          if(nfmapt(nscn).eq.0)then
c            iforce=0
c          else
c            iforce=1
c          end if
c        end if





c forced movements may be scheduled
c find if different map now based on date and if so, read in new map
c nfmap(nscn) is the map index currently in use for species nscn
c nfmapt(nscn) is the total number of maps for the species

        if((ihdfc.eq.1).or.idistrd.eq.1)then

          nmap=0

c method 1 - check once per month, apply new force map in first week of month
          if(iforcemethod.le.1.and.ntim.eq.1)then
            do n=1,nfmapt(nscn)
              if(nyear.ge.nyrfrc(1,n,nscn).and.
     -          nyear.le.nyrfrc(2,n,nscn).and.
     -          monfrc(month,n,nscn).eq.1)then
                nmap=n
              end if
            end do
            if(nmap.eq.0.and.nfmapt(nscn).gt.0)then
              write(*,*)'Warning - no force map found for current time'
              write(*,*)'nfmap', nfmapt(nscn)
              write(*,*)'year/month',nyear,month,'   herd/species ',nscn
            end if
          end if

c method 2 - check every week, apply new force map on specified week
          if(iforcemethod.eq.2)then
            do n=1,nfmapt(nscn)
              if(nyear.ge.nyrfrc(1,n,nscn).and.
     -          nyear.le.nyrfrc(2,n,nscn))then
                if(month.eq.monthfrcstrt(n,nscn).and.
     -            ntim.eq.nweekfrcstrt(n,nscn))then
                  nmap=n
                end if
              end if
            end do
          end if

c read in a new force map
          if(nmap.ne.0.and.nmap.ne.nfmap(nscn).and.nfmapt(nscn).ne.0)
     -     then
            nfmap(nscn)=nmap
            if(iomsg.eq.1)write(*,*)'Opening force map ',nmap,
     -       'herd ',nscn ,frcmap(nmap,nscn)

            call mapread(frcmap(nmap,nscn))

c check force map values
            nn=1
            iok=0
            do narea=1,nareat
              nn=nn+rarray(narea)
c             allow non-data codes of -99 etc to be non-force (0)
              rarray(narea)=amax1(rarray(narea),0.)
              force(nscn,narea)=int(rarray(narea))
              if(force(nscn,narea).gt.0)iok=1
            end do
            if(iok.eq.0.and.hpopt(nscn).gt..001.and.ifrcprb(nscn).ne.1)
     -        then
              ifrcprb(nscn)=1
              write(*,*)
              write(*,*)'Warning'
              write(*,*)'  No cells within specified force map for '
     -         ,'animal population',nscn
              write(*,*)'  - yet population size is >0 '
              write(*,*)'  Results will be spurious (CI will not change'
     -         ,', intake will =0, etc.)'
              write(*,*)
            end if
          end if

        end if

c assess forage level in preferred area (eg. wet season concentration area)
c to include green leaves and stems of herbs and CAG of woodies only
        if(ihdpr.eq.1)then
          prfhbg(nscn)=0.
          nprarea=0
          do narea=1,nareat
            if(nstp(1,narea).gt.0)then
              if(prefar(narea).eq.1)then
                if(ihdfc.eq.0.or.(ihdfc.eq.1.and.
     -          force(nscn,narea).gt.0))then
                  nprarea=nprarea+1
c D-97 (S49 found :661, S51 found the full extent and the cause). `nf` was
c never assigned in this block -- the first assignment in the routine is 80
c lines below, so every nspec/gbiom/wood/cagw here read whatever location the
c PREVIOUS call left in static storage (-fno-automatic), or 0 on the first
c call. The tell: the do nsub / do nfac loops below did not reference nsub or
c nfac at all, so they merely multiplied one stale value by nsubar*nfacet.
c They exist to walk the locations of this cell, so nf is now derived inside
c them and the species loop moved within, which is what the surrounding code
c (:741, :798) does. nfpnt is 0 where a facet has no area (cf. Mapdata.f:1245),
c hence the guard.
                  do nsub=1,nsubar
                    do nfac=1,nfacet
                      nf=nfpnt(nfac,nsub,narea)
                      if(nf.gt.0)then
                        do nsp=1,nspmx
                          nspt=nspec(nsp,nf)
                          if(nspt.gt.0)then
                            if(prfsp(nspt,nscn).gt.0.)then
                              if(nwdysp(nspt).eq.0)then
                                prfhbg(nscn)=prfhbg(nscn)+gbiom(nsp,nf)+
     -                           wood(nsp,nf)
                              else
                                prfhbg(nscn)=prfhbg(nscn)+cagw(nsp,nf)
                              end if
                            end if
                          end if
                        end do
                      end if
                    end do
                  end do
                end if
              end if
            end if
          end do
          if(nprarea.gt.0)then
            prfhbg(nscn)=prfhbg(nscn)/float(nprarea)
          end if

        end if


        ndrow=nfrow
        ndcol=nfcol-1

c calculate preference value for each cell

        hsit=0.
        hsitw=0.


        do 3 narea=1,nareat

          hsi(nscn,narea)=0
          

c for image output - row and column, zero arrays or fill with miss value code
          if((imgcon.ne.0.and.imgmon(month).eq.1).or.
     -    (idistrd.eq.1.and.nscn.eq.1))then
            ndcol=ndcol+1
            if(ndcol.gt.nlcol)then
              ndcol=nfcol
              ndrow=ndrow+1
            end if

            if(nstp(1,narea).eq.0)i=-999
            if(nstp(1,narea).ne.0)i=0
            if(nscn.eq.1)then
              do nvar=1,nv_not_con3
                ldat3(nvar,ndcol)=i
              end do
            end if
            ldat3(nscn+nv_not_con3,ndcol)=i
            ldat3(nscn+nspcon+nv_not_con3,ndcol)=i

           end if
          



c assess shade and thicket cover one time per month
c do for whole area, unless want to determine what is in the ranges of all species (need for image3.img)

          if(nscn.eq.1.and.ihdwc.eq.1.and.ntim.le.1.
     -    and.idistrd.ne.1)then
            if(nstp(1,narea).ne.0)then            
c MBC2026 F-80 (R-377, notes/445 and 446): npsize (the size class of each
c woody age class) has no cell index, and at this point holds, for each kind
c of plant, the classes of the last cell passed that has it, so the thicket
c and tree cover of every cell was formed with a few other cells' classes.
c Work out this cell's own size classes from its wdsize and tnum before its
c cover is summed (as in Fireresp.f and fuelmoistall.f, C-23, notes/250).
              call wdszcl(narea)
              thcv=1.e-6
              trcv=1.e-6
              do nsub=1,nsubar
                if(subcvr(nsub,narea).gt.0.)then
                  do nfac=1,nfacet
                    nf=nfpnt(nfac,nsub,narea)
                    do nsp=1,nspmx
                      nspt=nspec(nsp,nf)
                      if(nspt.ne.0)then
                       if(nwdysp(nspt).gt.0)then
c                       could use species ht here, but then would only save spp. 1
c                       thcv and shcv to image3 (which is used by distrib-only runs)
                        do n=1,6
                          if(tnum(nsp,n,nf).gt.0.)then
                            nsiz=npsize(n,nsp,nfac,nsub)
                            plsiz=wdsize(nsp,n,nf)*1.e6/tnum(nsp,n,nf)
                            if(nsiz.eq.1)then
                              canar=xyinter(plsiz,0.,sbsize(nsiz,nspt),
     -                        0.,wcarea(nsiz,nspt))
                            else
                              canar=xyinter(plsiz,sbsize(nsiz-1,nspt),
     -                         sbsize(nsiz,nspt),wcarea(nsiz-1,nspt),
     -                         wcarea(nsiz,nspt))
                            end if
c                           m2 area/m2 ground = trees/km2 * 1.e-6km2/m2 * m2 area/tree
                            cancvr=tnum(nsp,n,nf)*1.e-6*canar
                            if(canbot(nsiz,nspt).gt.2.)then
                              trcv=trcv+cancvr
                            else
                              thcv=thcv+cancvr
                            end if
                          end if
   
                        end do
                       end if
                      end if
                    end do
                  end do
                end if
                shadecvr(narea)=trcv*100
                thickcvr(narea)=thcv*100
              end do
            else
              if(idistrd.ne.1)then
                shadecvr(narea)=0
                thickcvr(narea)=0
              end if
            end if
          end if

c branch around if masked                
          if(nstp(1,narea).eq.0)go to 330

c herbaceous green and dead biomass
          if(ihgreen.eq.1.or.ihdead.eq.1)then
            if(idistrd.ne.1)then
              hbgrn=1.e-6
              hbded=1.e-6
              do nsub=1,nsubar
                if(subcvr(nsub,narea).gt.0.)Then
                  cvrsub=subcvr(nsub,narea)
                  do nfac=1,nfacet
                    nf=nfpnt(nfac,nsub,narea)
                    do nsp=1,nspmx
                      nspt=nspec(nsp,nf)
                      if(nspt.gt.0)then
                        if(nwdysp(nspt).eq.0)then
                         hbgrn=hbgrn+(gbiom(nsp,nf)+wood(nsp,nf))*cvrsub
                         hbded=hbded+dedb(nsp,nf)*cvrsub
                        end if
                      end if
                    end do
                  end do
                end if
              end do
c distrib run - 
            else if(idistrd.eq.1)then
c             gbiom(1,) will have live leaf+stem all herbs stored in it
c             dedb(1,) will have dead of all herbs stored in it
c             both will have been scaled up to grid-cell already
              hbgrn=gbiom(1,narea)
              hbded=dedb(1,narea)
            end if
          end if

          if(ihgreen.eq.1)then
            pgrnhb=alint(hbgrn,pgreenhb(1,1,nscn),2)
          else
            pgrnhb=1.
          end if

          if(ihdead.eq.1)then
            pdedhb=alint(hbded,pdeadhb(1,1,nscn),2)
          else
            pdedhb=1
          end if


c branch around if not in use area
          if(ihdfc.eq.1.and.force(nscn,narea).eq.0)go to 330

c branch around if not known
          if(irangeexp(nscn).eq.1)then
            if(know(nscn,narea).ne.2)go to 330
          end if

c forced movements due to threat, fencing, rotation, fixed migration etc.
c frc can be scaled any way (0 or 1, 0-100) since it is multiplicative on hsi
          if(ihdfc.eq.1.and.nfmapt(nscn).gt.0)then
            frc=float(force(nscn,narea))
          else
            frc=1.
          end if

c zone map
          if(ihdzone.eq.1)then
            n=nzone(narea)
            if(n.gt.0)then
              zonewt=wtzone(nzone(narea),nscn)
            else
              zonewt=1.
            end if
          else
            zonewt=1.
          end if



c add uniform random noise - multiplier ranges in value from xmnns to xmxns
c do here, so call rand same number of times irrespective of force map
          xmltn=1.
          if(idnoise.eq.1)then
            xmltn= xmnns + rand(0)*(xmxns-xmnns)
          end if

c can skip the rest if forced out of this cell, but need to go thru once to
c produce habitat output on image3
c          if(frc.eq.0..and.nscn.gt.1)then
c            hsi(nscn,narea)=0.
c            go to 320
c          end if


c the original HSI model vs. Mahalanobis Distance model
          if(imahan(nscn).eq.0)then

c preferred area
            if(ihdpr.eq.1)then
c if forage is good in the preferred area (prfhb > prfgmn)
              if(prfhbg(nscn).gt.prfgmn(nscn))then
                if(prefar(narea).eq.1)parea=prefam(1,nscn)
                if(prefar(narea).ne.1)parea=prefam(2,nscn)
              else
                parea=1.
              end if
            else
              parea=1.
            end if


c forage -
            if(ihdfd.eq.1)then
              for=alint(tforage(nscn,narea),pforage(1,1,nscn),3)
c tforage computed differently for ihdfd=2,3 in dietpatc
            elseif(ihdfd.eq.2)then
              for=tforage(nscn,narea)
            elseif(ihdfd.eq.3)then
              for=tforage(nscn,narea)
            elseif(ihdfd.eq.4)then
              call logistic(0,nscn,narea,ntim,for)
            else
              for=1.
            end if
            for=amax1(for,.001)


c metabolic energy intake - convert KJ/kg/d to MJ/kg/d
c note, this has implicitly the effects of forage biomass, digestible energy,
c and snow in it, so could actually use this in place of all the others
c furthermore, because shrubs may have forage available despite snow
c depth, it may be a better way to represent snow effect
            if(ihdme.ge.1)then
              tmetin=float(metabintk(nscn,narea))/1000.
              eme=alint(tmetin,emetintk(1,1,nscn),2)
            else
              eme=1.
            end if
            eme=amax1(eme,.001)



c slope
            if(ihdsl.eq.1)then
              sl=alinti2(slope(narea),pslope(1,1,nscn),3)
            else
              sl=1.
            end if

c woody cover - shade trees vs. thicket, based on height of canopy bottom
            if(ihdwc.eq.1)then
              if(idistrd.ne.1)then
                shcvrx=float(shadecvr(narea))/100.
                thcvrx=float(thickcvr(narea))/100.
              else if(idistrd.eq.1)then
                shcvrx=wdcvr(1,narea)
                thcvrx=shcvr(1,narea)
              end if

              sh=alint(shcvrx,pshcv(1,1,nscn),2)
              th=alint(thcvrx,pthcv(1,1,nscn),2)
            else
              sh=1.
              th=1.
            end if

c elevation
            if(ihdel.eq.1)then
              pelev(2,1,nscn)=pelevmn(month,nscn)
              pelev(2,2,nscn)=pelevmx(month,nscn)
              el=alinti2(elev(narea),pelev(1,1,nscn),2)
            else
              el=1.
            end if

c snow - depth is in cm
            if(ihsnw.eq.1)then
              sd=float(snwdp(narea))
              snw=alint(sd,psnow(1,1,nscn),3)
            else
              snw=1.
            end if

c temperature
            if(ihtemp.eq.1)then
              t=float(meantemp(narea))
              tmp=alint(t,ptemper(1,1,nscn),4)
            else
              tmp=1.
            end if



c water distribution - distance to water
          if(ihdwt.ge.1)then
c use 3-month old precip to determine relative discharge
c of seasonal water
              pr=float(ppt3m(narea))
              ewrs=alint(pr,ef3w,2)
c use 12-month old precip to determine relative discharge
c of permanent water
              pr=float(ppt12m(narea))
              ewrp=alint(pr,ef12w,2)

              pwat=0.
              prfwtrt=1.e-6
              iwatmap=0
              do nw=1,nwatr
c convert distance to water to a preference weight
c multiply by mineral preference factor
c multiply by seasonal value
                if(monwat(month,nw).eq.1)then
                  iwatmap=1
                  if(ipermw(nw).eq.1)ewr=ewrs
                  if(ipermw(nw).eq.2)ewr=ewrp
                  if(ipermw(nw).eq.0.or.ipermw(nw).eq.3)ewr=1.
                  dis=watdist(nw,narea)
c effect of water is weighted by month useing pdiswon
                  prfwtr(nw)=eminr(nscn,nw)*ewr*pdiswmon(month,nscn) +
     -              (1.-pdiswmon(month,nscn))
                  prf=alint(dis,pdisw(1,1,nscn),3)*prfwtr(nw)*
     -              pdiswmon(month,nscn) + (1.-pdiswmon(month,nscn))
                  prfwtrt=prfwtrt+prfwtr(nw)
c find pref.-weighted min distance to water over all water types here
                  pwat=pwat + prf
                end if
              end do
c preference-weighted min distance to water - encode*100 into integer array
c weight among water types in prop to preferences for their quality
              dstr=0.
              do nw=1,nwatr
                if(monwat(month,nw).eq.1)then
                  dstr=dstr+watdist(nw,narea)*prfwtr(nw)/prfwtrt
                end if
              end do
c convert from m to km and encode as *100 
              dstrvw(nscn,narea)=dstr/1000. *100.
              if(dstrvw(nscn,narea).gt.32000)then
                write(*,*)'dstrvw too big >32000 for int*2 value'
              end if
c if no water map is used at this time, set effect of water to 1
              if(iwatmap.eq.0)then
                pwat=1
              end if

            else
              pwat=1.
            end if


c total habitat suitability/preference wt
c sl,el,sh,th - law of the minimum
            phys=amin1(     sl,el,sh,th)*frc*snw*tmp *zonewt
c      if(nscn.eq.2)write(39,*)'phys',sl,el,sh,th,frc,snw,tmp,zonewt
c           phys=amin1(pwat,sl,el,sh,th)*frc*snw*tmp
          


c the final HSI
            hsi(nscn,narea)=for*eme*phys*pwat*parea*xmltn*pgrnhb*pdedhb
c        if(nscn.eq.2)write(39,*)narea,hsi(nscn,narea),phys,eme,pwat,parea,
c     -xmltn,pgrnhb,pdedhb
c           hsi(nscn,narea)=for*eme*phys*     parea*xmltn*pgrnhb*pdedhb


c using a power<1 will dampen effect of multiplying many fractions together
            if(ihpower.ne.0)then
            hsi(nscn,narea)=hsi(nscn,narea)**hsipower
            end if

c Mahalanobis Distance model
          else
c herbaceous biomass kg/ha
            xmahan(1)=0
            if(ihgreen.eq.1)xmahan(1)=xmahan(1)+hbgrn*10.
            if(ihdead.eq.1)xmahan(1)=xmahan(1)+hbded*10.
c woody cover percent
            xmahan(2)=0.
            do nsub=1,nsubar
              xmahan(2)=xmahan(2)+
     -        (wdcvr(nsub,narea)+shcvr(nsub,narea))*subcvr(nsub,narea)
            end do
            xmahan(2)=xmahan(2)*100.
c elevation meters
            xmahan(3)=elev(narea)
c slope degrees
            xmahan(4)=slope(narea)
c distance to water meters
            xmahan(5)=watdist(1,narea)

c seasonal or monthly parameters
c seasonal
            if(imahansched.eq.1)then
              if(nseas(month).eq.1)then
                do i=1,5
                  xmeans(i)=xmeansmahan1(i,nscn)
                end do
                do i=1,5
                do j=1,5
                  covar(i,j)=covarmahan1(i,j,nscn)
                end do
                end do
              elseif(nseas(month).eq.2)then
                do i=1,5
                  xmeans(i)=xmeansmahan2(i,nscn)
                end do
                do i=1,5
                do j=1,5
                  covar(i,j)=covarmahan2(i,j,nscn)
                end do
                end do
               end if
            end if
c monthly
            if(imahansched.eq.2)then
              do i=1,5
                xmeans(i)=xmeansmahanmon(month,i,nscn)
              end do
              do i=1,5
                do j=1,5
                  covar(i,j)=covarmahanmon(month,i,j,nscn)
                end do
              end do
            end if

            dev=xmahan-xmeans
            tmpm=matmul(dev,covar)
            dmahan2=vecmult(tmpm,dev,5)


c compute Chi Square probability
            ndf=5
            if(mahan.le.100.)then
              nmahan=nint(dmahan2)
              if(nmahan.eq.0)nmahan=1
              if(nmahan.gt.100)nmahan=100
              hsi(nscn,narea)=chisq(nmahan,ndf)
            else
              do j=1,10
                chisqbig(1,j)=chisqbigx(j)
                chisqbig(2,j)=chisqbigy(j,ndf)
              end do
              hsi(nscn,narea)=alint(dmahan2,chisqbig,10)
            end if


c apply force
            hsi(nscn,narea)=hsi(nscn,narea)*frc

          end if


          hsit=hsit+hsi(nscn,narea)
          hsitw=hsitw+hsi(nscn,narea)



c branch here if cell is masked out or not in use area
330       continue


c save temporally varying habitat factors for image output -
c and for use in driving the distrib model by itself
c set imgcon=0 for no output
c non-varying factors elev,slope can be obtained from GIS data
c force and prefar can also seen in GIS data
          if(nimgsv.ne.0.and.imgmon(month).eq.1.and.imgcon.ne.0)then
            if(nstp(1,narea).gt.0)then
              if(nscn.eq.1)then
                if(ihdwc.eq.1)then
                  ldat3(1,ndcol)=shadecvr(narea)
                  ldat3(2,ndcol)=thickcvr(narea)
                else
                  ldat3(1,ndcol)=0
                  ldat3(2,ndcol)=0
                end if
                ldat3(3,ndcol)=snwdp(narea)
                ldat3(4,ndcol)=ncrust(narea)
                ldat3(5,ndcol)=hbgrn
                ldat3(6,ndcol)=hbded
                ldat3(7,ndcol)=meantemp(narea)
              else

              end if
              if(force(nscn,narea).eq.0.)then
                ldat3(nscn+nv_not_con3,ndcol)=0
                ldat3(nscn+nspcon+nv_not_con3,ndcol) =0
              else
                ldat3(nscn+nv_not_con3,ndcol)=tforage(nscn,narea)*10
                ldat3(nscn+nspcon+nv_not_con3,ndcol)=
     -            metabintk(nscn,narea)
              end if
c         ldat3(nscn+nspcon+nv_not_con3,ndcol)=know(nscn,narea)

            else
              if(nscn.eq.1)then
                do nvar=1,nv_not_con3
                  ldat3(nvar,ndcol)=i
                end do
              end if
              ldat3(nscn+nv_not_con3,ndcol)=i
              ldat3(nscn+nspcon+nv_not_con3,ndcol)=i
            end if

c write row of image output if on last cell in the row
            if(ndcol.eq.nlcol)then
c write out variables which do not vary by animal species - once
              if(nscn.eq.1)then
                call imagesv3(ndrow,1,nv_not_con3,ntim)
              end if
c write out variables that do vary by animal species - for each species
              n=nscn+nv_not_con3 
              call imagesv3(ndrow,n,n,ntim)
              n=nscn+nspcon+nv_not_con3
              call imagesv3(ndrow,n,n,ntim)
            end if

          end if

3       continue


c normalize hsi
        do narea=1,nareat
          if(nstp(1,narea).gt.0)then
            if(ihdfc.eq.0.or.(ihdfc.eq.1.and.
     -      force(nscn,narea).gt.0))then
c             if hsit is 0, probably no habitat here, out of force range
              if(hsit.eq.0.)then
                hsi(nscn,narea)=0
              else
                if(hsi(nscn,narea).gt.0.)then
                  hsi(nscn,narea)=hsi(nscn,narea)/hsit   
                else
                  hsi(nscn,narea)=1.e-30
                end if
              end if
            end if
          end if
        end do


c distribute among cells in relation to hsi
        do narea=1,nareat
          if(nstp(1,narea).gt.0)then
            if(ihdfc.eq.0.or.(ihdfc.eq.1.and.
     -      force(nscn,narea).gt.0))then
              hpop(nscn,narea)=hsi(nscn,narea) * hpopt(nscn)
c      if(nscn.eq.1)write(39,*)narea,hpop(nscn,narea),hsi(nscn,narea)
            end if
          end if
        end do
        

c end of big species loop
1     continue





c Dispersal Section

      if(ihden.eq.1)then

c iteration loop 
        lastiter=3
        do iter=1,lastiter

c zero the disperser pool
          dispr=0

c Maximum or minimum densities by behavioral density regulation
c Put animals above or below density limit into a disperser pool
c Note density is really a density x time, eg animal-weeks/km2 if dt=1week
c cellsz is km2/cell


c if not last iteration, disperse 
c if last iteration, skip, no more dispersal, just distribute what is left



            do nscn=1,nspcon
              tpop=0
              do narea=1,nareat
                if(nstp(1,narea).gt.0)then
                  if(ihdfc.eq.0.or.(ihdfc.eq.1.and.
     -            force(nscn,narea).gt.0).and.imahan(nscn).eq.0)then
                    popt=1.e-6
                    do nscnx=1,nspcon 
                      popt=popt+hpop(nscnx,narea)*ansimilar(nscn,nscnx)
                    end do

                    dentot=popt/cellsz
                    popsv=hpop(nscn,narea)

c exceeding max density
                    if(dentot.gt.hdenmx(month,nscn))then
                      ex=(dentot-hdenmx(month,nscn))*cellsz *
     -                hpop(nscn,narea)/popt
                      hpop(nscn,narea)=hpop(nscn,narea)-ex
                    end if

c below minimum density - take them out
                    if(hpop(nscn,narea).gt.0.)then
                      denspp=hpop(nscn,narea)/cellsz
                      if(denspp.lt.hdenmn(month,nscn))then
                        ex=popsv
                        hpop(nscn,narea)=0
                      end if                                              
                    end if

                  end if
                end if
                tpop=tpop+hpop(nscn,narea)


              end do
              dispr(nscn)=hpopt(nscn)-tpop



            end do






c distribute dispersers
c calculate a new hsi of cells remaining below the max density
        do nscn=1,nspcon

          if(dispr(nscn).gt.0.)then

            hsit=1.e-6
            do narea=1,nareat
              if(nstp(1,narea).gt.0)then
                if(ihdfc.eq.0.or.(ihdfc.eq.1.and.
     -          force(nscn,narea).gt.0))then                              
                  if(iter.lt.lastiter)then             
                    popt=0
                    do nscnx=1,nspcon 
                      popt=popt+hpop(nscnx,narea)*ansimilar(nscn,nscnx)
                    end do
                    dentot=popt/cellsz
                    if(dentot.lt.hdenmx(month,nscn))then
                      xarray(narea)=hsi(nscn,narea)
                      hsit=hsit+xarray(narea)
                    else
                      xarray(narea)=0.
                    end if
c on final pass distribute based on hsi
                  else
                    xarray(narea)=hsi(nscn,narea)
                    hsit=hsit+xarray(narea)
                  end if
                end if
              else
                xarray(narea)=0 
              end if
            end do

            displeft(nscn)=dispr(nscn)
            disprmn=0
            do narea=1,nareat     
              if(nstp(1,narea).gt.0)then    
                if(ihdfc.eq.0.or.(ihdfc.eq.1.and.
     -          force(nscn,narea).gt.0))then
                   hsix=xarray(narea)/hsit
                   xmin=cellsz*hdenmn(month,nscn)
c number would like to put here
                   x=dispr(nscn)*hsix
c if number in there plus number want to put < min allowed, don't do it, add to a new disperser pool
                   xnew=hpop(nscn,narea)+x
                   if(xnew.lt.xmin)then
                     disprmn=disprmn+x
c otherwise put them
                   else
                     hpop(nscn,narea)=hpop(nscn,narea)+x
                     displeft(nscn)=displeft(nscn)-x
                   end if
                end if
              end if
            end do


c if still cells with <min density, distribute them
           if(disprmn.gt.0.)then
c sort cells into descending hsi order
             nhab=0
             do narea=1,nareat
               if(nstp(1,narea).gt.0)then
                 if(ihdfc.eq.0.or.(ihdfc.eq.1.and.
     -           force(nscn,narea).gt.0))then
                   nhab=nhab+1
                   yarray(nhab)=hsi(nscn,narea)
                   xarray(nhab)=narea
                 end if
               end if
             end do
             call sortord(nhab,yarray,xarray)

c go through cells in descending hsi order and fill with min density
             dispt=0
             xmn=hdenmn(month,nscn)*cellsz
             do n=1,nhab
               narea=xarray(n)
               if(dispt.lt.disprmn)then
                 if(narea.gt.0)then           
                   if(ihdfc.eq.0.or.(ihdfc.eq.1.and.
     -             force(nscn,narea).gt.0))then

                     if(hpop(nscn,narea).lt.xmn)then

c number needed to reach min dens
                       xneed=xmn-hpop(nscn,narea)
c number still not dispersed
                       xnot=disprmn-dispt
c put
                       xput=amin1(xneed,xnot)
                       hpop(nscn,narea)=hpop(nscn,narea)+xput 
                       dispt=dispt+xput

                     end if
                   end if
                 end if
               end if

             end do
           end if

          end if
        end do


c use this to check if final number of distributed animals is equal to
c total in population, write to debug.out
c        if(iter.eq.lastiter)then
c        do nscn=1,nspcon
c          tot=0
c          do narea=1,nareat
c            if(ihdfc.eq.0.or.(ihdfc.eq.1.
c     -      and.force(nscn,narea).gt.0))then
c              tot=tot+hpop(nscn,narea)
c            end if
c          end do
c          write(39,390)nscn,month,nyear,iter,tot,hpopt(nscn)          
c     -     ,dispr(nscn),displeft(nscn)
c        end do
c        end if
 
 
c end iteration loop
      end do



      end if


c water discharge limitation
c this block can only be done after all the species have been done

      if(ihdwt.ge.2)then
c Sum up water requirements in each cell (kg/d).
c Water req. of livestock should include assoc. people and water wastage
c Ignore seasonal differences in requirements for now
        wsuplt=0.
        wdemt=0.
        ndrow=nfrow
        ndcol=nfcol-1
        do narea=1,nareat
          ndcol=ndcol+1
          if(ndcol.gt.nlcol)then
            ndcol=nfcol
            ndrow=ndrow+1
          end if
          if(nstp(1,narea).gt.0)then
c D-98 (S49 found it, S51 fixed it). This guard read force(nscn,narea) with a
c STALE nscn -- the only nscn loop in this block opens two lines below, so on
c the first cell nscn carried whatever the previous call left, and on every
c later cell it was nspcon+1, the post-loop value. The block sums demand over
c ALL animal species, so a per-species force test cannot be what was meant:
c the cell qualifies if ANY species is forced into it.
            iforcd=0
            if(ihdfc.eq.0)then
              iforcd=1
            else
              do nscn=1,nspcon
                if(force(nscn,narea).gt.0)iforcd=1
              end do
            end if
            if(iforcd.eq.1)then
c sum up over all animal species
              wdem=0.
              do nscn=1,nspcon
c converting from kg to m3
                wdm=hpop(nscn,narea)*watreq(nscn)/1000.
                wdem=wdem+wdm
              end do
              wdemt=wdemt+wdem
c calculate total supply in this cell, sum over water types
              wsupl=0. 
              do nw=1,nwatr
                if(ipermw(nw).eq.1)ewr=ewrs
                if(ipermw(nw).eq.2)ewr=ewrp
                if(ipermw(nw).eq.3)ewr=1.
c dischg in m3/d for whole CELL
                edisch=ewr*watdsch(nw,narea)
                wsupl=wsupl+edisch
              end do
              wsuplt=wsuplt+wsupl
            end if
          end if
c If demand exceeds supply in this cell, put animals into disperser pool
          if(wdem.gt.wsupl)then
c frd is the fraction of demand from each animal type
            dispr=0
            do nscn=1,nspcon
              frd=(hpop(nscn,narea)*watreq(nscn)/1000. )/wdemt
c distribute m3 supply among animals in prop to their demand
              wavail=wsupl*frd
c number animals = m3 avail * anim/kg H2O * kg/m3
              pop=wavail * (1./watreq(nscn)) * 1000.
              if(pop.gt.hpop(nscn,narea))then
                dispr(nscn)=dispr(nscn)+(hpop(nscn,narea)-pop)
                hpop(nscn,narea)=pop
              end if
            end do
          end if

        end do
c distribute dispersers in proportion to the population distribution
c will not perfectly reduce numbers to water supply, but an sufficient approximation
        do nscn=1,nspcon
          if(dispr(nscn).gt.0.)then
            do narea=1,nareat
              if(nstp(1,narea).gt.0)then                               
                if(ihdfc.eq.0.or.(ihdfc.eq.1.and.
     -          force(nscn,narea).gt.0))then
                  habsi=hpop(nscn,narea)/hpopt(nscn)
                  hpop(nscn,narea)=hpop(nscn,narea)+habsi*dispr(nscn)
                end if 
              end if
            end do
          end if
        end do
      else
        wsuplt=0.
        wdemt=0.
      end if

c end of water discharge block



c override everything except force map, to get a uniform distribution
c or one affected by force values only
c (for experiments or debugging)
      if(iuniform.eq.1)then
        do nscn=1,nspcon
          tot=0
          do narea=1,nareat
            if(nstp(1,narea).gt.0)then                                 
              if(ihdfc.eq.1)then
                if(force(nscn,narea).gt.0)then
                  frc=float(force(nscn,narea))
                  hsi(nscn,narea)=frc
                  tot=tot+hsi(nscn,narea)
                end if
              else
                hsi(nscn,narea)=1.
                tot=tot+1.
              end if
            end if
          end do
          do narea=1,nareat
            if(nstp(1,narea).gt.0)then
              if(tot.gt.0.)then
                hpop(nscn,narea)=hpopt(nscn)*hsi(nscn,narea)/tot
              else
                hpop(nscn,narea)=0
              end if
            end if
          end do
        end do
      end if


c mean snow depth and min temperature
      do nscn=1,nspcon
        snowanimal(nscn)=0
        crustanimal(nscn)=0
        tminanimal(nscn)=0
        tmaxanimal(nscn)=0
        do narea=1,nareat
          if(nstp(1,narea).gt.0)then
          if(ihdfc.eq.0.or.(ihdfc.eq.1.and.force(nscn,narea).gt.0))then
              x=float(snwdp(narea))
              snowanimal(nscn)=snowanimal(nscn)+x*hpop(nscn,narea)
              crustanimal(nscn)=crustanimal(nscn)+
     -         float(ncrust(narea))*hpop(nscn,narea)
              tminanimal(nscn)=tminanimal(nscn)+
     -          tmnarea(narea)*hpop(nscn,narea)
              tmaxanimal(nscn)=tmaxanimal(nscn)+
     -          tmxarea(narea)*hpop(nscn,narea)
            end if
          end if
        end do
        if(hpopt(nscn).gt.0)then
          snowanimal(nscn)=snowanimal(nscn)/hpopt(nscn)
          crustanimal(nscn)=crustanimal(nscn)/hpopt(nscn)
          tminanimal(nscn)=tminanimal(nscn)/hpopt(nscn)
          tmaxanimal(nscn)=tmaxanimal(nscn)/hpopt(nscn)
        else
          snowanimal(nscn)=0
        end if
      end do



c get emmigrants and redistribute in emmigration area
      if(ihemmigr.eq.1)then
        do nscn=1,nspcon
          x1=alint(snowanimal(nscn),esnowemmig(1,1,nscn),2)
          x2=alint(crustanimal(nscn),ecrustemmig(1,1,nscn),2)
          emmigr=amax1(x1,x2)
          emmigrants(nscn)=0
          do narea=1,nareat
            if(nstp(1,narea).gt.0)then
              if(ihdfc.eq.0.or.(ihdfc.eq.1.and.
     -        force(nscn,narea).gt.0))then                             
                emmig=hpop(nscn,narea)*emmigr
                emmigrants(nscn)=emmigrants(nscn)+emmig
                hpop(nscn,narea)=hpop(nscn,narea)-emmig
              end if
            end if
          end do
          hsit=1.e-6
          do narea=1,nareat
            if(nstp(1,narea).gt.0)then
              if(ihdfc.eq.0.or.(ihdfc.eq.1.and.
     -        force(nscn,narea).gt.0))then
                if(emmigar(nscn,narea).eq.1)then
                  hsit=hsit+hsi(nscn,narea)
                end if
              end if
            end if
          end do
          if(emmigrants(nscn).gt.0.)then
            do narea=1,nareat
              if(nstp(1,narea).gt.0)then
                if(ihdfc.eq.0.or.(ihdfc.eq.1.and.
     -          force(nscn,narea).gt.0))then
                  if(emmigar(nscn,narea).eq.1)then
                    hpop(nscn,narea)=hpop(nscn,narea)+emmigrants(nscn)*
     -               hsi(nscn,narea)/hsit
                  end if
                end if
              end if  
            end do
          end if
        end do
      end if

c total grazing pressure array - once a month
      if(ntim.eq.ndtmn)then
        do narea=1,nareat
          if(nstp(1,narea).gt.0)then
            tot=0.
            do nscn=1,nspcon
              if(itgrzsp(nscn).eq.1)then
                if(ihdfc.eq.0.or.(ihdfc.eq.1.and.
     -          force(nscn,narea).gt.0))then
                  tot=tot+hpop(nscn,narea)*anunit(nscn)
                end if
              end if
            end do
c convert to animal units per km2 * 10
            tot=tot/cellsz * 10.
            if(iauacc.eq.1)then
              tgpress(narea)=tgpress(narea)+tot
            else
              tgpress(narea)=tot
            end if
          end if
        end do
      end if

c an output file of animal numbers within a set of cells
      if(ioutanmask.ge.1)then
        if(ntim.gt.0)then
          totanmsk=0
          do narea=1,nareat
           if(outanmsk(narea).ge.1)then
              n=outanmsk(narea)         
              do nscn=1,nspcon
                totanmsk(nscn,n)=totanmsk(nscn,n)+hpop(nscn,narea)
              end do
            end if
          end do
c output monthly
          if(idtanmask.eq.1)then          
            if(ntim.eq.ndtmn)then
              write(88,880)month,nyear,(totanmsk(nmskpop(ncat),
     -        nmskarea(ncat)),  ncat=1,nanmskcats)
880           format(i2,',',i4,',',50(f7.1,','))
            end if
          end if
c output weekly
          if(idtanmask.eq.2)then
            xmon=float(month)-1.+(float(ntim)/4.)
            write(88,881)xmon,nyear,(totanmsk(nmskpop(ncat),
     -      nmskarea(ncat)),  ncat=1,nanmskcats)
881         format(f5.2,',',i4,',',50(f7.1,','))
          end if
        end if
      end if


c close image output file
      if(imgcon.gt.0)close(20)

      return
      end
