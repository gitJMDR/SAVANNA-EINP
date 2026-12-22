C     Last change:  MBC  21 May 2003   10:46 am
      program main

      include 'arraysiz.inc'
c MBC2026 A-14 (notes/154): ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'blockout.inc'
      include'state.inc'
      include 'csom.inc'
      include 'plprm.inc'
      include 'slprm.inc'
      include 'runcon.inc'
      include 'imgmx.inc'
      include 'templit.inc'
      include 'baseppt.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'grdvar6.inc'
      include 'grdvar7.inc'
      include 'statec.inc'
      include 'stateh.inc'
      include 'cvars.inc'
      include 'cndprm.inc'
      include 'species.inc'
      include 'names.inc'
      include 'sysacc.inc'
      include 'faccum.inc'
      include 'pathname.inc'
      include 'svpaths.inc'
      include 'filenam.inc'
      include 'fireprm.inc'
      include 'fireburn.inc'
      include 'burden.inc'
      include 'popagev.inc'
      include 'vegmgmt.inc'
      include 'sppmix.inc'
      include 'pred.inc'
      include 'wcvspp.inc'

      include 'statew.inc'
c MBC2026 C-13 (notes/218): which pools a format-2 state file restored
      include 'statesvx.inc'

      integer multiseed(100)
      integer pseed(10),old(10)



      include 'runmult.inc'

      common/antime/itimdietpatc,itimdistrib,itimconsume,itimenbudgt
      common/poponlyx/ipoponly,prcullarea(nsphx)
      

      integer*4 ntimer0,ntimer1
      character*512 outpathsv
c MBC2026 C-19 (M-262): istatesv=5 only. The saved run's woody bins (facets 2
c and 3), kept at the first pass, and the saved run's tree and shrub covers
c computed from them once the woody parameters are read. Allocated in a mode-5
c run only, for its nareat cells, and freed once used: as static arrays sized
c for ncellx cells they took about 74 MB (C-15 numerical review, finding 4).
      integer (kind=2), allocatable :: nspsv5(:,:,:,:)
      real, allocatable :: tnumsv5(:,:,:,:,:),wdszsv5(:,:,:,:,:)
      real, allocatable :: wcvsv5(:,:),scvsv5(:,:)


c file units                                                 
c 1  - main base weather file - remain open                           1     1
c 2  - parameter reading or error.out output, closed after each use     
c 3  - herbivore population sizes, if a herb pop model notused        2     2
c 4  - multi-base station precip data file                            3     3
c 8  - consrpt.out                                                    4     4
c 9  - map input files and other uses, closed after uses               
c 10 - enbudgt.out remain open                                        5     5
c 11 - diagrpt.out -                                                  6     6
c 12 - biom1.out - see init                                           7     7
c 13 - biom2.out - see init                                           8     8
c 14 - biom3.out - see init                                           9     9
c 15 - wdycvr.out (see wdinit)                                        10    10
c 16 - woodypop.out ( " )                                             11    11
c 17 - shrubsiz.out -                                                 12    12
c 18 - treesize.out -                                                 13    13
c 19 - pptsnfire.out - remain open                                       14    14
c 21-23 - animal population, energy budget output - remain open       15-17 15-17
c 24-29 - pastoral model output - remain open if used                 17-22
c 30-33 diag1-4.out - remain open                                    23-26  18-21
c 34    - mgmt_actions.out (if imgmt=1; was 71, shared with popcell.out)
c 35    - predators                                                   28   
c 36    - animal pop. ratio data - remain open                        29    23
c 37    - cull data input                                             30    24
c 38    - ndvifile.dat (NDVI driving map names),                      31
c         remain open if ndvigrn=1, else closed after 1st use        
c 39    - debug.out                                                   32    25
c note - don't use 40,41,42, save for Interacter
c 50    - diagn.out - remain open                                     33    26
c 51-56 - leaf.out, etc - remain open                                 34-38 27-32
c 57-60 - val1-4.out                                                  39-42 33-36
c 61-63 - image1.img image2.img image3.img - remain open              43-45 37-39
c 64    - image3.img INPUT for distrib standalone run                 46     40
c 65    - imagefire.img - fire map outputs                            47     41
c 66    - diagfire                                                    48
c 67    - ungulate.out - optional if iungout=1 in logistic model      49     
c 68    - diet1.out                                                   50
c 69    - diet2.out                                                   51
c 70    - conhisto.out   (this could be closed after uses if need)    52     42
c 71    - popcell.out  (if nrpop>0)                                   53
c 72    - nppcons.out (yrspanpp,yrspcon)                              54     43
c 73    - biocons.out (totbiospp,yrspcon)                             55     44
c 74    - herdledger.out (herd ledger, always written; herdldg.f, A-8L notes/143)
c 75    - multirun.dat  (if numrun=1)                                 56
c 76    - decomp.out                                                  57     45
c 77    - diagdec.out                                                 58     46
c 78    - diagn2.out                                                  59     47
c 79    - multirun1.out (if numrun=1)                                 60     48
c 80    - multirun2.out (if numrun=1)                                 61     49
c 81    - forage.out                                                  62     
c 82    - wkshop.out or runcells.out                                  63
c 83    - diag5.out                                                   64     50
c 84    - diag6.out                                                   65
c 85    - streamfl.out                                                66
c 87    -valdat5.out                                                  67
c 88    -anmask.out                                                   68  
c 89    -diag7.out                                                    69
c 90    -diagpred.out                                                 70
c 91    -predranges.out                                               71
c 92    -predpop.dat                                                  72
c 93    -celnpp.out                                                   73
c 94    -image5.out                                                   74

c 97    -prtreekill.out
c 98    -treekilltot.out
c 99    -prtreesppkill.out
c 100   -diversity.out

c MBC2026 A-LOC (notes/147): first, before any formatted I/O, keep the gfortran
c runtime from switching the numeric locale, then check that decimals are read
c correctly (numloc.f). The check is repeated at the end of initialisation and
c at the start of every month.
      call numlocpin
      call numlocchk('start-up',0,0)

c hardcode flag to control messages about reading on initialization
      iomsg=1
    
c set paths for input and output data
      open(2,file='svpaths.dat')
      read(2,nml=svpaths)
      close(2)
      parmpath=adjustr(parmpath)
      gispath=adjustr(gispath)
      outpath=adjustr(outpath)
      outpathsv=outpath
      workpath=adjustr(workpath)



c check expiration date on a keyfile
c      call key

      numrun=0


      ipoponly=0


      open(75,file=adjustl(parmpath//'multirun.dat'))
      read(75,*)multitype
      if(multitype.eq.0)then
        close(75)
      end if


c MBC2026 C-13 (notes/218): once per process, before the first run: the
c rain-order cursor of Pptevent.f to 1, where its DATA statement set it (a
c batch keeps it from run to run, as the saved local did)
      call svxordi

c return here for a new run
1000  continue
c MBC2026 C-13: every flag and count of /svxst/ to zero at the start of
c every run (the first included), so one run's restore cannot leak into the next
      call svxzero
c MBC2026 C-19 (M-262): free an istatesv=5 run's saved woody bins and covers
c at the start of every run, so nothing of them carries into the next run of a
c batch (C-15 numerical review, finding 3: its flag ksv5 was never reset).
c Their being allocated is the flag; a mode-5 run also frees them after use.
      if(allocated(tnumsv5))deallocate(nspsv5,tnumsv5,wdszsv5)
      if(allocated(wcvsv5))deallocate(wcvsv5,scvsv5)
c MBC2026 A-13 (notes/153): carbon ledger off until lgcini finds ledger.prm
      call lgcrst

c if multiple runs, read outpath and parameters for run
      if(multitype.gt.0)then
        numrun=numrun+1
        if(numrun.eq.1)then
          read(75,*)numruntot
          read(75,*)(multiseed(i),i=1,numruntot)
          read(75,*)nspc
        end if
c reinit random number generator for run
c can control which runs to use new seed, if seed=0 a new seed based on time
        if(multiseed(numrun).eq.0)then
          dum=rand(1)
          dumw=randseq(1,pseed,old)
          call ranweath(1,old)
        else
          iseed=multiseed(numrun)
          dum=rand(iseed)
          dumw=randseq(iseed,pseed,old)
          call ranweath(1,old)
        end if

        read(75,*)nrun
        read(75,*)outpath
        outpath=adjustr(outpath)
        if(iomsg.eq.1)write(*,*)'opening ',outpath//'debug.out'
        close(39)
        open(39,file=adjustl(outpath//'debug.out'))
        if(multitype.eq.1)then
          read(75,*)(hmult(n),n=1,nspc)
        elseif(multitype.eq.2)then
          read(75,*)cullfname
        elseif(multitype.eq.3)then
          read(75,*)(hpoprun(n),n=1,nspc)
        end if
        write(*,*)'This is run: ',numrun,' Output to: ',outpath
      end if


      nimgsv=0

      idifferr=0


      write(*,*)
      write(*,*)'                            Savanna is Initializing'


c a system-dependent timer call
c returns time in hundredths of a second
c standard Fortran (replaces Lahey-specific 'call timer')
      call systime(ntimer0)
c microsoft powerstation version
c      call gettim(ihr,imin,isec,iless)
c      ntimer0=(ihr*3600+imin*60+isec)*100 + ihless  

c timers for animal subroutines
      itimdietpatc=0
      itimdistrib=0
      itimconsume=0
      itimenbudgt=0

      if(iomsg.eq.1)write(*,*)'opening ',outpath//'debug.out'
      open(39,file=adjustl(outpath//'debug.out'))
c     open(99,file=outpath//'debug2.out')



c initialize parameters and read mapdata
      if(iomsg.eq.1)write(*,*)'Calling init routine '
      call init
c MBC2026 C-13 (notes/218): the deck's istatesv and ipopstatesv, kept for the
c state this run writes (before mode 5 or 4 change istatesv)
      call svxmk



c when only soil (not plants) from statesv
c initialize everything from statesv including plants in order to calculate the
c facet covers from the original run, to correct the g/m2 subarea soils by difference
c in facet cover between saved run and this run
      if(istatesv.eq.5)then
        istatesv=1
        if(iomsg.eq.1)
     -   write(*,*)'Calling staterd- for plant and thus facet cover '

        call staterd

        do narea=1,nareat
          call wdszcl(narea) 
          do nsub=1,nsubar
            if(subcvr(nsub,narea).gt.0.)then
              call woodycvr(nsub,narea)
            end if
          end do
        end do
c MBC2026 C-19 (M-262): the covers just computed are NOT the saved run's:
c plinit and wdinit have not yet read the woody parameters (nwdysp, sbsize,
c rzarea), so woodycvr returns its floors, and the cold initialisation below
c rebuilds the covers from the map's plants. Keep the saved run's woody bins
c (facets 2 and 3) instead; their covers are computed after the cold
c initialisation, below, and fed to stateadjst as the old covers.
        allocate(nspsv5(nsppx,2,nsubx,nareat))
        allocate(tnumsv5(nsppx,npsizx,2,nsubx,nareat))
        allocate(wdszsv5(nsppx,npsizx,2,nsubx,nareat))
        nspsv5=0
        tnumsv5=0.
        wdszsv5=0.
        do ksva=1,nareat
          do ksvb=1,nsubar
            if(subcvr(ksvb,ksva).gt.0.)then
              do ksvf=2,nfacet
                ksvl=nfpnt(ksvf,ksvb,ksva)
                if(ksvl.gt.0)then
                  do ksvp=1,nspmx
                    nspsv5(ksvp,ksvf-1,ksvb,ksva)=nspec(ksvp,ksvl)
                    do ksvz=1,6
                      tnumsv5(ksvp,ksvz,ksvf-1,ksvb,ksva)=
     -                 tnum(ksvp,ksvz,ksvl)
                      wdszsv5(ksvp,ksvz,ksvf-1,ksvb,ksva)=
     -                 wdsize(ksvp,ksvz,ksvl)
                    end do
                  end do
                end if
              end do
            end if
          end do
        end do
        istatesv=5
      end if



c if a run with animal distribution model only init here
      if(idistrd.eq.1)then
        call distrib(1,0,0)
        call popdatin
        call popread(1)
        call outmigrate(1)
        nimgsv=0
        do nscn=1,nspcon
          if(ipopfix(nscn).eq.0)then
            write(*,*)
            write(*,*)'ipopfix (simcon) must be set to 1'
     -       //'  in a distrib-only run'
            write(*,*)'(need to use a pop. data input file )'
            stop 1
          end if
        end do
        open(2,file=adjustl(parmpath//'consume.prm'))
        read(2,*)
        read(2,*)nhrd
c read names of herds
          do nscn=1,nhrd
            read(2,*)hbname(nscn)
          end do
        close(2)
      end if

      if(idistrd.ne.1)then
c initialize plant growth model parameters, then species, in that order only
        if(iomsg.eq.1)write(*,*)'Calling plinit '
        call plinit

c zero out all state variables and species
        call zstate

c initialize woody biomass
c initialize woody species composition and populations
        if(nfacet.ge.2)then
           if(iomsg.eq.1)write(*,*)'Calling wdinit and wbinit '
           call wdinit
           call wbinit
        end if

c initialize herb biomass - veg map must be stored in vegtype in mapdata
c initialize herb species comps by veg type here too
c call after wdinit so facet covers defines
        if(iomsg.eq.1)write(*,*)'Calling hbinit'
        call hbinit



c init soil available N - do this after plant N initialized
        call initsoiln


c check tree and shrub cover values
        call chkcover

c initialize response parameters
        call fireresp(1,0)
c F4: initialise the prescribed-fire action engine (gated; off => never called)
        if(ifiremgmt.eq.1)call firemgmt(1)
c burden: initialise the un-modeled mortality/fecundity engine (gated; off => never called)
        if(iburden.eq.1)call burden(1)
c
c call popdatinit unless no herbivores  - do before enbudgt as need pagsx
c -write output file headers, set initial pop. numbers
        if(nspcon.gt.0)then
c population data on animal population data file, init. cond.
          if(iomsg.eq.1)write(*,*)'Calling popdatin and popread'
          call popdatin
          call popread(1)
c parameters for population model
          if(iomsg.eq.1)write(*,*)'Calling popinage '
          call popinage
          n=sum(ipopfix)
          if(n.lt.nspcon)then
c initialize transfer model
            if(iomsg.eq.1)write(*,*)'Calling transpop init'
            call transpop(1)
c initialize culling model
            if(iomsg.eq.1)write(*,*)'Calling cullpopage init'
            call cullpopage(1)
c initialize immigration/emmigration
            if(iomsg.eq.1)write(*,*)'Calling immigrat init'
              call immigrat(1)
            end if
          end if
c initialize migration - only after pop. sizes
c even if no pop model, may still move data-based animals in/out
          if(nspcon.gt.0)then
            if(iomsg.eq.1)write(*,*)'Calling outmigrate init'
            call outmigrate(1)
          end if


c
c initialize consumer (herbivory) model
        if(nspcon.gt.0)then
c parameters for animal distribution
          if(iomsg.eq.1)write(*,*)'Calling distrib init'
          call distrib(1,0,0)
c parameters for consume, enbudgt
          if(iomsg.eq.1)write(*,*)'Calling consume init '          
          call consume(1,0,0,0,0)
          if(iomsg.eq.1)write(*,*)'Calling enbudgt init '
          call enbudgt(1,0,0)
        end if

      end if

      if(idistrd.ne.1)then

c initialize pastoral model
        if(ipmodl.eq.1)then
          if(iomsg.eq.1)write(*,*)'Calling pastinit '
          call pastinit(nspcon,mstrt,simkm2)
        end if
c initialize the predator model
        if(ipredmodl.ge.1)then
          if(iomsg.eq.1)write(*,*)'Calling predpreydist for init'
          call predpreydist(1)
        end if
        if(ipredmodl.eq.1.or.ipredmodl.eq.3)then
          if(iomsg.eq.1)write(*,*)'Calling predator for init'
          call predator(1)
        end if
 
      end if

c initialize min and max image outputs
      call imageminmaxinit



c special case if istatesv=4 then get options from a parameter file
c use to write an intermediary statesv output file at specified time
      if(istatesv.eq.4)then
        istatesvmid=1
        open(2,file=adjustl(parmpath//'statesv.prm'))
        read(2,*)istatesv
        read(2,*)nmidstateyr,nmidstatemon
        close(2)
      else
        istatesvmid=0
      end if

c override all initial conditions with data from a statesv file
      if(istatesv.eq.2.or.istatesv.eq.3.or.istatesv.eq.5)then
        if(iomsg.eq.1)write(*,*)'Calling staterd '

        call staterd

c MBC2026 S52 (notes/60) -- Task A. staterd overwrites the state variables that
c hbinit (:300) and initsoiln (:305) already used to DERIVE other quantities,
c and nothing recomputed those. Resync them against the restored state before
c the run starts. See stateresync in Statesv.f for what is and is not covered.
        call stateresync

c MBC2026 C-19 (M-262): the saved run's facet covers, now that the woody
c parameters are read. For one cell at a time: swap the saved run's woody bins
c in, compute its covers as the run does (wdszcl, woodycvr), keep them, swap
c the map's bins back. wdszcl writes only npsize; woodycvr writes the cover
c arrays, their canopy-cover and root-zone copies, and zeroes cancovsp. The
c loop below recomputes all of these for every subarea with subcvr>0 from the
c map's plants (npsize in every slot the map fills, the only slots woodycvr
c reads), so nothing of the saved run's bins leaks.
        if(istatesv.eq.5)then
c istatesv=5 asked for in statesv.prm (the istatesv=4 path) skips the first
c pass, so the saved run's bins were never kept: stop rather than fit the soil
c to the wrong covers
          if(.not.allocated(tnumsv5))then
            write(*,*)
            write(*,*)'istatesv = 5 from statesv.prm: the saved run''s'
            write(*,*)'woody bins were not read at the first pass. Run stopped.'
            stop 1
          end if
          allocate(wcvsv5(nsubx,nareat),scvsv5(nsubx,nareat))
          wcvsv5=0.
          scvsv5=0.
          do ksva=1,nareat
            call stswap5(ksva,nspsv5,tnumsv5,wdszsv5)
            call wdszcl(ksva)
            do ksvb=1,nsubar
              if(subcvr(ksvb,ksva).gt.0.)then
                call woodycvr(ksvb,ksva)
                wcvsv5(ksvb,ksva)=wdcvr(ksvb,ksva)
                scvsv5(ksvb,ksva)=shcvr(ksvb,ksva)
              end if
            end do
            call stswap5(ksva,nspsv5,tnumsv5,wdszsv5)
          end do
        end if

        do narea=1,nareat
          call wdszcl(narea) 
          do nsub=1,nsubar
            if(subcvr(nsub,narea).gt.0.)then

c MBC2026 C-19 (M-262): the old cover is the saved run's (above), not the cold
c initialisation's, which is what wdcvr and shcvr held here before C-19
              if(istatesv.eq.5)then
                wcv0=wcvsv5(nsub,narea)
                scv0=scvsv5(nsub,narea)
              end if

              call woodycvr(nsub,narea)

              if(istatesv.eq.5)then
                call stateadjst(nsub,narea,wcv0,scv0,wdcvr(nsub,narea),
     -          shcvr(nsub,narea))
              end if

            end if
          end do
        end do
c MBC2026 C-13b (notes/248): a format-3 file's woody covers (section 9)
c replace the covers just recomputed, so the run starts with the covers the
c writing run last computed; not for istatesv=5 (its plants are the maps')
        if(isvxv.eq.3.and.istatesv.ne.5)call svxcv
c MBC2026 C-19 (M-262): the saved bins and covers are used; free them
        if(allocated(tnumsv5))deallocate(nspsv5,tnumsv5,wdszsv5)
        if(allocated(wcvsv5))deallocate(wcvsv5,scvsv5)
      end if

 
 
c calculate an initial herbivore distribution
      if(idistrd.ne.1)then
        if(nspcon.gt.0)then
          call distrib(0,0,0)
        end if

      end if

c calculate how many grid cells each plant species occurs in, for
c taking system averages on outputs
      call plcells(nareat,nsubar,nfacet,nspmx,nptyp)


c Open output files and write headers - do after params read-in
      call fileopen
c MBC2026 A-8L (notes/143): herd ledger (herdledger.out), output only
      call herdldg(1)
c MBC2026 A-13 (notes/153): carbon ledger (ledger_c.out), output only,
c opt-in: on only if ledger.prm is in the parameter folder (ledger.f)
      call lgcini
c MBC2026 A-LOC (notes/147): decimals still read correctly after initialisation
      call numlocchk('the end of initialisation',0,0)

 
 
      write(*,*)
      write(*,*)'                              Savanna is Running '

 
      write(*,*)
      write(*,*)
      if(nareas.gt.1000)then
        write(*,401)
401     format(15x,'     Week  Month    Year Months-total ')
      else
        write(*,402)
402     format(21x,'      Month    Year Months-total ')
      end if

      write(*,*)
 
 
      nfire=1
c MBC2026 A-6 (notes/140, M-176): a scheduled fire burns only when its date
c equals the current month, and the cursor advances only then, so a run that
c starts after the first scheduled fire never burned any. Move the cursor past
c the fires dated before the first month. Here nyear/month are still the start
c (Init.f:167-168), after staterd, and on every run of a batch (label 1000
c re-runs init). Scheduled mode only; annual fires (iannfire=1) unchanged.
c The loop stops at the first fire not before the start, so it advances the
c cursor as the monthly test would even where the order check (Mapdata.f,
c spatial only) has not run.
      nfskip=0
      if(iannfire.eq.0)then
        do nfsk=1,nfires
          if(nfyear(nfsk).lt.nyear.or.(nfyear(nfsk).eq.nyear.and.
     -       nfmnth(nfsk).lt.month))then
            nfskip=nfskip+1
          else
            exit
          end if
        end do
        nfire=nfskip+1
        if(nfskip.gt.0)write(*,*)'Fire schedule: skipped ',nfskip,
     -   ' scheduled fire(s) dated before the start month ',month,nyear
      end if
      nfyri=nyear
      iend=mstrt+nmnths-1
      month=month-1
      iprmon=0

      do 1 mtime=mstrt,iend
        month=month+1
        iprmon=iprmon+1
        if(month.eq.13)then
          month=1
          nyear=nyear+1
        end if
        mtot=mtime-mstrt+1
c MBC2026 A-LOC (notes/147): decimals still read correctly, before this month's reads
        call numlocchk('the start of the month',month,nyear)
c MBC2026 A-8L (notes/143): herd ledger, output only: start of the month
        call herdldg(2)
        write(*,100)month,nyear,mtot
100     format('+',29x,i2,4x,i4,5x,i4,4x,3(1x,f6.0),1x,f5.0,2(2x,f4.2))
c        write(*,*) 

c read animal population data at beginning of month
c if any population is using data, and data is not constant(ihdens>0)
        if(nspcon.gt.0)then
          n=sum(ipopfix)
c MBC2026 A-16 (notes/158, M-068): parentheses only; this is how Fortran has
c always evaluated the line (.and. before .or.): read monthly data when some
c herd is pinned, and annual data (ipopin=2) every month even when no herd is.
c The register (M-068) thinks the intent may have been
c n.gt.0.and.(ipopin.eq.1.or.ipopin.eq.2). Behaviour unchanged, for the owner.
          if((n.gt.0.and.ipopin.eq.1).or.ipopin.eq.2)then
            call popread(0)
          end if
        end if

c call migrate
        n=sum(migrate)
        if(n.gt.0)then
          call outmigrate(0)
        end if

c if distrib run only - call it once a month, as if end of month (ntim=4)
        if(idistrd.eq.1)then
          nimgsv=nimgsv+1
          call distrib(0,4,0)
c MBC2026 S49 (notes/55): ARITY -- imagesv1 is `subroutine imagesv1(ntim)`
c (IMAGES.F:255) and ntim is read at IMAGES.F:483 under imgweek==1, but this call
c passed nothing. The comment just above states the intent ("as if end of month
c (ntim=4)"), and the twin Svland.f:1361 passes ntim. Dead: idistrd=0 in the deck.
          call imagesv1(4)
          go to 8002
        end if
c
c check if time to turn random weather on
        if(nyear.eq.nyranwth.and.month.eq.nmranwth)then
          iranw=1
          write(*,*) 
          write(*,*)'                 Begin random weather ',
     -      nyear,month
          write(*,*)
          write(*,*) 
        end if


c a new year or the first month of the simulation
c A year of monthly weather is read in annually from the ascii files
c Unless random weather, then data are re-read monthly below
        if(mtime.eq.mstrt.or.month.eq.1)then
          if(iranw.eq.0)then
            call yrweath
c Random weather for the year
          elseif(iranw.eq.1)then
           call ranweath(0,old)
          end if
c MBC2021
          yppt=0.
          ypet=0.
          if(iblockout.eq.1)yppt_blk=0.
          if(iblockout.eq.1)ypet_blk=0.

        end if

c initialize moving average precips based on main base station data
c MBC2026 C-13 (notes/218): not when a format-2 state file restored them
        if(mtime.eq.mstrt.and.isvxcl.eq.0)then
          p12=0.
          do m=1,12
            p12=p12+pptmon(m)
          end do  
          p3=0.
          do m=month,month-2,-1
            mm=m
            if(mm.le.0)mm=mm+12
            p3=p3+pptmon(mm)
          end do  
          do narea=1,nareat
            ppt12m(narea)=p12
            ppt3m(narea)=p3
          end do  
        end if



c Precipitation is same everywhere
        if(iwthr.eq.1)then
          do narea=1,nareat
            ppt(narea)=pptmon(month)
            if(ppt(narea).lt.0.)ppt(narea)=0.
          end do  
c or is calculated using spatial interpolation
        else if(iwthr.eq.2.or.iwthr.eq.3.or.iwthr.eq.5)then
          call pptinter

c or is calculated from an input monthly "precipitation 
c lapse rate" from the difference between the elevation of
c the cell and the main weather station elevation
        else if(iwthr.eq.4)then
         do narea=1,nareat
          elevatn = float(elev(narea))
          edif = elevatn - trelev
          ppt(narea) = pptmon(month) + (pptelev_slp(month)*
     - edif)
          if(ppt(narea).lt.0)ppt(narea)=0.
         end do  
        end if

c temperature - use main base, or interpolate
        if(itemper.eq.2)then
          call tmpinter
        end if

c initialize temperatures in grid-cells
        if(mtime.eq.mstrt)then
          do narea=1,nareat
            if(nstp(1,narea).gt.0)then
               call temperatures(narea,1)
            end if
          end do
        end if


c Veg mgmt
       if(ivegmgmt.ge.1)then
         do narea=1,nareat
           if(nstp(1,narea).ne.0)then
c irrigate
             call vegmgmt(narea,0,0,0,1,ppt(narea))
c fertilize
             if(lgc_on.ne.0)call lgcopn(22,narea,1,0)
             call vegmgmt(narea,0,0,0,2,0.)
             if(lgc_on.ne.0)call lgccls(22)
           end if
         end do
       end if

c Fires-
c  determine if a fire month
c  nfire is the index of the next fire
        ifire=0
c MBC2026 A-6 (notes/140): in scheduled mode only entries 1..nfires can burn,
c so entries left in mapprm beyond nfires never do and nfyear is not read past
c the schedule (nested, since Fortran need not short-circuit .and.).
        ifsched=0
        if(iannfire.eq.1.or.nfire.le.nfires)then
          if(nyear.eq.nfyear(nfire).and.month.eq.nfmnth(nfire))ifsched=1
        end if
        if(ifiref.eq.1.and.ifsched.eq.1.and.ifirespread.eq.1)then
          write(*,*)
          write(*,450)month,nyear
450       format('+',28x,'Fire - ',i2,1x,i4)
          write(*,*)
          ifire=1
          idflg=0
c spatial fire map
          if(ispatial.eq.1)then
            if(iomsg.eq.1)write(*,*)'Opening fire map ',nfire
            call mapread(firefl(nfire))
            nsbf=0
            do narea=1,nareat
              nfsevr(narea)=int(rarray(narea))
              if(nfsevr(narea).gt.0)then
                nf=nfpnt(nfdiag,1,narea)
                if(nf.eq.nldiag)idflg=nfsevr(narea)
                nsbf=nsbf+1
              end if
            end do  
c non-spatial, use data in nonspatlfire
          else
            nfsevr(1)=nonspatlfire(nfire)
          end if

          if(ifirespread.eq.1)then
c scheduled fires
            if(iannfire.eq.0)then
              nfire=nfire+1
c annual fires
            else
              nfire=1
              nfyear(nfire)=nyear+1
            end if
          end if
  
          open(2,file=adjustl(outpath//'dlocs.out'),position='append')
          if(idflg.ge.1)write(2,*)'Diagnostic location burned w '
     -    ,'severity ',idflg
          if(idflg.eq.0)write(2,*)'Diagnostic location not burned '
          fb=float(nsbf)/float(nareat)
          write(2,*)'Fraction burnt on all cells ',fb
          close(2)

        end if
 
 
c call savanna main model routine
        call svland

c call animal population and/or pastoral models
c calling order - cull or pastoral first, make decisions based on conditions
c at start of month, do removals etc.
c then popul model is based on the managed/changed population
        if(ipmodl.eq.1)then
          call pastcall(month,nyear)
        end if
 
c branch here if distrib-only run
8002    continue

c animal population model,
        if(nspcon.gt.0)then
c call pop model
          call popdage
c call transfer model
          call transpop(0)
c call immigrate
          n=sum(immigrate)
          if(n.gt.0)then
            call immigrat(0)
          end if
c mortality-induced change in mean pop. body weight
          call delwtdth(nspcon)
c output
          if(iprmon.eq.dtpmon)then
            call popout
          end if

        end if



c once a year
c recalculate how many grid cells each plant species occurs in, for
c taking system averages on outputs
      if(month.eq.12)then
        call plcells(nareat,nsubar,nfacet,nspmx,nptyp)
      end if

c assess prey density in predator ranges and write to file
        if(ipredmodl.ge.1)then
          call predpreydist(0)
        end if
c call predator model monthly
        if(ipredmodl.eq.1.or.ipredmodl.eq.3)then
          call predator(0)
        end if
 
c reset monthly printing counter
        if(iprmon.eq.dtpmon)then
          iprmon=0
        end if

        if(istatesvmid.eq.1)then                     
          if(nyear.eq.nmidstateyr.and.month.eq.nmidstatemon)then
            call statesv(1)
          end if
        end if

c MBC2026 A-8L (notes/143): herd ledger, output only: end of the month, after
c every routine that changes herd numbers (predator runs after popout above)
        call herdldg(0)

1     continue
 
c write max and mins of variables to header files for image output
      if(imgsav.eq.1)call imagehdr(1)
      if(nfgimg.eq.1)call imagehdr(2)
      if(imgcon.ne.0)call imagehdr(3)
      if(imgfire.eq.1)call imagehdr(4)
      if(imgfire.eq.1.and.ifiremod.eq.4)call imagehdr(6)
      if(imgplnt.eq.1)call imagehdr(5)
 
 
c pastoralism submodel
 
c pastoral model output
      if(ipmodl.eq.1)then
        if(multitype.eq.0)then
          call pastsum(0,0)
        else 
          if(numrun.eq.1)call pastsum(0,nrun)
          if(numrun.gt.1)call pastsum(1,nrun)
        end if
      end if
 
 
      write(*,*)
      write(*,*)'                                     Done! '
 

c system time 
c standard Fortran (replaces Lahey-specific 'call timer')
      call systime(ntimer1)
c microsoft powerstation version
c      call gettim(ihr,imin,isec,iless)
c      ntimer1=(ihr*3600+imin*60+isec)*100 + ihless  
 
      ntime=ntimer1-ntimer0
c if time2 < time1, went past midnight 
      if(ntime.lt.0)then
        ntime=ntimer1+(86400*100)-ntimer0
      end if
      secs=float(ntime)/100.

      write(*,*)'                       Elapsed Time (seconds) ',secs
      open(2,file=adjustl(outpath//'runtime.out'))
      write(2,*)secs,' seconds total elapsed'
      write(2,*)secs/60,' minutes total'
      write(2,*)secs/3600,' hours total'
      write(2,*)
      write(2,*)(secs/60)/(float(nmnths)/12.),' minutes per year '
      write(2,*)secs/float(nmnths),' seconds per month '
      write(2,*)
      write(2,*)nmnths,' months simulated '
      write(2,*)nareas ,' grid-cells simulated '
      x=secs/(float(nareas)*float(nmnths))
      write(2,*)x ,' seconds per grid-cell per month '
      write(2,*)

      if(idifferr.gt.0)then
        ntot=nareas*nfacet*3*nmnths*4*7*niterdiff
        fr=float(idifferr)/float(ntot)
        if(fr.gt..2)then
          write(*,*)
          write(*,*)'Soil water diffusion amounts exceeded >90% '
     -    //'available >20% of the time '
          write(*,*)idifferr,'times out of ',ntot,' fraction is - ',fr
          write(*,*)'Due to thin layers or too large dt'
          write(*,*)'Try increasing niterdiff in simcon '
        end if
      end if

c     write(2,*)'Distrib Consume Enbudgt Dietpac  (Seconds in each)'
c     write(2,*)itimdistrib/100,itimconsume/100,itimenbudgt/100,itimdietpatc/100

      close(2)

c close all files but standard IO (5-6), the multi-run data and output files (75,79),
c the Interacter files(40-41), the image files (60-63, some problem, just write over top)
c the debug file (39)
      do nfile=1,95
        if(nfile.ne.6.and.nfile.ne.5.and.nfile.ne.75.and.nfile.ne.79.
     -   and.nfile.ne.80.and.nfile.ne.40.and.
     -   nfile.ne.41.and.nfile.ne.42.and.nfile.ne.61.and.nfile.ne.62.
     -   and.nfile.ne.63.and.nfile.ne.39)then
           close(nfile)
        end if
      end do  
 

c return to start for a new run

      if(multitype.gt.0)then
        if(numrun.lt.numruntot)then
          go to 1000
        else
          stop
        end if
      end if


c save all states to a file at end of run
c      if(istatesv.eq.1.or.istatesv.eq.3.or.istatesv.eq.5)call statesv(0)
       if(istatesv.eq.1.or.istatesv.eq.3.or.istatesv.eq.5)
     -call statesv(0)


c woodysizeclass dump (for TEMBO)
       call wdysizesdump
      

      end

