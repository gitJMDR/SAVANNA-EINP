      subroutine init
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'grdvar4.inc'
      include 'grdvar6.inc'
      include 'grdvar7.inc'
      include 'templit.inc'
      include 'slprm.inc'
      include 'state.inc'
      include 'cvars.inc'
      include 'imgmx.inc'
      include 'csom.inc'
      include 'sysacc.inc'
      include 'names.inc'
      include 'species.inc'
      include 'plprm.inc'
      include 'snwprm.inc'
      include 'faccum.inc'
      include 'filenam.inc'
      include 'baseppt.inc'
      include 'ndvigr.inc'
      include 'pathname.inc'
      include 'sparfx.inc'
      include 'intercep.inc'
      include 'landhydr.inc'
      include 'vegmgmt.inc'
      include 'pptintdom.inc'
      include 'geotherm.inc'
      include 'pptwk.inc'
      include 'sppmix.inc'
      include 'blockout.inc'

      include 'fireburn.inc'
      include 'burden.inc'
      include 'place.inc'
      include 'encroach.inc'
      include 'suckprm.inc'
      include 'funcresp.inc'
      include 'simcon.inc'
      

      include 'plfile.inc'
      integer old(10),pseed(10)
      integer nsoiltp(nsoilx)
      character*5 stnname

      integer nunitout(10)

      real sks(11),psiss(11),bsetas(11)

      common/climchg/pptchg(12),tmnchg(12),tmxchg(12),iclimchg

      data sks /34.68,29.85,9.86,2.15,2.17,2.17,1.05,1.24,1.67,
     -            0.80,0.77/
      data psiss /-7.2, -5.4, -12.5,-42.6,-26.3,-16.5,-20.8,-33.6,
     -            -9.0, -26.8,-22.9/
      data bsetas/3.42,4.32,4.82,5.32,5.32,6.95,8.24,8.35,10.57,
     -              10.40,11.48/




c read simulation control parameters
      if(iomsg.eq.1)write(*,*)'Reading simcon.prm '
      iblockout=0
      burnwind=0.
      fbbulk=8000.
      ifiremgmt=0
      burnfmdead=0.
      iburden=0
      iprfpl=0
      iencroach=0
      dispfac=0.
c D-157: shrub clonal spread. Default 0 => Layer B (the Wdestab shrub term AND
c the shrub half of the D-155 slot persistence in Treepop) is a byte-exact
c no-op, so an existing deck that does not mention dispfacsh runs unchanged.
      dispfacsh=0.
c D-164 (notes/111): per-species multiplier on whichever clonal-spread anchor a
c species' guild uses. Default 1 for EVERY plant type => the arithmetic in
c Wdestab is exactly the pre-D-164 expression and any deck that omits dispfacsp
c runs byte-identically. See encroach.inc for why this is a multiplier on the
c anchor rather than a redefinition of dispfac itself.
      dispfacsp=1.
      isuckmodl=0
      ifuncresp=0
      open(2,file=adjustl(parmpath//'simcon.prm'))
      read(2,nml=simcon)
      close(2)

c F-46, notes/385: iprfpl (place.inc) is 0 or 1; and 1 would do nothing,
c and say nothing, in a run that never reads the weights for place.
      if(iprfpl.ne.0.and.iprfpl.ne.1)then
        write(*,*)'ERROR: simcon.prm has iprfpl =',iprfpl
        write(*,*)'It must be 0 (off) or 1 (weights for place).'
        stop 1
      end if
      if(iprfpl.eq.1.and.(idistrd.eq.1.or.nspcon.eq.0))then
        write(*,*)'ERROR: simcon.prm has iprfpl = 1 (weights for place),'
        write(*,*)'but this run would never read them: it is a run of'
        write(*,*)'distribution alone (idistrd = 1) or has no herds'
        write(*,*)'(nspcon = 0). Set iprfpl = 0.'
        stop 1
      end if

c D-164 validity check. A negative multiplier would silently subtract from
c establishment; there is no meaningful reading of it, so fail loudly and name
c the offending plant type rather than propagating it into a 30-year run.
      do n=1,nsptx
        if(dispfacsp(n).lt.0.)then
          write(*,*)
          write(*,*)' simcon.prm: dispfacsp(',n,') = ',dispfacsp(n)
          write(*,*)' dispfacsp is a per-species multiplier on the clonal-'
          write(*,*)' spread anchor rate (dispfac for trees, dispfacsh for'
          write(*,*)' shrubs) and must be >= 0.  1 = the anchor rate itself.'
          stop 1
        end if
      end do

c MBC2026 A-9 (notes/144, M-339): with iwthr=3 pptinter adds each station's
c precipitation in its general branch and again in its iwthr=3 branch, so cell
c precipitation is about doubled (iwthr 2 and 5 add it once). Fenced, not
c repaired.
      if(iwthr.eq.3)then
        write(*,'(a,i0,2a)')' ERROR: simcon.prm: iwthr = ',iwthr,
     -    ' is disabled: this option double-counts base-station',
     -    ' precipitation (review finding M-339, notes/144).'
        write(*,*)' Use iwthr = 1, 2, 4 or 5.'
        stop 1
      end if

      dtdays=365./(12.*float(ndtmn))

      if(ndtmn.ne.4)then
        write(*,*)'At present, only acceptable value of dtmn is 4 '
        stop 1
      end if

      if(idistrd.eq.1)then
        write(*,*)
        write(*,*)'                         This is a distrib-only run '
      end if

c statesv file pathname
      statesvpath=adjustr(statesvpath)

        
 
c check imgmon spacing
      nfm=0
      do 81 m=1,12
        if(imgmon(m).eq.1.and.nfm.eq.0)nfm=m
81    continue
      msv=nfm 
      incrl=0
      do m=nfm+1,24
        mon=m
        if(mon.gt.12)mon=m-12
        if(imgmon(mon).eq.1)then
          incr=m-msv
          msv=m
          if(incrl.ne.0.and.incr.ne.incrl)then
            write(*,*)'Months saved on images must be evenly spaced. '
            write(*,*)' - see imgmon parameter on simcon.prm '
            stop 1
          end if
          incrl=incr
        end if
      end do  


c check nspdiag, mondiet
      if(nspcon.gt.0)then
        do n=1,4
          if(nscdia(n).gt.nspcon)then
            write(*,*)'index for nsdcia ',n,'>number of consumers '
            stop 1
          end if
        end do
        do n=1,2
          if(maccumcon(mondietout(n)).eq.0)then
            write(*,*)'maccumcon flag ne. 1 for month set on mondietout'
            write(*,*)n,mondietout(n),maccumcon(mondietout(n))
            stop 1
          end if
        end do
      end if
 
      do i=1,4
        if(nscdia(i).gt.nspcon)nscdia(i)=nspcon
      end do


      month=mstrt
      nyear=nystrt
 
c read in plant model file names
      if(iomsg.eq.1)write(*,*)'reading plfile.prm'
      open(2,file=adjustl(parmpath//'plfile.prm'))
      read(2,nml=plfile)
      if(iomsg.eq.1)write(*,*)nptyp,' plant types specif on plfile.prm'
      if(nptyp.gt.nsptx)then
        write(*,*)'nptyp on plfile.prm is > nsptx in arraysiz.inc'
        write(*,*)nptyp,nsptx
        write(*,*)'stopping'
        stop 1
      end if
      if(nptyp.gt.24)then
c MBC2026 S52 (notes/60): the guard tests nptyp but the message named and
c printed nspmx, sending anyone who hit it to the wrong parameter. The stop
c itself was always correct. Latent: the deck ships nptyp=15.
        write(*,*)'nptyp is > 24 dimension of arrays in sysacc.inc'
        write(*,*)nptyp,nsptx
        write(*,*)'stopping'
        stop 1
      end if

      if(nspmx.gt.nsppx)then
        write(*,*)'nspmx on plfile.prm > nspptx in arraysiz.inc '
        write(*,*)'stopping'
        stop 1
      end if
      close(2)

c need baselat off of weather file now, before calling mapdata
c get lapse rate, humidity, solar radiation, co2 for main base station,
c storm number vs monthly ppt relationship
      if(iomsg.eq.1)write(*,*)'Opening weather param file '
      open(2,file=adjustl(parmpath//mwthfile))
      read(2,*)trelev
      read(2,*)(tlapsd(m),m=1,12)
      read(2,*)(tlapsn(m),m=1,12)
      read(2,*)baselat
      read(2,*)yshift
      read(2,*)relh
      read(2,*)wind
      read(2,*)nregmin,rsqmin,slpmin
      read(2,*)nptinter,npower
      read(2,*)distmax
      read(2,*)pptelev_slp
      read(2,*)iradcalc
      read(2,*)irad0calc
      read(2,*)radgl
      if(radgl(1).le.0..and.iradcalc.eq.0)then
        write(*,*)'Error - iradcalc=0 yet radgl <0 on weather.prm '
        stop 1
      end if
      read(2,*)co2ppm
      read(2,*)ipetcalc
      read(2,*)ptcoef
      read(2,*)penveght
      if(ipetcalc.eq.1.and.(ptcoef.lt.0.or.ptcoef.gt.1.))then
         write(*,*)'Check priestly-taylor coeff in weather.prm,  '
         write(*,*)'should be a value like .025 -Press enter '
         read(*,*)
         stop 1
      end if
      read(2,*)strmn(1),strmn(2)
      read(2,*)(tminavg(i),i=1,12)
      read(2,*)(tmaxavg(i),i=1,12)
      read(2,*)(pptavg(i),i=1,12)
      close(2)


c read in all map data now - do this only after simul window is defined
      call mapdata

c load per-block output areas of interest (only if enabled)
      if(iblockout.eq.1)call blockout_init
 
c option to use ndvi maps to drive model
      if(iomsg.eq.1)write(*,*)'opening ndvifile.dat'
      open(38,file=adjustl(parmpath//'ndvifile.dat'))
      read(38,*)ndvigrn
      if(ndvigrn.eq.1)then
        read(38,*)ndvm1,ndvy1
        read(38,*)ndvm2,ndvy2
        read(38,*)grndvi0,grndvi1
      else
        close(38)
      end if


c check if random weather to begin at start of run
      if(mstrt.eq.nmranwth.and.nystrt.eq.nyranwth)then
        iranw=1
      else
        iranw=0
      end if


c initialize random number generator uniquely among runs
      if(iseed.eq.0)then
c general sequence
        dum=rand(1)
c sequence for weather
        dumw=randseq(1,pseed,old)
        call ranweath(1,old)

c or initialize it the same among runs
      else
        if(iseed.eq.1)then
          write(*,*)'Set iseed>1 '
          stop 1
        end if
c general sequence
        dum=rand(iseed)
c sequence for weather
        dumw=randseq(iseed,pseed,old)
        call ranweath(1,old)
      end if


c open weather files, remain open
      if(iomsg.eq.1)write(*,*)'Opening main weather file '
      open(1,file=adjustl(parmpath//wthfile),err=1200)
      go to 1201
1200  write(*,*)'Error opening weather file = ',wthfile
      stop 1
1201  continue
c check first year on main weather file 
      read(1,*)stnname,nfrst
      backspace(1)


      if(nyear.lt.nfrst)then
          write(*,*)'First year on main base weather file = ',nfrst
          write(*,*)' > 1st year specified for simulation' ,nyear
          stop 1
      end if

      if(nyear.gt.nfrst)then
         write(*,*)'First year of simulation > first year on main base'
         write(*,*)' weather file, skipping ahead on weather file'
         do n=nfrst,nyear-1
           read(1,*)
           read(1,*)
           read(1,*)
         end do
       end if

c determine how many years are on the weather file, 3 lines per year
      nywthfile=0
1207  read(1,*,end=1208,err=1209)stnname,ny
      read(1,*)
      read(1,*)
      nywthfile=nywthfile+1
      go to 1207
1209  write(*,*)'Error reading main base weather file while checking'
      write(*,*)'it for number of years '
      stop 1
1208  continue
      rewind(1)
       

      if(iwthr.eq.2.or.iwthr.eq.3.or.iwthr.eq.5)then


c read in weather station info
        if(iomsg.eq.1)write(*,*)'Opening weather base station data file'
        open(9,file=adjustl(parmpath//bdatfile))
        read(9,*)nbasest
        if(nbasest.gt.nbasemx)then
          write(*,*)'Number of base stations >',nbasemx
          write(*,*)'this is presently the max limit'
          write(*,*)'see pptinter routine '
          stop 1
        end if
        if(iwthr.eq.2.or.iwthr.eq.3.or.iwthr.eq.5)then
          if(ipptdomain.eq.1)then
            do n=1,nbasest
              read(9,*)ndum,bselev(n),bseast(n),bsnorth(n),npptdstn(n)
              npptdom=max0(npptdom,npptdstn(n))
            end do
          else
            do n=1,nbasest
              read(9,*)ndum,bselev(n),bseast(n),bsnorth(n)
            end do
            npptdom=1
            npptdstn=1
          end if            
        end if

        close(9)

c read in XY of precip domain centers
        if(ipptdomain.eq.1)then
          open(9,file=adjustl(parmpath//'pptdomainxy.dat'))
          read(9,*)n
          do i=1,n
            read(9,*)idum,domctrx(i),domctry(i)
          end do
          close(9)
        end if

c open multi station weather file
        if(bpptfile.eq.'None'.or.bpptfile.eq.'NONE'.or.bpptfile.eq.
     -  'none'.or.bpptfile.eq.'   ')then
           write(*,*)'Base precip file =',bpptfile,'but iwthr=',iwthr
           stop 1
        end if

        if(iomsg.eq.1)write(*,*)'Opening multistation weather data file'
        open(unit=4,file=adjustl(parmpath//bpptfile))
        read(4,*)stnname,nfrstb
        rewind(4)

        if(nyear.lt.nfrstb)then
           write(*,*)'First year on multi stn weath file ', nfrstb,
     -     ' > 1st year specified for simulation ',nyear
           stop 1
        end if


c determine how many years on the multi stn file and 
c see if it equals number on main base weather file
        nybwthfile=0
1210    continue        
          do n=1,nbasest
            read(4,*,end=1211,err=1211)stnname,ny
            if(itemper.eq.2)then
              read(4,*)
              read(4,*)
            end if
          end do
          nybwthfile=nybwthfile+1
        go to 1210
1211    continue
        rewind(4)
        if(nybwthfile.ne.nywthfile)then
          write(*,*)'Number of years on main base weather file and '
          write(*,*)'multistation weather file are not equal '
          write(*,*)'Nmain and Nmulti=', nywthfile,nybwthfile
          stop 1
        end if

c skip ahead on multistn file if necessary
        if(nyear.gt.nfrstb)then
          write(*,*)'First year of simulation > first year on multi stn'
          write(*,*)' weather file - ' 
          write(*,*)' skipping ahead on muti stn weath file'
          do ny=nfrstb,nyear-1
            do nb=1,nbasest
              read(4,*)
              if(itemper.eq.2)then
                read(4,*)
                read(4,*)
              end if
            end do
          end do
        end if




c read monthly precip surface map names
c for each surface map there must be a corresponding file with the
c base station values on that surface
        if(iwthr.eq.3.or.iwthr.eq.5)then
          open(9,file=adjustl(parmpath//'pptsurf.dat'))
          do m=1,12
            read(9,*)ndum,pptsurfmap(m),pptsurfdat(m) 
          end do
          close(9)
c read data for first month of run
          open(9,file=adjustl(parmpath//pptsurfdat(month)))
          read(9,*)ndum
          if(ndum.ne.nbasest)then
            write(*,*)'number of stations on ',pptsurfdat(month),
     -       'not equal number of stations on base station file'
          end if
          do is=1,nbasest
            read(9,*)ndum,bspptsurf(is)
          end do
          close(9)
          if(iomsg.eq.1)write(*,*)'Opening precip surface map'
          call mapread(pptsurfmap(month))
          iflg=0
          do narea=1,nareat
            pptsurf(narea)=nint(rarray(narea))
            if(rarray(narea).lt.1.)iflg=1
          end do  
          if(iflg.eq.1)then
            write(*,*)'Precip surface map data must consist of'
     -        //' values that are >1.0 (ie. scale them to be stored as'
     -        //' positive integers)'
            stop 1
          end if

        end if

c read pptregress data if using that option - (to fill in missing base station data)
        if(iomsg.eq.1)write(*,*)'Opening pptregr.dat'
        open(9,file=adjustl(parmpath//'pptregr.dat'))
        read(9,*)ipptregr
        if(ipptregr.gt.0)then
          do n=1,nbasest
            read(9,*)nyrdum,(pptregslp(n,m),m=1,12)
            read(9,*)nyrdum,(pptregint(n,m),m=1,12)
          end do
        end if
        close(9)

      end if
c
c advance to start year on weather files, 
c unless using random weather from the start
      if(nyear.gt.nfrst.and.iranw.eq.0)then
        nskip=nyear-nfrst
        write(*,*)
        write(*,457)nskip
        write(*,*)
457     format(13x,'         Skipping ',i3,' years on weather files ')
        do n=1,nskip
          call yrweath
        end do  
      end if


      if(iomsg.eq.1)write(*,*)'Opening climchg.prm' 
      open(2,file=adjustl(parmpath//'climchg.prm'))
      read(2,*)iclimchg
      if(iclimchg.eq.1)then
        read(2,*)pptchg
        read(2,*)tmnchg
        read(2,*)tmxchg
        do m=1,12
c MBC2026 S52 (notes/60): pptchg is a MULTIPLIER -- YRWEATH.F:141 and :151,
c the two sites that apply it to the actual weather stream, both use
c *pptchg(m). This site treated it as a fractional delta, so a pptchg of 1.1
c scaled the long-term average by 2.1 instead of 1.1. Latent: iclimchg=1
c only, the deck ships 0.
          pptavg(m)=pptavg(m)*pptchg(m)
          tmaxavg(m)=tmaxavg(m)+tmxchg(m)
          tminavg(m)=tminavg(m)+tmnchg(m)
        end do
      end if
      close(2)



c calculate mean annual temperature of main base station
      tmn=sum(tminavg)/12.
      tmx=sum(tmaxavg)/12.
      tmpannbase=(tmn+tmx)/2.
      

c calculate montly solar radiation, cloud cover for main base station
c if not going to use prescribed values
      if(iradcalc.ge.1)then
        call solarmon(ndtmn)
      else
c if using solar data, calculate mean monthly absolute humidity for main base (Pa) here
c so can calculate site cloudiness later, this is otherwise in solarmon
        do m=1,12
          tave=(tminavg(m)+tmaxavg(m))/2.
          ebase(m)=relh(m)*610.78*exp(17.269*tave/(tave+237.3))
        end do
      end if



c  initialize snow model
      if(iomsg.eq.1)write(*,*)'Opening snow.prm'
      open(2,file=adjustl(parmpath//'snow.prm'))
      read(2,*)rmltsn
      read(2,*)((psntmp(i,j),i=1,2),j=1,2)
      read(2,*)tmltmnit,tmltmday
      read(2,*)((etsnwev(i,j),i=1,2),j=1,2)
      read(2,*)isnowden
      read(2,*)(snodenmon(m),m=1,12)
      read(2,*)((sdnswe(i,j),i=1,2),j=1,4)
      read(2,*)((sdntmp(i,j),i=1,2),j=1,2)
      read(2,*)iredissnow
c MBC2026 I-9 (M-220, notes/387): 1 (snowredist, wind) and 2 (snowmodif,
c slope and aspect) compute snow to add or take away, but Water.f takes none
c from a cell that should lose it, and in a cell that should gain it only
c counts it when computing interception: that cell loses more of its own snow
c instead. Deck 0 since C-8c (notes/232). A fence: snow drift is not modelled.
      if(iredissnow.ne.0)then
        write(*,'(a,i0,2a)')' ERROR: snow.prm: iredissnow = ',
     -    iredissnow,' is disabled: snow redistribution moves no snow',
     -    ' (review finding M-220, notes/387).'
        write(*,*)' Use iredissnow = 0, as the shipped deck does.'
        stop 1
      end if
      if(iredissnow.gt.0.and.ihydro.eq.0)then
          write(*,*)'Error -must have a watershed map if redistributing'
          write(*,*)'snow - iredissnow>0 and ihydro =0 '
          write(*,*)'ie. ihydro must=1 on mapprm.prm'
          stop 1
      end if
      read(2,*)((snwredisasp(i,j),i=1,2),j=1,5)
      read(2,*)((snwredisslp(i,j),i=1,2),j=1,2)
      read(2,*)(slpaspmod(i),i=1,12)
      read(2,*)slpaspmodmx
      read(2,*)indcrst
      read(2,*)(pcrustm(m),m=1,12)
      read(2,*)((pcrustt(i,j),i=1,2),j=1,5)
      read(2,*)iprogcrust
c progammed snow crusting data
      if(iprogcrust.eq.1)Then
        read(2,*)nevents
        ncrustevent=0
        do n=1,nevents
          read(2,*)nyrcrust(n),moncrust(n)
          read(2,*)(nrangecrst(nscn,n),nscn=1,nspcon)
        end do
        do n=1,nevents
          if(ncrustevent.eq.0)then
            if(nyrcrust(n).ge.nystrt)then
              if(moncrust(n).ge.mstrt)then
                ncrustevent=n
              end if
            end if
          end if
        end do
        if(ncrustevent.eq.0)ncrustevent=1
      end if
      close(2)

c geothermal warming
      if(igeotherm.eq.1)then
        if(iomsg.eq.1)write(*,*)'Opening geotemp.prm'
        open(2,file=adjustl(parmpath//'geotemp.prm'))
        read(2,*)ndat
        do n=1,ndat
          read(2,*)ndum,geotemp(n)
        end do
      endif
 
     

c initialize decomp model
      if(iomsg.eq.1)write(*,*)'Opening decomp.prm'
      open(2,file=adjustl(parmpath//'decomp.prm'))
      read(2,*)tmaxd
      read(2,*)toptd
      read(2,*)tshr
      read(2,*)tshl
      read(2,*)dec1(1),dec1(2)
      read(2,*)dec2(1),dec2(2)
      read(2,*)dec3(1),dec3(2)
      read(2,*)dec4
      read(2,*)dec5
      read(2,*)decw1
      read(2,*)decw2
      read(2,*)decw3
      read(2,*)decinvrt
      read(2,*)fecesfr
      read(2,*)feclig
      read(2,*)urinevol
      read(2,*)vlossg
      read(2,*)vlosse
      read(2,*)pptnfxa(1),pptnfxa(2)
      read(2,*)pptnfxs(1),pptnfxs(2)
      read(2,*)iplantfx
      read(2,*)inlossgn
      read(2,*)fltrmix
      close(2)

c file with N inputs to certain soil types due to landscape position
      if(iomsg.eq.1)write(*,*)'Opening nredistrib.dat'
      open(2,file=adjustl(parmpath//'nredistrib.dat'))
      read(2,*)iredisn
      if(iredisn.gt.0)then
        read(2,*)iredisnmap
        read(2,*)nsoiltr
        redisnin=0.
        if(nsoiltr.gt.0)then
          do nn=1,nsoiltr
            read(2,*)n,redisnin(n)
          end do
        end if
      end if
      close(2)


c for each soil type read in parameters
      if(iomsg.eq.1)write(*,*)'Opening soil.prm'
      open(2,file=adjustl(parmpath//'soil.prm'))
      read(2,*)nsoildat,nlay
      read(2,*)isoilopt
      read(2,*)icrack
      read(2,*)biogood
      read(2,*)wdreten


      if(nsoildat.gt.nsoilx)then
        write(*,*)'There are more soil types in the'
     -     //' soil.prm file'
        write(*,*)'than can be handled by the dimensions of the '
     -     //'program'
        write(*,*)'Please recompile, increasing nsoilx in '
     -     //'arraysiz.inc '
        write(*,*)' to at least ', nsoildat
        stop 1
      end if
c MBC2026 A-17 (notes/159, M-205): nlay was not checked; every soil-layer array
c is dimensioned 3. About 30 loops hard-code layers 1-3 (Water.f:530, Route.f:40,
c watrtabl.f:30, decomp.f:221, ...), so nlay = 1 or 2 is in bounds but never run.
      if(nlay.lt.1.or.nlay.gt.3)then
        write(*,'(a,i0,a)')' ERROR: soil.prm gives nlay = ',nlay,
     -    ' soil layers.'
        write(*,*)' nlay must be 1 to 3 (the soil-layer arrays are',
     -    ' dimensioned 3); only nlay = 3 has been run.'
        stop 1
      end if



      nsoil=0
      nsoiltp=0

      do nn=1,nsoildat

c standard-water holding not by depth
        if(isoilopt.eq.0)then
            read(2,*)n,edep(n),dep1(n),hdep(n),sdepth(n),
     -      wp,fcp(1,n),sm0(1,n),cni(1,n),cni(2,n),cona(n)
          wlt(1,n)=wp
          do l=2,3
            wlt(l,n)=wlt(1,n)
            sm0(l,n)=sm0(1,n)
            fcp(l,n)=fcp(1,n)
          end do  
        end if

c intialize water holding by depth
        if(isoilopt.eq.1)then
          read(2,*)n,edep(n),dep1(n),hdep(n),sdepth(n),
     -        (wlt(l,n),l=1,3),(fcp(l,n),l=1,3),(sm0(l,n),l=1,3),
     -         cni(1,n),cni(2,n),cona(n)
        end if

        slthck(1,n)=dep1(n)
        slthck(2,n)=hdep(n)-dep1(n)
        slthck(3,n)=sdepth(n)-hdep(n)
        if(slthck(2,n).le.0.)then
          write(*,*)'dep1 => hdep - soil type ',n,' - fix made '
          hdep(n)=dep1(n)+5.
          slthck(2,n)=5.
          sdepth(n)=hdep(n)+10.
          slthck(3,n)=5.
        end if 
        if(slthck(3,n).le.0.)then
          write(*,*)'hdep => sdepth - soil type ',n,' - fix made '
          sdepth(n)=slthck(1,n)+slthck(2,n)+5.
          slthck(3,n)=5.
        end if
        if(slthck(3,n).eq.0.)then
          hdep(n)=slthck(1,n)+slthck(2,n)+5.
          slthck(3,n)=5.
        end if
        
        do l=1,nlay
          fcap(l,n)=slthck(l,n)*fcp(l,n)
          saturate(l,n)=slthck(l,n)*sm0(l,n)
        end do




c distance between layers in cm
        sldist(2,n)=(slthck(1,n)+slthck(2,n))/2./10.
        sldist(3,n)=(slthck(2,n)+slthck(3,n))/2./10.
        sldist(1,n)=0.
 
c determine soil texture class (Clapp and Horberger)
        do l=1,nlay
          fcs=fcp(l,n)
          wps=wlt(l,n)
          call soiltex(fcs,wps,ntex,nclptex,sndp,clyp)
          sand(l,n)=sndp/100.
          clay(l,n)=clyp/100.
          ntexture(l,n)=nclptex
        end do

c see what max flux is at field capacity
c        do l=1,nlay
c          sk=sks(ntexture(l,n))
c          psis=psiss(ntexture(l,n))
c          bseta=bsetas(ntexture(l,n))
c          skunsat=sk*(-336.6/psis)**(-2-3/bseta)
c          fluxhr=336.6*skunsat/slthck(l,n)*10.
c          ratio=fluxhr/fcap(l,n)
c see what the min. hourly dt is so a flux per dt is less than .5*fcap
c          xnint=fluxhr*24./(.5*fcap(l,n))
c          dthrmx=24./xnint
c          write(39,401)n,l,slthck(l,n),xnint,dthrmx
c401       format(i4,1x,i1,2x,f8.2,2x,f8.5,2x,f10.3)
c        end do





        biorun(1,1,n)=0.
        biorun(2,1,n)=cni(2,n)
        biorun(1,2,n)=biogood
        biorun(2,2,n)=cni(1,n)

        nsoiltp(nn)=n

c here is where nsoil is determined, because there may be < nsoil types with data on soil.prm
        nsoil=max0(nsoil,n)

      end do
      close(2)
      


c water table properties -
c tied either to soil type or vegetation (habitat) type
      open(2,file=adjustl(parmpath//'wtable.prm'))
      open(2,file=adjustl(parmpath//'wtable.prm'))
      read(2,*)iwtable

      if(iwtable.gt.0)then

        read(2,*)iwtablemap

        if(iredisn.eq.2.and.(iwtablemap.ne.iredisnmap))then
          write(*,*)'Error - need iredisnmap on soilninp.prm = '
     -     //'iwtablemap on wtable.prm'
          stop 1
        end if

        read(2,*)ndat
        if(ndat.gt.0)then
          if(ndat.gt.50)then
            write(*,*)'Max. water table depth vs. time arrays =50 '
            stop 1
          end if
c init all first to 5m deep, assume that is noneffective
          wtable=5000.
          do n=1,ndat
            read(2,*)nswtb,(wtable(m,n),m=1,12)
            nwtable(nswtb)=n
          end do
        end if


c read water table function data, if any
        if(iwtable.eq.2)then
          read(2,*)
          read(2,*)nfunct
          if(nfunct.gt.nhunit2)then
            write(*,*)'Max # wtable vs stream functions =',nhunit2
            stop 1
          end if
          iwtblstrm=0
          if(nfunct.gt.0)then
            do n=1,nfunct
              read(2,*)nfunc,nst,nunit
              read(2,*)((wtablestream(i,j,nfunc),i=1,2),j=1,3)
              iwtblstrm(nst,nunit)=nfunc
            end do
          end if
        end if
              
        close(2)

c for conducting experiments with different water table depths
c       write(*,*)'Enter water table depth multiplier '
c       read(*,*)x
c       wtable=wtable*x

      else
        wtblwt=0
        wtblfr=0

      end if

      if(icrack.eq.1)then
        if(iomsg.eq.1)write(*,*)'Opening crackflw.prm'
        open(2,file=adjustl(parmpath//'crackflw.prm'))
        read(2,*)nsoiltc
        do nn=1,nsoiltc
          read(2,*)n,(crackmx(l,n),crackmn(l,n),l=1,2)
        end do
        close(2)
      end if

c initialize runoff and evap model parameters

      do nn=1,nsoil
        n=nsoiltp(nn)
        if(n.gt.0)then

          do l=1,nlay

            sandpc=sand(l,n)*100.
            claypc=clay(l,n)*100.
            call saxton_hydro(sandpc,claypc,theta33,theta1500,theta5000,
     -       thetasat)

             sm50(l,n)=theta5000
             wltp(l,n)=slthck(l,n)*sm50(l,n)

c checking stuff
c             call claphorn(ntexture(l,n),theta5000,swp5000,hydc)
c             call claphorn(ntexture(l,n),theta1500,swp1500,hydc)
c             call claphorn(ntexture(l,n),fcp(l,n),swpfcp,hydc)
c convert cm head to bars
c             swp5000=swp5000/1020.
c             swp1500=swp1500/1020.
c             swpfcp=swpfcp/1020.
c             write(39,*)n,l,theta5000,swp5000,theta1500,swp1500,
c     -          swpfcp

          end do



          totdep=0.
          nll=nlay
          do  l=1,nll
            totdep=totdep+slthck(l,n)
          end do
          twf=0.0
          do  l=1,nll
            wf(l,n)=exp(-4.16*slthck(l,n)/totdep)
            twf=twf+wf(l,n)
          end do
          do  l=1,nll
            slul(l,n)=(sm0(l,n)-sm50(l,n))*slthck(l,n)
            wf(l,n)=wf(l,n)/twf
          end do
        end if
      end do  

c initialize soil water content to either fcap or wltp or in between
c initialize snow and soil N
      husoilwsv=0.
      do narea=1,nareat
        ncrust(narea)=0
        if(nstp(1,narea).gt.0)then
          swtot=0
          do nsub=1,nsubar
            if(subcvr(nsub,narea).gt.0.)then
              nst=nstp(nsub,narea)
              do nfac=1,nfacet
                nf=nfpnt(nfac,nsub,narea)
                cvr=cvrloc(nfac,nsub,narea)
                snowat(nf)=0.
                do l=1,3
                  if(iswin.eq.1)smc=sm50(l,nst)
                  if(iswin.eq.2)smc=fcp(l,nst)
                  if(iswin.eq.3)smc=(sm50(l,nst)+fcp(l,nst))/2.
                  if(l.eq.3)smc=sm50(l,nst)
                  swatr(l,nf)=smc*slthck(l,nst)
                end do
                do n=1,ndiagt
                  if(narea.eq.nadiag(n))then
                    swtrsv(nsub,nfac,n)=swatr(1,nf)+swatr(2,nf)+
     -               swatr(3,nf)
                  end if
                end do
                swtot=swtot+(swatr(1,nf)+swatr(2,nf)+swatr(3,nf))*cvr
              end do
            end if
            nunit=nhydunit(narea)
            if(nunit.gt.0)then
              n=istrmout(nunit)
              if(n.gt.0)then
c MBC2026 S49 (notes/55): swtot is ALREADY the cover-weighted whole-cell total
c (accumulated at :877 as sum over facets of swatr*cvr), so multiplying by cvrloc
c double-weights; and nfac is stale (=nfacet+1, its loop closed at :878). The
c correct twin is :963-969, which accumulates with a LIVE facet counter. Dead
c store: husoilwsv is re-zeroed at :954 and recomputed at :956-974.
                husoilwsv(n)=husoilwsv(n)+swtot
              end if
            end if
          end do
        end if
      end do

c initialize water redistribution amount to 0 (array)
      if(iredisrunoff.gt.0)then
        flowinvol=0.
c baseflow
        if(iomsg.eq.1)write(*,*)'Opening baseflow.prm'
        open(2,file=adjustl(parmpath//'baseflow.prm'))
        read(2,*)baseflowrt
        read(2,*)fsrcdrnbase
        read(2,*)((frunfreeze(i,j),i=1,2),j=1,2)
        close(2)

      end if


c interception
      if(iomsg.eq.1)write(*,*)'Opening intercep.prm'
      open(2,file=adjustl(parmpath//'intercep.prm'))
      read(2,*)nspp
      if(nspp.ne.nptyp)then
        write(*,*)'number of plant types on intercep.prm ne. nptype '
        write(*,*)'press enter'
        read(*,*)
        stop 1
      end if
      read(2,*)((elitrevap(i,j),i=1,2),j=1,2)
      read(2,*)tltintc(1),tltintc(2)
      do nspt=1,nptyp
        read(2,*)nn,plinterc(nspt,1),plinterc(nspt,2)
      end do
      close(2)

c streamflow output units - fill in hydro unit codes
      istrmout=0
      if(ihydro.gt.0)then
        if(iomsg.eq.1)write(*,*)'Opening streamflowout.prm'
        open(2,file=adjustl(parmpath//'streamflowout.prm'))
        read(2,*)nstrmflwout
        if(nstrmflwout.gt.20)then
          write(*,*)'Only 20 streamflow output units allowed '
          stop 1
        end if
        do n=1,nstrmflwout
          read(2,*)nn,nstrmout,(nunitout(k),k=1,nstrmout)
          if(nstrmout.gt.10)then
            write(*,*)'Only 10 hydro units per streamflow output'
     -     //' units allowed '
            stop 1
          end if
          do k=1,nstrmout
            istrmout(nunitout(k))=nn
          end do
        end do
        close(2)

      else
        istrmout=1
      end if

c init accumulators - monthly and annual
      streamflw=0
      streamann=0
c init saved snow and soil water for outputs of deltas
      husnowsv=0
      husoilwsv=0
      hubasesv=0
      do narea=1,nareat
        nunit=nhydunit(narea)
        if(nstp(1,narea).gt.0.and.nunit.gt.0)then
          if(istrmout(nunit).gt.0)then
            n=istrmout(nunit)
            do nsub=1,nsubar
              if(subcvr(nsub,narea).gt.0.)then
                do nfac=1,nfacet
                  nf=nfpnt(nfac,nsub,narea)
                  cvr=cvrloc(nfac,nsub,narea)
                  husoilwsv(n)=husoilwsv(n)+
     -             (swatr(1,nf)+swatr(2,nf)+swatr(3,nf))*cvr
                  husnowsv(n)=husnowsv(n)+snowat(nf)*cvr
                end do
              end if
            end do
          end if
        end if
      end do

c veg management
      if(iomsg.eq.1)write(*,*)'Opening vegmgmt.dat'
      open(2,file=adjustl(parmpath//'vegmgmt.dat'))
      ivegmanage=0
      ivegmgmt=0
      ifertilize=0
      irrigate=0
      icut=0
      fertrate=0.
      waterrate=0.

      read(2,*)imgmap
      read(2,*)vgmgfile
      if(imgmap.eq.2)then
        call mapread(vgmgfile)
        do narea=1,nareat
        vegmg(narea)=nint(rarray(narea))
        end do
      end if

      read(2,*)nvegfert
      if(nvegfert.gt.0)then
        do nveg=1,nvegfert
          read(2,*)nvegf
          read(2,*)(fertrate(nvegf,mon),mon=1,12)
          ifertilize(nvegf)=1
          ivegmanage(nvegf)=1
          ivegmgmt=1
        end do
      end if

      read(2,*)nvegirrig
      if(nvegirrig.gt.0)Then
        do nveg=1,nvegirrig
          read(2,*)nvegi
          read(2,*)(waterrate(nvegi,mon),mon=1,12)
          irrigate(nvegi)=1
          ivegmanage(nvegi)=1
          ivegmgmt=1
        end do
      end if

      read(2,*)nvegcut
      if(nvegcut.gt.0)then
        do nveg=1,nvegcut
          read(2,*)nvegc
          read(2,*)(residbio(nvegc,mon),mon=1,12)
          icut(nvegc)=1
          ivegmanage(nvegc)=1
          ivegmgmt=1
        end do
      end if

      
c the special cases where nfacet=1 or nsubar=1

      if(nfacet.eq.1)then
        do narea=1,nareat
          wdcvr(1,narea)=0.
        end do  
      end if
      if(nsubar.eq.1)then
        do narea=1,nareat
          subcvr(1,narea)=1.
        end do  
      end if

      end


