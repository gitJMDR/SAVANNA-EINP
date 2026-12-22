      subroutine mapdata

c read in spatial information
c mapnames, then header info, then the data

      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'grdvar4.inc'
      include 'grdvar5.inc'
      include 'grdvar6.inc'
      include 'grdvar8.inc'
      include 'landhydr.inc'
      include 'filenam.inc'
      include 'names.inc'
      include 'pathname.inc'
      include 'baseppt.inc'
      include 'vegattr.inc'
      include 'sppmix.inc'
      include 'templit.inc'
      include 'fireprm.inc'
      include 'slprm.inc'
      include 'anmsk.inc'
      include 'culldat.inc'
      include 'pptintdom.inc'
      include 'geotherm.inc'
      integer irunrow(200),iruncol(200)

      include 'spacedat.inc' 
      include 'mapprm.inc'
      include 'rangemaps.inc'

c spacedat - read in:
c simulated window, number of subareas and facets
c array of flags for runoff/runon subarea, names of subareas/facets
c diagnostic location
      if(iomsg.eq.1)write(*,*)'Opening ',parmpath//'spacedat.prm'
      open(2,file=adjustl(parmpath//'spacedat.prm'))
      read(2,nml=spacedat)
      close(2)

c MBC2026 A-9 (notes/144, M-143): iruncells=1 runs a subset of cells, but the
c runcells.dat block below rebuilds only idcel for the subset window; nrcel and
c nccel keep the full window's numbering, so neighbour lookups (Wdestab,
c firespread) would read the wrong cells. Fenced, not repaired.
      if(iruncells.eq.1)then
        write(*,'(a,i0,2a)')' ERROR: spacedat.prm: iruncells = ',
     -    iruncells,' is disabled: the cell-subset path mismatches the',
     -    ' neighbour tables (review finding M-143, notes/144).'
        write(*,*)' Use iruncells = 0; to simulate part of the park,',
     -    ' narrow the window (nfrow, nlrow, nfcol, nlcol) or use a',
     -    ' run mask (irunmask on mapprm.prm).'
        stop 1
      end if

c MBC2026 A-9 (notes/144, M-218): irunof 1 (runoff) and 2 (runon) route storms
c through runstrm, whose SCS retention shrinks as the soil dries (inverted).
c Fenced, not repaired. Only simulated subareas (1..nsubar) are tested: no
c routine reads irunof beyond nsubar.
      do nsub=1,nsubar
        if(irunof(nsub).eq.1.or.irunof(nsub).eq.2)then
          write(*,'(a,i0,a,i0,2a)')' ERROR: spacedat.prm: irunof = ',
     -      irunof(nsub),' (subarea ',nsub,') is disabled: runstrm''s',
     -      ' runoff retention shrinks as the soil dries (review'
     -      //' finding M-218, notes/144).'
          write(*,*)' Use irunof = 0 for every subarea.'
          stop 1
        end if
      end do

c a single-cell run (non-spatial) but use GIS input maps
      if(ionecell.eq.1)then
        nfrow=nrdiag(1)
        nlrow=nrdiag(1)
        nfcol=ncdiag(1)
        nlcol=ncdiag(1)
      end if

c MBC2026 A-6 (notes/140): nfires (common /firemap/) bounds the fire cursor in
c Mainprog. Default 0 (no scheduled fires) so it is always defined; the mapprm
c namelist (spatial) or nonspatl.dat (below) sets it.
      nfires=0


c a non-spatial run - read "GIS" data from one file
      if(ispatial.ge.2)then
        write(*,*)'ispatial has a value ne 0 or 1 '
        stop 1
      end if
c MBC2026 A-16 (notes/158, S88-7, notes/144 discovery 1): a non-spatial run
c returns from mapdata before the &mapprm read, so itrcvmap stays 0 and
c trninit initialises no trees. Fenced, not repaired. The test mirrors the
c guard on the only call of wdinit/trninit (Mainprog: idistrd /= 1 and
c nfacet >= 2).
      if(ispatial.eq.0.and.nfacet.ge.2.and.idistrd.ne.1)then
        write(*,'(a,i0,2a)')' ERROR: simcon.prm: ispatial = 0 with'//
     -    ' nfacet = ',nfacet,' (spacedat.prm) is disabled: a',
     -    ' non-spatial run initialises no trees.'
        write(*,*)' Use ispatial = 1 with the maps, as the shipped',
     -    ' decks do (notes/158).'
        stop 1
      end if
      if(ispatial.eq.0)then
        write(*,*)
        write(*,*)
        write(*,*)'Non-spatial run.'
        write(*,*)'Ignoring row and column data on spacedat.prm'
        if(iwthr.eq.2)then
          write(*,*)'Ignoring call to use spatial precip interpolation'
          write(*,*)'Just using main base station precip'
        end if
        open(9,file=adjustl(parmpath//'nonspatl.dat'))
        read(9,*)deglat
        latdeg(1)=deglat*10.
        read(9,*)elev(1)
        read(9,*)slope(1)
        read(9,*)aspect(1)
        read(9,*)(nstp(nsub,1),nsub=1,nsubar)
        read(9,*)(vegtype(nsub,1),nsub=1,nsubar)
        nvegtype=1
        read(9,*)(subcvr(nsub,1),nsub=1,nsubar)
        read(9,*)thornth_mi(1)
        read(9,*)cellsz
        read(9,*)nfire
c MBC2026 A-6: this branch returns before the mapprm namelist is read, so the
c count read here is also nfires (-1 = annual fires, as in mapprm).
        nfires=nfire
        if(nfire.eq.-1)then
          iannfire=1
          nfire=1
          nfyear(nfire)=nyear+1
        else
          iannfire=0
        end if
        if(nfire.gt.nfirex)then
          write(*,*)"Too many fires, can't exceed ", nfirex
          write(*,*)"check nfirex on arraysiz.inc "
          stop 1
        end if
        read(9,*)(nonspatlfire(n),n=1,nfire)
        read(9,*)(nfyear(n),n=1,nfire)
        read(9,*)(nfmnth(n),n=1,nfire)
        simkm2=cellsz
        nrow=1
        ncol=1
        nfrow=1
        nlrow=1
        nfcol=1
        nlcol=1
        nrdiag(1)=1
        ncdiag(1)=1
        nadiag(1)=1
        ndiagt=1
        nareas=1
        nareat=1
        nareasout=1
        maskout(1)=1
        idcel(1,1)=1
        nfact=0
        do nsub=1,nsubar
          do nfac=1,nfacet
            nfact=nfact+1
            nfpnt(nfac,nsub,1)=nfact
          end do
        end do
        nldiag=nfpnt(nfdiag,nsdiag,nadiag(1))
        close(9)

      end if 

c ---------------------------------------------------------------------


c lookup tables
      do nfac=1,nfacet
        if(nfac.eq.1)then
          if(iomsg.eq.1)write(*,*)'Opening ',parmpath//'herbfac.dat'
          open(2,file=adjustl(parmpath//'herbfac.dat'))
        elseif(nfac.eq.2)then
          if(iomsg.eq.1)write(*,*)'Opening ',parmpath//'treefac.dat'
          open(2,file=adjustl(parmpath//'treefac.dat'))
        elseif(nfac.eq.3)then
          if(iomsg.eq.1)write(*,*)'Opening ',parmpath//'shrubfac.dat'
          open(2,file=adjustl(parmpath//'shrubfac.dat'))
        end if

        read(2,*)nvegtyp

c MBC 2021 - number of vegtypes is determined from value on herbfac file
        nvegtype=nvegtyp

        if(iomsg.eq.1)write(*,*)nvegtyp,' veg types on -fac.dat file',
     -    ' for facet ',nfac
        if(nvegtyp.gt.nvegx)then
           write(*,*)'There are more vegetation types in the'
     -     //' -fac.dat files'
           write(*,*)'than can be handled by the dimensions of the '
     -     //'program'
           write(*,*)'Please recompile, increasing nvegx in '
     -     //'arraysiz.inc '
           write(*,*)' to at least ', nvegtyp
           stop 1
        end if
        if(nfac.ge.2)then
          read(2,*)ishbcovunits(nfac)
          read(2,*)ishbsizunits(nfac)
        end if
        if(nfac.eq.2)then
          read(2,*)itrcovunits(nfac)
          read(2,*)itrsizunits(nfac)
        end if

c MBC2026 A-16 (notes/158, S88-7, notes/144 discovery 2): abundance given as
c densities (units 2) runs a block of trninit that computes plntot and uses
c it nowhere, so no woody plant is initialised. Fenced, not repaired. The
c test mirrors the guard on the only call of wdinit/trninit (Mainprog).
        if(idistrd.ne.1.and.nfac.ge.2)then
          if(ishbcovunits(nfac).eq.2.or.
     -      (nfac.eq.2.and.itrcovunits(nfac).eq.2))then
            if(nfac.eq.2)then
              write(*,'(a,i0,a,i0,2a)')' ERROR: treefac.dat (facet 2,'//
     -          ' trees): ishbcovunits = ',ishbcovunits(nfac),
     -          ', itrcovunits = ',itrcovunits(nfac),'; units 2',
     -          ' (densities) are disabled: no woody plants start.'
            else
              write(*,'(a,i0,2a)')' ERROR: shrubfac.dat (facet 3,'//
     -          ' shrubs): ishbcovunits = ',ishbcovunits(nfac),
     -          '; units 2 (densities) are disabled: no woody plants',
     -          ' start.'
            end if
            write(*,*)' Give woody abundance as % canopy cover (units',
     -        ' 1), as the shipped decks do (notes/158).'
            stop 1
          end if
        end if

        nbin=0
        do nsp=1,nsppx
          if(ibinfg(nsp).gt.0)then
            nbin=nsp
          end if
        end do
        if(nbin.ne.nspmx)then
          write(*,*)
          write(*,*)'nspmx on plfile.prm is not equal number of bins'
     -      //' in ibinfg() on spacedat.prm '
          stop 1
        end if
     

c define first and last herb,shrub,and tree plant bins
c this relys on the assumption the herb,shrub,and tree bins are in sequential order
        nhbbinf=0
        nshbinf=0
        ntrbinf=0
        nhbbin=0
        nshbin=0
        ntrbin=0
        do nsp=1,nspmx
          if(ibinfg(nsp).eq.1.and.nhbbinf.eq.0)nhbbinf=nsp
          if(ibinfg(nsp).eq.2.and.nshbinf.eq.0)nshbinf=nsp
          if(ibinfg(nsp).eq.3.and.ntrbinf.eq.0)ntrbinf=nsp
          if(ibinfg(nsp).eq.1)nhbbin=nhbbin+1
          if(ibinfg(nsp).eq.2)nshbin=nshbin+1
          if(ibinfg(nsp).eq.3)ntrbin=ntrbin+1
          if(nsp.gt.1)then
            if(ibinfg(nsp).lt.ibinfg(nsp-1))then
              write(*,*)'ordering of functional groups in plant bins'
              write(*,*)'must be herbs, shrubs, trees '
              write(*,*)'check ibinfg in spacedat.prm '
              stop 1
            end if
          end if
        end do

        nhbbinl=nhbbinf+nhbbin-1
        nshbinl=nshbinf+nshbin-1
        ntrbinl=ntrbinf+ntrbin-1


        if(nfac.eq.1)nplbinl=nhbbinl
        if(nfac.eq.2)nplbinl=ntrbinl
        if(nfac.eq.3)nplbinl=nshbinl

c species types data - ascribe types to each species bin
        do nv=1,nvegtyp
          read(2,*)nveg,(plantspp(nsp,nfac,nveg),nsp=nhbbinf,nplbinl)
        end do

        read(2,*)

c abundance data
c if using biomass or cover maps, abundance will be translated to relative abundance
c (species composition) in hbinit or trninit
        do nv=1,nvegtyp
c abundance will be in g/m2 root mass for herbs, or % canopy cover for woodies
          read(2,*)nveg,(plantin(nsp,nfac,nveg),nsp=nhbbinf,nplbinl)
        end do

          
c size data for woody plants - can use zeroes if using size maps
        if(nfac.gt.1)then
          read(2,*)
          if(nfac.eq.2)then
            do nv=1,nvegtyp
              read(2,*)nveg,(plantsiz(nsp,nfac,nveg),
     -         nsp=nshbinf,ntrbinl)
            end do
          elseif(nfac.eq.3)then
            do nv=1,nvegtyp
              read(2,*)nveg,(plantsiz(nsp,nfac,nveg),
     -         nsp=nshbinf,nshbinl)
            end do
          end if
        end if
        close(2)

      end do


      

c can skip remainder of routine if nonspatial
      if(ispatial.eq.0)then
        return
      end if


c ----------------------------------------------------------------------

c read map names, fire info

      if(iomsg.eq.1)write(*,*)'Opening mapprm.prm'
      open(2,file=adjustl(parmpath//'mapprm.prm'))
      read(2,nml=mapprm)
      close(2)

      if(nsbs.ne.nsubar)then         
        write(*,*)'# Subareas on mapprm.prm (nsbs) ne nsubar ',
     -    'on spacedat.prm '
        write(*,*)'nsbs=',nsbs,' nsubar=',nsubar,' mapfmt=',
     -     mapfmt,' elevmap=',elevmap
        stop 1
      end if

c MBC2026 A-9 (notes/144, M-155): trninit sets tree cover (sppcvr) only in its
c itrcvmap=1 branch, so with any other value no trees are initialised. The test
c mirrors the guards on the only call of wdinit/trninit (Mainprog: idistrd /= 1
c and nfacet >= 2). Fenced, not repaired.
      if(idistrd.ne.1.and.nfacet.ge.2.and.itrcvmap.ne.1)then
        write(*,'(a,i0,2a)')' ERROR: mapprm.prm: itrcvmap = ',itrcvmap,
     -    ' is disabled: without a tree cover map no trees are',
     -    ' initialised (review finding M-155, notes/144).'
        write(*,*)' Use itrcvmap = 1 with a tree cover map',
     -    ' (trcancvmap), as the shipped decks do.'
        stop 1
      end if

c if annual fires, nfires=-1, set up fire in first year
      if(nfires.eq.-1)then
        iannfire=1
        nfire=1
        nfyear(1)=nystrt
      else
        iannfire=0
      end if
      if(nfires.gt.0.and.ifiref.eq.0)then
        write(*,*)'ifiref=0 on simcon.prm but nfires>0 on mapprm.prm'
        stop 1
      end if
      if(nfires.gt.1)then
        do n=2,nfires
          if(nfyear(n).lt.nfyear(n-1))then
            write(*,*)'Fires must be in sequential order '
            write(*,*)n,nfyear(n),nfyear(n-1)       
            stop 1
          end if
          if(nfyear(n).eq.nfyear(n-1))then
            if(nfmnth(n).lt.nfmnth(n-1))then
              write(*,*)'Fires must be in sequential order '
              write(*,*)n,nfyear(n),nfyear(n-1),nfmnth(n),nfmnth(n-1)
              stop 1
            end if
          end if
         end do 
       end if
       if(nfires.eq.0)then
         ifiref=0
       end if
        


c----------------------------------------------------------------------
c define spatial grid from GIS soil map header file

      if(mapfmt.eq.1)mapin=3
      if(mapfmt.eq.2)mapin=1
      if(mapfmt.eq.3)mapin=2
      if(mapfmt.eq.4)mapin=4
c Idrisi16
      if(mapfmt.eq.1)then
        soildoc=adjustr(soilmap(1))
        soildoc=soildoc(1:42)//'doc'
        soildoc=adjustl(soildoc)
        if(iomsg.eq.1)write(*,*)'Opening soil map ',soildoc
        open(9,file=adjustl(gispath//soildoc))
      end if 
c Idrisi32
      if(mapfmt.eq.4)then
        soildoc=adjustr(soilmap(1))
        soildoc=soildoc(1:42)//'rdc'
        soildoc=adjustl(soildoc)
        if(iomsg.eq.1)write(*,*)'Opening soil map ', soildoc
        write(*,*)gispath,soildoc
        open(9,file=adjustl(gispath//soildoc))
      end if 

c ARC and GRASS
      if(mapfmt.eq.2.or.mapfmt.eq.3)then
        if(iomsg.eq.1)write(*,*)'Opening soil map for header read '
        open(9,file=adjustl(gispath//soilmap(1)))
      end if
          

      call headerin(mapin,nrow,ncol,zmx,xllcrnr,xmax,yllcrnr,ymax,
     -cellw,nodata,nfiltype,ndattype,9)
      close(9)

      if(nrow.gt.nrowx.or.ncol.gt.ncolx)then
        write(*,*)'Dimensions of input maps exceed array dimensions in'
        write(*,*)'program - redimension on arraysiz.inc and recompile'
        write(*,*)'Dimensions of soil map- nrows=',nrow ,'ncols=',ncol
        write(*,*)'Max rows and cols-      nrows=',nrowx,'ncols=',ncolx
c MBC2026 S49 (notes/55): this fatal guard printed but did NOT stop, so execution
c fell into the idcel(nr,nc) fill below (idcel is (nrowx,ncolx), GRDVAR4.INC:1) and
c wrote out of bounds -- silent memory corruption instead of an abort. All three
c sibling dimension guards in this file stop (:88-92, :147-156, :426-429).
        stop 1
      end if


c find cell size in km - assumes map units are meters!
      cellsz=cellw*cellw*1.e-6 
      if(cellsz.le.0.)then
        write(*,*)'Grid-cell size (resolution) on soil map is 0'
     -  ,' or undefined'
        stop 1
      end if

c the model uses Cartesian rows and cols (rows 1-nrows, with 1 at bottom)
c convert window and diagn rows and cols to Cartesian if using Idrisi system (rows 0 on top, col 0 left)
      if(irowcol.eq.1)then
        nrowtop=nrow-nfrow
        nrowbot=nrow-nlrow
        nfrow=nrowbot
        nlrow=nrowtop
        nfcol=nfcol+1
        nlcol=nlcol+1
        do n=1,ndiagt
          nrdiag(n)=nrow-nrdiag(n)
          ncdiag(n)=ncdiag(n)+1
        end do
        nadiag(1)=1
      end if

c convert row and col numbers to Cartesian if using convention of row 1 on top, cols 1 left
      if(irowcol.eq.2)then
        nrowtop=nrow-nfrow+1
        nrowbot=nrow-nlrow+1
        nfrow=nrowbot
        nlrow=nrowtop
        do n=1,ndiagt
          nrdiag(n)=nrow-nrdiag(n)+1
        end do
        nadiag(1)=1
      end if


c find nareat - the number of areas (cells) in the window
c includes masked cells
c from nfrow,nlrow;nfcol,nlcol
      nareat=0
c assign a cell pointer index
      do nr=nfrow,nlrow
        do nc=nfcol,nlcol
          nareat=nareat+1
          idcel(nr,nc)=nareat
          nrcel(nareat)=nr
          nccel(nareat)=nc
        end do
      end do

c implement runmasks, to be applied to the soils map as the final mask
      if(irunmask.ge.1)then
        maskrun=1
        do i=1,irunmask
          if(iomsg.eq.1)write(*,*)'Opening runmask',runmask(i)
          call mapread(runmask(i))
          do narea=1,nareat
            if(nint(rarray(narea)).eq.0)maskrun(narea)=0
          end do  
        end do
      else
        maskrun=1
      end if


c run a selected subset of cells, specied by row and column on a text file
      if(iruncells.eq.1)then
        open(2,file=adjustl(parmpath//'runcells.dat'))
        read(2,*)numcells
        read(2,*)moncellsv
        read(2,*)nsoilover
        read(2,*)nvegover
        if(numcells.gt.200)then
          write(*,*)'Cant have >200 cells on runcells.dat'
          stop 1
        end if
        nrmn=10000
        nrmx=0
        ncmn=10000
        ncmx=0
        do n=1,numcells
          read(2,*)irunrow(n),iruncol(n)
          if(irowcol.eq.1)then
            irunrow(n)=nrow-irunrow(n)
            iruncol(n)=iruncol(n)+1
          end if
          if(irowcol.eq.2)then
            irunrow(n)=nrow-irunrow(n)+1
          end if        
          nrmn=min0(nrmn,irunrow(n))
          nrmx=max0(nrmx,irunrow(n))
          ncmn=min0(ncmn,iruncol(n))
          ncmx=max0(ncmx,iruncol(n))
        end do
        nfrow=nrmn
        nlrow=nrmx
        nfcol=ncmn
        nlcol=ncmx
        nareat=0
        idcel=0
        do nr=nfrow,nlrow
          do nc=nfcol,nlcol
            nareat=nareat+1
            idcel(nr,nc)=nareat
          end do
        end do
      end if
          
c check if simulated window is OK
      if(nlrow.gt.nrow.or.nlcol.gt.ncol.
     -or.nfrow.gt.nrow.or.nfcol.gt.ncol)then
        write(*,*)'Error - Window nlrow or nlcol > GIS nrow or ncol '
        write(*,*)'            or nfrow or nfcol > GIS nrow or ncol '
        write(*,*)'Window nlrow,nlcol ',nlrow,nlcol

c       write(*,*)'Window nfcol nfcol - ',nfcol,nfcol
        write(*,*)'GIS maps nrow,ncol - ',nrow,ncol
        if(irowcol.ge.1)then
          write(*,*)'These are Cartesian coordinates after '
          write(*,*)'conversion from a system where row 0 or 1 is '/
     -     /'top row '
        end if
        stop 1
      end if

      if(iomsg.eq.1)then
        write(*,*)'Note these are now in Cartesian coordinates'
        write(*,*)'Total domain on maps rows,cols ',nrow,ncol
        write(*,*)'Window simulated nfrow,nlrow,nfcol,nlcol '
        write(*,*)nfrow,nlrow,nfcol,nlcol
        write(*,*)'Diagnostic row, col ',nrdiag(1),ncdiag(1)
        write(*,*)'Diagnostic subarea, facet, species '
        write(*,*)sbname(nsdiag),fcname(nfdiag),plname(nspdiag)
      end if

c----------------------------------------------------------------------
c calculate latitude in degrees for each cell

c read southmost latitude in degrees from a file in GIS directory
c     open(9,file=adjustl(gispath//'southlat.dat'))
c     read(9,*)southlat
c     close(9)

c all input maps must be in projections based on meters
c normally the projection (UTM, Albers) should use the equator as 0 ref pt for latitide
c so Y coord is meters north or south of equator
c however a yshift (northing shift) can be specified on weather.prm
      yllcrnr_real=yllcrnr-yshift
      southlat=(yllcrnr_real/1000.)/111.135

      if(baselat.lt.0..and.yllcrnr_real.gt.0.)then
        write(*,*)'baselat on basestns file is negative '
        write(*,*)'yet southmost latitude is positive on GIS maps'
        write(*,*)'check to see if a the y-shift has been specified '
        write(*,*)'on weather.prm (like 10,000,000)'
        write(*,*)yllcrnr,yshift,yllcrnr_real,southlat
        stop 1
      end if
        

      narea=0
      do nr=nfrow,nlrow
        do nc=nfcol,nlcol
          narea=narea+1
          if(nc.eq.nfcol)then
c find the distance north of the south extent (in meters)
            dnorth=(float(nr)-.5)*cellw
c convert to degrees, 40,008.6 is polar circum of earth
c so 40,008/360=111.135 km/degree
            dnorth=dnorth/111135.
c convert to degrees (coords. are assume in meters)
            alatdeg=southlat + dnorth
          end if
          latdeg(narea)=alatdeg*10
        end do           
      end do


c----------------------------------------------------------------------


c Read map data

c read elevation
      if(iomsg.eq.1)write(*,*)'Opening elev map',elevmap
      call mapread(elevmap)
      do narea=1,nareat
        elev(narea)=nint(rarray(narea))
      end do  

c read in slope - degrees
      if(iomsg.eq.1)write(*,*)'Opening slope map'
      call mapread(slopemap)
      do narea=1,nareat
        slope(narea)=nint(rarray(narea))
      end do  

c read in aspect - degrees clockwise from N
      if(iomsg.eq.1)write(*,*)'Opening aspect map'
      call mapread(aspectmap)
      do narea=1,nareat
        aspect(narea)=nint(rarray(narea))
      end do

c Maps for each subarea

c MBC 2021 determine number of vegtypes 
      nvegtypemap=0

      ntreecovtype=0

      do nsub=1,nsubar
 
c soil maps
c convert no-data codes to 0's, some testing if nstp()=0 for mask in code
       
        if(iomsg.eq.1)write(*,*)'Opening soil map for subarea ',nsub
        call mapread(soilmap(nsub))

        do narea=1,nareat
          rarray(narea)=amax1(rarray(narea),0.)
          nstp(nsub,narea)=int(rarray(narea))
        end do

c apply run masks
        if(irunmask.ge.1)then
          do narea=1,nareat
            nstp(nsub,narea)=maskrun(narea)*nstp(nsub,narea)
          end do
        end if


c  veg maps
        if(iomsg.eq.1)write(*,*)'Opening veg map for subarea ',nsub
        call mapread(vegmap(nsub))
        ierr=0
        do narea=1,nareat
          vegtype(nsub,narea)=rarray(narea)
          nveg=vegtype(nsub,narea)
c MBC 2021 determine number of vegtypes from max value read from map
          nvegtypemap=max0(nvegtypemap,nveg)
          if(nveg.le.0.and.nstp(1,narea).gt.0)then
            nstp(1,narea)=0
            ierr=ierr+1
          end if

        end do

        if(ierr.ge.1)then
          write(*,*)'Veg type for a cell <=0 but soil mask >0 '
          write(*,*)'Setting soil mask to 0 for those cells'
          write(*,*)ierr,'cells affected - use GIS to find them'
        end if

c treecover type map (successional states)
        if(itreecovtypemap.eq.1)then

          if(iomsg.eq.1)write(*,*)'Opening treecover type map '
     -     //'for subarea ', nsub
          call mapread(treecovtypemap(nsub))
          ierr=0
          do narea=1,nareat
            treecovtype(nsub,narea)=rarray(narea)
            ntreecov=treecovtype(nsub,narea)
            ntreecovtype=max0(ntreecovtype,ntreecov)
            if(ntreecov.le.0.and.nstp(1,narea).gt.0)then
              nstp(1,narea)=0
              ierr=ierr+1
            end if
          end do
          if(ierr.ge.1)then
            write(*,*)'Tree cover type for a cell <=0 but soil mask >0'
            write(*,*)'setting soil mask to 0 for those cells '
            write(*,*)ierr,'cells affected - use GIS to find them'
          end if
 
c successional state tree data - species composition, cover, and size
c cover and height data can be read in a data block here, or come from maps -
c if maps, then need both cover and ht maps
          if(iomsg.eq.1)write(*,*)'Opening treecovtype.dat'
          open(2,file=adjustl(parmpath//'treecovtype.dat'))
          read(2,*)ntreecovdata
          read(2,*)itreecovunits

c species types in each species bin
          do ncov=1,ntreecovdata
             read(2,*)ntreecov,(treecovspp(nsp,ntreecov),
     -        nsp=ntrbinf,ntrbinl)
          end do
          read(2,*)
c cover data block
c if using cover maps, data can be in % composition, or it will be converted to % composition
          do nv=1,ntreecovdata
            read(2,*)ntreecov,(treecovcov(nsp,ntreecov),
     -       nsp=ntrbinf,ntrbinl)
          end do
          read(2,*)
c size data block
c can use zeros if using %cover and ht maps
          if(itrcvmap.eq.0)then
            do nv=1,ntreecovdata
c data in m of height
              read(2,*)ntreecov,(treecovsiz(nsp,ntreecov),
     -        nsp=ntrbinf,ntrbinl)
            end do
          end if
          close(2)

        end if




c subarea maps
        if(nsubar.gt.1)then
          if(iomsg.eq.1)write(*,*)'Opening subarea map'
          call mapread(subarmap(nsub))
          do narea=1,nareat
            subcvr(nsub,narea)=rarray(narea)/100.
          end do
        else
          do narea=1,nareat
            subcvr(nsub,narea)=1.
          end do
        end if

      end do     



c Thornthwaite moisture (climate) index
      if(tmimap(1:4).ne.'   '.and.tmimap(1:4).ne.'None'.and.
     -  tmimap(1:4).ne.'NONE'.and.tmimap(1:4).ne.'none')then
        ithornth=1
        if(iomsg.eq.1)write(*,*)'Opening Thornthwaite map',tmimap(1:4)
        call mapread(tmimap)
        do narea=1,nareat
          thornth_mi(narea)=int(rarray(narea))
        end do
      else
        ithornth=0
      end if


c landscape hydrology maps

c hydrological units map
      if(ihydro.eq.1)then
        if(iomsg.eq.1)write(*,*)'Opening hydro unit map'
        call mapread(hydunitmap)
        do narea=1,nareat
          nhydunit(narea)=int(rarray(narea))
        end do
c find out how many hydro units there are in the simulated area
c how many cells per unit
        nhydunitmx=0
        ncellhydunit=0
        do narea=1,nareat
          if(nstp(1,narea).gt.0)then
            nunit=nhydunit(narea)
            if(nunit.gt.0)then
              nhydunitmx=max0(nhydunitmx,nunit)
              ncellhydunit(nunit)=ncellhydunit(nunit)+1
            end if
          end if
        end do
        if(nhydunitmx.gt.nhunit)then
          write(*,*)'Error - number of hydrounits exceeds array size'
          write(*,*)' need to recompile with nhunit set higher '
          write(*,*)nhydunitmx,nhunit
c MBC2026 S49 (notes/55): same omission -- printed but did not stop, so control fell
c into `call elevbands` (:727), which indexes elevmin/elevmax/ncellhydunit (all
c dimensioned nhunit, landhydr.inc) by nunit up to nhydunitmx > nhunit.
          stop 1
        end if

c find elevation bands in each watershed
        call elevbands

c if no hydro unit map given, set whole system to unit 1
c no need for elev bands either since cannot do redistribution with hydro
      else
        nhydunit=1
        nhydunitmx=1
        nband=1
        nbandsunit=1
        do narea=1,nareat
          if(nstp(1,narea).gt.0)then
           ncellhydunit(1)=ncellhydunit(1)+1
          end if
        end do
      end if


c precip interpolation domain map
      if(ipptdomain.eq.1)then
        if(iomsg.eq.1)write(*,*)'Opening precip interpolation domain
     -   map '
        call mapread(pptdomainmap)
        narea1=0
        do narea=1,nareat
          npptdmap(narea)=int(rarray(narea))
c index of first non-masked grid-cell in the narea sequence for each domain
          if(narea1(npptdmap(narea)).eq.0)then
            if(nstp(1,narea).gt.0)then
              narea1(npptdmap(narea))=narea
            end if
          end if
        end do
      else
        npptdmap=1
        do narea=1,nareat
          if(narea1(1).eq.0)then
            if(nstp(1,narea).gt.0)then
              narea1(1)=narea
            end if
          end if
        end do
      end if



c topographic similarity index (tsi) maps
      if(iredisrunoff.eq.1)then
        if(ihydro.eq.0)then
          write(*,*)'Error -must have a watershed map if redistributing'
          write(*,*)'snow or runoff - ie. ihydro must=1 on mapprm.prm'
          stop 1
        end if

        if(iomsg.eq.1)write(*,*)'Opening tsi map'
        call mapread(tsimap)


c normalize the tsi's within bands in watersheds- ie so sum to 1
        tsitotwatband=0.
        ncellband=0
        do narea=1,nareat
          if(nstp(1,narea).gt.0)then
            tsiwatband(narea)=rarray(narea)
            nunit=nhydunit(narea)
            if(nunit.gt.0)then
              if(tsiwatband(narea).ge.0.)then
                ncellband(nband(narea),nunit)=
     -           ncellband(nband(narea),nunit)+1
                tsitotwatband(nband(narea),nunit)=
     -           tsitotwatband(nband(narea),nunit)+tsiwatband(narea)
              else
                 tsisnwband(narea)=-99
              end if
            end if
          end if
        end do

        tsitotsnwband=0
        do narea=1,nareat
          if(nstp(1,narea).gt.0)then
            nunit=nhydunit(narea)
            if(nunit.gt.0)then
              if(tsiwatband(narea).ge.0.)then
                tsimean=tsitotwatband(nband(narea),nunit)/
     -           float(ncellband(nband(narea),nunit))
                tsimx=tsimean*tsimxsnw
                tsisnwband(narea)=amin1(tsiwatband(narea),tsimx)
                tsitotsnwband(nband(narea),nunit)=
     -           tsitotsnwband(nband(narea),nunit)+tsisnwband(narea)
               else
                tsisnwband(narea)=-99
              end if
            end if
          end if
        end do

c sum number of cells with tsi value
c use to check if a watershed only has missing values for tsi
        do nunit=1,nhydunitmx
          ncellunit(nunit)=ncellband(1,nunit)+ncellband(2,nunit)+
     -     ncellband(3,nunit)
        end do

c normalize
        do narea=1,nareat
          if(nstp(1,narea).gt.0)then
            nunit=nhydunit(narea)
            if(nunit.gt.0)then
              if(tsiwatband(narea).ge.0.)then
                if(tsitotwatband(nband(narea),nunit).gt.0.)then
                  tsiwatband(narea)=tsiwatband(narea)/
     -             tsitotwatband(nband(narea),nunit)
                else
                  tsiwatband(narea)=-99.
                end if
                if(tsitotsnwband(nband(narea),nunit).gt.0.)then
                  tsisnwband(narea)=tsisnwband(narea)/
     -             tsitotsnwband(nband(narea),nunit)
                else
                  tsisnwband(narea)=-99.
                end if
              end if
            end if
          end if
        end do
c recalculate totals
        tsitotwatband=0
        tsitotsnwband=0
        do narea=1,nareat
          if(nstp(1,narea).gt.0)then
            nunit=nhydunit(narea)
            if(nunit.gt.0)then
              tsitotwatband(nband(narea),nunit)=
     -          tsitotwatband(nband(narea),nunit)+tsiwatband(narea)
              tsitotsnwband(nband(narea),nunit)=
     -          tsitotsnwband(nband(narea),nunit)+tsisnwband(narea)
            end if
          end if
        end do

c determine source/sink cells
        tsitotsnkband=0.
        do narea=1,nareat
          if(nstp(1,narea).gt.0)then
            nunit=nhydunit(narea)
            if(nunit.gt.0)then
              if(tsiwatband(narea).ge.0..and.
     -          ncellband(nband(narea),nunit).gt.0)then
                tsimean=tsitotwatband(nband(narea),nunit)/
     -            float(ncellband(nband(narea),nunit))
                if(tsiwatband(narea).gt.tsimean)then
                  isink(narea)=2
                  tsitotsnkband(nband(narea),nunit)=
     -              tsitotsnkband(nband(narea),nunit)+tsiwatband(narea)
                else
                  isink(narea)=1
                end if
              else
                isink(narea)=-99
               end if
             end if
          end if
        end do



c this acts as a flag, needs a value in any event
      else
        ncellunit=0
        nbandsunit=1
      end if



c geothermal map
      if(igeotherm.eq.1)then
        if(iomsg.eq.1)write(*,*)'Opening geotherm map'
        call mapread(geothermmap)
        do narea=1,nareat
          geotherm(narea)=int(rarray(narea))
        end do
      end if






      if(nspcon.gt.0)then

c read in animal range (force) map names
        open(2,file=adjustl(parmpath//'rangemaps.prm'))
        emmigareamap='   '
        read(2,nml=rangemaps)
        do nscn=1,nspcon
          if(nfmapt(nscn).gt.nfrcx)then
           write(*,*)'Program can only handle ',nfrcx,
     -       ' force maps'
           stop 1
          end if
        end do
        close(2)
       

c read in map of preferred area 
        if(prefmap(1:4).ne.'    '.and.prefmap(1:4).ne.'None'.and.
     -    prefmap(1:4).ne.'NONE'.and.prefmap.ne.'none')then
          if(iomsg.eq.1)write(*,*)'Opening animal hab pref map'
          call mapread(prefmap)
          do narea=1,nareat
            prefar(narea)=int(rarray(narea))
          end do  
        end if

c culling area map
        if(cullmap(1:4).ne.'    '.and.cullmap(1:4).
     -    ne.'None'.and.cullmap(1:4).ne.'NONE'.and.
     -    cullmap.ne.'none')then
          call mapread(cullmap)
          do narea=1,nareat
            cullarea(narea)=int(rarray(narea))
          end do
        end if

      end if

c read in animal water source maps - each water map (nwt) has two parts,
c 1-total discharge (m3/d for cell)
c 2-minimum distance to water (km)
      if(nwatr.gt.0)then
        do nwt=1,nwatr
 
c         dmx=0
 
          if(iomsg.eq.1)write(*,*)'Opening animal water dist map ',
     -    wmapdis(nwt)
           
          call mapread(wmapdis(nwt))
          do narea=1,nareat
            watdist(nwt,narea)=rarray(narea)
c           dmx=amax1(dmx,watdist(nwt,narea))
          end do  
c         if(dmx.lt.1000)then
c           write(*,*)
c           write(*,*)'Max on distance to water map =',dmx,
c     -       ' - are units in meters? '
c         end if
          

          wmapdsc(nwt)=adjustl(wmapdsc(nwt))
          if(wmapdsc(nwt)(1:4).ne.'    '.and.wmapdsc(nwt)(1:4).
     -    ne.'None'.and.wmapdsc(nwt)(1:4).ne.'NONE'.and.
     -    wmapdsc(nwt).ne.'none')then
           if(iomsg.eq.1)write(*,*)'Opening water discharge map'
            call mapread(wmapdsc(nwt))
            do narea=1,nareat
              watdsch(nwt,narea)=rarray(narea)
            end do
          end if

        end do  

      end if

c if running cells, override maps now
      if(iruncells.eq.1)then
c override soil 
        if(nsoilover.gt.0)then
          write(*,*)'Overriding soil data in mapdata.f with soil type',
     -     nsoilover
          nstp=nsoilover
        end if
c override of veg type
        if(nvegover.gt.0)then
          write(*,*)'Overriding input data on veg types from mapdata.f'
          write(*,*)' and soil type data with vegetation type ',nvegover
          vegtype=nvegover 
        end if

c set a scratch array to 1 and 0 depending on if selected cell
        rarray=0.
        do n=1,numcells
          narea=idcel(irunrow(n),iruncol(n))
          if(narea.eq.0)then
            write(*,*)'A selected cell is not in the simulated window '
            write(*,*)'Cell # in list on runcells.txt ',n
            write(*,*)'Cell cartesian row/col - ',irunrow(n),iruncol(n)
            stop 1
          end if
          rarray(narea)=1.
        end do

c mask out non-selected cells
        do narea=1,nareat
          ix=int(rarray(narea))
          if(ix.eq.0)then
            nstp(1,narea)=0
          end if
        end do

      end if    


c output mask
      if(ioutmask.eq.1)then
        write(*,*) ' Notice - An output mask is being used in this run '
        write(*,*)
        if(iomsg.eq.1)write(*,*)'Opening outmask map'
        call mapread(outmask)
        do narea=1,nareat
          maskout(narea)=int(rarray(narea))
        end do
      else
        maskout=1
      end if


c animal number in masked areas as an output
      if(nspcon.gt.0.and.ioutanmask.ge.1)then
        if(iomsg.eq.1)write(*,*)'Opening animaloutmask map ',anmaskmap
        call mapread(anmaskmap)
        nanmskareas=0
        do narea=1,nareat
          outanmsk(narea)=int(rarray(narea))
          n=outanmsk(narea)
          nanmskareas=max(nanmskareas,n)
        end do

        open(2,file=adjustl(parmpath//'anmaskcats.prm'))
        read(2,*)nanmskcats
        ncat=0
        do n=1,nanmskcats
          ncat=ncat+1
          read(2,*)nmskpop(ncat),nmskarea(ncat)
        end do
        close(2)
      end if


c region map for diversity
      if(iregionmap.eq.1)then
        if(iomsg.eq.1)write(*,*)'Opening region map'
        call mapread(regionmap)
        do narea=1,nareat
          regions(narea)=int(rarray(narea))
        end do
      end if


c--------------------------------------------------------------------------

c define the facet (location, veg patch) pointer array
      narea=0
      nfact=0
      do nr=nfrow,nlrow
        do nc=nfcol,nlcol
          narea=narea+1
          do nsub=1,nsubar
            do nfac=1,nfacet
              nfact=nfact+1
c             nfi=nfacet*(nsub-1)+nfac
c             nfpnt(nfac,nsub,narea)=narea+nareat*(nfi-1)
              nfpnt(nfac,nsub,narea)=nfact
            end do
          end do
        end do
      end do  

c find total number of simulated areas using soilmap as mask
      nareas=0
      nareasout=0
      nsubs=0
      nfacs=0
      do narea=1,nareat 
        if(nstp(1,narea).ne.0)then
          nareas=nareas+1
          if(maskout(narea).eq.1)then
            nareasout=nareasout+1
          end if
          do nsub=1,nsubar
            if(subcvr(nsub,narea).gt.0.)then
              nsubs=nsubs+1
              do nfac=1,nfacet
                nfacs=nfacs+1
              end do
            end if
          end do
        end if
      end do

      if(nareasout.eq.0)then
         write(*,*)'No cells included in the output mask '
         write(*,*)'or simulated window has no cells '
         write(*,*)'not masked out on the soil map'
         stop 1
      end if

c find area in km2 simulated (not masked, and in the window)
      simkm2=float(nareas)*cellsz

c---------------------------------------------------------------------------

c write out pointer indices, row, col, etc, and soil types to a file
      if(ilocsfl.eq.1)then 
        open(2 ,file=adjustl(outpath//'locs.out'))
        write(2,*)'This file shows relationships of row,col,subarea,'
        write(2,*)' facet with pointers nf or nloc ,'
        write(2,*)' and the soil type for each'
        write(2,*)
        write(2,*)'Total cells in rectangular domain',nareat
        write(2,*)'Total non-masked cells ',nareas
        write(2,*)'Total subarea locations with subcvr>0 ',nsubs
        write(2,*)'Total facet locations simulated ',nfacs
        write(2,*)
        nrmskmn=100000
        nrmskmx=0
        ncmskmn=100000
        ncmskmx=0
        narea=0
        do nr=nfrow,nlrow
          do nc=nfcol,nlcol
            narea=narea+1
            ir=nrow-nr
            ic=nc-1
            if(nstp(1,narea).gt.0)then
              nrmskmn=min0(nr,nrmskmn)
              nrmskmx=max0(nr,nrmskmx)
              ncmskmn=min0(nc,ncmskmn)
              ncmskmx=max0(nc,ncmskmx)
            end if
          end do
        end do
        write(2,*)'Min and max non-masked rows ',nrmskmn,nrmskmx
        write(2,*)'Min and max non-masked cols ',ncmskmn,ncmskmx
        irmn=nrow-nrmskmn
        irmx=nrow-nrmskmx
        icmn=ncmskmn-1
        icmx=ncmskmx-1
        write(2,*)'Min and Max nonmasked rows in IDRISI- ',irmn,irmx
        write(2,*)'Min and Max nonmasked cols in IDRISI- ',icmn,icmx
        write(2,*)
        write(2 ,*)'nrow   ncol  irow  icol   narea  nsub  nfac'  
     -  //' nf   nstp  nveg ntrcov elev slope aspect ppt tsiwat '
     -  //'nhydunit isink'
        narea=0
        do nr=nfrow,nlrow
          do nc=nfcol,nlcol

            narea=narea+1
            ir=nrow-nr 
            ic=nc-1

            do nsub=1,nsubar
              if(subcvr(nsub,narea).gt.0.)then
                do nfac=1,nfacet

                  if(nstp(nsub,narea).ne.0)then
                    write(2,100)nr,nc,ir,ic,narea,nsub,nfac,
     -              nfpnt(nfac,nsub,narea),nstp(nsub,narea),
     -              vegtype(nsub,narea),treecovtype(nsub,narea),
     -              elev(narea),slope(narea),
     -              aspect(narea),
     -              tsiwatband(narea),nhydunit(narea),isink(narea)
                  end if
100               format(4(i4,2x),i6,1x,2(i4,1x),i7,2x,3(i4,2x),i5,2x,
     -            i2,2x,i3,2x,f8.2,3x,i4,3x,i1)
                end do
              end if
            end do  
          end do  
        end do  
        close(2)
      end if

c ------------------------------------------------------------------------------

c define the diagnostic grid cells

c check if diag cell is within window
      do n=1,ndiagt
        if(nrdiag(n).lt.nfrow.or.nrdiag(n).gt.nlrow.or.
     -    ncdiag(n).lt.nfcol.or.ncdiag(n).gt.nlcol)then
          write(*,*)'Diagnostic cell is not in simulated window'
          write(*,*)
          write(*,*)'Simulated window ' 
          write(*,*)'- Cartesian coordinates - '
          write(*,*)'nfrow nlrow nfcol nlcol ',nfrow,nlrow,nfcol,nlcol
          write(*,*)'- IDRISI system '
          write(*,*)'nfrow nlrow nfcol nlcol ',nrow-nfrow,nrow-nlrow,
     -    nfcol-1,nlcol-1
          write(*,*)
          write(*,*)'Diagnostic cell '
          write(*,*)'Cartesian row and column ',nrdiag(n),ncdiag(n)
          write(*,*)'IDRISI row and column    ',nrow-nrdiag(n),
     -     ncdiag(n)-1
          stop 1
        end if
      end do 
c grid-cell pointer indices for the diag. cells
      do n=1,ndiagt
        nadiag(n)=idcel(nrdiag(n),ncdiag(n))
      end do
c define the diagnostic facet
      if(nsdiag.gt.nsubar.or.nfdiag.gt.nfacet)then
        write(*,*)'nsdiag>nsubar or nfdiag>nfacet '
        stop 1
      end if
      nldiag=nfpnt(nfdiag,nsdiag,nadiag(1))
c check if diagn. location is out of range
      if(nstp(1,nadiag(1)).eq.0.or.nldiag.eq.0)then
        write(*,*)' Error  - Diagnostic cell, subarea, or facet '
        write(*,*)'          is masked, out of bounds, or not simulated'
        write(*,*)
        write(*,*)'          Check locs.out file '
        write(*,*)'          (created if flag on spacedat.prm is on) '
        write(*,*)'          soil type (nstp)=0 means masked '
        stop 1
      end if
      if(nsdiag.gt.nsubar.or.nfdiag.gt.nfacet)then
        write(*,*)'Error - Diagnostic subarea or facet is larger than'
        write(*,*)'        number of subareas or facets simulated '
        stop 1
      end if

cMBC2021
      nv=vegtype(nsdiag,nadiag(1))
      if(plantspp(nspdiag,nfdiag,nv).eq.0)then
        write(*,*)'diagnostic species does not exist on the diagnostic'
     -  ,' grid cell subarea facet '
        write(*,*)'nspdiag,nfdiag,nveg,vegtype', nspdiag,nfdiag,nv
        write(*,*)'nadiag nsdiag',nadiag(1),nsdiag
        stop 1
      end if



c check if animal pop. output cell in bounds
      if(nrpop.gt.0.and.ncpop.gt.0)then
        nareapop=idcel(nrpop,ncpop)
        if(nstp(1,nareapop).eq.0)then
          write(*,*)'Error - cell selected for animal population output'
          write(*,*)'        is masked or out of bounds '
          stop 1
        end if
      end if

c--------------------------------------------------------------------------
c write out spatial data for the diagnostic location 

      open(2,file=adjustl(outpath//'dlocs.out'))

      if(ndiagt.gt.0)then
      
        write(2,*)'File "Location on diagrpt.out" - '
        do n=1,ndiagt
            nrdiagi=nrow-nrdiag(n)
            ncdiagi=ncdiag(n)-1
          
            nrdiaga=nrow-nrdiag(n)+1
            ncdiaga=ncdiag(n)
             
            narea=idcel(nrdiag(n),ncdiag(n))

          write(2,*)' cell ',n,' row/col ',nrdiag(n),ncdiag(n),
     -    ' area',narea
          write(2,*)' idrisi     (col 0 left, row 0 top) row/col ',
     -    nrdiagi,ncdiagi
          write(2,*)' ascii/grid (col 1 left, row 1 top) row/col ',
     -    nrdiaga,ncdiaga
        end do 
      end if
      write(2,*)
      if(nldiag.gt.0)then
        write(2 ,*)'Runtime Diagnostic files (diag1-4.out) '
        write(2,*)' row  ',nrdiag(1),' column - ',ncdiag(1)
        write(2 ,*)'  subarea  ',sbname(nsdiag),'   facet  ',
     -   fcname(nfdiag)
        write(2 ,*)' location pointer  ',nldiag
        write(2,*)' Elevation ',elev(nadiag(1)),
     -  ' Soil Type ',nstp(nsdiag,nadiag(1))
      end if
      close(2)

c perform a check for inconsistent data layers
c     call mapcheck(nareat,nsubar)

      return
      end

      subroutine mapcheck(nareat,nsubar)
      include 'arraysiz.inc'
      include 'grdvar2.inc'
      include 'sppmix.inc'
      include 'grdvar8.inc'

c routine to check that values on veg, topo, water maps
c are not nodata where soils map is DATA
      do narea=1,nareat
      
           if(nstp(1,narea).gt.0)then           
              if(elev(narea).le.0)then
                  write(*,*) 'elev nodata but soils has value'
                  write(*,*)'narea', narea
                  stop 1
              end if

              if(slope(narea).lt.0)then
                  write(*,*) 'slope nodata but soils has value'
                  write(*,*)'narea',narea
                  stop 1
              end if

              if(aspect(narea).lt.0)then
                  write(*,*) 'aspect nodata but soils has value'
                  write(*,*)'narea',narea
                  stop 1
              end if

              do nsub=1,nsubar

                if(vegtype(1,narea).lt.0)then
                   write(*,*) 'veg nodata but soils has value'
                    write(*,*)'narea',narea
                    stop 1
                end if

                if(watdist(1,narea).lt.0)then
                   write(*,*) 'watdist nodata but soils has value'
                    write(*,*)'narea',narea
                    stop 1
                end if

              end do

          end if
        end do

c routine to check that values on veg, topo, water maps
c are not DATA where soils map is NODATA
      do narea=1,nareat
           if(nstp(1,narea).eq.0)then           
              if(elev(narea).ge.0)then
                  write(*,*) 'elev data but soils nodata'
                  write(*,*)'narea', narea
                  stop 1
              end if

              if(slope(narea).ge.0)then
                  write(*,*) 'slope data but soils nodata'
                  write(*,*)'narea',narea
                  stop 1
              end if

              if(aspect(narea).ge.0)then
                  write(*,*) 'aspect data but soils nodata'
                  write(*,*)'narea',narea
                  stop 1
              end if

              do nsub=1,nsubar

                if(vegtype(1,narea).ge.0)then
                  write(*,*) 'veg data but soils nodata'
                  write(*,*)'narea',narea
                  stop 1
                end if

                if(watdist(1,narea).ge.0)then
                  write(*,*) 'watdist data but soils nodata'
                  write(*,*)'narea',narea
                  stop 1
                end if

              end do
      
            end if
        end do


        return
        end
