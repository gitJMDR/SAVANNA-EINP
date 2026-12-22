      subroutine mapread(fname)
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'grdvar4.inc'
      include 'grdvar6.inc'
      include 'pathname.inc'
      integer (kind=2) i2data
      character*1 chdata
      character*45 fname,docfile
      character*10 head
      

c the IDRISI binary formats (mapfmt=1,4)
      if(mapfmt.eq.1.or.mapfmt.eq.4)then
        fname=adjustr(fname)
c  read header file to see if integer or real
c  ndattyp=1 - integer (2byte),  ndattyp=2 - real (4byte), =3-byte (1byte)
        if(mapfmt.eq.1)then
          docfile=fname(1:41)//'.doc'
          docfile=adjustl(docfile)
          mapin=3
        elseif(mapfmt.eq.4)then
          docfile=fname(1:41)//'.rdc'
          docfile=adjustl(docfile)
          mapin=4
        end if

        fname=adjustl(fname)
        open(9,file=adjustl(gispath//docfile),iostat=ierr)
c MBC2026 S52 (notes/60): every non-soil GIS map's own rows/cols/cell-size
c were parsed into throwaway scalars (idum twice, xdum five times) and never
c compared against the master grid, which Mapdata.f:341 establishes from the
c SOIL map. A map on a different grid was therefore read cell-for-cell into
c the wrong landscape with no crash, no NaN and no OOB -- a silent
c whole-landscape misalignment. Capture the geometry and abort on a
c mismatch, in the same spirit as the S49 Mapdata.f:345/720 guards.
c Guarded on nrow/ncol/cellw being set, so a call made before the soil map
c has established the grid cannot fire it spuriously.
        call headerin(mapin,nrowmap,ncolmap,zmx,xdum,xdum,xdum,xdum,
     -  cellwmap,nodata,nfiletype,ndattype,9)
        close(9)
c NB the cell-size comparison is conditional on the map DECLARING one: several
c of the deck's own rasters carry "resolution : unknown" in their .rdc (e.g.
c aspect_500m), so headerin returns cellw=0 for them. Rows and cols are always
c present and are the check that actually binds.
        if(nrow.gt.0.and.ncol.gt.0)then
          if(nrowmap.ne.nrow.or.ncolmap.ne.ncol.or.
     -       (cellw.gt.0..and.cellwmap.gt.0..and.
     -        abs(cellwmap-cellw).gt.1.e-3*cellw))then
            write(*,*)'GIS map does not match the master grid set by '
     -      //'the soil map - ',docfile
            write(*,*)'map  : nrows=',nrowmap,' ncols=',ncolmap,
     -      ' cell=',cellwmap
            write(*,*)'grid : nrows=',nrow   ,' ncols=',ncol   ,
     -      ' cell=',cellw
            write(*,*)'stopping'
            stop 1
          end if
        end if
        if(ierr.ne.0)then
          write(*,*)'Error trying to open .doc file- ',gispath//docfile
          stop 1
        end if

c some problem with either the compiler or the processor or OS in using ichar() to convert
c a byte value of 139 - limit to the 0-127 range of the ascii character sequence
        if(ndattype.eq.3.and.zmx.gt.127)then
          write(*,*)'Not recommended to use byte GIS data if '
     -    //'max value >128 '
          write(*,*)'GIS map - ',docfile
          stop 1
        end if


c       if(iomsg.eq.1)write(*,*)'Opening ',gispath//fname
        if(ndattype.eq.1)open(9,file=adjustl(gispath//fname),
     -  access='direct',recl=2,iostat=ierr)
        if(ndattype.eq.2)open(9,file=adjustl(gispath//fname),
     -  access='direct',recl=4,iostat=ierr)
        if(ndattype.eq.3)open(9,file=adjustl(gispath//fname),
     -  access='direct',recl=1,iostat=ierr)
        if(ierr.ne.0)then
          write(*,*)'Error trying to open map file- ',gispath//fname
          stop 1
        end if
        nrec=0
        do nrr=1,nrow
          nr=nrow-nrr+1
          do nc=1,ncol
            nrec=nrec+1
c don't try to put into an element of rarray that is outside of the
c window defined by nfrow-nlrow, nfcol-nlcol
c but need to increment nrec so get right value off maps
c when we are in the window
            if(nr.ge.nfrow.and.nr.le.nlrow.and.
     -         nc.ge.nfcol.and.nc.le.nlcol)then
              narea=idcel(nr,nc)
              if(ndattype.eq.1)then
                read(9,rec=nrec)i2data
                rarray(narea)=float(i2data)
              else if(ndattype.eq.2)then
                read(9,rec=nrec)rarray(narea)
              elseif(ndattype.eq.3)then
                read(9,rec=nrec)chdata
                i2data=ichar(chdata)
                rarray(narea)=float(i2data)
              end if
            end if
          end do
        end do
      end if

 
 
c the ARCINFO Grid and GRASS formats
c The top row on the file is the top of the map, but the
c first row in the model is the bottom row of the map. - so flip data
c note fills only from nfrow-nlrow and nfcol-nlcol into array

      if(mapfmt.eq.2.or.mapfmt.eq.3)then
c       if(iomsg.eq.1)write(*,*)'Opening ',gispath//fname
        open(9,file=adjustl(gispath//fname),iostat=ierr)
        if(ierr.ne.0)then
          write(*,*)'Error trying to open map file- ',gispath//fname
          stop 1
        end if

c deal with either 5 or 6 line header
        do i=1,5
          read(9,'(a)')head
        end do
        read(9,'(a)')head
        if(head(1:6).ne.'nodata'.and.head(1:6).ne.'NODATA')then
          backspace(9)
        end if

        narea=0

        do  nrr=1,nrow
          nr=nrow-nrr+1
          read(9,*)(rdat1(nc),nc=1,ncol)
          if(nr.ge.nfrow.and.nr.le.nlrow)then
            do nc=1,ncol
              if(nc.ge.nfcol.and.nc.le.nlcol)then
                narea=idcel(nr,nc)
                rarray(narea)=rdat1(nc)
              end if
            end do
          end if
        end do
      end if

c MBC2026 C-13 (notes/218, M-255): read-only hook: the checksum of a
c vegetation map's values for the state's provenance (Statesv.f svxmap)
      call svxmap(fname)
      close(9)
      return
      end

