      subroutine headerin(mapin,nrows,ncols,zmax,xmin,xmax,ymin,ymax,
     -cellw,nodata,nfiltype,ndattype,nunit)
c read GIS file header
      character dumst4*36
      character*50 line50,blank
      character*36 infile36
      character*7 filetype,datatype
      data blank/'                                                   '/

c     ARC/GRID
      if(mapin.eq.1)then
            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
c check if trying to read a unix file on a dos machine
            do i=15,50
             n=ichar(line50(i:i))
             if(n.eq.10)then
               write(*,*)'Error-file lacks carriage returns at line end'
               write(*,*)'Use Unix2Dos program, or ftp from unix to dos'
               write(*,*)'or use IDRISI CRLF program '
               stop 1
             end if
            end do

            read(unit=infile36,fmt=*)ncols
            line50=blank

            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
            read(unit=infile36,fmt=*)nrows
            line50=blank
            
            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
            read(unit=infile36,fmt=*)xmin
            if(line50(1:9).eq.'xllcenter')then
              icenter=1
            else
              icenter=0
            endif
            line50=blank

            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
            read(unit=infile36,fmt=*)ymin
            line50=blank

            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
            read(unit=infile36,fmt=*)cellw
            line50=blank

            read(nunit,175)line50
            if(line50(1:6).eq.'NODATA'.or.line50(1:6).eq.'nodata')then
              inodata=1
            else
              inodata=0
            end if
            if(inodata.eq.1)then
              write(unit=infile36,fmt=*)line50(15:49)
              read(unit=infile36,fmt=*)nodata
              line50=blank
            else
              backspace(nunit)
            end if

            if(icenter.eq.1)then
              xmin=xmin-cellw/2.
              ymin=ymin-cellw/2.
            end if

            xmax=xmin+cellw*ncols
            ymax=ymin+cellw*nrows
      end if
c     GRASS
      if(mapin.eq.2)then
            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(7:40)
            read(unit=infile36,fmt=*)ymax
            line50=blank

            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(7:40)
            read(unit=infile36,fmt=*)ymin
            line50=blank

            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(6:40)
            read(unit=infile36,fmt=*)xmax
            line50=blank
            
            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(6:40)
            read(unit=infile36,fmt=*)xmin
            line50=blank
            

            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(6:40)
            read(unit=infile36,fmt=*)nrows
            line50=blank
            
            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(6:40)
            read(unit=infile36,fmt=*)ncols
            line50=blank


            cellw=(ymax-ymin)/nrows
      end if

c IDRISI16
c procedure - read doc file, write data to an internal file, 
c read data from internal file, so dont need to know format of data
      if(mapin.eq.3)then
            read(nunit,*)

            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
            read(unit=infile36,fmt=*)datatype
            line50=blank
            datatype=adjustl(datatype)
            if(datatype.eq.'real   '.or.datatype.eq.'Real   '.
     -      or.datatype.eq.'REAL   ')ndattype=2
            if(datatype.eq.'integer'.or.datatype.eq.'Integer'.
     -      or.datatype.eq.'INTEGER')ndattype=1
            if(datatype.eq.'byte   '.or.datatype.eq.'Byte   '.
     -      or.datatype.eq.'BYTE   ')ndattype=3
     
            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
            read(unit=infile36,fmt=*)filetype
            line50=blank
            filetype=adjustl(filetype)
            if(filetype.eq.'binary '.or.filetype.eq.'Binary '.
     -      or.filetype.eq.'BINARY ')nfiltype=1
            if(filetype.eq.'ascii  '.or.filetype.eq.'ASCII  '.
     -      or.filetype.eq.'Ascii  ')nfiltype=2


            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
            read(unit=infile36,fmt=*)ncols
            line50=blank
            
            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
            read(unit=infile36,fmt=*)nrows
            line50=blank

            read(nunit,*)
            read(nunit,*)
            read(nunit,*)

            read(nunit,175)line50
175         format(a50)
            write(unit=infile36,fmt=*)line50(15:49)
            read(unit=infile36,fmt=*)xmin
            line50=blank

            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
            read(unit=infile36,fmt=*)xmax
            line50=blank

            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
            read(unit=infile36,fmt=*)ymin
            line50=blank
            
            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
            read(unit=infile36,fmt=*)ymax
            line50=blank

            read(nunit,*)

            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
            dumst4=adjustl(line50(15:30))
            if(dumst4(1:7).ne.'unknown')then
              read(unit=infile36,fmt=*)cellw
            else
              cellw=0.
            end if
            line50=blank

            read(nunit,*)

            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
            dumst4=adjustl(line50(15:30))
            if(dumst4(1:7).ne.'unknown')then
              read(unit=infile36,fmt=*)zmax
            end if
            line50=blank

            read(nunit,*)
            read(nunit,*)

            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49) 
            dumst4=adjustl(line50(15:49))
            if(dumst4(1:4).ne.'none')then
c MBC2026 S49 (notes/55): inverted test -- ndattype 2=real, 1=integer, 3=byte (set
c identically in both branches, :123-128 / :231-236). The IDRISI32 twin at :317 uses
c .eq.2 to route REAL data through the real temp xnodata. Here .eq.1 sent REAL maps
c into a list-directed read of a decimal into the INTEGER nodata (a runtime input
c error) while integer maps needlessly used the real temp. Latent: EINP uses IDRISI32.
               if(ndattype.eq.2)then
                 read(unit=infile36,fmt=*)xnodata
                 nodata=xnodata
               else
                 read(unit=infile36,fmt=*)nodata
               end if
            end if
            line50=blank

            read(nunit,*)

      end if  


c IDRISI32
c procedure - read rdc file, write data to an internal file,
c read data from internal file, so dont need to know format of data
      if(mapin.eq.4)then
            read(nunit,*)

            read(nunit,175)line50
            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
            read(unit=infile36,fmt=*)datatype
            line50=blank
            datatype=adjustl(datatype)
            if(datatype.eq.'real   '.or.datatype.eq.'Real   '.
     -      or.datatype.eq.'REAL   ')ndattype=2
            if(datatype.eq.'integer'.or.datatype.eq.'Integer'.
     -      or.datatype.eq.'INTEGER')ndattype=1
            if(datatype.eq.'byte   '.or.datatype.eq.'Byte   '.
     -      or.datatype.eq.'BYTE   ')ndattype=3
     
            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
            read(unit=infile36,fmt=*)filetype
            line50=blank
            filetype=adjustl(filetype)
            if(filetype.eq.'binary '.or.filetype.eq.'Binary '.
     -      or.filetype.eq.'BINARY ')nfiltype=1
            if(filetype.eq.'ascii  '.or.filetype.eq.'ASCII  '.
     -      or.filetype.eq.'Ascii  ')nfiltype=2


            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
            read(unit=infile36,fmt=*)ncols
            line50=blank
            
            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
            read(unit=infile36,fmt=*)nrows
            line50=blank

            read(nunit,*)
            read(nunit,*)
            read(nunit,*)

            read(nunit,475)line50
475         format(a50)
            write(unit=infile36,fmt=*)line50(15:49)
            read(unit=infile36,fmt=*)xmin
            line50=blank

            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
            read(unit=infile36,fmt=*)xmax
            line50=blank

            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
            read(unit=infile36,fmt=*)ymin
            line50=blank
            
            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
            read(unit=infile36,fmt=*)ymax
            line50=blank

            read(nunit,*)

            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
            dumst4=adjustl(line50(15:30))
            if(dumst4(1:7).ne.'unknown')then
              read(unit=infile36,fmt=*)cellw
            else
              cellw=0.

            end if
            line50=blank

            read(nunit,*)

            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
            dumst4=adjustl(line50(15:30))
            if(dumst4(1:7).ne.'unknown')then
              read(unit=infile36,fmt=*)zmax
            end if
            line50=blank


            read(nunit,*)
            read(nunit,*)
            read(nunit,*)
            read(nunit,*)

            read(nunit,175)line50
            write(unit=infile36,fmt=*)line50(15:49)
            dumst4=adjustl(line50(15:49))
            if(dumst4(1:4).ne.'none')then
               if(ndattype.eq.2)then
                 read(unit=infile36,fmt=*)xnodata
                 nodata=xnodata
               else
                 read(unit=infile36,fmt=*)nodata
               end if
            end if
            line50=blank

            read(nunit,*)

      end if  


      return
      end
