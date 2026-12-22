      subroutine headerout(mapout,mapunit,nrows,ncols,xmin,xmax,ymin,
     - ymax,cellw,nodata,zmaxval,zminval,nunit)
c write header to a GIS output file
c
      character varname*28, refsys*8
      data varname /' '/
      data refsys /'plane'/
c
      xllcrnr=xmin
      yllcrnr=ymin
      ynorth=ymax
      xeast=xmax 

      maxval=nint(zmaxval)
      minval=nint(zminval)
c             
c Arc/Grid format header
      if(mapout.eq.1)then
        write(nunit,100)ncols
100     format('ncols         ',i4)
        write(nunit,101)nrows
101     format('nrows         ',i4)
        write(nunit,102)xllcrnr
102     format('xllcorner     ',f10.2)
        write(nunit,103)yllcrnr
103     format('yllcorner     ',f10.2)
        icellw=cellw
        write(nunit,104)icellw
104     format('cellsiz       ',i6)
        write(nunit,105)nodata
105     format('NODATA_value  ',i5)
      end if
c
c GRASS format header
      if(mapout.eq.2)then
        ynorth=yllcrnr+float(nrows)*cellw
        xeast=xllcrnr+float(ncols)*cellw
        write(nunit,200)ynorth
200     format('NORTH: ',f10.2)
        write(nunit,201)yllcrnr
201     format('SOUTH: ',f10.2)
        write(nunit,202)xeast
202     format('EAST: ',f10.2)
        write(nunit,203)xllcrnr
203     format('WEST: ',f10.2)
        write(nunit,204)nrows
204     format('ROWS: ',i4)
        write(nunit,205)ncols
205     format('COLS: ',i4)
      end if
c
c IDRISI16 .doc file
      if(mapout.eq.3)then
        write(nunit,301)varname
301     format('file title  : ',a28)
        if(mapunit.eq.1)then
          write(nunit,302)
302       format('data type   : integer')
        elseif(mapunit.eq.2)then
          write(nunit,402)
402       format('data type   : real')
        end if
        write(nunit,304)
304     format('file type   : binary')
        write(nunit,305)ncols
305     format('columns     : ',i4)
        write(nunit,306)nrows
306     format('rows        : ',i4)
        write(nunit,307)refsys
307     format('ref. system : ',a8)
        write(nunit,308)
308     format('ref. units  : m')
        write(nunit,309)
309     format('unit dist.  : 1')
        write(nunit,310)xllcrnr
310     format('min. X      : ',f8.0)
        xeast=xllcrnr+float(ncols)*cellw
        write(nunit,311)xeast
311     format('max. X      : ',f8.0)
        write(nunit,312)yllcrnr
312     format('min. Y      : ',f9.1)
        ynorth=yllcrnr+float(nrows)*cellw
        write(nunit,313)ynorth
313     format('max. Y      : ',f9.1)
        write(nunit,314)
314     format('pos n error : unknown')
        write(nunit,315)cellw
315     format('resolution  : ',f7.1)
        if(mapunit.eq.1)then
          write(nunit,316)minval
316       format('min. value  : ',i6)
          write(nunit,318)maxval
318       format('max. value  : ',i6)
        elseif(mapunit.eq.2)then
          write(nunit,416)zminval
416       format('min. value  : ',e11.4)
          write(nunit,418)zmaxval
418       format('max. value  : ',e11.4)
        end if
        write(nunit,319)
319     format('value units : unknown')
        write(nunit,323)
323     format('value error : unknown')
        write(nunit,320)nodata
320     format('flag value  : ',i7)
        write(nunit,321)
321     format('flag def n  : no data')
        write(nunit,322)
322     format('legend cats : 0')
      end if

c IDRISI32 .rdc file

      if(mapout.eq.4)then
        write(nunit,700)
700     format('file format : IDRISI Raster A.1')
        write(nunit,701)varname
701     format('file title  : ',a28)
        if(mapunit.eq.1)then
          write(nunit,702)
702       format('data type   : integer')
        elseif(mapunit.eq.2)then
          write(nunit,703)
703       format('data type   : real')
        end if
        write(nunit,704)
704     format('file type   : binary')
        write(nunit,705)ncols
705     format('columns     : ',i4)
        write(nunit,706)nrows
706     format('rows        : ',i4)
        write(nunit,707)refsys
707     format('ref. system : ',a8)
        write(nunit,708)
708     format('ref. units  : m')
        write(nunit,709)
709     format('unit dist.  : 1')
        write(nunit,710)xllcrnr
710     format('min. X      : ',f8.0)
        xeast=xllcrnr+float(ncols)*cellw
        write(nunit,711)xeast
711     format('max. X      : ',f8.0)
        write(nunit,712)yllcrnr
712     format('min. Y      : ',f9.1)
        ynorth=yllcrnr+float(nrows)*cellw
        write(nunit,713)ynorth
713     format('max. Y      : ',f9.1)
        write(nunit,714)
714     format('pos n error : unknown')
        write(nunit,715)cellw
715     format('resolution  : ',f7.1)

        if(mapunit.eq.1)then
          write(nunit,716)minval
716       format('min. value  : ',i6)
          write(nunit,718)maxval
718       format('max. value  : ',i6)
          write(nunit,719)minval
719       format('display min : ',i6)
          write(nunit,720)maxval
720       format('display max : ',i6)

        elseif(mapunit.eq.2)then
          write(nunit,721)zminval
721       format('min. value  : ',e11.4)
          write(nunit,722)zmaxval
722       format('max. value  : ',e11.4)
          write(nunit,723)zminval
723       format('display min : ',e11.4)
          write(nunit,724)zmaxval
724       format('display max : ',e11.4)
        end if

        write(nunit,725)
725     format('value units : unknown')
        write(nunit,726)
726     format('value error : unknown')
        write(nunit,727)nodata
727     format('flag value  : ',i7)
        write(nunit,728)
728     format('flag def n  : no data')
        write(nunit,729)
729     format('legend cats : 0')
      end if

      return
      end
