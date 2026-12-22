      subroutine wdysizesdump
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'wdprm.inc'
      include 'statew.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'species.inc'
      include 'plprm.inc'
      include 'wcvspp.inc'
      include 'pathname.inc'
      include 'baseppt.inc'

c should be dimensioned to >= nspmx - max number of plant bins
      character*12 fname(15)

      data fname/'wdcvsp01.txt','wdcvsp02.txt','wdcvsp03.txt',
     -'wdcvsp04.txt','wdcvsp05.txt','wdcvsp06.txt','wdcvsp07.txt',
     -'wdcvsp08.txt','wdcvsp09.txt','wdcvsp10.txt','wdcvsp11.txt',
     -'wdcvsp12.txt','wdcvsp13.txt','wdcvsp14.txt','wdcvsp15.txt'/

      real cancvrsz(npsizx,nsptx)

c dump out woody cover by size class and species at the end of the run


c loop over species
      do 1 nsp=1,nspmx   

      close(38)
      open(38,file=adjustl(outpath//fname(nsp))) 

c loop over grid cells
c cellsz is in km2, find cellw in m

      cellw=sqrt(cellsz)*1000.
      narea=0

      do 2 nr=nfrow,nlrow
      do 3 nc=nfcol,nlcol

      narea=narea+1

      if(nstp(1,narea).eq.0)then
        do n=1,6
          cancvrsz(n,nsp)=-999.
        end do
        go to 4
      end if

c handle only one subarea
      nsub=1
c      do 20 nsub=1,nsubar
c      if(subcvr(nsub,narea).eq.0.)go to 20

c MBC2026 A-16 (notes/158, M-288): zero once per cell, before the facet loop.
c It was zeroed inside the loop, so the shrub facet (the last) wiped the
c tree facet's values and the file held no tree cover.
        do nsiz=1,6
          cancvrsz(nsiz,nsp)=0.
        end do

        do nfac=2,nfacet
          nf=nfpnt(nfac,nsub,narea)


          nspt=nspec(nsp,nf)

          if(nspt.ne.0)then
            if(nwdysp(nspt).gt.0)then

              do n=1,6
                nsiz=npsize(n,nsp,nfac,nsub)

c smooth transition of root and canopy areas between size classes
c g/plant = g/m2 * m2/km2 * plants/km2
                if(tnum(nsp,n,nf).gt.0.)then
                  plsiz=wdsize(nsp,n,nf)*1.e6/tnum(nsp,n,nf)
                  if(nsiz.eq.1)then
                    canar=xyinter(plsiz,0.,sbsize(nsiz,nspt),
     -               0.,wcarea(nsiz,nspt))
                  else
                    canar=xyinter(plsiz,sbsize(nsiz-1,nspt),
     -               sbsize(nsiz,nspt),wcarea(nsiz-1,nspt),
     -               wcarea(nsiz,nspt))
                  end if
                else
                  plsiz=0
                  canar=0
                end if

c m2 area/m2 ground = trees/km2 * 1.e-6km2/m2 * m2 area/tree


c aerial canopy cover - wcarea is aerial canopy cover per plant in a stand
                cancvrsz(nsiz,nsp)=tnum(nsp,n,nf)*1.e-6*canar
c overlap - visible canopy only
                cancvrsz(nsiz,nsp)=cancvrsz(nsiz,nsp)/
     -            (1.+canoverlap(nspt))

              end do  


            end if
          end if

        end do  



c find the easting and northing of the cell - meters
        cleast=(float(nc-1)+.5)*cellw + xllcrnr
        clnorth=(float(nr-1)+.5)*cellw + yllcrnr


        write(38,100)cleast,clnorth,(cancvrsz(n,nsp),n=1,6)
100     format(f10.0,3x,f10.0,3x,6(f10.4,2x))

4      continue 


c20    continue


3     continue
2     continue





1     continue


 
      return
      end
