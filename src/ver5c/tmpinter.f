      subroutine tmpinter
c interpolate temperatures using monthly lapse rate corrections for elevation

      include 'arraysiz.inc'
      include 'baseppt.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar6.inc'
      include 'templit.inc'
      include 'runcon.inc'
      include 'filenam.inc'
      include 'pathname.inc'
      include 'pptintdom.inc'
      real tempbase(nbasemx)

c loop over grid cells
c cellsz is in km2, find cellw in m
      cellw=sqrt(cellsz)*1000.
      narea=0
      do 1 nr=nfrow,nlrow
      do 3 nc=nfcol,nlcol
        narea=narea+1
        if(nstp(1,narea).ne.0)then

c find the easting and northing of the cell - meters
          cleast=(float(nc-1)+.5)*cellw + xllcrnr
          clnorth=(float(nr-1)+.5)*cellw + yllcrnr
c find distance to bases in meters
          do nbase=1,nbasest
            xd=cleast-bseast(nbase)
            yd=clnorth-bsnorth(nbase)
            disb(nbase)=sqrt(xd*xd  +  yd*yd)
            ipik(nbase)=0
          end do  

          do item=1,2
            ipik=0

            if(item.eq.1)then
c note change of sign of lapse rate
              tlapse= -tlapsn(month)
              do i=1,nbasest
                tempbase(i)=tminbase(i,month)
              end do
            else if(item.eq.2)then
              tlapse= -tlapsd(month)
              do i=1,nbasest
                tempbase(i)=tmaxbase(i,month)
              end do
            end if

c find the nearest base stations to the point (cell) w data
            do i=1,nbasest
              if(tempbase(i).ge.-98.)then
                 imiss(i)=0
               else
                 imiss(i)=1
               end if
            end do  
            n=0
            do i=1,nbasest
              if(imiss(i).eq.0)n=n+1
            end do

c use at most 4
            nbmax=min0(n,4)
c pick the closest station, then the second, then the third, etc
c continue until nbmax stations are picked, store indices in nmin(l)
            do l=1,nbmax
              dmn=1.e+12
              do nbase=1,nbasest
                if(ipik(nbase).eq.0.and.imiss(nbase).eq.0)then
                  if(disb(nbase).lt.dmn)then
                    nmin(l)=nbase
                    dmn=disb(nbase)
                  end if
                end if
              end do   
              ipik(nmin(l))=1
            end do  


c estimate estm based on inverse distance weighted mean and elevation
c but if n<3 or r**2 <.1 or slope<0 of regression on elevation then
c don't use it, take inverse distance weighted mean only
            wttot=0.
            estot=0.
            npower=2      
c           npower=1
            do 2 l=1,nbmax
             is=nmin(l)
             if(imiss(is).ne.1)then
c all distance should be in meters, convert to km to keep small distance wt.
                d=disb(is)/1000.
c               d=disb(is)
                dswt=1./(d**npower)
                wttot=wttot+dswt

                tmpx= tempbase(is) +
     -             (float(elev(narea))-bselev(is))*tlapse
                estot=estot+tmpx*dswt

             end if
2           continue
            
            if(wttot.gt.0.)Then
              tmp=estot/wttot
            else
              if(item.eq.1)tmp=tminavg(month)
              if(item.eq.2)tmp=tmaxavg(month)
            end if
            if(item.eq.1)tmnarea(narea)=tmp
            if(item.eq.2)tmxarea(narea)=tmp

          end do

        end if

3     continue
1     continue


      return
      end
