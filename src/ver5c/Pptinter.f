      subroutine pptinter

c interpolate precipitation using monthly empirical corrections for elevation

      include 'arraysiz.inc'
      include 'baseppt.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar6.inc'
      include 'runcon.inc'
      include 'filenam.inc'
      include 'pathname.inc'
      include 'templit.inc'
      include 'pptintdom.inc'

c read surface map (isohyets, ndvi, or other) for precip interpol. if necessary
      if(iwthr.eq.3.or.iwthr.eq.5)then
        mm=month-1
        if(mm.eq.0)mm=12
        if(pptsurfmap(month).ne.pptsurfmap(mm))then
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
          do narea=1,nareat
            pptsurf(narea)=nint(rarray(narea))
          end do  
        end if
      end if

c perform a regression of base station data against elevation
c do for each regression domain

      if(iwthr.eq.2.or.iwthr.eq.3.or.iwthr.eq.5)then

        do nregd=1,npptdom

          nreg(nregd)=0
          do nbase=1,nbasest
            if(npptdstn(nbase).eq.nregd)then
              if(iwthr.eq.2)xx=bselev(nbase)
              if(iwthr.eq.3.or.iwthr.eq.5)xx=bspptsurf(nbase)
c exclude missing values (<0)
              if(pptbase(nbase,month).ge.0..and.xx.ge.0.)then
                nreg(nregd)=nreg(nregd)+1
                y(nreg(nregd))=pptbase(nbase,month)
                x(nreg(nregd))=xx
              end if
            end if
          end do

c only do regression if N=>3, otherwise, just a slope calc. based on 2 pts.
          if(nreg(nregd).ge.3)then
            call regress(nbasemx,nreg(nregd),x,y,slp(nregd),
     -      interc,rsq(nregd))
          else if(nreg(nregd).eq.2)then
            slp(nregd)=(y(1)-y(2))/(x(1)-x(2))
            rsq(nregd)=1.
          else
            slp(nregd)=0
            rsq(nregd)=0
          end if

        end do

      end if



c loop over grid cells
c cellsz is in km2, find cellw in m
      cellw=sqrt(cellsz)*1000.
      narea=0
      do nr=nfrow,nlrow
      do nc=nfcol,nlcol

        narea=narea+1
        if(nstp(1,narea).ne.0)then

          nregd=npptdmap(narea)

c find the easting and northing of the cell - meters
          cleast=(float(nc-1)+.5)*cellw + xllcrnr
          clnorth=(float(nr-1)+.5)*cellw + yllcrnr


c find distance to bases in meters
c mark stations outside a distance box for no use
          do nbase=1,nbasest
            xd=abs(cleast-bseast(nbase))
            yd=abs(clnorth-bsnorth(nbase))
            d=sqrt(xd*xd + yd*yd)
            if(d.le.distmax)then
              disb(nbase)=d
              iclose(nbase)=1
            else
              iclose(nbase)=0
            end if
          end do

c find the nbmax nearest base stations to the point (cell)
c find number stations w data
c if it is not close enough, mark it as missing so it will not be used
          do i=1,nbasest
            imiss(i)=1
            if(iclose(i).eq.1)then
              ipptb=pptbase(i,month)
              if(ipptb.ge.0)then
                imiss(i)=0
              else
                imiss(i)=1
              end if
              if(iwthr.eq.2.and.bselev(i).lt.0)imiss(i)=1
              if((iwthr.eq.3.or.iwthr.eq.5).and.bspptsurf(i).lt.0)
     -        imiss(i)=1

            end if
          end do

c check for no close enough stations
          n=0
          do i=1,nbasest
            if(iclose(i).eq.1)then
              if(imiss(i).eq.0)n=n+1
            end if
          end do

          if(n.eq.0)then
c            write(*,*)'Cell encountered with no weather'
c            write(*,*)'stations without missing data within the'
c            write(*,*)'minimum distance'
c            write(*,*)'see debug.out'
c            write(39,*)'narea ',narea
c            write(39,*)'stn xd yd '
c            do i=1,nbasest     
c              if(iclose(i).eq.1)then
c                xd=abs(cleast-bseast(i))
c                yd=abs(clnorth-bsnorth(i))
c                write(39,*)i,xd,yd
c              end if  
c            end do
c            write(*,*)'Press Ctl-Brk to stop'
c            pause
c to fix, set all stations to be available
             iclose=1
           end if
  


c use at most nptinter points
          nbmax=min0(n,nptinter)
c pick the closest station, then the second, then the third, etc
c continue until nbmax stations are picked, store indices in nmin(l)
          ipik=0
          do l=1,nbmax
            dmn=1.e+12

            do nbase=1,nbasest
              if(iclose(nbase).eq.1)then
                if(ipik(nbase).eq.0.and.imiss(nbase).eq.0)then
                  if(disb(nbase).lt.dmn)then
                    nmin(l)=nbase
                    dmn=disb(nbase)
                  end if
                end if
              end if
            end do

            ipik(nmin(l))=1
          end do


          if(iwthr.eq.2.or.iwthr.eq.5)then

            if(ipptdomain.eq.1)then
c use inverse distance-weighted value of slope from different domains
c use slopes for the domains of the stations that will be used in interpolation
              estsl=0
              wtsl=0
              do l=1,nbmax
                is=nmin(l)
                if(imiss(is).ne.1)then
                  n=npptdstn(is)
                  xd=abs(cleast-domctrx(n))/1000
                  yd=abs(clnorth-domctry(n))/1000
                  dis=sqrt(xd*xd+yd*yd)
                  diswt=1./(dis*dis)
                  if(nreg(n).ge.nregmin.and.rsq(n).ge.rsqmin.
     -            and.slp(n).gt.slpmin)then
                    estsl=estsl+diswt*slp(n)
                    wtsl=wtsl+diswt
c if not sign. regression, slope is taken as 0 and the 0 is still used in calculating
c inverse distance weighted mean slope
                  else
c                   estsl=estsl+diswt*0.
                    wtsl=wtsl+diswt
                  end if
                end if
              end do
              if(wtsl.gt.0)then
                sl=estsl/wtsl
              else
                sl=0
              end if

            else
              if(nreg(1).ge.nregmin.and.rsq(1).ge.rsqmin.
     -          and.slp(1).gt.slpmin)then
                sl=slp(1)              
              else
                sl=0.
              end if
            end if

          else
            sl=0 
          end if


c estimate estm based on inverse distance weighted mean and elevation
          wttot=0.
          estot=0.
          do l=1,nbmax
           is=nmin(l)
           if(imiss(is).ne.1)then

c all distances are in meters, convert to km to keep small distance wt.
              d=disb(is)/1000.
              d=amax1(d,1.)
              dswt=1./(d**npower)
              wttot=wttot+dswt

              if(sl.gt.0.)then
                 if(iwthr.eq.2)then
                   pptx= pptbase(is,month) +
     -                 (float(elev(narea))-bselev(is))*sl
                 end if
                 if(iwthr.eq.5)then
                   pptx= pptbase(is,month) +
     -                 (float(pptsurf(narea))-bspptsurf(is))*sl
                 end if
                 if(pptx.lt.0.)pptx=0.
                 estot=estot+pptx*dswt
               else
                 estot=estot+pptbase(is,month)*dswt
               end if

               if(iwthr.eq.3)then
                 pptx= pptbase(is,month) *
     -                (float(pptsurf(narea))/bspptsurf(is))
                 estot=estot+pptx*dswt
               end if

           end if

          end do

          if(wttot.gt.0.)then
            ppt(narea)=estot/wttot
          else
            ppt(narea)=0
          end if

        end if

      end do
      end do


      return
      end
