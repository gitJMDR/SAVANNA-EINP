
      subroutine diversity

c calculate Shannon-Weiner diversity of vegetation structure
c on the landscape for specified regions

c call once to sum totals
c call again to calculate proportions

      include 'arraysiz.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'runcon.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'species.inc'
      include 'plprm.inc'
      include 'wdprm.inc'

      real biotot(nsptx,npsizx,10),cvrtot(nsptx,npsizx,10)
      real divbioreg(10),divcvrreg(10)

      biotot=0
      cvrtot=0
      nregions=0

      do narea=1,nareat
        if(nstp(1,narea).gt.0)then


          nregion=regions(narea)
          nregions=max0(nregions,nregion)

          do nsub=1,nsubar
            do nfac=1,nfacet
              nf=nfpnt(nfac,nsub,narea)

              do nsp=1,nspmx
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
     -                    0.,wcarea(nsiz,nspt))
                        else
                          canar=xyinter(plsiz,sbsize(nsiz-1,nspt),
     -                     sbsize(nsiz,nspt),wcarea(nsiz-1,nspt),
     -                     wcarea(nsiz,nspt))
                        end if
                      else
                        plsiz=0
                        canar=0
                      end if

c aerial canopy cover - wcarea is aerial canopy cover per plant in a stand
c m2 area/m2 ground = trees/km2 * 1.e-6km2/m2 * m2 area/tree
                      cancvr=tnum(nsp,n,nf)*1.e-6*canar


c sum total or find proportions of total
                      biotot(nspt,n,nregion)=biotot(nspt,n,nregion)
     -                  +gbsize(nsp,n,nf)
                      cvrtot(nspt,n,nregion)=cvrtot(nspt,n,nregion)+
     -                  cancvr
         
                    end do

c add herbaceous leaf (green plus brown)
                  else
                    biotot(nspt,1,nregion)=biotot(nspt,1,nregion)+
     -              gbiom(nsp,nf)+wood(nsp,nf)+dedb(nsp,nf)

                  end if
                end if

              end do
c end species loop

            end do
          end do
c end facet and subarea loops

      



        end if
      end do  


c by region

      divbioreg=0
      divcvrreg=0
 
      do nregion=1,nregions

        bioall=0
        cvrall=0
        do nspt=1,nptyp 
          if(nwdysp(nspt).eq.0)nmx=1
          if(nwdysp(nspt).gt.0)nmx=6
          do n=1,nmx
            if(biotot(nspt,n,nregion).gt.0.)then
              bioall=bioall+biotot(nspt,n,nregion)
            end if
            if(cvrtot(nspt,n,nregion).gt.0.)then
              cvrall=cvrall+cvrtot(nspt,n,nregion) 
            end if
          end do
        end do
 
        sumprb=0.
        sumprcv=0.         
        do nspt=1,nptyp 
          if(nwdysp(nspt).eq.0)nmx=1
          if(nwdysp(nspt).gt.0)nmx=6
          do n=1,nmx
            if(biotot(nspt,n,nregion).gt.0.001)then
              prb=biotot(nspt,n,nregion)/bioall
                          if(prb.le.0.)write(39,*)'prb',biotot(nspt,n,nregion),bioall,
     -nspt,n,nregion                      
              sumprb=sumprb+prb*alog(prb)
            end if
            if(cvrtot(nspt,n,nregion).gt.0.001)then
              prcv=cvrtot(nspt,n,nregion)/cvrall
              sumprcv=sumprcv+prcv*alog(prcv)
            end if
          end do
        end do

        divbioreg(nregion)=sumprb
        divcvrreg(nregion)=sumprcv


      end do

 

c over all regions
      bioall=0
      cvrall=0
      do nregion=1,nregions

        do nspt=1,nptyp 
          if(nwdysp(nspt).eq.0)nmx=1
          if(nwdysp(nspt).gt.0)nmx=6
          do n=1,nmx
            if(biotot(nspt,n,nregion).gt.0.001)then
              bioall=bioall+biotot(nspt,n,nregion)
            end if
            if(cvrtot(nspt,n,nregion).gt.0.001)then
              cvrall=cvrall+cvrtot(nspt,n,nregion) 
            end if
          end do
        end do

      end do
 
      sumprb=0.
      sumprcv=0.         
      do nregion=1,nregions

        do nspt=1,nptyp 
          if(nwdysp(nspt).eq.0)nmx=1
          if(nwdysp(nspt).gt.0)nmx=6
          do n=1,nmx
            if(biotot(nspt,n,nregion).gt.0.001)then
              prb=biotot(nspt,n,nregion)/bioall
              sumprb=sumprb+prb*alog(prb)
            end if
            if(cvrtot(nspt,n,nregion).gt.0.001)then
              prcv=cvrtot(nspt,n,nregion)/cvrall
              sumprcv=sumprcv+prcv*alog(prcv)
            end if
          end do
        end do

      end do

      sumprb=-sumprb
      sumprcv=-sumprcv
      divbioreg=-divbioreg
      divcvrreg=-divcvrreg

      write(100,100)month,nyear,sumprb,sumprcv,
     -(divbioreg(i),i=1,nregions),(divcvrreg(i),i=1,nregions)
100   format(i3,2x,i4,'  diversity',2x,22(f6.2,2x))



      return
      end






