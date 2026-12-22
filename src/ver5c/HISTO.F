
      subroutine histo(nsp,histlim,fr,fracc,ntot)
c compute histogram of array xarray
      include 'arraysiz.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'grdvar6.inc'
      include 'species.inc'
      include 'runcon.inc'
      dimension fr(10),fracc(10),histlim(11)
      integer nhisto(10)

      nhisto=0
      ntot=0
      nhisto=0
      do narea=1,nareat
        if(nstp(1,narea).gt.0.and.maskout(narea).eq.1)then

          ipresent=0
          if(nsp.gt.0)then
            do nsub=1,nsubar
            do nfac=1,nfacet
              nf=nfpnt(nfac,nsub,narea)
              nspt=nspec(nsp,nf)
              if(nspt.gt.0)ipresent=1
            end do
            end do
          else
           ipresent=1
          end if

          if(ipresent.eq.1)then

            ntot=ntot+1
            do ncl=1,10
              if(xarray(narea).ge.histlim(ncl).and.
     -        xarray(narea).lt.histlim(ncl+1))then
                 nhisto(ncl)=nhisto(ncl)+1
              end if
            end do
            if(xarray(narea).lt.histlim(1))nhisto(1)=nhisto(1)+1
            if(xarray(narea).ge.histlim(11))nhisto(10)=nhisto(10)+1

          end if

        end if
      end do  
 
      acc=0.
      do ncl=1,10
        fr(ncl)=float(nhisto(ncl))/float(ntot) * 100.
        acc=acc+fr(ncl)
        fracc(ncl)=acc
      end do 

      return
      end
