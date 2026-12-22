
      subroutine wdszcl(narea)
c compute allometric parameters based on current size
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'plprm.inc'
      include 'grdvar3.inc'
      include 'wdprm.inc'
      include 'species.inc'

      do nsub=1,nsubar
        if(subcvr(nsub,narea).gt.0.)then
          do nfac=2,nfacet
            nf=nfpnt(nfac,nsub,narea)

            do nsp=1,nspmx
              nspt=nspec(nsp,nf)
              if(nspt.gt.0)then
              if(nwdysp(nspt).gt.0)then
          

c find what size class each age class is in
                do n=1,6
c g/plant =g/m2 * km2/plants * m2/km2
                  if(tnum(nsp,n,nf).gt.0)then
                    siz=wdsize(nsp,n,nf)*1.e6/tnum(nsp,n,nf)
                    if(siz.le.sbsize(1,nspt))then
                      nsiz=1
                    else if(siz.gt.sbsize(6,nspt))then
                      nsiz=6
                    else
                      do nn=2,6
                        if(siz.gt.sbsize(nn-1,nspt).
     -                     and.siz.le.sbsize(nn,nspt))nsiz=nn
                      end do
                    end if
                    npsize(n,nsp,nfac,nsub)=nsiz
                  else
                    npsize(n,nsp,nfac,nsub)=1
                  end if
                end do

              end if
              end if
            end do
          end do
        end if
      end do
      return
      end
