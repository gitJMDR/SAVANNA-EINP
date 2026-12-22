      subroutine ndviread
c read in an ndvi map for the month and use it to correct green biomass
c ie. use NDVI data as a model driver for green biomass
c the assumption will be that the fractions of green in different tissues
c and plant types will not change, just the total amount
c
c data must be as in an IDRISI binary integer file
      include 'arraysiz.inc'
      include 'ndvigr.inc'
      include 'runcon.inc'
      include 'grdvar4.inc'
      include 'grdvar6.inc'
      include 'state.inc'
      include 'grdvar3.inc'
      include 'species.inc'
      include 'plprm.inc'
      include 'pathname.inc'
      integer*2 i2data
      character*20 fname
c
      read(38,*)fname

      open(9,file=adjustl(gispath//fname),access='direct',recl=2)
      nrec=0
      do 1 nrr=1,nrow
        nr=nrow-nrr+1
        do 1 nc=1,ncol
          nrec=nrec+1
c don't try to put into an element of rarray that is outside of the
c window defined by nfrow-nlrow, nfcol-nlcol
c but need to increment nrec so get right value off maps
c when we are in the window
          if(nr.ge.nfrow.and.nr.le.nlrow.and.
     -      nc.ge.nfcol.and.nc.le.nlcol)then

              narea=idcel(nr,nc)
              read(9,rec=nrec)i2data
c predicted green from the ndvi*100 data
              predgrn=grndvi0 + grndvi1*float(i2data)
              if(predgrn.lt.0.)predgrn=0.
c adjust green biomass
              tgrn=.001

              do nsub=1,nsubar
                if(subcvr(nsub,narea).gt.0.)then
                  cvrsub=subcvr(nsub,narea)
                  do nfac=1,nfacet
                    nf=nfpnt(nfac,nsub,narea)
                    do nsp=1,nspmx
                      nspt=nspec(nsp,nf)
                      if(nspt.ne.0)then
                        tgrn=tgrn+gbiom(nsp,nf)*cvrsub
                        if(nwdysp(nspt).eq.0)tgrn=tgrn+wood(nsp,nf)*
     -                    cvrsub
                      end if
                    end do 
                  end do
                end if
              end do

              do nsub=1,nsubar
                if(subcvr(nsub,narea).gt.0.)then
                  do nfac=1,nfacet
                    nf=nfpnt(nfac,nsub,narea)
                    do nsp=1,nspmx
                      nspt=nspec(nsp,nf)
                      if(nspt.ne.0)then
c really green*cvrsub =  (green*cvrsub)/tgrn * predgrn
c but divide out cvrsub on both sides to get -
                        gbiom(nsp,nf)=gbiom(nsp,nf)/tgrn * predgrn
                        do m=1,nlfage
                          ageleaf(nsp,m,nf)=.2*gbiom(nsp,nf)
                        end do
                        if(nwdysp(nspt).eq.0)wood(nsp,nf)=
     -                    wood(nsp,nf)/tgrn * predgrn
                      end if
                    end do
                  end do
                end if
              end do
c
          end if
1     continue
      close(9)
c
      return
      end
