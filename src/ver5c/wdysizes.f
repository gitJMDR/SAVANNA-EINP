      subroutine wdysizes(nsp,nspt,nf,nfac,nsub,plsize,crdiam,plntht,
     -stdiam)
c calculate sizes of plants, based on allometry, and using interpolation
c this smooths out discreet differences of the size classes
      include 'arraysiz.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'wdprm.inc'
      real plsize(6),crdiam(6),plntht(6),stdiam(6)

              twd=0.
              do n=1,6
c g/plant = g/m2 * m2/km2 * plants/km2
                if(tnum(nsp,n,nf).gt.0.)then
                  plsize(n)=wdsize(nsp,n,nf)*1.e6/tnum(nsp,n,nf)
                  plsize(n)=amin1(sbsize(6,nspt),plsize(n))
                  twd=twd+wdsize(nsp,n,nf)
                else
                  plsize(n)=0
                end if

                sz=plsize(n)
                nsiz=npsize(n,nsp,nfac,nsub)
                if(nsiz.eq.1)then
                  crdiam(n)=xyinter(sz,0.,sbsize(nsiz,nspt),
     -             0.,cdiam(nsiz,nspt))
                  plntht(n)=xyinter(sz,0.,sbsize(nsiz,nspt),
     -             0.,cantop(nsiz,nspt))
                  stdiam(n)=xyinter(sz,0.,sbsize(nsiz,nspt),
     -             0.,sdiam(nsiz,nspt))

                else
                  crdiam(n)=xyinter(sz,sbsize(nsiz-1,nspt),
     -             sbsize(nsiz,nspt),cdiam(nsiz-1,nspt),
     -             cdiam(nsiz,nspt))
                  plntht(n)=xyinter(sz,sbsize(nsiz-1,nspt),
     -             sbsize(nsiz,nspt),cantop(nsiz-1,nspt),
     -             cantop(nsiz,nspt))
                 stdiam(n)=xyinter(sz,sbsize(nsiz-1,nspt),
     -             sbsize(nsiz,nspt),sdiam(nsiz-1,nspt),
     -             sdiam(nsiz,nspt))

                end if

              end do


      return
      end

      function xyinter(x,x1,x2,y1,y2)
      xyinter=y1+(x-x1)*(y2-y1)/(x2-x1)
      return
      end
