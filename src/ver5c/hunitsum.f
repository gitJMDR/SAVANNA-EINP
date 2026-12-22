      subroutine hunitsum(nout,narea)

c sum water flows over facets in a cell - for hydrounit output unit nout
      include 'arraysiz.inc'
      include 'watrfl.inc'
      include 'tvars.inc'
      include 'runcon.inc'
      include 'species.inc'
      include 'grdvar3.inc'
      include 'landhydr.inc'
      include 'state.inc'
      include 'pptwk.inc'

      totrun=0
      totron=0
      totdrn=0
      totbev=0
      totsnev=0
      tottrn=0
      totint=0

      ion=0
      do nsub=1,nsubar
        if(irunof(nsub).eq.2)ion=1
      end do

      do nsub=1,nsubar
        if(subcvr(nsub,narea).gt.0.)then

          do nfac=1,nfacet
            cvr=cvrloc(nfac,nsub,narea)

            if(nsubar.eq.1)then
              totrun=totrun+arunoff(nsub,nfac)*cvr
            else
              if(ion.eq.0)then
                totrun=totrun+arunoff(nsub,nfac)*cvr
              else
                if(irunof(nsub).eq.2)then
                  totrun=totrun+arunoff(nsub,nfac)*cvr
                  totron=totron+runonw(nsub)*cvr
                end if
              end if
            end if


            totdrn=totdrn+
     -       ((adrng(nsub,nfac,3)+draindt(nsub,nfac,3)))*cvr
            totbev=totbev+bsevdm(nsub,nfac)*cvr
            totsnev=totsnev+asnwevap(nsub,nfac)*cvr
            tottrn=tottrn+atransp(nsub,nfac)*cvr
            totint=totint+ainterc(nsub,nfac)*cvr


          end do
        end if
      end do

      huppt(nout)=huppt(nout)+pptdt(narea)
      hurun(nout)=hurun(nout)+totrun
      huron(nout)=huron(nout)+totron
      hudrn(nout)=hudrn(nout)+totdrn
      hubev(nout)=hubev(nout)+totbev
      husnwev(nout)=husnwev(nout)+totsnev
      hutrn(nout)=hutrn(nout)+tottrn
      huint(nout)=huint(nout)+totint
      huflwin(nout)=huflwin(nout)+flowinmm(narea)


      return
      end
