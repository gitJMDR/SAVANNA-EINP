      subroutine smasscon(nsub,narea,ocv0,ocv1,wcv0,wcv1,scv0,
     -             scv1)

      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'grdvar3.inc'
      include 'csom.inc'
      include 'species.inc'
      include 'plprm.inc'

c when facet cover changes on a subarea gradually
c make the mass/facet area remain constant - ie. no transfer of mass among facets
        do nfac=1,nfacet
          nf=nfpnt(nfac,nsub,narea)

          if(nfac.eq.1)then
            cv1=ocv1
            cv0=ocv0
          elseif(nfac.eq.2)then
            cv1=wcv1
            cv0=wcv0
          else
            cv1=scv1
            cv0=scv0
          end if

          
          ratio=cv1/cv0
          if(cv0.lt..006)ratio=1.
          ratio=amin1(ratio,1.9)
          ratio=amax1(ratio,0.1)


          do l=1,2
            smetabe(l,1,nf)=smetabe(l,1,nf)*ratio
            sstruce(l,1,nf)=sstruce(l,1,nf)*ratio
            ssom1e(l,1,nf)=ssom1e(l,1,nf)*ratio
            smetcis(l,nf)=smetcis(l,nf)*ratio
            sstrcis(l,nf)=sstrcis(l,nf)*ratio
            ssom1ci(l,nf)=ssom1ci(l,nf)*ratio
            scrswdc(l,nf)=scrswdc(l,nf)*ratio
            scrswde(l,1,nf)=scrswde(l,1,nf)*ratio
          end do
          ssom2ci(nf)=ssom2ci(nf)*ratio
          ssom2e(1,nf)=ssom2e(1,nf)*ratio
          ssom3ci(nf)=ssom3ci(nf)*ratio
          ssom3e(1,nf)=ssom3e(1,nf)*ratio
          do l=1,3
            sminerl(l,1,nf)=sminerl(l,1,nf)*ratio
          end do

c plants - do not do overstory woodies as they define the cover
c ie g/m2 facet determines facet cover, so effect of a change in facet cover
c on g/mw facet is already accounted for by the change in cover (it drove it)
          do nsp=1,nspmx
            nspt=nspec(nsp,nf)
            if(nspt.gt.0)then
              if((nwdysp(nspt).eq.0).or.
     -           (nfac.eq.2.and.nwdysp(nspt).eq.1))then
                gbiom(nsp,nf)=gbiom(nsp,nf)*ratio
                do m=1,nlfage
                   ageleaf(nsp,m,nf)=ageleaf(nsp,m,nf)*ratio
                end do
                dedb(nsp,nf)=dedb(nsp,nf)*ratio
                flowerseed(nsp,nf)=flowerseed(nsp,nf)*ratio
                wood(nsp,nf)=wood(nsp,nf)*ratio
                root(nsp,nf)=root(nsp,nf)*ratio
                crown(nsp,nf)=crown(nsp,nf)*ratio
                woodcrs(nsp,nf)=woodcrs(nsp,nf)*ratio
                rootcrs(nsp,nf)=rootcrs(nsp,nf)*ratio
                rsrvs(nsp,nf)=rsrvs(nsp,nf)*ratio

                plantn(nsp,nf)=plantn(nsp,nf)*ratio
                dedn(nsp,nf)=dedn(nsp,nf)*ratio
                flowerseedn(nsp,nf)=flowerseedn(nsp,nf)*ratio
                cagw(nsp,nf)=cagw(nsp,nf)*ratio
                if(nwdysp(nspt).eq.1)then
                  do n=1,6
                    wdsize(nsp,n,nf)=wdsize(nsp,n,nf)*ratio
                    cwsize(nsp,n,nf)=cwsize(nsp,n,nf)*ratio
                    gbsize(nsp,n,nf)=gbsize(nsp,n,nf)*ratio
                    tnum(nsp,n,nf)=tnum(nsp,n,nf)*ratio
                  end do
                end if

              end if
            end if
          end do

        end do

      return
      end

