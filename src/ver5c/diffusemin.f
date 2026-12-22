      subroutine diffusemin(narea)

c diffuse mineral N out of facet 
c when cover gets low and N conc. gets
c high relative to subarea conc.


      include 'runcon.inc'
      include 'arraysiz.inc'
c MBC2026 A-14 (notes/154): ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'csom.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'slprm.inc'
      include 'watrfl.inc'
      real effcv(2,2)

      real effwt(2,2)

      data effcv/0.05,1.,.15,0.05/
      data effwt/0.,0.,.5,1./

c MBC2026 A-17 (notes/159, M-205): the two soil-layer loops below run to nlay,
c the soil layer count read from soil.prm (Init.f). They ran to 3 and to nfacet
c (the facet count), right only because both equal nlay = 3 on this deck.
c tminn keeps the dimension 3 of the other soil-layer arrays (csom.inc,
c slprm.inc, watrfl.inc); Init.f stops at start-up unless 1 <= nlay <= 3.
      real tminn(3)
      

      do nsub=1,nsubar

        nst=nstp(nsub,narea)

        tminn=0
        do nfac=1,nfacet
          nf=nfpnt(nfac,nsub,narea)
          do l=1,nlay
            tminn(l)=tminn(l)+sminerl(l,1,nf)
          end do
        end do


        do nfac=1,nfacet
          nf=nfpnt(nfac,nsub,narea)
          cvr=cvrfac(nfac,nsub,narea)


          if(cvr.lt..5)then

            do l=1,nlay
              rwc=(swtravg(nsub,nfac,l)-wltp(l,nst))/
     -         (fcap(l,nst)-wltp(l,nst))

              eqmin=cvr*tminn(l)
c max rate is .3 of the difference in g/m2 between facet and subarea per wk
c the rate slows as soil dries
c the rate increases as facet cover decreases
              diff=(sminerl(l,1,nf)-eqmin)*
     -         .3*alint(rwc,effwt,2)
     -          * alint(cvr,effcv,2)
              if(diff.gt.0.)then
                sminerl(l,1,nf)=sminerl(l,1,nf)-diff
                if(lgc_onn.ne.0)call lgcb(lgc_ndfn+l-1,-diff,nf)
                do nfac1=1,nfacet
                   nf1=nfpnt(nfac1,nsub,narea)
c MBC2026 D-94 (notes/54): was +diff*cvr, i.e. every recipient facet credited
c by the SOURCE facet's cover cvr, so the 3 facets received 3*diff*cvr while
c only diff was debited at line 57 -- net diff*(3*cvr-1) of mineral N created
c from nothing every step a cvr<0.5 facet held excess N. The facet covers sum
c to 1 (CVRFAC.F), so crediting each recipient by ITS OWN cover sums the
c credits back to exactly diff = the amount removed. Conservative redistribution.
                   if(lgc_onn.ne.0)call lgcpre(sminerl(l,1,nf1))
                   sminerl(l,1,nf1)=sminerl(l,1,nf1)
     -              +diff*cvrfac(nfac1,nsub,narea)
                   if(lgc_onn.ne.0)
     -               call lgcinc(lgc_ndfn+l-1,sminerl(l,1,nf1),nf1)
                end do
              end if
            end do    

          end if
        end do

      end do


      return
      end
