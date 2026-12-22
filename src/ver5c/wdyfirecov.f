      subroutine wdyfirecov(nsp,nf,nfac,nsub,narea,nsev,
     - scrchgb,scrchwd,scrchcw, burngb,burnwd,burncw,tnewpl,tresprt)
      include 'arraysiz.inc'
      include 'fireprm.inc'
      include 'wdprm.inc'
      include 'statew.inc'
      include 'runcon.inc'
      include 'plprm.inc'
      include 'species.inc'

      real scrchwd(npsizx),burnwd(npsizx)
      real scrchgb(npsizx),burngb(npsizx)
      real scrchcw(npsizx),burncw(npsizx)
      real tnewpl(nsppx),tresprt(nsppx)
      real dth(npsizx)
c the post-fire cover option

c find cover of each species
      nspt=nspec(nsp,nf)

      if(inumcov(nspt).eq.2)then

        precovsp=0
        do n=1,6
          nsiz=npsize(n,nsp,nfac,nsub)
          cancov=tnum(nsp,n,nf)*1.e-6*wcarea(nsiz,nspt)
          precovsp=precovsp+cancov
        end do

        pstcovsp=precovsp*pstfirewdycvr(nspt,nsev)

c m2canopyarea/tree
c plants/m2 = m2cover/m2ground * plant/m2
c plants/m2 * m2/km2 = plants/km2
        sz1fracs=sbsizesdlg(nspt)/sbsize(1,nspt)
        sz1fracr=sbsizersprt(nspt)/sbsize(1,nspt)

c a fraction from new establishment, a fraction from resprout
        tnewpl(nsp)=prfirecovgerm(nspt,nsev)*pstcovsp*1.e6/
     -   (wcarea(1,nspt)*sz1fracs)
        tresprt(nsp)=(1.-prfirecovgerm(nspt,nsev))*pstcovsp*1.e6/
     -   (wcarea(1,nspt)*sz1fracr)

      end if

c a fraction of prefire numbers
      if(inumcov(nspt).eq.1)then
        tn=0
        do n=1,6
         tn=tn+tnum(nsp,n,nf)
        end do
        tnewpl(nsp)=prfirecovgerm(nspt,nsev)*
     -      pstfirewdycvr(nspt,nsev)*tn
        tresprt(nsp)=(1.-prfirecovgerm(nspt,nsev))*
     -      pstfirewdycvr(nspt,nsev)*tn
      end if



c plant responses by species
      nspt=nspec(nsp,nf)

c store prefire numbers
      do n=1,6
        pfnum(n)=tnum(nsp,n,nf)
      end do

c plant mortality - all in burned area
      do n=1,6
        dth(n)=fburn(nsev)*pfnum(n)
        tnum(nsp,n,nf)=tnum(nsp,n,nf)-dth(n)
      end do


c fractions of biomass in scorch and flame zones
c for this simple method, assume all in flame zone, none in scorch
      do n=1,6
        scrchwd(n)=0.
        scrchgb(n)=0.
        scrchcw(n)=0.
        burnwd(n)=fburn(nsev)*wdsize(nsp,n,nf)
        burngb(n)=fburn(nsev)*gbsize(nsp,n,nf)
        burncw(n)=fburn(nsev)*cwsize(nsp,n,nf)
      end do

      end
