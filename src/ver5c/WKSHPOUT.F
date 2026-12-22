      subroutine wkshopout(totppt,totbev,tottrn,totint)
c a routine developed to produce output for tree-grass workshop
c for non-spatial runs only, one subarea, one herb species, one tree species
c arguements input - total water budget for grid-cell
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'faccum.inc'
      include 'wdprm.inc'
      include 'grdvar3.inc'
      include 'species.inc'
      real area(6)


      narea=1
      nsub=1
      ncel=1

c vars are in g/m2 subarea, scale up to grid-cell by mult by subarea cover
c     cvr=cvrsub(nsub,narea)
c assume one subarea here
      cvr=1.

c herbs on both herb and woody facets
      nsp=1
      anpphb=0
      bnpphb=0
      tbiohb=0
      do nfac=1,2
        nf=nfpnt(nfac,nsub,narea)
        anpphb=anpphb+fsnpp(nsp,nsub,nfac,ncel)*cvr
        bnpphb=bnpphb+fbnpp(nsp,nsub,nfac,ncel)*cvr
        tnpphb=anpphb+bnpphb
        tbiohb=tbiohb+(gbiom(nsp,nf)+wood(nsp,nf)+dedb(nsp,nf))*cvr
      end do

c the woody plants
      nfac=2
      nf=2
      nsp=2
      anpptr=fsnpp(nsp,nsub,nfac,ncel)*cvr
      bnpptr=fbnpp(nsp,nsub,nfac,ncel)*cvr
      tnpptr=anpptr+bnpptr
      tbiotr=(gbiom(nsp,nf))*cvr
      wbiotr=(wood(nsp,nf)+woodcrs(nsp,nf))*cvr
      totevtr=totbev+tottrn+totint
           
      basal=0
      nsp=2
      nf=2
c S51: sdiam/cdiam are dimensioned (npsizx,nsptx) -- their second index is the
c plant TYPE, not the per-location bin. Same defect as the fixed Treerep.f:73.
c nspt was never set in this routine; get it from the species map for this bin.
      nspt=nspec(nsp,nf)
      do n=1,6
        nsiz=npsize(n,nsp,nfac,nsub)
        if(sdiam(nsiz,nspt).lt.0.)then
          area(n)=tnum(nsp,n,nf)*.01*3.14*(cdiam(nsiz,nspt)/2.)**2
        else
          area(n)=tnum(nsp,n,nf)*.01*3.14*(sdiam(nsiz,nspt)/2000.)**2
        end if
        basal=basal+area(n)
      end do

      tim=nyear+float(month-1)/12.
      write(82,810)tim,anpphb,bnpphb,tnpphb,tbiohb,
     -      anpptr,bnpptr,tnpptr,tbiotr,wbiotr,
     -      basal,trcancvr(nsub,narea),
     -      tottrn,totevtr,totppt
810   format(11(f8.2,','),f8.3,3(',',f8.2))

      return
      end


