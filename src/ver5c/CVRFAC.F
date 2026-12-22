      function cvrfac(nfac,nsub,narea)
c fraction root zone cover of a facet on a subarea (m2facet/m2subarea)
      include 'arraysiz.inc'
      include 'grdvar3.inc'
      if(nfac.eq.1)then
        cvrfac=1.-wdcvr(nsub,narea)-shcvr(nsub,narea)
      elseif(nfac.eq.2)then
        cvrfac=wdcvr(nsub,narea)
      elseif(nfac.eq.3)then
        cvrfac=shcvr(nsub,narea)
      end if
c this is taken care of in woodycvr
c     cvrfac=amax1(cvrfac,1.e-6) 
      return
      end

      function cancvrfac(nfac,nsub,narea)
c fraction canopy cover of a facet on a subarea (m2facet/m2subarea)
c tree and shrub facets only
      include 'arraysiz.inc'
      include 'grdvar3.inc'
      if(nfac.eq.2)then
        cancvrfac=trcancvr(nsub,narea)
      elseif(nfac.eq.3)then
        cancvrfac=shcancvr(nsub,narea)
      end if
c     cancvrfac=amax1(cancvrfac,1.e-6) 
      return
      end
