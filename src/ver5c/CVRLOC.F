      function cvrloc(nfac,nsub,narea)
c fraction cover of a facet on a whole grid-cell
      include 'arraysiz.inc'
      include 'grdvar3.inc'
      if(nfac.eq.1)cvrloc=1.-wdcvr(nsub,narea)-shcvr(nsub,narea)
      if(nfac.eq.2)cvrloc=wdcvr(nsub,narea)
      if(nfac.eq.3)cvrloc=shcvr(nsub,narea)
      cvrloc=cvrloc*subcvr(nsub,narea)
      return
      end
