      subroutine wdalloc(nspt,nsp,nf,nfac,nsub)
c calculate wood/(wood+root) and leaf/wood ratios and wood lai
c for the current size class distribution
c caution - temporary values
c params must be used in the facet/subarea loop this is called from
c will lose species values outside that loop
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'plprm.inc'
      include 'wdprm.inc'
      include 'species.inc'

      frt=0.
      fwt=0.
      rtt=0.
      gbt=0.
      wdt=0.
      rpt=0.
      tn=0
      do n=1,6
        nsiz=npsize(n,nsp,nfac,nsub)
        wd=sbsize(nsiz,nspt)*tnum(nsp,n,nf)
        wdt=wdt+wd
        fw=wd*pfbrbra(nsiz,nspt)
        fwt=fwt+fw
        gb=wd*ratiolfstm(nsiz,nspt)
        gbt=gbt+gb
        rt=rbsize(nsiz,nspt)*tnum(nsp,n,nf)
        rtt=rtt+rt
        fr=rt*pfrtrta(nsiz,nspt)
        frt=frt+fr
        rp=wd*ratiorpstm(nsiz,nspt)
        rpt=rpt+rp
        tn=tn+tnum(nsp,n,nf)
      end do
      if(tn.le.0.)then
        rtt=rbsize(1,nspt)
        wdt=sbsize(1,nspt)
        frt=pfrtrta(1,nspt)
        fwt=pfbrbra(1,nspt)
        gbt=ratiolfstm(1,nspt)
        rpt=ratiorpstm(1,nspt)
      end if
 
      tbio=wdt+rtt
      if(tbio.gt.0.)then
        prwood(nspt)=wdt/tbio
      else
        prwood(nspt)=0.
      end if
      if(wdt.gt.0.)then
        rlfstm(nspt)=gbt/wdt
        rrpstm(nspt)=rpt/wdt
        pfinewd(nspt)=fwt/wdt
      else
        rlfstm(nspt)=0.
        pfinewd(nspt)=0.
c MBC2026 S49: was rpt/wdt in the wdt<=0 branch (div by <=0 -> Inf/NaN); the two
c sibling ratios above are zeroed, so this should be 0 too. Byte-identical in the
c deck (wdt>0). notes/55.
        rrpstm(nspt)=0.
      end if
c fine root as prop of total roots
      pfinert(nspt)=frt/(rtt+1.e-6)
c ratio of leaf to fine roots
      rlffrts(nspt)=gbt/(frt+1.e-6)

      return
      end 

      subroutine wdalloc2(narea)
c calculate woody allometric parameters that need to be stored by
c facet - for use in lai calculations for whole grid cell
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'plprm.inc'
      include 'grdvar3.inc'
      include 'wdprm.inc'
      include 'species.inc'

      spwbrwt=0
      frlai=0

      do nsub=1,nsubar
        if(subcvr(nsub,narea).gt.0.)then
          do nfac=2,nfacet
            nf=nfpnt(nfac,nsub,narea)
            do nsp=1,nspmx
              nspt=nspec(nsp,nf)
              if(nspt.ne.0)then
                if(nwdysp(nspt).gt.0)then
c branch spec. wt.
                  wat=0
                  war=1.e-6
                  do n=1,6
                    nsiz=npsize(n,nsp,nfac,nsub)
                    wa=wcarea(nsiz,nspt)*tnum(nsp,n,nf)
                    wat=wat+spbrwt(nsiz,nspt)*wa
                    war=war+wa
                  end do
                  if(wat.gt.0.)then
                    spwbrwt(nspt,nfac,nsub)=wat/(war+1.e-6)
                  else
                    spwbrwt(nspt,nfac,nsub)=spbrwt(1,nspt)
                  end if

c Calculate prop. of leaf mass (lai) in each size class -
c changes with tnum (size class distribution),
c leaf mass = (g leaf/ g wood) * g wood/tree * # trees
                  totlai=0.
                  do n=1,6
                    nsiz=npsize(n,nsp,nfac,nsub)
c                    frlai(n,nspt,nfac,nsub)=ratiolfstm(nsiz,nspt)*
c     -               wdsize(nsp,n,nf)
                    frlai(n,nspt,nfac,nsub)=gbsize(nsp,n,nf)
                    totlai=totlai+frlai(n,nspt,nfac,nsub)
                  end do
                  if(totlai.gt.0.)then
                    do n=1,6
                      frlai(n,nspt,nfac,nsub)=frlai(n,nspt,nfac,nsub)/
     -                    totlai
                    end do
                  else
                    do n=1,6
                      frlai(n,nspt,nfac,nsub)=1./6.
                    end do
                  end if
                end if
              end if
            end do
          end do
        end if
      end do

      return
      end
