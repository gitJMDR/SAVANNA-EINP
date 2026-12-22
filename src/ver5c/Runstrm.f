      subroutine runstrm(narea,nsub,nfac,nf,nst,pptst,runoff)
c estimate runoff proportion for a storm
c nr,nc,nst are row, col, soil type
      include 'arraysiz.inc'
      include 'slprm.inc'
      include 'species.inc'
      include 'state.inc'
      include 'plprm.inc'
      include 'runcon.inc'
      include 'grdvar2.inc'
      include 'csom.inc'

      cvr=cvrfac(nfac,nsub,narea)
c condition class based on  herb biomass 
      bhrb=0
      do nsp=1,nspmx
        nspt=nspec(nsp,nf)
        if(nspt.gt.0)then
          if(nwdysp(nspt).eq.0)then
           bhrb=bhrb+gbiom(nsp,nf)+wood(nsp,nf)+
     -     dedb(nsp,nf)
          end if
        end if
      end do
c litter effect
      blitr=(smetcis(1,nf)+sstrcis(1,nf))*2.5
      btot=(bhrb+blitr)/(cvr+1.e-6)
      cnd=alint(btot,biorun(1,1,nst),2)
c correct for effect of woody plants
      if(nfac.ge.2)cnd=cnd-wdreten

c unusual but if cnd=0 assume runoff=0
      if(cnd.eq.0.)then
        runoff=0.
        return
      end if

c compute retention parameter
      sum=0.
      do l=1,nlay
        if(wtblwt(l,nfac,nsub).gt.0.)then
          sw=swatr(l,nf)+wtblwt(l,nfac,nsub)
        else
          sw=swatr(l,nf)
        end if
        sum=sum+wf(l,nst)*(slul(l,nst)-sw)/slul(l,nst)
      end do
      sum=amax1(0.,sum)

      smx=1000./cnd-10.
      s = smx * (1.0 - sum)
      if(s.le.0.)s=0.



      call scsrun(pptst,s,runoff)

      return
      end
