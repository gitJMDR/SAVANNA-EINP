      subroutine pnuptake(nfac,nsub,narea,nf,nspmx,nlay,dt,nst,nldiag,
     -   month,initcomp)
c plant N uptake - divide among species
      real soiln(nlay)
      include 'arraysiz.inc'
c MBC2026 A-14 (notes/154): ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'blockout.inc'
      include 'plprm.inc'
      include 'state.inc'
      include 'effnpp.inc'
      include 'tvars.inc'
      include 'csom.inc'
      include 'species.inc'
      include 'templit.inc'
      include 'slprm.inc'
      include 'nflows.inc'
      include 'statew.inc'
      include 'wdprm.inc'
      include 'sysacc.inc'

      real demand(nsppx),fnrtlay(nsppx)

 
c zero all flows - unused locations carry over
c OK-tnupl is zeroed in zflows
 

c first calculate g/m2 facet = g/m2sub * m2sub/m2fac
      cvr=cvrfac(nfac,nsub,narea)
 
c then calculate gN/m3 soil=g/m2/(mm*mm/m)
      do l=2,nlay
        gnfac=sminerl(l,1,nf)/(cvr+1.e-6)
        if(l.eq.2)thck=slthck(1,nst)+slthck(2,nst)
        if(l.eq.3)thck=slthck(3,nst)
        soiln(l)=gnfac/(thck*.001)
        soiln(l)=amax1(0.,soiln(l))
      end do

      do nsp=1,nspmx
        nspt=nspec(nsp,nf)
        if(nspt.ne.0)then
c temperature of herb when snow is at least <0
          if(nwdysp(nspt).eq.0.and.snowat(nf).gt.0.)then
            temppl=amin1(temper,0.)
          else
            temppl=temper
          end if
          eftm=2.**((temppl-20.)/10.)
          eftm=amin1(1.,eftm) 

c demand for N to support growth for current timestep
          growthn=glfgr(nsp)*leafn_age(2,1,nspt)  
     -              + wdgr(nsp)*stemnb(nspt)
     -              + rtgr(nsp)*rtnb(nspt) + crgr(nsp)*crwnnb(nspt)
          if(nwdysp(nspt).gt.0)then
            growthn=growthn+(wdgrc(nsp)+rtgrc(nsp))*cwrnc(nspt)
          end if
c demand to get N:B of current active biomass to max value
          defn=actvnbmx(nspt)*actvb(nsp)-actvn(nsp)
c temp effect only on deficit demand, is already affecting growth
          defn=amax1(0.,defn)*eftm
          demn=defn+growthn


c there are 2 layers for soil mineral N
c surface litter layer (1) is equil w. soil litter layer (2) in nupdate
          do l=2,nlay
            if(l.eq.2)then
              prtl=prootswl(nspt,1,nst)+prootswl(nspt,2,nst)
              if(prtl.gt.0.)then
c MBC2026 S49 (notes/55): precedence - only the 2nd term was divided by prtl. swc is
c the root-fraction-weighted mean RWC over layers 1-2, so the whole sum is divided by
c prtl (=p1+p2). Was masked while ew was a dead store; now that ew is applied it bites.
                swc=(rwc(1)*prootswl(nspt,1,nst)+rwc(2)*
     -           prootswl(nspt,2,nst))/prtl
              else
                swc=0.
              end if
            else
              prtl=prootswl(nspt,3,nst)
              swc=rwc(3)
            end if
            rootlay=root(nsp,nf)*prtl
            if(rootlay.gt.0.)then
c effect of dry soil 
              ew=alint(swc,efwnup(1,1,nspt),2)
c effect of soil N conc
              effncon= soiln(l)/(soiln(l)+upnkm(nspt))
c MBC2026 S49 (notes/55): was demn=demn*prtl*effncon, which CLOBBERED the total
c demand inside the layer loop, so layer 3 compounded layer 2's prtl*effncon.
c Each layer's demand is the original demand x that layer's own root fraction and
c N-availability, so write the product straight to tnupl and leave demn intact.
c MBC2026 S49 (notes/55): ew (the dry-soil limiter from the parameterized efwnup
c table, 0.,0.,.1,1. in every plant file) was computed at :83 and then DISCARDED.
c Its sibling effncon is applied here, and producer.f applies its own ew three times
c (:613,:670,:703), so the convention is to multiply it in. Approved S49.
              tnupl(nsp,l)=demn*prtl*effncon*ew
            end if

c allocate growth demand to layers in prop to roots

          end do

            
  

        end if


      end do

c again, only 2 soil layers, layer 1 is surface litter 

      do l=2,nlay


        supply=sminerl(l,1,nf)

        demand=0
        demtot=0
        do nsp=1,nspmx
          if(nspec(nsp,nf).gt.0)then
            demand(nsp)=tnupl(nsp,l)
            demtot=demtot+demand(nsp)
          end if
        end do

        fnrtlay=0
        do nsp=1,nspmx
          nspt=nspec(nsp,nf)
          if(nspt.gt.0)then
            if(l.eq.2)then
              fnrtlay(nsp)=(prootswl(nspt,1,nst)+prootswl(nspt,2,nst))
     -         *root(nsp,nf)
            else
              fnrtlay(nsp)=prootswl(nspt,3,nst)*root(nsp,nf)
            end if
          end if
        end do

        
        if(demtot.gt.supply)then
          call compete(initcomp,nsppx,nspmx,supply,fnrtlay,demand)
        end if

        do nsp=1,nspmx
          nspt=nspec(nsp,nf)
          if(nspt.gt.0)then
            tnupl(nsp,l)=demand(nsp)
          end if
        end do

      end do
c end layer loop

 
c Note:
c updates to plant and soil mineral N
      do nsp=1,nspmx
        nspt=nspec(nsp,nf)
        if(nspt.ne.0)then
          do l=2,nlay
            sminerl(l,1,nf)=sminerl(l,1,nf) - tnupl(nsp,l)
            plantn(nsp,nf)=plantn(nsp,nf) + tnupl(nsp,l)
            if(lgc_onn.ne.0)call lgcb(lgc_nupt+l-1,tnupl(nsp,l),nf)
c MBC2021
            sumuptkn=sumuptkn+tnupl(nsp,l)
            if(iblockout.eq.1)then
              do iz=1,nblk
                if(inblock(narea,iz).eq.1)sumuptkn_blk(iz)=
     -           sumuptkn_blk(iz)+tnupl(nsp,l)
              end do
            end if

          end do
c the uptake accumulator for diagn. patch
          if(nf.eq.nldiag)then
            do l=2,nlay
              tsltopl=tsltopl+tnupl(nsp,l)
              tsltoplsp(nsp)=tsltoplsp(nsp)+tnupl(nsp,l)
            end do
          end if


        end if
      end do

      

      return
      end

        

