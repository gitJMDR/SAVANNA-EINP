       subroutine bupdate(nf,nfac,nsub,narea,ntim)
c biomass updates
      include 'arraysiz.inc'
c MBC2026 A-13 (notes/153): carbon ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'state.inc'
      include 'tvars.inc'
      include 'species.inc'
      include 'runcon.inc'
      include 'plprm.inc'
      include 'csom.inc'
      include 'wdprm.inc'
      include 'statew.inc'
      include 'sppmix.inc'
      include 'suckprm.inc'
c D-8 (print only): overdraw.out sums (OVDRW.INC); subcvr for the weight
      include 'grdvar3.inc'
      include 'OVDRW.INC'
c D-8 (print only): locals for overdraw.out, all set on every call before use
c (pool index 1 green, 2 dead, 3 wood, 4 current annual growth)
      real ovr(4),ove(4),ovf(4),ovpr(4),ovold
      double precision ovam
      logical ovh(4)

      nveg=vegtype(nsub,narea)

 
      do 1 nsp=1,nspmx
        nspt=nspec(nsp,nf)
        if(nspt.ne.0)then

c D-8 (print only): this facet's weight (m2 of subarea) and its removals;
c ove (after the debit) and ovpr (before it) are filled at each debit below
          ovam=dble(cellsz)*dble(subcvr(nsub,narea))*1.d6
          ovr(1)=herbrg(nsp)
          ovr(2)=herbrd(nsp)
          ovr(3)=herbrw(nsp)
          ovr(4)=herbrc(nsp)
          do kov=1,4
            ove(kov)=0.
            ovpr(kov)=0.
          end do
          ovold=gbiom(nsp,nf)
          if(herbrg(nsp).gt.0.)ovpr(1)=amax1(0.,herbrg(nsp)-ovold)

c note herbivory rates are in total g/m2 for time step, dont mult. by dt
          grt=glfgr(nsp)+grinrt(nsp)
          gbiom(nsp,nf)=gbiom(nsp,nf) + grt - herbrg(nsp)
c D-8 (print only): green pool right after its herbivory debit
          ove(1)=amax1(0.,-gbiom(nsp,nf))
          if(lgc_onc.ne.0)call lgcbg(lgc_glf,glfgr(nsp),nf,nspt)
          if(lgc_onc.ne.0)call lgcbg(lgc_rlf,grinrt(nsp),nf,nspt)
          if(lgc_onc.ne.0)call lgcb(lgc_hlf,herbrg(nsp),nf)
          flowerseed(nsp,nf)=flowerseed(nsp,nf)+seedgr(nsp)
          if(lgc_onc.ne.0)call lgcbg(lgc_gfs,seedgr(nsp),nf,nspt)


c age leaves
          ageleaf(nsp,nlfage,nf)=ageleaf(nsp,nlfage,nf)+
     -     ageleaf(nsp,nlfage-1,nf)
          do m=nlfage-1,2,-1
            ageleaf(nsp,m,nf)=ageleaf(nsp,m-1,nf)
          end do
          ageleaf(nsp,1,nf)=0



          ageleaf(nsp,1,nf)=ageleaf(nsp,1,nf)+grt
          aget=1.e-6
          do m=1,nlfage
             aget=aget+ageleaf(nsp,m,nf)

          end do
c MBC2026 the 1.e-6 above is an additive offset, not a floor: leaf-age cohorts can
c carry small NEGATIVE values (decremented here and in fireresp), and when their
c sum cancels the offset aget reaches <=0.  The division below then yields
c +/-Infinity -> Inf-Inf = NaN at the leaf-death update, which cascades through the
c whole cell (found by -ffpe-trap; notes/39 P4).  This degenerate aget<=0 is
c PRE-EXISTING (it occurs in the baseline deck too, as part of the peripheral NaN
c floor), so an ungated floor is NOT byte-identical -- it broke the off-state 23/61
c and this is exactly the D-54 kind of pre-existing floor Jonathan chose to leave.
c Gate the repair to the suckering engine, whose new grassland-edge shrub cells at
c 100 m are what turn this benign floor into a destructive core-state cascade.
          if(isuckmodl.eq.1.and.aget.le.0.)aget=1.e-6


c MBC2026 D-161 (notes/109), FIX 1 of 3.  A leaf-age cohort is a MASS and cannot
c be negative, but nothing enforced that: the removal below is scaled by
c herbrg/aget, and gbiom (which sets herbrg) is not constrained to equal
c sum(ageleaf), so the term can subtract more leaf than the cohort holds.  Traced
c on cell 15415 / hazel: the fire of 1991-05 left every cohort negative, the sum
c drove aget<=0, the substitution above replaced it with 1.e-6, and the next
c herbivory step multiplied a -2.080 cohort by -1834 to +3812.6.
c Same amin1(pool,death) idiom as :143/:145/:148 -- a flow cannot exceed its pool.
c
c GATED on isuckmodl (Jonathan's call, S73), so the off-state stays byte-identical
c to LF95 (notes/13) and to preset="pinned" -- MEASURED 64/64.  Precedent:
c notes/39 P4 rejected an ungated aget floor for exactly this reason, and D-54
c left the pre-existing floor alone.  isuckmodl=0 is measured never to produce the
c NaN (0 over the 132-month reproducer), so gating loses no repair the evidence
c shows is needed.
c ⚠️ Consequence of gating, stated so it is not rediscovered: under isuckmodl=1
c the clamp makes aget=1.e-6+sum(non-negative) strictly positive, so the
c degenerate branch above becomes unreachable -- but under isuckmodl=0 both that
c branch and the fr amplifier at :145 remain live, exactly as before.
          if(herbrg(nsp).gt.0.)then
            do m=1,nlfage
               ageleaf(nsp,m,nf)=ageleaf(nsp,m,nf)-
     -           herbrg(nsp)*ageleaf(nsp,m,nf)/aget
               if(isuckmodl.eq.1)
     -           ageleaf(nsp,m,nf)=amax1(0.,ageleaf(nsp,m,nf))
            end do
          end if


          if(nwdysp(nspt).ge.1)then

c D-8 (print only): current annual growth before and after its debit
            ovold=cagw(nsp,nf)
            if(herbrc(nsp).gt.0.)ovpr(4)=amax1(0.,herbrc(nsp)-ovold)
            cagw(nsp,nf)=cagw(nsp,nf) + grcag(nsp) -herbrc(nsp)
            ove(4)=amax1(0.,-cagw(nsp,nf))

c  cag turns over at rate 1/365d
            cagw(nsp,nf)=cagw(nsp,nf) - cagw(nsp,nf)/365.
            do n=1,6
               cwsize(nsp,n,nf)=cwsize(nsp,n,nf)-cwsize(nsp,n,nf)/365.
            end do

          end if
c
c wood and roots
c no coarse wood is browsed (even by elephants)-
c ratio of fine branch to coarse wood should be set to include branches
c browsed by largest herbivore
          if(nwdysp(nspt).eq.0)then
c D-8 (print only): wood (herbaceous stem) before and after its debit
            ovold=wood(nsp,nf)
            if(herbrw(nsp).gt.0.)ovpr(3)=amax1(0.,herbrw(nsp)-ovold)
            wood(nsp,nf)=wood(nsp,nf)+wdgr(nsp)-herbrw(nsp)
            ove(3)=amax1(0.,-wood(nsp,nf))
            root(nsp,nf)=root(nsp,nf)+rtgr(nsp)
            crown(nsp,nf)=crown(nsp,nf)+crgr(nsp)
            if(lgc_onc.ne.0)call lgcbg(lgc_gst,wdgr(nsp),nf,nspt)
            if(lgc_onc.ne.0)call lgcb(lgc_hst,herbrw(nsp),nf)
            if(lgc_onc.ne.0)call lgcbg(lgc_gfr,rtgr(nsp),nf,nspt)
            if(lgc_onc.ne.0)call lgcbg(lgc_gcn,crgr(nsp),nf,nspt)
          else
c D-8 (print only): woody wood before its two debits (browse and browse of
c current annual growth, which is part of the wood state) and after both
            ovold=wood(nsp,nf)
            if(herbrw(nsp)+herbrc(nsp).gt.0.)
     -        ovpr(3)=amax1(0.,herbrw(nsp)+herbrc(nsp)-ovold)
            wood(nsp,nf)=wood(nsp,nf)+wdgrf(nsp)-
     -       herbrw(nsp)
c must subtract herbivory of cag from wood, the actual state
            wood(nsp,nf)=wood(nsp,nf)-herbrc(nsp)
            ove(3)=amax1(0.,-wood(nsp,nf))
            woodcrs(nsp,nf)=woodcrs(nsp,nf)+wdgrc(nsp)
            root(nsp,nf)=root(nsp,nf)+rtgrf(nsp)
            rootcrs(nsp,nf)=rootcrs(nsp,nf)+rtgrc(nsp)
            if(lgc_onc.ne.0)call lgcbg(lgc_gst,wdgrf(nsp),nf,nspt)
            if(lgc_onc.ne.0)call lgcb(lgc_hst,herbrw(nsp),nf)
            if(lgc_onc.ne.0)call lgcb(lgc_hcag,herbrc(nsp),nf)
            if(lgc_onc.ne.0)call lgcbg(lgc_gcw,wdgrc(nsp),nf,nspt)
            if(lgc_onc.ne.0)call lgcbg(lgc_gfr,rtgrf(nsp),nf,nspt)
            if(lgc_onc.ne.0)call lgcbg(lgc_gcr,rtgrc(nsp),nf,nspt)
          end if


c reserves
          rsrvs(nsp,nf)=rsrvs(nsp,nf)+rsvgr(nsp) - grinrt(nsp)
          if(lgc_onc.ne.0)call lgcbg(lgc_grs,rsvgr(nsp),nf,nspt)
c for woodies, 
          if(nwdysp(nspt).ge.1)then
            rsrvs(nsp,nf)=rsrvs(nsp,nf)-grinrtr(nsp)
            root(nsp,nf)=root(nsp,nf)+grinrtr(nsp)
            if(lgc_onc.ne.0)call lgcbg(lgc_rfr,grinrtr(nsp),nf,nspt)
          end if

c if reserves above max exude the excess to metabolic litter, as carbon
c MBC2026 C-5 (notes/210): the conversion to carbon was missing. rsrvs
c is dry biomass and smetcis is carbon, but the excess went in one for
c one, creating 0.6 g C per g exuded (M-198). It is now x .4, as every
c other plant-to-litter flow; rsrvs and the ledger debit stay biomass.
          storbio=root(nsp,nf)+wood(nsp,nf)+gbiom(nsp,nf)
          rsvc=rsrvs(nsp,nf)/(storbio+1.e-6)
          if(rsvc.gt.rsrv_shtrt(2,2,nspt))then
             excessb=(rsvc-rsrv_shtrt(2,2,nspt))*storbio
             excessc=excessb*.4
             rsrvs(nsp,nf)=rsrvs(nsp,nf)-excessb
             smetcis(2,nf)=smetcis(2,nf)+excessc
             if(lgc_onc.ne.0)call lgcb(lgc_xrsd,excessb,nf)
             if(lgc_onc.ne.0)call lgcb(lgc_xrsc,excessc,nf)
          end if

 
c standing dead
c D-8 (print only): dead pool before and after its debit
          ovold=dedb(nsp,nf)
          if(herbrd(nsp).gt.0.)ovpr(2)=amax1(0.,herbrd(nsp)-ovold)
          dedb(nsp,nf)=dedb(nsp,nf) - herbrd(nsp)
          ove(2)=amax1(0.,-dedb(nsp,nf))
          if(lgc_onc.ne.0)call lgcb(lgc_hsd,herbrd(nsp),nf)

 
c flows to litter and standing dead
c for litter flows (from donor to litter):
c only flows out of donor appear here
c matching flows into litter are in lupdate and svpartit routines
c note - fire-related flows (k=4) are done in fireresp, not here
          nlflw=3
          do k=1,nlflw
            flb=flbltb(nsp,k)+flbdb(nsp,k)
            fr=flb/(gbiom(nsp,nf)+1.e-6)
c MBC2026 leaf-death fraction cannot exceed 1 (else ageleaf*(1-fr) is
c unstable when gbiom is at its floor but size-class leaf still dies);
c no-op for fr<=1, matches the amin1(pool,death) idiom used below
c MBC2026 D-161 (notes/109), FIX 2 of 3.  That cap is ONE-SIDED, and the missing
c side is the one that bites.  gbiom is decremented at :25 by (grt-herbrg) with
c no floor, so it can go negative; gbiom+1.e-6 is then a small NEGATIVE number
c and fr comes out large and negative -- measured -47.70 on cell 15415, and -414
c elsewhere in the park.  amin1 passes that straight through, and the update
c below becomes ageleaf*(1-fr) = x48.70, i.e. AMPLIFICATION instead of decay.
c This is the amplifier that survived the S72 fix (which addressed only the aget
c substitution), and it is why that attempt moved 485 NaN to 479 rather than 0:
c the two are independent and either alone is sufficient.
c A death FRACTION belongs in [0,1].  GATED on isuckmodl for off-state
c byte-identity (see FIX 1), so the lower bound applies only with the suckering
c engine on.  ⚠️ With isuckmodl=0 fr can still go large-negative here -- measured
c to -414 park-wide -- and ageleaf*(1-fr) still amplifies.  It has never produced
c a NaN in that configuration (0 across the reproducer and notes/13's 30-yr
c validation) because gbiom recovers on a living plant so the growth does not
c compound; the mechanism is nonetheless live.  Documented as a known limitation
c in guide 04 sec 4.13 rather than left only in the source.
            fr=amin1(fr,1.)
            if(isuckmodl.eq.1)fr=amax1(0.,fr)
            gbiom(nsp,nf)=gbiom(nsp,nf) - flb
            if(lgc_onc.ne.0)call lgcb(lgc_dlf,flbltb(nsp,k),nf)
            if(lgc_onc.ne.0)call lgcb(lgc_slfsd,flbdb(nsp,k),nf)
            do m=1,nlfage
              ageleaf(nsp,m,nf)=ageleaf(nsp,m,nf)-
     -         fr*ageleaf(nsp,m,nf)
             end do
            cagw(nsp,nf)=cagw(nsp,nf)-dthcg(nsp,k)
            if(nwdysp(nspt).eq.0)then
              wood(nsp,nf)=wood(nsp,nf) - fwbdb(nsp,k)
              root(nsp,nf)=root(nsp,nf) - dthfr(nsp,k)
              crown(nsp,nf)=crown(nsp,nf) - dthcrw(nsp,k)
              if(lgc_onc.ne.0)call lgcb(lgc_sstsd,fwbdb(nsp,k),nf)
              if(lgc_onc.ne.0)call lgcb(lgc_dfr,dthfr(nsp,k),nf)
              if(lgc_onc.ne.0)call lgcb(lgc_dcn,dthcrw(nsp,k),nf)
            else if(nwdysp(nspt).ge.1)then
c H-9 E2 (notes/323): fine-wood death flows are debited at their computed
c values. decomp.f, called before this routine in Svland.f, has already booked
c them to litter, so the cap that stood here (old line below) did not reduce
c the litter input: it only cancelled the debit, returning a wood pool that
c browse had made negative to 0 and dropping the step's later death flows,
c and only the browse part showed (exc_w). A shortfall now stays in wood to
c the floor below, where overdraw.out books it as flr_w and the carbon
c ledger as a floor item (lgcdf). Old line:
c             dthfw(nsp,k)=amin1(wood(nsp,nf),dthfw(nsp,k))
              wood(nsp,nf)=wood(nsp,nf) - dthfw(nsp,k)
              dthcw(nsp,k)=amin1(woodcrs(nsp,nf),dthcw(nsp,k))
              woodcrs(nsp,nf)=woodcrs(nsp,nf)-dthcw(nsp,k)
              root(nsp,nf)=root(nsp,nf) - dthfr(nsp,k)
              dthcr(nsp,k)=amin1(rootcrs(nsp,nf),dthcr(nsp,k))
              rootcrs(nsp,nf)=rootcrs(nsp,nf)-dthcr(nsp,k)
              if(lgc_onc.ne.0)call lgcb(lgc_dst,dthfw(nsp,k),nf)
              if(lgc_onc.ne.0)call lgcb(lgc_dcw,dthcw(nsp,k),nf)
              if(lgc_onc.ne.0)call lgcb(lgc_dfr,dthfr(nsp,k),nf)
              if(lgc_onc.ne.0)call lgcb(lgc_dcr,dthcr(nsp,k),nf)
            end if


c standing dead
            dedb(nsp,nf)=dedb(nsp,nf) - fdbltb(nsp,k) + flbdb(nsp,k)
            if(lgc_onc.ne.0)call lgcb(lgc_dsd,fdbltb(nsp,k),nf)
            if(nwdysp(nspt).eq.0)dedb(nsp,nf)=dedb(nsp,nf)+fwbdb(nsp,k)

          end do

c flower tissue to litter      
          flowerseed(nsp,nf)=flowerseed(nsp,nf)-frbltb(nsp)
          if(lgc_onc.ne.0)call lgcb(lgc_dfs,frbltb(nsp),nf)


c fruit to soil surface, seed mass to seedbank 
          flowerseed(nsp,nf)=flowerseed(nsp,nf)-frbfruit(nsp)-
     -     frbseed(nsp)  
          fruit(nsp,nf)=fruit(nsp,nf)+frbfruit(nsp)
          seedbank(nsp,nf)=seedbank(nsp,nf)+frbseed(nsp) 
          if(lgc_onc.ne.0)call lgcb(lgc_ffsft,frbfruit(nsp),nf)
          if(lgc_onc.ne.0)call lgcb(lgc_ffssb,frbseed(nsp),nf)

c fruit on soil to litter, seed to litter
          fruit(nsp,nf)=fruit(nsp,nf)-ffbltb(nsp)
          seedbank(nsp,nf)=seedbank(nsp,nf)-fsbltb(nsp)
          if(lgc_onc.ne.0)call lgcb(lgc_dft,ffbltb(nsp),nf)
          if(lgc_onc.ne.0)call lgcb(lgc_dsb,fsbltb(nsp),nf)


c check consistency of woody size class variables with aggregate variables
c ichk=0 do nothing, =1 fix but do not report, =2 fix and report to debug.out
c generally for debugging, but set ichk=1 to fix diffs anyway (should be small)
          ichk=0
          if(ichk.ge.1.and.nwdysp(nspt).ge.1)then
            twdsize=1.e-6
            tgbsize=1.e-6
            tcwsize=1.e-6
            do n=1,6
              twdsize=twdsize+wdsize(nsp,n,nf)
              tgbsize=tgbsize+gbsize(nsp,n,nf)
              tcwsize=tcwsize+cwsize(nsp,n,nf)
            end do
            twd=wood(nsp,nf)+woodcrs(nsp,nf)
            diffw=twdsize-twd
            diffg=tgbsize-gbiom(nsp,nf)
            diffc=tcwsize-cagw(nsp,nf)
            pcrs=woodcrs(nsp,nf)/(twd+1.e-6)

            if(ichk.eq.1)then
              write(39,*)nsp,nf,twd,twdsize,gbiom(nsp,nf),
     -          tgbsize,cagw(nsp,nf),tcwsize
            end if

            if(diffw.gt..1)then
              woodcrs(nsp,nf)=woodcrs(nsp,nf)+diffw*pcrs
              wood(nsp,nf)=wood(nsp,nf)+diffw*(1.-pcrs)
            end if
            if(diffw.lt.-.1)then
              do n=1,6
                wdsize(nsp,n,nf)=wdsize(nsp,n,nf)-
     -          diffw*wdsize(nsp,n,nf)/twdsize
              end do
            end if  
            if(diffg.gt..1)then
              gbiom(nsp,nf)=gbiom(nsp,nf)+diffg
            end if
            if(diffg.lt.-.1)then
              do n=1,6
                gbsize(nsp,n,nf)=gbsize(nsp,n,nf)-
     -           diffg*gbsize(nsp,n,nf)/tgbsize
              end do
            end if
            if(diffc.gt..1)then
              cagw(nsp,nf)=cagw(nsp,nf)+diffc
            end if
            if(diffc.lt.-.1)then
              do n=1,6
                cwsize(nsp,n,nf)=cwsize(nsp,n,nf)-
     -           diffc*cwsize(nsp,n,nf)/tcwsize
              end do
            end if

            if(ichk.eq.2)then
              x=amax1(abs(diffw),abs(diffg),abs(diffc))
              if(x.gt..1)then
                write(39,*)'chkdiff',nsp,diffw,diffg,diffc
              end if
            end if
          end if

c D-8 (print only): each pool right before its floor, and the week's sums
c for overdraw.out (OVDRW.INC); nothing below reads them
          ovf(1)=amax1(0.,-gbiom(nsp,nf))
          ovf(2)=amax1(0.,-dedb(nsp,nf))
          ovf(3)=amax1(0.,-wood(nsp,nf))
          ovf(4)=amax1(0.,-cagw(nsp,nf))
          ovh(1)=herbrg(nsp).gt.0.
          ovh(2)=herbrd(nsp).gt.0.
          ovh(3)=herbrw(nsp).gt.0..or.
     -      (nwdysp(nspt).ge.1.and.herbrc(nsp).gt.0.)
          ovh(4)=herbrc(nsp).gt.0.
          ovdnf(nspt)=ovdnf(nspt)+1
          do kov=1,4
            ovdg(1,kov,nspt)=ovdg(1,kov,nspt)+dble(ovr(kov))*ovam
            ovdg(2,kov,nspt)=ovdg(2,kov,nspt)+dble(ove(kov))*ovam
            ovdg(3,kov,nspt)=ovdg(3,kov,nspt)+dble(ovf(kov))*ovam
            if(ovh(kov))
     -        ovdg(4,kov,nspt)=ovdg(4,kov,nspt)+dble(ovf(kov))*ovam
            ovdg(5,kov,nspt)=ovdg(5,kov,nspt)+dble(ovpr(kov))*ovam
            if(ovr(kov).gt.0.)ovdn(1,kov,nspt)=ovdn(1,kov,nspt)+1
            if(ove(kov).gt.0.)ovdn(2,kov,nspt)=ovdn(2,kov,nspt)+1
            if(ovf(kov).gt.0.)ovdn(3,kov,nspt)=ovdn(3,kov,nspt)+1
            if(ovpr(kov).gt.0.)ovdn(4,kov,nspt)=ovdn(4,kov,nspt)+1
          end do

c prevent negs and arith underflow, if <=1.e-3 g/m2, its dead
          if(lgc_oncn.ne.0)call lgcsv(nsp,nf)
          gbiom(nsp,nf)=amax1(gbiom(nsp,nf),1.e-4)
          cagw(nsp,nf)=amax1(cagw(nsp,nf),1.e-4)
          wood(nsp,nf)=amax1(wood(nsp,nf),1.e-4)
          root(nsp,nf)=amax1(root(nsp,nf),1.e-4)
          if(nwdysp(nspt).eq.0)crown(nsp,nf)=amax1(crown(nsp,nf),1.e-4)
          woodcrs(nsp,nf)=amax1(woodcrs(nsp,nf),1.e-4)
          rootcrs(nsp,nf)=amax1(rootcrs(nsp,nf),1.e-4)
          if(dedb(nsp,nf).lt.1.e-3)then
            dedb(nsp,nf)=0.
            dedn(nsp,nf)=0.
          end if
          if(flowerseed(nsp,nf).lt.1.e-3)then
            flowerseed(nsp,nf)=0.
            flowerseedn(nsp,nf)=0.
          end if
          if(lgc_oncn.ne.0)call lgcdf(lgc_fmk,lgc_pnk,nsp,nf)
          if(nannsp(nspt).eq.0)then
            pb=root(nsp,nf)+rootcrs(nsp,nf)
            if(nwdysp(nspt).eq.0)pb=pb+crown(nsp,nf)


            if(pb.le.1.e-3)then
               if(lgc_oncn.ne.0)call lgcsv(nsp,nf)

               wood(nsp,nf)=0
               rootcrs(nsp,nf)=0.
               woodcrs(nsp,nf)=0
               gbiom(nsp,nf)=0
               flowerseed(nsp,nf)=0
               cagw(nsp,nf)=0
                 
c this will stabilize a perrenial at a very low value to prevent numerical problems, 
               plantn(nsp,nf)=1.e-3*actvnbmx(nspt)
               root(nsp,nf)=1.e-3
               if(nwdysp(nspt).eq.0.and.icrowns(nspt).eq.1)then
                  if(crown(nsp,nf).lt.1.e-3)crown(nsp,nf)=
     -            root(nsp,nf)/rtcrwn(1,1,nspt)
               end if
               if(nwdysp(nspt).ge.1)then
                  wood(nsp,nf)=1.e-3
                  tw=1.e-6
                  do n=1,6
                    tw=tw+wdsize(nsp,n,nf)
                  end do
                  do n=1,6
                    wdsize(nsp,n,nf)=wood(nsp,nf)*wdsize(nsp,n,nf)/tw
                    gbsize(nsp,n,nf)=0
                    cwsize(nsp,n,nf)=0
                  end do
               end if
               if(nwdysp(nspt).eq.0)then
                 rsrvs(nsp,nf)=(root(nsp,nf)+
     -             crown(nsp,nf))*rsrv_shtrt(2,2,nspt)
               else
                 rsrvs(nsp,nf)=(root(nsp,nf)+wood(nsp,nf))*
     -             rsrv_shtrt(2,2,nspt)
               end if
               if(lgc_oncn.ne.0)call lgcdf(lgc_fmz,lgc_pnz,nsp,nf)

 

               dthc=dedb(nsp,nf)*.4
               dthn=dedn(nsp,nf)
               if(lgc_onc.ne.0)call lgcb(lgc_zsdl,dthc,nf)
               call partlitr(1,nf,nveg,dthc,dthn,fltlig(nspt),
     -         10)
            end if
          end if

 
        end if

1     continue
 
      return
      end
