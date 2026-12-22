      subroutine smasstr(nsub,narea,ocv0,ocv1,wcv0,wcv1,scv0,scv1,
     - uscv0,uscv1,isoil)
c transfer mass from one facet to another due to changes in cover
c ocv0 and ocv1 are open (herb facet) cover before and after cover change
c wcv0 and wcv1, scv0 and scv0 are tree and shrub facet covers
c
c MBC2026 C-19 (M-262): isoil=0 moves soil and plants as before (the fire call,
c Fireresp.f); isoil=1 moves the soil pools only (mineral N, metabolic and
c structural litter, active, slow and passive soil organic matter, coarse wood)
c and not the plants: stateadjst (Statesv.f) uses it under istatesv=5 to fit
c the restored soil to the facet covers of the plants built from the maps,
c which must not move. Neither value moves fine-branch litter (sfbrwdc,
c sfbrwde; register row R-338).
c
c uscv0/uscv1 (understory-shrub cover before/after) are RECEIVED AND DELIBERATELY
c UNUSED. D-110 (notes/63 5), closed S54 by Jonathan as documented-no-change;
c recorded here so a future sweep does not re-litigate it as a missing feature.
c
c WHY unused, not overlooked. The three-facet partition closes without them -- the
c identity at :94-96 is in ocv/wcv/scv only, and understory-shrub cover is a
c WITHIN-tree-facet attribute, not a fourth facet. Understory shrubs already move
c correctly tree->shrub: nwdysp=1 fails the :189 guard, so they take the else
c branch and every pool transfers via trnsfx. The one place uscv1 could matter is
c the tree->OPEN flow, where :189 holds ALL live woody mass back -- and the call
c (S54) is that holding it back is CORRECT: the mass stays in the now-smaller tree
c facet, density per unit facet area rises, and Woodycvr.f re-derives cover from
c the woody population next step (cover is emergent, not prescribed).
c
c SIZED BEFORE DECIDING, so this is not an assumption (notes/63 5):
c   understory-shrub landscape cover      0.241  (vs 0.036 open shrub facet, 6.7x)
c   mean |uscv1-uscv0| per smasstr call   0.264
c   understory-shrub share of the live mass held back from the open facet  9.85%
c The quantity is NOT small; the judgement is that its current routing is right.
c The arguments are kept rather than removed so the hook survives if EINP fire-
c severity data ever argues understory shrubs do not survive canopy loss in place.
      include 'arraysiz.inc'
      include 'grdvar3.inc'
      include 'csom.inc'
      include 'runcon.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'species.inc'
      include 'plprm.inc'
      include 'sppmix.inc'
      common/flnfac/flnacc(3,3)

      
c using logic, calculate how cover is being transferred among 3 facets
      nveg=vegtype(nsub,narea)

c change in cover of each facet
      delwcv=wcv1-wcv0
      delscv=scv1-scv0
      delhcv=ocv1-ocv0

      flhbtr=0
      fltrhb=0
      flhbsh=0
      flshhb=0
      flshtr=0
      fltrsh=0

c increase in tree
      if(delwcv.gt.0)then

c       shrub is also increasing
        if(delscv.gt.0.)then
c         herb is decreasing (shrub and tree increases must be supplied solely by herb)
          if(delhcv.lt.0.)then
            flhbtr=delwcv
            flhbsh=delscv
          end if
c         herb is increasing - impossible for all three to increase

c       shrub is decreasing
        elseif(delscv.le.0.)then
c         herb is increasing (herbs and trees increases must be supplied solely by shrubs) 
          if(delhcv.gt.0.)then
            flshhb=delhcv
            flshtr=delwcv
c         herb is decreasing (tree increase must be getting all of it from herbs and shrubs)
          elseif(delhcv.le.0.)then
            flshtr=-delscv
            flhbtr=-delhcv
          end if
        end if
   
c decrease in tree
      elseif(delwcv.lt.0.)then
c       shrub is also increasing
        if(delscv.gt.0.)Then
c         herb is decreasing - (shrubs must be getting it all from trees and herbs)
          if(delhcv.le.0.)then
            flhbsh=-delhcv
            fltrsh=-delwcv
c         herb is increasing - (herbs and shrubs must be getting everthing from trees)
          elseif(delhcv.gt.0.)then
            fltrhb=delhcv
            fltrsh=delscv
          end if        

c       shrub is decreasing
        elseif(delscv.le.0.)then
c         herb is increasing - (herbs must be getting all from shrubs and trees)
          if(delhcv.gt.0.)then
            fltrhb=-delwcv
            flshhb=-delscv
c         herb is decreasing - impossible for all to decrease
          end if         
 
        end if

c no change in tree - must be tradeoff between herb and shrub
      else
        if(delscv.gt.0.)then
          flhbsh=delscv
        else
          flshhb=-delscv
        end if  
      end if
  
c these identities should hold - can use to check
c see that wcv1=w, scv1=s, ocv1=h  (new covers should = old covers plus changes)
c      w=wcv0+flshtr+flhbtr-fltrhb-fltrsh
c      s=scv0+fltrsh+flhbsh-flshhb-flshtr
c      h=ocv0+fltrhb+flshhb-flhbtr-flhbsh
c      write(--,*)wcv1,w,scv1,s,ocv1,h

 
c fractional flows from donors to recipients
      nf1=nfpnt(1,nsub,narea)
      nf2=nfpnt(2,nsub,narea)
      nf3=nfpnt(3,nsub,narea)

c MBC2026 C-19: when one facet gives cover to both others, the second call
c takes its share of the cover the donor has left. A woody donor's call to
c the open facet is made second: the open-facet sink holds back the live
c mass of every woody species (see trnsf), a superset of what the shrub-facet
c sink holds back, so a call after it would divide pools it did not reduce
c by a reduced cover. An open-facet donor keeps its order (to trees, then
c shrubs). Before C-19 both calls took the
c donor's original cover, the second on a pool the first had reduced, so the
c donor kept (1-a)(1-b) of its pools where 1-a-b was meant. A one-sink or a
c two-donor event makes the same calls in the same order and with the same
c cover as before (cvr2 is today's cover unless the donor's first flow is
c above zero). max() keeps the share at most 1 when rounding makes the two
c flows sum to more than the donor's cover.
c MBC2026 C-19 (M-262): isoil passed on to every trnsf call (see above)
      if(flhbtr.gt.0.)then
        call trnsf(nf1,nf2,1,2,nsub,nveg,flhbtr,ocv0,isoil)
      end if

      if(flhbsh.gt.0.)then
        cvr2=ocv0
        if(flhbtr.gt.0.)cvr2=max(ocv0-flhbtr,flhbsh)
        call trnsf(nf1,nf3,1,3,nsub,nveg,flhbsh,cvr2,isoil)
      end if

      if(fltrsh.gt.0.)then
        call trnsf(nf2,nf3,2,3,nsub,nveg,fltrsh,wcv0,isoil)
      end if

      if(fltrhb.gt.0.)then
c MBC2026 D-96 (notes/55): nfacsnk was 2 but the sink nf1 is facet 1; every other
c trnsf call matches its sink facet. Harmless while trnsf ignored nfacsnk - but
c required now that :181 tests nfacsnk.
c MBC2026 C-19 (M-262): isoil passed on here too (see the head of smasstr)
        cvr2=wcv0
        if(fltrsh.gt.0.)cvr2=max(wcv0-fltrsh,fltrhb)
        call trnsf(nf2,nf1,2,1,nsub,nveg,fltrhb,cvr2,isoil)
      end if

      if(flshtr.gt.0.)then
        call trnsf(nf3,nf2,3,2,nsub,nveg,flshtr,scv0,isoil)
      end if

      if(flshhb.gt.0.)Then
        cvr2=scv0
        if(flshtr.gt.0.)cvr2=max(scv0-flshtr,flshhb)
        call trnsf(nf3,nf1,3,1,nsub,nveg,flshhb,cvr2,isoil)
      end if

c an array with accumulated N flows between facets - for debugging, uncomment in trnsf
c     write(--,*)'flnacc',((flnacc(n1,n2),n1=1,3),n2=1,3)


      return
      end 
 
      subroutine trnsf(nfsrc,nfsnk,nfacsrc,nfacsnk,nsub,nveg,fcvtr,cvr,
     - isoil)
c MBC2026 C-19 (M-262): isoil=1 returns after the soil pools (see smasstr)
c do transfers of mass from one facet to another based
c upon the fraction ground cover being transferred, and total ground cover before transf.
      include 'arraysiz.inc'
c MBC2026 A-13 (notes/153): carbon ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'csom.inc'
      include 'sparfx.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'species.inc'
      include 'plprm.inc'
      include 'runcon.inc'
      dimension fmin(3),fmet(2),fstr(2),fact(2),fcrs(2)
      common/flnfac/flnacc(3,3)


c fraction transferred = cover transferred / total cover
      frtr=fcvtr/cvr
      do l=1,3
        call trnsfx(sminerl(l,1,nfsrc),sminerl(l,1,nfsnk),frtr,fmin(l))
        if(lgc_onn.ne.0)call lgctsm(5+l,fmin(l),nfsrc,nfsnk)
c       flnacc(nfsrc,nfsnk)=flnacc(nfsrc,nfsnk)+fmin(l)
      end do
      do l=1,2
        call trnsfx(smetabe(l,1,nfsrc),smetabe(l,1,nfsnk),frtr,fmet(l))
        if(lgc_onn.ne.0)call lgctsm(8+l,fmet(l),nfsrc,nfsnk)
        call trnsfx(sstruce(l,1,nfsrc),sstruce(l,1,nfsnk),frtr,fstr(l))
        if(lgc_onn.ne.0)call lgctsm(10+l,fstr(l),nfsrc,nfsnk)
        call trnsfx(ssom1e(l,1,nfsrc),ssom1e(l,1,nfsnk),frtr,fact(l))
        if(lgc_onn.ne.0)call lgctsm(12+l,fact(l),nfsrc,nfsnk)
        call trnsfx(scrswde(l,1,nfsrc),scrswde(l,1,nfsnk),frtr,fcrs(l))
        if(lgc_onn.ne.0)call lgctsm(17+l,fcrs(l),nfsrc,nfsnk)
        call trnsfx(smetcis(l,nfsrc),smetcis(l,nfsnk),frtr,flw)
        if(lgc_onc.ne.0)call lgctss(11+l,flw,nfsrc,nfsnk)
c MBC2026 A-17 (notes/159, M-204, D-121 site 1; owner decision S90-1, 2026-11-21):
c structural litter carbon moved into the sink facet now brings its lignin
c fraction with it. The sink's strlig becomes the mass-weighted mean of what it
c held (xsnk, its pool before the transfer) and what arrived (flw, at the
c source's fraction; taking a proportional share leaves the source's fraction
c unchanged). The D-112 zero sentinel (strlig = 0: not yet set after a warm
c start; decomp.f partlitr) is respected: if the sink's fraction is unset or its
c pool empty, it takes the source's; if the source's is unset, the sink keeps
c its own. Nothing changes when nothing moves, and the mean is taken only when
c xsnk > 0 and flw > 0, so its divisor is positive. Fire ash (Fireresp.f, D-121
c site 2) is left as it was (S90-1; recorded for Phase C).
        xsnk=sstrcis(l,nfsnk)
        call trnsfx(sstrcis(l,nfsrc),sstrcis(l,nfsnk),frtr,flw)
        if(lgc_onc.ne.0)call lgctss(13+l,flw,nfsrc,nfsnk)
        if(flw.gt.0.)then
          if(strlig(l,nfsnk).eq.0..or.xsnk.le.0.)then
            strlig(l,nfsnk)=strlig(l,nfsrc)
          elseif(strlig(l,nfsrc).ne.0.)then
            strlig(l,nfsnk)=(strlig(l,nfsnk)*xsnk+strlig(l,nfsrc)*flw)
     -        /(xsnk+flw)
          end if
        end if
        call trnsfx(ssom1ci(l,nfsrc),ssom1ci(l,nfsnk),frtr,flw)
        if(lgc_onc.ne.0)call lgctss(15+l,flw,nfsrc,nfsnk)
        call trnsfx(scrswdc(l,nfsrc),scrswdc(l,nfsnk),frtr,flw)
        if(lgc_onc.ne.0)call lgctss(20+l,flw,nfsrc,nfsnk)
c       flnacc(nfsrc,nfsnk)=flnacc(nfsrc,nfsnk)+fmet(l)+fstr(l)+fact(l)+fcrsl)
      end do
      call trnsfx(ssom2e(1,nfsrc),ssom2e(1,nfsnk),frtr,finter)
      if(lgc_onn.ne.0)call lgctsm(15,finter,nfsrc,nfsnk)
      call trnsfx(ssom2ci(nfsrc),ssom2ci(nfsnk),frtr,flw)
      if(lgc_onc.ne.0)call lgctss(18,flw,nfsrc,nfsnk)
      call trnsfx(ssom3e(1,nfsrc),ssom3e(1,nfsnk),frtr,finter)
      if(lgc_onn.ne.0)call lgctsm(16,finter,nfsrc,nfsnk)
      call trnsfx(ssom3ci(nfsrc),ssom3ci(nfsnk),frtr,flw)
      if(lgc_onc.ne.0)call lgctss(19,flw,nfsrc,nfsnk)

c MBC2026 C-19 (M-262): soil pools only (isoil=1, stateadjst): the plants stay
      if(isoil.eq.1)return

c plants - do understory plants only, 
c overstory plant mass was changed already, by flows to litter, or growth,
c this led to the change in cover
c also, overstory woodies cannot be transferred to open facet, by definition
      do nsp=1,nspmx
        nspt=nspec(nsp,nfsrc) 
        if(nspt.gt.0)then
c do need to flow standing dead of overstory to litter of recipient facet
c MBC2026 D-96 (notes/55): was nfsnk - the flattened LOCATION index (nfpnt(...),
c ~301..2265) - compared against facet numbers 1/3, so this guard was essentially
c never true and live overstory woody mass was transferred INTO the open/shrub
c facet, contradicting :176/:180. The sink FACET number is nfacsnk, passed in for
c exactly this test and otherwise unused. Pre-existing since 8f554ed (LF95).
          if((nfacsnk.eq.1.and.nwdysp(nspt).ge.1).or.
     -       (nfacsnk.eq.3.and.nwdysp(nspt).eq.2))then
             dfn=frtr*dedn(nsp,nfsrc)
             dfb=frtr*dedb(nsp,nfsrc)
             dfc=dfb*.4 
             dedn(nsp,nfsrc)=dedn(nsp,nfsrc)-dfn
             if(lgc_onn.ne.0)call lgcb(lgc_ntssd,dfn,nfsrc)
             if(lgc_onn.ne.0)call lgcb(lgc_ntssl,dfn,nfsnk)
             dedb(nsp,nfsrc)=dedb(nsp,nfsrc)-dfb
             if(lgc_onc.ne.0)call lgcb(lgc_tssdd,dfb,nfsrc)
             if(lgc_onc.ne.0)call lgcb(lgc_tssdl,dfc,nfsnk)
c MBC2026 D-93 (notes/54): was a 9-arg call to the 7-arg partlitr -- a dropped
c older signature left nsub,nfacsnk behind, mis-binding nsub->nveg and integers
c into the REAL flwc/flwnit slots, so ~0 was deposited into the sink facet's
c litter while lines 186-7 subtracted the mass from the source: standing-dead
c C and N were destroyed on every post-fire facet transfer. All 14 other
c partlitr call sites pass 7 args (nl,nf,nveg,flwc,flwnit,frligin,icall).
             call partlitr(1,nfsnk,nveg,dfc,dfn,fltlig(nspt),11)
c all non-overstory spp.
          else
             call trnsfx(plantn(nsp,nfsrc),plantn(nsp,nfsnk),frtr,flpn)
             if(lgc_onn.ne.0)call lgctsn(1,flpn,nsp,nfsrc,nfsnk)
             call trnsfx(gbiom(nsp,nfsrc),gbiom(nsp,nfsnk),frtr,flw)
             if(lgc_onc.ne.0)call lgcts(1,flw,nsp,nfsrc,nfsnk)
             call trnsfx(dedb(nsp,nfsrc),dedb(nsp,nfsnk),frtr,fldn)
             if(lgc_onc.ne.0)call lgcts(8,fldn,nsp,nfsrc,nfsnk)
             call trnsfx(dedn(nsp,nfsrc),dedn(nsp,nfsnk),frtr,flw)
             if(lgc_onn.ne.0)call lgctsn(2,flw,nsp,nfsrc,nfsnk)
             call trnsfx(flowerseed(nsp,nfsrc),
     -         flowerseed(nsp,nfsnk),frtr,flw)
             if(lgc_onc.ne.0)call lgcts(9,flw,nsp,nfsrc,nfsnk)
             call trnsfx(flowerseedn(nsp,nfsrc),
     -         flowerseedn(nsp,nfsnk),frtr,flsn)
             if(lgc_onn.ne.0)call lgctsn(3,flsn,nsp,nfsrc,nfsnk)
             call trnsfx(wood(nsp,nfsrc),wood(nsp,nfsnk),frtr,flw)
             if(lgc_onc.ne.0)call lgcts(2,flw,nsp,nfsrc,nfsnk)
             call trnsfx(root(nsp,nfsrc),root(nsp,nfsnk),frtr,flw)
             if(lgc_onc.ne.0)call lgcts(4,flw,nsp,nfsrc,nfsnk)
             call trnsfx(crown(nsp,nfsrc),crown(nsp,nfsnk),frtr,flw)
             if(lgc_onc.ne.0)call lgcts(6,flw,nsp,nfsrc,nfsnk)
             call trnsfx(woodcrs(nsp,nfsrc),woodcrs(nsp,nfsnk),frtr,flw)
             if(lgc_onc.ne.0)call lgcts(3,flw,nsp,nfsrc,nfsnk)
             call trnsfx(rootcrs(nsp,nfsrc),rootcrs(nsp,nfsnk),frtr,flw)
             if(lgc_onc.ne.0)call lgcts(5,flw,nsp,nfsrc,nfsnk)
             call trnsfx(rsrvs(nsp,nfsrc),rsrvs(nsp,nfsnk),frtr,flw)
             if(lgc_onc.ne.0)call lgcts(7,flw,nsp,nfsrc,nfsnk)
             call trnsfx(cagw(nsp,nfsrc),cagw(nsp,nfsnk),frtr,flw)
c            flnacc(nfsrc,nfsnk)=flnacc(nfsrc,nfsnk)+flpn+flsn+fldn
             if(nwdysp(nspt).gt.0)then
               nn=6
             else
               nn=2
             end if
             do n=1,nn
               call trnsfx(tnum(nsp,n,nfsrc),tnum(nsp,n,nfsnk),frtr,flw)
             end do
             if(nwdysp(nspt).gt.0)then
               do n=1,6
                 call trnsfx(wdsize(nsp,n,nfsrc),wdsize(nsp,n,nfsnk),
     -            frtr,flw)
                 call trnsfx(cwsize(nsp,n,nfsrc),cwsize(nsp,n,nfsnk),
     -            frtr,flw)
                 call trnsfx(gbsize(nsp,n,nfsrc),gbsize(nsp,n,nfsnk),
     -            frtr,flw)
               end do
             end if
          end if
        end if
      end do

      return
      end 

  
      
      subroutine trnsfx(x1,x2,frtr,flw)
c transfer a total quantity of mass from one facet (1) to another (2)
c in proportion to change in cover, as a fraction of donor facet cover
      flw= frtr * x1
      x1=x1-flw
      x2=x2+flw
      return
      end
        
