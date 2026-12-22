      subroutine treepop(nf,nfac,nsub,narea,ntim)
      include 'arraysiz.inc'
c MBC2026 A-13 (notes/153): carbon ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'runcon.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'wdprm.inc'
      include 'grdvar1.inc'
      include 'grdvar3.inc'
      include 'species.inc'
      include 'treegr.inc'
      include 'grdvar7.inc'
      include 'tvars.inc'
      include 'plprm.inc'
      include 'effnpp.inc'
      include 'templit.inc'
      include 'nflows.inc'
c D-157: iencroach + dispfacsh gate the shrub half of the slot persistence below
      include 'encroach.inc'
      common/trdeath/treedths(nsppx,6,nfacx,nsubx)
      real trdthrt(6)
      real estab(nsppx),tresprt(nsppx)

      dtyrs=1./(float(ndtmn)*12.)



      do 1 nsp=1,nspmx
        nspt=nspec(nsp,nf)
        nwdg=0
        if(nspt.ne.0)nwdg=nwdysp(nspt)
        if(nspt.ne.0.and.nwdg.ne.0)then
 

c continuous ageing of class 1
           if(icntnage1(nspt).eq.1)then
           if(ntim.eq.4.and.month.eq.12)then
c             rt=dtyrs/(float(nageint(nspt)))
             rt=1./(float(nageint(nspt)))
             tr=tnum(nsp,1,nf)*rt
             tnum(nsp,1,nf)=tnum(nsp,1,nf)-tr
             tnum(nsp,2,nf)=tnum(nsp,2,nf)+tr
             tr=wdsize(nsp,1,nf)*rt
             wdsize(nsp,1,nf)=wdsize(nsp,1,nf)-tr
             wdsize(nsp,2,nf)=wdsize(nsp,2,nf)+tr
             tr=gbsize(nsp,1,nf)*rt
             gbsize(nsp,1,nf)=gbsize(nsp,1,nf)-tr
             gbsize(nsp,2,nf)=gbsize(nsp,2,nf)+tr
             tr=cwsize(nsp,1,nf)*rt
             cwsize(nsp,1,nf)=cwsize(nsp,1,nf)-tr
             cwsize(nsp,2,nf)=cwsize(nsp,2,nf)+tr
           end if
           end if


c Mortality
            tpop=0
            dwd=0
            dcw=0

            dgb=0
            twd=1.e-6
            tgb=1.e-6
            tcw=1.e-6
            tresprt=0
c water stress
            wtrdth=alint(wtrlvl(nsp),drwatw(1,1,nspt),2)
            do n=1,6
              nsiz=npsize(n,nsp,nfac,nsub)

              trdthrt(n)=drintr(n,nspt)+wtrdth

c cold temperature effect on seedlings - need since can't include it in net recruitment rate
c as establishment occurs only in warm season 
              if(n.eq.1)then
                trdthrt(n)=trdthrt(n)+alint(temper,drtmpsd(1,1,nspt),2)
              end if


c convert death rates from per year to per dt
              trdthrt(n)=trdthrt(n)*dtyrs

c slow growth - also produces self-thinning
c do not apply to largest size class since they cannot grow due to their size
              if(month.eq.12.and.ntim.eq.4)then
                if(n.lt.6)then
                  if(dincrt(nsp,n,nf).lt.dincrmn(nspt))then
                     trdthrt(n)=trdthrt(n)+drslowgr(nspt)
                  end if
                end if
              end if

              pldth=trdthrt(n)*tnum(nsp,n,nf)

              tnum(nsp,n,nf)=tnum(nsp,n,nf)-pldth
              tpop=tpop+tnum(nsp,n,nf)


              if(narea.eq.nadiag(1))
     -         treedths(nsp,n,nfac,nsub)=treedths(nsp,n,nfac,nsub)+pldth

c resprouting/suckering/coppicing
c effect of woody canopy cover 
              if(nwdysp(nspt).eq.2.or.(nwdysp(nspt).eq.1.and.nfac.eq.3))
     -        then          
                wcvx=shcancvr(nsub,narea)+trcancvr(nsub,narea) 
              else
                wcvx=ushcancvr(nsub,narea)/(wdcvr(nsub,narea)+1.e-6)
              end if
              ewcv=alint(wcvx,ewdcvrsck(1,1,nspt),2)
              resprt=sckrt(nsiz,nspt)*pldth*ewcv
              tresprt(nsp)=tresprt(nsp)+resprt


c mass death - g/m2 subarea

              twd=twd+wdsize(nsp,n,nf)
              wd=wdsize(nsp,n,nf)*trdthrt(n)
              wdsize(nsp,n,nf)=wdsize(nsp,n,nf)-wd

              tgb=tgb+gbsize(nsp,n,nf)
              gb=gbsize(nsp,n,nf)*trdthrt(n)
              gbsize(nsp,n,nf)=gbsize(nsp,n,nf)-gb

              tcw=tcw+cwsize(nsp,n,nf)
              cw=cwsize(nsp,n,nf)*trdthrt(n)
              cwsize(nsp,n,nf)=cwsize(nsp,n,nf)-cw
            
              dwd=dwd + wd
              dgb=dgb + gb
              dcw=dcw + cw

            end do


c if pop size extremely small <1/km2, it is extinct and removed from the location
c can reintroduce by setting tnum  >1/km2
c D-155 (notes/103, notes/104): the POPULATION is removed here, but the species
c SLOT (nspec) is NOT. nspec records the composition table's grant (plantspp, from
c treefac.dat/shrubfac.dat) that the species may occupy this facet; no population
c event revokes that, and nothing anywhere re-grants a slot at runtime (the only
c assignments are trninit/Hbinit at init and Statesv on restore), so deleting it
c was irreversible. It made Wdestab.f:44's `if(nspt.ne.0)` skip the cell forever,
c taking the D-53 clonal-spread term at :136 with it -- so a treeless cell could
c never be colonised, which is the one thing that term exists to do (notes/36 D4).
c The escape hatch in the comment above ("can reintroduce by setting tnum >1/km2")
c was unreachable from inside the model, because Wdyestabn.f:84 requires the slot
c in order to write tnum. Herbaceous species have never had this cull (Hrbshoot.f
c only reads nspec), so keeping the slot makes woody consistent with herb.
            if(tpop.le.1.)then
              if(lgc_oncn.ne.0)call lgcsv(nsp,nf)
              do n=1,6
                tnum(nsp,n,nf)=0
              end do
              root(nsp,nf)=0
              rootcrs(nsp,nf)=0
              gbiom(nsp,nf)=0    
              wood(nsp,nf)=0
              woodcrs(nsp,nf)=0
              flowerseed(nsp,nf)=0
              plantn(nsp,nf)=0
              cagw(nsp,nf)=0
              if(lgc_oncn.ne.0)call lgcdf(lgc_fme,lgc_pne,nsp,nf)
c D-155: the slot deliberately SURVIVES extinction -- see the note above -- for
c TREE species (nwdg = nwdysp(nspt) = 2), which is what makes the tree-only D-53
c term at Wdestab.f:136 able to reach a treeless cell. Until change C-16a that
c half was ungated (measured byte-identical, S71 Gate 2a, 64/64). Since C-16a
c (the owner's answer A26 of 2026-11-29, notes/233) tree slots survive only when
c iencroach=1, because the spread term in Wdestab.f that gives the slot its
c purpose runs only then; otherwise the slot is set to 0, as the original did.
c D-157: SHRUB slots survive too, but ONLY when the shrub clonal-spread term is
c actually running (iencroach=1 and dispfacsh>0). The gate is not cosmetic: with
c the term off, preserving shrub slots was MEASURED to move 39/64 outputs
c including forage/intake/diet (S71 Gate 2a, full-patch variant) -- it perturbs
c the D-35 diet and D-91 herd calibrations while enabling no ecological process,
c because every other path that raises a shrub's tnum is proportional to plants
c already present. Tying the two together means shrub slot persistence can never
c ship without the term that gives it a purpose.
c D-164 (notes/111): the gate is now PER SPECIES. A shrub whose multiplier is 0
c has no clonal-spread term at all, so it has no reason to hold a slot either --
c keeping one would reintroduce exactly the D-157 cost (39 of 64 outputs move,
c perturbing the D-35 diet and D-91 herd calibrations) while enabling no process.
c dispfacsp = 1 everywhere => identical to the pre-D-164 gate; dispfacsh = 0
c still switches the whole of Layer B off regardless of the multipliers.
              if(lgc_oncn.ne.0)call lgcns1(nsp,nf)
              if(.not.(iencroach.eq.1.and.(nwdg.eq.2.or.
     -         (dispfacsh.gt.0..and.dispfacsp(nspt).gt.0.))))nspec(nsp,nf)=0
              if(lgc_oncn.ne.0)call lgcns2(nsp,nf)
            end if


c calc fractions of above and belowground structures lost to mortality
c MBC2026 C-3b (notes/234, M-211): frbdth is the dying plants' share of the
c flower carbon (set on every pass); its nitrogen is added below
            frbdth=0.
            if(dwd.gt.0.)then
              frwddth=dwd/twd
              dthcw(nsp,2)=frwddth*woodcrs(nsp,nf)
              dthfw(nsp,2)=frwddth*wood(nsp,nf)
              dthcr(nsp,2)=frwddth*rootcrs(nsp,nf)
              dthfr(nsp,2)=frwddth*root(nsp,nf)
c note adding to what is in frbltb, it was zeroed in zflows
              frbdth=frwddth*flowerseed(nsp,nf)
              frbltb(nsp)=frbltb(nsp)+frbdth
            end if

            if(dgb.gt.0.)then
               frgbdth=dgb/tgb
               flbltb(nsp,2)=gbiom(nsp,nf)*frgbdth
            end if

            if(dcw.gt.0.)then
              frcgdth=dcw/tcw
              dthcg(nsp,2)=cagw(nsp,nf)*frcgdth
            end if

c reduce death of roots and stems by amount needed for resprouts
c g/m2 = g/plant * plants/km2 * 1e-6 km2/m2
            if(tresprt(nsp).gt.0)then
              frtrspt=rbsizersprt(nspt)*pfrtrta(1,nspt)*
     -          tresprt(nsp)*1.e-6
              frtrspt=amin1(frtrspt,dthfr(nsp,2))
              dthfr(nsp,2)=dthfr(nsp,2)-frtrspt
              crtrspt=rbsizersprt(nspt)*(1.-pfrtrta(1,nspt))*
     -          tresprt(nsp)*1.e-6
              crtrspt=amin1(crtrspt,dthcr(nsp,2))
              dthcr(nsp,2)=dthcr(nsp,2)-crtrspt


              fbrrspt=sbsizersprt(nspt)*pfbrbra(1,nspt)*
     -          tresprt(nsp)*1.e-6
              fbrrspt=amin1(fbrrspt,dthfw(nsp,2))
              dthfw(nsp,2)=dthfw(nsp,2)-fbrrspt
c MBC2026 S49 (notes/55): was rbsizersprt (ROOT-branch resprout size). The stem/
c branch pair is split by pfbrbra and must share sbsizersprt, as its fine half at
c :185 does - mirroring the root pair (:175/:179) which shares rbsizersprt.
              cbrrspt=sbsizersprt(nspt)*(1.-pfbrbra(1,nspt))*
     -          tresprt(nsp)*1.e-6
              cbrrspt=amin1(cbrrspt,dthcw(nsp,2))
              dthcw(nsp,2)=dthcw(nsp,2)-cbrrspt
              
            end if


c nitrogen death
c no retranslocation when a whole plant dies

c coarse
            dthncw(nsp,2)=dthcw(nsp,2)*cwrnc(nspt)
            dthncr(nsp,2)=dthcr(nsp,2)*cwrnc(nspt)
            if(plnc(nsp).lt.cwrnc(nspt))then
              dthncr(nsp,2)=dthcr(nsp,2)*plnc(nsp) 
              dthncw(nsp,2)=dthcw(nsp,2)*plnc(nsp)
            end if

c leaves - direct to litter
            flnltn(nsp,2)=flbltb(nsp,2)*plfnb(nsp)
c repro - all to litter
c MBC2026 C-3b (notes/234, M-211): the three lines below charged the whole of
c frbltb, producer's flower fall included, at the mixed concentration,
c though producer.f had already given that fall its nitrogen in frnltn,
c bounded by flowerseedn. The second charge had no bound: it drove
c flowerseedn below zero and the clamp in Nupdate.f made up the
c difference (ledger item N_FSK). Now only the dying plants' share
c frbdth is charged, and no more than the pool still holds after
c producer's three flows. The old lines are kept as comments.
c           frnltn(nsp)=frnltn(nsp)+
c    -       frbltb(nsp)*(prflower(nspt)*flowernb(nspt)+
c    -       prseed(nspt)*seednb(nspt)+prfruit(nspt)*fruitnb(nspt))
            frndth=frbdth*(prflower(nspt)*flowernb(nspt)+
     -       prseed(nspt)*seednb(nspt)+prfruit(nspt)*fruitnb(nspt))
            frndth=amax1(0.,amin1(frndth,flowerseedn(nsp,nf)-
     -       frnltn(nsp)-frnfruit(nsp)-frnseed(nsp)))
            frnltn(nsp)=frnltn(nsp)+frndth
c the rest
            dthnfw(nsp,2)=dthfw(nsp,2)*fwnc(nsp)
            dthnfr(nsp,2)=dthfr(nsp,2)*frnc(nsp)
            dthncg(nsp,2)=dthcg(nsp,2)*cagnc(nspt)

c this to prevent problems when plant is completly dying off
c MBC2026 D-90 (notes/54 F8): last term was dthcg (a biomass, ~50x larger);
c totdn is a sum of N flows and the rescale block below rescales dthncg(nsp,2).
            totdn=dthncw(nsp,2)+dthncr(nsp,2)+dthnfw(nsp,2)+
     -       dthnfr(nsp,2)+dthncg(nsp,2)
            if(totdn.gt.plantn(nsp,nf))then
              dnmx=.5*plantn(nsp,nf) 
              dthncw(nsp,2)=dthncw(nsp,2)/totdn*dnmx
              dthncr(nsp,2)=dthncr(nsp,2)/totdn*dnmx
              dthnfw(nsp,2)=dthnfw(nsp,2)/totdn*dnmx
              dthnfr(nsp,2)=dthnfr(nsp,2)/totdn*dnmx
              dthncg(nsp,2)=dthncg(nsp,2)/totdn*dnmx
            end if

c kill off plants that are not making it - maintain the min size
c this is a little unconventional as do not kill tissues, the tissues will be retained
c but have to do something and no way to know which plants are too small, all lumped in same size class 1
            do n=1,6
              if(tnum(nsp,n,nf).gt.0)then
c g/plant = g/m2 * m2/km2 * km2/plants
                plsiz=wdsize(nsp,n,nf)*1.e6/tnum(nsp,n,nf)
                if(plsiz.lt.0.95*sizemn(nspt))then
c plant/km2 =g/m2 * m2/km2 * plant/g
                  tnum(nsp,n,nf)=wdsize(nsp,n,nf)*
     -             1.e6/(0.95*sizemn(nspt))

                end if
              end if
            end do
 

        end if

1     continue

c call this for resprouts, no seed-based estab
      estab=0
      call wdyestabn(estab,tresprt,nf,nfac,nsub)



      return
      end

