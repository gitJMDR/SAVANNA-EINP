      subroutine wdestab(nfac,nsub,narea,ntim)
c woody plant establishment/germination
      include 'arraysiz.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'wdprm.inc'
      include 'grdvar1.inc'
      include 'grdvar3.inc'
      include 'grdvar4.inc'
      include 'encroach.inc'
      include 'runcon.inc'
      include 'species.inc'
      include 'plprm.inc'
      include 'templit.inc'
      include 'watrfl.inc'
      include 'laindx.inc'
      include 'effnpp.inc'
      real hbiom(3)
      real estab(nsppx),tresprt(nsppx)


      nf=nfpnt(nfac,nsub,narea)


c effect of herbaceous plants
      do nfacw=1,nfacet
        nfw=nfpnt(nfacw,nsub,narea)
        cvr=cvrfac(nfacw,nsub,narea)
        hbiom(nfacw)=0.
        do nsp=1,nspmx
          nfw=nfpnt(nfacw,nsub,narea)
          nspt=nspec(nsp,nfw)
          if(nspt.ne.0)then
            if(nwdysp(nspt).eq.0)hbiom(nfacw)=hbiom(nfacw)+
     -       gbiom(nsp,nfw)+wood(nsp,nfw)+dedb(nsp,nfw)
          end if
        end do
        hbiom(nfacw)=hbiom(nfacw)/(cvr +1.e-6)
      end do

      estab=0

      do 1 nsp=1,nspmx
        nspt=nspec(nsp,nf)
        if(nspt.ne.0)then
        if(nwdysp(nspt).gt.0)then

c if an overstory woody, use herb mass and water on the herb facet,
c where new establ assumed to occur
          if(nwdysp(nspt).eq.2.or.(nwdysp(nspt).eq.1.and.nfac.eq.3))
     -     then
            nfacw=1
c if understory shrub, use herb mass and water on tree facet
          else
            nfacw=nfac
          end if

c conditions
          ewatr=alint(wtrlvltop(nsp),ewgrmt(1,1,nspt),2)
          tm=temper
          if(snowat(nf).gt.0.)tm=amin1(temper,0.)
          etemp=alint(tm,etgrmt(1,1,nspt),2)
          eherb=alint(hbiom(nfacw),ehrbet(1,1,nspt),2)

c using potential lai, so that if deciduous, effect still present year around
c          ewlai=alint(wdylaimx(nsub,nfac),ewdlaigrm(1,1,nspt),2)
c woody lai on the facet
          ewlai=alint(wdylaip(nsub,nfac),ewdlaigrm(1,1,nspt),2)
c MBC2021 only understory shrubs are affected by tree LAI on the tree facet
c it is presumed trees and overstory shrubs recruit on the herb facet
          if(nfac.eq.2.and.nwdysp(nspt).eq.1)then
            ewlai=alint(wdylaip(nsub,nfac),ewdlaigrm(1,1,nspt),2)
          else
            ewlai=1.
          end if


c effect of woody canopy cover - space availability in the germinating environment
c  overstory trees and shrubs
          if(nwdysp(nspt).eq.2.or.(nwdysp(nspt).eq.1.and.nfac.eq.3))
     -     then          
             wcv=shcancvr(nsub,narea)+trcancvr(nsub,narea)
c  understory shrubs - need to convert to shrub cover in the tree understory
          else
             wcv=ushcancvr(nsub,narea)/(wdcvr(nsub,narea)+1.e-6)
          end if
          ewcv=alint(wcv,ewdcvrgrm(1,1,nspt),3)

c use only one of herb bio, lai, cover
          eff=ewatr*etemp*amin1(eherb,ewlai,ewcv)
c      if(nsp.eq.7)write(39,*)'eff',eff,etemp,ewcv,ewatr,ewlai,eherb

          if(imgplnt.eq.1.and.imgmon(month).eq.1)then
            if(nfac.eq.nfdiag.and.nsp.eq.nspdiag)then
              if(imgweek.eq.1.or.(imgweek.eq.0.and.ntim.eq.4))then
                i1=wtrlvltop(nsp)*100.
                i3=eherb*100.
                i2=ewatr*100.
                i4=tnum(nsp,1,nf)/100.
                call imagesv5(narea,ntim,1,4,i1,i2,i3,i4)
              end if
            end if
          end if


c if -above the min conditions proceed

          if(eff.gt.0.)then

c establishment
            do n=1,6
              nsiz=npsize(n,nsp,nfac,nsub)
c establ rate (germrt) expressed as # new plants per equivalent plant in size class 6
c scale rate in smaller size classes to ratio of canopy area in size class to that in class 6
              plnew=tnum(nsp,n,nf)*germrt(nsiz,nspt)*eff
     -        *(wcarea(nsiz,nspt)/wcarea(6,nspt))
              estab(nsp)=estab(nsp)+plnew
            end do

c D-53 gated clonal spread (tree species only): add propagule pressure from the
c 8 neighbouring cells' start-of-step tree canopy cover (trcv0), so a treeless
c cell adjacent to aspen can be colonised (in-cell tnum need not be > 0).
c ⚠️ CORRECTED S71 (D-155). This comment used to claim "the aspen species slot is
c registered on the tree facet of grassland cells even when tnum=0, so this loop
c reaches it". trninit.f:202 does register it, but Treepop.f:147 then DELETED it
c in month 1 on exactly those cells, so this loop did NOT reach them and this
c term had never once colonised open ground since v6.0.7. Slot persistence in
c Treepop is what makes it reachable; see encroach.inc. iencroach=0 => never
c evaluated.
            if(iencroach.eq.1.and.nwdysp(nspt).eq.2)then
              cvnbr=0.
              nrr=nrcel(narea)
              ncc=nccel(narea)
              do jr=max0(1,nrr-1),min0(nrow,nrr+1)
                do jc=max0(1,ncc-1),min0(ncol,ncc+1)
                  nan=idcel(jr,jc)
                  if(nan.gt.0.and.nan.ne.narea)
     -             cvnbr=cvnbr+trcv0(nsub,nan)
                end do
              end do
c D-164 (notes/111): dispfacsp(nspt) scales the ANCHOR rate to this species.
c Before D-164 the aspen-fitted dispfac drove black spruce identically, and
c spruce then colonised the 1355 rich-fen cells the AVI raster maps as treeless.
c dispfacsp = 1 for every type => x*1.0 == x exactly => byte-identical off-state.
              estab(nsp)=estab(nsp)+dispfac*dispfacsp(nspt)*cvnbr*eff
            end if

c D-157 (notes/105 Layer B) gated clonal spread, SHRUB species on the SHRUB
c FACET: the exact mirror of the term above, reading the shrub-facet cover
c snapshot shcv0 and the companion rate dispfacsh. Real EINP grassland is
c invaded by shrubs before aspen closes a canopy; without this the model has no
c shrub phase (D-156). Restricted to nfac=3 so that source (shcancvr, which
c Woodycvr.f:83 accumulates from nfac=3 only) and sink are the same population:
c understory shrubs on the tree facet are the separate ushcancvr pool and are
c deliberately excluded -- that is the browse layer D-35/D-91 are calibrated on.
c dispfacsh=0 (default) => never evaluated, so an old deck is byte-identical.
            if(iencroach.eq.1.and.dispfacsh.gt.0..and.
     -       nwdysp(nspt).eq.1.and.nfac.eq.3)then
              cvnbr=0.
              nrr=nrcel(narea)
              ncc=nccel(narea)
              do jr=max0(1,nrr-1),min0(nrow,nrr+1)
                do jc=max0(1,ncc-1),min0(ncol,ncc+1)
                  nan=idcel(jr,jc)
                  if(nan.gt.0.and.nan.ne.narea)
     -             cvnbr=cvnbr+shcv0(nsub,nan)
                end do
              end do
c D-164: the shrub anchor takes the SAME multiplier array -- a species is either
c a tree or a shrub, never both, so one array serves both terms (encroach.inc).
              estab(nsp)=estab(nsp)+dispfacsh*dispfacsp(nspt)*cvnbr*eff
            end if

          end if

        end if
        end if
1     continue

      tresprt=0
      call wdyestabn(estab,tresprt,nf,nfac,nsub)

      return
      end
