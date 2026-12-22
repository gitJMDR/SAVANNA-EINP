      subroutine fireresp(init,narea)
      include 'arraysiz.inc'
c MBC2026 A-13 (notes/153): carbon ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'blockout.inc'
      include 'fireprm.inc'
      include 'runcon.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'csom.inc'
      include 'plprm.inc'
      include 'wdprm.inc'
      include 'grdvar3.inc'
      include 'grdvar7.inc'
      include 'species.inc'
      real dthcr(nsppx),dthcg(nsppx),dthfw(nsppx),
     -dthcw(nsppx),frbltb(nsppx),dthfr(nsppx),dthcrw(nsppx)
      real flnltn(nsppx),flbltb(nsppx)
      real dthncw(nsppx),dthncr(nsppx),dthnfw(nsppx),
     -dthnfr(nsppx),frnltn(nsppx),dthncrw(nsppx)
      real cmbsln(nsppx),cmbsdn(nsppx)
      include 'effnpp.inc'
      include 'nflows.inc'
      include 'sppmix.inc'
      include 'pathname.inc'
      include 'fuelmoist.inc'
      include 'flameht.inc'
      include 'sysacc.inc'
      include 'firediag.inc'
      include 'suckprm.inc'


      real scrchwd(npsizx),burnwd(npsizx)
      real scrchgb(npsizx),burngb(npsizx)
      real scrchcw(npsizx),burncw(npsizx)



      real tnewpl(nsppx),tresprt(nsppx)
c MBC2026 C-10 (notes/215): findings M-163 and M-164. The six combustion
c losses gloss (green leaf), dloss (standing dead), closs (current annual
c growth of wood), wlossf (fine wood), wlossc (coarse wood) and sloss
c (flowers and seed) are scalars. Loop 1 (do 1) sets them slot by slot, and
c loop 3 (do 3) read them for every slot, so every slot of a burning facet
c was charged the losses of the last occupied slot of loop 1, and after the
c leaf repair in loop 3 rewrote gloss, the next slot was charged that value.
c Now loop 1 keeps each slot's own six values in these arrays (zeroed per
c facet, as locals are static) and loop 3 loads them at the top of each
c slot's pass. No other statement changes; the D-161 clamps stay.
      real glossa(nsppx),dlossa(nsppx),clossa(nsppx),
     -wlossfa(nsppx),wlossca(nsppx),slossa(nsppx)


 

c initialize ------------------------------------------------- -----
      if(init.eq.1)then
        if(iomsg.eq.1)write(*,*)'Opening fireresp.prm'
        open(2,file=adjustl(parmpath//'fireresp.prm'))
        read(2,*)nsevt,npt
        if(npt.ne.nptyp)then
          write(*,*)'nptyp on fireresp.prm ne # spp. on plfile.prm '   
          stop 1
        end if
        if(nsevt.gt.4)then
          write(*,*)'Cannot have >4 fire severities on fireresp.prm'
          write(*,*)'The fireresp.f routine needs to be modified '
          stop 1
        end if

        

        read(2,*)ifiremod

c MBC2021
        if(ifiremod.ne.4)then
c specify fraction of grid cell burnt by severity class
          read(2,*)(fburn(nsev),nsev=1,nsevt)
c no fire model, set fire spread option to use fire maps, not fire model
          ifirespread=1
        end if

        if(ifiremod.eq.4)then
c H-9 candidate A1 (F1, R-709): the line read here holds ifirespread only in
c the layout setting 4 reads; the deck is laid out for setting 2 (fburn here).
c Stop with a plain message instead of a runtime read error.
          read(2,*,iostat=iosfr)ifirespread
          if(iosfr.ne.0.or.ifirespread.lt.0.or.ifirespread.gt.2)then
            write(*,*)'fireresp.prm line 3 must hold ifirespread (0, 1',
     -       ' or 2) when ifiremod is 4; this file is laid out for',
     -       ' ifiremod 2 or 3 (fburn on line 3). Rewrite it to the',
     -       ' ifiremod 4 layout (R package: sv_set_fire_model4).'
            stop 1
          end if
          if(ifirespread.eq.2)then
            read(2,*)(ignition_rate(m),m=1,12)
            read(2,*)((effmoistig(i,j),i=1,2),j=1,3)
            read(2,*)burndays_avg
            read(2,*)ihugecells
          end if
        end if  
  
        read(2,*)itreemort
        read(2,*)ilittercmb

        if(ifirespread.eq.2.and.ifiremod.ne.4)then
          write(*,*)'Must use firemodel if using fire spread model '
          stop 1
        end if

c fire intensity for each fire severity class
        if(ifiremod.eq.2)then
          read(2,*)(scrchhtclass(nsev),nsev=1,nsevt)
          read(2,*)(flamehtclass(nsev),nsev=1,nsevt)
        end if

c fire intensity based on fuel load
        if(ifiremod.eq.3)Then
          read(2,*)((pgrnsev(i,j),i=1,2),j=1,2)
          read(2,*)((scrchht(i,j),i=1,2),j=1,2)
          read(2,*)((flameht(i,j),i=1,2),j=1,2)
        end if



        read(2,*)fcmbnash
        read(2,*)fcmbcash


c options for litter combustion
        if(ilittercmb.eq.1)then
          read(2,*)(fltrcmb(nsev),nsev=1,nsevt)
        end if
        if(ilittercmb.eq.2)then
          read(2,*)((fltrcmbfuel(i,j),i=1,2),j=1,2)
        end if



        read(2,*)(fcrscmb(nsev),nsev=1,nsevt)




        do nspt=1,nptyp

c herbaceous
          if(nwdysp(nspt).eq.0)then
            read(2,*)(lfloss(nspt,nsev),nsev=1,nsevt)
            read(2,*)(frdth(nspt,nsev),nsev=1,nsevt)
          end if
c woody
          if(nwdysp(nspt).ge.1)then

            if(ifiremod.gt.1)then
              read(2,*)(firesckr(n,nspt),n=1,6)
              read(2,*)(firegrm(n,nspt),n=1,6)

              if(itreemort.eq.1)then
                read(2,*)((frdr(i,j,nspt),i=1,2),j=1,2)
              elseif(itreemort.eq.2)then
                read(2,*)barkcm(nspt)
              end if

              if(ifiremod.ne.4)then
                read(2,*)icrownburn(nspt)
              end if

            elseif(ifiremod.eq.1)then
              read(2,*)(pstfirewdycvr(nspt,nsev),nsev=1,nsevt)
              read(2,*)inumcov(nspt)
              read(2,*)(prfirecovgerm(nspt,nsev),nsev=1,nsevt)
            end if

          end if
        end do
        

        close(2)


c D-62: the reserve/severity suckering parameters live in their OWN file, read
c only when the engine is on (suckprm.inc).  Keeping them out of fireresp.prm
c means (a) a legacy fireresp.prm still parses under the new binary, and (b) the
c shipped deck can be toggled back to isuckmodl=0 for exact legacy reproduction
c without reformatting anything - list-directed reads would otherwise mis-consume
c the extra lines.  isuckmodl comes from the /simcon/ namelist, which init reads
c long before fireresp(1,0) is called (Mainprog.f).
        if(isuckmodl.eq.1)then
          if(iomsg.eq.1)write(*,*)'Opening suckering.prm'
          open(2,file=adjustl(parmpath//'suckering.prm'))
          read(2,*)npts
          if(npts.ne.nptyp)then
            write(*,*)'nptyp on suckering.prm ne # spp. on plfile.prm '
            stop 1
          end if
          do nspt=1,nptyp
            if(nwdysp(nspt).ge.1)then
              read(2,*)((esckrsv(i,j,nspt),i=1,2),j=1,2)
              read(2,*)((esckrfli(i,j,nspt),i=1,2),j=1,3)
              read(2,*)fsckrcost(nspt)
            end if
          end do
          close(2)
        end if


c set output array to 0
        flamehtcell=0
        flicell=0

c F3: open the fire-behaviour diagnostics file (only when the fire model is on)
        if(ifiremod.eq.4)then
          open(95,file=adjustl(outpath//'firediag.out'))
          write(95,*)'Month,Week,Year,Nfacets,FuelLoad_gm2,',
     -    'FuelMoist_pct,FlameHt_m,SpreadRate_mmin,',
     -    'FirelineIntensity_kWm,ScorchHt_m,FlameLength_m'
        end if

        return

      end if
c MBC2026 A-13 (notes/153): carbon ledger bracket around the fire step
      if(lgc_on.ne.0)call lgcopn(10,narea,1,0)


c end initialization
c----------------------------------------------------------------------
   
c MBC2026 C-23 (notes/250): npsize (the size class of each woody age class)
c has no cell index. Svland.f sets it cell by cell (wdszcl in its weekly cell
c loop) and this routine runs after that loop, so a burning cell read the
c last loop cell's classes or the previous burning cell's post-fire classes
c (wdszcl at the end of this routine). Recompute this cell's classes from its
c own wdsize and tnum before the facet loop reads them (the litter and
c combustion splits below, wdyfire, firemod, wdyfirecov).
      call wdszcl(narea)

      spreadratecell=0
      burnpercell(narea)=0
c F3 inc-2d: per-cell fireline-intensity accumulator (cover-weighted sum over the
c burning facets of this cell, this timestep; max-stored into flicell after loop)
      flicellx=0.

      flamehtfac=0
      spreadratefac=0
      burnfrac=0

      do nsub=1,nsubar

      do nfac=1,nfacet

      if(ifiremod.eq.4.)then
c F2-b fix (3a): carry decision = dead-fuel + live-fuel moisture-of-extinction
c test computed in fuelmoistall (was: blended fuelmoist > extinctm)
        if(firecarry(nsub,nfac).lt.0.5)go to 2
c        if(fueltotfac(nsub,nfac).lt.100.)go to 2
      end if

      nf=nfpnt(nfac,nsub,narea)
      cvr=cvrfac(nfac,nsub,narea)
      nveg=vegtype(nsub,narea)

c skip if facet cover is at the minimum allowed
      if(cvr.lt..0051)go to 2

c D-62: fireline intensity is only produced by the fire model (ifiremod=4).  Reset
c it per facet (locals are static under -fno-automatic) and flag "not available"
c with a negative value, which wdyfire reads as "no severity modulation".
      fli_kwm=-1.

c determine fire severity

c fire severity map or spread model
      if(ifiremod.le.3)then
        nsev=nfsevr(narea)
      elseif(ifiremod.eq.4)then
        if(ifirespread.eq.0)then
          nsev=nfsevr(narea)
        else
          nsev=1
        end if
      end if


c determine flame and scorch hts
c option based on severity
      if(ifiremod.eq.2)then
        scrht=scrchhtclass(nsev)
        flmht=flamehtclass(nsev) 
      end if

c determine flame and scorch hts from herb plus shrub
c fuel load and greenness
      if(ifiremod.eq.3)then
        fuel=0.
        green=0.
        do nsp=1,nspmx
          nspt=nspec(nsp,nf)
          if(nspt.gt.0)then
            if(nwdysp(nspt).le.1)then
              fuel=fuel+gbiom(nsp,nf)+dedb(nsp,nf)+wood(nsp,nf)
              green=green+gbiom(nsp,nf)+wood(nsp,nf)
            end if
          end if
        end do
        pgreen=green/(fuel+1.e-6)
        effgrn=alint(pgreen,pgrnsev,2)
        scrht=alint(fuel,scrchht,2)*effgrn
        flmht=alint(fuel,flameht,2)*effgrn
      end if

c calculate fire intensity from fire model
      if(ifiremod.eq.4)Then

        call firemod(nf,nfac,nsub,narea,scrht,flmht,
     -    spreadrate_m,cfb,rsc,ros,icrown,fli_kwm,flen_m)

c F3: accumulate this burning facet's behaviour for firediag.out (gated by
c ifiremod=4; any facet reaching here passed the fuel-moisture gate above)
        fdsumload=fdsumload+fueltotfac(nsub,nfac)
        fdsummoist=fdsummoist+fuelmoist(nsub,nfac)*100.
        fdsumflame=fdsumflame+flmht
        fdsumspread=fdsumspread+spreadrate_m*60.
        fdsumfli=fdsumfli+fli_kwm
        fdsumscorch=fdsumscorch+scrht
        fdsumflen=fdsumflen+flen_m
        fdnfac=fdnfac+1
c F3 inc-2d: cover-weighted fireline intensity for this cell's per-cell map
        flicellx=flicellx+fli_kwm*cvr

c F3 inc-2c: same accumulation per output area, for firediag_<block>.out
        if(iblockout.eq.1)then
          do iz=1,nblk
            if(inblock(narea,iz).eq.1)then
              fdsumload_blk(iz)=fdsumload_blk(iz)+fueltotfac(nsub,nfac)
              fdsummoist_blk(iz)=fdsummoist_blk(iz)+fuelmoist(nsub,nfac)*100.
              fdsumflame_blk(iz)=fdsumflame_blk(iz)+flmht
              fdsumspread_blk(iz)=fdsumspread_blk(iz)+spreadrate_m*60.
              fdsumfli_blk(iz)=fdsumfli_blk(iz)+fli_kwm
              fdsumscorch_blk(iz)=fdsumscorch_blk(iz)+scrht
              fdsumflen_blk(iz)=fdsumflen_blk(iz)+flen_m
              fdnfac_blk(iz)=fdnfac_blk(iz)+1
            end if
          end do
        end if

c spread rate 
        if(nfac.eq.1)then
          spreadratefac(nsub,nfac)=spreadrate_m
        else
          if(icrown.eq.0)then
            spreadratefac(nsub,nfac)=spreadrate_m
          else
            spreadratefac(nsub,nfac)=ros
          end if
        end if

c flame ht          
        flamehtfac(nsub,nfac)=flmht

 
c average spread rate for cell, for spreading
        spreadratecell=spreadratecell+
     -     spreadratefac(nsub,nfac)*cvr


c calculate fire size based on spread rate        
c approach of Venevsky et al 2003
c perimeter, based on mean burnday days, exp. distrib

c covert from m/s to m/hr
        spreadrate_hrs=spreadrate_m*3600.
        perim=3.14*spreadrate_m*burnhrs    
c area - an ellipse with half the area of a circle equal to perim
        burnarea=.5*perim**2/(4.*3.15)

c if huge cells with multiple fires per cell per dt and no spreading
        if(ihugecells.eq.1)then
          burnarea=burnarea*fnumdt
        end if

c footprint mode (ifirespread=1): the prescribed footprint cell burns fully.
c The spread-model area above (Venevsky) is keyed off burnhrs, which only the
c ifirespread=2 spread model sets -> burnarea=0 in footprint mode. firemod's
c computed flame/scorch still drive the intensity-dependent effects.
        if(ifirespread.eq.1)burnarea=cvr*cellsz

c fraction of facet burnt
        burnfrac(nsub,nfac)=burnarea/(cvr*cellsz)

        if(burnfrac(nsub,nfac).gt.1.)then
          burnfrac(nsub,nfac)=1.
          burnarea=cvr*cellsz
        end if
        percbrn=100.* burnfrac(nsub,nfac)*cvr

        burnpercell(narea)=burnpercell(narea)+nint(percbrn)


        nsev=1
        fburn(1)=burnfrac(nsub,nfac)

      else
        cvr=cvrfac(nfac,nsub,narea)
        percbrn=100.*fburn(nsev)*cvr
c MBC2026 S52 (notes/60): burnpercell is integer*2 (flameht.inc), so adding a
c REAL truncates toward zero where the ifiremod=4 sibling at :363 rounds with
c nint(). The shipped deck runs ifiremod=2, i.e. this branch, so burned area
c was systematically under-counted by up to 1 percentage point per accumulation.
        burnpercell(narea)=burnpercell(narea)+nint(percbrn)

      end if
      


      firenloss=0
      firenash=0

c litter combustion

c fine litter combustion can be a function of fuel or severity
      if(ilittercmb.eq.1)then
        fcmbltr=fltrcmb(nsev)
      
      elseif(ilittercmb.eq.2)then
        fcmbltr=alint(fuel,fltrcmbfuel,2)
c based on Van Wagner 1972 (cited in Albini 1976)  
c convert from lbs/ft2 to g/m2    
      elseif(ilittercmb.eq.3)then
        fm1fr=fm1/100.
        brnltr=.1926*(1.418-fm1fr)/(.1774+fm1fr)
        brnltr=brnltr*4880.7
c MBC2026 S52 (notes/60): smetcis/sstrcis are CARBON pools while brnltr is a
c fuel BIOMASS load (g/m2, converted from lbs/ft2 two lines up). The coarse
c woody term already divides by the .4 C fraction; the metabolic and
c structural litter terms did not, so a carbon stock was compared against a
c biomass load. Latent: needs ilittercmb=3, the deck ships 1.
        tlittr=(smetcis(1,nf)+sstrcis(1,nf))/.4+sfbrwdc(1,nf)/.4
        fcmbltr=amin1(tlittr,brnltr)/(tlittr+1.e-6)
      end if
      


c coarse litter combustion a function of fire severity only
      fcmbcrs=fcrscmb(nsev)

      cmblitmc=fburn(nsev)*smetcis(1,nf)*fcmbltr
      cmblitsc=fburn(nsev)*sstrcis(1,nf)*fcmbltr
      cmblitmn=fburn(nsev)*smetabe(1,1,nf)*fcmbltr
      cmblitsn=fburn(nsev)*sstruce(1,1,nf)*fcmbltr

      
      cmbfbrwc=fburn(nsev)*sfbrwdc(1,nf)*fcmbltr
      cmbfbrwn=fburn(nsev)*sfbrwde(1,1,nf)*fcmbltr

      cmbcrswc=fburn(nsev)*scrswdc(1,nf)*fcmbcrs
      cmbcrswn=fburn(nsev)*scrswde(1,1,nf)*fcmbcrs

      smetcis(1,nf)=smetcis(1,nf)-cmblitmc
      sstrcis(1,nf)=sstrcis(1,nf)-cmblitsc
      smetabe(1,1,nf)=smetabe(1,1,nf)-cmblitmn
      sstruce(1,1,nf)=sstruce(1,1,nf)-cmblitsn

      sfbrwdc(1,nf)=sfbrwdc(1,nf)-cmbfbrwc
      sfbrwde(1,1,nf)=sfbrwde(1,1,nf)-cmbfbrwn
      scrswdc(1,nf)=scrswdc(1,nf)-cmbcrswc
      scrswde(1,1,nf)=scrswde(1,1,nf)-cmbcrswn
      if(lgc_onc.ne.0)call lgcb(lgc_fbm,cmblitmc,nf)
      if(lgc_onc.ne.0)call lgcb(lgc_fbs,cmblitsc,nf)
      if(lgc_onc.ne.0)call lgcb(lgc_fbf,cmbfbrwc,nf)
      if(lgc_onc.ne.0)call lgcb(lgc_fbc,cmbcrswc,nf)
      if(lgc_onn.ne.0)call lgcb(lgc_nfbm,cmblitmn,nf)
      if(lgc_onn.ne.0)call lgcb(lgc_nfbs,cmblitsn,nf)
      if(lgc_onn.ne.0)call lgcb(lgc_nfbf,cmbfbrwn,nf)
      if(lgc_onn.ne.0)call lgcb(lgc_nfbc,cmbcrswn,nf)
      

c combusted N that would go to atmosphere
      firenloss=firenloss+(cmblitmn+cmblitsn+cmbfbrwn+cmbcrswn)
     -   *(1.-fcmbnash)
c combusted to ash  - mineral N 
      sminerl(1,1,nf)=sminerl(1,1,nf)+
     -      fcmbnash*(cmblitmn+cmblitsn+cmbfbrwn+cmbcrswn)
      if(lgc_onn.ne.0)
     -  call lgcb(lgc_nfal,
     -    fcmbnash*(cmblitmn+cmblitsn+cmbfbrwn+cmbcrswn),nf)

c if did model charcoal this would be how
c do not transfer to litter, as not decomposable
c      charcoal(nf)=charcoal(nf)+
c     -      fcmbcash*(cmblitmc+cmblitsc+cmbfbrwc+cmbcrswc)



c plant responses by species

      tresprt=0
      tnewpl=0
c MBC2026 C-10 (notes/215): this facet's per-slot combustion losses
      glossa=0
      dlossa=0
      clossa=0
      wlossfa=0
      wlossca=0
      slossa=0

      do 1 nsp=1,nspmx
        nspt=nspec(nsp,nf)
        if(nspt.gt.0)then

c Herbaceous
          if(nwdysp(nspt).eq.0)then
c leaf loss within burned - just a function of severity
c herb fuel cannot predict due to heat from crown fire
            lfloss(nspt,5)=lfloss(nspt,nsev)
c plant/root death is a by severity class
c soil heating will also depend on crown fire heat
            frdth(nspt,5)=frdth(nspt,nsev)

c combusted - for herbs, a fraction of tissues in the burned patches, rest of tissues are scorched or die
            gloss=fburn(nsev)*lfloss(nspt,5)*gbiom(nsp,nf)
            dloss=fburn(nsev)*lfloss(nspt,5)*dedb(nsp,nf)
            closs=0
            wlossf=fburn(nsev)*lfloss(nspt,5)*wood(nsp,nf)
            wlossc=0.
            sloss=fburn(nsev)*lfloss(nspt,5)*flowerseed(nsp,nf)
c to litter
            flbltb(nsp)=fburn(nsev)*(1.-lfloss(nspt,5))*gbiom(nsp,nf)
            frbltb(nsp)=fburn(nsev)*(1.-lfloss(nspt,5))*
     -       flowerseed(nsp,nf)
            dthfw(nsp)=fburn(nsev)*(1.-lfloss(nspt,5))*wood(nsp,nf)
            dthcg(nsp)=0
            dthcr(nsp)=0.
            dthcw(nsp)=0.
c root, crown death - to litter
            dthfr(nsp)=fburn(nsev)*frdth(nspt,5)*root(nsp,nf)
            dthcrw(nsp)=fburn(nsev)*frdth(nspt,5)*crown(nsp,nf)
            

          end if



c woody plants
          if(nwdysp(nspt).gt.0)then

            twd=0
            tgb=0
            tcg=0
            do n=1,6
              twd=twd+wdsize(nsp,n,nf)
              tgb=tgb+gbsize(nsp,n,nf)
              tcg=tcg+cwsize(nsp,n,nf)
            end do

c simple option
            if(ifiremod.eq.1)then
c MBC2026 S49 (notes/55): ARITY - wdyfirecov declares 14 dummies but this passed 15
c (an extra cfb after scrchcw), shifting every later actual by one (cfb->burngb,
c burngb->burnwd, ...) and running tresprt off the end. D-93 class; F77 separate
c compilation cannot diagnose it. cfb belongs only to wdyfire (:504). Latent: this
c is the ifiremod=1 simple path and the deck runs ifiremod=2.
              call wdyfirecov(nsp,nf,nfac,nsub,narea,nsev,
     -         scrchgb,scrchwd,scrchcw,burngb,burnwd,burncw,tnewpl,
     -         tresprt)
            end if

c normal options
            if(ifiremod.gt.1)then
              call wdyfire(nsp,nf,nfac,nsub,narea,nsev,
     -        scrht,flmht,scrchgb,scrchwd,scrchcw,cfb,burngb,burnwd,
     -        burncw,tnewpl,tresprt,fli_kwm)
            end if

            twd=0
            tgb=0
            tcg=0
            do n=1,6
              twd=twd+wdsize(nsp,n,nf)
              tgb=tgb+gbsize(nsp,n,nf)
              tcg=tcg+cwsize(nsp,n,nf)
            end do

c amounts to litter (scorched stuff)
            twdscrch=0
            dthfw(nsp)=0
            dthcw(nsp)=0
            dthcg(nsp)=0
            flbltb(nsp)=0
            dthcrw(nsp)=0
            do n=1,6
              nsiz=npsize(n,nsp,nfac,nsub)
              dthfw(nsp)=dthfw(nsp)+scrchwd(n)*pfbrbra(nsiz,nspt)
              dthcw(nsp)=dthcw(nsp)+scrchwd(n)*
     -         (1.-pfbrbra(nsiz,nspt))
              dthcg(nsp)=dthcg(nsp)+scrchcw(n)
              flbltb(nsp)=flbltb(nsp)+scrchgb(n)
              twdscrch=twdscrch+scrchwd(n)
            end do
            frbltb(nsp)=flowerseed(nsp,nf)*twdscrch/(twd+1.e-6)

c total amounts combusted
            gloss=0
            wlossc=0
            wlossf=0
            sloss=0
            closs=0
            twdburn=0
            do n=1,6
              nsiz=npsize(n,nsp,nfac,nsub)
              gloss=gloss+burngb(n)
              wlossf=wlossf+burnwd(n)*pfbrbra(nsiz,nspt)
              wlossc=wlossc+burnwd(n)*(1.-pfbrbra(nsiz,nspt))
              closs=closs+burncw(n)
              twdburn=twdburn+burnwd(n)
            end do
            sloss=flowerseed(nsp,nf)*twdburn/(twd+1.e-6)
            dloss=dedb(nsp,nf)*twdburn/(twd+1.e-6)

c update size class biomass
            do n=1,6
              wdsize(nsp,n,nf)=wdsize(nsp,n,nf)-scrchwd(n)-burnwd(n)
              if(wdsize(nsp,n,nf).lt.0.)wdsize(nsp,n,nf)=0.
              gbsize(nsp,n,nf)=gbsize(nsp,n,nf)-scrchgb(n)-burngb(n)
              gbsize(nsp,n,nf)=amax1(0.,gbsize(nsp,n,nf))
              cwsize(nsp,n,nf)=cwsize(nsp,n,nf)-scrchcw(n)-burncw(n)
              cwsize(nsp,n,nf)=amax1(0.,cwsize(nsp,n,nf))
            end do

c check if size lt. min, now that plants have been killed and
c biomass sizes have been updated, if so, set to the min size
            frtbiomn=0.
c MBC2026 S52 (notes/60): crtbiomn was missing from this reset. S49 correctly
c changed :607 from "crtbiomn=frtbiomn+..." to "crtbiomn=crtbiomn+..." so the
c coarse-root accumulator would self-accumulate like its two siblings here --
c but did not add the matching zeroing. With -fno-automatic it is static, so
c it then grew monotonically across every species, cell and timestep for the
c whole run, dthcr=rootcrs-crtbiomn (:615) went hugely negative and clamped to
c 0, and coarse-root fire mortality was zeroed -- the exact symptom S49's own
c comment at :601 says it fixed. A convention fix without its partner reset is
c half a fix (notes/55 section E.2).
            crtbiomn=0.
            wdbiomn=0.
            do n=1,6
              if(tnum(nsp,n,nf).gt.0.)then
                plsiz=wdsize(nsp,n,nf)*1.e6/tnum(nsp,n,nf)
                if(plsiz.lt.sizemn(nspt))then
                  x=wdsize(nsp,n,nf)
                  wdsize(nsp,n,nf)=1.025*sizemn(nspt)*
     -             tnum(nsp,n,nf)*1.e-6
                  xdef=wdsize(nsp,n,nf)-x
                  pbrn=wlossf/(wlossf+dthfw(nsp)+1.e-6)
                  wlossf=wlossf - (xdef*pbrn)
                  dthfw(nsp)=dthfw(nsp) - xdef*(1.-pbrn)
                end if
 
c identify the new size class for each age class
                if(plsiz.lt.sbsize(1,nspt))nsz=1
                do m=2,6
                  if(plsiz.gt.sbsize(m-1,nspt).and.
     -               plsiz.le.sbsize(m,nspt))nsz=m
                end do
                npsize(n,nsp,nfac,nsub)=nsz

             end if


c calculate fine and coarse root biomass based on what is left
c aboveground, and allometric root/wood ratios
              rtbiomn=wdsize(nsp,n,nf)*
     -         rbsize(nsiz,nspt)/sbsize(nsiz,nspt)
              frtbiomn=frtbiomn + rtbiomn*pfrtrta(nsiz,nspt)
c MBC2026 S49 (notes/55): was frtbiomn as the base - the coarse-root accumulator
c must self-accumulate like its siblings :596 (frtbiomn) and :598 (wdbiomn). As
c written it folded the whole fine-root total into the coarse figure, so
c dthcr=rootcrs-crtbiomn (:605) went negative and clamped to 0 => coarse-root fire
c mortality was effectively zeroed.
              crtbiomn=crtbiomn + rtbiomn*(1.-pfrtrta(nsiz,nspt))
              wdbiomn=wdbiomn+wdsize(nsp,n,nf)
            end do


c finally calculate root death as diff between amount before fire
c and amount needed to match surviving shoots and resprouts
            dthfr(nsp)=root(nsp,nf)-frtbiomn
            dthcr(nsp)=rootcrs(nsp,nf)-crtbiomn

            dthfr(nsp)=amax1(dthfr(nsp),0.)
            dthcr(nsp)=amax1(dthcr(nsp),0.)
 
          end if
c end woody block
 
c Nitrogen death
          dthncw(nsp)=dthcw(nsp)*cwrnc(nspt)
          dthncr(nsp)=dthcr(nsp)*cwrnc(nspt)
c         dthncg(nsp)=dthcg(nsp)*cagnc(nspt)
          dthnfw(nsp)=dthfw(nsp)*fwnc(nsp)
          dthnfr(nsp)=dthfr(nsp)*frnc(nsp)
c MBC2026 S52 (notes/60): the nwdysp guard discarded crown-death NITROGEN for
c herbaceous species. In this model herbs DO carry a crown pool -- icrowns is
c "flag 1 if crown/rhizome biomass in this species" and plforb.prm/
c plcattail.prm/plgrass.prm set it to 1 -- and :476 computes dthcrw for them.
c The consequence was a routing error, not a rounding one: the crown CARBON
c still went to litter (:706) and was debited from crown (:807), while its N
c was neither delivered to litter nor debited from plantn (:845), so plants
c retained N whose carbon had left. The identical calculation on the herbivory
c path, consume.f:1019, carries no such guard. crwnc is set for every species
c (PTMPVARS.F:113/115), so nothing here needs protecting.
          dthncrw(nsp)=dthcrw(nsp)*crwnc(nsp)
          flnltn(nsp)=flbltb(nsp)*plfnb(nsp)
          frnltn(nsp)=frbltb(nsp)*(seednb(nspt)*prseed(nspt)+
     -    flowernb(nspt)*prflower(nspt)+fruitnb(nspt)*prfruit(nspt))

          if(lgc_onc.ne.0)
     -      call lgcb(lgc_fcint,gloss+wlossf+wlossc+dloss,nf)
          if(lgc_onc.ne.0)call lgcb(lgc_fsslo,sloss,nf)
c MBC2026 C-10 (notes/215): keep this slot's own losses for loop 3
          glossa(nsp)=gloss
          dlossa(nsp)=dloss
          clossa(nsp)=closs
          wlossfa(nsp)=wlossf
          wlossca(nsp)=wlossc
          slossa(nsp)=sloss
       end if
1     continue


c MBC2026 C-11 (notes/216): findings M-170 and M-171(a). The reserve paid for
c the resprouts only after wdyestabn (through newplants) had built them, and
c the charge was floored at zero, so a resprout could cost more than the
c reserve held: the difference was carbon made from nothing. Now the count
c asked is capped here, before any shoot is built, by what the reserve can
c pay for, costed on the whole shoot newplants builds (the stem sbsizersprt
c plus its leaf, ratiolfstm(1) per unit stem). Number is cut, not shoot
c size, as the N limiter in wdyestabn does; a zero or negative reserve gives
c no resprouts. The count is then stepped down one representable value at a
c time until the cost by the charge's own expression (below) is within the
c reserve, so rounding cannot overdraw it. wdyestabn can only lower the
c count further (its pr is clamped to 0..1), and nothing between here and
c the charge lowers rsrvs, so the charge stays within the reserve.
      if(isuckmodl.eq.1)then
        do nsp=1,nspmx
          nspt=nspec(nsp,nf)
          if(nspt.gt.0)then
            if(nwdysp(nspt).gt.0)then
              if(tresprt(nsp).gt.0.)then
                ucost=fsckrcost(nspt)*sbsizersprt(nspt)*
     -            (1.+ratiolfstm(1,nspt))*1.e-6
                if(ucost.gt.0.)then
                  tresprt(nsp)=amax1(0.,
     -              amin1(tresprt(nsp),rsrvs(nsp,nf)/ucost))
                  rsvcost=fsckrcost(nspt)*sbsizersprt(nspt)*
     -              (1.+ratiolfstm(1,nspt))*tresprt(nsp)*1.e-6
                  do while(rsvcost.gt.rsrvs(nsp,nf).and.
     -              tresprt(nsp).gt.0.)
                    tresprt(nsp)=nearest(tresprt(nsp),-1.)
                    rsvcost=fsckrcost(nspt)*sbsizersprt(nspt)*
     -                (1.+ratiolfstm(1,nspt))*tresprt(nsp)*1.e-6
                  end do
                end if
              end if
            end if
          end if
        end do
      end if

c calculate n-limited woody establishment
      call wdyestabn(tnewpl,tresprt,nf,nfac,nsub)

c reduce death of roots and stems by amount needed for resprouts
c dont need to do the same with stems, they are added in the newplants routine
      do nsp=1,nspmx
        nspt=nspec(nsp,nf)
        if(nspt.gt.0)then
          if(nwdysp(nspt).gt.0)Then
c g/m2 = g/plant * plants/km2 * 1e-6 km2/m2
            if(tresprt(nsp).gt.0)then

c D-62: charge the clone's labile-carbon reserves for the suckers actually
c created.  tresprt was capped by the reserve before wdyestabn and may have
c been cut further by its N limiter, and newplants does not refill the pool
c for resprouts (see suckprm.inc), so this is a true drawdown.
c MBC2026 C-11 (notes/216): the charge is the whole shoot newplants built, stem
c plus leaf, by the same expression as the cap, so with fsckrcost=1 the reserve
c pays for the wood and leaf built and the charge cannot exceed the reserve
c (before, the stem alone was charged and any excess was floored away). The
c amax1 floor is kept as a guard. producer.f regrows the reserve toward its
c target - but only as fast as the canopy the fire just removed can supply
c photosynthate, which is what makes suckering self-limiting under a short
c fire return interval.
              if(isuckmodl.eq.1)then
                rsvcost=fsckrcost(nspt)*sbsizersprt(nspt)*
     -            (1.+ratiolfstm(1,nspt))*tresprt(nsp)*1.e-6
                if(lgc_onc.ne.0)call lgcb(lgc_crsvq,rsvcost,nf)
                if(lgc_onc.ne.0)call lgcpre(rsrvs(nsp,nf))
                rsrvs(nsp,nf)=amax1(0.,rsrvs(nsp,nf)-rsvcost)
                if(lgc_onc.ne.0)call lgcdec(lgc_crsv,rsrvs(nsp,nf),nf)
              end if

c MBC2026 D-92 (notes/54, was D-67): removed an undocumented `* 1.33` here.
c It scaled only the fine-root half (pfrtrta) of the resprout reserve draw;
c the coarse half (1.-pfrtrta) at 661-2 and the non-fire twin Treepop.f:175-6
c have no such factor, so the 1.33 broke the fine/coarse partition.
              frtrspt=rbsizersprt(nspt)*pfrtrta(1,nspt)*
     -          tresprt(nsp)*1.e-6
              frtrspt=amin1(frtrspt,dthfr(nsp))
              dthfr(nsp)=dthfr(nsp)-frtrspt

              crtrspt=rbsizersprt(nspt)*(1.-pfrtrta(1,nspt))*
     -          tresprt(nsp)*1.e-6
              crtrspt=amin1(crtrspt,dthcr(nsp))
              dthcr(nsp)=dthcr(nsp)-crtrspt

c              fbrrspt=sbsizersprt(nspt)*pfbrbra(1,nspt)*
c     -          tresprt(nsp)*1.e-6
c              fbrrspt=amin1(fbrrspt,dthfw(nsp))
c              dthfw(nsp)=dthfw(nsp)-fbrrspt

c              cbrrspt=rbsizersprt(nspt)*(1.-pfbrbra(1,nspt))*
c     -          tresprt(nsp)*1.e-6
c              cbrrspt=amin1(cbrrspt,dthcw(nsp))
c              dthcw(nsp)=dthcw(nsp)-cbrrspt

            end if
          end if
        end if
      end do
  
c flows of fine roots, leaf, seed to litter

      do 3 nsp=1,nspmx
        nspt=nspec(nsp,nf)
        if(nspt.gt.0)then
c MBC2026 C-10 (notes/215): charge this slot its own losses from loop 1
          gloss=glossa(nsp)
          dloss=dlossa(nsp)
          closs=clossa(nsp)
          wlossf=wlossfa(nsp)
          wlossc=wlossca(nsp)
          sloss=slossa(nsp)
c MBC2026 C-3 (notes/208): guard on the fire's nitrogen debit of this bin (M-210).
c The fire step takes from plantn the combusted N (cmbsln, formed below from the
c same losses) and the N of the tissue it kills (dthncw, dthnfw, flnltn, dthncr,
c dthnfr, and dthncrw for herbs). When that total is more than the bin holds,
c each of these N flows is scaled by one factor, so the step takes what the bin
c holds and no more: through these flows litter, dead wood, ash and air receive
c no N the plant did not have, and the step takes no bin below zero beyond
c rounding (about 1e-7 of the bin). Carbon flows and pools are unchanged. It does
c not repair the causes of the over-debit, and other routines can still take a
c bin a little below zero in the weeks after a fire (notes/208).
          fgtotn=wlossf*fwnc(nsp)+wlossc*cwrnc(nspt)+gloss*plfnb(nsp)
     -      +sloss*seednb(nspt)
          fgtotn=fgtotn+dthncw(nsp)+dthnfw(nsp)+flnltn(nsp)+dthncr(nsp)
     -      +dthnfr(nsp)
          if(nwdysp(nspt).eq.0)fgtotn=fgtotn+dthncrw(nsp)
          fgrdn=1.
          if(fgtotn.gt.0..and.fgtotn.gt.plantn(nsp,nf))
     -      fgrdn=amax1(plantn(nsp,nf),0.)/fgtotn
          if(fgrdn.lt.1.)then
            dthncw(nsp)=dthncw(nsp)*fgrdn
            dthnfw(nsp)=dthnfw(nsp)*fgrdn
            flnltn(nsp)=flnltn(nsp)*fgrdn
            dthncr(nsp)=dthncr(nsp)*fgrdn
            dthnfr(nsp)=dthnfr(nsp)*fgrdn
            dthncrw(nsp)=dthncrw(nsp)*fgrdn
          end if

          dthc=dthfr(nsp)*.4 
          call partlitr(2,nf,nveg,dthc,dthnfr(nsp),
     -    frtlig(nspt),6)
          if(lgc_onc.ne.0)call lgcb(lgc_flfr,dthc,nf)
          if(lgc_onn.ne.0)call lgcb(lgc_nflfr,dthnfr(nsp),nf)

          if(nwdysp(nspt).eq.0)then
            dthc=dthcrw(nsp)*.4 
            call partlitr(2,nf,nveg,dthc,dthncrw(nsp),
     -      frtlig(nspt),9)
            if(lgc_onc.ne.0)call lgcb(lgc_flcn,dthc,nf)
            if(lgc_onn.ne.0)call lgcb(lgc_nflcn,dthncrw(nsp),nf)
          end if

          dthc=flbltb(nsp)*.4
          call partlitr(1,nf,nveg,dthc,flnltn(nsp),
     -    fltlig(nspt),7)
          if(lgc_onc.ne.0)call lgcb(lgc_fllf,dthc,nf)
          if(lgc_onn.ne.0)call lgcb(lgc_nfllf,flnltn(nsp),nf)

          dthc=frbltb(nsp)*.4
          call partlitr(1,nf,nveg,dthc,frnltn(nsp),
     -    fltlig(nspt),8)
          if(lgc_onc.ne.0)call lgcb(lgc_flfs,dthc,nf)
          if(lgc_onn.ne.0)call lgcb(lgc_nflfs,frnltn(nsp),nf)


c flows to dead fine branch, coarse branch and root 
c         fine branch/stem wood
c MBC2026 woody litter at 0.4 (C-27, W1; R-011): wood killed by fire is debited
c at the 0.4 carbon fraction but was credited to the woody litter pools
c at 0.5, as in decomp.f. Credited at 0.4 now, here and for coarse roots
c and coarse wood below. Old line:
c         dthc=dthfw(nsp)*.5
          dthc=dthfw(nsp)*.4
          dthn=dthnfw(nsp)
          sfbrwdc(1,nf)=sfbrwdc(1,nf)+dthc
          if(lgc_onc.ne.0)call lgcb(lgc_flfw,dthc,nf)

          sfbrwde(1,1,nf)=sfbrwde(1,1,nf)+dthn
          if(lgc_onn.ne.0)call lgcb(lgc_nflfw,dthn,nf)

          if(nwdysp(nspt).ge.1)then                
c         coarse roots
c MBC2026 woody litter at 0.4 (C-27, W1; R-011): as for fine branches above. Old line:
c           dthc=dthcr(nsp)*.5
            dthc=dthcr(nsp)*.4
            dthn=dthncr(nsp)
            scrswdc(2,nf)=scrswdc(2,nf)+dthc
            if(lgc_onc.ne.0)call lgcb(lgc_flcr,dthc,nf)
            scrswde(2,1,nf)=scrswde(2,1,nf)+dthn
            if(lgc_onn.ne.0)call lgcb(lgc_nflcr,dthn,nf)

c         coarse wood 
c MBC2026 woody litter at 0.4 (C-27, W1; R-011): as for fine branches above. Old line:
c           dthc=dthcw(nsp)*.5
            dthc=dthcw(nsp)*.4
            dthn=dthncw(nsp)
            scrswdc(1,nf)=scrswdc(1,nf)+dthc
            if(lgc_onc.ne.0)call lgcb(lgc_flcw,dthc,nf)
            scrswde(1,1,nf)=scrswde(1,1,nf)+dthn
            if(lgc_onn.ne.0)call lgcb(lgc_nflcw,dthn,nf)
          end if

c       Nitrogen combusted/volatilizedam

          cmbsln(nsp)=
     -        wlossf*fwnc(nsp)
     -       +wlossc*cwrnc(nspt)
     -       +gloss*plfnb(nsp)
     -       +sloss*seednb(nspt)
c MBC2026 C-3 (notes/208): the guard's factor, set above for this bin
          if(fgrdn.lt.1.)cmbsln(nsp)=cmbsln(nsp)*fgrdn
c CAG not a real state
c    -       +closs*cagnc(nspt)


          if(dedb(nsp,nf).gt.0.)then
            dednc=dedn(nsp,nf)/dedb(nsp,nf)
            cmbsdn(nsp)=dloss*dednc
          else
            dednc=0.
            cmbsdn(nsp)=0.
          end if

c       combusted N and C to ash - mineral N and litter C, convert biomass to C
          sstrcis(1,nf)=sstrcis(1,nf)+
     -      fcmbcash*(wlossf+wlossc+gloss+dloss)*.4
          if(lgc_onc.ne.0)
     -      call lgcb(lgc_fash,fcmbcash*(wlossf+wlossc+gloss+dloss)*.4,
     -        nf)
          sminerl(1,1,nf)=sminerl(1,1,nf)+fcmbnash*(cmbsln(nsp)+
     -        cmbsdn(nsp))
          if(lgc_onn.ne.0)
     -      call lgcb(lgc_nfap,fcmbnash*(cmbsln(nsp)+cmbsdn(nsp)),nf)

c       combusted to ash
          firenash=firenash+fcmbnash*(cmbsln(nsp)+cmbsdn(nsp))
c       combusted N to atmosphere
          firenloss=firenloss+(cmbsln(nsp)+cmbsdn(nsp))*(1.-fcmbnash)

c       Update plant biomass

          
          gbiomsv=gbiom(nsp,nf)

          gbiom(nsp,nf)=gbiom(nsp,nf)-gloss-flbltb(nsp)
          if(lgc_onc.ne.0)call lgcb(lgc_fclf,gloss,nf)
          if(lgc_onc.ne.0)call lgcb(lgc_fslf,flbltb(nsp),nf)

          aget=1.e-6
          do m=1,nlfage
            aget=aget+ageleaf(nsp,m,nf)
          end do
c MBC2026 same pre-existing aget<=0 latent divide as Bupdate.f (notes/39 P4).
c Gated to the suckering engine so the off-state stays byte-identical.
          if(isuckmodl.eq.1.and.aget.le.0.)aget=1.e-6
c MBC2026 D-161 (notes/109), FIX 3 of 3 -- and this is where the cascade STARTS.
c gloss and flbltb are derived from gbiom, which is not constrained to equal
c sum(ageleaf), so a fire can remove more leaf than the age distribution holds.
c Traced on cell 15415 / hazel, 1991-05 week 3: gbiom went to exactly 0 and ALL
c SEVEN cohorts came out of this loop negative (sum -3.73).  Everything that
c follows -- the aget<=0 branch, the x1834 sign flip in Bupdate, the x48.7 fr
c amplification, the march up the cohort ladder into Infinity by 1991-10 -- is
c downstream of these negatives.  Cap the cohort at zero, as its twin in
c Bupdate.f now does; a mass cannot go below empty.
c GATED VARIANT (S73) -- see the note in Bupdate.f.
          do m=1,nlfage
            pr=ageleaf(nsp,m,nf)/aget
            ageleaf(nsp,m,nf)=ageleaf(nsp,m,nf)-(gloss+flbltb(nsp))*pr
            if(isuckmodl.eq.1)
     -        ageleaf(nsp,m,nf)=amax1(0.,ageleaf(nsp,m,nf))
          end do

c sum of gbsize ne. gbiom causes this problem
          if(lgc_onc.ne.0.and.gbiom(nsp,nf).lt.0.)
     -      call lgcb(lgc_fmfk,-gbiom(nsp,nf),nf)
          if(gbiom(nsp,nf).lt.0.)then
             gbiom(nsp,nf)=0
             p=gloss/(gloss+flbltb(nsp)+1.e-6)
             gloss=p*gbiomsv
             flbltb(nsp)=(1-p)*gbiomsv
          end if
          wood(nsp,nf)=wood(nsp,nf)-wlossf-dthfw(nsp)
          if(lgc_onc.ne.0)call lgcb(lgc_fcst,wlossf,nf)
          if(lgc_onc.ne.0)call lgcb(lgc_fsst,dthfw(nsp),nf)
          woodcrs(nsp,nf)=woodcrs(nsp,nf)-wlossc-dthcw(nsp)
          if(lgc_onc.ne.0)call lgcb(lgc_fccw,wlossc,nf)
          if(lgc_onc.ne.0)call lgcb(lgc_fscw,dthcw(nsp),nf)
          if(lgc_onc.ne.0.and.wood(nsp,nf).lt.0.)
     -      call lgcb(lgc_fmfk+1,-wood(nsp,nf),nf)
          wood(nsp,nf)=amax1(wood(nsp,nf),0.)
          if(lgc_onc.ne.0.and.woodcrs(nsp,nf).lt.0.)
     -      call lgcb(lgc_fmfk+2,-woodcrs(nsp,nf),nf)
          woodcrs(nsp,nf)=amax1(woodcrs(nsp,nf),0.)
          root(nsp,nf)=root(nsp,nf)-dthfr(nsp)
          if(lgc_onc.ne.0)call lgcb(lgc_fsfr,dthfr(nsp),nf)
          rootcrs(nsp,nf)=rootcrs(nsp,nf)-dthcr(nsp)
          if(lgc_onc.ne.0)call lgcb(lgc_fscr,dthcr(nsp),nf)
          if(lgc_onc.ne.0.and.root(nsp,nf).lt.0.)
     -      call lgcb(lgc_fmfk+3,-root(nsp,nf),nf)
          root(nsp,nf)=amax1(root(nsp,nf),0.)
          if(lgc_onc.ne.0.and.rootcrs(nsp,nf).lt.0.)
     -      call lgcb(lgc_fmfk+4,-rootcrs(nsp,nf),nf)
          rootcrs(nsp,nf)=amax1(rootcrs(nsp,nf),0.)
          if(nwdysp(nspt).eq.0)then
            crown(nsp,nf)=crown(nsp,nf)-dthcrw(nsp)
            if(lgc_onc.ne.0)call lgcb(lgc_fscn,dthcrw(nsp),nf)
          end if

          if(nwdysp(nspt).eq.0)then
            rsvcon=rsrvs(nsp,nf)/(root(nsp,nf)+1.e-6)
            rsvdth=dthfr(nsp)*rsvcon
            dthfr(nsp)=dthfr(nsp)+rsvdth
          else
            rsvcon=rsrvs(nsp,nf)/(root(nsp,nf)+wood(nsp,nf)+1.e-6)
            rsvnew=rsvcon*(wood(nsp,nf)+root(nsp,nf))
            rsvdth=rsrvs(nsp,nf)-rsvnew
c add dead reserves to dying carbon for transfer to litter
c MBC2026 S49 (notes/55): dthfw appeared TWICE in the denominator. :810 applies fr
c to the fine-ROOT pool and :811 applies (1.-fr) to the fine-wood pool, so fr is the
c root share and the numerator must be dthfr. Twin two-pool splits :576 and :784 each
c put the numerator in the denominator exactly once alongside a different term.
            fr=dthfr(nsp)/(dthfr(nsp)+dthfw(nsp)+wlossf+1.e-6)
            dthfr(nsp)=dthfr(nsp)+rsvdth*dthfr(nsp)*fr
            dthfw(nsp)=dthfw(nsp)+(rsvdth*dthfw(nsp)+wlossf)*(1.-fr)
          end if

          rsrvs(nsp,nf)=rsrvs(nsp,nf)-rsvdth
          if(lgc_onc.ne.0)call lgcb(lgc_frrs,rsvdth,nf)
          if(lgc_onc.ne.0.and.rsrvs(nsp,nf).lt.0.)
     -      call lgcb(lgc_fmfk+6,-rsrvs(nsp,nf),nf)
          rsrvs(nsp,nf)=amax1(rsrvs(nsp,nf),0.)

          cagw(nsp,nf)=cagw(nsp,nf)-closs-dthcg(nsp)
          cagw(nsp,nf)=amax1(cagw(nsp,nf),0.)

          dedb(nsp,nf)=dedb(nsp,nf)-dloss
          if(lgc_onc.ne.0)call lgcb(lgc_fcsd,dloss,nf)
          if(lgc_onc.ne.0.and.dedb(nsp,nf).lt.0.)
     -      call lgcb(lgc_fmfk+7,-dedb(nsp,nf),nf)
          dedb(nsp,nf)=amax1(dedb(nsp,nf),0.)
          dedn(nsp,nf)=dedn(nsp,nf)-cmbsdn(nsp)
          if(lgc_onn.ne.0)call lgcb(lgc_nfcd,cmbsdn(nsp),nf)



          plantn(nsp,nf)=plantn(nsp,nf)-cmbsln(nsp)-
     -      dthncw(nsp)-dthnfw(nsp)-flnltn(nsp)
     -     -dthncr(nsp)-dthnfr(nsp)
          if(lgc_onn.ne.0)call lgcb(lgc_nfcp,cmbsln(nsp),nf)
          if(lgc_onn.ne.0)call lgcb(lgc_nfsp,dthncw(nsp),nf)
          if(lgc_onn.ne.0)call lgcb(lgc_nfsp,dthnfw(nsp),nf)
          if(lgc_onn.ne.0)call lgcb(lgc_nfsp,flnltn(nsp),nf)
          if(lgc_onn.ne.0)call lgcb(lgc_nfsp,dthncr(nsp),nf)
          if(lgc_onn.ne.0)call lgcb(lgc_nfsp,dthnfr(nsp),nf)

          if(nwdysp(nspt).eq.0)then
            plantn(nsp,nf)=plantn(nsp,nf)-dthncrw(nsp)
            if(lgc_onn.ne.0)call lgcb(lgc_nfsc,dthncrw(nsp),nf)
          end if

c Small inaccuracies may cause plantn to be out of range - fix if necess.
          ab=gbiom(nsp,nf)+wood(nsp,nf)+root(nsp,nf)+rsrvs(nsp,nf)
c MBC2026 D-87 (notes/52): was crown(nsp,n). `n` is the woody-size-class counter
c left over from the do n=1,6 loops above (=7, or 0 before any has run) - never a
c valid location index, so this read another cell's crown or ran off the array.
c Bupdate.f:253 has the identical idiom correctly as crown(nsp,nf).
          if(nwdysp(nspt).eq.0)ab=ab+crown(nsp,nf)
c MBC2026 D-88 (notes/54 F3): was cwrnc(nsp). cwrnc is nsptx; line 842 five
c lines below assigns the same crsn the same product with cwrnc(nspt).
          crsn=cwrnc(nspt)*(woodcrs(nsp,nf)+rootcrs(nsp,nf))
          actvnx=plantn(nsp,nf)-crsn
          anb=actvnx/(ab+1.e-6)
          if(anb.lt.actvnbmn(nspt).or.anb.gt.actvnbmx(nspt))then
            an=ab*(actvnbmn(nspt)+actvnbmx(nspt))/2.
            crsn=(woodcrs(nsp,nf)+rootcrs(nsp,nf))*cwrnc(nspt)
c MBC2026 C-3 (notes/208, M-210): the reset of plantn to the mid-range ratio is
c not made: it created or destroyed plant N with no counterpart (ledger item
c FKN_NB, which now reads zero). A bin of a burned facet keeps the plant N it has
c after the fire's debits, whether or not its ratio is inside the range (the
c reset also acted on bins already out of range before the fire); pnuptake,
c excesspn and ptmpvars act on it from the next week. The reset and its two
c ledger hooks are kept below as comments; an and crsn above are now unused.
c           if(lgc_onn.ne.0)call lgcpre(plantn(nsp,nf))
c           plantn(nsp,nf)=an + crsn
c           if(lgc_onn.ne.0)call lgcinc(lgc_nfknb,plantn(nsp,nf),nf)
          end if

          dnmin=dednc*dedb(nsp,nf)
          if(lgc_onn.ne.0)call lgcpre(dedn(nsp,nf))
          dedn(nsp,nf)=amax1(dedn(nsp,nf),dnmin)
          if(lgc_onn.ne.0)call lgcinc(lgc_nfkdn,dedn(nsp,nf),nf)


c            if(nwdysp(nspt).gt.0)then
c              twd=0
c              tgb=0
c              tcg=0
c              do n=1,6
c                twd=twd+wdsize(nsp,n,nf)
c                tgb=tgb+gbsize(nsp,n,nf)
c                tcg=tcg+cwsize(nsp,n,nf)
c              end do
c              write(39,*)'check',twd,wood(nsp,nf)+woodcrs(nsp,nf),
c     -         tgb,gbiom(nsp,nf),tcg,cagw(nsp,nf)
c            end if


        end if
3     continue



c option to return all volatilized N, ash was already returned above
c      sminerl(1,1,nf)=sminerl(1,1,nf)+firenloss


c system wide accumulator
      sumcmbsn=sumcmbsn+firenloss*subcvr(nsub,narea)
      if(iblockout.eq.1)then
        do iz=1,nblk
          if(inblock(narea,iz).eq.1)sumcmbsn_blk(iz)=sumcmbsn_blk(iz)+
     -     firenloss*subcvr(nsub,narea)
        end do
      end if

c diagnostic cell N budget accumulator
      if(nf.eq.nldiag)then
        tcombus=tcombus+firenloss
      end if


2     continue
c end facet/subarea loop
      end do
      end do


c average flame ht for cell, for output
c saves maximum flame height for output interval
c the flamehtcell array is zeroed in svland
      flamehtx=0
      do nsub=1,nsubar
      do nfac=1,nfacet
c MBC2026 S49 (notes/55): cvr is a STALE scalar here -- it holds the cover of the
c last facet/subarea of the main loop (last set at :226/:370) and is not re-read in
c this post-loop, so every facet's flame height was weighted by one facet's cover.
c Weight each by its own cover, as the in-loop twin at :329-330 does.
        x=flamehtfac(nsub,nfac)*cvrfac(nfac,nsub,narea)*100
        flamehtx=flamehtx+x
      end do
      end do
      ix=flamehtx
      if(ix.gt.flamehtcell(narea))flamehtcell(narea)=ix

c F3 inc-2d: per-cell fireline intensity (kW/m), interval max; cap to int*2 range
      ifl=flicellx
      if(ifl.gt.32767)ifl=32767
      if(ifl.gt.flicell(narea))flicell(narea)=ifl
 
      burnareat=burnareat+float(burnpercell(narea))/100.
      if(iblockout.eq.1)then
        do iz=1,nblk
          if(inblock(narea,iz).eq.1)burnareat_blk(iz)=burnareat_blk(iz)+
     -     float(burnpercell(narea))/100.
        end do
      end if


c change woody size classes 
c covers will be recalculated below, but need to know size classes to do that
      call wdszcl(narea)

c calculate new  tree and shrub covers
      do nsub=1,nsubar
        if(subcvr(nsub,narea).gt.0.)then
          ocv0=1.-wdcvr(nsub,narea)-shcvr(nsub,narea)
          wcv0=wdcvr(nsub,narea)
          scv0=shcvr(nsub,narea)
          ucv0=shcvru(nsub,narea)
          call woodycvr(nsub,narea)
          ocv1=1.-wdcvr(nsub,narea)-shcvr(nsub,narea)
          wcv1=wdcvr(nsub,narea)
          scv1=shcvr(nsub,narea)
          ucv1=shcvru(nsub,narea)

c transfer among facets due to change in facet cover caused by loss of woody cover
c   smasstr is called on large change events (ie fire)
c MBC2026 C-19 (M-262): last argument 0, soil and plants moved as before
          call smasstr(nsub,narea,ocv0,ocv1,wcv0,wcv1,scv0,scv1,
     -      ucv0,ucv1,0)
        end if
      end do


      if(lgc_on.ne.0)call lgccls(10)
      return
      end



