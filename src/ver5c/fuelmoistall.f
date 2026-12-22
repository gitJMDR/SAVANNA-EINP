      subroutine fuelmoistall(narea,iburnnow)

c integrate fuel moisture over fuel bed elements to give total fuel moisture

      include 'arraysiz.inc'
      include 'templit.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'species.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'csom.inc'
      include 'wdprm.inc'
      include 'plprm.inc'
      include 'watrfl.inc'
      include 'slprm.inc'
      include 'runcon.inc'
      include 'fuelmoist.inc'
      include 'pathname.inc'
      include 'pptwk.inc'
      include 'fireburn.inc'
c MBC2026 C-24 (notes/252): each cell's own soil water, for the fire
      include 'firesoilw.inc'
      real rwc(2)

c MBC2026 C-23 (notes/250): npsize has no cell index and was last set for
c another cell (the weekly cell loop of Svland.f, or the previous burning
c cell's fire). Recompute this cell's size classes before the fuel-bed read
c of npsize below (fire model 4). Called for each cell the fire step
c examines (Svland.f, firespread.f, firemgmt.f), before fireresp for a
c cell that burns.
      call wdszcl(narea)

c H-9 candidate D (F13, R-380): fm1 and fm10 are scalars last set by the
c weekly cell loop (Svland.f) for its last cell; use this cell's own values
      fm1=fm1c(narea)
      fm10=fm10c(narea)

      fuelmoistcell=0
      fueltotcell=0

c extinction moisture content (per area, climate-dependent via Thornthwaite MI).
c Hoisted ahead of the facet loop so the 3a dead/live carry test can use it.
      tmi=thornth_mi(narea)
      if(tmi.ge.60.)then
        extinctm=40.
      elseif(tmi.gt.0.and.tmi.lt.40.)then
        extinctm=30.
      elseif(tmi.gt.-33..and.tmi.le.0.)then
        extinctm=25.
      elseif(tmi.gt.-66..and.tmi.le.-33.)then
        extinctm=20
      elseif(tmi.lt.-66.)then
        extinctm=15.
      end if
      extinctm=extinctm/100.


      do nsub=1,nsubar

 
      do nfac=1,nfacet

        nf=nfpnt(nfac,nsub,narea)
        cvr=cvrfac(nfac,nsub,narea)+1.e-6
 
        herbliv=0
        herbded=0
        wdyleafliv=0
        wdyleafded=0
        finebr1=0
        finebr10=0
        crsbr100=0
        crsbr1000=0
        fueldep(nsub,nfac)=0.
        
        do nsp=1,nspmx
          nspt=nspec(nsp,nf)
          if(nspt.gt.0)then
            if(nwdysp(nspt).eq.0)then
              herbliv=herbliv+gbiom(nsp,nf)+wood(nsp,nf)
              herbded=herbded+dedb(nsp,nf)
            end if
          end if
        end do

c estimate of herb height (m) based on biomass following Scott 
        herbht=.00068*(herbliv+herbded)
        fueldep(nsub,nfac)=herbht

c sum up woody fuel in the fuel layer (assumed <2m)
        do nsp=1,nspmx
          nspt=nspec(nsp,nf)
          if(nspt.gt.0)then
            if(nwdysp(nspt).ge.1)then
              if(ievrgrn(nspt).eq.1)iconifer=1
              canleaf=0
              totleaf=1.e-6
              do n=1,6
                nsiz=npsize(n,nsp,nfac,nsub)

c material in fuel zone
c canopy must be less than grass ht + .5m
                if(canbot(nsiz,nspt).lt.(herbht+.5))then
                   depth=amin1(cantop(nsiz,nspt),2.)
                   fueldep(nsub,nfac)=amax1(fueldep(nsub,nfac),depth)

                   fmx=amin1(2.,(cantop(nsiz,nspt))-canbot(nsiz,nspt))
                   fmx=amax1(0.,fmx)
                   frf=fmx/(cantop(nsiz,nspt)-canbot(nsiz,nspt))

                   finebr= frf*wdsize(nsp,n,nf)*pfbrbra(nsiz,nspt)
                   coarsebr= frf*wdsize(nsp,n,nf)*
     -               (1.-pfbrbra(nsiz,nspt))

c MBC2026 S49: cantop(nsiz,nsp) -> (nsiz,nspt) at :102,:108; the same cascade uses
c cantop(nsiz,nspt) at :104-105,:121-122 (2nd dim is TYPE). notes/55.
                   if(cantop(nsiz,nspt).lt..5)then
                     finebr1=finebr1+finebr
                   elseif(cantop(nsiz,nspt).ge..5.and.
     -              cantop(nsiz,nspt).le.3.)then
                     finebr1=finebr1+.75*finebr
                     finebr10=finebr10+.25*finebr
                   elseif(cantop(nsiz,nspt).gt.3.)then
                     finebr1=finebr1+.5*finebr
                     finebr10=finebr10+.5*finebr
                   end if
                     
                   if(nwdysp(nspt).eq.1)then
                     crsbr100=crsbr100+coarsebr
                   else
c assume half of live wood of plants with stems >3" is 100hr size (1-3")
                     if(sdiam(nsiz,nspt).le.76.2)then
                       crsbr100=crsbr100+coarsebr
                     end if
                     if(sdiam(nsiz,nspt).gt.76.2)then
                       if(cantop(nsiz,nspt).le.3.)fr100=.5
                       if(cantop(nsiz,nspt).gt.3.)fr100=.25
                       crsbr100=crsbr100+fr100*coarsebr
                       crsbr1000=crsbr1000+(1.-fr100)*coarsebr
                     end if
                   end if
                   wdyleafliv=wdyleafliv+frf*gbsize(nsp,n,nf)
                   canleaf=canleaf+frf*gbsize(nsp,n,nf)

                end if


                totleaf=totleaf+gbsize(nsp,n,nf)



              end do
              wdyleafded=wdyleafded+dedb(nsp,nf)*(canleaf/totleaf)
            end if
          end if
        end do
        


c surface litter
        surflitter=(sstrcis(1,nf)+smetcis(1,nf))/.4

c dead fine branch
c MBC2026 woody litter at 0.4 (C-27, W1; R-011): the woody litter pools hold
c carbon at 0.4 of biomass from C-27 on (they were credited at 0.5), so
c fuel biomass is the carbon over 0.4, as for surface litter above and in
c Fireresp.f. Old line:
c       deadfinebr=sfbrwdc(1,nf)/.5
        deadfinebr=sfbrwdc(1,nf)/.4
c divide into 1hr and 10hr
        finebrt=finebr1+finebr10
        if(finebrt.gt.0.)Then
          pr1=finebr1/(finebr1+finebr10+1.e-6)
          deadbr1=pr1*deadfinebr
          deadbr10=(1.-pr1)*deadfinebr
        else
          deadbr1=0.
          deadbr10=0.
        end if

c assume dead litter has same proportion of 100hr as live plants
        crsbrt=crsbr100+crsbr1000
        if(crsbrt.gt.0.)then
        pr100=crsbr100/crsbrt
c MBC2026 S52 (notes/60): scrswde is the coarse-woody-debris NITROGEN pool;
c the divisor is a carbon-fraction conversion to fuel biomass, so this
c needs the CARBON pool scrswdc. As written a dead-fuel load was built from
c an N stock. Latent in the deck: fuelmoistall is called only under ifiremod 4
c (Svland.f), ifirespread 2 (firespread.f) or ifiremgmt 1 (firemgmt.f).
c MBC2026 woody litter at 0.4 (C-27, W1; R-011): divisor 0.5 to 0.4, as for
c deadfinebr above. Old line:
c         deadbr100=pr100*scrswdc(1,nf)/.5
c H-9 round 2 candidate b2 (R-760): the pool is the stand's coarse
c wood (stems and branches beyond the fine-branch share), pieces mostly
c above 100-hour size; none of it is counted as 100-hour fuel. Old line:
c         deadbr100=pr100*scrswdc(1,nf)/.4
          deadbr100=0.
        else
          deadbr100=0.
        end if

c convert g/m2 subarea to g/m2 facet
        herbliv=herbliv/cvr
        herbded=herbded/cvr
        wdyleafliv=wdyleafliv/cvr
        wdyleafded=wdyleafded/cvr
        surflitter=surflitter/cvr
        deadbr1=deadbr1/cvr
        deadbr10=deadbr10/cvr
        deadbr100=deadbr100/cvr
        finebr1=finebr1/cvr
        finebr10=finebr10/cvr


c calculate surface area/volume of fuel (1/ft), weighted by biomass
        sa1 =2000.*herbded + 1600.*wdyleafded + 2000.*surflitter
     -    +750.*deadbr1
        sa10=109.*deadbr10
        sa100=30.*deadbr100
        saherb=2000.*herbliv
        sawoody=1800.*wdyleafliv + 750.*finebr1 + 109.*finebr10

        fueltotfac(nsub,nfac)=herbded+wdyleafded+surflitter+deadbr1+
     -   deadbr10+deadbr100+herbliv+wdyleafliv+finebr1+finebr10+1.e-6

c F2-b: load-derived SURFACE fuel-bed depth for woody facets (nfac>=2). The old
c canopy-height depth (up to 2 m, set in the woody loop above) drove Rothermel out
c of its surface-fire regime (near-zero bulk density -> runaway spread). Derive the
c depth from the surface fuel load and a fine-bed bulk density fbbulk (g/m3) so the
c packing ratio is physical (bulkdens = fbbulk by construction). Grass facets
c (nfac=1) keep their herbht-based depth. The elevated canopy is still seen by the
c crownfire submodel (nfac>1).
        if(nfac.ge.2.and.fbbulk.gt.0.)
     -   fueldep(nsub,nfac)=fueltotfac(nsub,nfac)/fbbulk

c F2-c: canonical Rothermel/Albini characteristic SAV = surface-area-weighted
c (sum(sigma^2*w)/sum(sigma*w)), consistent with the SA-weighted fuelmoist blend.
c (Was load-weighted sum(sigma*w)/sum(w).) The sa* terms already hold sum(sigma*w)
c per group; sa_sq holds sum(sigma^2*w) using the same per-component sigma values.
        sa_sq=2000.**2*herbded+1600.**2*wdyleafded+2000.**2*surflitter
     -   +750.**2*deadbr1+109.**2*deadbr10+30.**2*deadbr100
     -   +2000.**2*herbliv+1800.**2*wdyleafliv+750.**2*finebr1
     -   +109.**2*finebr10
        sav(nsub,nfac)=sa_sq/(sa1+sa10+sa100+saherb+sawoody+1.e-6)
  
        hrbgrnprcnt=100*herbliv/(herbliv+herbded+1.e-6)
c herbaceous cured % (for the F4 prescription engine, cure_min)
        curing(nsub,nfac)=100.-hrbgrnprcnt

c soil water content
c MBC2026 C-24 (notes/252): this cell's own soil water and water table
c (firesoilw.inc, kept in the Svland.f cell loop); swtravg, wtblwt and
c wtblfr have no cell index and held the last loop cell's values here
        nst=nstp(nsub,narea)
        do l=1,2
          rwc(l)=(firesw(l,nfac,nsub,narea)-wltp(l,nst))/
     -     (fcap(l,nst)-wltp(l,nst))
          rwc(l)=amax1(0.,rwc(l))
          if(firewtw(l,nfac,nsub,narea).gt.0.)then
            rwcdry=rwc(l)
            rwc(l)=rwcdry*(1.-firewtf(l,nfac,nsub,narea))+
     -       firewtf(l,nfac,nsub,narea)
            rwc(l)=amin1(rwc(l),1.0)
          end if
        end do
        rwctot=(rwc(1)*slthck(1,nst)+rwc(2)*slthck(2,nst))/
     -     (slthck(1,nst)+slthck(2,nst))*100

 
c live moisture contents dynamic - related to soil water content
        herbmoist(nsub,nfac)=(30.+.9*rwctot) 
        woodymoist(nsub,nfac)=(60+.9*rwctot) 


c total moisture content weighted by surface area
       sat=saherb+sawoody+sa1+sa10+sa100+1.e-6

       fuelmoist(nsub,nfac)=(herbmoist(nsub,nfac)*saherb + 
     -   woodymoist(nsub,nfac)*sawoody +
     -   fm1*sa1 + fm10*sa10 +
     -   fm100(narea)*sa100)/sat
       fuelmoist(nsub,nfac)=fuelmoist(nsub,nfac)/100.
       fuelmoistcell=fuelmoistcell+fuelmoist(nsub,nfac)*cvr

c F2-b fix (3a): the surface fire carries on the DEAD fine fuel; live fuel is a
c heat sink governed by a live moisture of extinction (Albini 1976/Andrews 2018).
c Split the SA-weighted blend into dead vs live characteristic moisture and flag
c whether this facet can carry fire (used by the Fireresp.f gate); the dead
c moisture is fed to the Rothermel model (firemod.f) so cured fuel actually spreads.
        fmdead=(fm1*sa1+fm10*sa10+fm100(narea)*sa100)/
     -    (sa1+sa10+sa100+1.e-6)/100.
        fmlive=(herbmoist(nsub,nfac)*saherb+woodymoist(nsub,nfac)*sawoody)/
     -    (saherb+sawoody+1.e-6)/100.
        fuelmoist_dead(nsub,nfac)=fmdead
        wdl=(herbded+wdyleafded+surflitter+deadbr1)/
     -    (herbliv+wdyleafliv+finebr1+1.e-6)
        extmlive=amax1(2.9*wdl*(1.-(fm1/100.)/extinctm)-0.226,extinctm)
        if(fmdead.le.extinctm.and.fmlive.le.extmlive)then
          firecarry(nsub,nfac)=1.
        else
          firecarry(nsub,nfac)=0.
        end if
       
       fueltotcell=fueltotcell+fueltotfac(nsub,nfac)*cvr

 
       if(narea.eq.nadiag(1).and.iburnnow.eq.1)then
        write(66,*)
        write(66,*)'Time ',month,nyear,' Facet ',nfac,' Cover',cvr,
     -  'Area ',narea
        write(66,*)'fuels g/m2',herbliv,herbded,wdyleafliv,wdyleafded,
     -  surflitter,deadbr1,
     -  deadbr10,deadbr100,finebr1,finebr10
       write(66,*)'x',sstrcis(1,nf),smetcis(1,nf)
        write(66,*)'sas',saherb,sawoody,sa1,sa10,sa100
        write(66,*)'moistures',herbmoist(nsub,nfac),
     -  woodymoist(nsub,nfac),fm1,fm10,fm100(narea)
        write(66,*)'final fuelbed',fueltotfac(nsub,nfac),
     -   fuelmoist(nsub,nfac),fueldep(nsub,nfac),extinctm,
     -   sav(nsub,nfac),hrbgrnprcnt
       end if



      end do

 
      end do    


c extinction moisture content 
c is now computed ahead of the facet loop (hoisted for the 3a dead/live carry test)
   


      return
      end
