      subroutine dietpatch(narea,ntim)
c distribute foraging effort among forages and
c patches (facets) in each grid-cell
c in relation to available forage and preferences 
c for forages
      include 'arraysiz.inc'
      include 'consprm.inc'
      include 'cvars.inc'
      include 'state.inc'
      include 'statec.inc'
      include 'plprm.inc'
      include 'grdvar3.inc'
      include 'grdvar5.inc'
      include 'grdvar9.inc'
      include 'runcon.inc'
      include 'species.inc'
      include 'cdiscnt.inc'
      include 'cdistr.inc'
      include 'sppmix.inc'
      include 'diettemp.inc'
      include 'place.inc'
      real prsp(nsptx),prsp2(nsptx),prsp3(nsptx)
      real defspp(nsptx),excspp(nsptx)

c zero out arrays - critical as transient by location
c but make sure not in an nscn,nsub,nfac,nsp loop
      prfg=0.
      prfd=0.
      prfw=0.
      prfc=0.

      do 1 nscn=1,nspcon

c zero temp. arrays without nscn index
      
        tpref=1.e-6
        distribpref=1.e-6

        do nsub=1,nsubar
          if(subcvr(nsub,narea).gt.0.)then
            cvrsub=subcvr(nsub,narea)      
            do nfac=1,nfacet
              nf=nfpnt(nfac,nsub,narea)
              do nsp=1,nspmx


                nspt=nspec(nsp,nf)
                if(nspt.gt.0)then


c foraging effort is directly related to total avail. forage (g/m2 cell)
c  (a matching response)
c forage/cell = forage/m2 subarea * m2 subarea/m2 cell
c distributes herbivory in relation to total forage distribution on the cell
c preferences may be interpreted as prop. of animal-days
c on each forage patch (or prop. of animals or prop. of each animals time)
c or an allocation of foraging effort

c allocation of foraging effort is affected by snow
c don't let it be 0, or it will nullify other preference effects
                  esn=efsnow(nscn,nsp,nsub,nfac)
                  esn=amax1(esn,.01)

c for herbs, no CAG use, no branch use, only stem use
                  if(nwdysp(nspt).eq.0)then
                    prfg(nscn,nsp,nsub,nfac)=prfsp(nspt,nscn)*
     -                prfgr(nscn,1)*tavg(nscn,nsp,nsub,nfac)*cvrsub
                    prfd(nscn,nsp,nsub,nfac)=prfsp(nspt,nscn)*
     -                prfdl(nscn,1)*tavd(nscn,nsp,nsub,nfac)*cvrsub
                    prfw(nscn,nsp,nsub,nfac)=prfsp(nspt,nscn)*
     -                prfst(nscn,1)*tavw(nscn,nsp,nsub,nfac)*cvrsub
                    prfc(nscn,nsp,nsub,nfac)=0.
                  end if

c for woodies, CAG and branch are used, stems replaced with "branch" 
                  if(nwdysp(nspt).ge.1)then

                    prfg(nscn,nsp,nsub,nfac)=prfsp(nspt,nscn)*
     -                prfgr(nscn,2)*tavg(nscn,nsp,nsub,nfac)*cvrsub
                    prfd(nscn,nsp,nsub,nfac)=prfsp(nspt,nscn)*
     -                prfdl(nscn,2)*tavd(nscn,nsp,nsub,nfac)*cvrsub
                    prfc(nscn,nsp,nsub,nfac)=prfsp(nspt,nscn)*
     -                prfcg(nscn,2)*tavc(nscn,nsp,nsub,nfac)*cvrsub
                    prfw(nscn,nsp,nsub,nfac)=prfsp(nspt,nscn)*
     -                prfbr(nscn,2)*tavw(nscn,nsp,nsub,nfac)*cvrsub
                  end if

c F-46, notes/385: with iprfpl=1 the draw of the cell is summed with the
c weights for place (place.inc), not those of the diet; same terms and order.
c The caps of place.prm are not used. Nothing else here reads these weights.
                  if(iprfpl.eq.1)then
                    plg=0.
                    pld=0.
                    plw=0.
                    plc=0.
                    if(nwdysp(nspt).eq.0)then
                      plg=plasp(nspt,nscn)*
     -                 plagr(nscn,1)*tavg(nscn,nsp,nsub,nfac)*cvrsub
                      pld=plasp(nspt,nscn)*
     -                 pladl(nscn,1)*tavd(nscn,nsp,nsub,nfac)*cvrsub
                      plw=plasp(nspt,nscn)*
     -                 plast(nscn,1)*tavw(nscn,nsp,nsub,nfac)*cvrsub
                    end if
                    if(nwdysp(nspt).ge.1)then
                      plg=plasp(nspt,nscn)*
     -                 plagr(nscn,2)*tavg(nscn,nsp,nsub,nfac)*cvrsub
                      pld=plasp(nspt,nscn)*
     -                 pladl(nscn,2)*tavd(nscn,nsp,nsub,nfac)*cvrsub
                      plc=plasp(nspt,nscn)*
     -                 placg(nscn,2)*tavc(nscn,nsp,nsub,nfac)*cvrsub
                      plw=plasp(nspt,nscn)*
     -                 plabr(nscn,2)*tavw(nscn,nsp,nsub,nfac)*cvrsub
                    end if
                    distribpref=distribpref+plg+
     -                plw+
     -                pld+plc
                  else
c total pref wt for grid cell for animal distribution, do not include snow here as it
c confounds snow effect in the distrib model
                  distribpref=distribpref+prfg(nscn,nsp,nsub,nfac)+
     -              prfw(nscn,nsp,nsub,nfac)+
     -              prfd(nscn,nsp,nsub,nfac)+prfc(nscn,nsp,nsub,nfac)
                  end if

c apply snow effect to differentiate diet prefs, snow effect varies among species due to heights
                  prfg(nscn,nsp,nsub,nfac)=prfg(nscn,nsp,nsub,nfac)*esn
                  prfd(nscn,nsp,nsub,nfac)=prfd(nscn,nsp,nsub,nfac)*esn
                  prfc(nscn,nsp,nsub,nfac)=prfc(nscn,nsp,nsub,nfac)*esn
                  prfw(nscn,nsp,nsub,nfac)=prfw(nscn,nsp,nsub,nfac)*esn
                  tpref=tpref+prfg(nscn,nsp,nsub,nfac)+
     -              prfw(nscn,nsp,nsub,nfac)+
     -              prfd(nscn,nsp,nsub,nfac)+prfc(nscn,nsp,nsub,nfac)

                end if

              end do  
            end do  
          end if
        end do   



c normalize preference (foraging effort) weights - so sum to 1.0
        prsp=0
        prfac=0
        do nsub=1,nsubar
         if(subcvr(nsub,narea).gt.0.)then
           do nfac=1,nfacet
             nf=nfpnt(nfac,nsub,narea)
             do nsp=1,nspmx
               nspt=nspec(nsp,nf)
               if(nspt.gt.0)then
                 prfg(nscn,nsp,nsub,nfac)=prfg(nscn,nsp,nsub,nfac)/tpref
                 prfd(nscn,nsp,nsub,nfac)=prfd(nscn,nsp,nsub,nfac)/tpref
                 prfw(nscn,nsp,nsub,nfac)=prfw(nscn,nsp,nsub,nfac)/tpref
                 prfc(nscn,nsp,nsub,nfac)=prfc(nscn,nsp,nsub,nfac)/tpref
                 prsp(nspt)=prsp(nspt)+prfg(nscn,nsp,nsub,nfac)+
     -            prfd(nscn,nsp,nsub,nfac)+prfc(nscn,nsp,nsub,nfac)+
     -            prfw(nscn,nsp,nsub,nfac)
                 prfac(nsub,nfac)=prfac(nsub,nfac)+
     -            prfg(nscn,nsp,nsub,nfac)+prfd(nscn,nsp,nsub,nfac)+
     -            prfc(nscn,nsp,nsub,nfac)+prfw(nscn,nsp,nsub,nfac)
     
               end if
             end do
           end do
          end if
        end do

c check if max frac of foraging effort exceeded for any plant spp.
c reduce to that fraction and distribute rest among other spp. in prop. to
c diff between max and current
        prsp3=prsp +1.e-6
c compute excesses, deficits
c iterate 2 times
        do iter=1,2

        prsp2=prsp
        texc=0
        tdef=0
        sumprdef=1.e-6
c MBC2026 S49 (notes/55): these three preference-cap loops index a system plant TYPE
c (nspt, 1..nptyp=15) but were bounded by nspmx (=12, the per-facet BIN count), so
c types 13-15 (cattail, invasive graminoid, invasive forb - all defined in the deck)
c never had prefmax applied; e.g. bison's invasive-forb prefmax was unenforced. The
c prsp/excspp/defspp arrays are all nsptx(15). nptyp is in /runcon/. Approved S49.
        do nspt=1,nptyp
          if(prsp(nspt).gt.prefmax(nspt,nscn))then
            excspp(nspt)=prsp(nspt)-prefmax(nspt,nscn)
            defspp(nspt)=0
            texc=texc+excspp(nspt)
          else
            defspp(nspt)=prefmax(nspt,nscn)-prsp(nspt)
            excspp(nspt)=0.
            tdef=tdef+defspp(nspt)
            sumprdef=sumprdef+prsp(nspt)
          end if
        end do

c distribute total excess among defict spp in prop. to original prefs
        if(texc.gt.0.)Then
          sumd=0
          sume=0
c MBC2026 S49: nspmx -> nptyp (see :150)
          do nspt=1,nptyp
            if(excspp(nspt).gt.0.)then
              prsp(nspt)=prefmax(nspt,nscn)
              sume=sume+prsp(nspt)
            elseif(defspp(nspt).gt.0.)then
              prsp(nspt)=prsp(nspt)+texc*(prsp2(nspt)/sumprdef)
              sumd=sumd+prsp(nspt)
            end if
          end do
          avail=1.-sume
c MBC2026 D-54 (notes/00): guard the 0/0 when sumd=0 (no deficient species
c carried any preference this iteration) -- it emitted a peripheral NaN into
c locs.out/conhisto.out. When sumd=0 there is nothing to renormalize, so prsp
c keeps its (finite) value from the loop above. sumprdef is init 1.e-6, safe.
c MBC2026 S49: nspmx -> nptyp (see :150)
          do nspt=1,nptyp
            if(defspp(nspt).gt.0..and.sumd.gt.0.)then
              prsp(nspt)=avail*prsp(nspt)/sumd
            end if
          end do
        end if

        end do

c fractionate among tissues in a species
        do nsp=1,nspmx
          do nsub=1,nsubar
            if(subcvr(nsub,narea).gt.0.)then
              do nfac=1,nfacet
                nf=nfpnt(nfac,nsub,narea)
                nspt=nspec(nsp,nf)
                if(nspt.gt.0)then
                  if(prsp(nspt).gt.0.and.prsp3(nspt).gt.0.)then
                    prfg(nscn,nsp,nsub,nfac)=prsp(nspt)*
     -               prfg(nscn,nsp,nsub,nfac)/prsp3(nspt)
                    prfd(nscn,nsp,nsub,nfac)=prsp(nspt)*
     -               prfd(nscn,nsp,nsub,nfac)/prsp3(nspt)
                    prfw(nscn,nsp,nsub,nfac)=prsp(nspt)*
     -               prfw(nscn,nsp,nsub,nfac)/prsp3(nspt)
                    prfc(nscn,nsp,nsub,nfac)=prsp(nspt)*
     -               prfc(nscn,nsp,nsub,nfac)/prsp3(nspt)
                  end if
                end if
              end do
            end if
          end do
        end do

c fraction of graze vs browse in diet
        tbrw=0
        tgrz=0
        do nsub=1,nsubar
         if(subcvr(nsub,narea).gt.0.)then
           do nfac=1,nfacet
             nf=nfpnt(nfac,nsub,narea)
             do nsp=1,nspmx
               nspt=nspec(nsp,nf)
               if(nspt.gt.0)then
                 if(nwdysp(nspt).eq.0)then
                   tgrz=tgrz+prsp(nspt)
                 else
                   tbrw=tbrw+prsp(nspt)
                 end if
               end if
             end do
           end do
         end if
        end do
        pdietgrz(nscn)=tgrz/(tgrz+tbrw+1.e-6)


        distribfor(nscn)=0.
        frespfordh(nscn)=0.
        frespforgh(nscn)=0.
        frespforcg(nscn)=0.
        frespforwd(nscn)=0.
        thbfor(nscn)=0.
        tcgfor(nscn)=0.
        thbprf(nscn)=0.
        tcgprf(nscn)=0.
        tforsn=0

        do nsub=1,nsubar
          if(subcvr(nsub,narea).gt.0.)then
            do nfac=1,nfacet
              nf=nfpnt(nfac,nsub,narea)
              do nsp=1,nspmx
                nspt=nspec(nsp,nf)
                if(nspt.gt.0)then
                  if(prefmax(nspt,nscn).gt.0.)then
c available forage only includes palatable species (see dietpatc)
c no cag stems - accounted for in tavw 
                    for=tavg(nscn,nsp,nsub,nfac)+
     -                  tavd(nscn,nsp,nsub,nfac)+
     -                  tavw(nscn,nsp,nsub,nfac)

c contribution to biomass used in funct. resp. not to exceed the
c saturating value in the func resp, times the max fraction of foraging effort diet
c otherwise, an unpreferred species could saturate the funct response unrealistically
c forage biomass density for each patch and forage class
c (graze, woody CAG, and woody branch) in g/m2 grid-cell
                    if(prefmax(nspt,nscn).gt..05)then
                      if(nwdysp(nspt).eq.0)then

                        formxg=frespsatgh(nscn)*prefmax(nspt,nscn)

                        if(prfgr(nscn,1).gt.0.)then
                          forg= tavg(nscn,nsp,nsub,nfac)*cvrsub
                          frespforgh(nscn)=
     -                      frespforgh(nscn)+amin1(forg,formxg)
                        else
                          forg=0
                        end if

                        if(prfst(nscn,1).gt.0.)then
c MBC2026 S52 (notes/60): the sibling convention is for<X>=tav<X>*cvrsub
c (forg=tavg, ford=tavd), so the stem term is tavw*cvrsub. The 'forg+' prefix
c folded the grass LEAF into the stem term, so the leaf was counted twice: once
c via forg (frespforgh +amin1(forg) above) and again inside fors, and again in
c for=forg+fors+ford (:304) which feeds distribfor/tforsn (habitat selection).
                          fors=tavw(nscn,nsp,nsub,nfac)*cvrsub
                          frespforgh(nscn)=
     -                    frespforgh(nscn)+amin1(fors,formxg)
                        else
                          fors=0
                        end if
 
                        if(prfdl(nscn,1).gt.0.)then
                          ford= tavd(nscn,nsp,nsub,nfac)*cvrsub
                          formxd=frespsatdh(nscn)*prefmax(nspt,nscn)
                          frespfordh(nscn)=
     -                    frespfordh(nscn)+amin1(ford,formxd)
                        else
                          ford=0
                        end if

                        for=forg+fors+ford
                        distribfor(nscn)=distribfor(nscn)+for
                        tforsn=tforsn+for*efsnow(nscn,nsp,nsub,nfac)

                       else

                         if(prfgr(nscn,2).gt.0.)then
                          forg=tavg(nscn,nsp,nsub,nfac)*cvrsub
                          formx=frespsatgh(nscn)*prefmax(nspt,nscn)
                          frespforcg(nscn)=
     -                     frespforcg(nscn)+amin1(forg,formx)
                         else
                          forg=0
                         end if
                         if(prfdl(nscn,2).gt.0.)then
                          ford= tavd(nscn,nsp,nsub,nfac)*cvrsub
                          formxd=frespsatdh(nscn)*prefmax(nspt,nscn)
                          frespfordh(nscn)=
     -                    frespfordh(nscn)+amin1(ford,formxd)
                         else
                          ford=0
                         end if

                         if(prfcg(nscn,2).gt.0.)then
                          forc=tavc(nscn,nsp,nsub,nfac)*cvrsub
                          formx=frespsatcg(nscn)*prefmax(nspt,nscn)
                          frespforcg(nscn)=
     -                     frespforcg(nscn)+amin1(forc,formx)
                         else
                          forc=0
                         end if
                         if(prfbr(nscn,2).gt.0.)then
                          forw=tavw(nscn,nsp,nsub,nfac)*cvrsub
                          formx=frespsatwd(nscn)*prefmax(nspt,nscn)
                          frespforwd(nscn)=
     -                     frespforwd(nscn)+amin1(forw,formx)
                         else
                           forw=0
                         end if

                         for=forg+ford+forc+forw
                         distribfor(nscn)= distribfor(nscn)+for

                         tforsn=tforsn+for*efsnow(nscn,nsp,nsub,nfac)

                      end if

c accumulate total green browse and herbaceous biomass and foraging effort
                      if(nwdysp(nspt).eq.0)then
                        thbfor(nscn)=thbfor(nscn)+
     -                    tavg(nscn,nsp,nsub,nfac)
                        thbprf(nscn)=thbprf(nscn)+
     -                    prfg(nscn,nsp,nsub,nfac)
                      else
                        tcgfor(nscn)=tcgfor(nscn)+
     -                   tavg(nscn,nsp,nsub,nfac)+
     -                   tavc(nscn,nsp,nsub,nfac)
                        tcgprf(nscn)=tcgprf(nscn)+
     -                   prfg(nscn,nsp,nsub,nfac)+
     -                   prfc(nscn,nsp,nsub,nfac)
                      end if

        

                    end if
                  end if
                end if
              end do
            end do

          end if
        end do

c save the forage amount for habitat selection
c this option used the total mass of forage as used in the funct. resp, no effect of snow,
c no effect of pref. wts.
        if(ihdfd.eq.1)then
          tforage(nscn,narea)=distribfor(nscn)

c this option uses the preference-weight times forage biomass
c will give same result as if use normalized values, which are a measure
c of time allocation to foraging 
        else if(ihdfd.eq.2)then
          tforage(nscn,narea)=distribpref

c this uses total forage, affected by snow
        else if(ihdfd.eq.3)then
          tforage(nscn,narea)=tforsn
        end if


                    
1     continue




      return

      end

