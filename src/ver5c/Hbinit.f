      subroutine hbinit

c initialize herb biomass and nitrogen state variables
      include 'arraysiz.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'species.inc'
      include 'vegattr.inc'
      include 'runcon.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'grdvar1.inc'
      include 'grdvar6.inc'
      include 'plprm.inc'
      include 'sppmix.inc'
      include 'filenam.inc'
      include 'wdprm.inc'
      include 'pathname.inc'

c initialize herbaceous plant biomass
c the veg map is stored in vegtype array

c the option to initialize herb biomass from two biomass maps (overstory and understory)
        if(ispatial.eq.1)then
          if(ihbmap.eq.1)then
            if(herbmap(1:4).eq.'    ')then
              write(*,*)'ihbmap on herblayer.dat says herb biomass maps'
              write(*,*)'are to be used but there is no map name given '
              write(*,*)'on mapprm.prm for overstory herb biomass'
              stop 1
            end if
            if(herbundermap(1:4).eq.'    ')then
              write(*,*)'ihbmap on herblayer.dat says herb biomass maps'
              write(*,*)'are to be used but there is no map name given '
              write(*,*)'on mapprm.prm for understory herb biomass'
              stop 1
            end if
            if(iomsg.eq.1)write(*,*)'Opening herbaceous biomass map '
            call mapread(herbmap)
            yarray=rarray
            call mapread(herbundermap)
            zarray=rarray
          else
            yarray=0.
            zarray=0
          end if
        end if

c check compositions if using veg maps - lookup table is %comp., or convert it to % comp
        if(ihbmap.eq.1)then
          do nveg=1,nvegtype
          do nfac=1,nfacet
            tothb=0
            do nsp=1,nspmx
              nspt=plantspp(nsp,nfac,nveg)
              if(nspt.gt.0)then
                if(nwdysp(nspt).eq.0)tothb=tothb+plantin(nsp,nfac,nveg)
              end if
            end do
            if(tothb.gt.0.)then
              do nsp=1,nspmx
                nspt=plantspp(nsp,nfac,nveg)
                if(nspt.gt.0)then
                  if(nwdysp(nspt).eq.0)plantin(nsp,nfac,nveg)=
     -            plantin(nsp,nfac,nveg)/tothb * 100.
                end if
              end do
            end if
          end do
          end do
        end if


c for this facet/subarea, initialize roots, plant nitrogen and number
        do 1 narea=1,nareat
        if(nstp(1,narea).ne.0)then

            do 2 nsub=1,nsubar
            if(subcvr(nsub,narea).gt.0.)then
              nveg=vegtype(nsub,narea)
              if(nveg.eq.0)then
                write(*,*)'veg type = 0 on non-masked cell in narea ',
     -           narea, 'subarea ',nsub
                stop 1
              end if


c check the tree facet if using a tree cover map - possible that the tree cov map says trees 
c while the habitat (veg) map says none and therefore there is no data on treefac.dat for this veg type
c make tree facet like the open facet if so
              if(itreecovtypemap.eq.1)then
                iok=0
                do nsp=1,nspmx
                  if(ibinfg(nsp).lt.3)then
                    if(plantin(nsp,2,nveg).gt.0.)iok=1
                  end if
                end do 
                if(iok.eq.0)then
                  do nsp=1,nspmx
                    if(ibinfg(nsp).lt.3.and.plantin(nsp,2,nveg).eq.0)
     -                  then
                      plantspp(nsp,2,nveg)=plantspp(nsp,1,nveg)
                      plantin(nsp,2,nveg)=plantin(nsp,1,nveg)
                    end if  
                  end do
                end if
              end if
  
            
              do 3 nfac=1,nfacet
                nf=nfpnt(nfac,nsub,narea)


                do nsp=1,nspmx
c here is where nspec is initialized
                    sppshoot=0
                    if(plantin(nsp,nfac,nveg).gt.0.)then
                       nspt=plantspp(nsp,nfac,nveg)

 
                       if(nspt.gt.0)then
                         if(nwdysp(nspt).eq.0)then
                           nspec(nsp,nf)=nspt

c if a herb biomass map, plantin is % composition, otherwise is biomass

c tree facet - may use a separate map for understory herb biomass
                           if(nfac.eq.2)then
                             if(ihbmapunder.eq.1)then
                               sppshoot=zarray(narea)*
     -                         (plantin(nsp,nfac,nveg)/100.)
                             elseif(ihbmapunder.eq.0.and.ihbmap.eq.1)
     -                         then
                               sppshoot=yarray(narea)*
     -                         (plantin(nsp,nfac,nveg)/100.)
                             else
                               sppshoot=plantin(nsp,nfac,nveg)
                             end if
                           end if

c herb and shrub facets
                           if(nfac.eq.1.or.nfac.eq.3)then
                             if(ihbmap.eq.1)then
                               sppshoot=yarray(narea)*
     -                         (plantin(nsp,nfac,nveg)/100.)
                             else
                               sppshoot=plantin(nsp,nfac,nveg)
                             end if
                           end if

                         end if
                       end if
                    end if

                    if(sppshoot.gt.0.)then

c convert everything to g/m2 subarea = g/m2facet * m2facet/m2subarea
c (input data are in g/m2 facet)
                      shootsub=sppshoot*cvrfac(nfac,nsub,narea)

c roots are based on a root:shoot ratio for the species
c initialize even if an annual
                      if(nannsp(nspt).eq.0)then
                        root(nsp,nf)=shootsub/shootrt(nspt)
c crowns are based on the root/crown ratio
                        if(icrowns(nspt).eq.1)then
                          crown(nsp,nf)=root(nsp,nf)/rtcrwn(1,1,nspt)
                        else
                          crown(nsp,nf)=0.
                        end if
                        
                      else
                        root(nsp,nf)=0.01*shootsub/shootrt(nspt)
                        if(icrowns(nspt).eq.1)then
                          crown(nsp,nf)=0.01*root(nsp,nf)/
     -                     rtcrwn(1,1,nspt)
                        else
                          crown(nsp,nf)=0.
                        end if
                      end if

c seed bank assumed to equal one year of seed production
                      seedbank(nsp,nf)=shootsub*prflowerseed(1,2,nspt)*
     -                 prseed(nspt)
                      seedbankn(nsp,nf)=seedbank(nsp,nf)*seednb(nspt)
c fruit on ground to 0
                      fruit(nsp,nf)=0.
                      fruitn(nsp,nf)=0.


                      rootcrs(nsp,nf)=0.
c initial green to prgbinit of mean shoots 
                      cagw(nsp,nf)=.005*shootsub
                      gbiom(nsp,nf)=prgbinit(nspt)*shootsub
c MBC2021 init biom in leaf age classes equally across age classes
c                      ageleaf(nsp,1,nf)=gbiom(nsp,nf)
c                      do m=2,nlfage
c                        ageleaf(nsp,m,nf)=0
c                      end do
                       do m=1,nlfage
                         ageleaf(nsp,m,nf)=gbiom(nsp,nf)/float(nlfage)
                       end do
c herbs initial live stems - note some spp. w. perreniating stems 
                      stem1=shootsub*(1.-prlf(2,2,nspt))*stmperr(nspt)
                      stem2=prgbinit(nspt)*shootsub*(1.-prlf(2,2,nspt))
                      wood(nsp,nf)=amax1(stem1,stem2)
                      woodcrs(nsp,nf)=0.
c initial leaves to be dead shoots - so some forage for herbivores
c                     dedb(nsp,nf)=shootsub-wood(nsp,nf)
c init at third the max standing crop
                      dedb(nsp,nf)=.33*shootsub
                      dedn(nsp,nf)=dedb(nsp,nf)*dlnb(nspt)



c labile carbon reserves init at max
                      rsrvs(nsp,nf)=rsrv_shtrt(2,2,nspt)*
     -                  (root(nsp,nf)+wood(nsp,nf)+gbiom(nsp,nf))
                      if(rsrv_shtrt(2,2,nspt).lt.rsrv_shtrt(2,1,nspt))
     -                  then
                        write(*,*)'rsrvf(2,2,nspt) must be >'
     -                   //'rsrvf(2,1,nspt)'
                        write(*,*)'species ',nsp
                        stop 1
                      end if
c plant N
c                      plantn(nsp,nf)=
c     -                 actvnbmx(nspt)*(root(nsp,nf)+rsrvs(nsp,nf))
c     -                + (gbiom(nsp,nf)*
c     -                  (leafn_age(2,1,nspt)+leafn_age(2,2,nspt))/2.
c     -                + wood(nsp,nf))*stemnb(nsp)
                     
c MBC2026 D-88 (notes/54 F10): was stemnb(nsp). stemnb is nsptx; every other
c term in this same statement uses nspt, as do all 4 other stemnb references.
                      plantn(nsp,nf)=root(nsp,nf)*rtnb(nspt)
     -                +crown(nsp,nf)*crwnnb(nspt)
     -                + (gbiom(nsp,nf)*
     -                  (leafn_age(2,1,nspt)+leafn_age(2,2,nspt))/2.
     -                + wood(nsp,nf))*stemnb(nspt)

                    end if
                end do

3             continue

            end if
2           continue

        end if
1       continue

 
      return
      end
