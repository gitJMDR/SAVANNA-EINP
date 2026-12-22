      subroutine trninit

      include 'arraysiz.inc'
      include 'state.inc'
      include 'runcon.inc'
      include 'wdprm.inc'
      include 'statew.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'grdvar4.inc'
      include 'species.inc'
      include 'sppmix.inc'
      include 'vegattr.inc'
      include 'filenam.inc'
      include 'grdvar6.inc'
      include 'pathname.inc'
      include 'plprm.inc'

      real htdis(6,6)
      real sppsizdis(6,nsptx,nvegx)
      real tshrbcv(nvegx,nfacx),ttreecv(nvegx)
      real sppsizcvr(6,nsptx,nfacx),sppcvr(nsptx,nfacx)

      sppcvr=0.

c read size class distribution
      open(2,file=adjustl(parmpath//'wdysizdis.prm'))
      read(2,*)iwdysizdis

c initializing from a single height value
      if(iwdysizdis.eq.1)then
        do nht=1,6
          read(2,*)(htdis(n,nht),n=1,6)
        end do
        close(2)
      end if

c read size class distributions for each species for each veg type
      if(iwdysizdis.eq.2)then
        read(2,*)nv,nt
        if(nv.ne.nvegtype)then
          write(*,*)'number of veg types on wdysizdis.prm ne. # '
     '    //'on treefac.dat etc. '
          stop 1
        end if
        if(nt.ne.nptyp)then
          write(*,*)'number of species types on wdysizdis.prm ne. # '
     '    //'on plfile.prm etc. '
          stop 1
        end if
        do nveg=1,nvegtype
          do nsp=1,nptyp   
            read(2,*)n,(sppsizdis(nh,nsp,nveg),nh=1,6)    
          end do
        end do
        close(2)
      end if
             
 
c can skip if no woody facets

      if(nfacet.eq.1)return
                                        

      do 1 nsub=1,nsubar
 
c if initializing tree/shrub hts from height maps read in maps
        zarray=-999.
        yarray=-999.

        if(itrhtmap.eq.1)then
c tree ht map - store in zarray
          if(iomsg.eq.1)write(*,*)'Opening tree ht map for subar ',nsub
          call mapread(treehtmap(nsub))
          do narea=1,nareat
            zarray(narea)=rarray(narea)
          end do
        end if

        if(ishhtmap.eq.1)then
c shrub ht map -store in yarray
          if(iomsg.eq.1)write(*,*)'Opening shrub ht map'
     -    ,' for subar ',nsub
          call mapread(shrubhtmap(nsub))
          do narea=1,nareat
            yarray(narea)=rarray(narea)
          end do  
        end if
 
c read in maps of tree and shrub canopy covers - into xarray and rarray
        rarray=-999.
        xarray=-999.

        if(itrcvmap.eq.1)then
          if(iomsg.eq.1)write(*,*)'Opening tree cover map'
     -      ,' for subar ',nsub
          call mapread(trcancvmap(nsub))
          xarray=rarray
          rarray=-999.
        end if

        do nrr=1,nrow
          nr=nrow-nrr+1
          do nc=1,ncol
           narea=idcel(nr,nc)
          end do
        end do


        if(ishcvmap.eq.1)then
          if(iomsg.eq.1)write(*,*)'Opening shrub cover map'
     -      ,' for subar ',nsub
          call mapread(shcancvmap(nsub))
        end if

c total shrub cover by veg type
        tshrbcv=0
        do nveg=1,nvegtype
          do nfac=2,nfacet
            do nsp=nshbinf,nshbinl
              nspt=plantspp(nsp,nfac,nveg)
              if(nspt.gt.0)then
                if(nwdysp(nspt).eq.1)then
                  tshrbcv(nveg,nfac)=tshrbcv(nveg,nfac)+
     -             plantin(nsp,nfac,nveg)
                end if
              end if
            end do
          end do
        end do

c tree cover comes from veg type
        if(itreecovtypemap.eq.0)then
c calculate ttreecv from the plantin value from treefac.dat
c is needed below even if a tree cover map, to partition cover among species
          ttreecv=0
          do nveg=1,nvegtype
            nfac=2
              do nsp=ntrbinf,ntrbinl
                nspt=plantspp(nsp,nfac,nveg) 
                if(nspt.gt.0)then
                   ttreecv(nveg)=ttreecv(nveg)+
     -              plantin(nsp,nfac,nveg)
                end if
              end do
          end do

c tree cover comes from tree cover type map
        elseif(itreecovtypemap.eq.1)then
          ttreecv=0
          do ntreecov=1,ntreecovtype
            nfac=2
              do nsp=ntrbinf,ntrbinl
                nspt=treecovspp(nsp,ntreecov)
                if(nspt.gt.0)then
                   ttreecv(ntreecov)=ttreecv(ntreecov)+
     -              treecovcov(nsp,ntreecov)
                end if
              end do
          end do
        end if



 

c begin big loop over facets and plant bins

        do 2 nfac=2,nfacet

        do 3 nsp=1,nspmx
          
          do 50 narea=1,nareat
          if(nstp(1,narea).gt.0.and.subcvr(nsub,narea).gt.0.)then

            nf=nfpnt(nfac,nsub,narea)

            nveg=vegtype(nsub,narea)
cMBC2021
            if(itreecovtypemap.eq.1)ntreecov=treecovtype(nsub,narea)

            if(nstp(1,narea).ne.0)then

              nspt=plantspp(nsp,nfac,nveg)

c override tree species with species on treecovtype map
              if(nfac.eq.2)then
                if(nsp.ge.ntrbinf.and.nsp.le.ntrbinl)then
                  if(itreecovtypemap.eq.1)then
                    ntreecov=treecovtype(nsub,narea)
                    nspt=treecovspp(nsp,ntreecov)
                  end if
                end if
              end if


c set species types on facets (woody only)
              if(nspt.gt.0)then

              if(nwdysp(nspt).gt.0)then

                nspec(nsp,nf)=nspt
c check if a tree on the shrub facet
                if((nfac.eq.3.and.nwdysp(nspt).eq.2))then
                  write(*,*)' Tree species on shrub facet '
                  write(*,*)'Check shrubfac.dat '
                  write(*,*)'narea nfac nsp nspt nwdysp nveg ntreecov ',
     -            narea,nfac,nsp,nspt,nwdysp(nspt),nveg,ntreecov
                  stop 1
                end if


c init sizes using method of reading in height or dbh/cdiam maps
c or from lookup table based on cover types (shrubfac.dat, treefac.dat)
c if wcc is 0, then set plant size to 0 as well, ie wcc takes precedence

c shrubs
                if(nwdysp(nspt).eq.1)then
                  if(ishhtmap.eq.1)then
                    if(yarray(narea).gt.0.)then
                      plntsz=yarray(narea)
c convert height or crown diam of shrubs from mm to m, but not mm dbh
                      if(ishbsizunits(2).ne.2)plntsz=plntsz/1000.
                    else
                      plntsz=0
                    end if
                  else
                    plntsz=plantsiz(nsp,nfac,nveg)/1000.
                  end if
                end if
c trees
                if(nwdysp(nspt).eq.2)then
                  if(itrhtmap.eq.1)then
                    if(zarray(narea).gt.0.)then
                      plntsz=zarray(narea)
                    else
                      plntsz=0
                    end if
                  else
                    plntsz=plantsiz(nsp,nfac,nveg)
                    if(itreecovtypemap.eq.1)then
                      ntreecov=treecovtype(nsub,narea)
                      plntsz=treecovsiz(nsp,ntreecov)
                    end if 
                  end if
                end if


c find size class that mean plant height or dbh/cdiam belongs in
                if(plntsz.gt.0.)then
                  if(nwdysp(nspt).eq.1)iwdysizunits=ishbsizunits(nfac)
                  if(nwdysp(nspt).eq.2)iwdysizunits=itrsizunits(nfac)

                  nht=1
c size data are heights - now in meters
                  if(iwdysizunits.eq.1)Then
                    do n=2,6
                      if(plntsz.gt.cantop(n-1,nspt).and.
     -                plntsz.le.cantop(n,nspt))nht=n
                    end do
                    if(plntsz.gt.cantop(6,nspt))nht=6
                  end if
c size data are dbh - mm
                  if(iwdysizunits.eq.2)then
                    do n=2,6
                      if(plntsz.gt.sdiam(n-1,nspt).and.
     -                plntsz.le.sdiam(n,nspt))nht=n
                    end do
                    if(plntsz.gt.sdiam(6,nspt))nht=6
                  end if
c size data are crown diameters - now in meters
                  if(iwdysizunits.eq.3)then
                    do n=2,6
                      if(plntsz.gt.cdiam(n-1,nspt).and.
     -                plntsz.le.cdiam(n,nspt))nht=n
                    end do
                    if(plntsz.gt.cdiam(6,nspt))nht=6
                  end if

                else
                  nht=1
                end if


                if(nwdysp(nspt).eq.1)iwdycovunits=ishbcovunits(nfac)
                if(nwdysp(nspt).eq.2)iwdycovunits=itrcovunits(nfac)

c initializing data are canopy covers
                if(iwdycovunits.eq.1)then

c calculate total plants/m2 given mean m2 canopyarea/plant
c m2canopycover/m2ground * tree/m2canopycover = trees/m2ground
c canarea =total canopy area of this species only - as read-in

c cover is from the treelayer file - plantin is percent cover for species

c shrubs
                  if(nwdysp(nspt).eq.1)then

c tree facet - understory shrubs
                    if(nfac.eq.2)then

c cover of the tree facet - used to find understory shrub cover on subarea basis not facet basis 
                      if(itreecovtypemap.eq.0)then
                        if(itrcvmap.eq.0)then
                          cvtreefac=ttreecv(nveg)/100.
                        else
                          cvtreefac=xarray(narea)/100.
                        end if
                      end if
                      if(itreecovtypemap.eq.1)then
                        ntreecov=treecovtype(nsub,narea)
                        cvtreefac=ttreecv(ntreecov)/100.
                      end if

c for understory shrubs, a cover map is not an option, use data from treefac.dat
                      viscanarea=plantin(nsp,nfac,nveg)/100.

c convert understory shrub cover from m2/m2facet to m2/m2subarea
                      viscanarea=viscanarea*cvtreefac
                      sppcvr(nsp,nfac)=viscanarea


                    end if

c shrub facet - overstory shrubs

                    if(nfac.eq.3)then

c using lookup table shrubfac.dat
                      if(ishcvmap.eq.0)then
                        viscanarea=plantin(nsp,nfac,nveg)/100.
                      end if

c using a cover map, composition is based on proportions in plantin
c % shrub cover on the shrub cover map is a single value that applies to the whole grid cell
                      if(ishcvmap.eq.1)then
                        cv=rarray(narea)/100.
                        pr=plantin(nsp,nfac,nveg)/
     -                   (tshrbcv(nveg,nfac)+1.e-6)
                        viscanarea=pr*cv
                      end if

                      sppcvr(nsp,nfac)=viscanarea

                    end if

                  end if
c end shrub block

c trees
                  if(nwdysp(nspt).eq.2)then

c using lookup table
                    if(itrcvmap.eq.0)then
                      if(itreecovtypemap.eq.0)then
                        viscanarea=plantin(nsp,nfac,nveg)/100.
                      elseif(itreecovtypemap.eq.1)then
                        ntreecov=treecovtype(nsub,narea)
                        viscanarea=treecovcov(nsp,ntreecov)/100.
                      end if
c using a map, composition is based on proportions in plantin
                    elseif(itrcvmap.eq.1)then
                      cv=xarray(narea)/100.
                      if(itreecovtypemap.eq.0)then
                        pr=plantin(nsp,nfac,nveg)/
     -                   (ttreecv(nveg)+1.e-6)
                      elseif(itreecovtypemap.eq.1)then
                        ntreecov=treecovtype(nsub,narea)
                        pr=treecovcov(nsp,ntreecov)/
     -                   (ttreecv(ntreecov)+1.e-6)
                      end if
     -
                      viscanarea=pr*cv
                      sppcvr(nsp,nfac)=viscanarea

                    end if
c end tree block
                  end if





c plants/m2 * m2/km2 = plants/km2
c                  plntot=plntot*1.e6


                end if



c initial woody values are densities #/ha, convert to #/km2
                if(iwdycovunits.eq.2)then
c shrubs
                  if(nwdysp(nspt).eq.1)then
                    if(ishcvmap.eq.1)then
                      pr=plantin(nsp,nfac,nveg)/
     -                 (tshrbcv(nveg,nfac)+1.e-6)
                      plntot=rarray(narea)*100.*pr
                    else
                      plntot=plantin(nsp,nfac,nveg)
                    end if
                  end if
c trees
cMBC2021 rewrote following block
                  if(itreecovtypemap.eq.0)then
                    if(nwdysp(nspt).eq.2)then
                      if(itrcvmap.eq.1)then
                        pr=plantin(nsp,nfac,nveg)/
     -                     (ttreecv(nveg)+1.e-6)
                        plntot=rarray(narea)*100.*pr
                      else
                        plntot=plantin(nsp,nfac,nveg)
                      end if
                    end if

                  elseif(itreecovtypemap.eq.1)then
                    if(nwdysp(nspt).eq.2)then
                      ntreecov=treecovtype(nsub,narea)
c MBC2026 S49 (notes/55): plantin is (nsppx,nfacx,nvegx) -- its 3rd dim is the
c VEG type, but ntreecov is a tree-COVER-type index (a different space). The
c dedicated array is treecovcov(nsppx,nvegx), which the cover-units twin at
c :358-360 uses for exactly this case. Latent: itreecovtypemap=0 in the deck.
                      plntot=treecovcov(nsp,ntreecov)
                    end if
                  end if

                end if



c calculate distribution among size classes
c assign fraction of tree numbers in each class based on the table
c of size class fractions vs. the size class
c (htdis or sppsizdis)
c note size class fractions were also used above to calculate average canopy area/tree
c and then total plant number from that


                do n=1,6

                  if(iwdysizdis.eq.1)then
                    fr=htdis(n,nht)
                  elseif(iwdysizdis.eq.2)then
                    fr=sppsizdis(n,nspt,nveg)
                  end if

                  sppsizcvr(n,nsp,nfac)=fr*sppcvr(nsp,nfac)
c #/km2 = m2canopy/m2ground*plant/m2canopy * 1.e6m2/km2
                  tnum(nsp,n,nf)=sppsizcvr(n,nsp,nfac)*
     -             1.e06/wcarea(n,nspt)

c init size for each age class -
c size used must correspond to that used in wbinit to init wood mass
c g/m2 subarea = plants/km2 * km2/1e6m2 * g/plant
                  size=sbsize(n,nspt)
                  wdsize(nsp,n,nf)=tnum(nsp,n,nf)*size*1.e-6
                  cwsize(nsp,n,nf)=0
                  if(ievrgrn(nspt).eq.1)then
                    gbsize(nsp,n,nf)=wdsize(nsp,n,nf)*ratiolfstm(n,nspt)
                  else
                    gbsize(nsp,n,nf)=0
                  end if
c size classes for each age class - start out as initialized
                  npsize(n,nsp,nfac,nsub)=n

c init diameter increment to max annual so no artificial effect of slow growth 
                  dincrt(nsp,n,nf)=dincrmx(n,nspt)*12.

                end do

                  

              end if
              end if

            end if

          end if
50        continue
c end area loop within each species of each subarea


3       continue
c end species loop

2       continue
c end facet loop


c if treecovtype map says there are no trees but veg map says there are
c then will be simulating a tree facet with no trees -
c prevent this by seeing if there are no tree species on the tree facet
c and if so, then set all other species bins to zero
        if(itreecovtypemap.eq.1)then
          nfac=2
          do narea=1,nareat
            if(nstp(nsub,narea).gt.0)then
              nf=nfpnt(nfac,nsub,narea)
              iwdy=0
              ispp=0
              do nsp=1,nspmx
                nspt=nspec(nsp,nf)
                if(nspt.gt.0)then
                  ispp=1
                  if(nwdysp(nspt).eq.2)iwdy=1
                end if
              end do
              if(ispp.eq.1.and.iwdy.eq.0)then
                do nsp=1,nspmx
                  nspec(nsp,nf)=0
                end do
              end if
            end if
          end do
        end if

c calculate rooted area cover and canopy cover based on the population

        do narea=1,nareat
          if(nstp(1,narea).gt.0.and.subcvr(nsub,narea).gt.0.)then
            call woodycvr(nsub,narea)
c check to make sure understory shrub cover is not > tree cover
            if(shcvru(nsub,narea).gt.wdcvr(nsub,narea))then
              write(*,*)'Understory shrub root cover > tree root cover'
              write(*,*)'Veg. type ',vegtype(nsub,narea),'Cell ',narea
              write(*,*)'Shrub root/can covers ',shcvru(nsub,narea),
     -        ushcancvr(nsub,narea)
              write(*,*)'Tree cover root/can covers ',wdcvr(nsub,narea),
     -        trcancvr(nsub,narea)
              stop 1
            end if
          end if
        end do


c MBC2021 delete the whole section that
c limits total woody cover to max cover on ewdcvrgr for any species

c MBC2021 add this section to replace the one deleted
       nerr=0
       do narea=1,nareat
         if(nstp(1,narea).gt.0.and.subcvr(nsub,narea).gt.0.)then

           do nfac=2,nfacet
             do nsp=1,nspmx

               nveg=vegtype(nsub,narea)
               nspt=plantspp(nsp,nfac,nveg)

               if(nspt.gt.0)then
                 if(nwdysp(nspt).ge.1)then
                   if(nfac.eq.2)then
                     if(nwdysp(nspt).eq.2)then
                       wcv=trcancvr(nsub,narea)
                     else
                       wcv=ushcancvr(nsub,narea)/
     -                   (trcancvr(nsub,narea)+1.e-6)  
                     end if
                   elseif(nfac.eq.3)then
                     wcv=shcancvr(nsub,narea)/
     -                   (1.-trcancvr(nsub,narea)+1.e-6)
                   end if  
 
                   ewcv=alint(wcv,ewdcvrgr(1,1,nspt),4)
                   if(ewcv.le.0.)then
                     nerr=nerr+1
                   end if
                 end if
               end if

             end do
           end do


         end if
       end do

       if(nerr.gt.0)then
         write(*,*)'Warning - '
         write(*,*)'Init woody cover will lead to 0 growth'
         write(*,*)'of woody species due to ewdcvr parm'
       end if  

        


1     continue
c     end subarea loop

      return
      end
