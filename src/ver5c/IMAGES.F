      subroutine imagehdr(nfile)
c open image header file and write header info at end of run
c after min and max's known
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'imgmx.inc'
      include 'cdistr.inc'
      include 'baseppt.inc'
      include 'pathname.inc'
      include 'names.inc'

      character*10 fname

      character*27 varlab1(nv_not_con+nsphx)
      character*27 varlab2(2)
      character*27 varlab2a,varlab2b
      character*27 varlab3(nv_not_con3)
      character*27 varlab4(1)
      character*27 varlab5(4)
      character*27 varlab6(1)

c put name in cols1-18, units in 19-27
c                                      1       2
c                    1                 9       7
      data varlab1/
     -              'Precipitation        mm    ',
     -              'Tree Canopy Cover     %    ',
     -              'Shrub Canopy Cover    %    ',
     -              'Total Green          g/m2  ',
     -              'Herb Green Leaf      g/m2  ',
     -              'Shrub Green Leaf    kg/ha  ',
     -              'Tree Green Leaf     kg/ha  ',
     -              'Snow Depth           cm    ',
     -              'Herbaceous Roots     g/m2  ',
     -              'PlantAvailSoilWatr   mm     ',
     -              'Offtake-cumulative  kg/ha  ',
     -              'ANPP-cumulative     kg/ha  ',
     -              'Herb Live+Dead      kg/ha  ',
     -              'Woody CAG           kg/ha  ',
     -              'Surface Litter C    gC/m2  ',
     -              'Belowgrnd Litter C  gC/m2  ',
     -              'Mean Daily Temper.  deg C  ',
     -               nsphx*' ',
     -               ' '/
c see below for varlab1 for herbivores

      data varlab2/ 'ANPP -               kg/ha ',
     -              'Offtake -            kg/ha '/
      data varlab2a/'ANPP - All Spp       kg/ha '/    
      data varlab2b/'Offtake - All Spp    kg/ha '/

      data varlab3/
     -              'Shade Cover          %     ',
     -              'Thicket Cover        %     ',
     -              'Snow Depth           cm    ',
     -              'Crust Index                ',
     -              'Herbaceous Green    gB/m2  ',
     -              'Herbaceous Dead     gB/m2  ',
     -              'Mean Daily Temper.  deg C  '/

      data varlab4 /'Flame Length        cm     '/

      data varlab5 /'WatEff Establ              ',
     -              'RWC top layer              ',
     -              'EffHerbBio Establ          ',
     -              'Sapling Number             '/

      data varlab6 /'Fireline Intens.    kW/m   '/
     

      if(nfile.eq.1)then
        nvarsi=nv_not_con+nspcon
        fname='image1.hdr'
      else if(nfile.eq.2)then
        nvarsi=2*(nspmx+1)
        fname='image2.hdr'
      else if(nfile.eq.3)then
        nvarsi=nv_not_con3+nspcon+nspcon
        fname='image3.hdr'
      else if(nfile.eq.4)then
        nvarsi=1
        fname='image4.hdr'
      else if(nfile.eq.5)then
        nvarsi=4
        fname='image5.hdr'
      else if(nfile.eq.6)then
        nvarsi=1
        fname='image6.hdr'
      end if

      open(2,file=adjustl(outpath//fname))
      nloci=nareat
      nrowi=nlrow-nfrow+1
      ncoli=nlcol-nfcol+1
      nfmoni=0
      do i=mstrt,mstrt+11
        m=i
        if(m.gt.12)m=m-12
        if(nfmoni.eq.0.and.imgmon(m).eq.1)nfmoni=m
      end do   
      write(2,*)nvarsi
      write(2,*)nrowi
      write(2,*)ncoli
      write(2,*)nloci
      cellw=sqrt(cellsz)*1000.
      write(2,*)cellw
      xllcrnrwin=xllcrnr+ (nfcol-1)*cellw
      yllcrnrwin=yllcrnr+ (nfrow-1)*cellw
      write(2,*)xllcrnrwin
      write(2,*)yllcrnrwin
      write(2,*)nfmoni
      write(2,*)nystrt
      write(2,*)(imgmon(m),m=1,12)
      write(2,*)imgweek

      do nscn=1,nspcon
        if(ihdenimg.eq.0)then
          varlab1(nv_not_con+nscn)=hbname(nscn)//'        '//'#/cell'
        elseif(ihdenimg.eq.1)then
          varlab1(nv_not_con+nscn)=hbname(nscn)//'        '//'#/km2*10'
        end if
      end do
      if(iauacc.eq.1)then
        varlab1(nv_not_con)='Cum Grz Pres AUM  AUM/km2*10'
      else
        varlab1(nv_not_con)='Tot Grz Pres AU AU/km2*10'
      end if
        


      if(nfile.eq.1)then
        do nvar=1,nvarsi
          write(2,200)varlab1(nvar)
        end do
200     format(a27)
      end if

      if(nfile.eq.2)then
        do nsp=1,nspmx
          do nvpl=1,2
            write(2,201)varlab2(nvpl)(1:11),binname(nsp)(1:8),
     -      varlab2(nvpl)(22:27)
          end do 
201       format(a11,1x,a8,1x,a6)
        end do  
        write(2,200)varlab2a
        write(2,200)varlab2b
      end if

      if(nfile.eq.3)then
        do nvar=1,nv_not_con3
          write(2,200)varlab3(nvar)
        end do  
        do nsc=1,nspcon
          nvar=nv_not_con3+nsc
c MBC2021
c          write(2,200)hbname(nsc)//' Forage   '//' gB/m2 '
          write(2,200)hbname(nsc)//' Forage   '//' kg/ha '

        end do
        do nsc=1,nspcon
          nvar=nv_not_con3+nspcon+nsc
          write(2,200)hbname(nsc)//' ME Int   '//'kJ/kg/d'
        end do
      end if

      if(nfile.eq.4)then
        do nvar=1,nvarsi
          write(2,200)varlab4(nvar)
        end do
      end if

      if(nfile.eq.5)then
        do nvar=1,nvarsi
          write(2,200)varlab5(nvar)
        end do
      end if

      if(nfile.eq.6)then
        do nvar=1,nvarsi
          write(2,200)varlab6(nvar)
        end do
      end if

c write min and max
      if(nfile.eq.1)then
        do nvar=1,nvarsi
          write(2,202)vsmx(nvar),vsmn(nvar)
        end do
202     format(i6,1x,i6)
      end if

      if(nfile.eq.2)then
        do nsp=1,nspmx+1
        do nvpl=1,2
          write(2,203)vsmx2(nsp,nvpl),vsmn2(nsp,nvpl)
        end do
        end do
203     format(i6,1x,i6)
      end if

      if(nfile.eq.3)then
        do nvar=1,nvarsi
          write(2,202)vsmx3(nvar),vsmn3(nvar)
        end do
      end if

      if(nfile.eq.4)then
        do nvar=1,nvarsi
          write(2,202)vsmx4(nvar),vsmn4(nvar)
        end do
      end if


      if(nfile.eq.5)then
        do nvar=1,nvarsi
          write(2,202)vsmx5(nvar),vsmn5(nvar)
        end do
      end if

      if(nfile.eq.6)then
        do nvar=1,nvarsi
          write(2,202)vsmx6(nvar),vsmn6(nvar)
        end do
      end if


      close(2)

      return
      end

      subroutine imageminmaxinit
      include 'arraysiz.inc'
      include 'imgmx.inc'

      vsmx=-32000
      vsmn=32000
      vsmx2=-32000
      vsmn2=32000
      vsmx3=-32000
      vsmn3=32000
      vsmx4=-32000
      vsmn4=32000
      vsmx5=-32000
      vsmn5=32000
      vsmx6=-32000
      vsmn6=32000


      return
      end 


      subroutine imagesv1(ntim)
c output data to a file that can be processed into images
c this involves scaling up facet variables to the grid cell level
c using facet cover fractions
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'paccum.inc'
      include 'state.inc'
      include 'cvars.inc'
      include 'statec.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'grdvar5.inc'
      include 'grdvar6.inc'
      include 'pptwk.inc'
      include 'imgmx.inc'
      include 'species.inc'
      include 'plprm.inc'
      include 'slprm.inc'
      include 'csom.inc'
      include 'pathname.inc'
      include 'vegattr.inc'


      nvarsv=nv_not_con + nspcon

      do 3 nvar=1,nvarsv

        narea=0
        do 1 nr=nfrow,nlrow
          do 2 nc=nfcol,nlcol
            narea=narea+1
            ldat1(nc)=0
c a masked cell - write missing value code and finish
            if(nstp(1,narea).eq.0)then
              ldat1(nc)=-999
              go to 2
            end if


c variables that dont need to be scaled up from patch level
            if(nvar.eq.1)then
               if(imgweek.ne.1)then
                 ldat1(nc)=ppt(narea)
               else
                 ldat1(nc)=pptdt(narea)
               end if
            end if
            if(nvar.eq.8)ldat1(nc)=snwdp(narea)
            if(nvar.eq.17)ldat1(nc)=meantemp(narea)
            if(nvar.eq.18)then
              ldat1(nc)=tgpress(narea)
              if(maccum(month).eq.1)tgpress(narea)=0
            end if
            if(nvar.gt.nv_not_con)then
              n=nvar - nv_not_con
              if(n.le.nspcon)then
                if(ihdenimg.eq.0)num=nint(hpop(n,narea))
                if(ihdenimg.eq.1)num=nint(hpop(n,narea)/cellsz*10)
                num=amin0(num,32000)
                ldat1(nc)=num
              else
                ldat1(nc)=0
              end if
            end if
c hrbvimg is in kg/ha *10 - convert to kg/ha
            if(nvar.eq.11)then
              hbvt=0.
              do nsp=1,nspmx
                if(ibinfg(nsp).eq.1)then
                  hbvt=hbvt+hrbvimg(nsp,narea)
                end if
              end do  
              ldat1(nc)=hbvt /10 
            end if
c anppimg is in kg/ha
            if(nvar.eq.12)then
              anpt=0
              do nsp=1,nspmx
                if(ibinfg(nsp).eq.1)then
                  anpt=anpt+anppimg(nsp,narea)
                end if
              end do
              if(anpt.lt.0.)anpt=0.
              if(anpt.gt.32768)then
                 anpt=32768
c                write(*,*)'total npp kg/ha in imagesv capped at 32768',
c    -             narea
c                write(*,*)(anppimg(nsp,narea),nsp=1,nspmx)
c                write(*,*)
              end if
              ldat1(nc)=anpt
            end if
c
c scale up plant biomass and cover
            if((nvar.ge.2.and.nvar.le.7).or.
     -        (nvar.ge.9.and.nvar.le.10))then
              if(nfout.gt.0)then
                nfacf=nfout
                nfacl=nfout
              else
                nfacf=1
                nfacl=nfacet
              end if
              if(nsout.gt.0)then
                nsubf=nsout
                nsubl=nsout
              else
                nsubf=1
                nsubl=nsubar
              end if
            end if

c scale up overstory shrub canopy cover 
            if(nvar.eq.3)then
              tcvr=0.
              do nsub=nsubf,nsubl
                tcvr=tcvr+shcancvr(nsub,narea)*subcvr(nsub,narea)
              end do  
              ldat1(nc)=tcvr*100.
            end if
c scale up tree canopy cover
            if(nvar.eq.2)then
              tcvr=0.
              do nsub=nsubf,nsubl
                tcvr=tcvr+trcancvr(nsub,narea)*subcvr(nsub,narea)
              end do  
              ldat1(nc)=tcvr*100.
            end if
c scale up biomass by functional group
            if((nvar.ge.4.and.nvar.le.7).or.nvar.eq.9.or.nvar.eq.13.
     -          or.nvar.eq.14)then
              tbio=0.
              do nsub=nsubf,nsubl
              do nfac=nfacf,nfacl
                nf=nfpnt(nfac,nsub,narea)
                do nsp=1,nspmx
                  nspt=nspec(nsp,nf)
                  if(nspt.gt.0)then
                    nfg=nwdysp(nspt)+1
                    if(nvar.eq.4)then
                      tbio=tbio+gbiom(nsp,nf)*subcvr(nsub,narea)
                      if(nfg.eq.1)tbio=tbio+
     -                  wood(nsp,nf)*subcvr(nsub,narea)
                    end if
                    if(nvar.eq.5.and.nfg.eq.1)then
                      tbio=tbio+gbiom(nsp,nf)*subcvr(nsub,narea)
                      tbio=tbio+wood(nsp,nf)*subcvr(nsub,narea)
                    else if(nvar.eq.6.and.nfg.eq.2)then
                      tbio=tbio+gbiom(nsp,nf)*subcvr(nsub,narea)
     -                 *10.
                    else if(nvar.eq.7.and.nfg.eq.3)then
                      tbio=tbio+gbiom(nsp,nf)*subcvr(nsub,narea)
     -                 *10.
                    else if(nvar.eq.9.and.nfg.eq.1)then
                      tbio=tbio+root(nsp,nf)*subcvr(nsub,narea)
                    end if
                    if(nvar.eq.13.and.nfg.eq.1)then
                      tbio=tbio+(gbiom(nsp,nf)+wood(nsp,nf)+
     -                    dedb(nsp,nf))*subcvr(nsub,narea)*10.
                    end if
                    if(nvar.eq.14.and.nfg.ge.2)then
                      tbio=tbio+cagw(nsp,nf)*subcvr(nsub,narea)
     -                     *10.
                    end if
                  end if
                end do
              end do
              end do

              if(tbio.gt.32000.or.tbio.lt.-32000)then
                ldat1(nc)=0
              else
                if(tbio.lt.1.)tbio=0.
                ldat1(nc)=tbio
              end if
            end if

c scale up litter C by surface and belowgr
            if(nvar.eq.15.or.nvar.eq.16)then
              l=nvar-14
              tlitc=0.
              do nsub=nsubf,nsubl
              do nfac=nfacf,nfacl
                nf=nfpnt(nfac,nsub,narea)
c MBC2026 S52 (notes/60): Fortran precedence bound *subcvr to sstrcis alone,
c so the metabolic-C component of the litter-C image was never subarea-cover
c weighted. A no-op while nsubar=1 (Init.f:1044 forces subcvr=1 for the sole
c subarea), silently wrong for any multi-subarea deck. Output-only (image1
c nvar=15/16).
                tlitc=tlitc+(smetcis(l,nf)+sstrcis(l,nf))
     -               *subcvr(nsub,narea)
              end do
              end do
              ldat1(nc)=tlitc
            end if

c
c scale up plant available soil water
            if(nvar.eq.10)then
              twat=0.
              do nsub=nsubf,nsubl
              do nfac=nfacf,nfacl
                nf=nfpnt(nfac,nsub,narea)
                nst=nstp(nsub,narea)
                w13=0.
                do l=1,3
                  w13=w13+swatr(l,nf)-wltp(l,nst)
                  if(wtblwt(l,nfac,nsub).gt.0.)then
                    w13=w13+wtblwt(l,nfac,nsub)
                  end if
                end do
                
                twat=twat+cvrloc(nfac,nsub,narea)*w13
              end do
              end do 
              ldat1(nc)=twat
            end if

c save min and max of each variable
            ld=ldat1(nc)
            vsmx(nvar)=max0(vsmx(nvar),ld)
            vsmn(nvar)=min0(vsmn(nvar),ld)

c         end column loop
2         continue
c
c write out the row  - nimgsv is current total number of months saved
c                      (including this one)
          if(imgweek.ne.1)then
            nimgprior=nimgsv-1
          else
            nimgprior=(nimgsv-1)*4 + (ntim-1)
          end if
          nrto=nlrow-nfrow+1
          nrec= (nrto*nvarsv*nimgprior) + (nvar-1)*nrto +
     -         (nr-nfrow+1)
          write(61,rec=nrec)(ldat1(nc),nc=nfcol,nlcol)

c       end row loop
1       continue
c
c     end variable loop
3     continue
c
      close(20)
c
      return
      end


      subroutine imagesv2(ntim)
c output anpp and % consumption data by plant functional group
c to a file that can be processed into images
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar6.inc'
      include 'imgmx.inc'
      include 'pathname.inc'
      data nvarpl/2/

      nvar=0
      do 4 nsp=1,nspmx+1
      do 5 nvpl=1,nvarpl
        nvar=nvar+1

        narea=0
        do 1 nr=nfrow,nlrow
          do 2 nc=nfcol,nlcol
            narea=narea+1
            ldat2(nc)=0

c a masked cell - write missing value code and finish
            if(nstp(1,narea).eq.0)then
              ldat2(nc)=-999
              go to 2
            end if

c anpp was encoded as kg/ha
            if(nsp.le.nspmx)then
              if(nvpl.eq.1)then
                ldat2(nc)=anppimg(nsp,narea)
c hrbvimg was encoded as kg/ha * 10 - convert to kg/ha
              else if(nvpl.eq.2)then
                x=float(hrbvimg(nsp,narea))/10.
                ldat2(nc)=nint(x)
              end if

c total anpp and hrbv sum of all plant spp
            else if(nsp.gt.nspmx)then
              ldat2(nc)=0
              anp=0
              hbv=0
              if(nvpl.eq.1)then
                do ns=1,nspmx
                  anp=anp+float(anppimg(ns,narea))
                end do
                ldat2(nc)=anp
              else if(nvpl.eq.2)then
                do ns=1,nspmx
                  hbv=hbv+float(hrbvimg(ns,narea))/10.
                end do
                ldat2(nc)=nint(hbv)
              end if
            
            end if

c save min and max of each variable
            ld=ldat2(nc)
            vsmx2(nsp,nvpl)=max0(vsmx2(nsp,nvpl),ld)
            vsmn2(nsp,nvpl)=min0(vsmn2(nsp,nvpl),ld)

c         end column loop
2         continue

c write out the row  - nimgsv is current total number of months saved
c                      (including this one)
          if(imgweek.ne.1)then
            nimgprior=nimgsv-1
          else
            nimgprior=(nimgsv-1)*4 + (ntim-1)
          end if
          nrto=nlrow-nfrow+1
          nvarsv=nvarpl*(nspmx+1)
          nrec= (nrto*nvarsv*nimgprior) + (nvar-1)*nrto +
     -         (nr-nfrow+1)
          write(62,rec=nrec)(ldat2(nc),nc=nfcol,nlcol)

c       end row loop
1       continue

c     end variable loop
5     continue
4     continue

      close(20)

      return
      end


      subroutine imagesv3(nr,nfvar,nlvar,ntim)
c output herbivore habitat factors
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'grdvar6.inc'
      include 'imgmx.inc'

      nvarsv=nv_not_con3+nspcon+nspcon

      do nvar=nfvar,nlvar

        do nc=nfcol,nlcol
c save min and max of each variable
          if(ldat3(nvar,nc).ne.-999)then
            ld=ldat3(nvar,nc)
            vsmx3(nvar)=max0(vsmx3(nvar),ld)
            vsmn3(nvar)=min0(vsmn3(nvar),ld)
          end if
        end do 

c write out the row  - nimgsv is current total number of months saved
c                      (including this one)
        if(imgweek.ne.1)then
          nimgprior=nimgsv-1
        else
          nimgprior=(nimgsv-1)*4 + (ntim-1)
        end if
        nrto=nlrow-nfrow+1
        nrec= (nrto*nvarsv*nimgprior) + (nvar-1)*nrto +
     -         (nr-nfrow+1)
        write(63,rec=nrec)(ldat3(nvar,nc),nc=nfcol,nlcol)

      end do  

      return
      end
      
      
      subroutine imagesv4(ntim)
c output fire maps monthly
      include 'arraysiz.inc'
      include 'grdvar2.inc'
      include 'grdvar6.inc'
      include 'runcon.inc'
      include 'imgmx.inc'
      include 'flameht.inc'
      data nvarsv/1/


      do nvar=1,nvarsv

        narea=0
        do 1 nr=nfrow,nlrow
          do 2 nc=nfcol,nlcol
            narea=narea+1
            ldat1(nc)=0

c a masked cell - write missing value code and finish
            if(nstp(1,narea).eq.0)then
              ldat1(nc)=-999
              go to 2
            end if
       
            ldat1(nc)=flamehtcell(narea)

            if(ldat1(nc).ne.-999)then
              ld=ldat1(nc)
              vsmx4(nvar)=max0(vsmx4(nvar),ld)
              vsmn4(nvar)=min0(vsmn4(nvar),ld)
            end if


c         end col loop
2         continue
   

c write out the row  - nimgsv is current total number of months saved
c                      (including this one)
          if(imgweek.ne.1)then
            nimgprior=nimgsv-1
          else
            nimgprior=(nimgsv-1)*4 + (ntim-1)
          end if
          nrto=nlrow-nfrow+1
          nrec= (nrto*nvarsv*nimgprior) + (nvar-1)*nrto +
     -         (nr-nfrow+1)
          write(65,rec=nrec)(ldat1(nc),nc=nfcol,nlcol)

c       end row loop
1       continue

       end do

c reset the firemap to 0
       flamehtcell=0

       return
       end


      subroutine imagesv6(ntim)
c F3 inc-2d: output per-cell fireline-intensity map (image6.img) monthly.
c Mirror of imagesv4 (same record layout, unit 96), writing flicell (kW/m).
      include 'arraysiz.inc'
      include 'grdvar2.inc'
      include 'grdvar6.inc'
      include 'runcon.inc'
      include 'imgmx.inc'
      include 'flameht.inc'
      data nvarsv/1/


      do nvar=1,nvarsv

        narea=0
        do 1 nr=nfrow,nlrow
          do 2 nc=nfcol,nlcol
            narea=narea+1
            ldat1(nc)=0

c a masked cell - write missing value code and finish
            if(nstp(1,narea).eq.0)then
              ldat1(nc)=-999
              go to 2
            end if

            ldat1(nc)=flicell(narea)

            if(ldat1(nc).ne.-999)then
              ld=ldat1(nc)
              vsmx6(nvar)=max0(vsmx6(nvar),ld)
              vsmn6(nvar)=min0(vsmn6(nvar),ld)
            end if


c         end col loop
2         continue


          if(imgweek.ne.1)then
            nimgprior=nimgsv-1
          else
            nimgprior=(nimgsv-1)*4 + (ntim-1)
          end if
          nrto=nlrow-nfrow+1
          nrec= (nrto*nvarsv*nimgprior) + (nvar-1)*nrto +
     -         (nr-nfrow+1)
          write(96,rec=nrec)(ldat1(nc),nc=nfcol,nlcol)

c       end row loop
1       continue

       end do

c reset the intensity map to 0
       flicell=0

       return
       end


      subroutine imagesv5(narea,ntim,nfvar,nlvar,i1,i2,i3,i4)
c output plant growth factors for the diagnostic species/facet
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'grdvar4.inc'
      include 'grdvar6.inc'
      include 'imgmx.inc'
      integer ix(4)
      integer*2 idata2

      data nvarsv/4/



      ix(1)=i1
      ix(2)=i2
      ix(3)=i3
      ix(4)=i4

      do nvar=nfvar,nlvar

c save min and max of each variable
        if(i1.ne.-999)then
          vsmx5(nvar)=max0(vsmx5(nvar),ix(nvar))
          vsmn5(nvar)=min0(vsmn5(nvar),ix(nvar))
        end if
 
c write out the row  - nimgsv is current total number of months saved
c                      (including this one)
        if(imgweek.ne.1)then
          nimgprior=nimgsv-1
        else
          nimgprior=(nimgsv-1)*4 + (ntim-1)
        end if

        nc=nccel(narea)
        nr=nrcel(narea)

        nrto=nlrow-nfrow+1
        ncto=nlcol-nfcol+1
        nrec1= (nrto*ncto*nvarsv*nimgprior) + (nvar-1)*nrto*ncto 
     -       +  (nr-nfrow)*ncto

        nrec=nrec1 + (nc-nfcol+1)
        idata2=ix(nvar)
        write(94,rec=nrec)idata2

      end do  

      return
      end
        
