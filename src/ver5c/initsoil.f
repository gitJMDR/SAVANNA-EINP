      subroutine initsoiln
c initialize soil carbon and nitrogen
      include 'arraysiz.inc'
      include 'sparfx.inc'
      include 'runcon.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'grdvar6.inc'
      include 'state.inc'
      include 'wdprm.inc'
      include 'plprm.inc'
      include 'species.inc'
      include 'effnpp.inc'
      include 'csom.inc'
      include 'slprm.inc'
      include 'statew.inc'
      include 'pathname.inc'
      include 'sppmix.inc'
      include 'filenam.inc'
      real surflit(nvegx),bglit(nvegx)
      real surflitcn(nvegx),soillitcn(nvegx)

      real soilc(nsoilfertx),soiln(nsoilfertx)
      real carbl(3,nsoilfertx),nitl(3,nsoilfertx)
      real bdl(3,nsoilfertx),xdep(3)

      if(isoilfertmap.eq.0)then
        write(*,*)'isoilfertmap on mapprm.prm must be 1 or 2'
        stop 1
      end if
 
      if(iomsg.eq.1)write(*,*)'Opening soilfert.dat'
      open(2,file=adjustl(parmpath//'soilfert.dat'))
      read(2,*)nferttype
      if(nferttype.gt.nsoilfertx)then
         write(*,*)
     -    'nferttypes on soilfert.dat too large '
         stop 1
      end if

      if(isoilfertmap.le.1)then
         if(nferttype.ne.nvegtype)then
           write(*,*)'isoilfertmap=1 on mapprm.prm'
     -       //' so nferttype on soilfert.dat must = nvegtype'
           stop 1
         end if
      end if

      read(2,*)fracsom1,fracsom2,fracsom3
      read(2,*)fracmin

      tfr=fracsom1+fracsom2+fracsom3
      if(tfr.lt..99.or.tfr.gt.1.01)then
        write(*,*)'fracsom 1,2,3 sum ne. 1.0 in soilfert.dat'
        write(*,*)tfr
        stop 1
      end if

c  C and N by 3 soil layers (0-20,20-100,>100cm)
      do nv=1,nferttype
        read(2,*)nvv,(carbl(l,nvv),l=1,3),(nitl(l,nvv),l=1,3),
     -   (bdl(l,nvv),l=1,3), rces3(1,nvv),rces2(1,nvv),
     -   rces1(1,nvv)

        do l=1,3
          if(carbl(l,nvv).lt.0.or.nitl(l,nvv).lt.0.
     -    or.bdl(l,nvv).lt.0.)then
            write(*,*)'no missing C,N or BD value allowed on'
     -      //' soilfert.dat '
            stop 1
          end if
        end do
      end do

      close(2)

c litter C and N, structural litter C/N ratios, by veg type
      if(iomsg.eq.1)write(*,*)'Opening litter.dat'
      open(2,file=adjustl(parmpath//'litter.dat'))
      read(2,*)nlit
      if(nlit.ne.nvegtype)then
c MBC2026 A-16 (notes/158, S88-5): a real stop, like the checks above (was a
c message naming an old file name, then the run went on)
        write(*,'(a,i0,a,i0,a)')' ERROR: litter.dat: ',nlit,
     -    ' vegetation types on its first line, but nvegtype = ',
     -    nvegtype,'.'
        write(*,*)' litter.dat needs one line per vegetation type.'
        stop 1
      end if

      do nv=1,nlit
        read(2,*)nvv,surflit(nvv),bglit(nvv),
     -   surflitcn(nvv), soillitcn(nvv),rcestr(1,nvv)
      end do

      close(2)

c if using a soil fertility class map instead of the veg map
      if(iomsg.eq.1)
     - write(*,*)'Opening soifert map',parmpath//soilfertmap
      if(isoilfertmap.eq.2)then
        call mapread(soilfertmap)
      end if


      ierr=0
      do 1 narea=1,nareat

c NOTE - this is only set up to handle one subarea now, will have to modify
c to handle more
        nsub=1

        if(nstp(nsub,narea).ne.0)then

          nveg=vegtype(nsub,narea)

          do 2 nsub=1,nsubar
            if(subcvr(nsub,narea).gt.0.)then

              if(isoilfertmap.eq.0)then
                nfert=nveg
              elseif(isoilfertmap.eq.1)then
                nfert=nveg
              elseif(isoilfertmap.eq.2)then
                nfert=rarray(narea)

c due to possible minor errors in contraction of maps to coarser resolution,
c mask out cells with soil fert missing
                if(nfert.eq.0)then
                  nstp(1,narea)=0
                  ierr=ierr+1
                end if
              end if

              if(nstp(1,narea).eq.0)go to 2

              do 3 nfac=1,nfacet
                nf=nfpnt(nfac,nsub,narea)
                cvr=cvrfac(nfac,nsub,narea)

c plantn which is already in units of g/m2 subarea
                trtlg=0.
                trt=0
                tlflg=0
                tlf=0
                do nsp=1,nspmx
                  nspt=nspec(nsp,nf)
                  if(nspt.gt.0)then
                    if(nwdysp(nspt).eq.0)then
                      glf=shootrt(nspt)*root(nsp,nf)
                      glfn=glf*(leafn_age(2,1,nspt)+leafn_age(2,2,nspt))
     -                    /2.
                    else
                      if(ievrgrn(nspt).eq.0)then
                        glf=(wood(nsp,nf)+woodcrs(nsp,nf))*
     -                   rlfstm(nspt)
                        glfn=glf*(leafn_age(2,1,nspt)+
     -                   leafn_age(2,2,nspt))/2.
                      else
c use fine roots if evergreen - leaf N is not a good basis
                         glfn=glfn+root(nsp,nf)*drnb(nspt)/2.
                         glf=(wood(nsp,nf)+woodcrs(nsp,nf))*
     -                   rlfstm(nspt)/10.
                      end if

                    end if
                    trtlg=trtlg+frtlig(nspt)*root(nsp,nf)
                    tlflg=tlflg+fltlig(nspt)*glf
                    tlf=tlf+glf
                    trt=trt+root(nsp,nf)
                  end if
                end do
                trtlg=trtlg/(trt+1.e-6) + 1.e-6
                tlflg=tlflg/(tlf+1.e-6) + 1.e-6

c split litter into structural and metabolic

c belowground litter
c use data, or if missing, estimate based on assumption dead root = live root
c the .4 converts biomass to C
                if(bglit(nveg).gt.0.)then
                  bglitc=bglit(nveg)*.4*cvr
                else
                  bglitc=trt*.4
                end if
                bglitn=bglitc/soillitcn(nveg)
                call partlitr(2,nf,nfert,bglitc,bglitn,trtlg,0)



c surface litter - only if specified, otherwise 0,
c note no active som - has to equilibrate (spin up)
              
                if(surflit(nveg).gt.0.)then
                  dthc=surflit(nveg)*.4*cvr
                  dthn=dthc/surflitcn(nveg)
                  call partlitr(1,nf,nfert,dthc,dthn,tlflg,2)

                else
                  sstrcis(1,nf)=0
                  smetcis(1,nf)=0
                  sstruce(1,1,nf)=0
                  smetabe(1,1,nf)=0
                end if

c initialize coarse dead wood and root to zero
                do l=1,2
                  scrswdc(l,nf)=0.
                  scrswde(l,1,nf)=0.
                end do

c compute total soil C and N  
c xdep is in cm, hdep and sdepth are in mm     
                xdep(1)=20.
c MBC2026 S50 (D-105): was xdep(2)=100. -- but 100 cm is layer 2's BOTTOM DEPTH,
c and xdep is used as a THICKNESS in the soilc/soiln integration below
c (carbl*bdl*xdep). Layer 2 spans dep1..hdep = 20..100 cm, so its thickness is 80;
c using 100 over-counted layer 2's C and N by 1.25x and double-counted the top
c 20 cm. The routine already uses the thickness convention elsewhere: xdep(3) is
c a difference, and the sdepth<1000 fallback below sets xdep(2)=sdepth/10-xdep(1).
c Derived from hdep (not hard-coded 80) so it follows the deck. LATENT for warm
c starts -- Mainprog.f:401 staterd overrides these pools -- but LIVE for cold
c init, so it affects the spun-up state lineage. notes/57.
                xdep(2)=hdep(nstp(nsub,narea))/10.-xdep(1)
                xdep(3)=sdepth(nstp(nsub,narea))/10.-100.
                if(hdep(nstp(nsub,narea)).lt.200.)then
                  xdep(1)=hdep(nstp(nsub,narea))/10.
                  xdep(2)=0
                  xdep(3)=0
                end if
                if(sdepth(nstp(nsub,narea)).lt.1000.)then
                  xdep(2)=sdepth(nstp(nsub,narea))/10.-xdep(1)
                  xdep(3)=0
                end if

c only use data for layers 1 and 2 - the "soil" layer of decomp                   
c the plant C and N from all roots will still all go into the soil decomp layer, not vaporizing
                soilc(nfert)=0
                soiln(nfert)=0
                do l=1,2
                  soilc(nfert)=soilc(nfert)+(carbl(l,nfert)/100.)*
     -            bdl(l,nfert)*xdep(l)*10000.
                  soiln(nfert)=soiln(nfert)+(nitl(l,nfert)/100.)*
     -            bdl(l,nfert)*xdep(l)*10000.
                end do



c estimate fraction of soil C that is active, intermediate and slow
c convert to g/m2subarea using cvr
c total carbon and nitrogen are read in as g/m2 facet

                som1cvx=soilc(nfert)*fracsom1
                som2cvx=soilc(nfert)*fracsom2
                som3cvx=soilc(nfert)*fracsom3
                ssom1ci(2,nf)=som1cvx*cvr
                ssom2ci(nf)=som2cvx*cvr
                ssom3ci(nf)=som3cvx*cvr


c soil N - estimate what a value would be based on the rces values
c use that to fractionate
                som1nvx=som1cvx/rces1(1,nfert)
                som2nvx=som2cvx/rces2(1,nfert)
                som3nvx=som3cvx/rces3(1,nfert)
                somnt=som1nvx+som2nvx+som3nvx

                ssom1e(2,1,nf)=(som1nvx/somnt)*soiln(nfert)*cvr
                ssom2e(1,nf)=(som2nvx/somnt)*soiln(nfert)*cvr
                ssom3e(1,nf)=(som3nvx/somnt)*soiln(nfert)*cvr


c mineral N and P - layer 1- surface, layer 2- soil water layers 1+2, layer 3- soil water layer 3

c mineral N
                sminerl(1,1,nf)=0.
                sminerl(2,1,nf)=soiln(nfert)*fracmin*cvr


c mineral P - used for biotic N fixation, just turn off for now
c read in as ppm, convert to g/m2     
c                soilp(nfert)=0   
c                do l=1,1
c                  soilp(nfert)=soilp(nfert)+(phosph_ppm(l,nfert)/1.e6)*
c     -              bdl(l,nfert)*xdep(l)*10000.
c                end do
c                sminerl(2,2,nf)=soilp(nfert)



c surface microbe C and N - set to 0
                ssom1e(1,1,nf)=0
                ssom1ci(1,nf)=0
               
  
3             continue

            end if
2         continue


        end if
1     continue

      if(ierr.ge.1)then
        write(*,*)'Soil fert. type for a cell =0 while soil mask >0'
        write(*,*)'Setting soil mask to 0 for those cells'
        write(*,*)ierr,'cells affected'
      end if

      return
      end

