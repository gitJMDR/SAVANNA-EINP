      subroutine wbinit
c initialize biomass/m2 of trees
      include 'arraysiz.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'species.inc'
      include 'runcon.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'grdvar1.inc'
      include 'grdvar6.inc'
      include 'plprm.inc'
      include 'sppmix.inc'
      include 'wdprm.inc'
      include 'pathname.inc'
c      integer ierr(nsppx)

c      ierr=0
      do 1 narea=1,nareat
        if(nstp(1,narea).eq.0)go to 1
        do 2 nsub=1,nsubar
          if(subcvr(nsub,narea).gt.0.)then

          do 3 nfac=2,nfacet
            nf=nfpnt(nfac,nsub,narea)

      
c loop over species
            do 4 nsp=1,nspmx
              nspt=nspec(nsp,nf)
              if(nspt.ne.0)then
                if(nwdysp(nspt).ne.0)then
c stem and root mass on subarea calculated allometrically
                  wdsubar=0.
                  rtsubar=0.
                  do n=1,6
                    tn=tnum(nsp,n,nf)
c sum up g/m2 subarea = g/tree * tree/km2 * km2/m2
                    wdsubar=wdsubar+sbsize(n,nspt) * tn /1.e6
                    rtsubar=rtsubar+rbsize(n,nspt) * tn /1.e6
                  end do  

c calculate temporary allometry parameters (eg. leaf/wood ratio)
c this routine must always be called from within the facet/subarea loop
                  call wdalloc(nspt,nsp,nf,nfac,nsub)
c get g/m2 subarea
                  wood(nsp,nf)=wdsubar*pfinewd(nspt)
                  woodcrs(nsp,nf)=wdsubar*(1.-pfinewd(nspt))
                  root(nsp,nf)=rtsubar*pfinert(nspt)
                  rootcrs(nsp,nf)=rtsubar*(1.-pfinert(nspt))

c the non-leaf part of plant N - active N plus coarse N, set between mean and max
                  actvnb=actvnbmx(nspt)                  
                  actvb=+wood(nsp,nf)+ root(nsp,nf)+ rsrvs(nsp,nf)

                  plantn(nsp,nf)=
     -               cwrnc(nspt)*(rootcrs(nsp,nf)+woodcrs(nsp,nf))+
     -               actvnb*actvb



c if evergreen, init leaves to allometric ratio, init to mean N,
                  if(ievrgrn(nspt).eq.1)then
                    gbiom(nsp,nf)=(wood(nsp,nf)+woodcrs(nsp,nf))
     -               *rlfstm(nspt)
                    do m=1,nlfage
                      ageleaf(nsp,m,nf)=gbiom(nsp,nf)/float(nlfage)
                    end do
c add in active n:b since it active defined as fine root+ fine stem + leaf
                    plantn(nsp,nf)=plantn(nsp,nf)+gbiom(nsp,nf)*actvnb

c if deciduous, init leaves to prgbinit fraction of max
                  else
                    gbiom(nsp,nf)=prgbinit(nspt)*
     -               (wood(nsp,nf)+woodcrs(nsp,nf))*rlfstm(nspt)
                    plantn(nsp,nf)=plantn(nsp,nf)+gbiom(nsp,nf)*actvnb
                    do m=1,nlfage
                      ageleaf(nsp,m,nf)=gbiom(nsp,nf)/float(nlfage)
                    end do
                  end if
                  cagw(nsp,nf)=0
c init dedb to max leaves if decid., half to transfer to litter in initlit
                  if(ievrgrn(nspt).eq.0)then
                    dedb(nsp,nf)=(wood(nsp,nf)+woodcrs(nsp,nf))
     -               *rlfstm(nspt)
                    dedn(nsp,nf)=dedb(nsp,nf)*dlnb(nspt)
                  else 
                    dedb(nsp,nf)=1.e-6
                    dedn(nsp,nf)=1.e-6
                  end if
c init reserves at max
c labile reserves are assumed to be located in leaves, fine roots and branches
                  storbio=root(nsp,nf)+wood(nsp,nf)+gbiom(nsp,nf)
                  rsrvs(nsp,nf)=rsrv_shtrt(2,2,nspt)*storbio
c possible sapwood?
c    -             +(rootcrs(nsp,nf)+woodcrs(nsp,nf))*prsapwd(nspt)*.001

c seed bank - assume one year seed crop
                  seedbank(nsp,nf)=(wood(nsp,nf)+woodcrs(nsp,nf))
     -               *rrpstm(nspt)
c MBC2026 D-90 (notes/54 B7): LHS was seedbank -- the woody seed biomass was
c overwritten by an N amount and seedbankn was never set. Twin Hbinit.f:183-5
c does the identical two-step and assigns the N product to seedbankn.
                  seedbankn(nsp,nf)=seedbank(nsp,nf)*seednb(nspt)
                  fruit(nsp,nf)=0.
                  fruitn(nsp,nf)=0.
c seedfall mode
                  iseedfall(nsp,nf)=0
                end if
              end if
4           continue
3         continue

        end if
2       continue

1     continue
       


      return
      end


c     real rdens(nsppx)

c test if g fine root/m2 facet is > rtbiodens (specified fine root g/m2 facet)
c g/facet = g/m2subarea * m2 subarea/m2 facet = root/wdcvr
c                 if(rtbiodens(1,nspt).gt.0.)then
c                  if(nfac.eq.2)then
c                    if(nwdysp(nspt).eq.2)cvr=wdcvr(nsub,narea)
c                    if(nwdysp(nspt).eq.1)cvr=shcvru(nsub,narea)
c                  end if
c                  if(nfac.eq.3)cvr=shcvr(nsub,narea)
c                  x=root(nsp,nf)/cvr
c                  if(int(x).gt.int(rtbiodens(nspt)))then
c                   ierr(nsp)=ierr(nsp)+1
c                   rdens(nsp)=rdens(nsp)+x
c                  end if  
c                 end if    

c write message about root density if needed
c     if(sum(ierr).gt.0)then
c       open(9,file=adjustl(outpath//'wdybio.out'),
c    -  status='old',position='append')
c       write(9,*)'Note - '
c       write(9,*)'Calculated g root/m2facet exceeds specified'
c    -   //' rtbiodens in - '
c       do nsp=1,nspmx
c         if(ierr(nsp).gt.0)then
c           write(9,101)nsp,ierr(nsp),rdens(nsp)/float(ierr(nsp)),
c    -        rtbiodens(n,nsp)
c01         format('Species-',i2,' cells-',i3,
c    -      ' rtbiodens for nonoverlap-',f9.3,
c    -      ' rtbiodens ',f8.3)
c         end if  
c       end do 
c       write(9,*)'Meaning the root zones of plants will effectively '
c    -   //'overlap at the specified rtbiodens. '
c       close(9)
c     end if

