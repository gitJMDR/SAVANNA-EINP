      subroutine vegmgmt(narea,nsub,nfac,nf,itrt,ppt)


c irrigate, fertilize and cut vegetation

      include 'arraysiz.inc'
c MBC2026 A-13 (notes/153): carbon ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'runcon.inc'
      include 'sppmix.inc'
      include 'csom.inc'
      include 'templit.inc'
      include 'watrfl.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'state.inc'
      include 'slprm.inc'
      include 'species.inc'
      include 'effnpp.inc'
      include 'plprm.inc'
      include 'pathname.inc'
      include 'vegmgmt.inc'


      if(itrt.eq.1)then
c irrigate
c call monthly from within an area loop
c note not treating precip on subareas correctly - fix later, maybe by dimensioning ppt(nsub,narea)
         nsub=1
         if(imgmap.eq.1)nveg=vegtype(nsub,narea)
         if(imgmap.eq.2)nveg=vegmg(narea)
         if(nveg.gt.0)then
         if(irrigate(nveg).eq.1)then
           ppt=ppt+waterrate(nveg,month)
         end if
         end if
      end if

      if(itrt.eq.2)then
c fertilize
c fertrate is gN added per month , at the beginning of the month
c call monthly, from within an area loop         
        do nsubz=1,nsubar
c MBC2026 S49: was imgmt (0/1 veg-management flag; ivegmgmt since A-17, notes/159 M-355), never 2 -> vegmg never selected;
c the map selector is imgmap (1/2), as the irrigate sibling :28-29 uses. Latent:
c vegmgmt inactive in the deck (no veg-mgmt schedule). notes/55.
          if(imgmap.eq.1)nveg=vegtype(nsubz,narea)
          if(imgmap.eq.2)nveg=vegmg(narea)

          if(nveg.gt.0)then
          if(ifertilize(nveg).eq.1)then

            do nfacz=1,nfacet
              nf=nfpnt(nfacz,nsubz,narea)
              cvr=cvrfac(nfacz,nsubz,narea)
              sminerl(1,1,nf)=sminerl(1,1,nf) + fertrate(nveg,month)*cvr
              if(lgc_onn.ne.0)
     -          call lgcb(lgc_nfert,fertrate(nveg,month)*cvr,nf)
            end do

          end if
          end if
        end do
      end if

      if(itrt.eq.3)then
c cut and remove cuttings (herbaceous only)
c to a specified g/m2 total, fractionated in prop to standing crop
c this part to be called weekly, from within the facet loop
c plfnb(nsp) is transitory and only good within that loop
c MBC2026 S49: imgmt (veg-mgmt flag; ivegmgmt since A-17, notes/159 M-355) -> imgmap (map selector), as for fertilize. notes/55.
        if(imgmap.eq.1)nveg=vegtype(nsub,narea)
        if(imgmap.eq.2)nveg=vegmg(narea)

        if(nveg.gt.0)then
        if(icut(nveg).eq.1)then

          totb=0
          do nsp=1,nspmx
            nspt=nspec(nsp,nf)
            if(nspt.gt.0)then
              if(nwdysp(nspt).eq.0)then
                totb=totb+gbiom(nsp,nf)+wood(nsp,nf)+dedb(nsp,nf)
              end if
            end if
          end do
          cut=totb-residbio(nveg,month)
          cut=amax1(0.,cut)
          if(cut.gt.0.)then
            do nsp=1,nspmx
              nspt=nspec(nsp,nf)
              if(nspt.gt.0)then
                if(nwdysp(nspt).eq.0)then
                  cutg=cut*gbiom(nsp,nf)/totb
                  cutg=amin1(cutg,gbiom(nsp,nf))
                  cutw=cut*wood(nsp,nf)/totb
                  cutw=amin1(cutw,wood(nsp,nf))
                  cutd=cut*dedb(nsp,nf)/totb
                  cutd=amin1(cutd,dedb(nsp,nf))
                  cutln=cutg*plfnb(nsp)
                  cutdn=cutd*dlnb(nspt)
                  cutwn=cutw*dwnb(nspt)
                  gbiom(nsp,nf)=gbiom(nsp,nf)-cutg
                  dedb(nsp,nf)=dedb(nsp,nf)-cutd
                  wood(nsp,nf)=wood(nsp,nf)-cutw
                  if(lgc_onc.ne.0)call lgcb(lgc_cutlf,cutg,nf)
                  if(lgc_onc.ne.0)call lgcb(lgc_cutsd,cutd,nf)
                  if(lgc_onc.ne.0)call lgcb(lgc_cutst,cutw,nf)
                  plantn(nsp,nf)=plantn(nsp,nf)-(cutln+cutwn)
                  dedn(nsp,nf)=dedn(nsp,nf)-cutdn
                  if(lgc_onn.ne.0)call lgcb(lgc_ncutp,cutln+cutwn,nf)
                  if(lgc_onn.ne.0)call lgcb(lgc_ncutd,cutdn,nf)


                end if
              end if
            end do
          end if

        end if
        end if

      end if

      return
      end
