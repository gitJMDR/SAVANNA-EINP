      subroutine laipatch(narea)
c determine leaf and stem area indices for all plants 
c on all patches in a cell, and total lai for each patch
      include 'arraysiz.inc'
      include 'state.inc'
      include 'plprm.inc'
      include 'wdprm.inc'
      include 'grdvar3.inc'
      include 'runcon.inc'
      include 'species.inc'
      include 'laindx.inc'
c
      tsublai=0.
      patchlai=.001
      wdylais=0
      wdylaip=0
      wdylaimx=0

      do nsub=1,nsubar
       if(subcvr(nsub,narea).gt.0.)then
         do nfac=1,nfacet
           nf=nfpnt(nfac,nsub,narea)
           do nsp=1,nspmx
             nspt=nspec(nsp,nf)
c these LAI's are SUBAREA-SCALE because gbiom, dedb, wood are g/m2 subarea
             if(nspt.ne.0)then
               grnlai(nsp,nsub,nfac)=gbiom(nsp,nf)/splwt(nspt)
               if(nwdysp(nspt).ge.1)then
                 dedlai(nsp,nsub,nfac)=dedb(nsp,nf)/splwt(nspt)
                 stmlai(nsp,nsub,nfac)=wood(nsp,nf)/
     -             spwbrwt(nspt,nfac,nsub)
                 wlaim=rlfstm(nspt)*(wood(nsp,nf)+woodcrs(nsp,nf))
     -            /splwt(nspt)
                 wdylaimx(nsub,nfac)=wdylaimx(nsub,nfac)+wlaim
               else
                 prl=amax1(prlf(2,2,nspt),1.e-6)
                 dedlai(nsp,nsub,nfac)=dedb(nsp,nf)/
     -            (prl*splwt(nspt)+(1.-prl)*spwwt(nspt))
                 stmlai(nsp,nsub,nfac)=wood(nsp,nf)/spwwt(nspt) 
               end if
               totlai(nsp,nsub,nfac)=grnlai(nsp,nsub,nfac)+
     -          stmlai(nsp,nsub,nfac)+dedlai(nsp,nsub,nfac) + 1.e-6
             else
               totlai(nsp,nsub,nfac)=0
               grnlai(nsp,nsub,nfac)=0
               stmlai(nsp,nsub,nfac)=0
               dedlai(nsp,nsub,nfac)=0
             end if
             patchlai(nsub,nfac)=patchlai(nsub,nfac)+
     -         totlai(nsp,nsub,nfac)
           end do
         end do


         do nfac=1,nfacet
           nf=nfpnt(nfac,nsub,narea)

c subarea-scale woody lai
           do nsp=1,nspmx
           nspt=nspec(nsp,nf)
           if(nspt.gt.0)then 
             tsublai(nsp,nsub)=tsublai(nsp,nsub)+totlai(nsp,nsub,nfac)
             if(nwdysp(nspt).gt.0)then
               wdylais(nsub)=wdylais(nsub)+totlai(nsp,nsub,nfac)
c MBC
c only include trees in the tree facet LAI
             end if
             if(nwdysp(nspt).eq.2)then
               wdylaip(nsub,nfac)=wdylaip(nsub,nfac)+
     -          totlai(nsp,nsub,nfac)
             end if
           end if
           end do

c convert to PATCH (facet) SCALE LAI's
c patch is the area covered by root zone - not canopy
c this has to be, esp. for grnlai, because transp. and (thus Ps) per m2 ground
c depends on grnlai per m2 ground, not per m2 canopy area
           if(nfac.eq.1)cvr=1.-wdcvr(nsub,narea)-shcvr(nsub,narea)
           if(nfac.eq.2)cvr=wdcvr(nsub,narea)
           if(nfac.eq.3)cvr=shcvr(nsub,narea)
           patchlai(nsub,nfac)=patchlai(nsub,nfac)/cvr
           wdylaip(nsub,nfac)=wdylaip(nsub,nfac)/cvr
           do nsp=1,nspmx
           if(nspec(nsp,nf).gt.0)then
             totlai(nsp,nsub,nfac)=totlai(nsp,nsub,nfac)/cvr
             grnlai(nsp,nsub,nfac)=grnlai(nsp,nsub,nfac)/cvr
             stmlai(nsp,nsub,nfac)=stmlai(nsp,nsub,nfac)/cvr
             dedlai(nsp,nsub,nfac)=dedlai(nsp,nsub,nfac)/cvr
c if a woody plant, use the overlap
           end if
           end do

         end do


       end if 
      end do
c
      return
      end
