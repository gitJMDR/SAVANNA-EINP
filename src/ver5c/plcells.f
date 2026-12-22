      subroutine plcells(nareat,nsubar,nfacet,nspmx,nptyp)
      include 'arraysiz.inc'
      include 'species.inc'
      include 'grdvar1.inc'
      include 'grdvar3.inc'
      include 'plcellx.inc'
      include 'plprm.inc'
      include 'grdvar6.inc'
      include 'blockout.inc'
      integer iflagspp(nsptx),iflagbin(nsppx),iflagfg(3)

c sum up the number of cells where each plant species, bin, and funct. group occurs

      plcellbin=0
      plcellspp=0
      plcellfg=0
      if(iblockout.eq.1)plcellspp_blk=0

      do narea=1,nareat

        if(maskout(narea).gt.0.and.maskrun(narea).gt.0.)then

c flag cells where species occurs (need to do because of facets,subareas within cells)
          iflagspp=0
          iflagbin=0
          iflagfg=0
          do nsub=1,nsubar
            do nfac=1,nfacet
              nf=nfpnt(nfac,nsub,narea)
              do nsp=1,nspmx
                nspt=nspec(nsp,nf)
                if(nspt.gt.0)then
                  iflagspp(nspt)=1

                  iflagbin(nsp)=1
                  nfg=nwdysp(nspt)+1
                  iflagfg(nfg)=1
                end if
              end do
            end do
          end do

c sum up flagged cells
          do nspt=1,nptyp
            if(iflagspp(nspt).eq.1)then
              plcellspp(nspt)=plcellspp(nspt)+1
            end if
          end do

c per-block (area-of-interest) species cell counts, same loop/timing as the
c whole-park plcellspp above so block normalization matches (only if enabled)
          if(iblockout.eq.1)then
            do iz=1,nblk
              if(inblock(narea,iz).eq.1)then
                do nspt=1,nptyp
                  if(iflagspp(nspt).eq.1)plcellspp_blk(nspt,iz)=
     -             plcellspp_blk(nspt,iz)+1
                end do
              end if
            end do
          end if
          do nsp=1,nspmx
            if(iflagbin(nsp).eq.1)then
              plcellbin(nsp)=plcellbin(nsp)+1
            end if
          end do
          do nfg=1,3
            if(iflagfg(nfg).eq.1)then
              plcellfg(nfg)=plcellfg(nfg)+1
            end if
          end do

        end if
      end do

      return
      end
