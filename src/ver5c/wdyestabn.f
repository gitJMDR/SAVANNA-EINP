      subroutine wdyestabn(estab,tresprt,nf,nfac,nsub)
      include 'arraysiz.inc'
c MBC2026 A-14 (notes/154): ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'wdprm.inc'
      include 'grdvar1.inc'
      include 'grdvar3.inc'
      include 'runcon.inc'
      include 'species.inc'
      include 'csom.inc'
      include 'plprm.inc'


      real estab(nsppx),tresprt(nsppx),demn(nsppx)
 

c calculate total N demand by woody plant establishment 
c and get what can from mineral N - note combusted N was transferred to mineral N above
c also note have not changed facet cover yet so get from this facet

c total N demand
      tdemn=1.e-6
      demn=0
      do nsp=1,nspmx
        nspt=nspec(nsp,nf)
        if(nspt.ne.0)then
          if(nwdysp(nspt).gt.0)then

c calculate N content of a seedling and resprout
            if(estab(nsp).gt.0.)then
              plnrb=rbsizesdlg(nspt)*pfrtrta(1,nspt)*actvnbmx(nspt)
     -         +(rbsizesdlg(nspt)*(1.-pfrtrta(1,nspt)))* cwrnc(nspt)
              plnsb=sbsizesdlg(nspt)*pfbrbra(1,nspt)*actvnbmx(nspt)
     -         +ratiolfstm(1,nspt)*sbsizesdlg(nspt)*actvnbmx(nspt)
     -         +(sbsizesdlg(nspt)*(1.-pfbrbra(1,nspt))) * cwrnc(nspt)
c total N demand - same fraction sz1frac of size of size class 1 size
              dem=estab(nsp)*(plnsb+plnrb)*1.e-6
              demn(nsp)=demn(nsp)+dem
              tdemn=tdemn+dem
            end if

c MBC2026 C-2 (notes/207, finding M-154, the owner's direction J04): resprouts are
c built from the clone's own nitrogen, which plantn already holds, so newplants
c credits plantn nothing for them and they add nothing to the soil N demand
c (demn, tdemn and wdyn are the seedlings'; pr, set from them, still scales all
c establishment below as before). The 2026 form that charged soil mineral N
c through pr removed aspen under repeated fire (notes/39 section P2c) and must not
c return. Whether the number or size of resprouts should also be limited by the
c clone's nitrogen is the owner's open choice.


          end if
        end if
      end do

c total N supply
      tsup=1.e-6
      do l=1,3
        tsup=tsup+sminerl(l,1,nf)
      end do

c if supply<demand, cut all establishment proportionally
      pr=tsup/tdemn
      pr=amin1(1.,pr)
      pr=amax1(0.,pr)

      wdyn=0
c add biomass for the new plants
      do nsp=1,nspmx
        nspt=nspec(nsp,nf)
        if(nspt.ne.0)then
          if(nwdysp(nspt).gt.0)then
c one could either cut down on the number of plants, or the size of the new plants or both
            if(estab(nsp).gt.0.)then
c cut number
              estab(nsp)=estab(nsp)*pr
c cut size
c              plsize1=sizemn(nspt)*pr
c if size cut puts it below the min, cut number
c              if(plsize1.lt.sizemn(nspt))then
c                estab(nsp)=estab(nsp)*plsize1/sizemn(nspt)
c                plsize1=sizemn(nspt)
c              end if
              call newplants(0,estab(nsp),nsp,nspt,nf)
              tnum(nsp,1,nf)=tnum(nsp,1,nf)+estab(nsp)

            end if

            if(tresprt(nsp).gt.0.)then
c cut number
             tresprt(nsp)=tresprt(nsp)*pr
c cut size
c              plsize1=sizemn(nspt)*pr
c if size cut puts it below the min, cut number
c              if(plsize1.lt.sizemn(nspt))then
c                tresprt(nsp)=tresprt(nsp)*plsize1/sizemn(nspt)
c                plsize1=sizemn(nspt)
c              end if

              tnum(nsp,1,nf)=tnum(nsp,1,nf)+tresprt(nsp)
              call newplants(1,tresprt(nsp),nsp,nspt,nf)

            end if
            demn(nsp)=demn(nsp)*pr
            wdyn=wdyn+demn(nsp)
          end if
        end if

      end do


c distribute N uptake in prop to supply
      wdyn=amin1(tsup,wdyn)
      do l=1,3
        if(lgc_onn.ne.0)
     -    call lgcb(lgc_nwest+l-1,wdyn*sminerl(l,1,nf)/tsup,nf)
        sminerl(l,1,nf)=sminerl(l,1,nf)-wdyn*sminerl(l,1,nf)/tsup
      end do

      return
      end 
