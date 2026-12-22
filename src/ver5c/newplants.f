      subroutine newplants(iresprt,estab,nsp,nspt,nf)
c add biomass for newly established plants, calculate N demand
c input - number of new plants/km2 (estab)

      include 'arraysiz.inc'
c MBC2026 A-13 (notes/153): carbon ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'wdprm.inc'
      include 'csom.inc'
      include 'plprm.inc'
      include 'suckprm.inc'

      include 'runcon.inc'
      if(lgc_oncn.ne.0)call lgcsv(nsp,nf)

c get nitrogen from available sources to maintain N budget
c assumes roots will find way down to the deeper layers by the time the plant
c is the size of size class 1

c calculate N content of new plants

c seedlings
            if(iresprt.eq.0)then
              plnrb=rbsizesdlg(nspt)*pfrtrta(1,nspt)*actvnbmx(nspt)
     -         +(rbsizesdlg(nspt)*(1.-pfrtrta(1,nspt)))* cwrnc(nspt)
              plnsb=sbsizesdlg(nspt)*pfbrbra(1,nspt)*actvnbmx(nspt)
     -         +ratiolfstm(1,nspt)*sbsizesdlg(nspt)*actvnbmx(nspt)
     -         +(sbsizesdlg(nspt)*(1.-pfbrbra(1,nspt))) * cwrnc(nspt)
              plnadd=plnrb+plnsb
            end if

c total plant N
c MBC2026 C-2 (notes/207, M-154): seedlings only. Resprouts are built from the
c clone's own N, already in plantn, so nothing is added for them (wdyestabn.f).
            if(iresprt.eq.0)plantn(nsp,nf)=plantn(nsp,nf)+estab*1.e-6*plnadd
         
c plant biomass
c g/m2sub = g/plant * plants/km2subarea * km2/m2
            est=estab*1.e-6
c dont add roots for resprouts - are using roots from original plant
            if(iresprt.eq.0)then
              frtadd=rbsizesdlg(nspt)*pfrtrta(1,nspt)*est
              crtadd=rbsizesdlg(nspt)*(1.-pfrtrta(1,nspt))*est
              root(nsp,nf)=root(nsp,nf)+frtadd
              rootcrs(nsp,nf)=rootcrs(nsp,nf)+crtadd
            end if
            if(iresprt.eq.0)sz=sbsizesdlg(nspt)
            if(iresprt.eq.1)sz=sbsizersprt(nspt)
            wd=est*sz
            fbr=wd*pfbrbra(1,nspt)
            cwd=wd*(1.-pfbrbra(1,nspt))
            wood(nsp,nf)=wood(nsp,nf)+fbr
            woodcrs(nsp,nf)=woodcrs(nsp,nf)+cwd
            wdsize(nsp,1,nf)=wdsize(nsp,1,nf)+wd
    

            cagw(nsp,nf)=cagw(nsp,nf)+fbr
            cwsize(nsp,1,nf)=cwsize(nsp,1,nf)+fbr
            
            gb= ratiolfstm(1,nspt)*wd
            gbiom(nsp,nf)=gbiom(nsp,nf) + gb
            ageleaf(nsp,1,nf)=ageleaf(nsp,1,nf)+gb
            gbsize(nsp,1,nf)=gbsize(nsp,1,nf)+gb

c init reserves at max
c reserves are assumed to be stored in leaves, fine roots and branches
c D-63: the legacy line below hard-RESETS the whole species-cell reserve pool to
c its maximum on every establishment/resprout event, computed from a storbio the
c new plants have just increased - so a post-fire sucker flush REFILLS the very
c reserves it should deplete, and rsrvs can never carry fire memory.  Under
c isuckmodl=1, add only the new plants' own reserve share instead: seedlings bring
c their own, resprouts bring none (they are BUILT from the parent clone's reserves,
c which fireresp charges for).  The increment mirrors the legacy storbio terms
c exactly - gbiom += gb, root += frtadd, wood += fbr - so nothing else shifts.
            if(isuckmodl.eq.1)then
              if(iresprt.eq.0)then
                stornew=gb+fbr+frtadd
                rsrvs(nsp,nf)=rsrvs(nsp,nf)+rsrv_shtrt(2,2,nspt)*stornew
              end if
            else
              storbio=gbiom(nsp,nf)+root(nsp,nf)+wood(nsp,nf)
              rsrvs(nsp,nf)=rsrv_shtrt(2,2,nspt)*storbio
            end if

            
      if(lgc_oncn.ne.0.and.iresprt.eq.0)
     -  call lgcdf(lgc_fmns,lgc_pnns,nsp,nf)
      if(lgc_oncn.ne.0.and.iresprt.eq.1)
     -  call lgcdf(lgc_fmnr,lgc_pnnr,nsp,nf)
      return
      end
