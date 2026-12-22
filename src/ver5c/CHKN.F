      subroutine chkn(nsub,narea,x,z)
c this routine sums up total N and C on a subarea to check for mass balance
c total N should not change unless import or export from grid cell
      include 'arraysiz.inc'
      include 'csom.inc'
      include 'species.inc'
      include 'runcon.inc'
      include 'grdvar3.inc'
      include 'state.inc'
      dimension x(3)
      x=0.
      do 1 nfac=1,nfacet
        nf=nfpnt(nfac,nsub,narea)
        do l=1,3
          x(nfac)=x(nfac)+sminerl(l,1,nf)
        end do
        do l=1,2
          x(nfac)=x(nfac)+(smetabe(l,1,nf)+sstruce(l,1,nf)+
     -     ssom1e(l,1,nf)+scrswde(l,1,nf))
        end do
c MBC2026 S49 (notes/55): scrswde(1..2,1,nf) was added AGAIN here after the do l=1,2
c loop at :17-20 already summed it, double-counting coarse-woody-debris N in the
c total. Diagnostic mass-balance check only (corrupts the check, not model state).
        x(nfac)=x(nfac)+ssom2e(1,nf)+ssom3e(1,nf)+
     -   sfbrwde(1,1,nf)
        do nsp=1,nspmx
          if(nspec(nsp,nf).ne.0)then
c MBC2026 S52 (notes/60): the plant-N total omitted seedbankn and fruitn (both
c real state in STATE.INC), so an internal transfer of N into either pool read
c as a loss in this mass-balance CHECK. Diagnostic-only -- corrupts the check,
c not model state -- same family as the already-fixed CHKN.F:18/22.
            x(nfac)=x(nfac)+plantn(nsp,nf)+dedn(nsp,nf)+
     -       flowerseedn(nsp,nf)+seedbankn(nsp,nf)+fruitn(nsp,nf)
          end if
        end do
1     continue
      z=x(1)+x(2)+x(3)
      return
      end
