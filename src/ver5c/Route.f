      subroutine route(nf,nsub,nfac,nst,nlay,nldiag,avppt,watr)
      include 'arraysiz.inc'
      include 'watrfl.inc'
c calculate prop. of ppt draining to various layers
      include 'slprm.inc'
      include 'state.inc'
      dimension watr(nlay),drn(nlay),win(nlay)
      dimension crkflow(nlay)



      do l=1,nlay
        watr(l)=swatr(l,nf)
        drn(l)=0.
        win(l)=0.
      end do

c first add avail ppt to top layer
      watr(1)=watr(1)+avppt

c then route crack flows to sub layers
      if(icrack.eq.1)then
        tcrkfl=0.
        do l=2,3
          rw=(swatr(l,nf)-wltp(l,nst))/(fcap(l,nst)-wltp(l,nst))
          crk=crackmx(l-1,nst)*rw + crackmn(l-1,nst)*(1.-rw)
          crkflow(l)=avppt*crk
          watr(l)=watr(l)+crkflow(l)
          tcrkfl=tcrkfl+crkflow(l)
        end do
        watr(1)=watr(1)-tcrkfl
      end if

c call a tipping bucket model
      call drain(nf,nst,nlay,watr,drn)

c calculate net input (win) to each layer and prop of avppt
c need this so no 0 divisors
      if(avppt.eq.0.)avppt=1.e-6
      do l=1,3
        win(l)=watr(l)-swatr(l,nf)
        win(l)=amax1(0.,win(l))
        pinfil(nsub,nfac,l)=win(l)/avppt
      end do  

c drainage as fraction of total water input
      do l=1,3
        pdrain(nsub,nfac,l)=drn(l)/avppt
      end do



      return
      end
