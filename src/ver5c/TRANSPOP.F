      subroutine transpop(init)
      include 'arraysiz.inc'
      include 'popagev.inc'
      include 'stateh.inc'
      include 'cvars.inc'
      include 'pathname.inc'
      include 'runcon.inc'
      include 'herdldg.inc'
      real cindx(nsphx)
      real tottr(nsphx,nsphx)
      real poptemp(nagex,2,nsphx)


c move animals of a same species amongst subpopulations

      if(init.eq.1)Then          
        open(2,file=adjustl(parmpath//'transpop.prm'))

c number of source populations and 
        read(2,*)nsrcpop
        do n=1,nsrcpop
c index of source pop
          read(2,*)npopsrc(n)
c month and year to start and end transfers
          read(2,*)nmntrns(n),nyrtrns(n)
          read(2,*)nmntrnsend(n),nyrtrnsend(n)
c efect of condition on emmigration
          read(2,*)((effcemm(i,j,n),i=1,2),j=1,4)
c number of sink pops for this source
          read(2,*)nsnkpop(n)
          do m=1,nsnkpop(n)
c index of sink pop
            read(2,*)npopsnk(n,m)
            
c rate of transfer per month of
c young, immatures, matures from source to each sink
            read(2,*)(rtransf(iage,n,m),iage=1,5)
          end do
        end do

        tottr=0
        sinkpop=0

        close(2)
        return

      end if


c begin

c store populations in temp variable so rates are not affected by order
c in which they are applied
      do nscn=1,nspcon
        do nsex=1,2
        do nage=1,nagemx(nscn)
          poptemp(nage,nsex,nscn)=popage(nage,nsex,nscn)
        end do
        end do
      end do

      if(month.eq.1)tottr=0



      do n=1,nsrcpop
        nsrc=npopsrc(n)

        if(nyear.ge.nyrtrns(n).and.month.ge.nmntrns(n).
     -   and.nyear.le.nyrtrnsend(n).and.month.le.nmntrnsend(n))then


c condition if some of popul has migrated out is weigted mean of residents and migrants
        if(migrate(nsrc).eq.1.and.ipopfix(nsrc).eq.0.and.
     -  hpopt(nsrc)+hpoptoff(nsrc).gt.0.) then
          cindx(nsrc)=(cond(nsrc)*hpopt(nsrc)+
     -    condimm(nsrc)*hpoptoff(nsrc))/(hpopt(nsrc)+hpoptoff(nsrc))
        else
          cindx(nsrc)=cond(nsrc)
        end if

        effc=alint(cindx(nsrc),effcemm(1,1,n),4)


        do m=1,nsnkpop(n)
          nsnk=npopsnk(n,m)


          do nage=1,nagemx(nsrc)
            do nsex=1,2

              if(nage.ge.3)then
                if(nsex.eq.1)iage=4
                if(nsex.eq.2)iage=5
              elseif(nage.eq.2)then
                if(nsex.eq.1)iage=2
                if(nsex.eq.2)iage=3
              elseif(nage.eq.1)then
                iage=1
              end if

              tran=poptemp(nage,nsex,nsrc)*rtransf(iage,n,m)*effc


              if(tran.gt.0.)then

                if(idemostoc(nsrc).eq.1)then
                  ntran=int(tran)
                  xtran=float(ntran)
                  rem=tran-xtran
                  x=rand(0)
                  tran=xtran
                  if(x.le.rem)tran=tran+1
                end if

                popage(nage,nsex,nsrc)=popage(nage,nsex,nsrc)-tran
c MBC2026 A-8L (notes/143): herd ledger, output only (to a herd or, if nsnk
c is 0, out of the system)
                hl_mvout(nsrc)=hl_mvout(nsrc)+tran
                if(nsnk.gt.0)then
                  popage(nage,nsex,nsnk)=popage(nage,nsex,nsnk)+tran
                  hl_mvin(nsnk)=hl_mvin(nsnk)+tran
                  tottr(nsrc,nsnk)=tottr(nsrc,nsnk)+tran
                end if


                if(nsnk.eq.0)then
                  sinkpop(nsrc)=sinkpop(nsrc)+tran
                end if


              end if

            end do
          end do   

        end do

      end if
      end do

c      write(39,*)nyear,month,tottr(1,2),tottr(2,1),
c     -tottr(1,2)/hpopt(1),tottr(2,1)/hpopt(2),'transpop'

      return
      end

