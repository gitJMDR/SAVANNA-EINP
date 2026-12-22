      subroutine outmigrate(init)
c implement immigration/emmigration

      include 'arraysiz.inc'
      include 'popagev.inc'
      include 'culldat.inc'
      include 'stateh.inc'
      include 'cvars.inc'
      include 'cndprm.inc'
      include 'runcon.inc'
      include 'pathname.inc'

c initialize
      if(init.eq.1)then
        if(iomsg.eq.1)write(*,*)'Opening migrate.prm'
        open(2,file=adjustl(parmpath//'migrate.prm'))
        read(2,*)ns
        migrate=0
        if(ns.gt.0)then
          do n=1,ns
            read(2,*)nscn
            read(2,*)condimm(nscn)
            migrate(nscn)=1
            read(2,*)(rmigrate(m,nscn),m=1,12)
c inital animals off
            if(rmigrate(month,nscn).gt.0.)then
              hpoptoff(nscn)=0
              off=rmigrate(month,nscn)*hpopt(nscn)
              if(idemostoc(nscn).eq.1)off=nint(off)
              hpoptoff(nscn)=off
            end if
          end do
        end if
        close(2)

        return
      end if
c end initialization

c MBC2026 A-8L (notes/143): herd ledger, output only. A change this call makes
c to a herd's size (a fixed herd's, when it migrates) is the ledger's imposed
c term (herdldgsnap, herdldg.f).
      call herdldgsnap(1)

c if population model is on
c the total population size, in+out of system, will be the sum of popage
      do nscn=1,nspcon
        if(ipopfix(nscn).eq.0)then
          popt=0
          do nage=1,nagemx(nscn)
            do nsex=1,2
              popt=popt+popage(nage,nsex,nscn)
            end do
          end do
        else
c if population model is off, using data, total pop size is hpopdat
          popt=hpopdat(nscn)
        end if

c rmigrate is fraction of population migrated off this month
        if(migrate(nscn).eq.1)then

          popoff=rmigrate(month,nscn)*popt  
          if(idemostoc(nscn).eq.1)popoff=float(nint(popoff))
          popofflst=hpoptoff(nscn)
          hpoptoff(nscn)=popoff
          hpopt(nscn)=popt-popoff
          if(nscn.eq.2)then
          end if

c change condition index if animals are immigrating
c new condition is weighted mean of residents and immigrants
          popimmgt=popofflst-popoff
          if(popimmgt.gt.0.)then
            bwmn=bwtexp(nscn)*bwtmn(nscn)
            bwmx=bwtexp(nscn)*bwtmx(nscn)
            poponlst=popt-popofflst
            poponlst=amax1(0.,poponlst)
            condnew=(cond(nscn)*poponlst +
     -              condimm(nscn)*popimmgt)/(poponlst+popimmgt)
            cwtkg(nscn)=bwmn+ condnew*(bwmx-bwmn)
            cond(nscn)=condnew
          end if

        end if

      end do

c MBC2026 A-8L (notes/143): herd ledger, output only (see above)
      call herdldgsnap(2)

      return
      end
