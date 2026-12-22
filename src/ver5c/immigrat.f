      subroutine immigrat(init)
c immigrate/emmigrate according to schedule

      include 'arraysiz.inc'
      include 'popagev.inc'
      include 'culldat.inc'
      include 'stateh.inc'
      include 'cvars.inc'
      include 'cndprm.inc'
      include 'runcon.inc'
      include 'pathname.inc'
      include 'herdldg.inc'
      if(init.eq.1)then
        if(iomsg.eq.1)write(*,*)'Opening immigrat.prm'
        open(2,file=adjustl(parmpath//'immigrat.prm'))
        read(2,*)ns
        immigrate=0
        immevent=0
        if(ns.gt.0)then
          do nn=1,ns
            read(2,*)nscn
            immigrate(nscn)=1
            read(2,*)numevent
            if(numevent.gt.10)then
              write(*,*)'No more than 10 immigration events allowed '
              stop 1
            end if
            idone=0
            do n=1,numevent 
              read(2,*)immigryr(n,nscn),immigrmon(n,nscn),
     -         immigrf(n,nscn),immigrm(n,nscn),immigrage(n,nscn)
              if(immevent(nscn).eq.0.and.immigryr(n,nscn).ge.nystrt.and.
     -           immigrmon(n,nscn).ge.mstrt)then
                 if(idone.eq.0)then
                  immevent(nscn)=n
                  idone=1
                 end if
              end if
            end do
          end do
        end if
        close(2)
        return
      end if

      do nscn=1,nspcon
        if(immigrate(nscn).eq.1)then
          n=immevent(nscn)
          if(n.gt.0)then
            if(nyear.eq.immigryr(n,nscn).and.month.eq.immigrmon(n,nscn))
     -      then
              immevent(nscn)=immevent(nscn)+1
              m=immigrage(n,nscn)
              popage(m,1,nscn)=popage(m,1,nscn)+immigrf(n,nscn)
              popage(m,2,nscn)=popage(m,2,nscn)+immigrm(n,nscn)
c MBC2026 A-8L (notes/143): herd ledger, output only
              hl_mvin(nscn)=hl_mvin(nscn)+immigrf(n,nscn)+immigrm(n,nscn)
            end if
          end if
        end if
      end do

      return
      end
          

