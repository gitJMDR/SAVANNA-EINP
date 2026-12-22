      subroutine burden(init)
c ---------------------------------------------------------------------------
c Gated un-modeled mortality / fecundity engine ("burden").  Applies an extra
c annual mortality rate and/or a fecundity multiplier to specified herds over
c specified calendar-year ranges -- a model mechanism for losses NOT otherwise
c simulated (disease / parasite / predation; e.g. the giant-liver-fluke decline
c of EINP moose, and a stand-in for the South/Isolation forage over-supply).
c
c Reached ONLY when iburden=1 (set in &simcon).  With iburden=0 this routine is
c never called, so existing decks are byte-identical (cf. ifiremgmt, imgmt,
c iblockout).  Acts only on DYNAMIC herds (ipopfix=0) -- pinned herds are held
c to their input data, so a burden on them would be meaningless.
c
c   init=1  -- read burden.prm into the /burden/ arrays.
c   init=0  -- each timestep, apply every active entry:
c                mortality : popage(class) = popage(class)*(1-b_mort)  at b_mon
c                fecundity : popage(1,sex) = popage(1,sex)*b_fec  in birth month
c
c notes/27 sec 9, decision D-49.  Reference burden.prm format: notes/12-style.
c ---------------------------------------------------------------------------
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'cvars.inc'
      include 'popagev.inc'
      include 'pathname.inc'
      include 'burden.inc'
      include 'herdldg.inc'
      integer init,n,nh,nage,nsex

      if(init.eq.1)then
        if(iomsg.eq.1)write(*,*)'Reading burden.prm '
        open(2,file=adjustl(parmpath//'burden.prm'))
        call bskip(2)                          ! skip blank / '!' comment lines
        read(2,*)nburden
        if(nburden.gt.nburdx)then
          write(*,*)'burden.prm: nburden ',nburden,' exceeds nburdx ',
     -      nburdx
          write(*,*)'increase nburdx in burden.inc and rebuild'
          stop 1
        end if
        do n=1,nburden
          call bskip(2)
          read(2,*)b_herd(n),b_y0(n),b_y1(n),b_mon(n),b_mort(n),b_fec(n)
        end do
        close(2)
        return
      end if

c apply each active burden entry this timestep
      do n=1,nburden
        nh=b_herd(n)
        if(nh.lt.1.or.nh.gt.nspcon)go to 10
        if(ipopfix(nh).ne.0)go to 10
        if(nyear.lt.b_y0(n).or.nyear.gt.b_y1(n))go to 10
        if(month.ne.b_mon(n))go to 10
c       extra mortality on every age/sex class
        if(b_mort(n).gt.0.)then
          do nsex=1,2
            do nage=1,nagemx(nh)
c MBC2026 A-8L (notes/143): herd ledger, output only: the class before less
c the class after
              hl_dbur(nh)=hl_dbur(nh)+popage(nage,nsex,nh)
              popage(nage,nsex,nh)=popage(nage,nsex,nh)*(1.-b_mort(n))
              hl_dbur(nh)=hl_dbur(nh)-popage(nage,nsex,nh)
            end do
          end do
        end if
c       reduced fecundity: scale the just-added newborn cohort (age class 1)
        if(b_fec(n).ne.1.0.and.month.eq.monbirth(1,nh))then
c MBC2026 A-8L (notes/143): herd ledger, output only: newborns before less after
          hl_fbur(nh)=hl_fbur(nh)+popage(1,1,nh)+popage(1,2,nh)
          popage(1,1,nh)=popage(1,1,nh)*b_fec(n)
          popage(1,2,nh)=popage(1,2,nh)*b_fec(n)
          hl_fbur(nh)=hl_fbur(nh)-popage(1,1,nh)-popage(1,2,nh)
        end if
10      continue
      end do
      return
      end


      subroutine bskip(iu)
c skip blank lines and comment lines (first non-blank char '!') on unit iu,
c leaving the file positioned at the next data line.
      character*200 line
20    read(iu,'(a)',end=30)line
      line=adjustl(line)
      if(len_trim(line).eq.0.or.line(1:1).eq.'!')go to 20
      backspace(iu)
30    return
      end
