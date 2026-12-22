      subroutine rangeexp(init)
      include 'arraysiz.inc'

      common/rangeknow/irangeexp(nsphx),prknow(nsphx),know(nsphx,ncellx)
      integer*2 know

      include 'runcon.inc'
      include 'grdvar2.inc'
      include 'grdvar4.inc'
      include 'grdvar5.inc'
      include 'grdvar6.inc'
      include 'pathname.inc'
      character*30 fname

      if(init.eq.1)then
        irangeexp=0
        open(2,file=adjustl(parmpath//'rangeexp.prm'))
        read(2,*)nspfile
        do n=1,nspfile
          read(2,*)nscn
          irangeexp(nscn)=1
          read(2,*)prknow(nscn)
          read(2,*)fname
          fname=adjustr(fname)
          if(iomsg.eq.1)write(*,*)'Opening init. known range map',fname
          call mapread(fname)
          fname='                               '
          do narea=1,nareat
            iknow=nint(rarray(narea))
            if(iknow.eq.1)know(nscn,narea)=2
          end do
          read(2,*)fname
          fname=adjustr(fname)
          if(iomsg.eq.1)write(*,*)'Opening potent. range exp. map',fname
          call mapread(fname)

          do narea=1,nareat
            ipoten=nint(rarray(narea))
            if(ipoten.eq.1.and.know(nscn,narea).eq.0)know(nscn,narea)=1
          end do
        end do
c        write(39,*)'ini',know(nscn,10569),know(nscn,10568)
        close(2)
        return
      end if

c range expansion and knowledege

      do nscn=1,nspcon
        if(irangeexp(nscn).eq.1)then
c leave outermost ring of cells- can still move to from inside
          do nr=nfrow+1,nlrow-1
          do nc=nfcol+1,nlcol-1
            narea=idcel(nr,nc)
            if(nstp(1,narea).gt.0)then

c if a cell that is potential (but not known) range,
c find if a neighbor is known and if so,
c make this cell known probabilistically
              if(know(nscn,narea).eq.1.and.force(nscn,narea).gt.0)then
c              write(39,*)'know',nr,nc,narea
                do kr=nr-1,nr+1
                do kc=nc-1,nc+1
c MBC2026 S49 (notes/55): the intent is "skip the centre cell", i.e.
c .not.(kr.eq.nr .and. kc.eq.nc) = (kr.ne.nr .OR. kc.ne.nc). With .and. the whole
c row kr=nr and the whole column kc=nc were skipped, so only the 4 DIAGONAL
c neighbours were scanned and the 4 orthogonal ones never propagated knowledge.
                  if(kr.ne.nr.or.kc.ne.nc)then
                    narea2=idcel(kr,kc)
c           if(narea.eq.10568)then
c           write(39,*)'bingo',nr,nc,kr,kc,narea2,know(nscn,narea),
c     -     know(nscn,narea2)
c           end if
c           write(39,*)'srch',kr,kc,know(nscn,narea2)
                    if(know(nscn,narea2).eq.2)then
                      p=rand(0)
c           write(39,*)'ik',know(kr,kc),p,kr,kc
                      if(p.ge.prknow(nscn))then
                        know(nscn,narea)=2
                      end if
                    end if
                  end if
                end do
                end do
              end if

            end if
          end do
          end do

        end if
      end do

      return
      end
