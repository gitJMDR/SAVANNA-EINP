C     Last change:  MBC  21 May 2003    9:06 pm
      subroutine predpreydist(init)
      include 'arraysiz.inc'
      include 'pred.inc'
      include 'statec.inc'
      include 'cvars.inc'
      include 'grdvar2.inc'
      include 'grdvar5.inc'
      include 'grdvar6.inc'
      include 'runcon.inc'
      include 'pathname.inc'
      character*45 predrangemap(nprdx)

      if(init.eq.1)then
        open(2,file=adjustl(parmpath//'predranges.prm'))
        read(2,*)nspprd
        if(nspprd.gt.nprdx)then
          write(*,*)'nspprd on predranges.prm > max dimensioned '
          stop 1
        end if
        do nsppr=1,nspprd

          read(2,*)ngroups(nsppr)
          if(ngroups(nsppr).gt.ngrpx)then
            write(*,*)'ngroups on predranges > max dimensioned'
            stop 1
          end if

c read predator range maps - one for each species
          read(2,*)predrangemap(nsppr)
          call mapread(predrangemap(nsppr))

c compute sizes of predator ranges (territories),
c  (not hunt areas, which are affected by overlap w. prey range)
          do narea=1,nareat
            nprdgrp(nsppr,narea)=rarray(narea)
            ngrp=nprdgrp(nsppr,narea)
            if(ngrp.gt.ngroups(nsppr))then
              write(*,*)'A group code on the pred range map exceeded'
     -        //'ngroups on predranges for pred spp. ',nsppr
              stop 1
            end if
            if(nstp(1,narea).ne.0.and.ngrp.gt.0)then
              predrange(ngrp,nsppr)=predrange(ngrp,nsppr)+cellsz
            end if
          end do

        end do
        close(2)

c open output file and write a header line containing predator range sizes
        if(ipredmodl.ge.1.or.ipredmodl.eq.3)then
          open(91,file=adjustl(outpath//'predranges.out'))
          write(91,911)((predrange(ngrp,nsppr),ngrp=1,ngroups(nsppr)),
     -     nsppr=1,nspprd)
911       format('RangeSizes,',100(f6.0,','))
        end if

        return

      end if

c calculate number of prey in each predator group
c range and area of the overlap between predator and prey ranges 
c this is the effective hunting area

      prey=0.
      huntarea=0.
      do narea=1,nareat
        if(nstp(1,narea).gt.0)then
          do nsppr=1,nspprd
            ngrp=nprdgrp(nsppr,narea)
            if(ngrp.gt.0)then
              do nscn=1,nspcon
                if(force(nscn,narea).gt.0.and.ngrp.ge.1)then
                  prey(nscn,ngrp,nsppr)=prey(nscn,ngrp,nsppr)+
     -              hpop(nscn,narea)
                  huntarea(nscn,ngrp,nsppr)=huntarea(nscn,ngrp,nsppr)
     -             +cellsz
                end if
              end do
            end if
          end do
        end if
      end do


c write prey number, hunting area to file, along with total numbers inprey pops
c the latter is needed to calculate fraction of prey in each range
      if(ipredmodl.ge.1.or.ipredmodl.eq.3)then
        write(91,910)datestr,
     -  (((prey(nscn,ngrp,nsppr),nscn=1,nspcon),ngrp=1,ngroups(nsppr)),
     -  nsppr=1,nspprd),
     -  (((huntarea(nscn,ngrp,nsppr),nscn=1,nspcon),ngrp=1,
     -  ngroups(nsppr)),nsppr=1,nspprd),
     -  (hpopt(nscn),nscn=1,nspcon)
910     format(a9,',',200(f6.0,','))
      end if



      return
      end subroutine
