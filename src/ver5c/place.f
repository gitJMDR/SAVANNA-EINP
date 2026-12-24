      subroutine placerd
c F-46, notes/385: read place.prm, the preference weights for place alone
c (place.inc).
c Called once, at the end of consume's initialization (diet.prm and
c distrib.prm are read by then), and only when iprfpl = 1 (simcon.prm).
c
c place.prm has exactly the form of diet.prm, so a copy of it will do. The
c second number of a plant row, the cap on the plant's share of the diet, is
c read and NOT USED: a cap has no meaning for the draw of a cell.
c Weights are scaled as consume.f scales those of diet.prm, by the same
c expressions, so that equal files give equal numbers to the last bit.
c Stops, with a message, on a file that is not of that form, on a number
c outside 0 to 1.e6, on a block whose plant or tissue weights are all 0, and
c on a herd listed twice or not at all. Prints the weights, a line a herd.
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'consprm.inc'
      include 'cdiscnt.inc'
      include 'pathname.inc'
      include 'place.inc'
      character*512 line
      real row(2),wsp(nsptx),tis(7)
      integer nhd(nsphx),nset(nsphx)
      parameter(unset=-999.)

      if(ihdfd.ne.2)then
        write(*,*)'ERROR: simcon.prm has iprfpl = 1 (weights for place),'
        write(*,*)'which acts only with ihdfd = 2 (distrib.prm) in a'
        write(*,*)'spatial run (ispatial). ihdfd is now',ihdfd
        stop 1
      end if

      if(iomsg.eq.1)write(*,*)'Opening place.prm'
      open(2,file=adjustl(parmpath//'place.prm'),status='old',
     - iostat=ios)
      if(ios.ne.0)then
        write(*,*)'ERROR: place.prm is not in the parameter folder.'
        write(*,*)'simcon.prm has iprfpl = 1, which needs it.'
        stop 1
      end if

      nset=0
      read(2,*,iostat=ios)nblk,npt
      if(ios.ne.0)go to 90
      if(npt.ne.nptyp)then
        write(*,*)'ERROR: place.prm is for',npt,' plant types,'
        write(*,*)'plfile.prm has',nptyp
        stop 1
      end if

      do nb=1,nblk
        read(2,*,iostat=ios)nherd
        if(ios.ne.0.or.nherd.lt.1.or.nherd.gt.nsphx)go to 90
        nhd=0
        read(2,*,iostat=ios)(nhd(nh),nh=1,nherd)
        if(ios.ne.0)go to 90

c a plant row has two numbers and a tissue row one; checked row by row, so
c that a row left out or put in is found where it is
        do nrow1=1,npt+7
          read(2,'(a)',iostat=ios)line
          if(ios.ne.0)go to 90
          row=unset
          read(line,*,iostat=ios)row
          nbad=0
c written so that a NaN fails too; an infinite number fails by the upper
c bound (scaled, it would turn into a NaN that distrib.f hides)
          if(.not.(row(1).ge.0..and.row(1).le.1.e6))nbad=1
          if(nrow1.le.npt)then
            if(.not.(row(2).ge.0..and.row(2).le.1.e6))nbad=1
            wsp(nrow1)=row(1)
          else
            if(row(2).ne.unset)nbad=1
            tis(nrow1-npt)=row(1)
          end if
          if(nbad.eq.1)then
            write(*,*)'ERROR: place.prm, species block',nb,', row',nrow1
            write(*,*)'after the herd numbers. There must be',npt
            write(*,*)'plant rows of two numbers (weight, cap), then 7'
            write(*,*)'tissue rows of one number, all from 0 to 1.e6.'
            stop 1
          end if
        end do

        if(maxval(wsp(1:npt)).eq.0..or.maxval(tis).eq.0.)then
          write(*,*)'ERROR: place.prm, species block',nb,': the plant'
          write(*,*)'weights or the tissue weights are all 0, so forage'
          write(*,*)'would not draw these herds anywhere.'
          stop 1
        end if

        pmx=1.e-6
        do nspt=1,npt
          pmx=amax1(pmx,wsp(nspt))
        end do
c herb leaf, dead, stem; browse leaf, dead, CAG, branch
        pmxh=amax1(tis(1),tis(2),tis(3))+1.e-6
        pmxb=amax1(tis(4),tis(5),tis(6),tis(7))+1.e-6

        do nh=1,nherd
          nscn=nhd(nh)
          if(nscn.lt.1.or.nscn.gt.nsphx)go to 90
          if(nset(nscn).ne.0)then
            write(*,*)'ERROR: place.prm lists herd',nscn,' twice.'
            stop 1
          end if
          nset(nscn)=1
          do nspt=1,npt
            plasp(nspt,nscn)=wsp(nspt)/pmx
          end do
          plagr(nscn,1)=tis(1)/pmxh
          pladl(nscn,1)=tis(2)/pmxh
          plast(nscn,1)=tis(3)/pmxh
          placg(nscn,1)=0.
          plabr(nscn,1)=0.
          plagr(nscn,2)=tis(4)/pmxb
          pladl(nscn,2)=tis(5)/pmxb
          plast(nscn,2)=0.
          placg(nscn,2)=tis(6)/pmxb
          plabr(nscn,2)=tis(7)/pmxb
        end do
      end do

      read(2,'(a)',iostat=ios)line
      if(ios.ne.0.or.line(1:4).ne.'-999')go to 90
      close(2)

      do nscn=1,nspcon
        if(nset(nscn).eq.0)then
          write(*,*)'ERROR: place.prm has no weights for herd',nscn
          stop 1
        end if
c avlfor.f gives dietpatc no forage of a plant whose weight in diet.prm is
c 0, so a weight for place on such a plant would do nothing
        do nspt=1,npt
          if(plasp(nspt,nscn).gt.0..and.prfsp(nspt,nscn).eq.0.)then
            write(*,*)'ERROR: place.prm, herd',nscn,', plant',nspt
            write(*,*)'has a weight above 0, but 0 in diet.prm. The'
            write(*,*)'model counts no forage of a plant the herd does'
            write(*,*)'not eat, so the weight would do nothing.'
            stop 1
          end if
        end do
      end do

c the scaled weights in use, so that exchanged blocks can be seen
      do nscn=1,nspcon
        write(*,'(a,i0,a)',advance='no')'weights for place, herd ',
     -   nscn,': plants'
        write(*,'(99(1x,f5.3))',advance='no')
     -   (plasp(nspt,nscn),nspt=1,npt)
        write(*,'(7(a,f5.3))')'; herb leaf ',plagr(nscn,1),
     -   ' dead ',pladl(nscn,1),' stem ',plast(nscn,1),
     -   '; browse leaf ',plagr(nscn,2),' dead ',pladl(nscn,2),
     -   ' CAG ',placg(nscn,2),' branch ',plabr(nscn,2)
      end do
      return

90    write(*,*)'ERROR: place.prm: wrong number of species blocks,'
      write(*,*)'herds or rows, or no -999 in columns 1-4 at the end.'
      stop 1
      end
