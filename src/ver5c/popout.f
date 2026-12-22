      subroutine popout
      include 'arraysiz.inc'
      include 'popagev.inc'
      include 'culldat.inc'
      include 'stateh.inc'
      include 'cvars.inc'
      include 'runcon.inc'
      include 'statec.inc'
      include 'grdvar2.inc'
      include 'grdvar4.inc'
      include 'grdvar5.inc'
      real cellrng(nsphx)

c write out total animals in system (ipopout=1) or per km2 (ipopout=2) and congest


c calculate density in ranges
c D-123 companion (S60): force is a WEIGHT, not a mask -- distrib.f:852 documents
c the scale as "0 or 1, 0-100", and the EINP deck's roadstrails_force_* rasters are
c now on that 0-100 percent scale. Counting force.eq.1 exactly would mean "1 %
c usable" and collapse cellrng to a handful of cells, making the Dens- column
c meaningless. A cell is in the herd's range whenever force > 0 -- which is exactly
c the test distrib.f:844 and consume.f:349 already apply. Output-only: cellrng
c feeds nothing but the Dens- column written at :37.
          cellrng=0
          do narea=1,nareat
            if(nstp(1,narea).ne.0)then
              do nscn=1,nspcon
                if(force(nscn,narea).gt.0)then
                  cellrng(nscn)=cellrng(nscn)+1
                end if
              end do
            end if
          end do
          do nscn=1,nspcon
            cellrng(nscn)=cellrng(nscn)*cellsz
            if(cellrng(nscn).eq.0)cellrng(nscn)=1
          end do
          
          if(ipopout.eq.1)then
            write(21,101)datestr,
     -      (hpopt(nscn),nscn=1,nspcon),
     -      (cullt(nscn,6),nscn=1,nspcon),
     -      (hpopt(nscn)/cellrng(nscn),nscn=1,nspcon),
     -      (sinkpop(nscn),nscn=1,nspcon),
     -      (holdpopt(nscn),nscn=1,nspcon)
c special for Yellowstone
c     -      ,hpopt(2)+hpopt(3)

            if(month.eq.12)sinkpop=0.


          elseif(ipopout.eq.0.or.ipopout.eq.2)then
            write(21,102)datestr,
     -      (hpopt(nscn)/simkm2,nscn=1,nspcon),
     -      (cullt(nscn,6)/simkm2,nscn=1,nspcon)
c special for Yellowstone
c     -      ,(hpopt(2)+hpopt(3))/simkm2

          end if
c diagnostic output for one species of herbivore
          nscn=nscdia(1)
          if(nscn.gt.0)then
            write(23,104)datestr,(ans(nscn,iage),iage=1,5),
     -      hpopt(nscn),hpoptoff(nscn),birtht(nscn),
     -      (deatht(nscn,iage),iage=1,6),cullt(nscn,6),cond(nscn),
     -      congestav(nscn),ans(nscn,1)/(ans(nscn,4)+1.e-6),
     -      snowanimal(nscn),crustanimal(nscn),tminanimal(nscn),
     -      tmaxanimal(nscn)
          end if
104       format(a9,',',7(f7.0,','),8(f7.1,','),3(f5.3,','),
     -    4(f7.1,','))
101       format(a9,60(',',e11.3))
102       format(a9,60(',',f8.2))
          do nscn=1,nspcon
            if(ans(nscn,4).gt.0.)Then
              calfr(nscn)=ans(nscn,1)/ans(nscn,4)
              spiker(nscn)=ans(nscn,3)/ans(nscn,4)
              bullr(nscn)=ans(nscn,5)/ans(nscn,4)
            else
              calfr(nscn)=0
              spiker(nscn)=0
              bullr(nscn)=0
            end if
          end do  
c report ratios in early winter - an option
c        if(month.eq.1.or.month.eq.2)then
          write(36,106)datestr,(calfr(n),spiker(n),bullr(n),
     -     n=1,nspcon)
c D-114 (S53): was 24(f4.2) but the write above emits 3*nspcon values -- 30 for
c the 10-herd EINP deck. Fortran exhausted the format and started a NEW RECORD
c for the remaining 6, so every timestep wrapped: herds 9-10 landed on an
c unlabelled second line and parsers read the wrap as a bogus record. 36 = 3 *
c nsphx (arraysiz.inc:14), the true maximum, so it cannot wrap again at 11-12
c herds; format processing stops when the I/O list is exhausted, so the extra
c descriptors are inert for smaller decks.
106       format(a9,',',36(f4.2,','))

c output animals for a single cell
          if(nspcon.gt.0)then
            if(nrpop.gt.0)then
              write(71,710)datestr,
     -         ((hpop(nscn,idcel(nrpop,ncpop))),nscn=1,nspcon)
710           format(a9,3x,10(e8.2,1x))
            end if
          end if

      return
      end


