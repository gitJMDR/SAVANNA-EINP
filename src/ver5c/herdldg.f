      subroutine herdldg(iop)
c ---------------------------------------------------------------------------
c Herd ledger (MBC2026 A-8L, notes/143). One record per herd per month on
c herdledger.out (unit 74): the herd at the start of the month, every flow
c that changed it, the herd at the end of the month and the residual
c   n_end - (n_start + births - deaths_age - deaths_condition - deaths_energy
c            - deaths_burden - newborns_burden - kills_predator - removals_mgmt
c            + moved_in - moved_out + imposed)
c which is zero when every change to the herd is accounted for. The flows are
c accumulated where they happen (herdldg.inc lists the routines); this routine
c only zeroes them, measures the herd and writes.
c
c OUTPUT ONLY: reads the herd state and the hl_ accumulators, changes nothing
c the model reads. Always written (no deck switch).
c
c   iop=1  start of a run (Mainprog.f, after fileopen): open herdledger.out,
c          write the header, zero the accumulators
c   iop=2  start of a month (top of the time loop): zero the accumulators and
c          record each herd's size as n_start
c   iop=0  end of a month (bottom of the time loop, after predator): write one
c          record per herd
c ---------------------------------------------------------------------------
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'cvars.inc'
      include 'pathname.inc'
      include 'herdldg.inc'
      integer iop,nscn,k
      double precision hldgn,xnend,xres

      if(iop.eq.1)then
        open(74,file=adjustl(outpath//'herdledger.out'))
        write(74,'(a)')'year,month,herd,fixed,n_start,births,'//
     -   'deaths_age,deaths_condition,deaths_energy,deaths_burden,'//
     -   'newborns_burden,kills_predator,removals_mgmt,moved_in,'//
     -   'moved_out,imposed,n_end,residual,kills_expected'
      end if

      if(iop.eq.1.or.iop.eq.2)then
        do nscn=1,nsphx
          hl_nst(nscn)=0.d0
          hl_birth(nscn)=0.d0
          do k=1,3
            hl_death(k,nscn)=0.d0
          end do
          hl_dbur(nscn)=0.d0
          hl_fbur(nscn)=0.d0
          hl_kill(nscn)=0.d0
          hl_kexp(nscn)=0.d0
          hl_rem(nscn)=0.d0
          hl_mvin(nscn)=0.d0
          hl_mvout(nscn)=0.d0
          hl_imp(nscn)=0.d0
        end do
      end if

      if(iop.eq.2)then
        do nscn=1,nspcon
          hl_nst(nscn)=hldgn(nscn)
        end do
      end if

      if(iop.eq.0)then
        do nscn=1,nspcon
          xnend=hldgn(nscn)
          xres=xnend-(hl_nst(nscn)+hl_birth(nscn)-hl_death(1,nscn)-
     -     hl_death(2,nscn)-hl_death(3,nscn)-hl_dbur(nscn)-
     -     hl_fbur(nscn)-hl_kill(nscn)-hl_rem(nscn)+hl_mvin(nscn)-
     -     hl_mvout(nscn)+hl_imp(nscn))
          write(74,700)nyear,month,nscn,ipopfix(nscn),hl_nst(nscn),
     -     hl_birth(nscn),(hl_death(k,nscn),k=1,3),hl_dbur(nscn),
     -     hl_fbur(nscn),hl_kill(nscn),hl_rem(nscn),hl_mvin(nscn),
     -     hl_mvout(nscn),hl_imp(nscn),xnend,xres,hl_kexp(nscn)
        end do
      end if
c es17.9e3: 10 significant digits, sign and a 3-digit exponent, so any
c value (negative included) fits the field and never prints asterisks
700   format(i0,',',i0,',',i0,',',i0,15(',',es17.9e3))

      return
      end


      double precision function hldgn(nscn)
c Herd size for the ledger (A-8L, notes/143), in animals, on and off the
c simulated area. A dynamic herd (ipopfix=0): the sum of popage over its
c age-sex classes, the model's state variable (predator.F:613-614), which
c holds animals off the area too (OUTMIGRT.F:41-42). A fixed herd: hpopt,
c plus hpoptoff if the herd migrates (its popage is not used: nagemx is read
c for dynamic herds only, Popinage.f:100).
      include 'arraysiz.inc'
      include 'cvars.inc'
      include 'popagev.inc'
      integer nscn,nage,nsex

      hldgn=0.d0
      if(ipopfix(nscn).eq.0)then
        do nsex=1,2
          do nage=1,nagemx(nscn)
            hldgn=hldgn+dble(popage(nage,nsex,nscn))
          end do
        end do
      else
        hldgn=dble(hpopt(nscn))
        if(migrate(nscn).eq.1)hldgn=hldgn+dble(hpoptoff(nscn))
      end if

      return
      end


      subroutine herdldgsnap(iop)
c Herd ledger (A-8L, notes/143): the imposed term. Called around a direct
c overwrite of herd sizes (POPREAD.F, OUTMIGRT.F):
c   iop=1  note each herd's size
c   iop=2  add each herd's change since iop=1 to hl_imp
c Output only.
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'herdldg.inc'
      integer iop,nscn
      double precision hldgn,hlsnap(nsphx)
      save hlsnap

      do nscn=1,nspcon
        if(iop.eq.1)then
          hlsnap(nscn)=hldgn(nscn)
        else
          hl_imp(nscn)=hl_imp(nscn)+(hldgn(nscn)-hlsnap(nscn))
        end if
      end do

      return
      end
