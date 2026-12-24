      subroutine mgmtaction(init)

c Management-action engine (Phase 3B, D-8).  Composable replacement for the
c legacy cullpopage rule system.  Reached ONLY when imgmt=1 (set in &cullprm);
c the legacy cullpopage path runs otherwise, so existing decks are unaffected.
c Design: notes/08_culling_redesign.md.  Build plan: notes/10_phase3b_engine_plan.md
c
c STEP 2 (engine core): read an ordered action list from mgmt_actions.prm and
c execute single-action-per-herd removals via the existing methods
c (to_size, to_composition, rate, fixed_number, selective) through the
c realized-removal pipeline (cap -> success -> available -> per-action floor),
c updating popage + cullt and logging to mgmt_actions.out.  State triggers,
c bounds files, area, transfer/add are added in later steps.

      include 'arraysiz.inc'
      include 'culldat.inc'
      include 'popagev.inc'
      include 'stateh.inc'
      include 'statec.inc'
      include 'grdvar2.inc'
      include 'grdvar5.inc'
      include 'grdvar6.inc'
      include 'cvars.inc'
      include 'runcon.inc'
      include 'pathname.inc'
      include 'mgmtact.inc'
      include 'mgmtutil.inc'
      include 'herdldg.inc'

      integer init,ch
      real attempt(nagex,2),avl2(nagex,2)
      logical lex
      character*200 bline
      integer iptmp(nsphx)
      real ftmp(nsphx),mtmp(nsphx),vtmp(nsphx),ptmp(nsphx)
      character*45 maskfn,cbuf(5)*16,crnd*3

c ===========================================================================
c INITIALISATION
c ===========================================================================
      if(init.eq.1)then

        if(iomsg.eq.1)write(*,*)'mgmtaction: opening ',mgmtfile
        open(2,file=adjustl(parmpath//mgmtfile))

        nact=0
   10   continue
c         reset namelist scalars to defaults before each read
          name=' '
          method=' '
          trigger='always'
          trig_var=' '
c MBC2026 A-7 (notes/141, M-279): the default is the scope the engine measures
c (was 'in_area', which was never applied)
          trig_scope='park_wide'
          floor_scope='park_wide'
          disposition='remove'
          sex='both'
          series_ref=' '
          area_mask=' '
          do i=1,nsphx
            herds(i)=0
          end do
          do i=1,nsptx
            trig_pfg(i)=0
          end do
          do i=1,12
            months(i)=0
          end do
          order=0
          enabled=1
          cadence=1
          year_start=0
          year_end=99999
          compos_herd=0
          age_min=0
          age_max=0
          area_id=0
          dest_herd=0
          release_mon=0
          trig_size=0.
          trig_thresh=0.
          deadband=0.
          gain=1.
          target_size=0.
          rate=0.
          number=0.
          yfrac=-1.
          floor=0.
          cap=0.
          success=1.
          success_sd=0.

          read(2,nml=mgmt_action,end=20,err=900)

          nact=nact+1
          if(nact.gt.nactx)then
            write(*,*)'ERROR: too many management actions (max ',nactx,')'
            stop 1
          end if

c         step guard: features not implemented until later steps
          if(method.eq.'add')then
            write(*,*)'ERROR: method ',method,' not implemented yet'
            write(*,*)'  action ',name
            stop 1
          end if
          if(disposition.ne.'remove')then
            write(*,*)'ERROR: only disposition=remove is implemented yet'
            write(*,*)'  action ',name
            stop 1
          end if

c MBC2026 A-7 (notes/141, M-278): an action fires only in its first month
c (a_firstmon below), so an enabled action listing several months is refused
c rather than run in its first month alone
          nmon=0
          do i=1,12
            if(months(i).gt.0)then
              idup=0
              do jm=1,i-1
                if(months(jm).eq.months(i))idup=1
              end do
              if(idup.eq.0)nmon=nmon+1
            end if
          end do
          if(enabled.ne.0.and.nmon.gt.1)then
            write(*,'(3a,12(1x,i0))')' ERROR: management action ',
     -        trim(name),' lists more than one month:',
     -        pack(months,months.gt.0)
            write(*,*)'  an action fires in one month only;',
     -        ' write one action per month'
            stop 1
          end if

c MBC2026 A-7 (notes/141, M-279): state triggers are measured over the whole
c park (utilization, forage) or the whole herd (condition); a scope that is
c not implemented is refused rather than ignored
          if(enabled.ne.0.and.(trigger.eq.'state_above'.or.
     -       trigger.eq.'state_below').and.
     -       trig_scope.ne.'park_wide')then
            write(*,*)'ERROR: management action ',trim(name),
     -        ' has trig_scope=''',trim(trig_scope),''''
            write(*,*)'  state triggers are measured over the whole park',
     -        ' (utilization, forage) or the whole herd (condition);',
     -        ' set trig_scope=''park_wide'' or leave it out'
            stop 1
          end if

c MBC2026 F-49 (notes/390): the share of young, yfrac, is read by the
c methods observed and to_size, and a state trigger replaces the method. A
c share that would be ignored, or is not from 0 to 1, is refused (-1, the
c default, is off)
          if(enabled.ne.0.and.yfrac.ne.-1.)then
            iyfr=0
            if(method.eq.'observed'.or.method.eq.'to_size')iyfr=1
            if(trigger.eq.'state_above'.or.trigger.eq.'state_below')
     -        iyfr=0
            if(iyfr.eq.0.or..not.(yfrac.ge.0..and.yfrac.le.1.))then
              write(*,*)'ERROR: management action ',trim(name),
     -          ' has yfrac=',yfrac
              write(*,*)'  yfrac, the share of calves and yearlings, is',
     -          ' 0 to 1 with method observed or to_size and no state',
     -          ' trigger; leave it out otherwise'
              stop 1
            end if
          end if

c         copy scalars into the persistent action list
          a_name(nact)=name
          a_method(nact)=method
          a_trigger(nact)=trigger
          a_sex(nact)=sex
          a_dispo(nact)=disposition
          do i=1,nsphx
            a_herds(i,nact)=herds(i)
          end do
          do i=1,12
            a_months(i,nact)=months(i)
          end do
          if(order.eq.0)order=nact
          a_order(nact)=order
          a_enabled(nact)=enabled
          a_cadence(nact)=cadence
          a_yr0(nact)=year_start
          a_yr1(nact)=year_end
          a_trigsize(nact)=trig_size
          a_target(nact)=target_size
          a_rate(nact)=rate
          a_num(nact)=number
          a_yfrac(nact)=yfrac
          if(compos_herd.eq.0)compos_herd=herds(1)
          a_compherd(nact)=compos_herd
          a_agemin(nact)=age_min
          a_agemax(nact)=age_max
          a_cap(nact)=cap
          a_succ(nact)=success
          a_succsd(nact)=success_sd
          a_floor(nact)=floor
          a_dest(nact)=dest_herd
          a_trigvar(nact)=trig_var
          do i=1,nsptx
            a_trigpfg(i,nact)=trig_pfg(i)
          end do
          a_thresh(nact)=trig_thresh
          a_deadband(nact)=deadband
          a_gain(nact)=gain
          a_series(nact)=series_ref
          a_areaid(nact)=area_id
          a_areamask(nact)=area_mask
          a_floorscope(nact)=floor_scope
          a_trigscope(nact)=trig_scope

c         first (smallest non-zero) month this action may fire
          mf=13
          do i=1,12
            if(months(i).gt.0.and.months(i).lt.mf)mf=months(i)
          end do
          if(mf.eq.13)mf=1
          a_firstmon(nact)=mf

          go to 10
   20   close(2)

c       if any action culls to a composition, load the target compositions from
c       cullcompos.prm (cullpopage normally does this in its init, which the
c       imgmt=1 path skips) and normalise each block to sum to 1 over age x sex
        needcomp=0
        do i=1,nact
          if(a_method(i).eq.'to_composition')needcomp=1
        end do
        if(needcomp.eq.1)then
          open(2,file=adjustl(parmpath//'cullcompos.prm'))
          read(2,*)nsp
          if(nsp.gt.0)then
            do nspp=1,nsp
              read(2,*)nscn,nages
              tot1=0.
              tot2=0.
              do nn=1,nages
                read(2,*)idum,cullcompage(nn,1,nscn),
     -            cullcompage(nn,2,nscn)
                tot1=tot1+cullcompage(nn,1,nscn)
                tot2=tot2+cullcompage(nn,2,nscn)
              end do
              tot=tot1+tot2+1.e-6
              do nn=1,nages
                cullcompage(nn,1,nscn)=cullcompage(nn,1,nscn)/tot
                cullcompage(nn,2,nscn)=cullcompage(nn,2,nscn)/tot
              end do
            end do
          end if
          close(2)
        end if

c       load observed-removal series for any method='observed' actions
c       (reuse the legacy cull-data-file layout; the file's herd list drives
c       which herds get removals, overriding the action's herds= field)
        nobs=0
        do i=1,nact
          a_obsslot(i)=0
          if(a_method(i).eq.'observed')then
            nobs=nobs+1
            if(nobs.gt.nobsx)then
              write(*,*)'ERROR: too many observed actions (max ',nobsx,')'
              stop 1
            end if
            a_obsslot(i)=nobs
            open(38,file=adjustl(parmpath//a_series(i)))
            read(38,*)np
            read(38,*)(iptmp(k),k=1,np)
            read(38,*)obs_rateflag(nobs)
            read(38,*)(ftmp(k),k=1,np)
            read(38,*)(mtmp(k),k=1,np)
            do ihd=1,nsphx
              obs_floor(ihd,nobs)=0.
              obs_mult(ihd,nobs)=0.
            end do
            do k=1,np
              ihd=iptmp(k)
              obs_floor(ihd,nobs)=ftmp(k)
              obs_mult(ihd,nobs)=mtmp(k)
            end do
            ny=0
   40       read(38,*,end=50,err=901)iyr,(vtmp(k),k=1,np),
     -        (ptmp(k),k=1,np)
            ny=ny+1
            if(ny.gt.nobsyrx)then
              write(*,*)'ERROR: too many year rows in ',a_series(i)
              stop 1
            end if
            obs_yr(ny,nobs)=iyr
            do ihd=1,nsphx
              obs_num(ihd,ny,nobs)=0.
              obs_malep(ihd,ny,nobs)=-1.
            end do
            do k=1,np
              ihd=iptmp(k)
              obs_num(ihd,ny,nobs)=vtmp(k)
              obs_malep(ihd,ny,nobs)=ptmp(k)
            end do
            go to 40
   50       close(38)
            obs_nyr(nobs)=ny
            do k=1,nsphx
              a_herds(k,i)=0
            end do
            do k=1,np
              a_herds(k,i)=iptmp(k)
            end do
          end if
        end do

c MBC2026 A-7 (notes/141, M-267): a fixed herd (ipopfix /= 0) follows its
c population file and has no age classes here (nagemx is read only for dynamic
c herds, Popinage.f), so an action removes nothing from it. Say so once per
c enabled action and herd (after the observed block, which sets the herds of
c an observed action); the monthly step skips these herds explicitly.
        nskip=0
        do i=1,nact
          if(a_enabled(i).ne.0)then
            do k=1,nsphx
              nh=a_herds(k,i)
              if(nh.ge.1.and.nh.le.nsphx)then
                if(ipopfix(nh).ne.0)then
                  nskip=nskip+1
                  write(*,'(3a,i0,4a,i0,a,i0,a)')' mgmtaction: action ',
     -              trim(a_name(i)),' skipped for herd ',nh,
     -              ': a fixed herd follows its population file',
     -              ' (method ',trim(a_method(i)),', years ',a_yr0(i),
     -              '-',a_yr1(i),')'
                end if
              end if
            end do
          end if
        end do
        write(*,'(a,i0,a)')' mgmtaction: ',nskip,
     -    ' action-herd pair(s) skipped because the herd is fixed'

c       load per-action area masks (R-generated rasters via mapread; a set
c       area_mask overrides area_id).  in-area cell = mask value >= 0.5
        nmask=0
        do i=1,nact
          a_maskslot(i)=0
          if(a_areamask(i).ne.' ')then
            nmask=nmask+1
            if(nmask.gt.nmaskx)then
              write(*,*)'ERROR: too many area masks (max ',nmaskx,')'
              stop 1
            end if
            a_maskslot(i)=nmask
            maskfn=a_areamask(i)
            call mapread(maskfn)
            do narea=1,nareat
              mask_inarea(narea,nmask)=0
              if(rarray(narea).ge.0.5)mask_inarea(narea,nmask)=1
            end do
          end if
        end do

c       order the actions by a_order (stable insertion sort of indices)
        do i=1,nact
          iord(i)=i
        end do
        do i=2,nact
          k=iord(i)
          j=i-1
   30     if(j.ge.1)then
            if(a_order(iord(j)).gt.a_order(k))then
              iord(j+1)=iord(j)
              j=j-1
              go to 30
            end if
          end if
          iord(j+1)=k
        end do

c       per-herd cullt reset month = earliest first-month of any action on it
        do n=1,nsphx
          resetmon(n)=0
          cull_year(n)=0.
        end do
        do kk=1,nact
          do i=1,nsphx
            nh=a_herds(i,kk)
            if(nh.ge.1.and.nh.le.nsphx)then
              if(resetmon(nh).eq.0.or.a_firstmon(kk).lt.resetmon(nh))
     -          resetmon(nh)=a_firstmon(kk)
            end if
          end do
        end do

c       zero cadence counters and the removal accumulators
        do i=1,nact
          nyr_action(i)=0
        end do
        do n=1,nsphx
          do i=1,nhagex+1
            cullt(n,i)=0.
          end do
        end do
        holdpop=0
        holdpopt=0

c       zero the state-trigger snapshots (set by Svland.f at each year end;
c       guarantees year-1 reads 0 before the first growing season completes)
        do i=1,nsptx
          utiloff(i)=0.
          utilbio(i)=0.
          biocurr(i)=0.
        end do

c       --- global per-herd bound files (optional: R19 floor, R20 max) ----------
        ifloor_on=0
        imax_on=0
        iapply_obs_floor=0
        iapply_obs_max=0
        do n=1,nsphx
          floor_mode(n)=-1
          floor_total(n)=0.
          max_mode(n)=-1
          max_val(n)=0.
          hpop0(n)=0.
          do nage=1,nagex
            floor_age(nage,1,n)=0.
            floor_age(nage,2,n)=0.
          end do
        end do

        inquire(file=adjustl(parmpath//'mgmt_floor.prm'),exist=lex)
        if(lex)then
          ifloor_on=1
          open(2,file=adjustl(parmpath//'mgmt_floor.prm'))
          read(2,*)iapply_obs_floor
          read(2,*)nent
          do ie=1,nent
            read(2,'(a)')bline
            nages=0
            read(bline,*,iostat=ios)nh,imode,nages
            if(nh.lt.1.or.nh.gt.nsphx)then
              write(*,*)'ERROR mgmt_floor.prm: bad herd ',nh
              stop 1
            end if
            floor_mode(nh)=imode
            if(imode.eq.0)then
              read(2,*)floor_total(nh)
            else
              do ia=1,nages
                read(2,*)idum,floor_age(ia,1,nh),floor_age(ia,2,nh)
              end do
            end if
          end do
          close(2)
        end if

        inquire(file=adjustl(parmpath//'mgmt_max.prm'),exist=lex)
        if(lex)then
          imax_on=1
          open(2,file=adjustl(parmpath//'mgmt_max.prm'))
          read(2,*)iapply_obs_max
          read(2,*)nent
          do ie=1,nent
            read(2,*)nh,imode,val
            if(nh.lt.1.or.nh.gt.nsphx)then
              write(*,*)'ERROR mgmt_max.prm: bad herd ',nh
              stop 1
            end if
            max_mode(nh)=imode
            max_val(nh)=val
          end do
          close(2)
        end if

c       open the per-action removal log
c MBC2026 A-6 (notes/140, M-459): unit 34, not 71. 71 is popcell.out
c (Fileopen.f), opened after this, which closed this log and took its rows.
        open(34,file=adjustl(outpath//'mgmt_actions.out'))
        write(34,*)'year,month,action,herd,dest,sex,ageclass,count,type'

        if(iomsg.eq.1)write(*,*)'mgmtaction: ',nact,' actions loaded'
        return

  900   write(*,*)'ERROR reading ',mgmtfile,' near action ',nact+1
        stop 1
  901   write(*,*)'ERROR reading observed series ',a_series(i)
        stop 1
      end if

c ===========================================================================
c MONTHLY STEP
c ===========================================================================

c reset the annual removal accumulator at the start of each year
      if(month.eq.1)then
        do n=1,nsphx
          cull_year(n)=0.
          hpop0(n)=0.
          do nage=1,nagemx(n)
            hpop0(n)=hpop0(n)+popage(nage,1,n)+popage(nage,2,n)
          end do
        end do
      end if

c zero the cull accumulators every step (legacy cullpopage does cullt=0 each
c step, so cullt reflects only the current month's removals)
      do n=1,nsphx
        do i=1,nhagex+1
          cullt(n,i)=0.
        end do
      end do

c --- execute each action in order ------------------------------------------
      do 100 kk=1,nact
        n=iord(kk)
        if(a_enabled(n).eq.0)go to 100
        if(nyear.lt.a_yr0(n).or.nyear.gt.a_yr1(n))go to 100

c       fire only at the action's first month (single-month actions; multi-
c       month firing is a later refinement)
        if(month.ne.a_firstmon(n))go to 100

c       cadence: advance the per-action year counter; fire every a_cadence yrs
        nyr_action(n)=nyr_action(n)+1
        if(nyr_action(n).lt.a_cadence(n))go to 100
        nyr_action(n)=0

c       apply to each target herd
        do 91 ih=1,nsphx
c MBC2026 A-7 (notes/141): askd = the count a count method asks for (0 = not
c a count); remf+remm = what this herd lost, checked at label 90
          askd=0.
          remf=0.
          remm=0.
          nh=a_herds(ih,n)
          if(nh.lt.1.or.nh.gt.nsphx)go to 90
c MBC2026 A-7 (notes/141, M-267): fixed herds are skipped (listed at start-up)
          if(ipopfix(nh).ne.0)go to 90

c         totals available to cull (all ages; EINP icullyng=1)
          tfemal=0.
          tmale=0.
          do nage=1,nagemx(nh)
            tfemal=tfemal+popage(nage,1,nh)
            tmale=tmale+popage(nage,2,nh)
          end do
          totavl=tfemal+tmale

c         area restriction: fraction of the herd within the action's area
c         (cullprop=1 = whole park).  area_mask (if set) overrides area_id.
          cullprop=1.
          availarea=totavl
          if(a_areamask(n).ne.' '.or.a_areaid(n).ne.0)then
            islotm=a_maskslot(n)
            avl=0.
            do narea=1,nareat
              if(nstp(1,narea).gt.0.and.force(nh,narea).gt.0)then
                inar=0
                if(a_areamask(n).ne.' ')then
                  if(mask_inarea(narea,islotm).eq.1)inar=1
                else
                  if(cullarea(narea).eq.a_areaid(n))inar=1
                end if
                if(inar.eq.1)avl=avl+hpop(nh,narea)
              end if
            end do
            cullprop=avl/(hpopt(nh)+1.e-6)
            cullprop=amin1(1.,cullprop)
            availarea=cullprop*totavl
          end if

c         ---- trigger evaluation ----
          istate=0
          iobs=0
          if(a_method(n).eq.'observed')iobs=1
          if(a_trigger(n).eq.'pop_above')then
            if(totavl.le.a_trigsize(n))go to 90
          elseif(a_trigger(n).eq.'state_above'.or.
     -           a_trigger(n).eq.'state_below')then
c           note: a_trigscope is parsed but state is measured PARK-WIDE in
c           step 6 (in-area trigger scope deferred; needs per-zone accumulators)
            istate=1
            if(a_trigvar(n).eq.'utilization')then
              soff=0.
              sbio=0.
              do ip=1,nsptx
                kp=a_trigpfg(ip,n)
                if(kp.ge.1.and.kp.le.nsptx)then
                  soff=soff+utiloff(kp)
                  sbio=sbio+utilbio(kp)
                end if
              end do
              sval=soff/(sbio+1.e-6)
            elseif(a_trigvar(n).eq.'condition')then
              sval=cond(nh)
            elseif(a_trigvar(n).eq.'forage')then
              sval=0.
              do ip=1,nsptx
                kp=a_trigpfg(ip,n)
                if(kp.ge.1.and.kp.le.nsptx)sval=sval+biocurr(kp)
              end do
            else
              write(*,*)'ERROR: unknown trig_var ',a_trigvar(n)
              stop 1
            end if
            if(a_trigger(n).eq.'state_above')then
              over=sval-a_thresh(n)
            else
              over=a_thresh(n)-sval
            end if
c           Option B: effective removal rate, proportional to overshoot beyond
c           the deadband; gain is a unitless sensitivity
            erate=a_gain(n)*amax1(0.,over-a_deadband(n))
            if(erate.le.0.)go to 90
          end if

c         ---- method: compute the per-class attempt ----
          do nage=1,nagex
            attempt(nage,1)=0.
            attempt(nage,2)=0.
          end do

          if(istate.eq.1)then
c           state-driven control law (Option B): apply erate proportionally
            do nage=1,nagemx(nh)
              attempt(nage,1)=erate*popage(nage,1,nh)
              attempt(nage,2)=erate*popage(nage,2,nh)
            end do
          elseif(a_method(n).eq.'to_composition')then
            ch=a_compherd(n)
            do nage=1,nagemx(nh)
              attempt(nage,2)=amax1(0.,popage(nage,2,nh)-
     -          cullcompage(nage,2,ch)*a_target(n))
              attempt(nage,1)=amax1(0.,popage(nage,1,nh)-
     -          cullcompage(nage,1,ch)*a_target(n))
            end do

          elseif(a_method(n).eq.'to_size')then
            if(totavl.gt.0.)then
              cullx=totavl-a_target(n)
              cullx=amax1(0.,cullx)
              cullx=amin1(totavl,cullx)
              do nage=1,nagemx(nh)
                attempt(nage,1)=cullx*popage(nage,1,nh)/totavl
                attempt(nage,2)=cullx*popage(nage,2,nh)/totavl
              end do
            end if

          elseif(a_method(n).eq.'rate')then
            do nage=1,nagemx(nh)
              attempt(nage,1)=a_rate(n)*popage(nage,1,nh)
              attempt(nage,2)=a_rate(n)*popage(nage,2,nh)
            end do

          elseif(a_method(n).eq.'fixed_number')then
            askd=a_num(n)
            if(totavl.gt.0.)then
              do nage=1,nagemx(nh)
                attempt(nage,1)=a_num(n)*popage(nage,1,nh)/totavl
                attempt(nage,2)=a_num(n)*popage(nage,2,nh)/totavl
              end do
            end if

          elseif(a_method(n).eq.'selective')then
            askd=a_num(n)
            na1=a_agemin(n)
            na2=a_agemax(n)
            if(na1.lt.1)na1=1
            if(na2.lt.1.or.na2.gt.nagemx(nh))na2=nagemx(nh)
            savl=0.
            do nage=na1,na2
              if(a_sex(n).ne.'female')savl=savl+popage(nage,2,nh)
              if(a_sex(n).ne.'male')savl=savl+popage(nage,1,nh)
            end do
            if(savl.gt.0.)then
              do nage=na1,na2
                if(a_sex(n).ne.'female')attempt(nage,2)=
     -            a_num(n)*popage(nage,2,nh)/savl
                if(a_sex(n).ne.'male')attempt(nage,1)=
     -            a_num(n)*popage(nage,1,nh)/savl
              end do
            end if

          elseif(a_method(n).eq.'observed')then
c           replay a realized removal for this herd/year from the series file
            islot=a_obsslot(n)
            irow=0
            do ir=1,obs_nyr(islot)
              if(obs_yr(ir,islot).eq.nyear)irow=ir
            end do
            if(irow.eq.0)go to 90
            cnum=obs_num(nh,irow,islot)
            if(obs_rateflag(islot).eq.2)cnum=cnum*totavl
            cnum=cnum*obs_mult(nh,islot)
            if(obs_rateflag(islot).ne.2)askd=cnum
            if(totavl-cnum.lt.obs_floor(nh,islot))
     -        cnum=amax1(0.,totavl-obs_floor(nh,islot))
            if(cnum.le.0.)go to 90
            pmale=obs_malep(nh,irow,islot)
            yf=a_yfrac(n)
            if(yf.ge.0.)then
c             composition mode (yfrac>=0): remove yf of the total from YOUNG
c             classes (1-2 = calf+yearling) and 1-yf from OLDER (3+), each in
c             proportion to that group's abundance (both sexes).  Lets the
c             observed replay match the real young-biased, breeder-sparing cull
c             without per-year selective actions (notes/27 sec 3.4).
              nyng=min(2,nagemx(nh))
              syng=1.e-6
              do nage=1,nyng
                syng=syng+popage(nage,1,nh)+popage(nage,2,nh)
              end do
              sold=1.e-6
              do nage=nyng+1,nagemx(nh)
                sold=sold+popage(nage,1,nh)+popage(nage,2,nh)
              end do
              do nage=1,nyng
                attempt(nage,1)=yf*cnum*popage(nage,1,nh)/syng
                attempt(nage,2)=yf*cnum*popage(nage,2,nh)/syng
              end do
              do nage=nyng+1,nagemx(nh)
                attempt(nage,1)=(1.-yf)*cnum*popage(nage,1,nh)/sold
                attempt(nage,2)=(1.-yf)*cnum*popage(nage,2,nh)/sold
              end do
            else if(pmale.ge.0.)then
              do nage=1,nagemx(nh)
                if(tmale.gt.0.)attempt(nage,2)=
     -            cnum*pmale*popage(nage,2,nh)/tmale
                if(tfemal.gt.0.)attempt(nage,1)=
     -            cnum*(1.-pmale)*popage(nage,1,nh)/tfemal
              end do
            else
              do nage=1,nagemx(nh)
                attempt(nage,1)=cnum*popage(nage,1,nh)/(totavl+1.e-6)
                attempt(nage,2)=cnum*popage(nage,2,nh)/(totavl+1.e-6)
              end do
            end if

          else
            write(*,*)'ERROR: unknown method ',a_method(n)
            stop 1
          end if

c         ---- realized-removal pipeline ----
c         (1a) area restriction: keep only the in-area fraction of the attempt
          if(cullprop.lt.1.)then
            do nage=1,nagemx(nh)
              attempt(nage,1)=attempt(nage,1)*cullprop
              attempt(nage,2)=attempt(nage,2)*cullprop
            end do
          end if

c         (1) total attempt
          atot=0.
          do nage=1,nagemx(nh)
            atot=atot+attempt(nage,1)+attempt(nage,2)
          end do
          if(atot.le.0.)go to 90

c         (2) per-event cap (operational ceiling on the attempt)
          if(a_cap(n).gt.0..and.atot.gt.a_cap(n))then
            scl=a_cap(n)/atot
            do nage=1,nagemx(nh)
              attempt(nage,1)=attempt(nage,1)*scl
              attempt(nage,2)=attempt(nage,2)*scl
            end do
          end if

c         (3) operational success fraction (mean a_succ, optional noise a_succsd)
          sfrac=a_succ(n)
          if(a_succsd(n).gt.0.)then
            sfrac=xnorm(a_succ(n),a_succsd(n),0)
          end if
          sfrac=amax1(0.,amin1(1.,sfrac))
          if(sfrac.ne.1.)then
            do nage=1,nagemx(nh)
              attempt(nage,1)=attempt(nage,1)*sfrac
              attempt(nage,2)=attempt(nage,2)*sfrac
            end do
          end if

c         (4) bound by available animals
          do nage=1,nagemx(nh)
            attempt(nage,1)=amin1(attempt(nage,1),popage(nage,1,nh))
            attempt(nage,2)=amin1(attempt(nage,2),popage(nage,2,nh))
          end do

c         (5) per-action floor (never cull this herd below a_floor;
c             floor_scope=in_area applies it to the in-area sub-herd)
          if(a_floor(n).gt.0.)then
            basef=totavl
            if(a_floorscope(n).eq.'in_area')basef=availarea
            atot=0.
            do nage=1,nagemx(nh)
              atot=atot+attempt(nage,1)+attempt(nage,2)
            end do
            post=basef-atot
            if(post.lt.a_floor(n).and.atot.gt.0.)then
              scl=(basef-a_floor(n))/atot
              scl=amax1(0.,scl)
              do nage=1,nagemx(nh)
                attempt(nage,1)=attempt(nage,1)*scl
                attempt(nage,2)=attempt(nage,2)*scl
              end do
            end if
          end if

c         (6) global annual maximum (R20): scale back so the herd's cumulative
c             annual removals stay within mgmt_max (proportion vs year-start herd)
          if(imax_on.eq.1.and.max_mode(nh).ge.0.and.
     -       (iobs.eq.0.or.iapply_obs_max.eq.1))then
            if(max_mode(nh).eq.0)then
              capv=max_val(nh)
            else
              capv=max_val(nh)*hpop0(nh)
            end if
            headrm=capv-cull_year(nh)
            if(headrm.lt.0.)headrm=0.
            atot=0.
            do nage=1,nagemx(nh)
              atot=atot+attempt(nage,1)+attempt(nage,2)
            end do
            if(atot.gt.headrm.and.atot.gt.0.)then
              scl=headrm/atot
              do nage=1,nagemx(nh)
                attempt(nage,1)=attempt(nage,1)*scl
                attempt(nage,2)=attempt(nage,2)*scl
              end do
            end if
          end if

c         (7) global MVP floor (R19): never take the herd below mgmt_floor
c             (total in mode 0; each age/sex cell in mode 1)
          if(ifloor_on.eq.1.and.floor_mode(nh).eq.0.and.
     -       (iobs.eq.0.or.iapply_obs_floor.eq.1))then
            atot=0.
            do nage=1,nagemx(nh)
              atot=atot+attempt(nage,1)+attempt(nage,2)
            end do
            post=totavl-atot
            if(post.lt.floor_total(nh).and.atot.gt.0.)then
              scl=(totavl-floor_total(nh))/atot
              scl=amax1(0.,scl)
              do nage=1,nagemx(nh)
                attempt(nage,1)=attempt(nage,1)*scl
                attempt(nage,2)=attempt(nage,2)*scl
              end do
            end if
          elseif(ifloor_on.eq.1.and.floor_mode(nh).eq.1.and.
     -       (iobs.eq.0.or.iapply_obs_floor.eq.1))then
            do nage=1,nagemx(nh)
              if(popage(nage,1,nh)-attempt(nage,1).lt.
     -           floor_age(nage,1,nh))attempt(nage,1)=
     -           amax1(0.,popage(nage,1,nh)-floor_age(nage,1,nh))
              if(popage(nage,2,nh)-attempt(nage,2).lt.
     -           floor_age(nage,2,nh))attempt(nage,2)=
     -           amax1(0.,popage(nage,2,nh)-floor_age(nage,2,nh))
            end do
          end if

c MBC2026 F-49 (notes/390): to_size with a share of young (yfrac 0 to 1;
c off by default). The number is settled above, with every limit in it; here
c it is only dealt out again: yfrac of it from calves and yearlings (classes
c 1-2), the rest from older animals, each group in proportion to the animals
c it can give (those in the area, above a floor set by age). Too few young:
c all of them go and older animals make up the number, and the reverse. This
c comes last because a limit applied after it would have counted young
c animals as short for a number that is never taken.
          iyfr=0
          if(istate.eq.0.and.a_method(n).eq.'to_size'.and.
     -       a_yfrac(n).ge.0.)iyfr=1
          if(iyfr.eq.1)then
            nyng=min(2,nagemx(nh))
            atot=0.
            avly=0.
            avlo=0.
            do nage=1,nagemx(nh)
              do nsex=1,2
                atot=atot+attempt(nage,nsex)
                x=cullprop*popage(nage,nsex,nh)
                if(ifloor_on.eq.1.and.floor_mode(nh).eq.1)
     -            x=amin1(x,amax1(0.,popage(nage,nsex,nh)-
     -              floor_age(nage,nsex,nh)))
                avl2(nage,nsex)=x
                if(nage.le.nyng)avly=avly+x
                if(nage.gt.nyng)avlo=avlo+x
              end do
            end do
            wanty=a_yfrac(n)*atot
            takey=amin1(wanty,avly)
            takeo=amin1(atot-takey,avlo)
            takey=amin1(atot-takeo,avly)
            do nage=1,nagemx(nh)
              do nsex=1,2
                if(nage.le.nyng)then
                  attempt(nage,nsex)=0.
                  if(avly.gt.0.)attempt(nage,nsex)=
     -              takey*(avl2(nage,nsex)/avly)
                else
                  attempt(nage,nsex)=0.
                  if(avlo.gt.0.)attempt(nage,nsex)=
     -              takeo*(avl2(nage,nsex)/avlo)
                end if
              end do
            end do
            if(abs(takey-wanty).gt.0.01+1.e-6*atot)then
              write(cbuf(1),'(f16.3)')wanty
              write(cbuf(2),'(f16.3)')takey
              write(cbuf(3),'(f16.3)')takeo
              write(*,'(3a,i0,a,i0,7a)')' mgmtaction: share of young not'
     -          //' met: action ',trim(a_name(n)),', herd ',nh,
     -          ', year ',nyear,', young wanted ',
     -          trim(adjustl(cbuf(1))),', young taken ',
     -          trim(adjustl(cbuf(2))),', older taken ',
     -          trim(adjustl(cbuf(3))),' to keep the number'
            end if
          end if

c         ---- apply: remove animals, accumulate cullt, log ----
          remf=0.
          remm=0.
          remfy=0.
          remmy=0.
          do nage=1,nagemx(nh)
            do nsex=1,2
              x=attempt(nage,nsex)
              if(idemostoc(nh).eq.1)then
                nc=int(x)
                xr=x-float(nc)
                x=float(nc)
                if(rand(0).le.xr)x=x+1.
              end if
              x=amin1(x,popage(nage,nsex,nh))
              popage(nage,nsex,nh)=popage(nage,nsex,nh)-x
c MBC2026 A-8L (notes/143): herd ledger, output only
              hl_rem(nh)=hl_rem(nh)+x

c             cullt buckets: 1=age1 both, 2/3=age2 f/m, 4/5=age3+ f/m, 6=total
              if(nage.ge.3)then
                if(nsex.eq.1)iage=4
                if(nsex.eq.2)iage=5
              elseif(nage.eq.2)then
                if(nsex.eq.1)iage=2
                if(nsex.eq.2)iage=3
              else
                iage=1
              end if
              cullt(nh,iage)=cullt(nh,iage)+x
              cullt(nh,nhagex+1)=cullt(nh,nhagex+1)+x
              if(nsex.eq.1)remf=remf+x
              if(nsex.eq.2)remm=remm+x
              if(nsex.eq.1.and.nage.le.2)remfy=remfy+x
              if(nsex.eq.2.and.nage.le.2)remmy=remmy+x
            end do
          end do

          cull_year(nh)=cull_year(nh)+remf+remm

c         log one row per sex (age_class=0 = all ages; refine later)
c MBC2026 F-49 (notes/390): with a share of young, a row per sex for calves
c and yearlings (age_class 1) and one for older animals (age_class 2)
          if(iyfr.eq.1)then
            if(remfy.gt.0.)write(34,910)nyear,month,a_name(n),nh,
     -        a_dest(n),'female',1,remfy,'remove'
            if(remf-remfy.gt.0.)write(34,910)nyear,month,a_name(n),nh,
     -        a_dest(n),'female',2,remf-remfy,'remove'
            if(remmy.gt.0.)write(34,910)nyear,month,a_name(n),nh,
     -        a_dest(n),'male',1,remmy,'remove'
            if(remm-remmy.gt.0.)write(34,910)nyear,month,a_name(n),nh,
     -        a_dest(n),'male',2,remm-remmy,'remove'
            go to 90
          end if
          if(remf.gt.0.)write(34,910)nyear,month,a_name(n),nh,
     -      a_dest(n),'female',0,remf,'remove'
          if(remm.gt.0.)write(34,910)nyear,month,a_name(n),nh,
     -      a_dest(n),'male',0,remm,'remove'

c MBC2026 A-7 (notes/141): a count that was not removed as asked is reported
c (too few animals, a cap, success, a floor or the annual maximum; or, with
c idemostoc = 1, the rounding to whole animals), with what the method drew
c on before the removal (the selected classes for selective, else the whole
c herd by sex) and whether whole-animal rounding is on for the herd. cbuf
c and crnd (declared with maskfn) hold the text, so numbers below 1 print
c with their leading zero
   90     if(askd.gt.0..and.abs(askd-remf-remm).gt.0.01+1.e-6*askd)then
            write(cbuf(1),'(f16.3)')askd
            write(cbuf(2),'(f16.3)')remf+remm
            write(cbuf(4),'(f16.3)')tfemal
            write(cbuf(5),'(f16.3)')tmale
            crnd='off'
            if(idemostoc(nh).eq.1)crnd='on'
            if(a_method(n).eq.'selective')then
              write(cbuf(3),'(f16.3)')savl
              write(*,920)trim(a_name(n)),nh,nyear,
     -          trim(adjustl(cbuf(1))),trim(adjustl(cbuf(2))),
     -          trim(adjustl(cbuf(3))),' (selected ages and sexes)',
     -          trim(crnd)
            else
              write(cbuf(3),'(f16.3)')totavl
              write(*,920)trim(a_name(n)),nh,nyear,
     -          trim(adjustl(cbuf(1))),trim(adjustl(cbuf(2))),
     -          trim(adjustl(cbuf(3))),' (whole herd: '//
     -          trim(adjustl(cbuf(4)))//' female, '//
     -          trim(adjustl(cbuf(5)))//' male)',trim(crnd)
            end if
          end if
   91   continue
  100 continue

  910 format(i5,',',i3,',',a,',',i3,',',i3,',',a,',',i3,',',
     - f12.3,',',a)
  920 format(' mgmtaction: count not met: action ',a,', herd ',i0,
     - ', year ',i0,', asked ',a,', removed ',a,', available ',a,a,
     - ', whole-animal rounding ',a)

      return
      end
