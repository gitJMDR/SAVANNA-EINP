      subroutine firemgmt(init,iweek)

c Prescribed-fire action engine (F4).  Composable, layerable prescribed burns,
c the fire analog of the cull management-action engine (mgmtaction.f, notes/12).
c Reached ONLY when ifiremgmt=1 (set in &simcon) AND ifiremod=4 (computed
c severity); otherwise never called, so existing decks are byte-identical.
c Design: notes/20 §11, notes/21 phase F4.
c
c CORE (this build): read an ordered &fire_action list from fire_actions.prm;
c each weekly step, for each action in priority order, check season (month/week)
c + year-range + cadence, evaluate the unit's PRESCRIPTION on the model's native
c weekly fuel state (dead fine-fuel moisture + fuel load, aggregated over the
c unit's grass facet), and if met IGNITE the whole unit by handing each in-area
c cell to the existing fuelmoistall->fireresp (ifiremod=4) path -- so severity,
c flame, area and vegetation effects are computed from that week's conditions.
c Each action may carry its own prescribed-burn-day wind (pburnwind) and woody
c surface-bed bulk density (pfbbulk).  Logs to fire_actions.out (unit 86),
c including the in-season-but-out-of-prescription tally (the management-relevant
c diagnostic).  DEFERRED to F4.3 (documented): target_area ignite mode, annual/
c program area caps, max-ignitions-per-week, min_interval_weeks, curing window.

      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'fireprm.inc'
      include 'grdvar2.inc'
      include 'grdvar6.inc'
      include 'grdvar7.inc'
      include 'fuelmoist.inc'
      include 'flameht.inc'
      include 'pathname.inc'
      include 'culldat.inc'
      include 'fireburn.inc'
      include 'firemgmt.inc'

      integer init,iweek
      character*45 maskfn
      real bwsave,fbsave,bfmsave
c in-area cell list (collected during prescription eval; reused for ignition so
c whole_unit burns all of them and target_area burns the driest up to target_ha)
      integer cidx(ncellx)
      real cfmd(ncellx)

c ===========================================================================
c INITIALISATION
c ===========================================================================
      if(init.eq.1)then

c       the engine needs the computed-severity path
        if(ifiremod.ne.4)then
          write(*,*)'ERROR: ifiremgmt=1 requires ifiremod=4 ',
     -      '(computed severity) - see fireresp.prm'
          stop 1
        end if

        if(iomsg.eq.1)write(*,*)'firemgmt: opening fire_actions.prm'
        open(2,file=adjustl(parmpath//'fire_actions.prm'))

        nfact=0
   10   continue
c         reset namelist scalars to defaults before each read
          fname=' '
          area_mask=' '
          ignite_mode='whole_unit'
          area_id=0
          priority=0
          enabled=1
          cadence=1
          year_start=0
          year_end=99999
          do i=1,12
            months(i)=0
          end do
          do i=1,4
            weeks(i)=0
          end do
          max_per_week=0
          min_interval_weeks=0
          program_ignition_cap=0
          fmdead_min=0.
          fmdead_max=1.
          fueltot_min=0.
          cure_min=0.
          wind_max=0.
          target_ha=0.
          annual_area_cap=0.
          program_area_cap=0.
          pburnwind=0.
          pfbbulk=0.
          pburnfmdead=0.

          read(2,nml=fire_action,end=20,err=900)

          nfact=nfact+1
          if(nfact.gt.nfactx)then
            write(*,*)'ERROR: too many fire actions (max ',nfactx,')'
            stop 1
          end if

c         copy scalars into the persistent action list
          f_name(nfact)=fname
          f_mask(nfact)=area_mask
          f_ignmode(nfact)=ignite_mode
          f_areaid(nfact)=area_id
          if(priority.eq.0)priority=nfact
          f_prio(nfact)=priority
          f_enab(nfact)=enabled
          f_cad(nfact)=cadence
          if(f_cad(nfact).lt.1)f_cad(nfact)=1
          f_yr0(nfact)=year_start
          f_yr1(nfact)=year_end
          do i=1,12
            f_months(i,nfact)=months(i)
          end do
          do i=1,4
            f_weeks(i,nfact)=weeks(i)
          end do
          f_maxwk(nfact)=max_per_week
          f_minint(nfact)=min_interval_weeks
          f_progig(nfact)=program_ignition_cap
          f_fmdmin(nfact)=fmdead_min
          f_fmdmax(nfact)=fmdead_max
          f_fueltmin(nfact)=fueltot_min
          f_curmin(nfact)=cure_min
          f_windmax(nfact)=wind_max
          f_targha(nfact)=target_ha
          f_anncap(nfact)=annual_area_cap
          f_progcap(nfact)=program_area_cap
          f_burnwind(nfact)=pburnwind
          f_fbbulk(nfact)=pfbbulk
          f_burnfmd(nfact)=pburnfmdead

          go to 10
   20   close(2)

c       load per-action area masks (R-generated rasters via mapread; a set
c       area_mask overrides area_id).  in-area cell = mask value >= 0.5
        nfmask=0
        do i=1,nfact
          f_maskslot(i)=0
          if(f_mask(i).ne.' ')then
            nfmask=nfmask+1
            if(nfmask.gt.nfmaskx)then
              write(*,*)'ERROR: too many fire area masks (max ',
     -          nfmaskx,')'
              stop 1
            end if
            f_maskslot(i)=nfmask
            maskfn=f_mask(i)
            call mapread(maskfn)
            do narea=1,nareat
              fmask_inarea(narea,nfmask)=0
              if(rarray(narea).ge.0.5)fmask_inarea(narea,nfmask)=1
            end do
          end if
        end do

c       order the actions by priority (stable insertion sort of indices)
        do i=1,nfact
          ford(i)=i
        end do
        do i=2,nfact
          k=ford(i)
          j=i-1
   30     if(j.ge.1)then
            if(f_prio(ford(j)).gt.f_prio(k))then
              ford(j+1)=ford(j)
              j=j-1
              go to 30
            end if
          end if
          ford(j+1)=k
        end do

c       zero the logistics state
        do i=1,nfact
          f_lastwk(i)=-100000
          f_lastyr(i)=-100000
          f_nigyr(i)=0
          f_nigprog(i)=0
          f_areayr(i)=0.
          f_areaprog(i)=0.
        end do
        iyrlast=0
        nigwk=0
        iwkcur=-100000
        progig=0
        progareayr=0.

c       open the per-action fire log
        open(86,file=adjustl(outpath//'fire_actions.out'))
        write(86,*)'year,month,week,action,unit,event,ncells,',
     -    'fmdead,fueltot_gm2,area,note'

        if(iomsg.eq.1)write(*,*)'firemgmt: ',nfact,' fire actions loaded'
        return

  900   write(*,*)'ERROR reading fire_actions.prm near action ',nfact+1
        stop 1
      end if

c ===========================================================================
c WEEKLY STEP (called once per weekly sub-step from Svland.f; iweek = ntim)
c ===========================================================================

c reset annual ignition/area accumulators at the first call of a new year
      if(nyear.ne.iyrlast)then
        do i=1,nfact
          f_nigyr(i)=0
          f_areayr(i)=0.
        end do
        iyrlast=nyear
        progareayr=0.
      end if

c absolute week index (for min_interval_weeks); 4 weeks/month
      iweekabs=(nyear*12+month)*4+iweek
c reset the program-wide weekly ignition counter at the start of a new week
      if(iweekabs.ne.iwkcur)then
        nigwk=0
        iwkcur=iweekabs
      end if

      do 100 kk=1,nfact
        n=ford(kk)
        if(f_enab(n).eq.0)go to 100
        if(nyear.lt.f_yr0(n).or.nyear.gt.f_yr1(n))go to 100

c       season: month must be allowed; week allowed if any weeks set
        if(f_months(month,n).eq.0)go to 100
        nwset=0
        do i=1,4
          nwset=nwset+f_weeks(i,n)
        end do
        if(nwset.gt.0)then
          if(iweek.lt.1.or.iweek.gt.4)go to 100
          if(f_weeks(iweek,n).eq.0)go to 100
        end if

c       at most one ignition per action per year (use separate actions for
c       multiple burns in a season)
        if(f_nigyr(n).gt.0)go to 100
c       cadence: fire at most every f_cad years (skip if fired too recently)
        if(f_nigprog(n).gt.0.and.(nyear-f_lastyr(n)).lt.f_cad(n))
     -    go to 100
c       minimum interval (weeks) since this action's last ignition (F4.3)
        if(f_minint(n).gt.0.and.f_nigprog(n).gt.0.and.
     -     (iweekabs-f_lastwk(n)).lt.f_minint(n))go to 100

c       ---- prescription evaluation over the unit's grass facet (nfac=1) ----
c       Collect the in-area active cells (cidx) with each cell's grass dead-fuel
c       moisture (cfmd, mean over subareas) so the same list drives ignition.
        ncin=0
        sfmd=0.
        sfuel=0.
        scur=0.
        do narea=1,nareat
          if(nstp(1,narea).eq.0)go to 40
          inar=0
          if(f_mask(n).ne.' ')then
            if(fmask_inarea(narea,f_maskslot(n)).eq.1)inar=1
          elseif(f_areaid(n).ne.0)then
            if(cullarea(narea).eq.f_areaid(n))inar=1
          else
c           no unit specified -> whole landscape
            inar=1
          end if
          if(inar.eq.0)go to 40
          call fuelmoistall(narea,0)
          cfmdc=0.
          cfuelc=0.
          ccurc=0.
          do nsub=1,nsubar
            cfmdc=cfmdc+fuelmoist_dead(nsub,1)
            cfuelc=cfuelc+fueltotfac(nsub,1)
            ccurc=ccurc+curing(nsub,1)
          end do
          cfmdc=cfmdc/float(nsubar)
          cfuelc=cfuelc/float(nsubar)
          ccurc=ccurc/float(nsubar)
          ncin=ncin+1
          cidx(ncin)=narea
          cfmd(ncin)=cfmdc
          sfmd=sfmd+cfmdc
          sfuel=sfuel+cfuelc
          scur=scur+ccurc
   40     continue
        end do
        if(ncin.eq.0)go to 100
        fmdm=sfmd/float(ncin)
        fuelm=sfuel/float(ncin)
        curem=scur/float(ncin)

c       in-prescription this week?  (dead-fuel moisture window + minimum fuel load
c       + minimum herbaceous cured %)
        inpres=1
        if(fmdm.lt.f_fmdmin(n).or.fmdm.gt.f_fmdmax(n))inpres=0
        if(fuelm.lt.f_fueltmin(n))inpres=0
        if(curem.lt.f_curmin(n))inpres=0

        if(inpres.eq.0)then
c         in-season but out-of-prescription: the management diagnostic
          write(86,910)nyear,month,iweek,f_name(n),f_areaid(n),
     -      'skip  ',0,fmdm,fuelm,0.,'out_of_prescription'
          go to 100
        end if

c       ---- logistics: in-prescription, but may be blocked by program caps /
c       crew capacity (F4.3). Caps are PROGRAM-WIDE (shared across actions); the
c       value comes from whichever action carries it. Logged as binding-constraint
c       skips -- the management-relevant "unburned-but-in-prescription" tally.
c       (Area caps in ha; the program accumulators are in km2, so *100.)
        if(f_anncap(n).gt.0..and.progareayr*100..ge.f_anncap(n))then
          write(86,910)nyear,month,iweek,f_name(n),f_areaid(n),
     -      'skip  ',0,fmdm,fuelm,progareayr*100.,'annual_area_cap'
          go to 100
        end if
        if(f_progcap(n).gt.0..and.f_areaprog(n)*100..ge.f_progcap(n))then
          write(86,910)nyear,month,iweek,f_name(n),f_areaid(n),
     -      'skip  ',0,fmdm,fuelm,f_areaprog(n)*100.,'program_area_cap'
          go to 100
        end if
        if(f_maxwk(n).gt.0.and.nigwk.ge.f_maxwk(n))then
          write(86,910)nyear,month,iweek,f_name(n),f_areaid(n),
     -      'skip  ',0,fmdm,fuelm,0.,'week_ignition_cap'
          go to 100
        end if
        if(f_progig(n).gt.0.and.progig.ge.f_progig(n))then
          write(86,910)nyear,month,iweek,f_name(n),f_areaid(n),
     -      'skip  ',0,fmdm,fuelm,0.,'program_ignition_cap'
          go to 100
        end if

c       ---- choose which cells ignite (D-25): whole_unit = all in-area cells;
c       target_area = the DRIEST cells (lowest grass dead-fuel moisture) up to
c       target_ha (Q4 = driest-first, deterministic).  cellsz is km2/cell -> *100
c       ha; ntarg = cells needed for target_ha (>=1). ----
        nsel=ncin
        if(f_ignmode(n).eq.'target_area'.and.f_targha(n).gt.0.)then
          ntarg=int(f_targha(n)/(cellsz*100.))+1
          nsel=min0(ncin,ntarg)
c         partial selection sort: move the nsel driest cells to the front of cidx
          do is=1,nsel
            imn=is
            do js=is+1,ncin
              if(cfmd(js).lt.cfmd(imn))imn=js
            end do
            if(imn.ne.is)then
              itmp=cidx(is)
              cidx(is)=cidx(imn)
              cidx(imn)=itmp
              rtmp=cfmd(is)
              cfmd(is)=cfmd(imn)
              cfmd(imn)=rtmp
            end if
          end do
        end if

c       ---- ignite the selected cells (per-action burn-day wind / bed / moisture) -
        bwsave=burnwind
        fbsave=fbbulk
        bfmsave=burnfmdead
        if(f_burnwind(n).gt.0.)burnwind=f_burnwind(n)
        if(f_fbbulk(n).gt.0.)fbbulk=f_fbbulk(n)
        if(f_burnfmd(n).gt.0.)burnfmdead=f_burnfmd(n)

        ncburn=0
        acells=0.
        do is=1,nsel
          narea=cidx(is)
          call fuelmoistall(narea,1)
          call fireresp(0,narea)
          if(burnpercell(narea).gt.0)then
            ncburn=ncburn+1
            firenumt=firenumt+1
            acells=acells+float(burnpercell(narea))/100.
          end if
        end do

        burnwind=bwsave
        fbbulk=fbsave
        burnfmdead=bfmsave

c       record + log the ignition.  cellsz is km2/cell; *100 -> hectares.  area is
c       logged in HECTARES (consistent with the cap fields); the internal
c       accumulators stay in km2 (the cap tests *100 to ha).
        areaburn=acells*cellsz
        f_lastwk(n)=iweekabs
        f_lastyr(n)=nyear
        f_nigyr(n)=f_nigyr(n)+1
        f_nigprog(n)=f_nigprog(n)+1
        f_areayr(n)=f_areayr(n)+areaburn
        f_areaprog(n)=f_areaprog(n)+areaburn
c       program-wide accumulators (for the shared caps above)
        nigwk=nigwk+1
        progig=progig+1
        progareayr=progareayr+areaburn
        write(86,910)nyear,month,iweek,f_name(n),f_areaid(n),
     -    'ignite',ncburn,fmdm,fuelm,areaburn*100.,'burned'

  100 continue

  910 format(i5,',',i3,',',i3,',',a,',',i4,',',a,',',i5,',',
     - f8.4,',',f10.2,',',f12.3,',',a)

      return
      end
