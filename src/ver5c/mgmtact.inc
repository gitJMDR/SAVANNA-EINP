c ===========================================================================
c mgmtact.inc - storage + namelist for the management-action engine (Phase 3B)
c Included only by mgmtaction.f.  See notes/08_culling_redesign.md (schema) and
c notes/10_phase3b_engine_plan.md (build plan).
c ===========================================================================

      integer nactx,nobsx,nobsyrx,nmaskx
      parameter(nactx=2048,nobsx=4,nobsyrx=200,nmaskx=4)

c --- namelist scalar variables (one &mgmt_action read at a time; reset to
c     defaults before each read so the R writer need only emit changed fields) -
      character*24 name
      character*16 method
      character*12 trigger,trig_var,trig_scope,floor_scope,disposition
      character*8  sex
      character*40 series_ref,area_mask
      integer herds(nsphx),order,enabled,months(12),cadence
      integer year_start,year_end,trig_pfg(nsptx),compos_herd
      integer age_min,age_max,area_id,dest_herd,release_mon
      real trig_size,trig_thresh,deadband,gain
      real target_size,rate,number,yfrac
      real floor,cap,success,success_sd

      namelist /mgmt_action/ name,herds,order,enabled,months,cadence,
     - year_start,year_end,trigger,trig_size,trig_var,trig_pfg,
     - trig_thresh,deadband,gain,trig_scope,method,target_size,
     - compos_herd,rate,number,yfrac,sex,age_min,age_max,series_ref,
     - area_id,area_mask,floor,floor_scope,cap,success,success_sd,
     - disposition,dest_herd,release_mon

c --- persistent action list (filled at init, used every step) ----------------
c     (numeric in /mgmtdat/, character in /mgmtdatc/ - Fortran COMMON cannot mix
c      character and numeric data in one block)
      integer nact,iord(nactx)
      integer a_herds(nsphx,nactx),a_order(nactx),a_enabled(nactx)
      integer a_months(12,nactx),a_cadence(nactx)
      integer a_yr0(nactx),a_yr1(nactx),a_compherd(nactx)
      integer a_agemin(nactx),a_agemax(nactx),a_dest(nactx)
      integer a_firstmon(nactx),resetmon(nsphx),nyr_action(nactx)
      real a_trigsize(nactx),a_target(nactx)
      real a_rate(nactx),a_num(nactx),a_yfrac(nactx)
      real a_cap(nactx),a_succ(nactx),a_succsd(nactx),a_floor(nactx)
      real cull_year(nsphx)

c --- step-4: per-action state-trigger fields + global per-herd bound files ---
      integer a_trigpfg(nsptx,nactx)
      real a_thresh(nactx),a_deadband(nactx),a_gain(nactx)
      real hpop0(nsphx)
      integer floor_mode(nsphx),max_mode(nsphx)
      integer ifloor_on,imax_on,iapply_obs_floor,iapply_obs_max
      real floor_total(nsphx),floor_age(nagex,2,nsphx),max_val(nsphx)
      character*12 a_trigvar(nactx)

c --- step-5: observed-removal series storage ---
      integer a_obsslot(nactx),obs_rateflag(nobsx),obs_nyr(nobsx)
      integer obs_yr(nobsyrx,nobsx)
      real obs_num(nsphx,nobsyrx,nobsx),obs_malep(nsphx,nobsyrx,nobsx)
      real obs_floor(nsphx,nobsx),obs_mult(nsphx,nobsx)
      character*40 a_series(nactx)

c --- step-6: per-action area restriction + scope flags ---
      integer a_areaid(nactx),a_maskslot(nactx)
      integer mask_inarea(ncellx,nmaskx)
      character*40 a_areamask(nactx)
      character*12 a_floorscope(nactx),a_trigscope(nactx)

      character*24 a_name(nactx)
      character*16 a_method(nactx)
      character*12 a_trigger(nactx)
      character*8  a_sex(nactx)
      character*12 a_dispo(nactx)

      common /mgmtdat/ nact,iord,a_herds,a_order,a_enabled,a_months,
     - a_cadence,a_yr0,a_yr1,a_compherd,a_agemin,a_agemax,a_dest,
     - a_firstmon,resetmon,nyr_action,a_trigsize,a_target,
     - a_rate,a_num,a_yfrac,a_cap,a_succ,a_succsd,a_floor,cull_year,
     - a_trigpfg,a_thresh,a_deadband,a_gain,hpop0,
     - floor_mode,max_mode,ifloor_on,imax_on,iapply_obs_floor,
     - iapply_obs_max,floor_total,floor_age,max_val,
     - a_obsslot,obs_rateflag,obs_nyr,obs_yr,obs_num,obs_malep,
     - obs_floor,obs_mult,a_areaid,a_maskslot,mask_inarea
      common /mgmtdatc/ a_name,a_method,a_trigger,a_sex,a_dispo,a_trigvar,
     - a_series,a_areamask,a_floorscope,a_trigscope
