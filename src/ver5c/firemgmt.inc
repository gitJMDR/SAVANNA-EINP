c ===========================================================================
c firemgmt.inc - storage + namelist for the prescribed-fire action engine (F4).
c Included only by firemgmt.f.  The fire analog of the cull management-action
c engine (mgmtact.inc / mgmtaction.f, notes/12): an R-composed &fire_action list
c whose actions ignite IF a weather/fuel PRESCRIPTION (on the model's native weekly
c fuel-moisture/load state) is met within an allowed season, subject to logistical
c constraints, handing off to the ifiremod=4 behaviour path.  Gated by ifiremgmt
c (default 0, /simcon/); off => never reached => byte-identical.  notes/20 §11.
c ===========================================================================

      integer nfactx,nfmaskx
      parameter(nfactx=32,nfmaskx=4)

c --- namelist scalars (one &fire_action read at a time; reset to defaults before
c     each read so the R writer need only emit changed fields) --------------------
      character*24 fname
      character*16 ignite_mode
      character*40 area_mask
      integer area_id,priority,enabled,cadence,year_start,year_end
      integer months(12),weeks(4)
      integer max_per_week,min_interval_weeks,program_ignition_cap
      real fmdead_min,fmdead_max,fueltot_min,cure_min,wind_max
      real target_ha,annual_area_cap,program_area_cap
      real pburnwind,pfbbulk,pburnfmdead

      namelist /fire_action/ fname,area_id,area_mask,months,weeks,
     - year_start,year_end,priority,enabled,cadence,
     - fmdead_min,fmdead_max,fueltot_min,cure_min,wind_max,
     - ignite_mode,target_ha,max_per_week,min_interval_weeks,
     - annual_area_cap,program_area_cap,program_ignition_cap,
     - pburnwind,pfbbulk,pburnfmdead

c --- persistent action list (filled at init, used every weekly step) -----------
c     (numeric in /firemgmtdat/, character in /firemgmtdatc/ - a Fortran COMMON
c      cannot mix character and numeric data in one block)
      integer nfact,ford(nfactx)
      integer f_areaid(nfactx),f_prio(nfactx),f_enab(nfactx)
      integer f_cad(nfactx),f_yr0(nfactx),f_yr1(nfactx)
      integer f_months(12,nfactx),f_weeks(4,nfactx)
      integer f_maxwk(nfactx),f_minint(nfactx),f_progig(nfactx)
      integer f_maskslot(nfactx)
      real f_fmdmin(nfactx),f_fmdmax(nfactx),f_fueltmin(nfactx)
      real f_curmin(nfactx),f_windmax(nfactx),f_targha(nfactx)
      real f_anncap(nfactx),f_progcap(nfactx)
      real f_burnwind(nfactx),f_fbbulk(nfactx),f_burnfmd(nfactx)

c --- per-action area masks (R-generated rasters via mapread; like the cull
c     area_mask).  in-area cell = mask value >= 0.5 ----------------------------
      integer fmask_inarea(ncellx,nfmaskx),nfmask

c --- running logistics state (advanced each weekly step) -----------------------
      integer f_lastwk(nfactx),f_lastyr(nfactx)
      integer f_nigyr(nfactx),f_nigprog(nfactx)
      real f_areayr(nfactx),f_areaprog(nfactx)
      integer iweekabs,iyrlast,nigwk,iwkcur,progig
      real progareayr

      character*24 f_name(nfactx)
      character*16 f_ignmode(nfactx)
      character*40 f_mask(nfactx)

      common /firemgmtdat/ nfact,ford,f_areaid,f_prio,f_enab,f_cad,
     - f_yr0,f_yr1,f_months,f_weeks,f_maxwk,f_minint,f_progig,
     - f_maskslot,f_fmdmin,f_fmdmax,f_fueltmin,f_curmin,f_windmax,
     - f_targha,f_anncap,f_progcap,f_burnwind,f_fbbulk,f_burnfmd,
     - fmask_inarea,nfmask,f_lastwk,f_lastyr,f_nigyr,f_nigprog,
     - f_areayr,f_areaprog,iweekabs,iyrlast,nigwk,iwkcur,progig,
     - progareayr
      common /firemgmtdatc/ f_name,f_ignmode,f_mask
