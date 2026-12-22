c ===========================================================================
c blockout.inc - storage for the per-block (area-of-interest) output engine.
c Reports the whole-park system/vegetation .out aggregates ALSO broken down by
c an arbitrary, user-defined list of areas (e.g. Elk Island North vs South
c blocks), while leaving the existing whole-park outputs unchanged.
c Gated by iblockout (simcon namelist): iblockout=0 => no per-block files and
c the run is byte-identical to legacy.  Areas are defined in blockout.prm as a
c list of mask rasters (label + maskfile), read at init via mapread; a cell
c belongs to an area where its mask value >= 0.5 (same rule as the mgmt-engine
c area_mask).  Areas may be disjoint (a partition, e.g. N/S) or overlapping.
c Included by Init.f (for the iblockout namelist var) and blockout.f.
c See notes/blockoutput_session_prompt.md and notes/00.
c ===========================================================================

      integer nblkx
      parameter(nblkx=8)

c --- control flag (member of the /simcon/ namelist) + active area count ------
      integer iblockout,nblk

c --- per-area definition (filled by blockout_init) --------------------------
c     inblock(narea,iz) = 1 if cell narea is geographically in area iz (raw
c     mask membership; the legacy nstp/maskout/maskrun gates are applied at
c     each accumulation site, exactly as in the whole-park code).
      integer inblock(ncellx,nblkx)
      integer nareasout_blk(nblkx)

      common /blkout/ iblockout,nblk,inblock,nareasout_blk

c --- area labels + mask filenames (character data in a separate COMMON) ------
      character*12 blklabel(nblkx)
      character*40 blkmask(nblkx)

      common /blkoutc/ blklabel,blkmask

c --- step-2: per-area biocons storage (per plant type) -----------------------
c     re-summed from state by blockout_sumsys; reconciles to the whole-park
c     biocons.out when the areas partition the masked cells.
      integer plcellspp_blk(nsptx,nblkx),iblkopen
      real spplf_blk(nsptx,nblkx),sppde_blk(nsptx,nblkx)
      real sppwd_blk(nsptx,nblkx),sppcg_blk(nsptx,nblkx)
      real sppcglf_blk(nsptx,nblkx),spptbio_blk(nsptx,nblkx)
      real syssph_blk(nsptx,nblkx),yrspoffw_blk(nsptx,nblkx)

      common /blkres/ plcellspp_blk,iblkopen,spplf_blk,sppde_blk,
     - sppwd_blk,sppcg_blk,sppcglf_blk,spptbio_blk,syssph_blk,
     - yrspoffw_blk

c --- step-3a: per-area nppcons storage (annual NPP per plant type) -----------
      real syssap_blk(nsptx,nblkx),yrspanpp_blk(nsptx,nblkx)

      common /blkres3a/ syssap_blk,yrspanpp_blk

c --- step-3b: per-area biom1/2/3 storage (functional-group / system level) ---
      real syssbp_blk(nsptx,nblkx),yrspbnpp_blk(nsptx,nblkx)
      real spprt_blk(nsptx,nblkx)
      real sysconh_blk(nsphx,nblkx),yranimcon_blk(nsphx,nblkx)
      real sysppt_blk(nblkx),yppt_blk(nblkx)
      real sysgb_blk(3,nblkx),syswd_blk(3,nblkx),syscg_blk(3,nblkx)
      real sysrt_blk(3,nblkx),sysdb_blk(3,nblkx)
      real yrfganpp_blk(3,nblkx),yrfgbnpp_blk(3,nblkx)
      real yrfgoffw_blk(3,nblkx),syscon_blk(3,nblkx)

      common /blkres3b/ syssbp_blk,yrspbnpp_blk,spprt_blk,sysconh_blk,
     - yranimcon_blk,sysppt_blk,yppt_blk,sysgb_blk,syswd_blk,syscg_blk,
     - sysrt_blk,sysdb_blk,yrfganpp_blk,yrfgbnpp_blk,yrfgoffw_blk,
     - syscon_blk

c --- step-2a (Group 2): per-area decomp.out storage (soil C/N pools + flows) -
      real sysmetc_blk(2,nblkx),sysmetn_blk(2,nblkx)
      real sysstrc_blk(2,nblkx),sysstrn_blk(2,nblkx)
      real sysactc_blk(2,nblkx),sysactn_blk(2,nblkx)
      real syscrsc_blk(2,nblkx),syscrsn_blk(2,nblkx)
      real syssom2c_blk(nblkx),syssom2n_blk(nblkx)
      real syssom3c_blk(nblkx),syssom3n_blk(nblkx)
      real sysminn_blk(nblkx),sysplntn_blk(nblkx)
      real sumnmin_blk(nblkx),sumuptkn_blk(nblkx),sumcmbsn_blk(nblkx)
      real sysnmin_blk(nblkx),sysuptkn_blk(nblkx),syscmbsn_blk(nblkx)

      common /blkres2a/ sysmetc_blk,sysmetn_blk,sysstrc_blk,sysstrn_blk,
     - sysactc_blk,sysactn_blk,syscrsc_blk,syscrsn_blk,syssom2c_blk,
     - syssom2n_blk,syssom3c_blk,syssom3n_blk,sysminn_blk,sysplntn_blk,
     - sumnmin_blk,sumuptkn_blk,sumcmbsn_blk,
     - sysnmin_blk,sysuptkn_blk,syscmbsn_blk

c --- step-2b (Group 2): per-area pptsnfire.out storage (weather/snow/fire) ---
      real syspet_blk(nblkx),ypet_blk(nblkx)
      real sysppt3_blk(nblkx),sysppt12_blk(nblkx)
      real sysnw_blk(nblkx),sysnwt_blk(nblkx)
      integer ncrst_blk(nblkx)
      real burnareat_blk(nblkx),firenumt_blk(nblkx)

      common /blkres2b/ syspet_blk,ypet_blk,sysppt3_blk,sysppt12_blk,
     - sysnw_blk,sysnwt_blk,ncrst_blk,burnareat_blk,firenumt_blk

c --- F3 inc-2c: per-area firediag.out storage (means over each area's burning
c     facets; gated by iblockout=1 .and. ifiremod=4) ----------------------------
      real fdsumload_blk(nblkx),fdsummoist_blk(nblkx),fdsumflame_blk(nblkx)
      real fdsumspread_blk(nblkx),fdsumfli_blk(nblkx),fdsumscorch_blk(nblkx)
      real fdsumflen_blk(nblkx)
      integer fdnfac_blk(nblkx)

      common /blkresfd/ fdsumload_blk,fdsummoist_blk,fdsumflame_blk,
     - fdsumspread_blk,fdsumfli_blk,fdsumscorch_blk,fdsumflen_blk,fdnfac_blk
