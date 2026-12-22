      subroutine blockout_init
c ---------------------------------------------------------------------------
c Read blockout.prm (list of output areas of interest) and load each area's
c mask raster into the per-cell membership array inblock(narea,iz).  Count the
c whole-park-equivalent output cells per area (nareasout_blk) using the SAME
c gate the legacy nareasout uses (nstp/=0 .and. maskout==1).  Called once after
c mapdata, only when iblockout=1.
c ---------------------------------------------------------------------------
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar6.inc'
      include 'pathname.inc'
      include 'blockout.inc'

      character*45 maskfn
      character*12 lbl

      if(iomsg.eq.1)write(*,*)'Reading blockout.prm (per-block outputs)'
      open(2,file=adjustl(parmpath//'blockout.prm'))
      read(2,*)nblk
      if(nblk.gt.nblkx)then
        write(*,*)'ERROR: too many output areas in blockout.prm (max ',
     -   nblkx,')'
        stop 1
      end if
      do iz=1,nblk
        read(2,*)lbl,blkmask(iz)
        blklabel(iz)=lbl
      end do
      close(2)
      iblkopen=0

c load each area mask and count its (gated) output cells
      do iz=1,nblk
        maskfn=blkmask(iz)
        call mapread(maskfn)
        nareasout_blk(iz)=0
        do narea=1,nareat
          inblock(narea,iz)=0
          if(rarray(narea).ge.0.5)inblock(narea,iz)=1
          if(inblock(narea,iz).eq.1.and.
     -       nstp(1,narea).ne.0.and.maskout(narea).eq.1)then
            nareasout_blk(iz)=nareasout_blk(iz)+1
          end if
        end do
        write(*,*)' Block-output area ',iz,' = ',blklabel(iz),
     -   '  cells=',nareasout_blk(iz)
      end do

      return
      end


      subroutine blockout_sumsys
c ---------------------------------------------------------------------------
c Per output area, re-sum per-plant-type standing crop (spptbio) and
c accumulate annual offtake (yrspoffw), restricted to that area's cells.
c Mirrors the whole-park path (Sumsys spp pools + Svland spptbio + the
c Sumsys yrspoffw accumulation) so each area reproduces exactly what an
c output-masked run over the same cells would write.  Writes only _blk
c arrays; reads global state read-only.  Called each report step (after
c sumsys), only when iblockout=1.
c ---------------------------------------------------------------------------
      include 'arraysiz.inc'
      include 'sysacc.inc'
      include 'runcon.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'plprm.inc'
      include 'species.inc'
      include 'state.inc'
      include 'csom.inc'
      include 'effnpp.inc'
      include 'vegattr.inc'
      include 'plcellx.inc'
      include 'dectemp.inc'
      include 'blockout.inc'

      do iz=1,nblk

c zero this area's pools (plcellspp_blk is filled by plcells.f, same timing
c as the global plcellspp the whole-park path uses for normalization)
        do nspt=1,nptyp
          spplf_blk(nspt,iz)=0.
          sppwd_blk(nspt,iz)=0.
          sppde_blk(nspt,iz)=0.
          sppcg_blk(nspt,iz)=0.
          sppcglf_blk(nspt,iz)=0.
          spprt_blk(nspt,iz)=0.
        end do
c zero this area's soil C/N pools (Group 2a)
        do l=1,2
          sysmetc_blk(l,iz)=0.
          sysmetn_blk(l,iz)=0.
          sysstrc_blk(l,iz)=0.
          sysstrn_blk(l,iz)=0.
          sysactc_blk(l,iz)=0.
          sysactn_blk(l,iz)=0.
          syscrsc_blk(l,iz)=0.
          syscrsn_blk(l,iz)=0.
        end do
        syssom2c_blk(iz)=0.
        syssom2n_blk(iz)=0.
        syssom3c_blk(iz)=0.
        syssom3n_blk(iz)=0.
        sysminn_blk(iz)=0.
        sysplntn_blk(iz)=0.

c accumulate standing-crop pools (mirror Sumsys.f, ifcout/isbout-gated)
        do narea=1,nareat
          if(inblock(narea,iz).eq.1.and.nstp(1,narea).ne.0.and.
     -       maskout(narea).ne.0)then
            do nsub=1,nsubar
            if(subcvr(nsub,narea).gt.0.)then
            do nfac=1,nfacet
              if((ifcout.eq.0.or.nfac.eq.ifcout).and.
     -           (isbout.eq.0.or.nsub.eq.isbout))then
                nf=nfpnt(nfac,nsub,narea)
                cvrsub=subcvr(nsub,narea)
                if(ifcout.gt.0.or.isbout.gt.0)cvrsub=1
c soil C/N pools per facet (mirror Sumsys.f 69-87), Group 2a
                do l=1,2
                  sysmetc_blk(l,iz)=sysmetc_blk(l,iz)+smetcis(l,nf)*cvrsub
                  sysstrc_blk(l,iz)=sysstrc_blk(l,iz)+sstrcis(l,nf)*cvrsub
                  sysactc_blk(l,iz)=sysactc_blk(l,iz)+ssom1ci(l,nf)*cvrsub
                  syscrsc_blk(l,iz)=syscrsc_blk(l,iz)+scrswdc(l,nf)*cvrsub
                  sysmetn_blk(l,iz)=sysmetn_blk(l,iz)+
     -             smetabe(l,1,nf)*cvrsub
                  sysstrn_blk(l,iz)=sysstrn_blk(l,iz)+
     -             sstruce(l,1,nf)*cvrsub
                  sysactn_blk(l,iz)=sysactn_blk(l,iz)+ssom1e(l,1,nf)*cvrsub
                  syscrsn_blk(l,iz)=syscrsn_blk(l,iz)+
     -             scrswde(l,1,nf)*cvrsub
                end do
c MBC2026 S49 (notes/55): same defect as Sumsys.f:80/86 - unweighted add then a
c whole-accumulator rescale at :145, so cover compounded across facets/subareas.
c Weight at add time like every sibling. Latent: iblockout=0.
                do l=1,3
                  sysminn_blk(iz)=sysminn_blk(iz)+sminerl(l,1,nf)*cvrsub
                end do
                syssom2c_blk(iz)=syssom2c_blk(iz)+ssom2ci(nf)*cvrsub
                syssom2n_blk(iz)=syssom2n_blk(iz)+ssom2e(1,nf)*cvrsub
                syssom3c_blk(iz)=syssom3c_blk(iz)+ssom3ci(nf)*cvrsub
                syssom3n_blk(iz)=syssom3n_blk(iz)+ssom3e(1,nf)*cvrsub
c MBC2026 S49: compounding rescale removed - weighted at add time above.
                do nsp=1,nspmx
                  nspt=nspec(nsp,nf)
                  if(nspt.ne.0)then
                    spplf_blk(nspt,iz)=spplf_blk(nspt,iz)+
     -               gbiom(nsp,nf)*cvrsub
                    sppwd_blk(nspt,iz)=sppwd_blk(nspt,iz)+
     -               wood(nsp,nf)*cvrsub
                    sppde_blk(nspt,iz)=sppde_blk(nspt,iz)+
     -               dedb(nsp,nf)*cvrsub
                    sppcg_blk(nspt,iz)=sppcg_blk(nspt,iz)+
     -               cagw(nsp,nf)*cvrsub
c MBC2026 S49 (notes/55): same defect as Sumsys.f:105 - bare '=' overwrote the
c accumulator and dropped the cover weight. Latent: iblockout=0.
                    sppcglf_blk(nspt,iz)=sppcglf_blk(nspt,iz)+
     -               amin1(gbiom(nsp,nf),
     -               rlfstcag(nspt)*cagw(nsp,nf))*cvrsub
                    spprt_blk(nspt,iz)=spprt_blk(nspt,iz)+
     -               root(nsp,nf)*cvrsub
                    sysplntn_blk(iz)=sysplntn_blk(iz)+
     -               (plantn(nsp,nf)+dedn(nsp,nf))*cvrsub
                  end if
                end do
              end if
            end do
            end if
            end do
          end if
        end do

c monthly FG offtake from RAW syssph_blk (before normalization), mirror Svland
        do nfg=1,3
          syscon_blk(nfg,iz)=0.
        end do
        do nspt=1,nptyp
          syscon_blk(nwdysp(nspt)+1,iz)=syscon_blk(nwdysp(nspt)+1,iz)+
     -     syssph_blk(nspt,iz)
        end do

c normalize pools + offtake by this area's species cell counts
        do nspt=1,nptyp
          if(plcellspp_blk(nspt,iz).gt.0)then
            spplf_blk(nspt,iz)=spplf_blk(nspt,iz)/plcellspp_blk(nspt,iz)
            sppwd_blk(nspt,iz)=sppwd_blk(nspt,iz)/plcellspp_blk(nspt,iz)
            sppde_blk(nspt,iz)=sppde_blk(nspt,iz)/plcellspp_blk(nspt,iz)
            sppcg_blk(nspt,iz)=sppcg_blk(nspt,iz)/plcellspp_blk(nspt,iz)
            syssph_blk(nspt,iz)=syssph_blk(nspt,iz)/
     -       plcellspp_blk(nspt,iz)
            syssap_blk(nspt,iz)=syssap_blk(nspt,iz)/
     -       plcellspp_blk(nspt,iz)
            syssbp_blk(nspt,iz)=syssbp_blk(nspt,iz)/
     -       plcellspp_blk(nspt,iz)
            spprt_blk(nspt,iz)=spprt_blk(nspt,iz)/
     -       plcellspp_blk(nspt,iz)
c MBC2026 S49 (notes/55): same gap as Sumsys.f -- sppcglf_blk was the only pool
c missing from this normalisation block, so it must be divided here now that it
c accumulates (:162). Latent: iblockout=0.
            sppcglf_blk(nspt,iz)=sppcglf_blk(nspt,iz)/
     -       plcellspp_blk(nspt,iz)
          end if
        end do

c per-plant-type standing crop (mirror Svland.f 932-947) + annual offtake
        do nspt=1,nptyp
          if(nwdysp(nspt).eq.0)then
            spptbio_blk(nspt,iz)=spplf_blk(nspt,iz)+sppde_blk(nspt,iz)+
     -       sppwd_blk(nspt,iz)
          else
            if(icagout.eq.1)then
              spptbio_blk(nspt,iz)=sppcg_blk(nspt,iz)
            elseif(icagout.eq.2)then
              spptbio_blk(nspt,iz)=sppcg_blk(nspt,iz)+
     -         sppcglf_blk(nspt,iz)
            else
              spptbio_blk(nspt,iz)=spplf_blk(nspt,iz)+sppde_blk(nspt,iz)+
     -         sppcg_blk(nspt,iz)
            end if
          end if
          yrspoffw_blk(nspt,iz)=yrspoffw_blk(nspt,iz)+syssph_blk(nspt,iz)
          yrspanpp_blk(nspt,iz)=yrspanpp_blk(nspt,iz)+syssap_blk(nspt,iz)
          yrspbnpp_blk(nspt,iz)=yrspbnpp_blk(nspt,iz)+syssbp_blk(nspt,iz)
        end do

c normalize the system-mean flows by this area's cell count, then accumulate
        if(nareasout_blk(iz).gt.0)then
          sysppt_blk(iz)=sysppt_blk(iz)/nareasout_blk(iz)
          syspet_blk(iz)=syspet_blk(iz)/nareasout_blk(iz)
          sysppt3_blk(iz)=sysppt3_blk(iz)/nareasout_blk(iz)
          sysppt12_blk(iz)=sysppt12_blk(iz)/nareasout_blk(iz)
          sysnw_blk(iz)=sysnw_blk(iz)/nareasout_blk(iz)
          sysnwt_blk(iz)=sysnwt_blk(iz)/nareasout_blk(iz)
          do nscn=1,nspcon
            sysconh_blk(nscn,iz)=sysconh_blk(nscn,iz)/nareasout_blk(iz)
          end do
        end if
        yppt_blk(iz)=yppt_blk(iz)+sysppt_blk(iz)
        ypet_blk(iz)=ypet_blk(iz)+syspet_blk(iz)
        do nscn=1,nspcon
          yranimcon_blk(nscn,iz)=yranimcon_blk(nscn,iz)+
     -     sysconh_blk(nscn,iz)
        end do

c functional-group rollups (g/m2 system), mirror Sumsys.f 194-216
        do nfg=1,3
          sysgb_blk(nfg,iz)=0.
          syswd_blk(nfg,iz)=0.
          syscg_blk(nfg,iz)=0.
          sysrt_blk(nfg,iz)=0.
          sysdb_blk(nfg,iz)=0.
          yrfganpp_blk(nfg,iz)=0.
          yrfgbnpp_blk(nfg,iz)=0.
          yrfgoffw_blk(nfg,iz)=0.
        end do
        if(nareasout_blk(iz).gt.0)then
          do nspt=1,nptyp
            nfg=nwdysp(nspt)+1
            pc=plcellspp_blk(nspt,iz)/float(nareasout_blk(iz))
            sysgb_blk(nfg,iz)=sysgb_blk(nfg,iz)+spplf_blk(nspt,iz)*pc
            syswd_blk(nfg,iz)=syswd_blk(nfg,iz)+sppwd_blk(nspt,iz)*pc
            syscg_blk(nfg,iz)=syscg_blk(nfg,iz)+sppcg_blk(nspt,iz)*pc
            sysrt_blk(nfg,iz)=sysrt_blk(nfg,iz)+spprt_blk(nspt,iz)*pc
            sysdb_blk(nfg,iz)=sysdb_blk(nfg,iz)+sppde_blk(nspt,iz)*pc
            yrfganpp_blk(nfg,iz)=yrfganpp_blk(nfg,iz)+
     -       yrspanpp_blk(nspt,iz)*pc
            yrfgbnpp_blk(nfg,iz)=yrfgbnpp_blk(nfg,iz)+
     -       yrspbnpp_blk(nspt,iz)*pc
            yrfgoffw_blk(nfg,iz)=yrfgoffw_blk(nfg,iz)+
     -       yrspoffw_blk(nspt,iz)*pc
          end do
        end if

c normalize soil C/N pools + the 3 N-flow accumulators by cell count (Group 2a)
        if(nareasout_blk(iz).gt.0)then
          do l=1,2
            sysmetc_blk(l,iz)=sysmetc_blk(l,iz)/nareasout_blk(iz)
            sysmetn_blk(l,iz)=sysmetn_blk(l,iz)/nareasout_blk(iz)
            sysstrc_blk(l,iz)=sysstrc_blk(l,iz)/nareasout_blk(iz)
            sysstrn_blk(l,iz)=sysstrn_blk(l,iz)/nareasout_blk(iz)
            sysactc_blk(l,iz)=sysactc_blk(l,iz)/nareasout_blk(iz)
            sysactn_blk(l,iz)=sysactn_blk(l,iz)/nareasout_blk(iz)
            syscrsc_blk(l,iz)=syscrsc_blk(l,iz)/nareasout_blk(iz)
            syscrsn_blk(l,iz)=syscrsn_blk(l,iz)/nareasout_blk(iz)
          end do
          syssom2c_blk(iz)=syssom2c_blk(iz)/nareasout_blk(iz)
          syssom2n_blk(iz)=syssom2n_blk(iz)/nareasout_blk(iz)
          syssom3c_blk(iz)=syssom3c_blk(iz)/nareasout_blk(iz)
          syssom3n_blk(iz)=syssom3n_blk(iz)/nareasout_blk(iz)
          sysminn_blk(iz)=sysminn_blk(iz)/nareasout_blk(iz)
          sysplntn_blk(iz)=sysplntn_blk(iz)/nareasout_blk(iz)
c the 3 N flows are annual accumulators -> snapshot into sys*_blk, don't
c modify the running sum*_blk (mirrors whole-park sumnmin -> sysnmin)
          sysnmin_blk(iz)=sumnmin_blk(iz)/nareasout_blk(iz)
          sysuptkn_blk(iz)=sumuptkn_blk(iz)/nareasout_blk(iz)
          syscmbsn_blk(iz)=sumcmbsn_blk(iz)/nareasout_blk(iz)
        end if

      end do

      return
      end


      subroutine blockout_write
c append one timestep row to each output area's per-block file(s).  Opens the
c files on first call.  Same column layout as the whole-park writer so the
c Phase-3 tidy layer ingests them unchanged (block = filename suffix).
c datestr comes from /runcon/ (set globally each step), as in the whole-park
c writers.
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'pathname.inc'
      include 'names.inc'
      include 'blockout.inc'
      include 'fireprm.inc'
      character*40 fn
      character*17 datech
      character*175 str3a,str3b
      character*6 olabel
      real b1,b2,b3

      str3a='Ppt,AnppHrb,AnppShb,AnppWdy,BnppHrb,BnppShb,'
     -//'BnppWdy,AconHrb,AconShb,AconWdy,MconHrb,MconShb,MconWdy,'
     -//'TotHrb,TotShb,TotWdy'
      str3b='Ppt,LeafHrb,LeafShrb,LeafWdy,StemHrb,StemShrb,'
     -//'StemWdy,CagHrb,CagShb,CagWdy,RootHrb,RootShrb,RootWdy,'
     -//'DeadHrb,DeadShb,DeadWdy,StdCrpHrb,Lf&CAGShb,Lf&CAGWdy'
      olabel='HrbSpp'

      if(iblkopen.eq.0)then
c build the same date header the whole-park writers use (Fileopen.f)
        if(iprweek.ne.1)then
          datech='Month,Year,'
        else
          datech='Month,Week,Year,'
        end if
        if(myrsp.eq.' ')datech='Date,'
        do iz=1,nblk
          fn='biocons_'//trim(adjustl(blklabel(iz)))//'.out'
          open(200+iz,file=adjustl(outpath//fn))
          write(200+iz,501)datech,(plname(nspt),nspt=1,nptyp),
     -     (plname(nspt),nspt=1,nptyp)
          fn='nppcons_'//trim(adjustl(blklabel(iz)))//'.out'
          open(210+iz,file=adjustl(outpath//fn))
          write(210+iz,501)datech,(plname(nspt),nspt=1,nptyp),
     -     (plname(nspt),nspt=1,nptyp)
          fn='biom1_'//trim(adjustl(blklabel(iz)))//'.out'
          open(220+iz,file=adjustl(outpath//fn))
          write(220+iz,138)datech,str3a
          fn='biom2_'//trim(adjustl(blklabel(iz)))//'.out'
          open(230+iz,file=adjustl(outpath//fn))
          write(230+iz,138)datech,str3b
          fn='biom3_'//trim(adjustl(blklabel(iz)))//'.out'
          open(240+iz,file=adjustl(outpath//fn))
          write(240+iz,140)datech,(olabel,n,n=1,nspcon)
          fn='decomp_'//trim(adjustl(blklabel(iz)))//'.out'
          open(250+iz,file=adjustl(outpath//fn))
          write(250+iz,*)datech//'metabc1,metabc2,metabn1,metabn2,'
     -//'strucc1,strucc2,strucn1,strucn2,actvc1,actvc2,actvn1,actvn2'
     -//',som2c,som2n,som3c,som3n'
     -//',crswc1,crswc2,crswn1,crswn2,litrbio'
     -//',sysminn,sysplntn,sysorgn,sysnmin,sysdirabs,sysvoln'
     -//',sysfixn,sysdrnn,sysretrn,sysuptkn'
     -//',syscmbsn,syshbtosl'
          fn='pptsnfire_'//trim(adjustl(blklabel(iz)))//'.out'
          open(260+iz,file=adjustl(outpath//fn))
          write(260+iz,*)datech//'Yppt,SysPpt,SysPet,Ppt3m,Ppt12m,'
     -//'Snodep,SnoWat,Avgcrst,BurnArea,Firenum,FireSize'
          if(ifiremod.eq.4)then
            fn='firediag_'//trim(adjustl(blklabel(iz)))//'.out'
            open(270+iz,file=adjustl(outpath//fn))
            write(270+iz,*)'Month,Week,Year,Nfacets,FuelLoad_gm2,',
     -      'FuelMoist_pct,FlameHt_m,SpreadRate_mmin,',
     -      'FirelineIntensity_kWm,ScorchHt_m,FlameLength_m'
          end if
        end do
        iblkopen=1
      end if
501   format(a17,50(a10,','))
138   format(a17,a175)
140   format(a17,'BiomHrb,BiomShrb,BiomWdy,BiomTot,',7(a6,i2,','))

      do iz=1,nblk
        write(200+iz,1206)datestr,(spptbio_blk(nspt,iz),nspt=1,nptyp),
     -   (yrspoffw_blk(nspt,iz),nspt=1,nptyp)
        write(210+iz,1206)datestr,(yrspanpp_blk(nspt,iz),nspt=1,nptyp),
     -   (yrspoffw_blk(nspt,iz),nspt=1,nptyp)
        write(220+iz,1201)datestr,yppt_blk(iz),
     -   (yrfganpp_blk(n,iz),n=1,3),(yrfgbnpp_blk(n,iz),n=1,3),
     -   (yrfgoffw_blk(n,iz),n=1,3),(syscon_blk(n,iz),n=1,3)
        write(230+iz,1200)datestr,sysppt_blk(iz),
     -   (sysgb_blk(n,iz),n=1,3),(syswd_blk(n,iz),n=1,3),
     -   (syscg_blk(n,iz),n=1,3),(sysrt_blk(n,iz),n=1,3),
     -   (sysdb_blk(n,iz),n=1,3),
     -   sysgb_blk(1,iz)+syswd_blk(1,iz)+sysdb_blk(1,iz),
     -   sysgb_blk(2,iz)+syscg_blk(2,iz),
     -   sysgb_blk(3,iz)+syscg_blk(3,iz)
        b1=sysgb_blk(1,iz)+sysdb_blk(1,iz)+syswd_blk(1,iz)
        b2=sysgb_blk(2,iz)+sysdb_blk(2,iz)+syscg_blk(2,iz)
        b3=sysgb_blk(3,iz)+sysdb_blk(3,iz)+syscg_blk(3,iz)
        if(nspcon.gt.0)then
          write(240+iz,1209)datestr,b1,b2,b3,b1+b2+b3,
     -     (yranimcon_blk(nscn,iz),nscn=1,nspcon)
        else
          write(240+iz,1209)datestr,b1,b2,b3,b1+b2+b3,(0.,i=1,9)
        end if
        write(250+iz,1208)datestr,sysmetc_blk(1,iz),sysmetc_blk(2,iz),
     -   sysmetn_blk(1,iz),sysmetn_blk(2,iz),sysstrc_blk(1,iz),
     -   sysstrc_blk(2,iz),sysstrn_blk(1,iz),sysstrn_blk(2,iz),
     -   sysactc_blk(1,iz),sysactc_blk(2,iz),sysactn_blk(1,iz),
     -   sysactn_blk(2,iz),syssom2c_blk(iz),syssom2n_blk(iz),
     -   syssom3c_blk(iz),syssom3n_blk(iz),syscrsc_blk(1,iz),
     -   syscrsc_blk(2,iz),syscrsn_blk(1,iz),syscrsn_blk(2,iz),
     -   (sysmetc_blk(1,iz)+sysstrc_blk(1,iz))*2.5,
     -   sysminn_blk(iz),sysplntn_blk(iz),
     -   sysmetn_blk(1,iz)+sysmetn_blk(2,iz)+sysstrn_blk(1,iz)+
     -   sysstrn_blk(2,iz)+sysactn_blk(1,iz)+sysactn_blk(2,iz)+
     -   syssom2n_blk(iz)+syssom3n_blk(iz),
     -   sysnmin_blk(iz),0.,0.,0.,0.,0.,sysuptkn_blk(iz),
     -   syscmbsn_blk(iz),0.
        avgc=0.
        if(nareasout_blk(iz).gt.0)avgc=
     -   float(ncrst_blk(iz))/nareasout_blk(iz)
        write(260+iz,1205)datestr,yppt_blk(iz),sysppt_blk(iz),
     -   ypet_blk(iz),syspet_blk(iz),sysppt3_blk(iz),sysppt12_blk(iz),
     -   sysnw_blk(iz),sysnwt_blk(iz),avgc,burnareat_blk(iz)*cellsz,
     -   firenumt_blk(iz),
     -   burnareat_blk(iz)*cellsz/(firenumt_blk(iz)+1.e-6)
c per-step fire accumulators reset after writing (mirror Svland)
        burnareat_blk(iz)=0.
        firenumt_blk(iz)=0.
c F3 inc-2c: per-block firediag.out row (only when the fire-behaviour engine is
c on and this area had a burning facet this step), then reset the accumulators
        if(ifiremod.eq.4)then
          if(fdnfac_blk(iz).gt.0)then
            write(270+iz,8096)datestr,fdnfac_blk(iz),
     -      fdsumload_blk(iz)/fdnfac_blk(iz),
     -      fdsummoist_blk(iz)/fdnfac_blk(iz),
     -      fdsumflame_blk(iz)/fdnfac_blk(iz),
     -      fdsumspread_blk(iz)/fdnfac_blk(iz),
     -      fdsumfli_blk(iz)/fdnfac_blk(iz),
     -      fdsumscorch_blk(iz)/fdnfac_blk(iz),
     -      fdsumflen_blk(iz)/fdnfac_blk(iz)
          end if
          fdsumload_blk(iz)=0.
          fdsummoist_blk(iz)=0.
          fdsumflame_blk(iz)=0.
          fdsumspread_blk(iz)=0.
          fdsumfli_blk(iz)=0.
          fdsumscorch_blk(iz)=0.
          fdsumflen_blk(iz)=0.
          fdnfac_blk(iz)=0
        end if
      end do
1206  format(a9,',',50(f8.2,','))
c MBC2026 A-16 (notes/158, M-299): decomp_<block>.out, 33 values with no comma
c after the last, as decomp.out (Svland.f format 1208); was 33(f10.3,',')
1208  format(a9,',',32(f10.3,','),f10.3)
1205  format(a9,',',4(f6.1,','),5(f6.1,','),f7.1,',',f10.1,',',
     -  f7.2,',',40(f5.0,','))
1200  format(a9,',',f5.1,',',3(f7.2,','),3(f7.1,','),3(f6.1,','),
     -  3(f7.1,','),3(f6.1,','),3(f6.1,','))
1201  format(a9,',',12(f7.1,','),f7.1)
1209  format(a9,',',4(f6.1,','),12(f6.2,','))
8096  format(a9,',',i5,',',7(f10.3,','))

      return
      end
