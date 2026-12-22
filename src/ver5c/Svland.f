      subroutine svland
c Savanna Landscape Model main routine

c -The landscape is divided into grid-cells
c -Within each cell there are "subareas"
c    representing landscape or catena position such as zones of
c    runoff and runon.
c -"Facets" or "patch types" within subareas represent mean processes for a veg type
c    within a subarea, where veg types are herbaceous, shrubby, or wooded.
c -Within each subarea there is a herbaceous or non-wooded facet (facet 1)
c    where there is dominance by non-woody non-shrubby plants.
c -There is a wooded facet (facet 2)
c -  and an an "overstory shrub" facet  (facet 3)
c -Shrubs may also exist in the wooded facet as an understory species.
c -The woody population model simulates establishment on each
c    subarea and increases in cover due to tree or shrub growth.
c -If woody plants get established and grow, their cover increases
c    on the subarea.
c -When woody or non-understory shrubby plants die,
c    the wooded cover is transferred to non-wooded (herbaceous)
c    cover on the subarea.
c -Subareas correspond to physical properties of the habitat.
c -Subarea cover is static, facet cover is dynamic.

      include 'arraysiz.inc'
      include 'ENBWK.INC'
      include 'SNWIK.INC'
      include 'OVDRW.INC'
c MBC2026 A-13 (notes/153): carbon ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'slprm.inc'
      include 'state.inc'
      include 'statec.inc'
      include 'stateh.inc'
      include 'runcon.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'grdvar4.inc'
      include 'encroach.inc'
      include 'grdvar5.inc'
      include 'grdvar7.inc'
      include 'grdvar9.inc'
      include 'templit.inc'
      include 'tvars.inc'
      include 'paccum.inc'
      include 'cvars.inc'
      include 'cndprm.inc'
      include 'grdvar6.inc'
      include 'fireburn.inc'
      include 'imgmx.inc'
      include 'csom.inc'
      include 'faccum.inc'
      include 'treegr.inc'
      include 'plprm.inc'
      include 'species.inc'
      include 'snwprm.inc'
      include 'snowdep.inc'
      include 'cdiscnt.inc'
      include 'sysacc.inc'
      include 'ndvigr.inc'
      include 'watrfl.inc'
      include 'effnpp.inc'
      include 'sppmix.inc'
      include 'hayuse.inc'
      include 'pathname.inc'
      include 'wdprm.inc'
      include 'intercep.inc'
      include 'laindx.inc'
      include 'statew.inc'
      include 'popagev.inc' 
      include 'landhydr.inc'
      include 'vegattr.inc'
      include 'vegmgmt.inc'
      include 'wcvspp.inc'
      include 'plcellx.inc'
      include 'filenam.inc'
      include 'fuelmoist.inc'
      include 'pptwk.inc'
      include 'flameht.inc'
      include 'fireprm.inc'
      include 'mgmtutil.inc'
      include 'blockout.inc'
      include 'firediag.inc'
c MBC2026 C-13 (notes/218): which pools a format-2 state file restored
      include 'statesvx.inc'
c MBC2026 C-24 (notes/252): each cell's own soil water, for the fire
      include 'firesoilw.inc'

      common /accumkill/prbb(npsizx,nsptx),
     -prbk(npsizx,nsptx),prtk(npsizx,nsptx),numkk(6,nsppx),
     -wdykill(npsizx,nsptx,nsphx),
     -wdyfell(npsizx,nsptx,nsphx)
      real prbbx(6),prbkx(6),prtkx(6)
      real totwdykill(nsptx)
c H-9 candidate B: a block's scheduled fire already counted this week
      integer nfcntb9(nblkx)

      common/antime/itimdietpatc,itimdistrib,itimconsume,itimenbudgt


c     common/subhabv/isubhabitat,subhab(ncellx),subhabmap
c     integer (kind=1) subhab
c     character*20 subhabmap
      character*9 infile9
      character*600 recbuf

      common/watsup/wsuplt,wdemt
      common/pscsavg/psrtavg,cs1avg,csavg,pscsnum,wueavg,
     -pstotavg,rmaintavg,rgrowthavg,exudeavg,totnppavg,
     -totnppavg2,efftavg,effwavg,effnavg,efflavg
      common /diagsv/leafagediag,plncdiag,plfnbdiag,
     -actvbncdiag,wtrlvldiag,wtrlvltopdiag
      real leafagediag
      real fordigs(nsphx),forintk(nsphx),formete(nsphx),enuseme(nsphx)
      real ebalrpr(nsphx)
      real zed(10)
      integer mndy(12)
      real spptbio(nsptx),sppbiopk(nsptx)
      real fgtbio(3),fgbiopk(3)
      real tstnd(3),avgcond(nsphx)
      real biosv(nsppx)
      real wtblsv(3)
      real basewatout(20),strmannout(20)

      integer ncellstrmout(20)
      data mndy/31,28,31,30,31,30,31,31,30,31,30,31/
      data zed/10*0./
 
 
      if(imgmon(month).eq.1)then
        nimgsv=nimgsv+1
      end if

      if(mtime.eq.mstrt)then
        sppbiopk=0
        fgbiopk=0
        avgcond=0
        strmannout=0
        sumnmin=0.
        sumdirabs=0.
        sumvoln=0.  
        sumfixn=0.
        sumdrn=0.
        sumretrn=0.
        sumuptkn=0.
        sumcmbsn=0.
        sumhbtosl=0.
        if(iblockout.eq.1)sumnmin_blk=0.
        if(iblockout.eq.1)sumuptkn_blk=0.
        if(iblockout.eq.1)sumcmbsn_blk=0.
        pptimg=0

        prbb=0
        prbk=0
        prtk=0
        numkk=0
        wdykill=0
        wdyfell=0

      end if
 
      dtmn=float(mndy(month))/float(ndtmn)
 
 
c zero monthly system level sums - this code is once per month
c      syspet=0.
c MBC2021 comment out next line
c      sysppt=0.
c MBC2026 (notes/63 7.1): sysnw/sysppt3/sysppt12 (+ _blk twins) were zeroed HERE,
c once per month, but they are accumulated over cells AND divided by nareasout at
c :987-990 on EVERY print step. With the shipped iprweek=1 that is four prints a
c month, so weeks 2-4 re-add the domain sum on top of an already-divided value and
c the reported mean converges to M*(1+1/(N-1)) -- a high bias of 1/(nareasout-1),
c measured 1/676 = 0.15% at 500 m. They belong with the other print-step
c accumulators (ncrst/sysnwt/sysppt/syspet), which are already zeroed in the print
c block; moved there. Output-only: these three are read nowhere but the system.out
c write at :1131 (the per-cell STATE pools ppt3m/ppt12m are untouched).
c
c NOT fixed here, still open as D-120: with iprweek=0 the print fires only at
c ntim=4, so sysppt/syspet report the LAST WEEK of each month as if it were the
c month -- a 4x understatement that also propagates into yppt/ypet at :992-993.
c Correcting that needs accumulation on every sub-timestep rather than only on
c print steps, i.e. a restructure of the per-cell loop, for a path this deck does
c not use.

      firenumt=0

c zero animal energy balance calculator for system per month
      ebalcurr=0
 
 
c for all grid-cells
      do narea=1,nareat
        if(nstp(1,narea).gt.0)then
c calculate 3-month and 12-month old precipitation pools, not in weekly loop here
          ppt3m(narea)=ppt3m(narea)+ppt(narea)-ppt3m(narea)/3
          ppt12m(narea)=ppt12m(narea)+ppt(narea)-ppt12m(narea)/12
        end if
      end do  

c programmed snow crust events - check if one occurs this month
c not used when random weather is running
      if(iprogcrust.eq.1.and.iranw.eq.0)then
        icrustevent=0
        if(month.eq.moncrust(ncrustevent).and.
     -     nyear.eq.nyrcrust(ncrustevent))then
          icrustevent=1
        end if
      end if

     
c begin time steps within month (weekly)

      do 1 ntim=1,ndtmn
     
        if(nareas.gt.1000)then
          if(iomsg.eq.0)then
c            if(ntim.eq.1)then
c              write(*,*)
c              write(*,1001)ntim
1001          format(' Week ',i2)
               write(*,*)
c            else
              write(*,1002)ntim
1002          format('+',19x,i2)

c            end if
          else
            write(*,1001)ntim
          end if
        end if

        if(myrsp.eq.' ')then
          date=float(nyear)+float(month)/12.
          write(unit=infile9,fmt=301)date
301       format(f9.2)
        else
          if(iprweek.eq.0)then
            write(unit=infile9,fmt=303)month,myrsp,nyear
          else
            write(unit=infile9,fmt=302)month,myrsp,ntim,myrsp,nyear
          end if  
302       format(i2,a1,i1,a1,i4)
303       format(i2,a1,i4)
        end if
        datestr=infile9

c reset species sums - these vars are in sumsys and trsysout which are called weekly 
c and in code below near where sumsys is called, so reset weekly
        syssap=0.
        syssbp=0.
        sysscg=0
        syssph=0.
        syssphcag=0
        if(iblockout.eq.1)syssph_blk=0.
        if(iblockout.eq.1)syssap_blk=0.
        if(iblockout.eq.1)syssbp_blk=0.
        sysconh=0.
        if(iblockout.eq.1)sysconh_blk=0.
        sysconcagh=0
        wcvrsp=0


c zero cumulative animal weight changes for whole system per dt
        delwtdt=0.
c D-1 (print only): zero the weekly enbudwk.out arrays (ENBWK.INC)
        ebwk=0.
        cwkwt=0.
        effsatwk=0.
c D-4 (print only): zero the weekly snowintk.out sums (SNWIK.INC)
        snkwk=0.
c D-8 (print only): zero the weekly overdraw.out sums (OVDRW.INC)
        ovdg=0.d0
        ovdn=0
        ovdnf=0


c if weekly reading of population data
        if(ipopin.eq.3.and.nspcon.gt.0)then
          n=sum(ipopfix)
          if(n.gt.0)then
            call popread(0)
          end if
        end if

c calculate herbivore distribution at landscape or regional scale
c This must be outside the area loop!
        if(nspcon.gt.0)then
c         call timer(ntime1)
          call distrib(0,ntim,0)
c         call timer(ntime2)
c         itimdistrib=itimdistrib+(ntime2-ntime1)          
        end if

c for a sub habitat, recalculate distribution within it
c       if(isubhabitat.eq.1)then
c         call distrib(0,ntim,1)
c       end if


c random number used for synchronous snow crusting
        rndcrst=rand(0)


c determine precip amounts for each grid cell for the dt (week)
c and per storm, based on precip for the month
        do narea=1,nareat
          if(nstp(1,narea).gt.0)then
            call pptevent(ntim,narea,ppt(narea))
          end if
        end do

c zero runoff, drainage arrays
        runvolband=0
        runfrmsnk=0
        drnvolband=0

c redistribute windblown snow on the landscape- this will alter pptdt and pptst
        if(iredissnow.eq.1)then
          call snowredist
        elseif(iredissnow.eq.2)then
          call snowmodif
        end if


 


c D-53: snapshot standing tree canopy cover for the gated clonal-spread term,
c so Wdestab reads a start-of-step, iteration-order-independent neighbour cover.
c D-157: shcv0 is the shrub-facet analogue, filled in the same loop under the
c same gate. shcancvr is the SHRUB-FACET pool (Woodycvr.f:83, nfac=3 only) --
c not ushcancvr, the understory-shrub pool on the tree facet.
      if(iencroach.eq.1)then
        do nae=1,nareat
          do nse=1,nsubar
            trcv0(nse,nae)=trcancvr(nse,nae)
            shcv0(nse,nae)=shcancvr(nse,nae)
          end do
        end do
      end if

c loop over areas or grid-cells

        do 10 narea=1,nareat
          if(nstp(1,narea).eq.0)go to 10



c determine if detailed (diagnostic) output for this area,
c flag idiagaccum=1 and ncel if so
          idiagaccum=0.
          ncel=0
          do n=1,ndiagt
            if(narea.eq.nadiag(n))then
              idiagaccum=1
              ncel=n
            end if
          end do


c determine woody size classes
          call wdszcl(narea)

c calculate lais for all patches on the gridcell
          call wdalloc2(narea)
          call laipatch(narea)

c radiation reduction factors under canopies
          call surfrad(narea)

c local weather - except precip interpolation which is done from mainprog     
          call weather(narea,ntim)

c water submodel
          if(lgc_on.ne.0)call lgcopn(19,narea,1,0)
          call water(narea,ntim)
          if(lgc_on.ne.0)call lgccls(19)


          if(nspcon.gt.0)then

c zero herbivory accumulator array - hrbcon(nscn,nsp,nfac,nsub)
            hrbcon=0.
            cagcon=0.
c zero accumulator arrays by animal spp. eg. tcons(nscn)
            tcons=0.
            tconsd=0.
            tconsn=0.

c zero metab energy intake rate sums for this grid-cell
            tmetsum=0

c find forage of each plant spp. avail each animal species 
c on all the patches in the grid-cell
            call snowbury(narea) 
            call avlfor(narea)

c distribute herbivory effort/density among patches
c and forages in this grid-cell 
c           call timer(ntime1)
            call dietpatch(narea,ntim)
c           call timer(ntime2)
c           itimdietpatc=itimdietpatc+(ntime2-ntime1)          


c functional response for gridcell
            call funcresp

          end if



c fuel moisture model 
          if(ifiremod.eq.4)then
c initialize 
c MBC2026 C-13 (notes/218): not when a format-2 state file restored them
            if(mtime.eq.mstrt.and.ntim.eq.1.and.isvxfm.eq.0)then
              nstrm=nstrmdt(narea) 
              call fuelmoistinit(relh(month),temper,nstrm,
     -         fm100(narea),fm1000(narea))
            end if
c convert number types
            nstrm=nstrmdt(narea) 
            tmi=thornth_mi(narea)
            pptwk=pptdt(narea)
c call
            call fuelmoisture(tmi,pptwk,tmx,tmn,cldsite,
     -       eair,dayln,nstrm,fm1,fm10,fm100(narea),
     -       fm1000(narea))
c H-9 candidate D (F13, R-380): keep this cell's own 1 h and 10 h values
            fm1c(narea)=fm1
            fm10c(narea)=fm10

          end if 




c begin big loop over subareas and facets

          do 2 nsub=1,nsubar
          if(subcvr(nsub,narea).gt.0.)then
            nst=nstp(nsub,narea)
            nveg=vegtype(nsub,narea)
            cvrsub=subcvr(nsub,narea)
            
          do 3 nfac=1,nfacet
            nf=nfpnt(nfac,nsub,narea)
            cvrfct=cvrloc(nfac,nsub,narea)
            cvr=cvrfac(nfac,nsub,narea)

 
c zero flows to/from plants, all species this location
            call zflows(nspmx,nlay,ifiref)

c water table
            if(lgc_on.ne.0)call lgcopn(20,narea,nsub,nf)
            if(iwtable.eq.1)then
c  this adds residual water at field capacity as water table recedes
              if(ntim.eq.1)then
                ml=month-1
                if(ml.eq.0)ml=12
                call watrtabl(ml,nf,nfac,nsub,narea,nldiag)
                do l=1,3
                  wtblsv(l)=wtblfr(l,nfac,nsub)
                end do
                call watrtabl(month,nf,nfac,nsub,narea,nldiag)
                do l=1,3
                  if(wtblfr(l,nfac,nsub).lt.wtblsv(l))then
                    resid=(wtblsv(l)-wtblfr(l,nfac,nsub))*
     -                (fcap(l,nst)-swatr(l,nf))
                    if(resid.gt.0.)swatr(l,nf)=swatr(l,nf)+resid
                    if(lgc_onw.ne.0.and.resid.gt.0.)
     -                call lgcb(lgc_wwta+l-1,resid,nf)
                  end if
                end do
              else
                call watrtabl(month,nf,nfac,nsub,narea,nldiag)
              end if
            else
              do l=1,3
                wtblwt(l,nfac,nsub)=0 
                wtblfr(l,nfac,nsub)=0
              end do
            end if
            if(lgc_on.ne.0)call lgccls(20)
c MBC2026 C-24 (notes/252): swtravg, wtblwt and wtblfr have no cell
c index and the fire step runs after this cell loop, so keep this cell's
c own values of layers 1-2, as producer reads them below, for
c fuelmoistall (firesoilw.inc)
            do lfsw=1,2
              firesw(lfsw,nfac,nsub,narea)=swtravg(nsub,nfac,lfsw)
              firewtw(lfsw,nfac,nsub,narea)=wtblwt(lfsw,nfac,nsub)
              firewtf(lfsw,nfac,nsub,narea)=wtblfr(lfsw,nfac,nsub)
            end do

            shgr=0.
            sdgr=0.
            blgr=0.


c soil temperature
            call soiltemp(nf,cvrfct)

c water effects on plants
            call watereffects(nf,nfac,nsub,narea)

c calculate wood/(wood+root) and leaf/wood ratios
c note - assumes facets 2,3 are the wooded facets
c wdalloc must be called before ptmpvars, finds pfinert,pfinewd
            if(nfac.ge.2.or.nfac.eq.3)then
              do nsp=1,nspmx
                nspt=nspec(nsp,nf)
                if(nspt.ne.0)then
                  if(nwdysp(nspt).ne.0)then
                    call wdalloc(nspt,nsp,nf,nfac,nsub)
                  end if
                end if
              end do  
            end if


c calculate plant N:C ratios etc
            if(lgc_on.ne.0)call lgcopn(14,narea,nsub,nf)
            call ptmpvars(nf,0)
            if(lgc_on.ne.0)call lgccls(14)


c call herbivore intake (consumer) routine
            if(nspcon.gt.0)then
c             call timer(ntime1)
              if(lgc_on.ne.0)call lgcopn(1,narea,nsub,nf)
              call consume(0,nf,nfac,nsub,narea)
              if(lgc_on.ne.0)call lgccls(1)
c             call timer(ntime2)
c             itimconsume=itimconsume+(ntime2-ntime1)          
            end if

c call biomass production and N budget models
            if(lgc_on.ne.0)call lgcopn(2,narea,nsub,nf)
            call producer(nf,nfac,nsub,narea,ntim)
            if(lgc_on.ne.0)call lgccls(2)


c call after producer due to use of wc(nsp), wtblspp(), twupl() uptkrt()
            if(lgc_on.ne.0)call lgcopn(13,narea,nsub,nf)
            call pnuptake(nfac,nsub,narea,nf,nspmx,nlay,dtmn,nst,nldiag,
     -         month,initcomp)
            if(lgc_on.ne.0)call lgccls(13)

c ---------------------------------------------------------------------
c grid-cell and system level flow accumulators

c pett is mm/d
c MBC2021 comment out 3 lines
c            if(maskout(narea).eq.1)then
c              syspet=syspet+pett*dtmn*cvrfct
c            end if

            do nsp=1,nspmx

              nspt=nspec(nsp,nf)

              if(nspt.ne.0)then

                if(maskout(narea).eq.1)then

                  anp=(shgr(nsp)+flgr(nsp)+grinrt(nsp))*cvrsub
                  syssap(nspt)=syssap(nspt)+anp
                  bnp=(blgr(nsp)-grinrt(nsp))*cvrsub
                  if(lgc_onc.ne.0)call lgcbg(lgc_ranpp,anp,nf,nspt)
                  if(lgc_onc.ne.0)call lgcbg(lgc_rbnpp,bnp,nf,nspt)
                  syssbp(nspt)=syssbp(nspt)+bnp
                  sysscg(nspt)=sysscg(nspt)+grcag(nsp)*cvrsub

                  con=0.
                  concag=0
                  do nscn=1,nspcon
                    sysconh(nscn)=sysconh(nscn)+
     -               hrbcon(nscn,nsp,nfac,nsub)*cvrsub
                    sysconcagh(nscn)=sysconcagh(nscn)+
     -               cagcon(nscn,nsp,nfac,nsub)*cvrsub
                    con=con+hrbcon(nscn,nsp,nfac,nsub)*cvrsub
                    concag=concag+cagcon(nscn,nsp,nfac,nsub)*cvrsub
                  end do


                  syssph(nspt)=syssph(nspt)+con
                  syssphcag(nspt)=syssphcag(nspt)+concag
                  if(iblockout.eq.1)then
                    do izb=1,nblk
                      if(inblock(narea,izb).eq.1)then
                        syssph_blk(nspt,izb)=syssph_blk(nspt,izb)+con
                        syssap_blk(nspt,izb)=syssap_blk(nspt,izb)+anp
                        syssbp_blk(nspt,izb)=syssbp_blk(nspt,izb)+bnp
                        do nscn=1,nspcon
                          sysconh_blk(nscn,izb)=sysconh_blk(nscn,izb)+
     -                     hrbcon(nscn,nsp,nfac,nsub)*cvrsub
                        end do
                      end if
                    end do
                  end if

c need to compute for anppimg,hrbvimg below
                else
                  anp=(shgr(nsp)+flgr(nsp)+grinrt(nsp))*cvrsub
                  con=0.
                  do nscn=1,nspcon
                    con=con+hrbcon(nscn,nsp,nfac,nsub)*cvrsub
                  end do

                end if

c               sum either accross all animal spp., or a select one
c               save as kg/ha *10 (g/m2*100)
                if(ncout.eq.0)then
                  xcon=con*100.
c                 if less than .01 g/m2 but >0, save for output purposes
                  if(xcon.gt.0..and.xcon.lt.1.)xcon=1.
                  hrbvimg(nsp,narea)=hrbvimg(nsp,narea)+nint(xcon)
                else
                  consp=hrbcon(ncout,nsp,nfac,nsub)*cvrsub *100.
                  if(consp.gt.0..and.consp.lt.1.)consp=1
                  hrbvimg(nsp,narea)=hrbvimg(nsp,narea)+nint(consp)
                end if

c               sum kg/ha ANPP
                xanp=anp*10.
                xtot=float(anppimg(nsp,narea))+xanp
                if(xtot.le.32768.)then
                  anppimg(nsp,narea)=nint(xtot)
                end if


              end if

            end do

c plant population models
  
c herbaceous germination and establishment 
            if(lgc_on.ne.0)call lgcopn(3,narea,nsub,nf)
             call hrbshoot(nf,nfac,nveg,cvr)
            if(lgc_on.ne.0)call lgccls(3)

c woody germination/establishment
c need to call in facet loop to for avlwat here
c no need to call if no woody plants (1 facet)
            if(nfacet.gt.1)then
              if(lgc_on.ne.0)call lgcopn(4,narea,nsub,nf)
              call wdestab(nfac,nsub,narea,ntim)
              if(lgc_on.ne.0)call lgccls(4)
            end if

c tree/shrub pop model
            if(nfac.ge.2)then
              if(lgc_on.ne.0)call lgcopn(5,narea,nsub,nf)
              call treepop(nf,nfac,nsub,narea,ntim)
              if(lgc_on.ne.0)call lgccls(5)
            end if

c D-53: at a cold start (no statesv), a previously-treeless cell colonised by clonal
c spread has facet cover cvr=0 - cvr/cvrfct were fetched at loop top (~411) before
c establishment, and woodycvr's .005 floor is not applied until end of step. The
c downstream density/decomp/N routines (bupdate, decomp, nleach) would then divide the
c newly-established woody biomass by a ~0 facet cover -> overflow/NaN cascade. Recompute
c the cell's woody cover now so cvr/cvrfct are consistent with the new population. Gated
c by iencroach (off-state byte-identical) and cvr<1e-4, which is only ever true at a
c cold-start step-1 treeless cell - every already-covered cell (cvr>=.005 from a prior
c woodycvr, incl. all warm-start runs) is left untouched.
            if(iencroach.eq.1.and.nfac.ge.2.and.cvr.lt.1.e-4)then
              if(lgc_on.ne.0)call lgcopn(11,narea,nsub,0)
              call woodycvr(nsub,narea)
              if(lgc_on.ne.0)call lgccls(11)
              cvr=cvrfac(nfac,nsub,narea)
              cvrfct=cvrloc(nfac,nsub,narea)
            end if

c decomp
            if(lgc_on.ne.0)call lgcopn(6,narea,nsub,0)
            call decomp(nf,nsub,nfac,narea,nveg,cvrfct)
            if(lgc_on.ne.0)call lgccls(6)


c plant biomass and all N vars are updated (incl. herbivory)
            if(lgc_on.ne.0)call lgcopn(7,narea,nsub,nf)
            call bupdate(nf,nfac,nsub,narea,ntim)
            if(lgc_on.ne.0)call lgccls(7)
            if(lgc_on.ne.0)call lgcopn(8,narea,nsub,nf)
            call nupdate(nf,nfac,nsub,narea,ntim)
            if(lgc_on.ne.0)call lgccls(8)

c call for output purposes to report values at end of time step
            if(lgc_on.ne.0)call lgcopn(14,narea,nsub,nf)
            call ptmpvars(nf,0)
            if(lgc_on.ne.0)call lgccls(14)

c call here, after ptmpvars
            if(lgc_on.ne.0)call lgcopn(15,narea,nsub,nf)
            call excesspn(nf)
            if(lgc_on.ne.0)call lgccls(15)

c soil water update
            if(lgc_on.ne.0)call lgcopn(16,narea,nsub,nf)
            call swupdate(nf,nsub,nfac,narea)
            if(lgc_on.ne.0)call lgccls(16)

c sum total facet transpiration
            atransp(nsub,nfac)=0
            do nsp=1,nspmx
              if(nspec(nsp,nf).gt.0)then
                do l=1,3
                  atransp(nsub,nfac)=atransp(nsub,nfac)+twupl(nsp,l)
                end do
              end if
            end do
                  

c N leaching - must call after swupdate
            if(lgc_on.ne.0)call lgcopn(17,narea,nsub,nf)
            call nleach(nf,nsub,nfac,narea,cvr)
            if(lgc_on.ne.0)call lgccls(17)

c cutting
            if(ivegmgmt.ge.1)then
              if(lgc_on.ne.0)call lgcopn(9,narea,nsub,nf)
              call vegmgmt(narea,nsub,nfac,nf,3,0.)
              if(lgc_on.ne.0)call lgccls(9)
            end if



c call accumulator routine if this is a selected diagn cell
c or if accumulating by veg types
            if(ivegacc.eq.0)then
              if(idiagaccum.eq.1)then
                call accum(ncel,narea,nsub,nfac,nf)
              end if
            else
              nveg=vegtype(nsub,narea)
              call accum(nveg,narea,nsub,nfac,nf)
            end if


c Runtime diagnostic output for selected grid-cell
c This has to be in the facet loop since some of the variables are
c only indexed to species, not facet
c For now, only the single facet (nldiag)
c here we are taking the average values of cs and cs1a over the month (ie over 4 weeks)
            if(nf.eq.nldiag)then
              psrtavg=psrtavg+psrta(nspdiag)
              cs1avg=cs1avg+cs1a(nspdiag)
              csavg=csavg+cs(nspdiag)
              wueavg=wueavg+wue(nspdiag)
              pstotavg=pstotavg+pstotdt(nspdiag)
              rmaintavg=rmaintavg+rmaint(nspdiag)
              rgrowthavg=rgrowthavg+rgrowth(nspdiag)
              exudeavg=exudeavg+exudec(nspdiag)
              effnavg=effnavg+efnp(nspdiag)
              efftavg=efftavg+eftp(nspdiag)
              effwavg=effwavg+efwp(nspdiag)
              efflavg=efflavg+eflp(nspdiag)
              pscsnum=pscsnum+1
c and save values for diag species
              leafagediag=leafage(nspdiag)
              plncdiag=plnc(nspdiag)
              plfnbdiag=plfnb(nspdiag)
              actvbncdiag=actvbnc(nspdiag)
              wtrlvldiag=wtrlvl(nspdiag)
              wtrlvltopdiag=wtrlvltop(nspdiag)

            end if
            if((iprweek.eq.0.and.ntim.eq.ndtmn).or.
     -       iprweek.eq.1)then
              ipr=1
            else
              ipr=0
            end if
            if(idiagaccum.eq.1.and.ipr.eq.1)then
              if(nf.eq.nldiag.and.iprmon.eq.dtpmon)then
                call diagnflw(nf,nfac,nsub,narea)
                call diagnout(ncel,narea)
              end if
            end if


c write to val*.out files - validation output 
c only if a non-spatial run
c biomass mid-month, snowater end of month
            if(ntim.eq.2.and.nareat.eq.1)then
              call valdata(1,nsub,nfac,narea,nf)
            end if
            if(ntim.eq.4.and.nareat.eq.1)then
              call valdata(2,nsub,nfac,narea,nf)
            end if
 
3         continue
c end facet loop



          end if
2         continue

          if(lgc_on.ne.0)call lgcopn(18,narea,1,0)
          call diffusemin(narea)
          if(lgc_on.ne.0)call lgccls(18)

c end subarea loop



c calculate mean snow depth and density in whole grid-cell (cm)
c for animal energy balance and distribution
c this must be out of the facet loop above since enbudg called there
          snwdp(narea)=0
          do nsub=1,nsubar
            if(subcvr(nsub,narea).gt.0.)then
              do nfac=1,nfacet
                nf=nfpnt(nfac,nsub,narea)
                snwdp(narea)=snwdp(narea)+
     -          snodep(nsub,nfac)*cvrloc(nfac,nsub,narea)
              end do
            end if
          end do
          if(isnowden.eq.1)then
            x=snwdp(narea)
            snwdn=snodenmon(month)*alint(x,sdnswe,4)
          else
            snwdn=alint(tave,sdntmp,2)
          endif


c sum water flows over selected output hydro units
          nunit=nhydunit(narea)
          if(nunit.gt.0)then
            if(istrmout(nunit).gt.0)then
              call hunitsum(istrmout(nunit),narea)
            end if
          end if

c calculate energy balance of animals
c if past the starting month for the population models
          if(mtime.ge.mstrtp)then
            do nscn=1,nspcon
              if(hpop(nscn,narea).gt.0)then
c               call timer(ntime1)
                call enbudgt(0,nscn,narea)
c               call timer(ntime2)
c               itimenbudgt=itimenbudgt+(ntime2-ntime1)          
              end if
            end do  
          end if

c calculate mean ME intake rate by cell for habitat selection
c convert MJ/kg/d to KJ/kg/d and store in integer array
          do nscn=1,nspcon
            x=tmetsum(nscn,1)/(tmetsum(nscn,2)+1.e-6) * 1000
            metabintk(nscn,narea)=x
          end do


c calculate new  tree and shrub covers
c continuous fine-scale increases and decreases in cover 
c   largely represent plants retaking same ground that was just lost
          do nsub=1,nsubar
            if(subcvr(nsub,narea).gt.0.)Then
              ocv0=1.-wdcvr(nsub,narea)-shcvr(nsub,narea)
              wcv0=wdcvr(nsub,narea)
              scv0=shcvr(nsub,narea)
              if(lgc_on.ne.0)call lgcopn(11,narea,nsub,0)
              call woodycvr(nsub,narea)
              if(lgc_on.ne.0)call lgccls(11)
   
              ocv1=1.-wdcvr(nsub,narea)-shcvr(nsub,narea)
              wcv1=wdcvr(nsub,narea)
              scv1=shcvr(nsub,narea)

c MBC2021 this is causing a constant accumulation of N, 
c not really needed for gradual changes, need new approach           
c              call summass(nsub,narea,1,ocv1,scv1,wcv1)
c              call smasscon(nsub,narea,ocv0,ocv1,wcv0,wcv1,scv0,
c     -             scv1)

c MBC2021 this is causing a negative value for ssom3e
c              call summass(nsub,narea,2,ocv1,scv1,wcv1)



c debug code - next line is for checking that mass balance is kept
c             if(narea.eq.nadiag(1))then
c               call summass(nsub,narea,3,ocv1,scv1,wcv1)
c             end if
 
            end if
          end do

 
c accumulate woody cover by species for output here, in the grid loop
          if(maskout(narea).eq.1)then
            do nsub=1,nsubar
            do nfac=2,nfacet
              nf=nfpnt(nfac,nsub,narea)
              do nsp=1,nspmx
                nspt=nspec(nsp,nf)
                if(nspt.gt.0)then
                  if(nwdysp(nspt).gt.0)then
                    wcvrsp(1,nspt)=wcvrsp(1,nspt)+cancovsp(nspt)
                    wcvrsp(2,nspt)=wcvrsp(2,nspt)+1.
                  end if
                end if
              end do
            end do
            end do
          end if

c         sum precip
          if(ntim.eq.ndtmn)then
            pptimg(narea)=pptimg(narea)+nint(ppt(narea))
          end if


c Runtime diagnostic report output for selected grid-cell at end of month
c only if not accumulating by veg type
          if(ivegacc.eq.0)then
            if(ntim.eq.ndtmn.and.mreport(month).eq.1.and.ncel.gt.0)then
              call report(ncel,narea)
              call treerep(ncel,narea)
            end if
          end if



c end of area (grid-cell) loop, also branched here if cell was masked
10      continue




c calculate weights and condition indices of herds over whole system
c the delwtdt was zeroed at start of week loop, and has accumulated over
c all grid-cells
        if(nspcon.gt.0)then
          call condindx
c D-1 (print only): one row per herd to enbudwk.out (unit 151, ENBWK.INC):
c the week's prpop-weighted means of the ENBUDGT.F terms (sum / weight sum,
c 0 when the weight sum is 0), effsat, and the condindx scalars. The sums are
c divided in place; they are zeroed again at the start of the next week.
          do iebwk=1,nspcon
            webwk=ebwk(1,iebwk)
            do jebwk=2,nebwkf
              if(webwk.gt.0.)then
                ebwk(jebwk,iebwk)=ebwk(jebwk,iebwk)/webwk
              else
                ebwk(jebwk,iebwk)=0.
              end if
            end do
            write(151,9151)nyear,month,ntim,iebwk,
     -       (ebwk(jebwk,iebwk),jebwk=1,nebwkf),effsatwk(iebwk),
     -       (cwkwt(jebwk,iebwk),jebwk=1,ncwkwt)
          end do
9151      format(i5,3(',',i3),31(',',es14.6))
c D-4 (print only): one row per herd to snowintk.out (unit 152, SNWIK.INC):
c herbaceous then browse, the week's booked intake, by snow-depth class,
c intake-weighted means of depth, effs and buried share (sum / intake, 0
c when intake is 0), snow-limited intake, and foraging presence popfac by
c class and in total; then total intake. The means are divided in place;
c the sums are zeroed again at the start of the next week.
          do iwsnk=1,nspcon
            do jwsnk=1,2
              wwsnk=snkwk(1,jwsnk,iwsnk)
              do kwsnk=11,13
                if(wwsnk.gt.0.)then
                  snkwk(kwsnk,jwsnk,iwsnk)=snkwk(kwsnk,jwsnk,iwsnk)/wwsnk
                else
                  snkwk(kwsnk,jwsnk,iwsnk)=0.
                end if
              end do
            end do
            write(152,9152)nyear,month,ntim,iwsnk,
     -       ((snkwk(kwsnk,jwsnk,iwsnk),kwsnk=1,nsnkwk),jwsnk=1,2),
     -       snkwk(1,1,iwsnk)+snkwk(1,2,iwsnk)
          end do
9152      format(i5,3(',',i3),49(',',es14.6))
        end if
c D-8 (print only): one row per plant type to overdraw.out (unit 153,
c OVDRW.INC): facets counted, then for each pool (green, dead, wood, current
c annual growth) rem, exc, flr, flrh, pre, wst in grams and the counts of
c facets with rem, exc, flr, pre above zero. Zeroed at the next week's start.
        do iov=1,nptyp
          write(153,9153)nyear,month,ntim,iov,ovdnf(iov),
     -     ((ovdg(jov,kov,iov),jov=1,novq),
     -      (ovdn(jov,kov,iov),jov=1,novn),kov=1,4)
        end do
9153    format(i5,3(',',i3),',',i9,4(6(',',es16.8),4(',',i9)))


c streamflow
        call streamflow(ntim)

c landscape water redistribution
        if(iredisrunoff.eq.1)then
          if(lgc_onw.ne.0)call lgcwro
          call rediswater
          if(lgc_onw.ne.0)call lgcwrc
        end if



c fire 

c map/schedule approach -  if fire flag is on (this is a fire month) and the map cell has a fire on it
        if(ifirespread.eq.1)then
c H-9 candidate B (F11, R-719): count the scheduled fire once in its week,
c not once per scheduled cell; one fire map is read per month (Mainprog.f
c 783-811), so a fire week holds one scheduled fire
          nfcnt9=0
          do izb=1,nblk
            nfcntb9(izb)=0
          end do
          do narea=1,nareat
            if(nstp(1,narea).ne.0)then
              if(ifire.eq.1.and.nfsevr(narea).gt.0)then
c MBC2026 S52 (notes/60): nfire-1 assumes the scheduled-fire path, where
c Mainprog.f:643 has already incremented nfire past the fire that just
c burned. Under annual recurring fires (iannfire=1, mapprm nfires=-1)
c Mainprog.f:646 RESETS nfire to 1, so this read index 0 -- out of bounds.
c Index 1 is the single annual entry. Latent: the deck ships nfires=15.
                nfw=max0(nfire-1,1)
                if(ntim.eq.nfweek(nfw))then
                  if(nfcnt9.eq.0)firenumt=firenumt+1
                  nfcnt9=1
                  if(iblockout.eq.1)then
                    do izb=1,nblk
                      if(inblock(narea,izb).eq.1.and.nfcntb9(izb).eq.0)
     -                 then
                        firenumt_blk(izb)=firenumt_blk(izb)+1
                        nfcntb9(izb)=1
                      end if
                    end do
                  end if
                  if(ifiremod.eq.4)then
                    call fuelmoistall(narea,1)
                  end if
                  call fireresp(0,narea)
                end if
              end if 
            end if
          end do
        end if           

c spread model - fuelmoistall and fireresp will be called from within firespread
        if(ifiref.eq.1.and.ifirespread.eq.2)then
          do narea=1,nareat
            if(nstp(1,narea).ne.0)then
              call firespread(narea)
            end if
          end do
        end if

c F4: prescribed-fire action engine (gated; ifiremgmt=0 => never called, so the
c off-state is byte-identical).  Evaluated each weekly sub-step (ntim): ignites
c each unit whose prescription is met via the existing fuelmoistall/fireresp path.
        if(ifiremgmt.eq.1)call firemgmt(0,ntim)
c MBC2026 A-13 (notes/153): carbon ledger, end of the weekly step (output only)
        if(lgc_on.ne.0)call lgcstp(ntim)


c output system level dynamics


        iprint=0
        if(iprweek.eq.0)then
          if(ntim.eq.4)then
            if(iprmon.eq.dtpmon)then
              iprint=1
            end if
          end if
        else
          iprint=1
        end if

c monthly flow accumulators must be done every time a print occurs

        if(iprint.eq.1)then

          ncrst=0
          sysnwt=0.
c MBC2021 next 2 lines
          sysppt=0.
          syspet=0.
c MBC2026 (notes/63 7.1): moved here from :157-163, where they were zeroed once a
c MONTH while being accumulated-and-divided on every PRINT step. See the note there.
          sysnw=0.
          sysppt3=0.
          sysppt12=0.
          if(iblockout.eq.1)then
            sysppt_blk=0.
            syspet_blk=0.
            sysnwt_blk=0.
            ncrst_blk=0
            sysnw_blk=0.
            sysppt3_blk=0.
            sysppt12_blk=0.
          end if
          do narea=1,nareat
            if(nstp(1,narea).gt.0.and.maskout(narea).eq.1)then
c MBC 2021 use pptdt not ppt, otherwise if weekly output then adding ppt 4 times/mo
c              sysppt=sysppt+ppt(narea)
              sysppt=sysppt+pptdt(narea)
c MBC 2021 next line - pett is mm/d
              syspet=syspet+pettcell(narea)*dtmn
              sysppt3=sysppt3+ppt3m(narea)
              sysppt12=sysppt12+ppt12m(narea)
              sysnw=sysnw+snwdp(narea)
              if(iblockout.eq.1)then
                do izb=1,nblk
                  if(inblock(narea,izb).eq.1)then
                    sysppt_blk(izb)=sysppt_blk(izb)+pptdt(narea)
                    syspet_blk(izb)=syspet_blk(izb)+pettcell(narea)*dtmn
                    sysppt3_blk(izb)=sysppt3_blk(izb)+ppt3m(narea)
                    sysppt12_blk(izb)=sysppt12_blk(izb)+ppt12m(narea)
                    sysnw_blk(izb)=sysnw_blk(izb)+snwdp(narea)
                  end if
                end do
              end if
              ncrst=ncrst+ncrust(narea)
              if(iblockout.eq.1)then
                do izb=1,nblk
                  if(inblock(narea,izb).eq.1)ncrst_blk(izb)=
     -             ncrst_blk(izb)+ncrust(narea)
                end do
              end if
              do nsub=1,nsubar
                do nfac=1,nfacet
                  nf=nfpnt(nfac,nsub,narea)
                  sysnwt=sysnwt+snowat(nf)*cvrloc(nfac,nsub,narea)
                  if(iblockout.eq.1)then
                    do izb=1,nblk
                      if(inblock(narea,izb).eq.1)sysnwt_blk(izb)=
     -                 sysnwt_blk(izb)+snowat(nf)*cvrloc(nfac,nsub,narea)
                    end do
                  end if
                end do
              end do
            end if
          end do
          avgcrst=float(ncrst)/nareasout
          sysppt=sysppt/nareasout
          sysppt3=sysppt3/nareasout
          sysppt12=sysppt12/nareasout
          syspet=syspet/nareasout
          sysnw=sysnw/nareasout
          sysnwt=sysnwt/nareasout
          yppt=yppt+sysppt
          ypet=ypet+syspet
          sysnmin=sumnmin/nareasout
          sysdirabs=sumdirabs/nareasout
          sysvoln=sumvoln/nareasout
          sysfixn=sumfixn/nareasout
          sysdrnn=sumdrn/nareasout
          sysretrn=sumretrn/nareasout
          sysuptkn=sumuptkn/nareasout
          syscmbsn=sumcmbsn/nareasout
          syshbtosl=sumhbtosl/nareasout 

c monthly offtake by animal species, mean condition
          do nscn=1,nspcon
            sysconh(nscn)=sysconh(nscn)/nareasout
            avgcond(nscn)=avgcond(nscn)+cond(nscn)
          end do  

 
c monthly offtake by plant funct. group
          syscon=0.
          do nspt=1,nptyp
            nfg=nwdysp(nspt)+1
            syscon(nfg)=syscon(nfg)+syssph(nspt)
          end do  
 

          do nscn=1,nspcon
            yranimcon(nscn)=yranimcon(nscn)+sysconh(nscn)
          end do
 
 
          call trsysout


c system sums and means
          call sumsys

c calculate running peak biomass by species and func. group
          fgtbio=0
          do nspt=1,nptyp
            if(nwdysp(nspt).eq.0)then
              spptbio(nspt)=spplf(nspt)+sppde(nspt)+sppwd(nspt)
            else
              if(icagout.eq.1)then
                spptbio(nspt)=sppcg(nspt)
              elseif(icagout.eq.2)Then
                spptbio(nspt)=sppcg(nspt)+sppcglf(nspt)
              else
                spptbio(nspt)=spplf(nspt)+sppde(nspt)+sppcg(nspt)
              end if
            end if
            sppbiopk(nspt)=amax1(sppbiopk(nspt),spptbio(nspt))
            nfg=nwdysp(nspt)+1
            fgtbio(nfg)=fgtbio(nfg)+spptbio(nspt)
          end do
          do nfg=1,3
            fgbiopk(nfg)=amax1(fgbiopk(nfg),fgtbio(nfg))
          end do

c per-block (area-of-interest) re-summation, if enabled
          if(iblockout.eq.1)call blockout_sumsys

c management-action engine (step 4): snapshot current per-plant-type standing
c crop for the 'forage' state trigger.  Write-only to /mgmtutil/.
          do nspt=1,nptyp
            biocurr(nspt)=spptbio(nspt)
          end do

        end if
c end if flow accumulator block

c print block
        if(iprint.eq.1)then
      
c output animal conditions etc to enbudgt.out
          if(nspcon.gt.0)then
            do i=1,nspcon
             do k=2,14
               frout(k,i)=frout(k,i)/(frout(1,i)+1.e-6)
             end do
            end do
            do i=1,nspcon
              fordigs(i)=tintk(4,i)/(tintk(2,i)+1.e-6)
              forintk(i)=frout(2,i) * 100. 
              formete(i)=fmekgt(1,i)/(fmekgt(3,i)+1.e-6)
              enuseme(i)=fmekgt(2,i)/(fmekgt(3,i)+1.e-6)
c MBC2026 A-6 (notes/140, M-458): Ebalr printed ebalcurr(3,i), which is zeroed
c at the top of the month and formed only after the weekly loop (below), so it
c was always 0. Print the month-to-date intake/requirement ratio instead, by
c the same expression, into a print-only array: on the month's last step it is
c the value popdage reads. ebalcurr itself is not touched here.
              if(ebalcurr(2,i).gt.0)then
                ebalrpr(i)=ebalcurr(1,i)/ebalcurr(2,i)
              else
                ebalrpr(i)=0
              end if
            end do
            write(10,1202)datestr,(cond(i),congestav(i),ebalrpr(i),
     -       enuseme(i),formete(i),i=1,nspcon)
            write(22,1211)datestr,(forintk(i),fordigs(i),frout(3,i),
     -       frout(6,i),frout(11,i),frout(12,i),frout(13,i),frout(14,i),
     -       i=1,nspcon)
            write(81,1212)datestr,(frout(7,i),frout(8,i),frout(9,i),
     -       frout(10,i),i=1,nspcon)
            frout=0.
            fmekgt=0

1202        format(a9,',',10(5(f5.3,',')))
1211        format(a9,',',20(f5.2,',',f5.3,',',f7.2,',',f4.2,',',
     -      4(f4.2,',')))
1212        format(a9,',',40(f7.2,','))
          end if
 
c write to biom1.out - yearly functional group accumulators
c  and monthly functional group offtake
c MBC2026 A-5 (notes/139): the record is formatted into recbuf first. A value too
c wide for f7.1 prints as asterisks (syscon(1) at 100 m); the record is then
c rewritten with f9.1 fields (biom1.out is comma-delimited), and if a field still
c overflows the run stops with status 1. A record that fits is written as before.
          write(recbuf,1201)datestr,yppt,yrfganpp(1),yrfganpp(2),
     -    yrfganpp(3),yrfgbnpp(1),yrfgbnpp(2),yrfgbnpp(3),yrfgoffw(1),
     -    yrfgoffw(2),yrfgoffw(3),syscon(1),syscon(2),syscon(3)
          if(index(recbuf,'*').gt.0)then
            write(recbuf,1221)datestr,yppt,yrfganpp(1),yrfganpp(2),
     -      yrfganpp(3),yrfgbnpp(1),yrfgbnpp(2),yrfgbnpp(3),yrfgoffw(1),
     -      yrfgoffw(2),yrfgoffw(3),syscon(1),syscon(2),syscon(3)
            if(index(recbuf,'*').gt.0)then
              write(*,*)'ERROR: a biom1.out field overflows f9.1 at ',
     -         datestr
              write(*,*)trim(recbuf)
              stop 1
            end if
          end if
          write(12,'(a)')trim(recbuf)

c write to biom2.out - biomass sums
          tstnd(1)=sysgb(1)+syswd(1)+sysdb(1)
          tstnd(2)=sysgb(2)+syscg(2)
          tstnd(3)=sysgb(3)+syscg(3)
          write(13,1200)datestr,
     -    sysppt,
     -    sysgb(1),sysgb(2),sysgb(3),
     -    syswd(1),syswd(2),syswd(3),
     -    syscg(1),syscg(2),syscg(3),
     -    sysrt(1),sysrt(2),sysrt(3),
     -    sysdb(1),sysdb(2),sysdb(3),
     -    tstnd(1),tstnd(2),tstnd(3)
c write to biom3.out
          biom1=sysgb(1)+sysdb(1)+syswd(1)
          biom2=sysgb(2)+sysdb(2)+syscg(2)
          biom3=sysgb(3)+sysdb(3)+syscg(3)
          biomt=biom1+biom2+biom3
          if(nspcon.gt.0)then
            write(14,1209)datestr,biom1,biom2,biom3,biomt,
     -      (yranimcon(nscn),nscn=1,nspcon)
          else
            write(14,1209)datestr,biom1,biom2,biom3,biomt,
     -      (zed(i),i=1,9)
          end if
c burn area, fire number
          burnareat=burnareat*cellsz
          firesize=burnareat/(firenumt+1.e-6)
c write to pptsnfire.out
          write(19,1205)datestr,yppt,sysppt,ypet,syspet,
     -    sysppt3,sysppt12,sysnw,sysnwt,avgcrst,burnareat,firenumt,
     -    firesize

          firenumt=0
          burnareat=0

c F3: fire-behaviour diagnostics (gated by ifiremod=4). Write per-fire-step
c system means over burning facets, then reset the accumulators.
          if(ifiremod.eq.4)then
            if(fdnfac.gt.0)then
              write(95,8095)datestr,fdnfac,fdsumload/fdnfac,
     -        fdsummoist/fdnfac,fdsumflame/fdnfac,fdsumspread/fdnfac,
     -        fdsumfli/fdnfac,fdsumscorch/fdnfac,fdsumflen/fdnfac
8095          format(a9,',',i5,',',7(f10.3,','))
            end if
            fdsumload=0.
            fdsummoist=0.
            fdsumflame=0.
            fdsumspread=0.
            fdsumfli=0.
            fdsumscorch=0.
            fdsumflen=0.
            fdnfac=0
          end if

c write to decomp.out
          syslitbio=(sysmetc(1)+sysstrc(1))*2.5 
c MBC2026 A-6 (notes/140, M-306): organic N in litter + SOM only (header sysorgn)
          systotn=sysmetn(1)+sysmetn(2)+sysstrn(1)+sysstrn(2)+sysactn(1)
     -    +sysactn(2)+syssom2n+syssom3n
          write(76,1208)datestr,sysmetc(1),sysmetc(2),
     -     sysmetn(1),sysmetn(2),sysstrc(1),sysstrc(2),sysstrn(1),
     -     sysstrn(2),sysactc(1),sysactc(2),sysactn(1),sysactn(2),
     -     syssom2c,syssom2n,syssom3c,syssom3n,
     -     syscrsc(1),syscrsc(2),syscrsn(1),syscrsn(2),
     -     syslitbio,sysminn,sysplntn,systotn,
     -     sysnmin,sysdirabs,sysvoln,sysfixn,sysdrnn,sysretrn,sysuptkn,
     -     syscmbsn,syshbtosl




c write to species*.out etc files
         
          write(51,1207)datestr,(spplf(nspt),sppwd(nspt),sppde(nspt),
     -     spprt(nspt),sppcrw(nspt),sppcw(nspt),sppcr(nspt),spprp(nspt),
     -     sppsd(nspt),sppfr(nspt),sppnl(nspt),nspt=1,4)

          write(52,1207)datestr,(spplf(nspt),sppwd(nspt),sppde(nspt),
     -     spprt(nspt),sppcrw(nspt),sppcw(nspt),sppcr(nspt),spprp(nspt),
     -     sppsd(nspt),sppfr(nspt),sppnl(nspt),nspt=5,8)

          write(53,1207)datestr,(spplf(nspt),sppwd(nspt),sppde(nspt),
     -     spprt(nspt),sppcrw(nspt),sppcw(nspt),sppcr(nspt),spprp(nspt),
     -     sppsd(nspt),sppfr(nspt),sppnl(nspt),nspt=9,12)

          write(54,1207)datestr,(spplf(nspt),sppwd(nspt),sppde(nspt),
     -     spprt(nspt),sppcrw(nspt),sppcw(nspt),sppcr(nspt),spprp(nspt),
     -     sppsd(nspt),sppfr(nspt),sppnl(nspt),nspt=13,16)

          write(55,1207)datestr,(spplf(nspt),sppwd(nspt),sppde(nspt),
     -     spprt(nspt),sppcrw(nspt),sppcw(nspt),sppcr(nspt),spprp(nspt),
     -     sppsd(nspt),sppfr(nspt),sppnl(nspt),nspt=17,20)

          write(56,1207)datestr,(spplf(nspt),sppwd(nspt),sppde(nspt),
     -     spprt(nspt),sppcrw(nspt),sppcw(nspt),sppcr(nspt),spprp(nspt),
     -     sppsd(nspt),sppfr(nspt),sppnl(nspt),nspt=21,24)




c write to biocons.out
          write(72,1206)datestr,(spptbio(nspt),nspt=1,nptyp),
     -    (yrspoffw(nspt),nspt=1,nptyp)
          if(iblockout.eq.1)call blockout_write

c write to nppcons.out
          write(73,1206)datestr,(yrspanpp(nspt),nspt=1,nptyp),
     -    (yrspoffw(nspt),nspt=1,nptyp)


c-----------------------------------------------------------
c special outputs to verify kill response to proportion browsed for Kruger elephants or ElkIsland beaver

          if(maccum(month).eq.1.and.ntim.eq.4)then


            do nsp=1,nspmx

              do n=1,6
                if(numkk(n,nsp).gt.0)then
c proportions browsed and killed summed in consume routine - convert to percents
                  prbbx(n)=prbb(n,nsp)/numkk(n,nsp) *100.
                  prbkx(n)=prbk(n,nsp)/numkk(n,nsp) *100.
                  prtkx(n)=prtk(n,nsp)/numkk(n,nsp) *100.
                else
                  prbbx(n)=0
                  prbkx(n)=0
                  prtkx(n)=0
                end if
              end do


c write to prtreekill.out - only woodies
c Elk Island woody species are 4-10
              if(nsp.ge.4.and.nsp.le.10)then

c percent of leaf, or leaf+CAG , or wood tissues browsed
                write(97,3901)month,nyear,nsp,(prbbx(n),n=1,6)
3901            format(i2,2x,i4,2x,i2,2x,'prbrowsed   ',6(f6.3,2x))


c percent of plants killed
                write(97,3900)month,nyear,nsp,(prtkx(n),n=1,6) 
3900            format(i2,2x,i4,2x,i2,2x,'prplantkill ',6(f6.3,2x))


c percent of branches killed
                write(97,3903)month,nyear,nsp,(prbkx(n),n=1,6) 
3903            format(i2,2x,i4,2x,i2,2x,'prbrnchkill ',6(f6.3,2x))

        
c percent of plants plus branches killed
                write(97,3904)month,nyear,nsp,(prtkx(n)+prbkx(n),n=1,6)
3904            format(i2,2x,i4,2x,i2,2x,'totkill     ',6(f6.3,2x))


c total # plants killed

c for Kruger, elephants only (nscn =6)
c               nscn=6
c for Elk Island, north or south beavers only (either nscn=9 or 10)
c to prtreekill.out on unit 97
                nscn=9
c               nscn=10



                write(97,3902)month,nyear,nsp,
     -          (wdykill(n,nsp,nscn),n=1,6)
3902            format(i2,2x,i4,2x,i2,2x,'wdykill ' ,6(f9.0,2x))

                write(97,3908)month,nyear,nsp,
     -          (wdyfell(n,nsp,nscn),n=1,6)
3908            format(i2,2x,i4,2x,i2,2x,'wdyfell ' ,6(f9.0,2x))

                totwdykill(nsp)=0.
                do n=1,6
                   totwdykill(nsp)=totwdykill(nsp)+wdykill(n,nsp,nscn)
                end do

                write(98,3910)month,nyear,nsp,
     -          (wdykill(n,nsp,nscn),n=1,6),totwdykill(nsp)
3910            format(i2,2x,i4,2x,i2,2x,'wdykill ' ,7(f9.0,2x))


              end if

            end do

c reset accumulators
            prbb=0
            prbk=0
            prtk=0
            numkk=0
            wdykill=0
       

c end the ntime=4 condition
          end if

c------------------------------------------------------------------------


c special workshop output
          if(month.eq.moncellsv.and.iruncells.eq.1)then
            do narea=1,nareat
              biosv=0
              if(nstp(1,narea).gt.0)then
                do nsp=1,nspmx
                  do nsub=1,nsubar
                    cvrsub=subcvr(nsub,narea)
                    do nfac=1,nfacet
  
                      nf=nfpnt(nfac,nsub,narea)
                      nspt=nspec(nsp,nf)
                      if(nspt.gt.0)then
                        if(nwdysp(nspt).eq.0)then
                          biosv(nsp)=biosv(nsp)+
     -                    (gbiom(nsp,nf)+dedb(nsp,nf)+wood(nsp,nf))
     -                    *cvrsub
                        else
                          if(icagout.eq.1)then
                            biosv(nsp)=biosv(nsp)+cagw(nsp,nf)*cvrsub
                          elseif(icagout.eq.2)Then
                            clf=amin1(gbiom(nsp,nf),
     -                       rlfstcag(nspt)*cagw(nsp,nf))
                            biosv(nsp)=biosv(nsp)+
     -                       (clf+dedb(nsp,nf)+cagw(nsp,nf))*cvrsub
                          else
                            biosv(nsp)=biosv(nsp)+(gbiom(nsp,nf)+
     -                       dedb(nsp,nf)+cagw(nsp,nf))*cvrsub
                          end if
                        end if
                      end if
                    end do
                  end do
                end do
                write(82,8206)datestr,narea,vegtype(1,narea),
     -           trcancvr(1,narea),shcancvr(1,narea),
     -           wdcvr(1,narea),shcvr(1,narea),(biosv(nsp),nsp=1,nspmx)
8206            format(a9,',',i4,',',i3,',',4(f5.3,','),24(f8.2,','))
              end if
            end do
          end if

c (removed a redundant duplicate write(13) here - biom2.out was being written
c  twice per report step; the canonical writer is in the biom1/2/3 block above)

1200      format(a9,',',f5.1,',',3(f7.2,','),3(f7.1,','),3(f6.1,','),
     -    3(f7.1,','),3(f6.1,','),3(f6.1,','))
1201      format(a9,',',12(f7.1,','),f7.1)
1221      format(a9,',',12(f9.1,','),f9.1)
1209      format(a9,',',4(f6.1,','),12(f6.2,','))
1205      format(a9,',',4(f6.1,','),5(f6.1,','),f7.1,',',f10.1,',',
     -    f7.2,','40(f5.0,','))
1206      format(a9,',',50(f8.2,','))
1207      format(a9,',',44(f9.3,','))
c MBC2026 A-16 (notes/158, M-299): decomp.out, 33 values with no comma after
c the last (was 33(f10.3,','), a trailing comma: one field more than the header)
1208      format(a9,',',32(f10.3,','),f10.3)



c end print block (if iprint=1)
        end if

c save image outputs
        if(imgmon(month).eq.1)then
          if(imgweek.eq.1.or.(imgweek.eq.0.and.ntim.eq.4))then
            if(imgsav.eq.1)call imagesv1(ntim)
            if(nfgimg.eq.1)call imagesv2(ntim)
c output fire map
            if(imgfire.eq.1)call imagesv4(ntim)
c F3 inc-2d: per-cell fireline-intensity map (only with the fire-behaviour model)
            if(imgfire.eq.1.and.ifiremod.eq.4)call imagesv6(ntim)
          end if
        end if

c reset fire to 0, accumulates over time since last output
c if weekly, reset every week, even if skipping months
        if(imgfire.eq.1)then
          if(imgweek.eq.1.or.(imgweek.eq.0.and.ntim.eq.4))then
            flamehtcell=0
            flicell=0
          end if
        end if

c fill in masked areas on image5
        if(imgplnt.eq.1.and.imgmon(month).eq.1)then
           do narea=1,nareat
             if(nstp(1,narea).eq.0)then
               call imagesv5(narea,ntim,1,4,-999,-999,-999,-999)
             end if
           end do
        end if
               


 
c end of within-month loop
 
1     continue



c begin system-wide procedures for month

c move plant cohorts at end of year

      if(month.eq.12)then
        call plcohort
      end if

c advance crust event number
      if(icrustevent.eq.1)then
        ncrustevent=ncrustevent+1
      end if


      if(nspcon.gt.0)then
        do nscn=1,nspcon

c herd condition increase by supplemental feeding (instantaneous) 
c increase body weight by percentage of body weight
          if(hayfl(nscn).eq.1)then
            if(haymon(nscn,month).eq.1)then
              cwtkg(nscn)=cwtkg(nscn) + cwtkg(nscn)*hay(nscn)
            end if      
          end if

c short-term energy balance ratio for month-long period
         if(ebalcurr(2,nscn).gt.0)then 
            ebalcurr(3,nscn)=ebalcurr(1,nscn)/ebalcurr(2,nscn)
          else
            ebalcurr(3,nscn)=0
          end if

        end do  
      end if

      if(ndvigrn.eq.1)then
        if(lgc_oncn.ne.0)call lgcndv(1)
        if(nyear.eq.ndvy1.and.month.ge.ndvm1)call ndviread
        if(nyear.eq.ndvy2.and.month.le.ndvm2)call ndviread
        if(nyear.gt.ndvy1.and.nyear.lt.ndvy2)call ndviread
        if(lgc_oncn.ne.0)call lgcndv(2)
      end if

c special output - annual NPP and precip
      icellout=1
      if(maccum(month).eq.1.and.icellout.eq.1)then
        do narea=1,nareat
          if(nstp(1,narea).ne.0)then
            hbnpp=0
            shnpp=0
            trnpp=0
            do nsp=1,nspmx
              if(ibinfg(nsp).eq.1)then
                 hbnpp=hbnpp+anppimg(nsp,narea)
              elseif(ibinfg(nsp).eq.2)then
                 shnpp=shnpp+anppimg(nsp,narea)
              elseif(ibinfg(nsp).eq.3)then
                 trnpp=trnpp+anppimg(nsp,narea)
              end if
            end do
            tnpp=hbnpp+shnpp+trnpp
            write(93,9300)nyear,narea,pptimg(narea),hbnpp/10.,shnpp/10.,
     -      trnpp/10.,tnpp/10.
9300        format(i4,2x,i5,2x,i5,2x,4(f9.1,2x))
          end if
        end do
      end if

c reset npp and herbivory accumulators
      if(maccum(month).eq.1)then
        pptimg=0
        call conhisto
        do nsp=1,nspmx
          do narea=1,nareat
            anppimg(nsp,narea)=0
            hrbvimg(nsp,narea)=0
          end do  
        end do  
      end if


c number of days in long-term accumulators - in the monthly loop here
      ndyacc=ndyacc+mndy(month)


c time to reset accumulators, produce report output

c management-action engine (step 4): capture prior-growing-season utilization
c components (annual offtake yrspoffw, peak standing crop sppbiopk, per plant
c type) before the annual accumulators are zeroed below.  Write-only to
c /mgmtutil/; reads only existing arrays -> legacy output unchanged.
      if(maccum(month).eq.1)then
        do nspt=1,nptyp
          utiloff(nspt)=yrspoffw(nspt)
          utilbio(nspt)=sppbiopk(nspt)
        end do
      end if

c annual summary outputs - system level, and for the first diagn. facet
      if(maccum(month).eq.1)then
        write(79,930)numrun,nyear,yppt,yrfganpp(1),yrfganpp(2),
     -  yrfganpp(3),yrfgoffw(1),yrfgoffw(2),yrfgoffw(3),
     -  (fgbiopk(nfg),nfg=1,3),
     -  (hpopt(nscn)/simkm2,nscn=1,nspcon),
     -  (avgcond(nscn)/12.,nscn=1,nspcon)
        avgcond=0
        sppbiopk=0
        fgbiopk=0
930     format(i2,',',i4,',',50(f7.2,','))
        ncel=1
        nsub=nsdiag
        nfac=nfdiag
        if(nfac.eq.1)then
          cvr=cvrfac(nfac,nsub,nadiag(1))
        elseif(nfac.eq.2)then
c MBC2026 S49: was trcancvr(nsub,narea) - narea is stale here (=nareat+1 after
c the do narea loops at 1441-1471), not the diag cell. The nfac==1 sibling above
c uses nadiag(1); trcancvr's 2nd dim is the cell index. Latent: nfdiag=1 in the
c deck so only the nfac==1 branch runs (byte-identical). See notes/55.
          cvr=trcancvr(nsub,nadiag(1))
          cvr=amin1(cvr,1.)
        elseif(nfac.eq.3)then
          cvr=shcancvr(nsub,nadiag(1))
          cvr=amin1(cvr,1.)
        end if
        cvrx=cvr+1.e-6
c MBC2026 A-5 (notes/139): multirun2.out goes through recbuf the same way as
c biom1.out. A field too wide for f7.2 (ANPP of 10000 or more per m2 of a small
c diagnostic facet) is rewritten with f10.2 fields and the run number as i4 (the
c file is comma-delimited); if a field still overflows the run stops with
c status 1. A record that fits is written as before.
        write(recbuf,930)numrun,nyear,fppt(nsub,nfac,ncel),
     -   frun(nsub,nfac,ncel),
     -   (fpkbio(nsp,nsub,nfac,ncel)/cvrx,nsp=1,nspmx),
     -   (fsnpp(nsp,nsub,nfac,ncel)/cvrx,nsp=1,nspmx),
     -   (fcons(nsp,nsub,nfac,ncel)/cvrx,nsp=1,nspmx),
     -   (hpopt(nscn)/simkm2,nscn=1,nspcon)
        if(index(recbuf,'*').gt.0)then
          write(recbuf,931)numrun,nyear,fppt(nsub,nfac,ncel),
     -     frun(nsub,nfac,ncel),
     -     (fpkbio(nsp,nsub,nfac,ncel)/cvrx,nsp=1,nspmx),
     -     (fsnpp(nsp,nsub,nfac,ncel)/cvrx,nsp=1,nspmx),
     -     (fcons(nsp,nsub,nfac,ncel)/cvrx,nsp=1,nspmx),
     -     (hpopt(nscn)/simkm2,nscn=1,nspcon)
          if(index(recbuf,'*').gt.0)then
            write(*,*)'ERROR: a multirun2.out field overflows f10.2, ',
     -       'year ',nyear
            write(*,*)trim(recbuf)
            stop 1
          end if
        end if
        write(80,'(a)')trim(recbuf)
931     format(i4,',',i4,',',50(f10.2,','))
      end if

c annual water flows on select hydro units
      if(ihydro.eq.1.and.maccum(month).eq.1)then

      write(11,*)
      write(11,*)
      write(11,*)'Hydro Unit Flows (selected units only)'
      write(11,*)'Unit Ppt +  Runin =  Runoff +Drain +Bsevap'
     -//'+Snowevap+Transp+Interc + Delsw + Delsnw+Delbase, Strmflwmm'

      husnow=0
      husoilw=0
      ncellstrmout=0
      do narea=1,nareat
        nunit=nhydunit(narea)
        if(nstp(1,narea).gt.0.and.nunit.gt.0)then

          if(istrmout(nunit).gt.0)then
            n=istrmout(nunit)
            ncellstrmout(n)=ncellstrmout(n)+1
            do nsub=1,nsubar
              if(subcvr(nsub,narea).gt.0.)then
                do nfac=1,nfacet
                  nf=nfpnt(nfac,nsub,narea)
                  cvr=cvrloc(nfac,nsub,narea)
                  husoilw(n)=husoilw(n)+
     -             (swatr(1,nf)+swatr(2,nf)+swatr(3,nf))*cvr
                  husnow(n)=husnow(n)+snowat(nf)*cvr
                end do
              end if
            end do
          end if
        end if
      end do

      basewatout=0
      strmannout=0
      do nunit=1,nhydunitmx
        if(istrmout(nunit).gt.0)then
          n=istrmout(nunit)
          basewatout(n)=basewatout(n)+basewater(nunit)
          strmannout(n)=strmannout(n)+streamann(nunit)
        end if
      end do

      do n=1,nstrmflwout
        x=float(ncellstrmout(n))
        if(x.gt.0.)then
          delsnw=husnow(n)-husnowsv(n)
          delsw=husoilw(n)-husoilwsv(n)
c mm =  m3 * 1/km2 * 1.e-6km2/m2 * 1.e3mm/m
          basemm=basewatout(n) * 1.e-3/(cellsz*x)
          delbase=basemm-hubasesv(n)
          streamannmm=strmannout(n) * 1.e-3/(cellsz*x)
          write(11,1101)n,huppt(n)/x,huflwin(n)/x,hurun(n)/x,
     -    hudrn(n)/x,hubev(n)/x,husnwev(n)/x,hutrn(n)/x,
     -    huint(n)/x,delsw/x,delsnw/x,delbase,streamannmm
          husnowsv(n)=husnow(n)
          husoilwsv(n)=husoilw(n)
          hubasesv(n)=basemm
        end if
      end do
      huppt=0
      huredis=0
      hurun=0
      huron=0
      hudrn=0
      hubev=0
      husnwev=0
      hutrn=0
      huint=0
      huflwin=0
1101  format(i2,1x,13(f7.1,1x))

      end if
c end annual hydro unit flow out

      if(maccumcon(month).eq.1)then
c call consumer report
        if(nspcon.gt.0)then
          call consrep
          rqtot=0.
          tinspg=0
          tinspd=0
          tinspc=0
          tinspw=0
          spcons=0
          spconsd=0
          spconsn=0
          ndyacc=0
        end if
      end if

      if(maccum(month).eq.1)then
 
c write annual output to sensitiv. output file
        if(isens.eq.1)then
          open(9,file=adjustl(outpath//'sens1.out'),position='append')
          rue1=yrfganpp(1)/yppt
          rue2=yrfganpp(2)/yppt
          rue3=yrfganpp(3)/yppt
          ruet=(yrfganpp(1)+yrfganpp(2)+yrfganpp(3))/yppt
          write(9,970)datestr,yppt,rue1,rue2,rue3,ruet,
     -    sysrt(1),sysrt(2),sysrt(3)
970       format(a9,2x,f6.1,2x,4(f5.2,2x),3(f6.1,2x))
          close(9)
        end if

c MBC2021 next lines
c        runppt=runppt+yppt
c        yppt=0.
c        ypet=0.
 
        do nfg=1,3
c run-long accumulators by funct group
          runanp(nfg)=runanp(nfg)+yrfganpp(nfg)
          runbnp(nfg)=runbnp(nfg)+yrfgbnpp(nfg)
          runcns(nfg)=runcns(nfg)+yrfgoffw(nfg)
        end do
c reset species annual accumulators
        yrspanpp=0.
        yrspcagr=0.
        yrspbnpp=0.
        yrspoffw=0.
        yrspoffcag=0.
        if(iblockout.eq.1)yrspoffw_blk=0.
        if(iblockout.eq.1)yrspanpp_blk=0.
        if(iblockout.eq.1)yrspbnpp_blk=0.
        yranimcon=0.
        if(iblockout.eq.1)yranimcon_blk=0.

c reset n flow accumulators
        sumnmin=0.
        sumdirabs=0.
        sumvoln=0.
        sumfixn=0.
        sumdrnn=0.
        sumretrn=0.
        sumuptkn=0.
        sumcmbsn=0.
c        sumhbtosl=0.
        if(iblockout.eq.1)sumnmin_blk=0.
        if(iblockout.eq.1)sumuptkn_blk=0.
        if(iblockout.eq.1)sumcmbsn_blk=0.

c annnual streamflow
        streamann=0.
 
c veg type report
        if(ivegacc.ge.1)call vegrept
 
c reset annual accumulators by diagnostic area or veg type
        fppt=0.
        fblowsnw=0.
        fflwin=0.
        fron=0.
        fbsev=0.
        fdrn=0.
        frun=0.
        ftran=0.
        finterc=0.
        fsnpp=0.
        fscagr=0
        fbnpp=0.
        fcons=0.
        fpkbio=0.
        fsptran=0.
        fspwtbl=0.
        fwtbluse=0.
        fsnwev=0.
        sppbiopk=0.
        fgbiopk=0
c save soil and snow water at this time in diagn cells 
        do narea=1,nareat
          do n=1,ndiagt
            if(narea.eq.nadiag(n))then
              ncel=n
              do nsub=1,nsubar
                if(subcvr(nsub,narea).gt.0.)then
                  do nfac=1,nfacet
                    nf=nfpnt(nfac,nsub,narea)
                    swtot=swatr(1,nf)+swatr(2,nf)+swatr(3,nf)
                    swtrsv(nsub,nfac,ncel)=swtot
                    snwtrsv(nsub,nfac,ncel)=snowat(nf)
                  end do
                end if
              end do
            end if
          end do
        end do
 
      end if


      do n=1,ndiagt
        if(month.eq.3)fssnppt(n,1)=0
        if(month.eq.6)fssnppt(n,2)=0
        if(month.eq.9)fssnppt(n,3)=0
        if(month.eq.11)fssnppt(n,4)=0
      end do

      if(iregionmap.eq.1)Then
        call diversity
      end if

 
 
      end


