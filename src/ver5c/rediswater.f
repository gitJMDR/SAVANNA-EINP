C     Last change:  MBC  24 Jun 2002    6:22 pm

      subroutine rediswater
c redistribute runoff and drainage on landscape
c elevation bands are used to ensure that runoff from low, eg. due to warmer
c temps and snowmelt does not go uphill

c all runoff can be redistributed spatially
c baseflow is the only source of streamflow
c theory is, sink areas will fill up (may take some initialization time)
c and then all excess water will drain
c sinks (tsi above mean) are likely streamflow areas and should
c all runoff from them should be streamflow, and not go to source areas
      include 'arraysiz.inc'
c MBC2026 A-14 (notes/154): ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'runcon.inc'
      include 'grdvar2.inc'
      include 'landhydr.inc'
c MBC2026 S52 (notes/60): these were dimensioned by elevation BAND only, but
c they are filled inside the per-hydro-unit loops below and consumed in
c separate loops that run AFTER those loops close (:62, :116). Every cell
c therefore read the LAST hydro unit's band flows regardless of which unit it
c belongs to. Dimensioning by unit as well keeps each unit's values distinct.
c No-op in the shipped deck for a reason S51's table got wrong: the gate
c iredisrunoff=1 IS on in all four mapprm*.prm, but hydunitmap is
c 'allones_*.rst', so there is exactly one hydro unit and last == only.
      real flowinband(3,nhunit),drninband(3,nhunit)

c water from the runoff of source cells in each elevation band
c goes to all cells - source cells and sink cells of the band and all bands below it

c allocate among bands
      do nunit=1,nhydunitmx
        if(ncellhydunit(nunit).gt.0)then
          if(nbandsunit(nunit).eq.1)then
            flowinband(1,nunit)=runvolband(1,nunit)-runfrmsnk(nunit)
          elseif(nbandsunit(nunit).eq.2)then
            fr11=tsitotwatband(1,nunit)/
     -       (tsitotwatband(1,nunit)+tsitotwatband(2,nunit)+1.e-6)
            fr12=1.-fr11
            flowinband(1,nunit)=runvolband(1,nunit)*fr11
            flowinband(2,nunit)=runvolband(1,nunit)*fr12 +
     -       runvolband(2,nunit) - runfrmsnk(nunit)
     -
          elseif(nbandsunit(nunit).eq.3)then
            t=tsitotwatband(1,nunit)+tsitotwatband(2,nunit)+
     -       tsitotwatband(3,nunit) +1.e-6
            fr11=tsitotwatband(1,nunit)/t
            fr12=tsitotwatband(2,nunit)/t
            fr13=tsitotwatband(3,nunit)/t
            fr22=tsitotwatband(2,nunit)/
     -       (tsitotwatband(2,nunit)+tsitotwatband(3,nunit)+1.e-6)
            fr23=1.-fr22

            flowinband(1,nunit)=runvolband(1,nunit)*fr11
            flowinband(2,nunit)=runvolband(1,nunit)*fr12 +
     -       runvolband(2,nunit)*fr22
            flowinband(3,nunit)=runvolband(1,nunit)*fr13 +
     -       runvolband(2,nunit)*fr23 + runvolband(3,nunit) -
     -       runfrmsnk(nunit)

          end if
        end if
      end do

c now allocate within bands - convert volume to mm
c mm = m3 / km2 * 1e-6 km2/m2 * 1e3mm/m   = m3*km2area*e-3
      do narea=1,nareat
        if(nstp(1,narea).gt.0)then
          if(tsiwatband(narea).gt.0..and.nhydunit(narea).gt.0)then
            if(lgc_onw.ne.0)call lgcwf0(narea)
            flowinmm(narea) = flowinband(nband(narea),nhydunit(narea))
     -        * tsiwatband(narea)/(cellsz*1.e3)
            if(lgc_onw.ne.0)call lgcwf1(narea,1)
          end if
        end if
      end do

c drainage from source cells
c part (1-fsrcdrnbase) will go to sink cells in band and all bands below
c  (seeps out and becomes surface runoff)
c part (fsrcdrnbase) will go directly to baseflow

c allocate among bands
      do nunit=1,nhydunitmx
        fsrfrunoff=1.-fsrcdrnbase
        if(ncellhydunit(nunit).gt.0)then
          if(nbandsunit(nunit).eq.1)then
            drninband(1,nunit)=fsrfrunoff*drnvolband(1,1,nunit)
          elseif(nbandsunit(nunit).eq.2)then
            fr11=tsitotsnkband(1,nunit)/
     -       (tsitotsnkband(1,nunit)+tsitotsnkband(2,nunit)+1.e-6)
            fr12=1.-fr11
            drninband(1,nunit)=fsrfrunoff*drnvolband(1,1,nunit)*fr11
            drninband(2,nunit)=fsrfrunoff*drnvolband(1,1,nunit)*fr12 +
     -       drnvolband(1,2,nunit)

          elseif(nbandsunit(nunit).eq.3)then
            t=tsitotsnkband(1,nunit)+tsitotsnkband(2,nunit)+
     -       tsitotsnkband(3,nunit)+1.e-6
            fr11=tsitotsnkband(1,nunit)/t
            fr12=tsitotsnkband(2,nunit)/t
            fr13=tsitotsnkband(3,nunit)/t
            fr22=tsitotsnkband(2,nunit)/
     -       (tsitotsnkband(2,nunit)+tsitotsnkband(3,nunit)+1.e-6)
            fr23=1.-fr22

            drninband(1,nunit)=fsrfrunoff*drnvolband(1,1,nunit)*fr11
            drninband(2,nunit)=fsrfrunoff*drnvolband(1,1,nunit)*fr12 +
     -       drnvolband(1,2,nunit)*fr22
            drninband(3,nunit)=fsrfrunoff*drnvolband(1,1,nunit)*fr13 +
     -       drnvolband(1,2,nunit)*fr23 + drnvolband(1,3,nunit)


          end if
        end if
      end do
      if(lgc_onw.ne.0)call lgcwrv(flowinband,drninband)

c allocate within band
      do narea=1,nareat
        if(nstp(1,narea).gt.0)then
          nunit=nhydunit(narea)
          if(nunit.gt.0)then
            if(tsiwatband(narea).gt.0.)then
              if(isink(narea).eq.2)then
                if(lgc_onw.ne.0)call lgcwf0(narea)
                flowinmm(narea) = flowinmm(narea)+
     -           drninband(nband(narea),nunit)
     -          *(tsiwatband(narea)/tsitotsnkband(nband(narea),nunit))
     -          /(cellsz*1.e3)
                if(lgc_onw.ne.0)call lgcwf1(narea,2)
              end if
            end if
          end if
        end if
      end do


      return
      end
