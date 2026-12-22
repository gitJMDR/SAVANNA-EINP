      parameter(nhunit=600)

      common/landhydr/ncellband(3,nhunit),
     - tsitotwatband(3,nhunit),tsitotsnwband(3,nhunit),
     - tsitotsnkband(3,nhunit),drnvolband(2,3,nhunit),
     - runfrmsnk(nhunit),fsrcdrnbase,frunfreeze(2,2),
     - runvolband(3,nhunit), basewater(nhunit),streamflw(nhunit),
     - streamann(nhunit),tsimxsnw, baseflowrt,ihydro,
     - iredisrunoff,nhydunitmx,ncellhydunit(nhunit),
     - streamflwrtdt(nhunit),rundrnwat(nhunit),pptwat(nhunit),
     - nbandsunit(nhunit),ncellunit(nhunit)

      common/grdvar10/nhydunit(ncellx),flowinmm(ncellx),
     - tsisnwband(ncellx),tsiwatband(ncellx), nband(ncellx),
     - isink(ncellx)

      integer (kind=2) nhydunit,nband,isink


      common/husum/hurun(20),huron(20),hudrn(20),
     - hubev(20),husnwev(20),hutrn(20),huint(20),
     - huppt(20),huredis(20),husnow(20),husoilw(20),
     - husoilwsv(20),husnowsv(20),huflwin(20),hubasesv(20)

      common/streamout/istrmflwout,nstrmflwout,nstrmwout(20),
     - istrmout(nhunit)




