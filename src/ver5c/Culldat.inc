      common/culldat/cullden(nsphx),icull(nsphx),icullfile,
     -tarmalep(nsphx,10),icullyng(nsphx),
     -culltrig(nsphx,10),cullresult(nsphx,10),
     -culldata(nsphx),cullfloor(nsphx), cullmult(nsphx),
     -hefrrepl(nsphx,10),bullrepl(nsphx,10),icullrate,
     -cullinterv(nsphx)

      common/culldat2/cullstartyr(nsphx),cullendyr(nsphx),
     -cullrule(nsphx),cullfile,npopcull,ipopcull(nsphx),
     -ncullperiods,icullperiods,periodstrt(10),periodend(10),
     -moncullfrst(nsphx),monculllst(nsphx),idcullarea(nsphx),
     -prcullage(nagex,2,nsphx),cullstd(nsphx),icullspp(nsphx),
     -cullratemult(2,2,nsphx),ihold(nsphx),monrelease(nsphx),
     -nspphrd(nsphx),icullcompos(nsphx),cullcompage(nagex,2,nsphx)


      common/gridcull/cullarea(ncellx)

      integer cullstartyr,cullendyr,cullrule,cullinterv
      integer periodstrt,periodend
      integer (kind=2) cullarea
      character*25 cullfile

c management-action engine selector (read from &cullprm; see notes/08, notes/10)
      integer imgmt
      common/mgmtsel/imgmt
      character*40 mgmtfile
      common/mgmtselc/mgmtfile

