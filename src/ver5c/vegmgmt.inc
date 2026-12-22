c ivegmgmt: 1 if vegmgmt.dat schedules any fertilising, irrigation or cutting
c (set in Init.f); it switches on the vegmgmt calls in Mainprog.f and Svland.f.
c MBC2026 A-17 (notes/159, M-355): was imgmt, the name of a different variable,
c the management-action engine selector in common/mgmtsel/ (Culldat.inc, CULL.PRM).
      common/vegmanag/irrigate(nvegx),ifertilize(nvegx),icut(nvegx),
     -ivegmanage(nvegx),waterrate(nvegx,12),residbio(nvegx,12),
     -fertrate(nvegx,12),addwater(nsubx,nfacx),vegmg(ncellx),
     -nvegirrig,nvegfert,ivegmgmt,imgmap,vgmgfile
      character*20 vgmgfile
