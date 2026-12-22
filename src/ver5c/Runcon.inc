c run control
      common/runcon/nrow,ncol,nfrow,nlrow,nfcol,nlcol,intv,nareas,
     -nfacet,nsubar,nareat,cellsz,cellw,ndtmn,dtpmon,nmyr,iprweek,
     -dtmn,mtime,mstrt,mstrtp,nmnths,nyear,nystrt,month,imgsav,imgweek,
     -ihmodl,ipmodl,ipredmodl,iranw,nrnyr,iwthr, itemper, ndiagt,
     -nsdiag,nfdiag,nldiag,nspdiag,irowcol,idiagcvr,imgfire,
     -nlay,nptyp,nspmx,nspcon,nwatr,iprmon,ivegmaps,imgplnt,
     -nhbbinf,nhbbinl,nshbinf,nshbinl,ntrbinf,ntrbinl,
     -mapfmt,isens,inithr,ifire,simkm2,ierror,iruncells,moncellsv,
     -iscreen,nfgimg,nyranwth,nmranwth,iranwsv,icagout,
     -ipopout,nscdia(4),ivegacc,ihdens,hpopkm2,ifiref,isbout,ifcout,
     -imgcon,nfout,nsout,ncout,iseed,iswin,ilocsfl,nfire,
     -initree,imgtree,nrpop,ncpop,ihdenimg,ivalout,
     -numrun,ipopin,idistrd,istatesv,ispatial,iwatcomp,initcomp,
     -nareasout,ioutmask,ipopstatesv,irunmask,niterdiff,idifferr,
     -iomsg,iagric,idisease,imgsoc,mondietout(2),iregionmap,
c dimension to 12
     -maccum(12),maccumcon(12),imgmon(12),igseas(12),mreport(12),
c dimension to max number of diagnostic areas
     -nrdiag(9),ncdiag(9),nadiag(9),
c dimension to max number of subareas 
     -irunof(5),


c NOD
     -idatefmt,datestr,myrsp
      integer dtpmon
      character datestr*9, myrsp*1
