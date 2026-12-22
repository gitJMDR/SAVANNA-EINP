      common/slprm/nsoil,fcap(3,nsoilx),wltp(3,nsoilx),slthck(3,nsoilx),
     -fcp(3,nsoilx),wlt(3,nsoilx),sm0(3,nsoilx),saturate(3,nsoilx),
     -sm50(3,nsoilx),wf(3,nsoilx),sdepth(nsoilx),cona(nsoilx),
     -edep(nsoilx),hdep(nsoilx),crackmx(2,nsoilx),crackmn(2,nsoilx),
     -dep1(nsoilx),biorun(2,2,nsoilx),wdreten,sldist(3,nsoilx),
     -slul(3,nsoilx),cni(2,nsoilx),isoilnin,ntexture(3,nsoilx),
     -efbev(2,2),ernrn(2,2),ewbsev(2,3),bsevr,
     -runp(4),bevp(4,4),fcmlt(3),sand(3,nsoilx),redisnin(nsoilx),
     -iredisn, iredisnmap, clay(3,nsoilx),icrack,
     -isoilfertmap

      parameter(nhunit2=1)
      common/wtbldat/iwtable,iwtablemap,
     -wtable(12,nsoilx),wtblwt(3,nfacx,nsubx),
     -wtblfr(3,nfacx,nsubx),wtabledep(nfacx,nsubx),
     -wtablestream(2,3,nhunit2),iwtblstrm(nsoilx,nhunit2),
     -nwtable(nsoilx)
 
