      parameter(nprdx=2,ngrpx=6)
      common/predprm/nspprd,predlambda(2,3,nprdx),
     -fmaxw(nsphx,nprdx),wprey0(nsphx,nprdx),handtm(nsphx,nprdx),
     -attack(nsphx,nprdx),refuge(nsphx,nprdx),prdisp(nprdx),
     -predk(ngrpx,nprdx),disperse(2,2,nprdx),predrange(ngrpx,nprdx),
     -wlfdmx(2,3,nprdx),ngroups(nprdx), preddensmin(nprdx),
     -preybodywt(nsphx),preyyngwt(nsphx),preymatwt(nsphx),
     -prcomp(nsphx),preyrange(12,nsphx),predible(nsphx),
     -preypref(nsphx,nprdx),
     -mold(nsphx),myng(nsphx),vuln(nagex,2,nsphx),frdispin(nprdx),
     -vyng(nsphx),vfem(nsphx),vmal(nsphx),voldf(nsphx),voldm(nsphx)



      common/statepred/predn(ngrpx,nprdx),tpredk(nsphx,ngrpx,nprdx),
     - prkill(nsphx,ngrpx,nprdx),tconsmax(nprdx),
     - disppred(ngrpx,nprdx),prey(nsphx,ngrpx,nprdx),
     - huntarea(nsphx,ngrpx,nprdx),ipredfix(nprdx),iprfix,
     - ipredyng(nprdx)
      common/predmap/nprdgrp(nprdx,ncellx)


      
