      parameter (nfrcx=20)
      common/filenam/wthfile,mwthfile,hpopfile,bpptfile,bdatfile,
     -vegmap(nsubx),slopemap,elevmap,aspectmap,tmimap,
     -prefmap,pptmap,pptsurfmap(12),pptsurfdat(12),firemmap,
     -herbmap,herbundermap,outmask,anmaskmap,
     -nppfile(nsptx),trpopfile(nsptx),shpopfile(nsptx),
     -soilmap(nsubx),subarmap(nsubx),
     -treehtmap(nsubx),shrubhtmap(nsubx),
     -trcancvmap(nsubx),shcancvmap(nsubx),
     -treecovtypemap(nsubx),frcmap(nfrcx,nsphx),
     -wmapdis(nwatrx),wmapdsc(nwatrx),soilfertmap,
     -hydunitmap,tsimap,pptdomainmap,emmigareamap(nsphx),
     -geothermmap,zonemap,runmask(3),regionmap

      character*45 wthfile,mwthfile,hpopfile,bpptfile,bdatfile
      character*45 vegmap,slopemap,elevmap,prefmap,pptmap,tmimap
      character*45 treecovtypemap,soilfertmap
      character*45 pptsurfmap,pptsurfdat
      character*45 soilmap,soildoc
      character*45 subarmap,herbmap,herbundermap,aspectmap
      character*45 wmapdis,wmapdsc,trcancvmap,shcancvmap,firemmap
      character*45 shrubhtmap,treehtmap
      character*45 nppfile,trpopfile,shpopfile
      character*45 outmask,runmask 
      character*45 frcmap,zonemap
      character*45 hydunitmap,tsimap
      character*45 pptdomainmap,geothermmap
      character*45 anmaskmap,cullmap,emmigareamap
      character*45 regionmap
      
      common /andistr/
     -iforcemethod,ipermw(nwatrx),iminrw(nwatrx),
     -nfmapt(nsphx),nfmap(nsphx),monwat(12,nwatrx),
     -monthfrcstrt(nfrcx,nsphx),nweekfrcstrt(nfrcx,nsphx),
     -monfrc(12,nfrcx,nsphx),nyrfrc(2,nfrcx,nsphx),ifrcvl,
     -ef3w(2,2),ef12w(2,2)

c MBC2026 A-6 (notes/140): nfires (count of scheduled fires, read from the
c mapprm namelist in Mapdata.f) is shared here so Mainprog can bound the cursor.
      common/firemap/nfyear(nfirex),nfmnth(nfirex),firefl(nfirex)
     -,nfweek(nfirex),prbfire(nsubx),nonspatlfire(nfirex),nfires
      character*45 firefl
