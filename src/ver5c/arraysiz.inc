      parameter(nrowx=354,ncolx=173,nsubx=1,nfacx=3)

c if the rectangular area of nrowx*ncolx is completely full,
c the following would be the necessary number of grid cells
      parameter(ncellx=nrowx*ncolx)
c at present, program must use the full rectangle - to be fixed

      parameter(nlocx=ncellx*nfacx*nsubx)
      
      parameter(ndcellx=3)

c nsppx is number of plant type bins at a location
c nsptx is number of plant types in system
      parameter(nsppx=12,nsptx=15,nsphx=12,npsizx=6,nhagex=5)

      parameter(nsoilx=224,nwatrx=12,nfirex=500,nvegx=224,ntreecovx=50)
      parameter(nsoilfertx=224)
      parameter(nagex=60)
      parameter(nlfage=7)
