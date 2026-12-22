      parameter(nregdmx=10)
      parameter(nbasemx=300)
      common /pptintdom/ipptdomain,
     -distmax,npptdom,npptdstn(nbasemx),iclose(nbasemx),
     -npptdmap(ncellx),nreg(nregdmx),slp(nregdmx),rsq(nregdmx),
     -domctrx(nregdmx),domctry(nregdmx),
     -disb(nbasemx),ipik(nbasemx),nmin(nbasemx),imiss(nbasemx),
     - x(nbasemx),y(nbasemx),narea1(nregdmx)
      integer(kind=1) npptdmap
      real interc

