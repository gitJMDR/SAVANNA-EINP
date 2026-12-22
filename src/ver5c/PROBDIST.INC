      parameter(nseasx=4,ncoeffx=3,nmodelx=20)
      common /probdist/strtsea(nseasx),endsea(nseasx),
     -models(nseasx,nsphx),ncoeff(nseasx,nsphx),
     -resvar(nseasx,ncoeffx,nsphx),b0coeff(nseasx,nmodelx,nsphx),
     -coeff(nseasx,nmodelx,ncoeffx,nsphx),
     -keyfor(nsppx,nsphx)
      integer strtsea,endsea,resvar
