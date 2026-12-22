
      common/imgmx/nrowi,ncoli,nloci,nvarsi,nimgsv,nfmoni,nfyri,dtimgi,
c dimension to number of variables saved on image output (17+nsphx)
     -vsmx(17+nsphx+1),vsmn(17+nsphx+1),vsv(17+nsphx+1),
c dimension to number of max plant types*number of variables per plant
c set to max # plant types (10)
     -vsmx2(nsppx+1,2),vsmn2(nsppx+1,2),
c dimension to 7+ nsphx+nsphx
     -vsmx3(7+nsphx+nsphx),vsmn3(7+nsphx+nsphx),
c nod
     -vsmx4(1),vsmn4(1),vsmx5(4),vsmn5(4),vsmx6(1),vsmn6(1)

      integer vsmn,vsmx,vsv,vsmx2,vsmn2,vsmx3,vsmn3
      integer vsmn4,vsmx4
      integer vsmn5,vsmx5
c F3 inc-2d: image6 = per-cell fireline intensity (1 var). Appended at end.
      integer vsmn6,vsmx6
c if change next line, redimesion above and in grdvar6
      parameter (nv_not_con3=7)
      parameter (nv_not_con=18)
