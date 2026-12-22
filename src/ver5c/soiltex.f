       subroutine soiltex(fcs,wps,n,nch,snd,cly)


c determine texture class from soil moisture contents at WP and FC
c using the following table from USDA

c    texture         poros  1/3bar  15bar  sand clay
c1  'sand'           41      9      3       95  2
c2  'loamysand'      43     12      6       82  5
c3  'sandyloam'      45     14      9       65  15
c4  'loam'           47     26     12       40  20
c5  'siltloam'       50     31     13       25  15
c6  'silt'           51     28      9       5    8
c7  'sandyclayloam'  42     27     17       60  23
c8  'clayloam'       47     34     20       32  35 
c9  'siltyclayloam'  47     36     21       10  35 
c10 'sandyclay'      42     31     21       55  45 
c11 'siltyclay'      48     40     27       8   45
c12 'clay'           49     42     29       15  70

c input field cap. and wilt pt. as a fraction 
c output n-texture class in table above, nch-Clapp and Hornberger class


       real fc(12),wp(12), sand(12),clay(12)
       integer nclaphorn(12)
       data fc/9.,12.,14.,26.,31.,28.,27.,34.,36.,31.,40.,42./
       data wp/3.,6.,9.,12.,13.,9.,17.,20.,21.,21.,27.,29./
       data sand/95.,82.,65.,40.,25.,5.,60.,32.,10.,55.,8.,15./
       data clay/2.,5.,15.,20.,15.,8.,23.,35.,35.,45.,45.,70./
       data nclaphorn/1,2,3,5,4,4,6,8,7,9,10,11/

       sumdevsv=1000.
       do i=1,12
          dev1=abs(fcs*100.-fc(i))
          dev2=abs(wps*100.-wp(i))
          sumdev=dev1+dev2
          if(sumdev.lt.sumdevsv)then
            n=i
            sumdevsv=sumdev
          end if
       end do
       nch=nclaphorn(n)
       snd=sand(n)
       cly=clay(n)

       return
       end



 
