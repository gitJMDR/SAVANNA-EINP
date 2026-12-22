      function alint(x,data,imx)
c
c     this is a linear interpolation function
c     indep var of input array must be in ascending order
c     imx is the number of x-y pairs in the array data
c     x is the value for which need a y
c
      dimension data(2,imx)
c this structure seems to minimize the number of if-checks
c
      if ( x.le.data(1,1) ) then
           alint=data(2,1)
           return
      end if
      if ( x.ge.data(1,imx) ) then
           alint=data(2,imx)
           return
      endif
c
c F77 version
c     do 10 i=1,imx-1
c        if(x.gt.data(1,i).and.x.le.data(1,i+1))k=i
c10    continue
c
c F90 version - a hair faster
      k=1
      do i=1,imx-1
          if(x.le.data(1,i+1))then
             k=i
             exit
          end if
      end do   


      alint=data(2,k) +
     - (data(2,k+1)-data(2,k))/(data(1,k+1)-data(1,k))*(x-data(1,k))
c
      return
      end
