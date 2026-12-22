      function alinti2(i2x,data,imx)
c     version of alint, with x coming in as a 2-byte integer

c     this is a linear interpolation function
c     indep var of input array must be in ascending order
c     imx is the number of x-y pairs in the array data
c     x is the value for which need a y

      real data(2,imx)
      integer*2 i2x

      x=i2x
      if ( x.le.data(1,1) ) then
           alinti2=data(2,1)
           return
      end if
      if ( x.ge.data(1,imx) ) then
           alinti2=data(2,imx)
           return
      endif
      do i=1,imx-1
          if(x.le.data(1,i+1))then
             k=i
             exit
          end if
      end do   

      alinti2=data(2,k) +
     - (data(2,k+1)-data(2,k))/(data(1,k+1)-data(1,k))*(x-data(1,k))


      return
      end
