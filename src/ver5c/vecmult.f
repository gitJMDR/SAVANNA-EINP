      function vecmult(a,b,n)
      real a(n),b(n)
      sum=0
      do i=1,n
        sum=sum+a(i)*b(i)
      end do
      vecmult=sum
      return
      end