      function xnorm(xmean,sigma,iseed)
c pick a number from a normal distribution
      sum=0.
      do 1 i=1,12
        sum=sum+rand(iseed)
1     continue
      xnorm=xmean+sigma*(sum-6.)
      return
      end

