        subroutine expppt(n,strmnum,pptmon,stsiz,tppt)
        dimension stsiz(30),tppt(8)
c input strmnum - #storms/month, pptmon-total precip per month,
c       n-number of intervals to divide the freq. distrib. into
c output - stsiz(n) storm size in each of n intervals
c          tppt(n) precip in each of n interval
c
c calculate the precip event size at different intervals along an
c exponential distribution
c
c the expon. distrib. is y=lambda*exp(-lambda*x)
c where lambda is 1/mean
c the cumul. distrib. is y=1-exp(-lambda*x)
c solving for x gives x=-ln(1-y)/lambda
c where x is the storm size, y is the interval in the range (0-1)
c
c eg. solve for x in the interval .75-1.0 of the cumul. distrib.
c with a mean storm size of 10
c y=(1.0+.75)/2, x=-ln(1-.875)/(1./10) = 20.8
c
c the total precip falling in that interval can be calculated from
c the product of stormsize * #storms
c where # storms in interval = total # storms/#intervals

        pptst=pptmon/strmnum

        xn=float(n)
        do i=1,n
c midpoint of interval
          y1=(float(i)-1.)/xn
          y2=float(i)/xn
          y=(y1+y2)/2.
c storm size at interval midpoint
          stsiz(i)=-alog(1.-y)/ (1./pptst)
          stsiz(i)=amax1(0.,stsiz(i))
c total precip = # storms*stormsize
          tppt(i)=(strmnum/xn)*stsiz(i)
        end do
c recalc so total is the actual, error is due to discreet approx.
        x=pptmon/sum(tppt)
        
        do i=1,n
          stsiz(i)=stsiz(i)*x
          tppt(i)=tppt(i)*x
        end do

        return
        end

