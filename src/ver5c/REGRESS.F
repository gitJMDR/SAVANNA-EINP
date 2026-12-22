      subroutine regress(nmax,n,x,y,slope,interc,rsq)
      dimension x(nmax),y(nmax)
      real interc
c
      sumx=0.
      sumy=0.
      sumxy=0.
      sumx2=0.
      do 2 i=1,n
        sumx=sumx+x(i)
        sumy=sumy+y(i)
        sumxy=sumxy+x(i)*y(i)
        sumx2=sumx2+x(i)**2
2     continue
c if y is all 0s, assume there is no regression (particular to way used here)
      if(sumy.eq.0.)then
        slope=0.
        interc=0.
        rsq=0.
        return
      end if
c
      slope=(sumxy- sumx*sumy/float(n) ) / (sumx2 - sumx**2/float(n) )
      interc=(sumy - slope*sumx) / float(n)
      sumdx=0.
      sumdy=0.
      do 3 i=1,n
        sumdx=sumdx+(x(i)-sumx/float(n))**2
        sumdy=sumdy+(y(i)-sumy/float(n))**2
3     continue
      stdx=sqrt(sumdx/float(n))
      stdy=sqrt(sumdy/float(n))
      rsq=(slope*stdx/stdy)**2
c
      return
      end
