      subroutine pptevent(ntim,narea,ppt)

c precip distribution in month, precip per dt (week), storm number

c input precip per month - ppt
c return precip per dt (pptdt), precip per event (pptst), number of events per dt (nstrmdt)

      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'pptintdom.inc'
      include 'pptwk.inc'
c MBC2026 C-13 (notes/218): nstordr, the rain-order cursor, was a local here
c (integer nstordr(nregdmx), data nstordr/nregdmx*1/); it is now in
c /svxord/ so the saved state holds it, set to 1 once per process (svxordi)
      include 'svxord.inc'
c dimension to number of storms, time steps/month
      dimension stsiz(30),tppt(8)
c      integer nmonst4(4)
      integer nmonstr4(4,5)

      save
c      data nmonst4/1,4,2,3/
      data nmonstr4/1,4,2,3, 3,2,4,1,  2,4,1,3,  4,2,1,3, 2,1,3,4/
      


c select random order of precip events among 4 wks, among 5 permutations
c syncronous among cells in a precip domain,
c pick ordering at beginning of month for all cells in domain
      ndom=npptdmap(narea)
      if(narea.eq.narea1(ndom).and.ntim.eq.1)then
       if(iranw.eq.1)then
          r=rand(0)
          xx=4.*r
          nstordr(ndom)=1+nint(xx)
          nstordr(ndom)=max0(nstordr(ndom),1)
          nstordr(ndom)=min0(nstordr(ndom),5)
c otherwise just cycle through deterministically
        else
          nstordr(ndom)=nstordr(ndom)+1
          if(nstordr(ndom).eq.6)then
            nstordr(ndom)=1
          end if
        end if
      end if
      nstr=nmonstr4(ntim,nstordr(ndom))



      if(ppt.eq.0.)then
        pptst(narea)=0
        pptdt(narea)=0
        nstrmdt(narea)=0
        strmdt=0.
        return
      end if 


c while the next block of lines to cxxx- could be called once per month on week 1
c the values will be forgotten after cycling through all grid-cells at week 2

  
c     number of storms per month (nstrm) from monthly ppt
      call strmnum(ppt,nstrm)
      strms=nstrm

c     randomness - stan. dev. hard-coded at .10 of mean
      if(iranw.eq.1)then
        sigma=strms*.1
        strms=xnorm(strms,sigma,0)
      end if

c     storm number per week - float and integer
c     is storms/month * month/weeks
      strmdt=strms/float(ndtmn)
      nstrmdt(narea)=nint(strmdt)
      nx=nstrmdt(narea)
      nstrmdt(narea)=max0(nx,1)

      strmdt=float(nx)

c     storm size and total precip for each of 4 intervals
c     in cumulative expon. prob. distrib. of storm sizes
      call expppt(ndtmn,strms,ppt,stsiz,tppt)

c     the order of which of the samples to use in each of dt in a month
c      if(iranw.eq.0)Then
c        nstr=nmonst4(ntim)
c      end if

 
c     precip per storm
      pptstr=amax1(stsiz(nstr),0.)
      pptst(narea)=nint(pptstr)

c     precip in the dt
      pptdtr=tppt(nstr)
      pptdt(narea)=nint(pptdtr)


      return
      end 
