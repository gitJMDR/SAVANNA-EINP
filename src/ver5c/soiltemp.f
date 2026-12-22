      subroutine soiltemp(nf,cvr)

      include 'arraysiz.inc'
      include 'templit.inc'
      include 'state.inc'
      include 'csom.inc'
      include 'plprm.inc'
      include 'species.inc'
      include 'runcon.inc'

      data pmntmp/.004/,pmxtmp/-.0035/,pmxbio/600./,elitst/.4/


c soil temperature function from Century (Parton et al)

      bio=0.
      do nsp=1,nspmx
        nspt=nspec(nsp,nf)
        if(nspt.ne.0)then
          if(nwdysp(nspt).eq.0)then
            bio=bio+gbiom(nsp,nf)+dedb(nsp,nf)
          end if
        end if
      end do
      bio=bio + elitst*2.5*(sstrcis(1,nf)+smetcis(1,nf))
      bio=bio/cvr
      bio = amin1(bio,pmxbio)

c   Maximum temperature
      tmxs=tmx+(25.4/(1.+18.*exp(-.20*tmx)))
     -             *(exp(pmxtmp*bio)-.13)
c   Minimum temperature
      tmns=tmn + pmntmp*bio-1.78

c average temp based on max and min and daylength
c as in weather.f
      tdays=.606*tmxs+.394*tmns
      tnites=.394*tmxs+.606*tmns
      fday=dayln/24.
      stemp=tdays*fday+tnites*(1.-fday)

c   Average soil surface temperature
c      stemp=(tmxs+tmns)/2.

      if (snowat(nf) .gt. 0.0) then
        stemp=amin1(0.,stemp)
c        stemp = 0.0
      endif


      return
      end
