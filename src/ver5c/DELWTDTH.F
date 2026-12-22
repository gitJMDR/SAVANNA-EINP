      subroutine delwtdth(nspcon)
c Since animals in worst condition will be dying, when they die the
c   mean wt of the population may increase.
      include 'arraysiz.inc'
      include 'stateh.inc'
      include 'cvars.inc'
      include 'cndprm.inc'
c tailmn gives the mean of the samples to the right of an x along
c
      do 1 nscn=1,nspcon
      if(ipopfix(nscn).eq.0)then
        delwt=0.
        do 2 iage=1,5
c wt of an animal with reserves depleted enough to die
c (assumed to = an anim w min body wt)
          bwmn=bwtmn(nscn)*bodsiz(nscn,iage)
          wtdeda=bwmn

c if this is the mean wt of the left tail, then what is the mean
c wt of the right tail of the normal curve (animals in best condition)
c first find body wt now, based on condition index
          bwmx=bwtmx(nscn)*bodsiz(nscn,iage)
          bw=bwmn+cond(nscn)*(bwmx-bwmn)
c the kgs of deviation below the mean for dead animals
          if(wtdeda.lt.bw)wtdeda=bw
          dev=bw-wtdeda
c add the same deviation to the mean to find the symmetric right tail mean
          wtbest=bw+dev
c now if the curve is symmetric, number of animals in best condition =
c # in worst, find total weight of animals in best
          bestn=death(nscn,iage)
          twtbst=wtbest*bestn
c the middle of the curve, between the tails has the same mean as the pop mean
c the number of animals in the middle = total-#in best
          twtmid=bw*(ans(nscn,iage)-bestn)
c the total wt of all animals is
          wtalvt=twtbst+twtmid
c so the mean wt is
          wtalv=wtalvt/(ans(nscn,iage)+1.e-6)
c sum up total wt change
          delwt=delwt + (wtalv-bw)*ans(nscn,iage)
2       continue
        delwt=delwt/(hpopt(nscn)+1.e-6)
        cwtkg(nscn)=cwtkg(nscn)+delwt

c add weight of newborns
c have to do this since wt. of pregnant female including fetus is not
c modeled and when condition is calculated, the weight of newborns is
c assumed to be a "calf wt" rather than a real newborn wt
c MBC2026 S49 (notes/55): bwmn was never recomputed for age 1, so it retained
c bwtmn(nscn)*bodsiz(nscn,5) from the last do-2 iteration - an ADULT minimum paired
c with a calf maximum (and bodsiz age5 > age1, so bwmn could exceed bwmx). The
c do-2 loop always sets both (:16,:22) before the same interpolation.
        bwmn=bwtmn(nscn)*bodsiz(nscn,1)
        bwmx=bwtmx(nscn)*bodsiz(nscn,1)
        bw=bwmn+cond(nscn)*(bwmx-bwmn)
        delwtb=brthdt(nscn)*bw/(hpopt(nscn)+1.e-6)
        cwtkg(nscn)=cwtkg(nscn)+delwtb

      end if
1     continue

      return
      end
