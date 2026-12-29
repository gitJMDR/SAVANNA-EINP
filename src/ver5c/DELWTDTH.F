      subroutine delwtdth(nspcon)
c Since animals in worst condition will be dying, when they die the
c   mean wt of the population may increase.
c
c MBC2026 F-86 (notes/465): the rise is worked out by plain bookkeeping. A lean
c death (the part of a class's deaths above its ordinary rate, that the tables of
c condition and energy balance add; dlean, from popdage) leaves at the least body wt,
c with no reserves (at a moderate condition that gives the most the rise can be). Its
c share of the reserves stays with the animals left (ansurv): the mean wt above the
c least wt grows by 1+q, q = body size of the lean dead / that of the animals left.
c condindx then reads condition x (1+q); its upper limit is the only one. Any other
c death is at the herd's condition and changes nothing here. In a herd partly off
c the system ansurv counts all its animals, and the residents take the factor (lost
c in a month when animals return: outmigrate then sets the mean wt from condition).
c
c What the delivered lines did: a test (if the least wt is below the mean wt, use
c the mean wt) gave every dead animal the mean wt, so the rise was 0 in every month
c for every herd: lean animals died and the mean condition of the herd never rose.
c It is not known whether the test was a slip or a way to switch the rise off. The
c tables of deaths by condition may have been set with these lines dead; they are not
c set anew. Removals, transfers, burden deaths, predator kills: at the herd's condition.
      include 'arraysiz.inc'
      include 'cvars.inc'
      include 'cndprm.inc'
c lean deaths and animals left this month, by herd and simple class (popdage)
      common /leandth/dlean(nsphx,5),ansurv(nsphx,5)
c
      do 1 nscn=1,nspcon
      if(ipopfix(nscn).eq.0)then
        tlean=0.
        wtlean=0.
        wtsurv=0.
        do 2 iage=1,5
          tlean=tlean+dlean(nscn,iage)
          wtlean=wtlean+bodsiz(nscn,iage)*dlean(nscn,iage)
          wtsurv=wtsurv+bodsiz(nscn,iage)*ansurv(nscn,iage)
2       continue
c the least mean wt, for the ages the mean wt cwtkg still belongs to (bwtexp is
c set with cwtkg in condindx, and only there from week to week)
        bwmn=bwtexp(nscn)*bwtmn(nscn)
c nothing is done without lean deaths, without animals left or without reserves
        if(tlean.gt.0..and.wtsurv.gt.0..and.cwtkg(nscn).gt.bwmn)then
          q=wtlean/wtsurv
          cwtkg(nscn)=cwtkg(nscn)+(cwtkg(nscn)-bwmn)*q
        end if

c MBC2026 F-36 (notes/374): nothing is added here for the newborns. When condindx
c next runs it reads condition from the mean wt of the herd as it was BEFORE the
c births, then sets the mean wt anew for the changed ages (pagsx, from popdage) at
c that same condition, so ageing and births leave condition as it was. The newborns'
c wt / herd used to be added to the mean here: read against the herd before the
c births it passed for fat, and condition rose each birth month with no food eaten
c (R-817). Averaging the newborns into the mean instead would make condition fall,
c just as falsely.

      end if
1     continue

      return
      end
