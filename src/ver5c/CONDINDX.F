      subroutine condindx
c compute weight changes and condition indices of animal herds
      include 'arraysiz.inc'
      include 'ENBWK.INC'
      include 'cvars.inc'
      include 'cndprm.inc'
      include 'runcon.inc'
c
      do 1 nscn=1,nspcon
c
c update the body weight for the herd now
c D-1 (print only): cwtkg on entry (ENBWK.INC)
        cwkwt(1,nscn)=cwtkg(nscn)
        cwtkg(nscn)=cwtkg(nscn)+delwtdt(nscn)
c D-1 (print only): cwtkg after adding delwtdt, and delwtdt
        cwkwt(2,nscn)=cwtkg(nscn)
        cwkwt(5,nscn)=delwtdt(nscn)

c
c compute condition index now relative to max and min body wts
        bwmn=bwtexp(nscn)*bwtmn(nscn)
        bwmx=bwtexp(nscn)*bwtmx(nscn)
        bwst=bwmx+.1*(bwmx-bwmn)
        cwtkg(nscn)=amax1(bwmn,cwtkg(nscn)) 
        cwtkg(nscn)=amin1(bwst,cwtkg(nscn))
c D-1 (print only): cwtkg after the clamps, and the bounds the clamps used
        cwkwt(3,nscn)=cwtkg(nscn)
        cwkwt(6,nscn)=bwtexp(nscn)
        cwkwt(7,nscn)=bwmn
        cwkwt(8,nscn)=bwmx
        cwkwt(9,nscn)=bwst
c        if(cwtkg(nscn).lt.bwmn)cwtkg(nscn)=bwmn
c        if(cwtkg(nscn).gt.bwmx)cwtkg(nscn)=bwmx
        cond(nscn)=(cwtkg(nscn)-bwmn)/(bwmx-bwmn)
c D-1 (print only): cond
        cwkwt(10,nscn)=cond(nscn)
c
c compute new expected MEAN body weight based on age/sex class distribution
        bwtexp(nscn)=0.
        do iage=1,5
          bwtexp(nscn)=bwtexp(nscn) + pagsx(nscn,iage)*bodsiz(nscn,iage)
        end do
c
c calculate new body wt - keeping same condition index but
c adjusting for altered age/sex composition
c otherwise, changes in composition would (incorrectly) change
c the condition index because of changes in expected body wts
c HAVE to change mean wt. if age/sex distrib changes
c (eg. what would happed to CI if removed all adults?)
        bwmn=bwtexp(nscn)*bwtmn(nscn)
        bwmx=bwtexp(nscn)*bwtmx(nscn)
        cwtkg(nscn)=bwmn+ cond(nscn)*(bwmx-bwmn)
c D-1 (print only): cwtkg final, and hpopt
        cwkwt(4,nscn)=cwtkg(nscn)
        cwkwt(11,nscn)=hpopt(nscn)


c
1     continue
c
      return
      end
