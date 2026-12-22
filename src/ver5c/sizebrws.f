      subroutine sizebrws(nscn,nsp,nspt,nf,nfac,nsub,prbrwsg,prbrwsc,
     - prbrwsw)

c calculate a distribution browsing over plant size classes
c for a single location and species (prbrws_)
c accounting for plant ht, animal reach ht and snow depth
 
      include 'arraysiz.inc'
      include 'species.inc'
      include 'runcon.inc'
      include 'wdprm.inc'
      include 'statew.inc'
      include 'state.inc'
      include 'snowdep.inc'
      include 'consprm.inc'
      include 'diettemp.inc'
      include 'grdvar1.inc'
      real prbrwsg(6),prbrwsc(6),prbrwsw(6)
      real tavgb(6),tavcb(6),tavwb(6)
 

      do n=1,6
        nsiz=npsize(n,nsp,nfac,nsub)
c avlbr is biomass avail to animal in a size class based on canopy ht
c fsnwbury is frac of avail biomass that is buried by snow
c efsnowdep is the effect of snow depth on availability
c snow effect only applies to the fraction that is buried
        effs=(1.-fsnwbury(n,nsp,nsub,nfac))
     -       + fsnwbury(n,nsp,nsub,nfac)*efsnowdep(nscn,nsub,nfac)
        tavgb(n)=gbsize(nsp,n,nf)*avlbr(nsiz,nspt,nscn)*effs
        tavcb(n)=cwsize(nsp,n,nf)*avlbr(nsiz,nspt,nscn)*effs
        tavwb(n)=wdsize(nsp,n,nf)*avlbr(nsiz,nspt,nscn)*effs
      end do  

      sumg=sum(tavgb) + 1.e-6
      sumc=sum(tavcb) + 1.e-6
      sumw=sum(tavwb) + 1.e-6
      do n=1,6
        prbrwsg(n)=tavgb(n)/sumg
        prbrwsc(n)=tavcb(n)/sumc
        prbrwsw(n)=tavwb(n)/sumw
      end do  
      

      return
      end

