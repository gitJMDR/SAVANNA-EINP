      subroutine wdforav(nscn,nsp,nf,nfac,nsub,avbrg,avbrd,avbrc,avbrw)
c find available forage for a woody plant by size class
      include 'arraysiz.inc'
      include 'species.inc'
      include 'runcon.inc'
      include 'wdprm.inc'
      include 'statew.inc'
      include 'state.inc'
      include 'snowdep.inc'
      include 'consprm.inc'
      include 'plprm.inc'
      real prb(6),prw(6)
      real avbrg(6),avbrd(6),avbrw(6),avbrc(6)

      nspt=nspec(nsp,nf)

c calculate fraction of available biomass in each size class

      do n=1,6
        prw(n)=wdsize(nsp,n,nf)
        prb(n)=gbsize(nsp,n,nf)+cwsize(nsp,n,nf)
      end do
      tb=sum(prb)+1.e-6
      tw=sum(prw)+1.e-6
      do n=1,6
        prb(n)=prb(n)/tb
        prw(n)=prw(n)/tw
c prevent underflow problems - don't bother with small fractions <.1%
        if(prb(n).lt..001)prb(n)=0
        if(prw(n).lt..001)prw(n)=0
      end do  
 
c calculate available biomass/m2 in each size class
c = total * frac of total * frac avail
      do n=1,6
c avlbr is frac avail to animal in a size class based on canopy ht
c prl prw are fractions of total leaf and stem mass that are in each size class
c prlav and prsav are thus fractions of total leaf and stem available
        nsiz=npsize(n,nsp,nfac,nsub)
        avbrg(n)=gbsize(nsp,n,nf)*avlbr(nsiz,nspt,nscn)
        avbrc(n)=cwsize(nsp,n,nf)*avlbr(nsiz,nspt,nscn)

c browse wood means fine branch older than CAG-  wood includes cagw
        avbrw(n)=wood(nsp,nf)*prw(n)*avlbr(nsiz,nspt,nscn) - avbrc(n)
        avbrw(n)=amax1(0.,avbrw(n))
        avbrd(n)=dedb(nsp,nf)*prb(n)*avlbr(nsiz,nspt,nscn)

      end do


      return
      end

