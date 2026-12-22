      subroutine snowbury(narea)
c calculate fraction of total available forage buried by snow
      include 'arraysiz.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'snowdep.inc'
      include 'wdprm.inc'
      include 'consprm.inc'
      include 'plprm.inc'
      include 'diettemp.inc'
      include 'runcon.inc'
      include 'species.inc'
      include 'grdvar1.inc'
      include 'grdvar3.inc'
      include 'SNWIK.INC'
      dimension prbrwsw(6),tav(6)

      fbury=0
      efsnow=1
c D-4 (print only): herbaceous buried share for snowintk.out (SNWIK.INC)
      fbhsnw=0.

      do 1 nsub=1,nsubar
      if(subcvr(nsub,narea).gt.0.)then

        do nfac=1,nfacet
          snodpm=snodep(nsub,nfac)/100.
          nf=nfpnt(nfac,nsub,narea)




          do nscn=1,nspcon

c effect of snow depth on foraging for this animal species
            if(snodep(nsub,nfac).gt.0.)then
              efsnowdep(nscn,nsub,nfac)=
     -          alint(snodep(nsub,nfac),esnwfr(1,1,nscn),3)
c effect of a crust
              if(ncrust(narea).eq.1)efsnowdep(nscn,nsub,nfac)=
     -          efsnowdep(nscn,nsub,nfac)*fcrst(nscn)
            else
              efsnowdep(nscn,nsub,nfac)=1.
            end if

            if(snodep(nsub,nfac).gt.0.)then

              do nsp=1,nspmx
                nspt=nspec(nsp,nf)
                if(nspt.ne.0)then

                  if(nwdysp(nspt).eq.0)then
                    shts=gbiom(nsp,nf)+dedb(nsp,nf)+wood(nsp,nf)                 
                    ht=plht(nspt)*shts/(root(nsp,nf)*shootrt(nspt))
                    fbury=snodpm/(ht+1.e-6)
                    fbury=amin1(1.,fbury) 
c D-4 (print only): store the herbaceous buried share (SNWIK.INC)
                    fbhsnw(nsp,nsub,nfac)=fbury
                  end if
              
c find fraction of available browse (within reach ht) that is also buried
                  if(nwdysp(nspt).ge.1)then

                    do n=1,6
                      nsiz=npsize(n,nsp,nfac,nsub)
c MBC2026 D-102 (notes/55): avlbr's 2nd dim is the plant TYPE - every other use is
c avlbr(nsiz,nspt,nscn), incl. where it is WRITTEN (consume.f:317-323) and read
c (sizebrws.f:30-32, WDFORAV.F:40). This was the lone nsp outlier, on the browse
c path (snow-buried browse availability -> moose/deer forage).
                      tav(n)=wdsize(nsp,n,nf)*avlbr(nsiz,nspt,nscn)
                    end do
                    sumw=sum(tav) + 1.e-6

                    do n=1,6
                      prbrwsw(n)=tav(n)/sumw
                    end do
                    
c fraction of available canopy ht that is buried  
                    fb=0
                    do n=1,6
                      nsiz=npsize(n,nsp,nfac,nsub)
                      ftcan=snodpm/cantop(nsiz,nspt)
                      ftcan=amin1(1.,ftcan)
                      fbcan=(snodpm-canbot(nsiz,nspt))/(snodpm+1.e-6)
                      fbcan=amax1(0.,fbcan)
                      fsnwbury(n,nsp,nsub,nfac)=ftcan*fbcan 
                      fb=fb+prbrwsw(n)*fsnwbury(n,nsp,nsub,nfac)
                    end do
                    fbury=fb
                  end if

c aggregate snow effect - only applies to the fraction that is buried
                  efsnow(nscn,nsp,nsub,nfac)=
     -                  (1.-fbury) + fbury*efsnowdep(nscn,nsub,nfac)

                end if

              end do

            else

              do nsp=1,nspmx
                efsnow(nscn,nsp,nsub,nfac)=1.
              end do

            end if

          end do   
        end do 

      end if
1     continue

      return
      end
