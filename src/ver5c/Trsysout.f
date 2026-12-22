      subroutine trsysout
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'species.inc'
      include 'wdprm.inc'
      include 'plprm.inc'
      include 'wcvspp.inc'
      real subctr(nsubx),subcsh(nsubx),subcshu(nsubx),subac(nsubx)
      real subcantr(nsubx),subcansh(nsubx),subcanush(nsubx)
      real subctrrt(nsubx),subcshrt(nsubx),subcshurt(nsubx)
      real subctot(nsubx),subcovsh(nsubx),sppop(nsptx)
      
      real treedis(npsizx,nsptx),shrbdis(npsizx,nsptx),
     -  treetot(nsptx),shrbtot(nsptx)
      real treesiz(npsizx,nsptx),shrubsiz(npsizx,nsptx)
      integer indxtr(nsptx),indxsh(nsptx),indxhb(nsptx)
      integer nshsiz(npsizx,nsptx),ntrsiz(npsizx,nsptx)


c system level outputs

c zero arrays
      subctr=0.
      subcsh=0.
      subcshu=0.

      subcantr=0.
      subcansh=0.
      subcanush=0.

      subctrrt=0.
      subcshrt=0.
      subcshurt=0.

      subctot=0
      subcovsh=0

      subac=0.
      sppop=0.
      shrbdis=0.
      treedis=0.
      treesiz=0
      shrubsiz=0
      nshsiz=0
      ntrsiz=0

c array of tree and shrub indices
      nshrb=0
      ntree=0
      nherb=0
      do nspt=1,nptyp
        if(nwdysp(nspt).eq.1)then
          nshrb=nshrb+1
          indxsh(nspt)=nshrb
        elseif(nwdysp(nspt).eq.2)then
          ntree=ntree+1
          indxtr(nspt)=ntree
        elseif(nwdysp(nspt).eq.0)then
          nherb=nherb+1
          indxhb(nspt)=nherb
        end if
      end do  


c loop over areas, summing up variables
      sysppt=0.
      do 1 narea=1,nareat
        if(nstp(1,narea).gt.0.and.maskout(narea).eq.1)then
          sysppt=sysppt+ppt(narea)

c subarea level sums   
          do 2 nsub=1,nsubar
            if(subcvr(nsub,narea).gt.0.)then

            if(isbout.gt.0.and.nsub.ne.isbout)go to 2 
            subcv=subcvr(nsub,narea)
            
            subac(nsub)=subac(nsub)+subcvr(nsub,narea)

            subctr(nsub)=subctr(nsub)+
     -        wdcvr(nsub,narea)*subcvr(nsub,narea)
            subcsh(nsub)=subcsh(nsub)+
     -        shcvr(nsub,narea)*subcvr(nsub,narea)
            subcshu(nsub)=subcshu(nsub)+
     -        shcvru(nsub,narea)*subcvr(nsub,narea)
            subcantr(nsub)=subcantr(nsub)+
     -        trcancvr(nsub,narea)*subcvr(nsub,narea)
            subcansh(nsub)=subcansh(nsub)+
     -        shcancvr(nsub,narea)*subcvr(nsub,narea)
            subcanush(nsub)=subcanush(nsub)+
     -        ushcancvr(nsub,narea)*subcvr(nsub,narea)
            subctot(nsub)=subctot(nsub)+
     -        (wdcvr(nsub,narea)+shcvr(nsub,narea))*subcvr(nsub,narea) 
            subcovsh(nsub)=subcovsh(nsub)+
     -        subcvr(nsub,narea)*shcvr(nsub,narea)/
     -        (1.-wdcvr(nsub,narea))

            subctrrt(nsub)=subctrrt(nsub)+
     -        wdcvrrt(nsub,narea)*subcvr(nsub,narea)
            subcshrt(nsub)=subcshrt(nsub)+
     -        shcvrrt(nsub,narea)*subcvr(nsub,narea)
            subcshurt(nsub)=subcshurt(nsub)+
     -        shcvrurt(nsub,narea)*subcvr(nsub,narea)



            do 3 nfac=1,nfacet
              nf=nfpnt(nfac,nsub,narea)
              if(ifcout.gt.0.and.nfac.ne.ifcout)go to 3
              do nsp=1,nspmx
                nspt=nspec(nsp,nf)
c total woody population
c convert to #/km2 cell
                if(nspt.ne.0)then
                  if(nwdysp(nspt).ge.1)then
                    do n=1,6
                      sppop(nspt)=sppop(nspt)+
     -                  tnum(nsp,n,nf)*subcv
                    end do 
                  end if

c woody
                  if(nwdysp(nspt).eq.1)then
                    nsh=indxsh(nspt)
                    if(nsh.gt.0)then
                      do n=1,6
                        if(tnum(nsp,n,nf).gt.0.)then
                          shrbdis(n,nsh)=shrbdis(n,nsh)+
     -                    tnum(nsp,n,nf)*subcv
                          shrubsiz(n,nsh)=shrubsiz(n,nsh)+
     -                    wdsize(nsp,n,nf)*1.e6/tnum(nsp,n,nf)
                          nshsiz(n,nsh)=nshsiz(n,nsh)+1
                        end if
                      end do  
                    end if
                  elseif(nwdysp(nspt).eq.2)then
                    ntr=indxtr(nspt)
                    if(ntr.gt.0)then
                      do n=1,6
                       if(tnum(nsp,n,nf).gt.0.)then
                         treedis(n,ntr)=treedis(n,ntr)+
     -                   tnum(nsp,n,nf)*subcv
                         treesiz(n,ntr)=treesiz(n,ntr)+
     -                   wdsize(nsp,n,nf)*1.e6/tnum(nsp,n,nf)
                         ntrsiz(n,ntr)=ntrsiz(n,ntr)+1
                       end if
                      end do 
                    end if
                  end if
                end if
              end do  

3           continue

          end if
2         continue

        end if
1     continue

c divide by number of areas
c to get mean number of plants/km2 accross whole gridcell
      sysppt=sysppt/nareasout
      sppop=sppop/nareasout

c sum mean shrub and tree densities by species - convert to #/ha
      do ntr=1,ntree
        treetot(ntr)=0. 
        do n=1,6
          treedis(n,ntr)=treedis(n,ntr)/nareasout /100
c          treetot(ntr)=treetot(ntr)+treedis(n,ntr) 
          if(ntrsiz(n,ntr).gt.0)Then
            treesiz(n,ntr)=treesiz(n,ntr)/ntrsiz(n,ntr) 
          else
            treesiz(n,ntr)=0
          end if
        end do  
      end do  
      do nsh=1,nshrb
        shrbtot(nsh)=0. 
        do n=1,6
          shrbdis(n,nsh)=shrbdis(n,nsh)/nareasout /100
c          shrbtot(nsh)=shrbtot(nsh)+shrbdis(n,nsh) 
          if(nshsiz(n,nsh).gt.0)Then
            shrubsiz(n,nsh)=shrubsiz(n,nsh)/nshsiz(n,nsh)
          else
            shrubsiz(n,nsh)=0
          end if
        end do
      end do

c convert age numbers to proportions 
c      do ntr=1,ntree
c        do n=1,6
c          treedis(n,ntr)=treedis(n,ntr)/(treetot(ntr)+1.e-6)
c        end do  
c      end do   
c      do nsh=1,nshrb
c        do n=1,6
c          shrbdis(n,nsh)=shrbdis(n,nsh)/(shrbtot(nsh)+1.e-6)  
c        end do  
c      end do

c hard code units of understory shrub cover output
      iushunit=2

      do nsub=1,nsubar

c divide by total subarea sum for means on subareas
        subctr(nsub)=subctr(nsub)/subac(nsub)
        subcsh(nsub)=subcsh(nsub)/subac(nsub)
        subcshu(nsub)=subcshu(nsub)/subac(nsub)
        subcantr(nsub)=subcantr(nsub)/subac(nsub)
        subcansh(nsub)=subcansh(nsub)/subac(nsub)
        subcanush(nsub)=subcanush(nsub)/subac(nsub)
        subctot(nsub)=subctot(nsub)/subac(nsub)
        subcovsh(nsub)=subcovsh(nsub)/subac(nsub)
        subctrrt(nsub)=subctrrt(nsub)/subac(nsub)
        subcshrt(nsub)=subcshrt(nsub)/subac(nsub)
        subcshurt(nsub)=subcshurt(nsub)/subac(nsub)
 

      end do  

      tsbac=0.
      tsbcvtr=0.
      tsbcvsh=0.
      tsbcvshu=0.
      tsbcantr=0.
      tsbcansh=0.
      tsbcanush=0.
      tsbcvtot=0.
      tsbcvosh=0
      tsbcvtrrt=0
      tsbcvshrt=0
      tsbcvshurt=0

      do nsub=1,nsubar

c find gridcellcover = weighted mean cover accross subareas
c first convert subac to mean subarea cover among gridcells
        subac(nsub)=subac(nsub)/nareat
        tsbcvtr=tsbcvtr+subctr(nsub)*subac(nsub)
        tsbcvsh=tsbcvsh+subcsh(nsub)*subac(nsub)
        tsbcvshu=tsbcvshu+subcshu(nsub)*subac(nsub)
        tsbac=tsbac+subac(nsub)
        tsbcantr=tsbcantr+subcantr(nsub)*subac(nsub)
        tsbcansh=tsbcansh+subcansh(nsub)*subac(nsub)

        tsbcvtot=tsbcvtot+subctot(nsub)*subac(nsub)
        tsbcvosh=tsbcvosh+subcovsh(nsub)*subac(nsub)
        tsbcvtrrt=tsbcvtrrt+subctrrt(nsub)*subac(nsub)
        tsbcvshrt=tsbcvshrt+subcshrt(nsub)*subac(nsub)



c output for understory shrub cover - facet level, or grid-cell/subarea level
c model units are grid-cell/subarea
        if(iushunit.eq.1)then
          tsbcvshurt=tsbcvshurt+subcshurt(nsub)*subac(nsub)
          tsbcanush=tsbcanush+subcanush(nsub)*subac(nsub)
        else
          if(subcantr(nsub).gt.0.)then
            tsbcvshurt=tsbcvshurt+subcshurt(nsub)/subcantr(nsub)
     -      *subac(nsub)
            tsbcanush=tsbcanush+subcanush(nsub)/subcantr(nsub)*
     -       subac(nsub)
          else
            tsbcvshurt=0
            tsbcanush=0
          end if
        end if
          

      end do  

c find total shrub and tree density
      hsbp=0.
      tsbp=0.
      ssbp=0.
      do nspt=1,nptyp
        if(nwdysp(nspt).eq.2)then
          tsbp=tsbp+sppop(nspt)
        elseif(nwdysp(nspt).eq.1)then
          ssbp=ssbp+sppop(nspt)
        end if
      end do  
      
      tsbac=tsbac+1.e-6
      syscvrtr=tsbcvtr/tsbac
      syscvrsh=tsbcvsh/tsbac
      syscvrshu=tsbcvshu/tsbac
      syscantr=tsbcantr/tsbac
      syscansh=tsbcansh/tsbac
      syscanush=tsbcanush/tsbac
      syscvtot=tsbcvtot/tsbac
      syscvosh=tsbcvosh/tsbac
      syscvtrrt=tsbcvtrrt/tsbac
      syscvshrt=tsbcvshrt/tsbac
      syscvshurt=tsbcvshurt/tsbac
      

c this .005 is the minimal level to prevent numerical problems
c it really means 0 - see woodycvr.f
c      if(syscvrtr.le..005)syscvrtr=0
c      if(syscvrsh.le..005)syscvrsh=0
c      if(syscvrshu.le..005)syscvrshu=0


c write out
      nwdsp=0
      do nspt=1,nptyp
        if(nwdysp(nspt).gt.0)then
          nwdsp=nwdsp+1
          if(wcvrsp(2,nspt).gt.0.)then
            wcvsp(nwdsp)=wcvrsp(1,nspt)/wcvrsp(2,nspt)
          else
            wcvsp(nwdsp)=0.
          end if
        end if
      end do

c system cover, total pop. den., woody cover by subarea, pop by spp.
      if(iprmon.eq.dtpmon)then
        if(nsubar.eq.1)then
        
          write(15,111)datestr,syscvrtr,syscvrsh,syscvrshu,
     -    syscantr,syscansh,syscanush,
     -    syscvtrrt,syscvshrt,syscvshurt,
     -    syscvtot,syscvosh,
     -    subctr(1),subcsh(1),subcshu(1),
     -   (wcvsp(n),n=1,nwdsp)


111     format(a9,',',50(f7.5,','))
        else if(nsubar.eq.2)then

          write(15,111)datestr,syscvrtr,syscvrsh,syscvrshu,
     -    syscantr,syscansh,syscanush,
     -    syscvtrrt,syscvshrt,syscvshurt,
     -    syscvtot,syscvosh,
     -    (subctr(nsub),nsub=1,nsubar),(subcsh(nsub),nsub=1,nsubar),
     -    (subcshu(nsub),nsub=1,nsubar)
        end if

        nfwd=nptyp-nwdsp+1

        nfwd=0
        nlwd=0
        do nspt=1,nptyp
          if(nwdysp(nspt).ge.1.and.nfwd.eq.0)nfwd=nspt
          if(nwdysp(nspt).ge.1)nlwd=nspt
        end do

         
        write(16,311)datestr,ssbp,tsbp,
     -  (sppop(nspt),nspt=nfwd,nlwd)
311     format(a9,',',28(f11.1,','))
        write(17,102)datestr,
     -  ((shrbdis(n,nsh),n=1,6),nsh=1,nshrb),
     -  ((shrubsiz(n,ntr),n=1,6),ntr=1,nshrb)
        write(18,102)datestr,
     -  ((treedis(n,ntr),n=1,6),ntr=1,ntree),
     -  ((treesiz(n,ntr),n=1,6),ntr=1,ntree) 
c102     format(a9,',',30(f6.4,','))
102     format(a9,',',120(f7.0,','))



      end if



      return
      end
