      subroutine treerep(ncel,narea)
c output for select areas to report file
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'statew.inc'
      include 'state.inc'
      include 'grdvar1.inc'
      include 'grdvar3.inc'
      include 'names.inc'
      include 'species.inc'
      include 'treegr.inc'
      include 'plprm.inc'
      include 'wdprm.inc'
      include 'faccum.inc'
      real plsize(6),crdiam(6),plntht(6),cagsize(6),stdiam(6)
      common/trdeath/treedths(nsppx,6,nfacx,nsubx)
c
c
c outputs
      write(11,*)
      write(11,*)'. . . . . . . . . . . . . . . . . . . . . . . . . . .
     -. . .'
      write(11,122)month,nyear
122   format('Tree/Shrub Output - Date ',i2,'/',i4)
      do nsub=1,nsubar
        if(subcvr(nsub,narea).gt.0.)then
        write(11,*)
        write(11,*)'. . . . . . . . . . . . . . . . . . . . . . . . . .
     -. . .'
        write(11,870)
870     format('SUBAREA      SubCvr     WdyCvr   WdyCanCvr  OvrShrbCvr',
     -  ' OvShbCanCvr UndShbCvr UndShCanCvr')
        write(11,871)sbname(nsub),subcvr(nsub,narea),wdcvr(nsub,narea),
     -  trcancvr(nsub,narea),shcvr(nsub,narea),shcancvr(nsub,narea),
     -  shcvru(nsub,narea),ushcancvr(nsub,narea)
871     format(2x,a6,3x,8(2x,f6.3,3x))
        if(nfacet.eq.1)return
        do nfac=2,nfacet
          nf=nfpnt(nfac,nsub,narea) 
          write(11,*) 
          write(11,901)fcname(nfac)
901       format('FACET - ',a6)
          write(11,*)
          do nsp=1,nspmx
            nspt=nspec(nsp,nf)
            nwdg=0
            if(nspt.ne.0)nwdg=nwdysp(nspt)
            if(nspt.ne.0.and.nwdg.ne.0)then

              tpop=0.
              htm=0.
              areat=1.e-9
              do n=1,6
                nsiz=npsize(n,nsp,nfac,nsub)
c calculate either total crown area(m2/ha), or total basal area (m2/ha)
c use either area to determine area-weighted plant height
c m2/ha = plants/km2 * km2/ha * m2/plant
                if(sdiam(n,nspt).lt.0.)then
                  area=tnum(nsp,n,nf)*.01*3.14*(cdiam(nsiz,nspt)/2.)**2
                else
                  area=tnum(nsp,n,nf)*.01*3.14*
     -             (sdiam(nsiz,nspt)/2000.)**2
                end if
                areat=areat+area
                htm=htm+area*cantop(nsiz,nspt)
                tpop=tpop+tnum(nsp,n,nf)
              end do  
              htm=htm/areat
              write(11,*)
              write(11,*)' Species - ',plname(nspt)
              write(11,129)htm
129           format(' Mean Ht  ',f5.2,' m ' )
c MBC2026 S49 (notes/55): sdiam is (npsizx,nsptx) - 2nd dim is the plant TYPE. The
c value this label describes was computed with nspt (:58), and the diam-inc label
c at :92 uses nspt; only this header used the bin. Report label only.
              if(sdiam(1,nspt).lt.0.)then
                write(11,130)areat
130             format(' Total crown area ',e10.3,' m2/ha')
              else
                write(11,131)areat
131             format(' Total basal area ',e10.3,' m2/ha')
              end if                
              write(11,111)((i-1)*nageint(nspt)+1,
     -          (i*nageint(nspt)),i=1,6)
111           format('  Age Cohorts   ',7x,6(1x,i3,'-',i3,1x),'  Total')
              if(tpop.lt.1000000.)then
                write(11,110)(tnum(nsp,n,nf),n=1,6),tpop
110             format('  #/km2 subarea=100#/ha ',6(f8.0,1x),f8.0)
              else
                write(11,210)(tnum(nsp,n,nf)/100.,n=1,6),tpop/100.
210             format('  #/ha                  ',6(f8.0,1x),f8.0)
              end if
              write(11,112)(treedths(nsp,n,nfac,nsub),n=1,6)
112           format(' Total deaths over run ',6(f8.0,1x),f8.0)
              if(sdiam(1,nspt).gt.0.)then
                write(11,114)(dincrt(nsp,n,nf),n=1,6)
114             format('  mm/yr stem diam inc ',6(f8.1,1x))
              else
                write(11,115)(dincrt(nsp,n,nf),n=1,6)
115             format('  m/yr crown diam inc ',6(f8.3,1x))
              end if
              call wdszcl(narea)
              call wdysizes(nsp,nspt,nf,nfac,nsub,plsize,crdiam,plntht,
     -         stdiam)

c CAG is distributed among sizes in prop. to leaf
              do n=1,6
                if(tnum(nsp,n,nf).gt.0.)then
                  cag=cagw(nsp,nf)*frlai(n,nspt,nfac,nsub)
                  cagsize(n)=cag*1.e6/tnum(nsp,n,nf)
                else
                  cagsize(n)=0.
                end if
              end do

              write(11,116)(plsize(n)/1000.,n=1,6)
116           format('  total stem kg/plant ',6(f8.1,1x))
              write(11,127)(stdiam(n),n=1,6)
127           format('  stem diameter mm   ',6(f8.3,1x))
              write(11,117)(crdiam(n),n=1,6)
117           format('  crown diameter m    ',6(f8.3,1x))
              write(11,119)(cagsize(n)/1000.,n=1,6)
119           format('  CAG  kg/plant       ',6(f8.2,1x))
              write(11,118)(plntht(n),n=1,6)
118           format('  plant height m      ',6(f8.3,1x))



            end if
          end do   
c
c

c
        end do

      end if
      end do  
      write(11,*)
c
c
      return
      end
