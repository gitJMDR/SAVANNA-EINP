      subroutine woodycvr(nsub,narea)
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'wdprm.inc'
      include 'statew.inc'
      include 'grdvar3.inc'
      include 'species.inc'
      include 'plprm.inc'
      include 'wcvspp.inc'


      
c sum m2 cover/tree * trees/km2 * km2/m2 = m2 cover/m2 ground
      wdcvr(nsub,narea)=0.
      shcvr(nsub,narea)=0.
      shcvru(nsub,narea)=0.
      trcancvr(nsub,narea)=0.
      shcancvr(nsub,narea)=0.
      ushcancvr(nsub,narea)=0.
      cancovsp=0

      do nfac=2,nfacet
        nf=nfpnt(nfac,nsub,narea)
  
        do nsp=1,nspmx
          nspt=nspec(nsp,nf)

          if(nspt.ne.0)then
            if(nwdysp(nspt).gt.0)then
              do n=1,6
                nsiz=npsize(n,nsp,nfac,nsub)

c smooth transition of root and canopy areas between size classes
c g/plant = g/m2 * m2/km2 * plants/km2
                if(tnum(nsp,n,nf).gt.0.)then
                  plsiz=wdsize(nsp,n,nf)*1.e6/tnum(nsp,n,nf)
                  if(nsiz.eq.1)then
                    rtzar=xyinter(plsiz,0.,sbsize(nsiz,nspt),
     -               0.,rzarea(nsiz,nspt))
                    canar=xyinter(plsiz,0.,sbsize(nsiz,nspt),
     -               0.,wcarea(nsiz,nspt))
                  else
                    rtzar=xyinter(plsiz,sbsize(nsiz-1,nspt),
     -               sbsize(nsiz,nspt),rzarea(nsiz-1,nspt),
     -               rzarea(nsiz,nspt))
                    canar=xyinter(plsiz,sbsize(nsiz-1,nspt),
     -               sbsize(nsiz,nspt),wcarea(nsiz-1,nspt),
     -               wcarea(nsiz,nspt))
                  end if
                else
                  plsiz=0
                  rtzar=0
                  canar=0
                end if

c m2 area/m2 ground = trees/km2 * 1.e-6km2/m2 * m2 area/tree

c aerial root cover -
c plants are in clumps/stands and
c rzarea is not root disk area but root area per plant in a stand
                rzcvr=tnum(nsp,n,nf)*1.e-6*rtzar

c aerial canopy cover - wcarea is aerial canopy cover per plant in a stand
                cancvr=tnum(nsp,n,nf)*1.e-6*canar
c overlap - visible canopy only
                cancvr=cancvr/(1.+canoverlap(nspt))
              
c trees 
                if(nwdysp(nspt).eq.2)then

                  wdcvr(nsub,narea)=wdcvr(nsub,narea) + rzcvr
                  trcancvr(nsub,narea)=trcancvr(nsub,narea) + cancvr
 
c shrubs
c if spp does not define the shrub facet, 
c it is assumed to be an understory spp
                else if(nwdysp(nspt).eq.1)then
                  if(nfac.eq.2)then
                    shcvru(nsub,narea)=shcvru(nsub,narea) + rzcvr
                    ushcancvr(nsub,narea)=ushcancvr(nsub,narea) + cancvr
                  elseif(nfac.eq.3)then
                    shcvr(nsub,narea)=shcvr(nsub,narea) + rzcvr
                    shcancvr(nsub,narea)=shcancvr(nsub,narea) + cancvr
                  end if
                end if

                cancovsp(nspt)=cancovsp(nspt)+cancvr

              end do  


            end if
          end if
        end do   


      end do


c store actual root zone cover - if >1, means root zones are overlapping
      wdcvrrt(nsub,narea)=wdcvr(nsub,narea)
      shcvrrt(nsub,narea)=shcvr(nsub,narea)
      shcvrurt(nsub,narea)=shcvru(nsub,narea)

c limit total facet cover to 1. - necessary for scaling and calculating biomass densities
c does not preclude plant density or cover to exceed 1.0, since that is only controlled by  
c functions like ewdcvrgr, ewdcvrgrm, ewdcvrsck in the woody plant model
c which are functions of actual root cover

      wdcvr(nsub,narea)=amin1(wdcvr(nsub,narea),1.)
      shcvr(nsub,narea)=amin1(shcvr(nsub,narea),1.)
      shcvru(nsub,narea)=amin1(shcvru(nsub,narea),1.)

c let no facet cover be <.005 - numerical problems

      shcvr(nsub,narea)=amax1(shcvr(nsub,narea),.005)
      wdcvr(nsub,narea)=amax1(wdcvr(nsub,narea),.005)



c understory shrub cover cannot exceed tree cover, by definition of facet/understory
      shcvru(nsub,narea)=amin1(shcvru(nsub,narea),wdcvr(nsub,narea))


c ensure open facet cover not <.01 - split proportionally between tree and shrub
      twcv=wdcvr(nsub,narea)+shcvr(nsub,narea)
      opcvr=1.-twcv
      if(opcvr.lt..01)then
        fwdy=wdcvr(nsub,narea)/twcv
        ushcv=shcvru(nsub,narea)/wdcvr(nsub,narea)
        wcvmx=1.-.01
        wdcvr(nsub,narea)=fwdy *wcvmx
        shcvr(nsub,narea)=(1.-fwdy)*wcvmx
        shcvru(nsub,narea)=ushcv*wdcvr(nsub,narea)
      end if
 
      return
      end
