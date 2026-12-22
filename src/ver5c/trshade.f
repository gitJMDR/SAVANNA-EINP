      subroutine trshade(nfac,nsub,narea,nspsubj,nsptsubj)

c calculate shade factor for trees, and effect of light on Ps
c algorithm - compute the light environment for each size class of
c each tree species, considering the amount of shade from taller
c plants and shading from within the same layer as the size class

c the "shade factor" is LAI*K 
c if Beer's Law, then light intensity below an LAI is = I*exp(-LAI*K)


c nspsubj is species bin index of subject tree species      
c nsptsubj is species type index of subject tree species

      include 'arraysiz.inc'
      include 'plprm.inc'
      include 'species.inc'
      include 'runcon.inc'
      include 'wdprm.inc'
      include 'grdvar3.inc'
      include 'effnpp.inc'
      include 'laindx.inc'
      include 'templit.inc'
      include 'statew.inc'
      real shdflay(4),frcohort(2,2)
      data frcohort/0.,1.,2.,0./


c consider each age/size class of the subject species
      do 10 nagesize=1,6

c for each subject age/size class, loop over all tree species and size classes
c and sum up lai*K in above it, and lai and lai*K within its canopy
        ovstk=0.
        samek=0.

c find radk*lai of leaf area above


          nf=nfpnt(nfac,nsub,narea)
          if(nsptsubj.gt.0)then


            nszsub=npsize(nagesize,nspsubj,nfac,nsub)

c loop over non-subject woody species
            do 1 nsp=1,nspmx
              nspt=nspec(nsp,nf)
              nwdg=0
              if(nspt.gt.0)nwdg=nwdysp(nspt)
              if(nspt.gt.0.and.nwdg.ge.1)then

                tlai=totlai(nsp,nsub,nfac)

c loop over age/size classes
                do n=1,6
                  nsz=npsize(n,nsp,nfac,nsub)
c is there any leaf area above top of subject?
c rproj is ratio of horizontal projected to total leaf area (leaf overlap/clumping)
                  if(cantop(nszsub,nsptsubj).lt.cantop(nsz,nspt))then
                    area=tlai*frlai(n,nspt,nfac,nsub)*rprojlai(nspt)
c canopy of other tree is completely above top of subject
                    if(canbot(nsz,nspt).gt.cantop(nszsub,nsptsubj))then
                      ovstk=ovstk+area*radk(nspt)
                    end if
c canopy of other tree is partially above top of subject
                    if(canbot(nsz,nspt).lt.cantop(nszsub,nsptsubj))then
c frovr is fraction of other tree over top of subject
                      frovr=(cantop(nszsub,nsptsubj)-canbot(nsz,nspt))/
     -                 (cantop(nszsub,nsptsubj)-canbot(nszsub,nsptsubj)
     -                  +.0001)
                      ovstk=ovstk+frovr*area*radk(nspt)
                    end if
                  end if
                end do

c calculate all leaf area that is at the same height as the subject species canopy
                do n=1,6
                  nsz=npsize(n,nsp,nfac,nsub)
c if other tree wholly above or wholly below then skip
                  if((canbot(nsz,nspt).le.cantop(nszsub,nsptsubj)).and.
     -             (cantop(nsz,nspt).ge.canbot(nszsub,nsptsubj)) )then
                    area=tlai*frlai(n,nspt,nfac,nsub)*rprojlai(nspt)
c top most pt of other tree at or below top of subject
                    topoth=amin1(cantop(nszsub,nsptsubj),
     -               cantop(nsz,nspt))
c bottom most pt of other tree at or above bottom of subject
                    bototh=amax1(canbot(nszsub,nsptsubj),
     -               canbot(nsz,nspt))
c length of overlap
                    ovrlen=topoth-bototh
c ratio of overlap to total canopy is fraction to include in same layer
                    frsame=ovrlen/(cantop(nsz,nspt)-canbot(nsz,nspt)+
     -               .0001)
                    samek=samek+area*frsame*rprojlai(nspt)*radk(nspt)
                  end if

                end do

              end if

1           continue

          end if





c leaf area * K for facet
          call shading(ovstk,samek,shdflay)
          do nl=1,4
            shdwdfac(nl,nagesize,nspsubj)=shdflay(nl)
          end do

c leaf area * K for subarea
          ovstksub=ovstk*cvrfac(nfac,nsub,narea)
          sameksub=samek*cvrfac(nfac,nsub,narea)
          call shading(ovstksub,sameksub,shdflay)
          do nl=1,4
            shdwdsub(nl,nagesize,nspsubj)=shdflay(nl)
          end do



c calculate as if each size class of each species occupies its own patch

          if(wdsize(nspsubj,nagesize,nf).gt.0.)then

          call laicohort(nagesize,nspsubj,nsptsubj,nf,nfac,nsub,
     -    cohortlaifac)

          call shading(0.,cohortlaifac,shdflay)
          do nl=1,4
            shdwdcohortfac(nl,nagesize,nspsubj)=shdflay(nl)
          end do 
          cohortlaisub=cohortlaifac*cvrfac(nfac,nsub,narea)
          call shading(0.,cohortlaisub,shdflay)
          do nl=1,4
            shdwdcohortsub(nl,nagesize,nspsubj)=shdflay(nl)
          end do 

          else
            cohortlaifac=0
            cohortlaisub=0
            do nl=1,4
              shdwdcohortfac(nl,nagesize,nspsubj)=0.
              shdwdcohortsub(nl,nagesize,nspsubj)=0.
            end do

          end if

c replace lai*k with a mixture of the methods depending on cover
c D-53: floor the (1.-othercanopy) denominator at 1.e-6. amin1(1.,cvr) caps the
c other facet's canopy cover at 1, but with NO epsilon it hits EXACTLY 0 when that
c cover reaches >=1 -> divide-by-zero. The sibling forms (producer.f/trninit.f) already
c guard with +1.e-6; trshade did not. Woody encroachment (dense fast-grown aspen) is the
c first regime to drive trcancvr>=1 in a cell that also carries a shrub facet, exposing
c this latent bug. For cover <0.999999 (the entire standard-deck range, iencroach off)
c the value is unchanged -> off-state byte-identical; only the degenerate >=1 case is
c floored (large-but-finite wcv, which alint clamps to the table endpoint anyway).
          if(nfac.eq.2)then
            if(nwdysp(nsptsubj).eq.2)then
              wcv=trcancvr(nsub,narea)/
     -          amax1(1.e-6,1.-amin1(1.,shcancvr(nsub,narea)))
              frcoh=alint(wcv,frcohort,2)
            else
              frcoh=0.
            end if
          elseif(nfac.eq.3)then
            wcv=shcancvr(nsub,narea)/
     -       amax1(1.e-6,1.-amin1(1.,trcancvr(nsub,narea)))
            frcoh=alint(wcv,frcohort,2)
          end if

          do nl=1,4
            shdwdfac(nl,nagesize,nspsubj)=
     -       (1.-frcoh)*shdwdfac(nl,nagesize,nspsubj)+
     -       frcoh*shdwdcohortfac(nl,nagesize,nspsubj)
            shdwdsub(nl,nagesize,nspsubj)=
     -       (1.-frcoh)*shdwdsub(nl,nagesize,nspsubj)+
     -       frcoh*shdwdcohortsub(nl,nagesize,nspsubj)
          end do



10    continue
 
 
      return
      end
