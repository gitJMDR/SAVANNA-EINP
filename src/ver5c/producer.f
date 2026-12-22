      subroutine producer(nf,nfac,nsub,narea,ntim)
c plant growth and tissue turnover - aka "the biomass model"
      include 'arraysiz.inc'
c MBC2026 A-13 (notes/153): carbon ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'effnpp.inc'
      include 'plprm.inc'
      include 'wdprm.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'runcon.inc'
      include 'templit.inc'
      include 'slprm.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'paccum.inc'
      include 'species.inc'
      include 'tvars.inc'
      include 'treegr.inc'
      include 'statec.inc'
      include 'laindx.inc'
      include 'watrfl.inc'
      include 'csom.inc'
      include 'pptwk.inc'
      real assim(6)
      real dthcwsz(6),dthfwsz(6),dthcgsz(6),dthgbsz(6)
      real demand(nsppx),fnrtlay(nsppx)
      real uptkrtw(nsppx)
      real rtvol(nsppx)
      real grncan(2,2)
      real dthlowroots(2,2)

      data dthlowroots/.0,.0,.25,0./
      data grncan/0.,0.,.5,1./

      
      integer nll(nsppx)
  
      include 'snowdep.inc'
 


 
      cvrfacet=cvrfac(nfac,nsub,narea)

      nst=nstp(nsub,narea)

      do nsp=1,nspmx
        nspt=nspec(nsp,nf)
        if(nspt.gt.0)then
          do l=1,nlay
c determine the deepest layer with roots
            if(prootswl(nspt,l,nst).gt.0.)nll(nsp)=l
c Zero out variables, so dont retain values from a prior location.
c A species index may be skipped on one location, but used on the next.
            gr(nsp,l)=0.
            et(nsp,l)=0.
            prdem(nsp,l)=0.
          end do  
        end if
      end do  
 

c herb lai 
      herblai=0
      herbk=0
      tgrn=0
      tded=0
      do nsp=1,nspmx
        nspt=nspec(nsp,nf) 
        if(nspt.gt.0)then
          if(nwdysp(nspt).eq.0)then
            herblai=herblai+totlai(nsp,nsub,nfac)
            herbk=herbk+radk(nspt)*totlai(nsp,nsub,nfac)
            tgrn=tgrn+gbiom(nsp,nf)+wood(nsp,nf)
            tded=tded+dedb(nsp,nf)
          end if
        end if
      end do


c the tree clumping index contagn is considered in calculating overark
      ovstk=overark(nsub,nfac)
      call shading(ovstk,herbk,shdfacthb)
c if green leaves are located towards top of canopy, when mixed in with dead leaves
      shdfhb1=.5*shdfacthb(1)+.3*shdfacthb(2)+.15*shdfacthb(3)+
     - .05*shdfacthb(4)
c if uniform
      shdfhb2=.25*sum(shdfacthb)
c weight according to prop green
      prgrn=tgrn/(tgrn+tded+1.e-6)
      wtgrn=alint(prgrn,grncan,2)
      shdfhb=wtgrn*shdfhb2+(1.-wtgrn)*shdfhb1


c shading in woody layers - for each woody species
c get facet-level shading - if trees and shrubs are clumped
      do nsp=1,nspmx
        nspt=nspec(nsp,nf)
        if(nspt.gt.0)then
          if(nwdysp(nspt).ge.1)then
            call trshade(nfac,nsub,narea,nsp,nspt)

c combine facet and subarea level shading
c contagn is the fraction of plants that are clumped
            shdfwd(nsp)=0
            do n=1,6
              do nl=1,4
                shdfactsiz(nl,n,nsp)=
     -            shdwdfac(nl,n,nsp)*contagn(nspt) +
     -            shdwdsub(nl,n,nsp)*(1.-contagn(nspt))
c taking average of 4 sublayers
                shdfwd(nsp)=shdfwd(nsp)+
     -             .25*frlai(n,nspt,nfac,nsub)*shdfactsiz(nl,n,nsp)
              end do
            end do

          end if 
        end if
      end do

 
c loop over species for potential NPP
      do nsp=1,nspmx
c define species type of this nsp index
        nspt=nspec(nsp,nf)
        if(nspt.gt.0)then
         
c call potential NPP -
c return assimilation umol/m2leaf/s, stomatal conductance mol/m2/s
          call potnpp(narea,nf,nfac,nsub,nsp,nspt)
 
        end if
      end do
c end species loop - potential production

 
c transpiration - return transp mm/d

      call cantrans(narea,nf,nsub,nfac)

      secday=3600.*dayln

      do nsp=1,nspmx
        nspt=nspec(nsp,nf)
        if(nspt.gt.0)then
c water use efficiency  gB/m2/mm - for net day Ps, night resp. not included
c first convert anet from umol/m2leaf/s to gB/m2ground/d
c = umol/m2leaf/s * s/d * m2leaf/m2ground * gB/molCO2 * mol/umol
c where gB/molCO2 = 12gC/molCO2 * 2.5gCH2O/gC  = 30
          psrta(nsp)=anet(nsp)
          anet(nsp)=anet(nsp)*secday*grnlai(nsp,nsub,nfac)*30.*1.e-6
          if(transp(nsp).gt.0.)then
            wue(nsp)=anet(nsp)/transp(nsp)
          else
            wue(nsp)=0.
          end if


c convert transp to mm/dt
          transp(nsp)=transp(nsp)*dtmn


        end if
      end do


c root uptake rates a
c based on GEMTM (Chen and Coughenour 94) 
c rld root length density cm-root/cm3-soil, splrt spec. root length cm-root/gDW  
c hydrcon cm/hr, swpcm is pressure head in cm, rsoil is hr/cm, uptkrt in cm3 water/cm3 soil/hr 
      do l=1,nlay

        trtvol=0.
        tfrts=1.e-6
        slthckcm=slthck(l,nst)/10.
c find total root volume density cm3/cm3 of all species  
        do nsp=1,nspmx
          nspt=nspec(nsp,nf)
          if(nspt.gt.0)Then
            fnrtlay(nsp)=prootswl(nspt,l,nst)*root(nsp,nf)/cvrfacet
            if(fnrtlay(nsp).gt.0.)then

              rld=splrt(nspt)*fnrtlay(nsp)/(slthckcm*10000.)
              rtvol(nsp)=3.14*rld*rootrad(nspt)*rootrad(nspt)
              trtvol=trtvol+rtvol(nsp)
              tfrts=tfrts+fnrtlay(nsp)
            end if
          end if
        end do

        if(trtvol.gt.0.)then
          x2=4.*3.14*hydrcon(l)*rld*slthckcm
          rsoil=alog(1./trtvol)/x2
          uptkr=-swpcm(l)/rsoil
          uptkt=uptkr

c possible units conversion
c cm3 = cm3water/cm3soil * cm3soil 
c          uptkcm3=uptkr*(10000.*slthckcm)
c cm = cm3/cm2
c          uptkcm=uptkcm3/10000.
c mm/dt = cm/hr*hrs/dt
c          uptkt=10.*uptkcm*24.*dtmn

        else
          uptkt=0.
        end if

        do nsp=1,nspmx
          nspt=nspec(nsp,nf)
          if(nspt.gt.0)Then
            uptkrt(nsp,l)=uptkt* fnrtlay(nsp)/tfrts
c rtvol(nsp)/trtvol
     
          end if
        end do


      end do


c now see if total transpiration exceeds available on the facet,
c and if so allocate among competitors
 
c partition total water demand among layers
c weight the water demand distribution over layers
      prdem=0
      do nsp=1,nspmx
        nspt=nspec(nsp,nf)
        if(nspt.gt.0)then
          twwt=1.e-6
          do l=1,nll(nsp)
            if(nspt.gt.0)then
              if(prootswl(nspt,l,nst).gt.0.)then

c different methods to apportion demand among layers
c               avw=avlwat(nsub,nfac,l)+wtblwt(l,nfac,nsub)
c   method 1 
c               prdem(nsp,l)=rwc(l)*prootswl(nspt,l,nst)
c   method 2 -  rate of flow in diffusion gradient, maybe swp*hydrcnd
c               prdem(nsp,l)=hydrcnd(l)*prootswl(nspt,l,nst)
c   method 3
c               prdem(nsp,l)=prootswl(nspt,l,nst)
c   method 4
c               prdem(nsp,l)=avw*prootswl(nspt,l,nst)
c   method 5
c               prdem(nsp,l)=avw
c   method 6  - average of method 1 and 5
c               prdem(nsp,l)=(rwc(l)*prootswl(nspt,l,nst)+rwc(l))/2
c   method 7    uptake rate - affected by hydr cond and root mass
                prdem(nsp,l)=uptkrt(nsp,l)

                prdem(nsp,l)=amax1(0.,prdem(nsp,l))
                twwt=twwt+prdem(nsp,l)
              end if
            end if
          end do


c normalize fraction water uptake per layer
          do l=1,nll(nsp)
            prdem(nsp,l)=prdem(nsp,l)/twwt
          end do  

 
          do l=1,nll(nsp)
            if(prootswl(nspt,l,nst).gt.0.)then
c fraction water uptake per layer
c total water demand per layer (mm per dtmn) (tdeml)
              twupl(nsp,l)=prdem(nsp,l)*transp(nsp)
            end if
          end do

        end if

      end do
c end species loop

c sum up total demand for each layer
      do l=1,nlay
        wdm(l)=0.
        do nsp=1,nspmx
          nspt=nspec(nsp,nf)
          if(nspt.ne.0)then
            if(prootswl(nspt,l,nst).gt.0.)wdm(l)=wdm(l)+twupl(nsp,l)
          end if
        end do
      end do  

 
 
c ensure plant demand doesn't exceed aw, maximum fraction of aw per day
c distribute among species according to relative total demands
c root supplying power already implicit in demand if constant r:s
c for layer 1 bare soil evap is a competitor


c the competition scheme - called even if water supply > demand
c but no need to call if total demand=0

      
      do l=1,nlay

c determine fraction of soil volume occupied by each species based on roots
        fnrtlay=0
        do nsp=1,nspmx
          nspt=nspec(nsp,nf)
          if(nspt.gt.0)then
            fnrtlay(nsp)=prootswl(nspt,l,nst)*root(nsp,nf)/cvrfacet
          else
            fnrtlay(nsp)=0
          end if
        end do

        supply=avlwat(nsub,nfac,l)

        demand=0
        do nsp=1,nspmx
          if(nspec(nsp,nf).gt.0)then
            demand(nsp)=twupl(nsp,l)
          end if
        end do

        demtot=sum(demand)

        uptkrtw=0
        do nsp=1,nspmx
          if(nspec(nsp,nf).gt.0)then
            uptkrtw(nsp)=uptkrt(nsp,l)
          end if
        end do

        x1=0
        x2=0
        do nsp=1,nspmx
          if(nspec(nsp,nf).gt.0)then
            x1=x1+fnrtlay(nsp)
            x2=x2+uptkrtw(nsp)
          end if
       end do
    




c allocate to bare soil evap and plants in prop to demand
        if(l.eq.1)then
          demtotev=demtot+bsevdm(nsub,nfac)+1.e-6
          if(demtotev.gt.supply)then
            pbsev=bsevdm(nsub,nfac)/demtotev
            bsevdm(nsub,nfac)=pbsev*supply
            supply=supply-bsevdm(nsub,nfac)
          end if
        end if


        if(demtot.gt.supply)then
          call compete(iwatcomp,nsppx,nspmx,supply,fnrtlay,demand)
        end if
        do nsp=1,nspmx
          twupl(nsp,l)=demand(nsp)
        end do
 
c compute resultant transp rates (mm/d)
        etlay=0.
        do nsp=1,nspmx
          nspt=nspec(nsp,nf)
          if(nspt.gt.0)then
            if(prootswl(nspt,l,nst).gt.0.)then
              et(nsp,l)=twupl(nsp,l)/dtmn
              etlay=etlay+et(nsp,l)
            end if
          end if
        end do  
         
c end soil water layer loop - species competition for water
      end do  

  
c reduction in day temperature if understory
c subtract 2deg C per 100% decrease in rad. (as in MTCLIM tiltfac)
      if(nfac.ge.2)then
        tdel=(-2.+ovshdfact(nsub,nfac)*2.)
        tdayund=tday+tdel
      end if

      wtbluse(nsub,nfac)=0
      do nsp=1,nspmx
        wtblspp(nsp,nsub,nfac)=0
      end do

c big species loop

      do 2 nsp=1,nspmx

        nspt=nspec(nsp,nf)
        if(nspt.ne.0)then
 
c total transp mm/d
          ett=0.
          do l=1,nll(nsp)
            ett=ett+et(nsp,l)
          end do


c add water table water
         if(iwtable.eq.1)then
           trpot=transp(nsp)/dtmn
           if(ett.lt.trpot)then
             def=trpot-ett
             wtbwmx=alint(wtabledep(nfac,nsub),upwtblw(1,1,nspt),2)
     -        *trpot
             if(wtabledep(nfac,nsub).gt.sdepth(nst))wtbwmx=0.
             upwt=amin1(wtbwmx,def)
             ett=ett+upwt
             wtbluse(nsub,nfac)=wtbluse(nsub,nfac)+upwt*dtmn
             wtblspp(nsp,nsub,nfac)=upwt*dtmn
             if(lgc_onw.ne.0)
     -         call lgcb(lgc_wwtup,wtblspp(nsp,nsub,nfac),nf)
           end if

         else
           wtblspp(nsp,nsub,nfac)=0
         end if



c temperatures experienced by plants
         temppl=temper
         tnitpl=tnite
         tdaypl=tday

c if understory species use reduced day temperature due to shade
         if(nfac.eq.2.and.nwdysp(nspt).le.1)then
           tdaypl=tdayund
         end if
         if(nfac.eq.3.and.nwdysp(nspt).eq.0)then
           tdaypl=tdayund
         end if

c growth temperature of herb and small shrubs when snow-covered is 0, even if air temp is >0
c for woody, growth temperature is air (but for seedlings really not so)
         if(snowat(nf).gt.0.)then
           icov=0
           if(nwdysp(nspt).eq.0)then
             icov=1
           else
             if(snodep(nsub,nfac).gt.1.25*cantop(6,nspt))icov=1
           end if

           if(icov.eq.1)then
             temppl=amin1(temppl,0.)
             tnitpl=amin1(tnitpl,0.)
             tdaypl=amin1(tdaypl,0.)
             tdayph=tdaypl
            end if
 
         end if



c calc C fixed per dt based on transp (mm) and wue (gB/mm) (wue was calc. in potnpp)
         grt=ett*wue(nsp)*dtmn


c the ett and wue from the potnpp routine are at facet level
c all water budget is at facet level
c convert to subarea level
         grt=grt*cvrfacet
         pstotdt(nsp)=grt


c subtract respiration 
c a q10 of 2 here, where resprtmp is the temperature of the base maint. resp. rate
         ftemp=2.**((temppl-resprtmp(nspt))/10.)
         ftempn=2.**((tnitpl-resprtmp(nspt))/10.)

c other values - GRASS .004/day for roots+crowns, GEMTM coeff of .00041/hr = .01/day
c distinguish leaf from other tissue respiration, leaf is night only since Ps rate is net day
c leaf resp will depend on N:B

         rmaintlf=gbiom(nsp,nf)*alint(plfnb(nsp),resplvs(1,1,nspt),3)*
     -    ftempn*dtmn
         rmaintlf=rmaintlf*(24.-dayln)/24.
         if(nwdysp(nspt).ge.1)then
           rmaintwd=prsapwd(nspt)*(woodcrs(nsp,nf)+rootcrs(nsp,nf))*
     -      respwd(nspt)*ftemp*dtmn
           rmaintst=wood(nsp,nf)*respstm(nspt)*ftemp*dtmn
         else
           rmaintwd=0.
           rmaintst=(wood(nsp,nf)+crown(nsp,nf))*respstm(nspt)*
     -      ftemp*dtmn
         end if
         rmaintrt=root(nsp,nf)*resprts(nspt)*ftemp*dtmn

         rmaint1=rmaintrt+rmaintlf+rmaintst+rmaintwd

c respmps is max frac of Ps that can be used for resp
         rmaint2=respmps(nspt)*grt

         rmaint(nsp)=amin1(rmaint1,rmaint2)
         rmaint(nsp)=amax1(0.,rmaint(nsp))
       

c whats left for growth plus growth resp
c maint resp cannot be greater than net Ps
         if(rmaint(nsp).le.grt)then
           psavl=grt-rmaint(nsp)
         else
           psavl=0.
           rmaint(nsp)=grt
         end if


c calculate final growth amount (grtnew) and growth resp
c        grtnew=psavl-respgrowth
c since respgrowth=respgr(nspt)*grtnew
c        grtnew=psavl-(grtnew*respgr(nspt))
c solve above eqn. for grtnew
c        grtnew=psavl/(1+respgr)
         grt=psavl/(respgr(nspt)+1.)

c growth resp is the diff between photosynthate and growth
         rgrowth(nsp)=psavl-grt
          if(lgc_onc.ne.0)call lgcbg(lgc_pnet,pstotdt(nsp),nf,nspt)
          if(lgc_onc.ne.0)call lgcbg(lgc_prm,rmaint(nsp),nf,nspt)
          if(lgc_onc.ne.0)call lgcbg(lgc_prg,rgrowth(nsp),nf,nspt)
          if(lgc_onc.ne.0)call lgcbg(lgc_pav,grt,nf,nspt)

      
c recalc psrt and cs for output purposes, new value after competition
c ett is total actual mm/day transpired
c transp is potential mm/dtmn - convert back to mm/day
  
          trpot=transp(nsp)/dtmn
          if(trpot.gt.0.)then
            frac=ett/trpot
          else
            frac=1
          end if
          cs1a(nsp)=cs(nsp)*frac
          psrta(nsp)=psrta(nsp)*frac


c calculate shoot:root ratio for herbs, leaf:root ratio for woodies
          if(nwdysp(nspt).eq.0)then
             shootroot(nsp)=(gbiom(nsp,nf)+wood(nsp,nf)+dedb(nsp,nf))/
     -         (root(nsp,nf)+1.e-6)
          else
             shootroot(nsp)=gbiom(nsp,nf)/(root(nsp,nf)+1.e-6)
          end if

c combined effects on growth/Ps
          effgrw(nsp)=efwp(nsp)*eftp(nsp)*eflp(nsp)
 
c labile carbon is assumed to be located in live roots, leaves, stems (fine branches)

c for some unknown reason, the Lahey bounds checker does not like the noted lines below these
c seems to run OK wo bounds checker on
c         test(1,1)=rsrv_shtrt(1,1,nspt)
c         test(2,1)=rsrv_shtrt(2,1,nspt)
c         test(1,2)=rsrv_shtrt(1,2,nspt)
c         test(2,2)=rsrv_shtrt(2,2,nspt)
c         targetrsv1(nsp)=alint(shootroot(nsp),test,2)
c         x1=targetrsv1(nsp)
c         test(1,1)=rsrv_effgr(1,1,nspt)
c         test(2,1)=rsrv_effgr(2,1,nspt)
c         test(1,2)=rsrv_effgr(1,2,nspt)
c         test(2,2)=rsrv_effgr(2,2,nspt)
c         targetrsv2(nsp)=alint(effgrw(nsp),test,2)
c         x2=targetrsv2(nsp)

c Lahey bounds checker does not like thes next two lines of code
c calculate target reserve level
c high when shoot:root is high, low when shoot:root is low
          targetrsv1(nsp)=alint(shootroot(nsp),rsrv_shtrt(1,1,nspt),2)
c high when growing conditions are poor, low when conditions are good
          targetrsv2(nsp)=alint(effgrw(nsp),rsrv_effgr(1,1,nspt),2)
    
c         write(39,*)nsp,x1,x2,targetrsv1(nsp),targetrsv2(nsp)

          storbio=gbiom(nsp,nf)+root(nsp,nf)+wood(nsp,nf)
          targetrsv(nsp)=amax1(targetrsv1(nsp),targetrsv2(nsp))*
     -     storbio


c reserves can be used any time, this will cause growth initiation if no leaves present
c this is also what regulates the reserves to the target level 
          grinrt(nsp)=trnmx(nspt)*rsrvs(nsp,nf)*efwp(nsp)*eftp(nsp)*dtmn
          avlrsv=rsrvs(nsp,nf)-targetrsv(nsp)
          avlrsv=amax1(0.,avlrsv) 
          grinrt(nsp)=amin1(avlrsv,grinrt(nsp))


c if plant n/b is below min, no leaf growth even from reserves, no N is available for it
          if(actvbnc(nsp).lt.actvnbmn(nspt))grinrt(nsp)=0.

c replenish reserves to target - first priority use of photosynthate
          rsvdef=targetrsv(nsp)-rsrvs(nsp,nf)
          if(rsvdef.gt.0..and.grt.gt.0.)then
            rsvgr(nsp)=trnmx(nspt)*rsvdef*dtmn
            rsvgr(nsp)=amin1(rsvgr(nsp),grt,rsvdef)
            grt=grt-rsvgr(nsp)
          else
            rsvgr(nsp)=0.
          end if



c allocation for herbaceous plants

          if(nwdysp(nspt).eq.0)then

            prshts=alint(shootroot(nsp),shootalloc(1,1,nspt),3)
            ew=alint(wtrlvl(nsp),ewal(1,1,nspt),2)
            rnb=(actvbnc(nsp)-actvnbmn(nspt))/
     -          (actvnbmx(nspt)-actvnbmn(nspt))
            en=alint(rnb,enal(1,1,nspt),2)
            prshts=prshts*amin1(en,ew)

c shoot allocation
         
            sg=prshts*grt
            shcrwn=(gbiom(nsp,nf)+wood(nsp,nf)+dedb(nsp,nf))/
     -       (crown(nsp,nf)+1.e-6)
 

c reproductive allocation
            seedgr(nsp)=sg*alint(shootroot(nsp),
     -        prflowerseed(1,1,nspt),2)

c leaves
            prleaf=gbiom(nsp,nf)/(gbiom(nsp,nf)+wood(nsp,nf)+
     -        flowerseed(nsp,nf)+1.e-6)
            glfgr(nsp)=sg*alint(shootroot(nsp),prlf(1,1,nspt),2)
c MBC2026 S49 (notes/55): efprlfall is (2,2,nsptx) and was passed bare, so it always
c read TYPE 1's table. Every per-type alint table in this block is (1,1,nspt) - incl.
c prlf on the line above.
     -       *alint(prleaf,efprlfall(1,1,nspt),2)

c stems
            wdgr(nsp)=sg-seedgr(nsp)-glfgr(nsp)



c belowground allocation
            bgr=grt-sg
            bgr=amax1(0.,bgr)

c to roots, crowns
            if(icrowns(nspt).eq.1)then
              rtcr=root(nsp,nf)/(crown(nsp,nf)+1.e-6)
              if(rtcr.gt.rtcrwn(1,1,nspt))then
                effszgr(nsp)=alint(rtcr,rtcrwn(1,1,nspt),2)
                rtgr(nsp)=bgr*effszgr(nsp)
                crgr(nsp)=bgr-rtgr(nsp)
                crgr(nsp)=amax1(0.,crgr(nsp))
              else
                rtgr(nsp)=bgr
                crgr(nsp)=0.
              end if
            else
              rtgr(nsp)=bgr
              crgr(nsp)=0.
            end if


          end if


c allocation for woody plants

          if(nwdysp(nspt).ge.1)then

c min frac. to roots - no need if ratio of fine roots to coarse roots is OK
            pfr=root(nsp,nf)/(root(nsp,nf)+rootcrs(nsp,nf)+1.e-6)
            if(pfr.lt.pfinert(nspt))then
              ew=alint(wtrlvl(nsp),ewal(1,1,nspt),2)
              rtgrmn=grt*ew
            else
              rtgrmn=0.
            end if

            

c keep fine roots in balance with leaves
            rtsmin=gbiom(nsp,nf)/rlffrts(nspt)
            rtsdef=rtsmin-root(nsp,nf)


            if(rtsdef.gt.0)then
              rtgrmnx=amin1(rtsdef,grt)
              rtgrmn=amax1(rtgrmn,rtgrmnx)
c if reserves are being used and roots are in deficit, use 1/2 of reserves for roots
              x=grinrt(nsp)
              grinrt(nsp)=x*.5
              grinrtr(nsp)=x*.5
              rtgr(nsp)=rtgrmn
            else
              grinrtr(nsp)=0.
              rtgr(nsp)=rtgrmn
            end if

            avlfgr=grt-rtgr(nsp)

           
c calculate leaf growth demand based on
c morphometrics and info from tree model
c percent of max. greeness
c rlfstm is calculated leaf/wood ratio based on size class distribution
            ew=alint(wtrlvl(nsp),ewwgr(1,1,nspt),2)
            defl=rlfstm(nspt)*(wood(nsp,nf)+woodcrs(nsp,nf))*ew
     -        - gbiom(nsp,nf)
            if(defl.gt.0.)then
              glfgr(nsp)=amin1(defl,avlfgr)
            else if(defl.le.0.)then
              glfgr(nsp)=0.
            end if
            glfgr(nsp)=amin1(grt*gballocmx(nspt),glfgr(nsp))

c reproductive growth proportional to leaf growth
c no repro growth if already at max for stems or if in the seedfall mode
            rpstm=flowerseed(nsp,nf)/(wood(nsp,nf)+1.e-6)
            if(iseedfall(nsp,nf).eq.0)then
              seedgr(nsp)=glfgr(nsp)*rrpstm(nspt)/rlfstm(nspt)
            else
              seedgr(nsp)=0.
            end if
c MBC2026 C-6 (notes/211): seed growth was never paid for (M-112), so
c its carbon was created. Pay it from this step's photosynthate, as
c the herb branch does: no more than is left after leaf growth and
c the root allocation so far. It is taken out of excps below.
            seedgr(nsp)=amin1(seedgr(nsp),
     -        amax1(0.,grt-glfgr(nsp)-rtgr(nsp)))


c limit reserve use for leaf growth to demand 
            tsgr=glfgr(nsp)+grinrt(nsp)
            if(tsgr.gt.defl)then
              grinrt(nsp)=defl-glfgr(nsp)
              grinrt(nsp)=amax1(grinrt(nsp),0.)
            end if

           

c remaining photosynthate
c MBC2026 C-6 (notes/211): seed growth is paid from the remainder
            excps=grt-glfgr(nsp)-rtgr(nsp)-seedgr(nsp)
            excps=amax1(0.,excps)
               

c split excess Ps into root vs stem/wood
            if(excps.gt.0.)then
              bnew=wood(nsp,nf)+woodcrs(nsp,nf)+root(nsp,nf)+
     -         rootcrs(nsp,nf)+excps
              rtgoal=(1.-prwood(nspt))*bnew
              rdef=rtgoal-(root(nsp,nf)+rootcrs(nsp,nf))
              rdef=amax1(0.,rdef)
              wdgoal=prwood(nspt)*bnew
              wdef=wdgoal-(wood(nsp,nf)+woodcrs(nsp,nf))
              wdef=amax1(0.,wdef)
              tdef=wdef+rdef
c allocate excess in proportion to demands, up to demands
              if(tdef.gt.0.)then
                prw=wdef/tdef
                wdgr(nsp)=prw*excps
                wdgr(nsp)=amin1(wdef,wdgr(nsp))
                rtgradd=(1.-prw)*excps
                rtgradd=amin1(rdef,rtgradd)
                tuse=wdgr(nsp)+rtgradd
              else
                tuse=0
                rtgradd=0.
              end if

c allocate anything else allometrically
              exc2=excps-tuse
              if(exc2.gt.0.)then
                wdgr(nsp)=wdgr(nsp)+prwood(nspt)*exc2
                rtgradd=rtgradd+(1.-prwood(nspt))*exc2
              end if

              rtgr(nsp)=rtgr(nsp)+rtgradd

            else
              rtgradd=0
              wdgr(nsp)=0
            end if

c keep cag stem and leaf in proper ratio if using icagcalc=2
            if(icagcalc(nspt).eq.2)then
              wdgmn=glfgr(nsp)*prlfgcag(nspt)/rlfstcag(nspt)
              if(wdgr(nsp).lt.wdgmn)then
                def=wdgmn-wdgr(nsp)
                glfgr(nsp)=glfgr(nsp)-.5*def
                glfgr(nsp)=amax1(0.,glfgr(nsp))
                wdgr(nsp)=wdgr(nsp)+.5*def
              end if
            end if



c split wood growth into fine and coarse to maintain prop. pfinewd
            wdnew=wood(nsp,nf)+woodcrs(nsp,nf)+wdgr(nsp)
            fwdgoal=pfinewd(nspt)*wdnew
            fwdef=fwdgoal-wood(nsp,nf)
            if(wdgr(nsp).gt.0.)then
              if(fwdef.gt.0.)Then
                wdgrf(nsp)=amin1(fwdef,wdgr(nsp))
                pcr=woodcrs(nsp,nf)/(woodcrs(nsp,nf)+wood(nsp,nf)+1.e-6)
                if(pcr.gt.1.-pfinewd(nspt))then
                  wdgrf(nsp)=wdgr(nsp)
                end if
                wdgrc(nsp)=wdgr(nsp)-wdgrf(nsp)
                wdgrc(nsp)=amax1(wdgrc(nsp),0.)
              else
                wdgrc(nsp)=amin1(-fwdef,wdgr(nsp))
                wdgrf(nsp)=wdgr(nsp)-wdgrc(nsp)
                wdgrf(nsp)=amax1(wdgrf(nsp),0.)
              end if
            else              
              wdgrc(nsp)=0
              wdgrf(nsp)=0
            end if

c recalc total wdgr to be in line with any corrections to wdgrc, wdgrf above
            wdgr(nsp)=wdgrf(nsp)+wdgrc(nsp)


c split root growth into fine and coarse to maintain prop. pfinert
            rtnew=root(nsp,nf)+rootcrs(nsp,nf)+rtgr(nsp)
            frtgoal=pfinert(nspt)*rtnew
            frdef=frtgoal-root(nsp,nf)
            if(rtgr(nsp).gt.0.)then
              if(frdef.gt.0.)then
c if allocating to roots because of a fine root/coarse root imbalance,
c (rtgrmn>0) put all into fine roots
                if(rtgrmn.gt.0.)then
                  rtgrf(nsp)=rtgr(nsp)
                  rtgrc(nsp)=0.
                else
                  rtgrf(nsp)=amin1(frdef,rtgr(nsp))
                  rtgrc(nsp)=rtgr(nsp)-rtgrf(nsp)
                  rtgrc(nsp)=amax1(rtgrc(nsp),0.)
                end if
              else
                rtgrc(nsp)=amin1(-frdef,rtgr(nsp))
                rtgrf(nsp)=rtgr(nsp)-rtgrc(nsp)
                rtgrf(nsp)=amax1(rtgrf(nsp),0.)
              end if
            else
              rtgrf(nsp)=0
              rtgrc(nsp)=0
            end if
c MBC2026 M-116: growth offered to wood and coarse roots, before the
c canopy-cover brake and the size-class caps below cut it
            wdoff=wdgr(nsp)+rtgrc(nsp)

c effect of canopy cover on further expansion of cover thru growth
c everything but fine root growth is scaled down
            if(nfac.eq.2)then
              if(nwdysp(nspt).eq.2)then
                wcv=trcancvr(nsub,narea)
              else
                wcv=ushcancvr(nsub,narea)/(trcancvr(nsub,narea)+1.e-6)       
              end if
            elseif(nfac.eq.3)then
              wcv=shcancvr(nsub,narea)/(1.-trcancvr(nsub,narea)+1.e-6)
            end if

            ewcv=alint(wcv,ewdcvrgr(1,1,nspt),4)
           
            if(ewcv.lt.1.)then
              wdgr(nsp)=wdgr(nsp)*ewcv
              wdgrc(nsp)=wdgrc(nsp)*ewcv
              wdgrf(nsp)=wdgrf(nsp)*ewcv
              rtgrc(nsp)=rtgrc(nsp)*ewcv
c             glfgr(nsp)=glfgr(nsp)*ewcv
            end if

c CAG stems growth
c method 1 - based on ratios of leaf to stem in CAG and on plant as a whole
            if(icagcalc(nspt).eq.1)then  
              grcagleaf=wdgr(nsp)*rlfstm(nspt)
              grcagleaf=amax1(0.,grcagleaf)
              grcag(nsp)=grcagleaf/rlfstcag(nspt)
c method 2 - based on leaf growth
            elseif(icagcalc(nspt).eq.2)then
              grcagleaf=glfgr(nsp)*prlfgcag(nspt)
              grcag(nsp)=grcagleaf/rlfstcag(nspt)
              grcag(nsp)=amin1(grcag(nsp),wdgr(nsp))
            end if

c proportion of subsequent wood growth that comes from cag (vs. thickening)
    
c allocate wood growth among size classes
c in proportion to Ps produced by each - only light varies among size classes
c this will be used to calculate size class transfers
c could use frlai*grnlai instead of just frlai, but no difference
            anett=1.e-6
            tlf=1.e-6
            do n=1,6
              assim(n)=anetsiz(n,nsp)*frlai(n,nspt,nfac,nsub)
              anett=anett+assim(n)
              nsiz=npsize(n,nsp,nfac,nsub)
              tlf=tlf+ratiolfstm(nsiz,nspt)*wdsize(nsp,n,nf)
              tgrgb(n,nsp)=0
              tgrcw(n,nsp)=0
            end do



c allocate reserve-based leaf growth 
            trans=grinrt(nsp)
            if(trans.gt.0.)then
              do n=1,6
                nsiz=npsize(n,nsp,nfac,nsub)
                tgrgb(n,nsp)=tgrgb(n,nsp)+ 
     -            trans*ratiolfstm(nsiz,nspt)*wdsize(nsp,n,nf)/tlf
              end do
            end if

            if(anett.gt.0.)then
c m2/km2  * months/dt (see below)
              cnv=1.e-6 * 1./float(ndtmn)
              twgr=0
              do n=1,6
                nsiz=npsize(n,nsp,nfac,nsub)

c max diam incr may expressed as either mm of stem, or m of crown
c max g/m2/dt = mm(or m)/plant/mo * g/mm (or m) * mo/dt   * plants/km2 * km2/m2 *
c                  = dincrmx *          wdpmm   * 1/ndtmn * tnum    *     1e-6
                wgrmx=dincrmx(nsiz,nspt)*wdpmm(nsiz,nspt)*tnum(nsp,n,nf)
     -           *cnv
                frps=assim(n)/anett
                tgrwd(n,nsp)=frps * wdgr(nsp)
                tgrwd(n,nsp)=amin1(tgrwd(n,nsp),wgrmx)

c size limitation
c g/plant = g/m2 * m2/km2 * plants/km2
                if(tnum(nsp,n,nf).gt.0.)then
                  siz=wdsize(nsp,n,nf)*1.e6/tnum(nsp,n,nf)
                else
                  siz=0
                end if
                if(siz.ge.sbsize(6,nspt))then
                  tgrwd(n,nsp)=0
                end if

                twgr=twgr+tgrwd(n,nsp)

              end do


            else
              twgr=0
              tgrwd=0
            end if

c recalc wood growth amts to reflect limits above
            pr=twgr/(wdgr(nsp)+1.e-6)
            wdgr(nsp)=twgr
            wdgrc(nsp)=wdgrc(nsp)*pr
            wdgrf(nsp)=wdgrf(nsp)*pr
            gcut=wdoff-(wdgrf(nsp)+wdgrc(nsp)+rtgrc(nsp))
c MBC2026 M-116 (c): sink-limited photosynthesis. What the brake and
c the caps refused is taken as never fixed: photosynthesis is reduced
c by it and by the growth respiration charged on it (:523-526);
c maintenance respiration stays.
            if(gcut.gt.0..and.pstotdt(nsp).gt.0.)then
              pscut=gcut*(1.+respgr(nspt))
              pstotdt(nsp)=pstotdt(nsp)-pscut
              rgrowth(nsp)=rgrowth(nsp)-gcut*respgr(nspt)
              if(lgc_onc.ne.0)then
                call lgcbg(lgc_pnet,-pscut,nf,nspt)
                call lgcbg(lgc_prg,-gcut*respgr(nspt),nf,nspt)
                call lgcbg(lgc_pav,-gcut,nf,nspt)
              end if
            end if

c recalculate cag growth based on new wdgr - only necessary if using method 1
c method 1 - based on ratios of leaf to stem in CAG and on plant as a whole
            if(icagcalc(nspt).eq.1)then
              grcagleaf=wdgr(nsp)*rlfstm(nspt)
              grcagleaf=amax1(0.,grcagleaf)
              grcag(nsp)=grcagleaf/rlfstcag(nspt)
            end if


c allocate final growth among age/size classes
c wood growth (tgrwd) was allocated above
            if(anett.gt.0.)then
              do n=1,6
                frps=assim(n)/anett
                tgrcw(n,nsp)=frps * grcag(nsp)
                tgrgb(n,nsp)=tgrgb(n,nsp)+ frps * glfgr(nsp)
              end do
            end if

          end if
 

 
c end of growth section
 
 
c death section

c if soil frozen, no water stress (frozen water does not exert a pressure potential)
          if(stemp.le.0.)then
            wtr=1.
          else
            wtr=wtrlvl(nsp)
          end if
 
c leaves
          drwl=alint(wtr,drwatl(1,1,nspt),2)
          drtl=alint(temppl,drtmpl(1,1,nspt),2)

c short day induced dormancy after Aug. 1
          drph=0.
          if(dayldorm(nspt).gt.0.)then
            if(jday.gt.jdaydorm(1,nspt).and.jday.le.jdaydorm(2,nspt)
     -       .and.dayln.lt.dayldorm(nspt))drph=drphen(nspt)
          end if


          dr=amax1(drwl,drtl,drph)
          dthrt=1.-exp(-dr*dtmn)
          if(nwdysp(nspt).eq.0)then
            flbdb(nsp,1)=gbiom(nsp,nf)*dthrt
          else
            do n=1,6
              dthgbsz(n)=gbsize(nsp,n,nf)*dthrt
            end do
          end if

c roots
          drwr=alint(wtr,drwatr(1,1,nspt),2)
          drtr=alint(temppl,drtmpr(1,1,nspt),2)


c waterlogging - lack of O2 causes root death 
          drwlg=0.
          if(drwatrlog(nspt).gt.0.)then
            do l=1,3
              if(swtravg(nsub,nfac,l).gt..98*saturate(l,nst))then
                drwlg=drwlg+drwatrlog(nspt)*prootswl(nspt,l,nst)
              end if
            end do
          end if

          drrt=amax1(drwr,drtr,drwlg)
          dthrtf=1.-exp(-drrt*dtmn)
          if(dthrtf.ge..98)dthrtf=1.
          dthfr(nsp,1)=root(nsp,nf)*dthrtf

c herb stem, crown death 
          if(nwdysp(nspt).eq.0)then
c stems
            drws=alint(wtrlvl(nsp),drwats(1,1,nspt),2)
            drts=alint(temppl,drtmps(1,1,nspt),2)
            dr=amax1(drws,drts)
            dthrt=1.-exp(-dr*dtmn)
            if(dthrt.ge..98)dthrt=1.
            fwbdb(nsp,1)=wood(nsp,nf)*dthrt
            dthfw(nsp,1)=0.

c crowns 
            if(icrowns(nspt).eq.1)then
              rtcr=root(nsp,nf)/(crown(nsp,nf)+1.e-6)
c              if(rtcr.lt.rtcrwn(1,1,nspt))then
c MBC2026 S49 (notes/55): the .98->1 clamp is the near-total-death-FRACTION idiom
c (siblings :1020-22 dthrtf, :1030-32 dthrt, :1084-85), but here the pool multiply
c had already been folded in, so it clamped a MASS - capping crown death at 1 g/m2
c for any crown pool above ~1 g/m2. Clamp the fraction, then multiply.
                dthcrwf=1.-exp(-drcrwn(nspt)*dtmn)
                if(dthcrwf.ge..98)dthcrwf=1.
                dthcrw(nsp,1)=crown(nsp,nf)*dthcrwf
c              else
c                dthcrw(nsp,1)=0.
c              end if
            end if

c annuals - plant death at end of growth cycle 
           if(nannsp(nspt).eq.1)then
            shts=gbiom(nsp,nf)+dedb(nsp,nf)+wood(nsp,nf)+
     -        flowerseed(nsp,nf)
            seedsht=flowerseed(nsp,nf)/(shts+1.e-6)
c MBC2026 S49: drsdsht(1,1,nsp) -> (1,1,nspt) - drsdsht is (2,2,nsptx), 3rd dim is
c TYPE (every per-type alint table uses (1,1,nspt)). DEAD: nannsp=0 (no annuals). notes/55.
            drann=alint(seedsht,drsdsht(1,1,nspt),2)
            if(drann.gt.0.)then
              dthrt=1.-exp(-drann*dtmn)
              dlvs=dthrt*gbiom(nsp,nf)
              flbdb(nsp,1)=amax1(flbdb(nsp,1),dlvs)
              dstm=dthrt*wood(nsp,nf)
              fwbdb(nsp,1)=amax1(fwbdb(nsp,1),dstm)
              drts=dthrt*root(nsp,nf)
              dthfr(nsp,1)=amax1(dthfr(nsp,1),drts)
              if(icrowns(nspt).eq.1)then
c MBC2026 S49 (notes/55): dcrw is a CROWN death but was accumulated into dthcr
c (coarse ROOT death). Its siblings above route each pool to its own flow
c (dlvs->flbdb, dstm->fwbdb, drts->dthfr), so crown belongs in dthcrw. DEAD in this
c deck: annuals only (nannsp=0).
                dcrw=dthrt*crown(nsp,nf)
                dthcrw(nsp,1)=amax1(dthcrw(nsp,1),dcrw)
              end if
            end if
            

           end if



          end if

c woody plant wood/stem death  
          if(nwdysp(nspt).ge.1)then

            dthfwsz=0
            dthcwsz=0
            dthcgsz=0

c fine branch and CAG death due to water stress and temperature
            drws=alint(wtrlvl(nsp),drwats(1,1,nspt),2)
            drts=alint(temppl,drtmps(1,1,nspt),2)
            dr=amax1(drws,drts)
            dthrt=1.-exp(-dr*dtmn)
            if(dthrt.ge..98)dthrt=1.
            fwbdb(nsp,1)=0.
            do n=1,6
              nsiz=npsize(n,nsp,nfac,nsub)
              pfw=wood(nsp,nf)/(wood(nsp,nf)+woodcrs(nsp,nf)+1.e-6)
              dthfwsz(n)=wdsize(nsp,n,nf)*pfw * dthrt
              dthcgsz(n)=dthrt*cwsize(nsp,n,nf)
            end do
              
c coarse wood and root death due to water stress
c attached leaf, fine branch and root also dies
            drw=alint(wtrlvl(nsp),ewcwdth(1,1,nspt),2)

            if(drw.gt.0.)then
              do n=1,6
                nsiz=npsize(n,nsp,nfac,nsub)
                dr=drcwdsiz(nsiz,nspt)*drw
                dthrt=1.-exp(-dr*dtmn)
                dthrt=amin1(.98,dthrt)
                dcw=dthrt*wdsize(nsp,n,nf)*(1.-pfbrbra(nsiz,nspt))
                dthcwsz(n)=amax1(dthcwsz(n),dcw)
                dfw=dthrt*wdsize(nsp,n,nf)*pfbrbra(nsiz,nspt)
                dthfwsz(n)=amax1(dthfwsz(n),dfw)
                dcg=dthrt*cwsize(nsp,n,nf)
                dthcgsz(n)=amax1(dthcgsz(n),dcg)
                dgb=dthrt*gbsize(nsp,n,nf)
                dthgbsz(n)=amax1(dthgbsz(n),dgb)
              end do
            end if

c coarse, fine wood and coarse root death due to low fine root proportion
c to prevent disproportionately large coarse root and stem mass 
c relative to small amounts of leaves and fine roots (preserving allometry)
            pfrt=root(nsp,nf)/(root(nsp,nf)+rootcrs(nsp,nf)+1.e-6)
            pfrtx=pfrt/pfinert(nspt)
            if(pfrtx.lt.dthlowroots(1,2))then
              dthrt=alint(pfrtx,dthlowroots,2)*dtmn
              dthcr(nsp,1)=dthrt*rootcrs(nsp,nf)
              do n=1,6
                if(tnum(nsp,n,nf).gt.0.)then
                  nsiz=npsize(n,nsp,nfac,nsub)
                  dcw=dthrt*wdsize(nsp,n,nf)*(1.-pfbrbra(nsiz,nspt))
                  dthcwsz(n)=amax1(dthcwsz(n),dcw)
                  dfw=dthrt*wdsize(nsp,n,nf)*pfbrbra(nsiz,nspt)
                  dthfwsz(n)=amax1(dthfwsz(n),dfw)
                  dcg=dthrt*cwsize(nsp,n,nf)
                  dthcgsz(n)=amax1(dthcgsz(n),dcg)
                  dgb=dthrt*gbsize(nsp,n,nf)
                  dthgbsz(n)=amax1(dthgbsz(n),dgb)
                end if
              end do
            end if

c sum up death over size classes
            dthcw(nsp,1)=0.
            dthfw(nsp,1)=0.
            dthcg(nsp,1)=0.
            flbdb(nsp,1)=0.
            do n=1,6
              dthfw(nsp,1)=dthfw(nsp,1)+dthfwsz(n)
              dthcw(nsp,1)=dthcw(nsp,1)+dthcwsz(n)
              dthcg(nsp,1)=dthcg(nsp,1)+dthcgsz(n)
              flbdb(nsp,1)=flbdb(nsp,1)+dthgbsz(n)
            end do
  

c coarse wood and root nitrogen loss, fine root and stem N is handled below
            dthncr(nsp,1)=dthcr(nsp,1)*cwrnc(nspt)
            dthncw(nsp,1)=dthcw(nsp,1)*cwrnc(nspt)

      
            if(plnc(nsp).lt.cwrnc(nspt))then
              dthncr(nsp,1)=dthcr(nsp,1)*plnc(nsp)    
              dthncw(nsp,1)=dthcw(nsp,1)*plnc(nsp)
            end if


          end if
c end of woody stem death section


c update size class wood/stems
          if(nwdysp(nspt).ge.1)then

            do n=1,6
              nsiz=npsize(n,nsp,nfac,nsub)
              delb=tgrwd(n,nsp)-(dthfwsz(n)+dthcwsz(n))
              if(wdsize(nsp,n,nf)+delb.lt.0.)then
                delb= -wdsize(nsp,n,nf)*.95
              end if
              wdsize(nsp,n,nf)=wdsize(nsp,n,nf)+delb
              wdsize(nsp,n,nf)=amax1(0.,wdsize(nsp,n,nf))
c keep size in bounds - a numerical issue
c the 1.01 
              if(tnum(nsp,n,nf).ge.1.)then
                plsize=wdsize(nsp,n,nf)*1.e6/tnum(nsp,n,nf)
                if(plsize.gt.1.01*sbsize(6,nspt))then
c                  wdsize(nsp,n,nf)=1.01*sbsize(6,nspt)*tnum(nsp,n,nf)*1.e-6
                end if
               end if
             

c diameter change - based on g/tree growth increment
c g/plant = g/m2 subarea *  km2 subarea/tree * m2/km2
c   report as net change in wood mass, or wood growth before wood death
c             delbtw=delb*1.e6/(tnum(nsp,n,nf)+1.e-6)
              delbtw=tgrwd(n,nsp)*1.e6/(tnum(nsp,n,nf)+1.e-6)
c mm=g/plant * mm/g
              dincr(n,nsp)=delbtw/wdpmm(nsiz,nspt)
              if(month.eq.1.and.ntim.eq.1)dincrt(nsp,n,nf)=0
              dincrt(nsp,n,nf)=dincrt(nsp,n,nf)+dincr(n,nsp)


c update leaf
              delg=tgrgb(n,nsp)-dthgbsz(n)
              if(gbsize(nsp,n,nf)+delg.lt.0.)then
                delg = -gbsize(nsp,n,nf)*.999
              end if
              gbsize(nsp,n,nf)=gbsize(nsp,n,nf)+delg
              gbsize(nsp,n,nf)=amax1(0.,gbsize(nsp,n,nf))

c update cagw
              delc=tgrcw(n,nsp)-dthcgsz(n)
              if(cwsize(nsp,n,nf)+delc.lt.0.)then
                delc = -cwsize(nsp,n,nf)*.999
              end if
              cwsize(nsp,n,nf)=cwsize(nsp,n,nf)+delc
              cwsize(nsp,n,nf)=amax1(0.,cwsize(nsp,n,nf))

           
            end do

c check if sum of size class increments = aggregate state variable increment
c for debugging
            ichk=0
            if(ichk.eq.1)then
              tg1=0
              tg2=0
              tg3=0
              td1=0
              td2=0
              td3=0
              do n=1,6
                tg1=tg1+tgrwd(n,nsp)
                tg2=tg2+tgrcw(n,nsp)
                tg3=tg3+tgrgb(n,nsp)
                td1=td1+dthfwsz(n)+dthcwsz(n)
                td2=td2+dthcgsz(n)
                td3=td3+dthgbsz(n)
              end do
              write(39,*)'c1',tg1,wdgrc(nsp)+wdgrf(nsp),
     -         td1,dthfw(nsp,1)+dthcw(nsp,1)
              write(39,*)'c2',tg2,grcag(nsp),td2,dthcg(nsp,1)
              write(39,*)'c3',tg3,glfgr(nsp)+grinrt(nsp),
     -         td3,flbdb(nsp,1)
            end if

          end if
c end of woody size update section



c calculate dead N/B ratios

c nitrogen lost during death of tissues on a live plant
c N conservation diminishes if plant n/b is high
          rnb=(actvbnc(nsp)-actvnbmn(nspt))/
     -        (actvnbmx(nspt)-actvnbmn(nspt))

          rnb=amin1(1.,rnb)

c leaves - varies between min and max depending on active n/b ratio
c  variance set to +- 15% of the fixed value
c         dnbl=dlnb(nspt)
          dnbl=dlnb(nspt)*.9*(1.-rnb) + dlnb(nspt)*1.05*rnb
c stems - fixed value
          dnbw=dwnb(nspt)
c crowns - fixed value
          if(nwdysp(nspt).eq.0)then
            dnbcrw=dcrwnnb(nspt)
          end if

c roots - varies between fixed value and the active n/b
c  depending on active n/b
          if(actvbnc(nsp).gt.drnb(nspt))then
            dnbr=drnb(nspt)*(1.-rnb)+actvbnc(nsp)*rnb
          else
            dnbr=drnb(nspt)
          end if

c this prevents plant n from going below the min and going negative
c due to n loss in death          
          if(actvbnc(nsp).le.actvnbmn(nspt))then
            dnbl=amin1(dnbl,plnc(nsp))
            dnbr=amin1(dnbr,plnc(nsp))
            dnbw=amin1(dnbw,plnc(nsp))
            if(nwdysp(nspt).eq.0)then
              dnbcrw=amin1(dnbcrw,plnc(nsp))
            end if
          end if
          if(actvbnc(nsp).lt.actvnbmn(nspt).and.nwdysp(nspt).ge.1)then
            dnbl=amin1(dnbl,cwrnc(nspt),0.)
            dnbr=amin1(dnbr,cwrnc(nspt),0.)
            dnbw=amin1(dnbw,cwrnc(nspt),0.)
          end if



c now calculate the flows

c live tissues

c leaves
          flndn(nsp,1)=flbdb(nsp,1)*dnbl
c fine roots
          dthnfr(nsp,1)=dthfr(nsp,1)*dnbr
c crowns
          if(nwdysp(nspt).eq.0)then
c MBC2026 D-90 (notes/54 F7): was dthncrw(nsp,1)=dthncrw(nsp,1)*... -- self-
c referential, so crown death N stayed identically 0. Every sibling N flow is
c N=biomass*ratio (lines 1298,1300,1308,1313); twins Fireresp.f:620/consume.f:1016
c use dthcrw. The crown carbon flowed to litter but its N never did.
            dthncrw(nsp,1)=dthcrw(nsp,1)*dnbcrw
          end if
c fine wood/stem
c herbaceous stem flows to dead, not litter
          if(nwdysp(nspt).eq.0)then
            fwndn(nsp,1)=fwbdb(nsp,1)*dnbw
            dthnfw(nsp,1)=0.
c woody stem flows to litter, not dead
          else if (nwdysp(nspt).ge.1)then
            fwndn(nsp,1)=0.
            dthnfw(nsp,1)=dthfw(nsp,1)*dnbw
          end if

c find total active biomass and n dying
           dedbt=flbdb(nsp,1)+dthfr(nsp,1)
           if(nwdysp(nspt).eq.0)then
             dedbt=dedbt+fwbdb(nsp,1)
           else 
             dedbt=dedbt+dthfw(nsp,1)
           end if
      
 
c transfer standing dead to litter
          if(nwdysp(nspt).eq.0)then
            if(snowat(nf).gt.0.)then
              snwf=alint(snowat(nf),snowdeadfall(1,1,nspt),2)
            else
              snwf=0.
            end if
            fallrt=amax1(falr(nspt),snwf)
          else
            fallrt=falr(nspt)
          end if
          fdbltb(nsp,1)=dedb(nsp,nf)*fallrt*dtmn
          fdbltb(nsp,1)=amin1(fdbltb(nsp,1),dedb(nsp,nf))
c dead shoot N flow to litter
          if(dedb(nsp,nf).gt.0.)
     -     fdnltn(nsp,1)=(dedn(nsp,nf)/dedb(nsp,nf))*fdbltb(nsp,1)

c transfer flower mass to litter, fruit to the ground, and seeds to the seed bank at a fixed rate
          if(flowerseed(nsp,nf).gt.0.)then


            if(nwdysp(nspt).eq.0)then
              sdflrt=amax1(flowerseedfall(nspt),fallrt)
              trepfall=flowerseed(nsp,nf)*sdflrt*dtmn
              trepfall=amin1(flowerseed(nsp,nf),trepfall)
c for woodies, seed fall starts when reach ratio of repro:stems and continues
c thereafter until reach .01*rrpstm
            else
              rrplf=flowerseed(nsp,nf)/(gbiom(nsp,nf)+1.e-6)
              rrpst=flowerseed(nsp,nf)/(wood(nsp,nf)+1.e-6)
              rrplvs=rrpstm(nspt)/rlfstm(nspt)
              if(rrplf.gt.2.*rrplvs.or.rrpst.ge.rrpstm(nspt).
     -           or.iseedfall(nsp,nf).eq.1)then
                iseedfall(nsp,nf)=1
                sdflrt=flowerseedfall(nspt)
                trepfall=flowerseed(nsp,nf)*sdflrt*dtmn
                trepfall=amin1(flowerseed(nsp,nf),trepfall)
              else
                trepfall=0.
              end if
              if(rrpst.lt..01*rrpstm(nspt))then
c MBC2026 flower fall bound (C-26, form C; R-452, R-097): below 1 % of the ratio
c of flowers and seeds to stems the week's fall was set to 1 g/m2
c whatever the slot held. The excess over flowerseed left the pool
c below zero, bupdate's floor made it back from nothing (ledger item
c K_FS), and fruit and seed bank got that carbon with almost no N.
c Now the fall is at most what the slot holds, the bound the two
c branches above already apply. iseedfall is unchanged. Old line:
c               trepfall=1.
                trepfall=amin1(1.,flowerseed(nsp,nf))
                iseedfall(nsp,nf)=0
              end if
            end if
            frbltb(nsp)=trepfall*prflower(nspt)
            frbfruit(nsp)=trepfall*prfruit(nspt)
            frbseed(nsp)=trepfall*prseed(nspt)
            frnltn(nsp)=frbltb(nsp)*flowernb(nspt)
            frnfruit(nsp)=frbfruit(nsp)*fruitnb(nspt)
            frnseed(nsp)=frbseed(nsp)*seednb(nspt)
            tnflw=frnltn(nsp)+frnfruit(nsp)+frnseed(nsp)
            if(tnflw.gt.flowerseedn(nsp,nf).and.tnflw.gt.0.)then
              r=flowerseedn(nsp,nf)/tnflw
              frnltn(nsp)=r*frnltn(nsp)
              frnfruit(nsp)=r*frnfruit(nsp)
              frnseed(nsp)=r*frnseed(nsp)
            end if

          end if

c transfer fruit on ground to litter at a fixed rate
          if(fruit(nsp,nf).gt.0.)then
            ffbltb(nsp)=fruit(nsp,nf)*fruitdecay(nspt)*dtmn
            ffbltb(nsp)=amin1(ffbltb(nsp),fruit(nsp,nf))
c MBC2026 fruit/seed-bank N (C-26, form B; R-452, R-097): the fruit's N went to
c litter at the fixed concentration fruitnb whatever fruitn held,
c while the N coming in had been cut to what the flower pool held
c (r above), so fruitn fell below zero with nothing to stop it. Now
c the N leaves at the pool's own concentration fruitn/fruit, in the
c share of the carbon that leaves (none if fruitn is not above 0).
c fruit > 0 in this block and ffbltb <= fruit, so the ratio is at
c most 1. The carbon lines above are unchanged. Old line:
c           ffnltn(nsp)=ffbltb(nsp)*fruitnb(nspt)
            ffnltn(nsp)=ffbltb(nsp)/fruit(nsp,nf)*
     -       amax1(0.,fruitn(nsp,nf))
          end if

c transfer seedbank to litter at a fixed rate
          if(seedbank(nsp,nf).gt.0.)then
            fsbltb(nsp)=seedbank(nsp,nf)*seeddecay(nspt)*dtmn
            fsbltb(nsp)=amin1(fsbltb(nsp),seedbank(nsp,nf))
c MBC2026 fruit/seed-bank N (C-26, form B; R-452, R-097): as for the fruit, the
c seed bank's N leaves at the pool's own concentration seedbankn/
c seedbank (seedbank > 0 here, fsbltb <= seedbank). Old line:
c           fsnltn(nsp)=fsbltb(nsp)*seednb(nspt)
            fsnltn(nsp)=fsbltb(nsp)/seedbank(nsp,nf)*
     -       amax1(0.,seedbankn(nsp,nf))
          end if
 
c total above and belowground npp this time step
c MBC2026 C-6 (notes/211): grinrt (leaf growth from reserves) is left
c out of shgr, because the three reporting sites (Accum.f, Svland.f)
c add it to shgr themselves: it was counted twice (M-461)
          shgr(nsp)=glfgr(nsp)+wdgr(nsp)
          sdgr(nsp)=seedgr(nsp)
          blgr(nsp)=rtgr(nsp)
          if(nwdysp(nspt).ge.1)blgr(nsp)=blgr(nsp)+grinrt(nsp)
 
        end if
 
2     continue
 
 
      return
      end


