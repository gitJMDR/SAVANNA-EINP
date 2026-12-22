      subroutine cantrans(narea,nf,nsub,nfac)
      include 'arraysiz.inc'
      include 'effnpp.inc'
      include 'plprm.inc'
      include 'templit.inc'
      include 'grdvar1.inc'
      include 'grdvar3.inc'
      include 'state.inc'
      include 'runcon.inc'
      include 'paccum.inc'
      include 'wdprm.inc'
      include 'laindx.inc'
      include 'watrfl.inc'
      include 'species.inc'
      real gs(nsppx),tr(nsppx)
c heat capacity of air 1012 J/kg/deg
c     data cp/1012./
c stephan-boltzman constant W/m2/deg**4 = J/m2/s/deg**4
      data sigma/5.5668e-8/
c albedos of veg and soil and snow
      data albveg/.23/
      data albsoil/.32/
      data albsnow/.5/
c inverse of the Diller(1968) eqn of esat vs T
      tesat(e)=237.3/( (17.27/alog(e/.61078))-1. )
      esat(t)=.61078*exp(17.27*t/(237.3+t))

      secday=3600.*dayln

c conversion constant of conductance/resistance between m-sec and molar units 
c where P is atmos pressure in kPa (Pearcy et al. 1989 p141)
c mol/m2/s = cm/s * .446* (273./(T+273)) * (P/101.3)
c          = m/s * 100cm/m * (.446*273/101.3) * P /(T+273)
c          = m/s * 120.2 * P /(T+273)
      cnv=120.2*press/(tday+273.)

c Calculate Net Radiation = absorbed shortwave + net longwave

c the "shade factors" are the transmittances of the canopy
c  ovshdfact(nsub,nfac) - overstory (woody) canopy
c  hbshdfact(nsub,nfac) - herbaceous canopy
c canshdfact(nsub,nfac) - total understory+overstory


c using flux per day 24 hrs in W/m2=J/m2/s 
      swrad24=swradint24


c shortwave absorbed by overstory
      swabsovr=swrad24*(1.-ovshdfact(nsub,nfac))*(1.-albveg)
c reflected by overstory
      swrefovr=swrad24*(1.-ovshdfact(nsub,nfac))*albveg

      sw_herb=swrad24-(swabsovr+swrefovr)

c      sum1=swabsovr+swrefovr+sw_herb

      if(snowat(nf).le.0.)then
c absorbed by herbaceous layer
        swabshrb=swrad24*ovshdfact(nsub,nfac)*
     -  (1.-hbshdfact(nsub,nfac))*(1.-albveg)

c reflected by herbaceous layer
        swrefhrb=swrad24*ovshdfact(nsub,nfac)*
     -  (1.-hbshdfact(nsub,nfac))*albveg

        sw_litr=sw_herb-(swabshrb+swrefhrb)
c        sw_litr2=swrad24*ovshdfact(nsub,nfac)*hbshdfact(nsub,nfac)

c        sum2=swrefhrb+swabshrb+sw_litr

c absorbed by litter
        swabsltr=sw_litr*
     -   (1.-litshdfact(nsub,nfac))*(1.-albveg)

c reflected by litter
        swrefltr=sw_litr*
     -   (1.-litshdfact(nsub,nfac))*albveg

        sw_soil=sw_litr-(swabsltr+swrefltr)
c        sw_soil2=swrad24*ovshdfact(nsub,nfac)*hbshdfact(nsub,nfac)*
c     -   litshdfact(nfac,nsub)

c        sum3=swrefltr+swabsltr+sw_soil

c absorbed by soil
         swabssoil=sw_soil*(1.-albsoil)
c reflected by soil
         swrefsoil=sw_soil*albsoil


c some verification outputs - uncomment some lines above first
c         write(39,*)'sw_comps ',swlitr,swlitr2,sw_soil,sw_soil2
c         write(39,*)'sum',swrad24,sum1,sw_herb,sum2,sw_litr,sum3
c         ch=swrad24-(swabsovr+swrefovr+swabshrb+swrefhrb+
c     -   swabsltr+swrefltr)
c         chk=swabssoil+swrefsoil+swabsovr+swrefovr+swabshrb+swrefhrb+
c     -   swabsltr+swrefltr
c         write(39,*)'ch',sw_soil,ch,swrad24,chk

      

c reflected from soil passing through litter
        soilref2hb=swrefsoil*litshdfact(nsub,nfac)


c herbaceous absorbtion of reflected from soil and litter
        hbabsref=(swrefltr+soilref2hb)*
     -   (1.-hbshdfact(nsub,nfac))*(1.-albveg)
c add to herb absorbtion
        swabshrb=swabshrb + hbabsref

c reflected from soil and litter passing through herbaceous
        soilref2ov=(swrefltr+soilref2hb)*hbshdfact(nsub,nfac)

c total upwelling to overstory
        up2ovr=swrefhrb+soilref2ov 

c overstory absorbtion of reflected from soil, litter, herbs
        ovabsref=up2ovr*(1.-ovshdfact(nsub,nfac))
c add to overstory absorbtion
        swabsovr=swabsovr+ovabsref

      end if


 
c if snow, assume snow covers herbs and soil
c and no herbaceous absorbtion or reflection
c if there is snow, herbs are probably not transpiring
      if(snowat(nf).gt.0)then
c reflected from surface
        swrefsurf=swrad24*ovshdfact(nsub,nfac)*albsnow
        swabshrb=0.
        swrefhrb=0.
        swabsltr=0.
        swabssoil=0.
c add reflected to overstory
        swrefsurfabs=(1.-ovshdfact(nsub,nfac))*(1.-albveg)*swrefsurf
        swabsovr=swabsovr + swrefsurfabs
      end if

c total absorbed
      swabs=swabsovr+swabshrb+swabsltr+swabssoil


c Net longwave radiation
c positive is downwards

c sky effective temperature - daytime  (see Chen and Coughenour 95)
      tskyc=1.2*tday-21. + 273.2
      tskyo=tday-2. + 273.2

c total sky longwave - fraction clear plus fraction cloudy
c convert cloudiness tenths to fraction
      frcld=cldsite/10. 
      skylw=sigma*(tskyc**4)*frcld + sigma*(tskyo**4)*(1.-frcld)

c simplifying assumtion - canopy and soil temp = air temp
      tsrf=tday+273.2
      if(snowat(nf).le.0.)then
        emit=.97*sigma*tsrf**4
        emitovr=emit
        emithrb=emit
        emitsoil=emit
        emitsurf=emit
      else
c       emitsn=sigma*273.**4
        emitsn=310.1
        emit=emitsn
        emitovr=emitsn
        emithrb=emitsn
        emitsoil=emitsn
        emitsurf=emitsn
      end if

c transmissivities of canopies - use same value as for short wave, see Chen and Coughenour GEMTM eqn20

      rlwabsovr=(1.-ovshdfact(nsub,nfac)) * (skylw - 2.*emitovr
     -    + emitsurf)

      rlwabshrb=(1.-hbshdfact(nsub,nfac)) * (skylw*ovshdfact(nsub,nfac)
     -    + emitovr*(1.-ovshdfact(nsub,nfac)) - 2.*emithrb + emitsoil)


c total radiation absorbed by overstory and herbaceous layers (net radiation of each)
      rnetovr=swabsovr+rlwabsovr
      rnethrb=swabshrb+rlwabshrb

c estimate of total net radiation flux above all vegetation 
      rnetlwd=(skylw-emit)*dayln/24.
      rnetd=swabs+rnetlwd

c add nite longwave
      tskycn=1.2*tnite-21. + 273.2
      tskyon=tnite-2. + 273.2
      skylwn=sigma*(tskycn**4)*frcld + sigma*(tskyon**4)*(1.-frcld)
      emitn=.97*sigma*(tnite+273.)**4
      rnetn=(skylwn-emitn)*(24.-dayln)/24.
      
      rnett=rnetd+rnetn



c some verification outputs
c      write(39,*)month,nyear,nfac 
c      write(39,*)'rnetovr rnethrb ',rnetovr,rnethrb,swrad24,
c     -swabs,swref,skylw
c      write(39,*)'rnetx',rnett,rnetd,rnetn,swabs,skylw,skylwn
c      write(39,*)'rnetov',nfac,rnetovr,swabsovr,rlwabsovr
c      write(39,*)'rnethb',nfac,rnethrb,swabshrb,rlwabshrb


c aerodynamic resistance
      call canht(nf,nfac,nsub,htcan,htsub,widlfav)
      windsp=wind(month)
      refht=2.+htcan
      call canra(1,refht,htcan,windsp,ra)

c subcanopy atmos resistance -
c from overstory canopy down to top of understory canopy
c treating this as another log windspeed profile is approximate, but
c OK for this model
      if(nfac.gt.1)then
        windsub=ucan(nfac,nsub)
        refht=2.+htsub
        call canra(1,refht,htsub,windsub,rasubcan)
      end if

c calculate conductances for each species
c canopy level conductance = sum of spp conductances*lai's
c (equiv to leaf resistances in parallel)
      gscan=0
      gshrb=0
      gsovr=0
      grnlait=0
      do nsp=1,nspmx
        nspt=nspec(nsp,nf)
        if(nspt.gt.0)then
c convert stom. cond from mol/m2/s to m/s
          gs(nsp)=cs(nsp)/cnv
c convert to ground area basis
          gscan=gscan+gs(nsp)*grnlai(nsp,nsub,nfac)
          if(nwdysp(nspt).eq.0)then
            gshrb=gshrb+gs(nsp)*grnlai(nsp,nsub,nfac)
          else
            gsovr=gsovr+gs(nsp)*grnlai(nsp,nsub,nfac)
          end if
          grnlait=grnlait+grnlai(nsp,nsub,nfac)
        end if
      end do

c calculate a canopy-scale ET (not used anywhere, but this would be it)
c canopy resistance
      rcan=1./(gscan+1.e-6)
      rnetall=rnetovr+rnethrb+swabsltr+swabssoil
      call penmont(rnetall,vdefday,rcan,ra,rhoday,gammaday,
     -   lambdaday,slpvptday,penmontet)

c compare rnet computed using 2 methods
c      write(39,*)'rnetall',rnetall,swabsovr,swabshrb,rlwabsovr,rlwabshrb
c      write(39,*)'rnett',rnett,swabs,rnetlwd,rnetn


c calculate canopy-scale ET for overstory and herbaceous layers
c net radiation to green leaves in each layer is prop to their lai*k 
      rcan=1./(gshrb+1.e-6)
      rahrb=ra
      if(nfac.ge.2)rahrb=ra+rasubcan
      rnethrbgrn=rnethrb*grnarkov(nsub,nfac)/(overark(nsub,nfac)+1.e-6)
      call penmont(rnethrb,vdefday,rcan,rahrb,rhoday,gammaday,
     -   lambdaday,slpvptday,penmontethrb)

      rcan=1./(gsovr+1.e-6)
      rnetovrgrn=rnetovr*grnarkun(nsub,nfac)/(herbark(nsub,nfac)+1.e-6)
      call penmont(rnetovr,vdefday,rcan,ra,rhoday,gammaday,
     -   lambdaday,slpvptday,penmontetovr)



c leaf scale Penman-Monteith
c based on net radiation absorbed by each species

      trtot=0
      trtothrb=1.e-6
      trtotovr=1.e-6


      do nsp=1,nspmx
        nspt=nspec(nsp,nf)
        if(nspt.gt.0)then


c determine if understory or overstory species
c and use appropriate atmos. resistance
          if(nfac.eq.1)then
            raa=ra
          end if
          if(nfac.eq.2)then
            if(nwdysp(nspt).le.1)then
              raa=rasubcan+ra
            else
              raa=ra
            end if
          end if
          if(nfac.eq.3)then
            if(nwdysp(nspt).eq.0)then
              raa=rasubcan+ra
            else
              raa=ra
            end if
          end if

c conductance (per m2 ground) for this species
          gssp=gs(nsp)*grnlai(nsp,nsub,nfac)

c resistance
          rsp=1./(gssp+1.e-6)

c net radiation (per m2 ground) absorbed by green leaves of this species
c is proportional to green lai*k in the canopy layer
          if(nwdysp(nspt).eq.0)then
            fr=grnarksp(nsp,nsub,nfac)/(grnarkun(nsub,nfac)+1.e-6)
            rnetsppgrn=rnethrb*fr
          else
            fr=grnarksp(nsp,nsub,nfac)/(grnarkov(nsub,nfac)+1.e-6)
            rnetsppgrn=rnetovr*fr
          end if


c ET in g/m2 /sec
          call penmont(rnetsppgrn,vdefday,rsp,raa,rhoday,gammaday,
     -       lambdaday,slpvptday,trleaf)

          tr(nsp)=trleaf          

          if(nwdysp(nspt).eq.0)then
            trtothrb=trtothrb+tr(nsp)
          else
            trtotovr=trtotovr+tr(nsp)
          end if
 
          trtot=trtot+tr(nsp)
     
c convert to mm/m2ground/d = kg/m2/d
c = g/m2/sec * sec/d * .001kg/g
          transp(nsp) = tr(nsp)*secday*.001 

        end if
      end do


c compare total ET from different methods/scales
c      write(39,334)month,nyear,nf,penmontet,penmontetovr,
c     -penmontethrb, penmontetovr+penmontethrb,trtot
c334   format('ET  ',i2,2x,i4,2x,i4,2x,5(f8.4,2x))


      return
      end



