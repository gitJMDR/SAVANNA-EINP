      subroutine nupdate(nf,nfac,nsub,narea,ntim)
      include 'arraysiz.inc'
c MBC2026 A-13 (notes/153): carbon ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'blockout.inc'
      include 'runcon.inc'
      include 'tvars.inc'
      include 'csom.inc'
      include 'state.inc'
      include 'species.inc'
      include 'plprm.inc'
      include 'slprm.inc'
      include 'grdvar2.inc'
      include 'templit.inc'
      include 'sparfx.inc'
      include 'nflows.inc'
      include 'dectemp.inc'
      include 'effnpp.inc'
      include 'sppmix.inc'
c MBC2021
      include 'sysacc.inc'

      nveg=vegtype(nsub,narea)

      if(mtime.eq.mstrt)then
        if(nf.eq.nldiag)then
          tpltolt=0.
          tpltohb=0.
          tsltopl=0.
          tsltoplsp=0.
          twttosl=0.
          tdetolt=0.
          tpltode=0.
          tcombus=0.
          tlttosl=0.
          tpltoex=0.
          thbtosl=0.
          tnfix=0.
          tnfixa=0.
          tnfixs=0.
          tndrn=0.
          tnvol=0.
          tnurvol=0.
          tretranloss=0.
        end if
      end if


      do 81 nsp=1,nspmx
        nspt=nspec(nsp,nf)
        if(nspt.ne.0)then
          pltode=0.
          pltoalt=0.
          pltoblt=0.
          detoalt=0.
          rptoalt=0.
          wdtoalt=0
          retranloss=0.
c MBC2026 C-1 (notes/206): herb crown N to belowgr litter, debited below
          pltocrw=0.
c note- all fire-related losses from plantn are done in fireresp
          nlflw=3
          do  k=1,nlflw
c          plant to belowgr litter
            pltoblt=pltoblt+dthncr(nsp,k)+dthnfr(nsp,k)
c MBC2026 C-1 (notes/206): herb crown to belowgr litter, only where
c decomp.f passes it to partlitr (herb type, crown carbon > 0)
            if(nwdysp(nspt).eq.0.and.dthcrw(nsp,k).gt.0.)
     -        pltocrw=pltocrw+dthncrw(nsp,k)
c          leaf and herb stem to abvg standing dead
            pltode=pltode+flndn(nsp,k)+fwndn(nsp,k)
            wdtoalt=wdtoalt+fwndn(nsp,k)
c          leaf to litter
            pltoalt=pltoalt+flnltn(nsp,k)
c          fine and coarse wood to litter
            w=dthnfw(nsp,k)+dthncw(nsp,k)
            pltoalt=pltoalt+w
            wdtoalt=wdtoalt+w
c          standing dead to abvground litter flows
            detoalt=detoalt+fdnltn(nsp,k)
          end do
c repro (flower) to aboveground litter
          rptoalt=frnltn(nsp)
c seedbank to litter
          sbtoalt=fsnltn(nsp)
c plant to seed/flower/fruit
          pltosd=seedgr(nsp)*(prseed(nspt)*seednb(nspt)+
     -     prflower(nspt)*flowernb(nspt)+prfruit(nspt)*fruitnb(nspt))
c reproductive (fruit,seed) to seedbank, fruit on ground
          rptofruit=frnfruit(nsp)
          rptosdbnk=frnseed(nsp)
c fruit on ground to litter
          frttoalt=ffnltn(nsp)

c dead plant to herbivore
          detohb=herbrm(nsp)
c live plant to herbivore
          pltohb=herbrn(nsp)
c herbivore to urine/minerl
          hbtomn=(herbrn(nsp)+herbrm(nsp))*(1.-fecesfr)
c herbivore to feces
          hbtofec=(herbrn(nsp)+herbrm(nsp))*fecesfr
c total herbivore to soil
          hbtosl=hbtomn+hbtofec



c UPDATES
c in CSOM, all litter decomp is into sminerl(1,,)
c these flows handled here entirely - do subtractions and additions 

c fecal carbon
          fecesc=herbrf(nsp)*.4
          if(lgc_onc.ne.0)call lgcb(lgc_fec,fecesc,nf)
          call partlitr(1,nf,nveg,fecesc,hbtofec,feclig,9)
          if(lgc_onn.ne.0)call lgcb(lgc_nfec,hbtofec,nf)

c herbivore to urine/mineral N
          sminerl(1,1,nf)=sminerl(1,1,nf)+hbtomn
          if(lgc_onn.ne.0)call lgcb(lgc_nuri,hbtomn,nf)
c if modeling N losses and gains, assume 20% of urine N is volatilized

          if(inlossgn.eq.1)then
            uvol=urinevol*hbtomn
            sminerl(1,1,nf)=sminerl(1,1,nf)-uvol
            if(lgc_onn.ne.0)call lgcb(lgc_nuvol,uvol,nf)
c a fraction of retranslocation from leaves only
            retran=(pltode+pltoalt-wdtoalt)*
     -       (plfnb(nsp)-dlnb(nspt))/dlnb(nspt)
            retran=amax1(0.,retran)
            retranloss=retran*rtrnloss(nspt)
            plantn(nsp,nf)=plantn(nsp,nf)-retranloss
            if(lgc_onn.ne.0)call lgcb(lgc_nrtl,retranloss,nf)
            if(nf.eq.nldiag)then
              tretranloss=tretranloss+retranloss
            end if
          else
            uvol=0.
            retranloss=0.
          end if
          plantn(nsp,nf)=plantn(nsp,nf)-pltohb-pltode-pltosd
          if(lgc_onn.ne.0)call lgcb(lgc_nhbl,pltohb,nf)
          if(lgc_onn.ne.0)call lgcb(lgc_nlde,pltode,nf)
          if(lgc_onn.ne.0)call lgcb(lgc_npsd,pltosd,nf)
          flowerseedn(nsp,nf)=flowerseedn(nsp,nf)+pltosd
          dedn(nsp,nf)=dedn(nsp,nf)+pltode-detohb
          if(lgc_onn.ne.0)call lgcb(lgc_nhbd,detohb,nf)
c         dumhb=dumhb+pltohb+detohb-hbtosl
c these are flows to litter
c only do subtractions here, decomp does the addition to litter
          dedn(nsp,nf)=dedn(nsp,nf) -detoalt
          if(lgc_onn.ne.0)call lgcb(lgc_ndsdl,detoalt,nf)
          plantn(nsp,nf)=plantn(nsp,nf)-pltoalt-pltoblt
          if(lgc_onn.ne.0)call lgcb(lgc_ndpla,pltoalt,nf)
          if(lgc_onn.ne.0)call lgcb(lgc_ndplb,pltoblt,nf)
c MBC2026 C-1 (notes/206, M-192, M-193): decomp.f credits the N of
c a herb crown death (index 1 from producer.f, index 3 from consume.f)
c to belowgr litter through partlitr (ledger item LN_CN), but plantn
c was never debited, so every crown death created N. The debit sits
c here beside the root flows it joins in belowgr litter, under the
c conditions decomp uses, and is booked on N_DPLB. It may not take
c plantn below 0 (none if plantn is already negative): a clipped part
c stays created N and shows as LN_FR+LN_CR+LN_CN-N_DPLB > 0. A
c negative flow (from a negative plantn) is debited as it was credited.
          if(pltocrw.gt.0.)then
            crwdbt=amax1(0.,amin1(pltocrw,plantn(nsp,nf)))
          else
            crwdbt=pltocrw
          end if
          plantn(nsp,nf)=plantn(nsp,nf)-crwdbt
          if(lgc_onn.ne.0)call lgcb(lgc_ndplb,crwdbt,nf)

          flowerseedn(nsp,nf)=flowerseedn(nsp,nf)-rptoalt
          if(lgc_onn.ne.0)call lgcb(lgc_ndfsl,rptoalt,nf)
          seedbankn(nsp,nf)=seedbankn(nsp,nf)-sbtoalt
          if(lgc_onn.ne.0)call lgcb(lgc_ndsbl,sbtoalt,nf)
          fruitn(nsp,nf)=fruitn(nsp,nf)-frttoalt
          if(lgc_onn.ne.0)call lgcb(lgc_ndftl,frttoalt,nf)

c flows to fruit on ground and seedbank
          flowerseedn(nsp,nf)=flowerseedn(nsp,nf)-rptofruit-rptosdbnk 
          if(lgc_onn.ne.0)call lgcb(lgc_nfsft,rptofruit,nf)
          if(lgc_onn.ne.0)call lgcb(lgc_nfssb,rptosdbnk,nf)
          if(lgc_onn.ne.0)call lgcpre(flowerseedn(nsp,nf))
          if(flowerseedn(nsp,nf).lt.0.)flowerseedn(nsp,nf)=0.
          if(lgc_onn.ne.0)call lgcinc(lgc_nfsk,flowerseedn(nsp,nf),nf)

          fruitn(nsp,nf)=fruitn(nsp,nf)+rptofruit
c MBC2026 D-90 (notes/54 F9): RHS was seedbank (biomass) -- the seed N pool was
c overwritten with seed biomass every step. Line 138 above and the parallel
c fruitn line use seedbankn on both sides.
          seedbankn(nsp,nf)=seedbankn(nsp,nf)+rptosdbnk

c at very low dead biomass levels, nb can get out of range
          if(dedb(nsp,nf).lt..01)then
            dnb=dedn(nsp,nf)/(dedb(nsp,nf)+1.e-8)
            if(dnb.gt.dlnb(nspt))then
               x=dedn(nsp,nf)
               dedn(nsp,nf)=dlnb(nspt)*dedb(nsp,nf)
               sminerl(1,1,nf)=sminerl(1,1,nf)+(x-dedn(nsp,nf))
               if(lgc_onn.ne.0)call lgcb(lgc_ndnr,x-dedn(nsp,nf),nf)
            end if
          end if
 
c accumulators for diagnostic location N budget (incl. all spp)
          if(nf.eq.nldiag)then
            tpltolt=tpltolt +pltoalt+pltoblt+rptoalt+
     -      rptofruit+rptosdbnk
c MBC2026 C-1 (notes/206): the crown N debited above left the plant
            tpltolt=tpltolt+crwdbt
            tpltohb=tpltohb +detohb+pltohb
            tdetolt=tdetolt +detoalt
            tpltode=tpltode+pltode
c           thbtosl=thbtosl+pltohb+detohb
            thbtosl=thbtosl+hbtosl
            tnurvol=tnurvol+uvol
            if(ifire.eq.1)then
              tpltolt=tpltolt+dthncw(nsp,4)+dthnfw(nsp,4)+
     -          flnltn(nsp,4)+dthncr(nsp,4)+dthnfr(nsp,4)
              tdetolt=tdetolt+fdnltn(nsp,4)
              tpltode=tpltode+flndn(nsp,4)+fwndn(nsp,4)
            end if
          end if

        end if
81    continue
 
  
c accumulator for net N min - outside of species loop
      if(nf.eq.nldiag)then
        tlttosl=tlttosl+tnetmin(1)+tnetmin(2)
      end if

c MBC2021
      sumnmin=sumnmin+tnetmin(1)+tnetmin(2)
      if(lgc_onn.ne.0)call lgcb(lgc_nmnm,tnetmin(1)+tnetmin(2),nf)
      if(lgc_onn.ne.0)call lgcb(lgc_nmgm,grossmin(1)+grossmin(2),nf)
      if(iblockout.eq.1)then
        do iz=1,nblk
          if(inblock(narea,iz).eq.1)sumnmin_blk(iz)=sumnmin_blk(iz)+
     -     tnetmin(1)+tnetmin(2)
        end do
      end if


c equilibrate sminerl between surface litter and top soil layer
c in proportion to active litter 
      tminn=sminerl(1,1,nf)+sminerl(2,1,nf)
      tc=smetcis(1,nf)+sstrcis(1,nf)+ssom1ci(1,nf)+
     -   smetcis(2,nf)+sstrcis(2,nf)+ssom1ci(2,nf)
      tcsurf=smetcis(1,nf)+sstrcis(1,nf)+ssom1ci(1,nf)
      psurf=tcsurf/(tc+1.e-6)
      if(lgc_onn.ne.0)call lgcpre(sminerl(1,1,nf))
      sminerl(1,1,nf)=psurf*tminn
      sminerl(2,1,nf)=(1.-psurf)*tminn
      if(lgc_onn.ne.0)call lgcdec(lgc_neq,sminerl(1,1,nf),nf)



      return
      end

      subroutine diagnflw(nf,nfac,nsub,narea)
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'tvars.inc'
      include 'csom.inc'
      include 'state.inc'
      include 'species.inc'
      include 'nflows.inc'
      dimension tfacn(3)
c diagnostic output of accumulated N flows 
        tmtn=smetabe(1,1,nf)+smetabe(2,1,nf)
        tstn=sstruce(1,1,nf)+sstruce(2,1,nf)
        tacn=ssom1e(1,1,nf)+ssom1e(2,1,nf)
        tsom2n=ssom2e(1,nf)
        tsom3n=ssom3e(1,nf)
        tcrsn=scrswde(1,1,nf)+scrswde(2,1,nf)+sfbrwde(1,1,nf)
        call chkn(nsub,narea,tfacn,tsubn)
        tplntn=0.
        tdedn=0.
        tseedn=0.
        do nsp=1,nspmx
          nspt=nspec(nsp,nf)
          if(nspt.ne.0)then
            tplntn=tplntn+plantn(nsp,nf)
            tdedn=tdedn+dedn(nsp,nf)
            tseedn=tseedn+flowerseedn(nsp,nf)
          end if
        end do

c express as g/m2 facet or subarea - also see similar statement in nupdate
      if(idiagcvr.eq.1)then
        cvr=cvrfac(nfac,nsub,nadiag(1))
c express as g/m2 subarea
      else
        cvr=1
      end if


        write(50,340)datestr,sminerl(1,1,nf)/cvr,
     -   sminerl(2,1,nf)/cvr,sminerl(3,1,nf)/cvr,
     -   tmtn/cvr,tstn/cvr,tacn/cvr,tsom2n/cvr,tsom3n/cvr,tcrsn/cvr,
     -   tplntn/cvr,
     -   tdedn/cvr,tfacn(nfac)/cvr,tsltopl/cvr,tpltode/cvr,tpltolt/cvr,
     -   tdetolt/cvr,tpltohb/cvr,
     -   thbtosl/cvr,tlttosl/cvr,tcombus/cvr,tpltoex/cvr,
     -   tnfix/cvr,tnvol/cvr,tndrn/cvr,tnurvol/cvr,tretranloss/cvr,
     -   tsltoplsp(nspdiag)/cvr,twttosl/cvr
        write(78,341)datestr,tfacn(1),tfacn(2),tfacn(3),tsubn
340     format(a9,',',28(f11.2,','))
341     format(a9,',',4(f8.2,','))

c reset accumulators

c can also never reset, and make them run-long, which
c is useful for checking out N balances more accurately
        irunlong=0
        if(irunlong.eq.1)go to 90
        if(maccum(month).eq.1)then
          tpltolt=0.
          tpltohb=0.
          tsltopl=0.
          tdetolt=0.
          tpltode=0.
          tlttosl=0.
          tsltoplsp=0
          twttosl=0
          tcombus=0.
          tpltoex=0.
          thbtosl=0.
          tnfix=0.
          tndrn=0.
          tnvol=0.
          tnurvol=0.
          tretranloss=0.
        end if
90      continue


      return
      end

       
      
