      subroutine hrbshoot(nf,nfac,nveg,cvr)
c herbaceous germination and establishment
      include 'arraysiz.inc'
c MBC2026 A-13 (notes/153): carbon ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'plprm.inc'
      include 'species.inc'
      include 'runcon.inc'
      include 'csom.inc'
      include 'effnpp.inc'
      include 'tvars.inc'
 
      dtyr=dtmn/365.

      herbtot=0
      do nsp=1,nspmx
        nspt=nspec(nsp,nf)
        if(nspt.ne.0)then
           herbtot=herbtot+root(nsp,nf)
        end if
      end do
      herbtot=herbtot/(cvr +1.e-6)

      totlitbio=(smetcis(1,nf)+sstrcis(1,nf))*2.5/cvr

      do nsp=1,nspmx


        nspt=nspec(nsp,nf)
        if(nspt.gt.0)then
          if(nwdysp(nspt).eq.0)then



c competition for space
            efhb=alint(herbtot,ehrbeb(1,1,nspt),2)

c effect of litter
            eflitr=alint(totlitbio,elitreb(1,1,nspt),2)


c exogenous seed rain in g /m2 
            sdrn=exog_seed_repro(nspt)* efhb*eflitr*dtyr
            seedbank(nsp,nf)=seedbank(nsp,nf)+sdrn*cvr
            if(lgc_onc.ne.0)call lgcb(lgc_srsb,sdrn*cvr,nf)
            seedbankn(nsp,nf)=seedbankn(nsp,nf)+sdrn*seednb(nspt)
            if(lgc_onn.ne.0)call lgcb(lgc_nsrn,sdrn*seednb(nspt),nf)


c germination -
c convert to seedling root, crown and leaf biomass 
            efw=alint(wtrlvltop(nsp),ewgrmb(1,1,nspt),2)
            estab=hbgerm(nspt)*seedbank(nsp,nf)*efw*eftp(nsp)*dtmn
            estab=amin1(estab,seedbank(nsp,nf))

            if(estab.gt.0.)then

              prts=1./(1.+shootrt(nspt))
              rtnew=prts*estab
              shnew=(1.-prts)*estab
              if(icrowns(nspt).eq.1)then
                crnew=rtcrwn(1,1,nspt)*rtnew
                pcrw=crnew/(crnew+rtnew+shnew+1.e-6)
                crnew=pcrw*estab
                rtnew=prts*(1.-pcrw)*estab
                shnew=(1.-prts)*(1.-pcrw)*estab
              else
                crnew=0.
              end if
            
              root(nsp,nf)=root(nsp,nf)+rtnew
              crown(nsp,nf)=crown(nsp,nf)+crnew
              gbiom(nsp,nf)=gbiom(nsp,nf)+shnew
              seedbank(nsp,nf)=seedbank(nsp,nf)-estab
              if(lgc_onc.ne.0)call lgcb(lgc_gelf,shnew,nf)
              if(lgc_onc.ne.0)call lgcb(lgc_gefr,rtnew,nf)
              if(lgc_onc.ne.0)call lgcb(lgc_gecn,crnew,nf)

              germn(nsp)=estab*seednb(nspt)
              plantn(nsp,nf)=plantn(nsp,nf)+germn(nsp)
              seedbankn(nsp,nf)=seedbankn(nsp,nf)-germn(nsp)
              if(lgc_onn.ne.0)call lgcb(lgc_ngerm,germn(nsp),nf)

            end if

          end if
        end if

      end do  

      return
      end
