      subroutine decomp(nf,nsub,nfac,narea,nveg,cvr)

c Decomposition of litter and soil organic matter, and soil N recycling.
c A version of Century Soil Organic Matter (CSOM) model of Bill Parton et al.,
c Colorado State University, developed by M. Coughenour.

      include 'arraysiz.inc'
c MBC2026 A-13 (notes/153): carbon ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'templit.inc'
      include 'plprm.inc'
      include 'wdprm.inc'
      include 'tvars.inc'
      include 'watrfl.inc'
      include 'pptwk.inc'
      include 'sparfx.inc'
      include 'runcon.inc'
      include 'species.inc'
      include 'csom.inc'
      include 'dectemp.inc'
      include 'state.inc'
      include 'slprm.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'cvars.inc'
      include 'nflows.inc'



      real decinv(2)
      real effan(3)
      real prf(3)
      real wfunc(3)
      real immobil
      real ps2s3(2),ps1s3(2)
      data fxmca/-.125/,fxmcb/.005/,fxmxs/.35/
      data ps1s3/.003,.032/
      data ps2s3/.003,.009/
      data peftxa/.25/,peftxb/.75/




      decodt=1./(12.*float(ndtmn))

c do not change the variable nsoil! - it is used as the total number of soil types elsewhere
      nsoiltp=nstp(nsub,narea)

 



c partition some of litter fall among facets
      prtree=wdcvr(nsub,narea)
      prshrb=shcvr(nsub,narea)
      prherb=1-prtree-prshrb


c if fmix=1, perfect mixing, litter flows to facets in prop to their cover
c if fmix=0, no mixing, litter only flows to the current facet
      fmix=fltrmix
      if(nfac.eq.1)then
         prf(2) = prtree * fmix
         prf(3) = prshrb * fmix
         prf(1) = 1 - prf(2) - prf(3)
      else if(nfac.eq.2)then
         prf(3) = prshrb * fmix
         prf(1) = prherb * fmix
         prf(2) = 1 - prf(1) - prf(3)
      else if(nfac.eq.3)then
         prf(1) = prherb * fmix
         prf(2) = prtree * fmix
         prf(3) = 1 - prf(1) - prf(2)
      end if

c this just cuts off litter input into a facet that is essentially 0 cover
c from other facets
      if(prtree.lt..01.and.nfac.ne.2)then
        prf(2)=0.
        prf(3)=prshrb
        prf(1)=1.-prshrb
      end if
      if(prshrb.lt..01.and.nfac.ne.3)then
        prf(3)=0.
        prf(2)=prtree
        prf(1)=1.-prtree
      end if
        

      do 1 nsp=1,nspmx
        nspt=nspec(nsp,nf)
        if(nspt.ne.0)then

          do nfac2=1,nfacet   
            if(prf(nfac2).gt.0.)then
              nfx=nfpnt(nfac2,nsub,narea)

c flows to litter - partition to structural and metabolic
c note units in litter and soil model are gC/m2 not gB/m2
c note there is no flow of CAG to litter - that is a dummy state variable
             nlflw=3
              do k=1,nlflw


c               fine roots
                dthc=dthfr(nsp,k)*.4*prf(nfac2)
                dthn=dthnfr(nsp,k)*prf(nfac2)
                if(lgc_onc.ne.0.and.dthc.gt.0.)
     -            call lgcb(lgc_lfr,dthc,nfx)
                if(lgc_onn.ne.0)call lgcln(lgc_nlnfr,dthc,dthn,nfx)
 

                if(dthc.gt.0.)
     -          call partlitr(2,nfx,nveg,dthc,dthn,frtlig(nspt),1)

c               crowns
                if(nwdysp(nspt).eq.0)then
                  dthc=dthcrw(nsp,k)*.4*prf(nfac2)
                  dthn=dthncrw(nsp,k)*prf(nfac2)
                  if(lgc_onc.ne.0.and.dthc.gt.0.)
     -              call lgcb(lgc_lcn,dthc,nfx)
                  if(lgc_onn.ne.0)call lgcln(lgc_nlncn,dthc,dthn,nfx)


                  if(dthc.gt.0.)
     -            call partlitr(2,nfx,nveg,dthc,dthn,fltlig(nspt),1)
                end if

 
c               standing dead leaf+stem
                dthc=fdbltb(nsp,k)*.4*prf(nfac2)
                dthn=fdnltn(nsp,k)*prf(nfac2)
                if(lgc_onc.ne.0.and.dthc.gt.0.)
     -            call lgcb(lgc_lsd,dthc,nfx)
                if(lgc_onn.ne.0)call lgcln(lgc_nlnsd,dthc,dthn,nfx)

                if(dthc.gt.0.)
     -          call partlitr(1,nfx,nveg,dthc,dthn,fltlig(nspt),3)
 

c               leaf
                dthc=flbltb(nsp,k)*.4*prf(nfac2)
                dthn=flnltn(nsp,k)*prf(nfac2)
                if(lgc_onc.ne.0.and.dthc.gt.0.)
     -            call lgcb(lgc_llf,dthc,nfx)
                if(lgc_onn.ne.0)call lgcln(lgc_nlnlf,dthc,dthn,nfx)
                if(dthc.gt.0.)
     -          call partlitr(1,nfx,nveg,dthc,dthn,fltlig(nspt),9)

c               fine branch/stem wood
c MBC2026 woody litter at 0.4 (C-27, W1; R-011): wood dying here is debited from
c the plant at the 0.4 carbon fraction every tissue uses, but was credited
c to the woody litter pools at 0.5, so a fifth of that carbon came from
c nothing. Credited at 0.4 now, here and for coarse roots and coarse wood
c below (and in Fireresp.f). The N lines are unchanged. Old line:
c               dthc=dthfw(nsp,k)*.5*prf(nfac2)
                dthc=dthfw(nsp,k)*.4*prf(nfac2)
                dthn=dthnfw(nsp,k)*prf(nfac2)
                sfbrwdc(1,nfx)=sfbrwdc(1,nfx)+dthc
                sfbrwde(1,1,nfx)=sfbrwde(1,1,nfx)+dthn
                if(lgc_onc.ne.0)call lgcb(lgc_lfw,dthc,nfx)
                if(lgc_onn.ne.0)call lgcb(lgc_nlnfw,dthn,nfx)
                
c               coarse roots
c MBC2026 woody litter at 0.4 (C-27, W1; R-011): as for fine branches above. Old line:
c               dthc=dthcr(nsp,k)*.5*prf(nfac2)
                dthc=dthcr(nsp,k)*.4*prf(nfac2)
                dthn=dthncr(nsp,k)*prf(nfac2)
                scrswdc(2,nfx)=scrswdc(2,nfx)+dthc
                scrswde(2,1,nfx)=scrswde(2,1,nfx)+dthn
                if(lgc_onc.ne.0)call lgcb(lgc_lcr,dthc,nfx)
                if(lgc_onn.ne.0)call lgcb(lgc_nlncr,dthn,nfx)

c               coarse wood 
c MBC2026 woody litter at 0.4 (C-27, W1; R-011): as for fine branches above. Old line:
c               dthc=dthcw(nsp,k)*.5*prf(nfac2)
                dthc=dthcw(nsp,k)*.4*prf(nfac2)
                dthn=dthncw(nsp,k)*prf(nfac2)
                scrswdc(1,nfx)=scrswdc(1,nfx)+dthc
                scrswde(1,1,nfx)=scrswde(1,1,nfx)+dthn
                if(lgc_onc.ne.0)call lgcb(lgc_lcw,dthc,nfx)
                if(lgc_onn.ne.0)call lgcb(lgc_nlncw,dthn,nfx)


              end do

c             flower
              dthc=frbltb(nsp)*.4*prf(nfac2)
              dthn=frnltn(nsp)*prf(nfac2)
              if(lgc_onc.ne.0.and.dthc.gt.0.)call lgcb(lgc_lfs,dthc,nfx)
              if(lgc_onn.ne.0)call lgcln(lgc_nlnfs,dthc,dthn,nfx)
              if(dthc.gt.0.)then
                call partlitr(1,nfx,nveg,dthc,dthn,fltlig(nspt),6)
              end if

c             fruit/pod on ground
              dthc=ffbltb(nsp)*.4*prf(nfac2)
              dthn=ffnltn(nsp)*prf(nfac2)
              if(lgc_onc.ne.0.and.dthc.gt.0.)call lgcb(lgc_lft,dthc,nfx)
              if(lgc_onn.ne.0)call lgcln(lgc_nlnft,dthc,dthn,nfx)
              if(dthc.gt.0.)then
                call partlitr(1,nfx,nveg,dthc,dthn,fltlig(nspt),7)
              end if

c             seedbank decay
              dthc=fsbltb(nsp)*.4*prf(nfac2)
              dthn=fsnltn(nsp)*prf(nfac2)
              if(lgc_onc.ne.0.and.dthc.gt.0.)call lgcb(lgc_lsb,dthc,nfx)
              if(lgc_onn.ne.0)call lgcln(lgc_nlnsb,dthc,dthn,nfx)
              if(dthc.gt.0.)then
                call partlitr(1,nfx,nveg,dthc,dthn,fltlig(nspt),8)
              end if


            end if
          end do

        end if
1     continue

      if(stemp.lt.tmaxd)then
        t1=(tmaxd-stemp)/(tmaxd-toptd)
        t2=exp(tshr/tshl*(1.-t1**tshl))
        tfunct=(t1**tshr)*t2
      else
        tfunct=0.
      end if

c water effect using soil moisture - 
      do l=1,3
        swc=swtravg(nsub,nfac,l)
        if(iwtable.eq.1)then
          swc=swc+wtblwt(l,nfac,nsub)
        end if
        rwc=(swc-wltp(l,nsoiltp))/(fcap(l,nsoiltp)-wltp(l,nsoiltp))
        rwc=amin1(rwc,1.)
        wfunc(l)=1./(1.+4.*exp(-6.*rwc))
      end do

c effect of anerobic conditions
      if(iwtable.eq.1)then
        do l=1,3
          if(wtblfr(l,nfac,nsub).gt.0.)then
            effan(l)=(wtblfr(l,nfac,nsub)*.3 +
     -               (1.-wtblfr(l,nfac,nsub))*1.)
          else
            effan(l)=1.
          end if
        end do
      end if
c MBC2026 C-7b (M-201, notes/212, notes/365): this loop set effan to 1 in
c every unsaturated layer, overwriting the water-table value set just above,
c so the water table never slowed decomposition. A saturated layer is still
c set to .3; otherwise the water-table value stands when iwtable is 1.
      do l=1,3
        if(swtravg(nsub,nfac,l).gt..98*saturate(l,nsoiltp))then
          effan(l)=.3
        else if(iwtable.ne.1)then
          effan(l)=1.
        end if
      end do


c weight water effect by root distribution - assumes SOM is correlated to root distrib.
c      nst=nstp(nsub,narea)
c      rtslay=0
c      do nsp=1,nspmx
c        nspt=nspec(nsp,nf)
c        if(nspt.gt.0)then
c          do l=1,3
c            rtslay(l)=rtslay(l)+root(nsp,nf)*prootswl(nspt,l,nst)
c          end do
c        end if
c      end do
c      rtstot=sum(rtslay)+1.e-6
c      wfunct=0
c      effant=0
c      do l=1,3
c        pdep(l)=rtslay(l)/rtstot
c        wfunct=wfunct + pdep(l)*wfunc(l)
c        effant=effant + pdep(l)*effan(l)
c      end do

c soil water layers 1 and 2 correspond to the soil layer (2) in decomp
c use soil water layer 1 for surface layer (1) defac

      defac(1)=tfunct*wfunc(1)*effan(1)
      
      thck1=dep1(nsoiltp)
      thck2=hdep(nsoiltp)-dep1(nsoiltp)
      wfunctsoil=(thck1*wfunc(1)+thck2*wfunc(2))/(thck1+thck2) 
      effant=(thck1*effan(1)+thck2*effan(2))/(thck1+thck2)
      defac(2)=tfunct*wfunctsoil*effant


            


      do 2 l=1,2

        tnetmin(l)=0.
        tminup(l)=0.
        grossmin(l)=0.
        tsoilresp(l)=0.

c som1 (microbe) decomp - goes to som2 and som3
c som1 n/c is always higher than som2 and som3, always mineralize n
        eftext=peftxa+peftxb*sand(l,nsoiltp)
        decart=dec3(l)*defac(l)*eftext*decodt
        tcdec=ssom1ci(l,nf)*decart

c respiration loss
        if(l.eq.1)p1co2=.6
        if(l.eq.2)p1co2=.17+.68*sand(2,nsoiltp)
        co2los=tcdec*p1co2

c net flow to SOM3
        fps1s3=ps1s3(1)+ps1s3(2)*clay(2,nsoiltp)
        tosom3net=tcdec*fps1s3*(1.+5.*(1.-effant))
c----------



c----------

c net flow to SOM2
        tosom2net=tcdec-co2los-tosom3net

        if(tcdec.gt.0.)then
          tndec=tcdec*ssom1e(l,1,nf)/(ssom1ci(l,nf)+1.e-6)
          demnsom2=tosom2net/rces2(1,nveg)
          demnsom3=tosom3net/rces3(1,nveg)

          demn=demnsom2+demnsom3

          if(tndec.gt.demn)then
            somtomin=tndec-demn
            smintosom=0.
          else
            smintosom=demn-tndec
            somtomin=0.
            if(smintosom.gt.0.)then
              if(smintosom.gt.sminerl(l,1,nf))then
                fr=sminerl(l,1,nf)/smintosom
                fr=amax1(0.,fr)
                smintosom=sminerl(l,1,nf)
                smintosom=amax1(0.,smintosom)
                tcdec=tcdec*fr
                tndec=tndec*fr
                tosom2net=tosom2net*fr
                tosom3net=tosom3net*fr
                demnsom2=demnsom2*fr
                demnsom3=demnsom3*fr
                co2los=co2los*fr
              end if
            end if
          end if

          tsoilresp(l)=tsoilresp(l)+co2los

          ssom1ci(l,nf)=ssom1ci(l,nf)-tcdec
          ssom2ci(nf)=ssom2ci(nf)+tosom2net
          ssom3ci(nf)=ssom3ci(nf)+tosom3net
          if(lgc_onc.ne.0)
     -      call lgcd4(lgc_ds1+(l-1)*4,nf,tcdec,tosom2net,tosom3net,
     -     co2los)

          ssom2e(1,nf)=ssom2e(1,nf)+demnsom2
          ssom3e(1,nf)=ssom3e(1,nf)+demnsom3
          ssom1e(l,1,nf)=ssom1e(l,1,nf)-tndec
          sminerl(l,1,nf)=sminerl(l,1,nf)+somtomin-smintosom
          if(lgc_onn.ne.0)
     -      call lgcn1(l,nf,tndec,demnsom2,demnsom3,somtomin,smintosom)

          grossmin(l)=grossmin(l)+tndec
          tnetmin(l)=tnetmin(l)+somtomin-smintosom

        end if


c metabolic decomp 
        decmrt=dec2(l)*defac(l)*decodt
        tcdec=smetcis(l,nf)*decmrt
        tcdec=amin1(tcdec,smetcis(l,nf))
        tcdec=amax1(tcdec,0.)
        tndec=tcdec*smetabe(l,1,nf)/(smetcis(l,nf)+1.e-6)
        tndec=amin1(tndec,smetabe(l,1,nf))
        tndec=amax1(tndec,0.)

c .55 is fraction respired (pmco2 in century)
        co2los=tcdec*.55

        tosom1net=tcdec-co2los
        demnsom1=tosom1net/rces1(1,nveg)

        if(tndec.gt.demnsom1)then
          somtomin=tndec-demnsom1
          smintosom=0
        else
          somtomin=0.
          smintosom=demnsom1-tndec
c reduce decomp if not enough mineral N
          if(smintosom.gt.sminerl(l,1,nf))then
            fr=sminerl(l,1,nf)/smintosom
            fr=amax1(0.,fr)
            smintosom=sminerl(l,1,nf)
            smintosom=amax1(0.,smintosom)
            tcdec=tcdec*fr
            tndec=tndec*fr
            tosom1net=tosom1net*fr
            demnsom1=demnsom1*fr
            co2los=co2los*fr
          end if

        end if

        tsoilresp(l)=tsoilresp(l)+co2los
        smetcis(l,nf)=smetcis(l,nf)-tcdec
        ssom1ci(l,nf)=ssom1ci(l,nf)+tosom1net
        if(lgc_onc.ne.0)
     -    call lgcd3(lgc_dm+(l-1)*3,nf,tcdec,tosom1net,co2los)

        smetabe(l,1,nf)=smetabe(l,1,nf)-tndec
        ssom1e(l,1,nf)=ssom1e(l,1,nf)+demnsom1
        sminerl(l,1,nf)=sminerl(l,1,nf)+somtomin-smintosom
        if(lgc_onn.ne.0)
     -    call lgcn2(l,nf,tndec,demnsom1,somtomin,smintosom)

        grossmin(l)=grossmin(l)+tndec
        tnetmin(l)=tnetmin(l)+somtomin-smintosom



c structural decomp - goes to som1 and som2
        rcesubstr=rcestr(1,nveg)
        call declig(l,nf,nveg,0,sstrcis(l,nf),sstruce(l,1,nf),
     -   sminerl(l,1,nf),ssom1ci(l,nf),ssom1e(l,1,nf),ssom2ci(nf),
     -   ssom2e(1,nf),defac(l),strlig(l,nf),decodt,grmin,immobil,
     -   rcesubstr,co2los1,co2los2)

        
        tsoilresp(l)=tsoilresp(l)+co2los1+co2los2
        grossmin(l)=grossmin(l)+grmin
        tnetmin(l)=tnetmin(l)-immobil
        tminup(l)=tminup(l)+immobil
      
c som2 (intermediate pool) decomp - to som1 and som3 

        if(l.eq.2)then

          dec2rt=dec5*defac(l)*decodt
          tcdec=ssom2ci(nf)*dec2rt

          if(tcdec.gt.0.)then

c .55 is fraction respired (p2co2 in century)
            co2los=tcdec*.55*effant

c net flow to SOM3
            fps2s3=ps2s3(1)+ps2s3(2)*clay(l,nsoiltp)
            tosom3net=tcdec*fps2s3*(1.+5.*(1.-effant))
c net flow to SOM1
            tosom1net=tcdec-co2los-tosom3net
c N flows
            demnsom1=tosom1net/rces1(1,nveg)
            demnsom3=tosom3net/rces3(1,nveg)
            tndec=tcdec*ssom2e(1,nf)/(ssom2ci(nf)+1.e-6)

            demn=demnsom1+demnsom3

            if(tndec.gt.demn)then
              somtomin=tndec-demn
              smintosom=0.
            else
              somtomin=0.
              smintosom=demn-tndec
            end if

c reduce decomp if not enough mineral N to support it via immobilization
            if(smintosom.gt.0.)then
              if(smintosom.gt.sminerl(l,1,nf))then
                fr=sminerl(l,1,nf)/smintosom
                fr=amax1(0.,fr)
                smintosom=sminerl(l,1,nf)
                smintosom=amax1(0.,smintosom)
                tcdec=tcdec*fr
                tndec=tndec*fr
                tosom1net=tosom1net*fr
                tosom3net=tosom3net*fr
                demnsom1=demnsom1*fr
                demnsom3=demnsom3*fr
                co2los=co2los*fr
              end if
            end if
c updates

            tsoilresp(l)=tsoilresp(l)+co2los

            ssom1ci(l,nf)=ssom1ci(l,nf)+tosom1net
            ssom3ci(nf)=ssom3ci(nf)+tosom3net
            ssom2ci(nf)=ssom2ci(nf)-tcdec
            if(lgc_onc.ne.0)
     -        call lgcd4(lgc_d2,nf,tcdec,tosom1net,tosom3net,co2los)

            ssom2e(1,nf)=ssom2e(1,nf)-tndec
            sminerl(l,1,nf)=sminerl(l,1,nf)-smintosom+somtomin
            ssom1e(l,1,nf)=ssom1e(l,1,nf) + demnsom1
            ssom3e(1,nf)=ssom3e(1,nf) + demnsom3
            if(lgc_onn.ne.0)
     -        call lgcn3(nf,tndec,demnsom1,demnsom3,somtomin,smintosom)

            grossmin(l)=grossmin(l)+tndec
            tnetmin(l)=tnetmin(l)+somtomin-smintosom

            tminup(l)=tminup(l)+smintosom

          end if

c SOM3 decomp
          dec3rt=dec4*defac(l)*decodt
          tcdec=ssom3ci(nf)*dec3rt

          if(tcdec.gt.0.)then
c .55 is fraction respired (p3co2 in century)
            co2los=tcdec*.55*effant

c net flow to SOM1
            tosom1net=tcdec-co2los

c N flows - mineralization if the decayed SOM3 holds more N than SOM1 takes
c with the C it gets, else immobilization. N enters SOM3 at C/N 8 (deck),
c but the pool starts at the soil's own C/N, mostly higher, and SOM1 needs
c C/N 4: so this step usually takes mineral N
            tndec=tcdec*ssom3e(1,nf)/(ssom3ci(nf)+1.e-6)
            demnsom1=tosom1net/rces1(1,nveg)
            if(tndec.gt.demnsom1)then
              somtomin=tndec-demnsom1
              smintosom=0.
            else
              somtomin=0.
              smintosom=demnsom1-tndec
            end if

c reduce decomp if not enough mineral N to support it via immobilization
            if(smintosom.gt.0.)then
              if(smintosom.gt.sminerl(l,1,nf))then
                fr=sminerl(l,1,nf)/smintosom
                fr=amax1(0.,fr)
                smintosom=sminerl(l,1,nf)
                smintosom=amax1(0.,smintosom)
                tcdec=tcdec*fr
                tndec=tndec*fr
                tosom1net=tosom1net*fr
                demnsom1=demnsom1*fr
                co2los=co2los*fr
              end if
            end if

c updates
            tsoilresp(l)=tsoilresp(l)+co2los

            ssom3ci(nf)=ssom3ci(nf)-tcdec
            ssom1ci(l,nf)=ssom1ci(l,nf)+tosom1net
            if(lgc_onc.ne.0)call lgcd3(lgc_d3,nf,tcdec,tosom1net,co2los)
            ssom1e(l,1,nf)=ssom1e(l,1,nf)+demnsom1
            ssom3e(1,nf)=ssom3e(1,nf)-tndec

            sminerl(l,1,nf)=sminerl(l,1,nf)+somtomin-smintosom
            if(lgc_onn.ne.0)
     -        call lgcn4(nf,tndec,demnsom1,somtomin-smintosom)
            grossmin(l)=grossmin(l)+tndec
            tnetmin(l)=tnetmin(l)+somtomin-smintosom

            tminup(l)=tminup(l)+smintosom

          end if

        end if


c invertebrate decomp or herbivory of structural litter
c C is respired, N is recycled
        decinv(l)=decinvrt(l)*tfunct*decodt
        decc=sstrcis(l,nf)*decinv(l)
        decc=amin1(decc,sstrcis(l,nf))
        decn=decc* sstruce(l,1,nf)/(sstrcis(l,nf)+1.e-6)
        sstruce(l,1,nf)=sstruce(l,1,nf)-decn
        sminerl(l,1,nf)=sminerl(l,1,nf)+decn
        if(lgc_onn.ne.0)call lgcniv(l,nf,decn)
        xx=sstrcis(l,nf)
        tnetmin(l)=tnetmin(l)+decn
        sstrcis(l,nf)=sstrcis(l,nf)-decc
        if(lgc_onc.ne.0)call lgcb(lgc_inv+l-1,decc,nf)
c MBC2026 C-5 (notes/210): this carbon was taken from structural litter
c and added nowhere (M-200). On the owner's decision D-FAB-J5 it is
c respired: added to the layer's soil respiration like every other
c respired flow here; its nitrogen is still mineralised above.
c tsoilresp is printed nowhere, so the carbon ledger (INV1, INV2) is
c where this flux is reported.
        tsoilresp(l)=tsoilresp(l)+decc
c add to flow used by N flow accumulator
        decstrn(l)=decstrn(l)+decn


2     continue

c decompose wood - much like century
c the ordering of surface decomp is first do fine then coarse (comp. for mineral N)
c  fine branch
      if(sfbrwde(1,1,nf).gt.0..and.sfbrwdc(1,nf).gt.0.)then
        rcesubstr=sfbrwdc(1,nf)/sfbrwde(1,1,nf)
        call declig(1,nf,nveg,1,sfbrwdc(1,nf),sfbrwde(1,1,nf),
     -  sminerl(1,1,nf),ssom1ci(1,nf),ssom1e(1,1,nf),ssom2ci(nf),
     -  ssom2e(1,nf),defac(1),.25,decodt,grmin,immobil,rcesubstr,
     -  co2los1,co2los2)
        tsoilresp(1)=tsoilresp(1)+co2los1+co2los2
        grossmin(1)=grossmin(1)+grmin
        tnetmin(1)=tnetmin(1)-immobil
        tminup(1)=tminup(1)+immobil
      end if
c  coarse wood
      if(scrswde(1,1,nf).gt.0..and.scrswdc(1,nf).gt.0.)then
        rcesubstr=scrswdc(1,nf)/scrswde(1,1,nf)
        call declig(1,nf,nveg,2,scrswdc(1,nf),scrswde(1,1,nf),
     -  sminerl(1,1,nf),ssom1ci(1,nf),ssom1e(1,1,nf),ssom2ci(nf),
     -  ssom2e(1,nf), defac(1),.25,decodt,grmin,immobil,rcesubstr,
     -  co2los1,co2los2)
        tsoilresp(1)=tsoilresp(1)+co2los1+co2los2
        grossmin(1)=grossmin(1)+grmin
        tnetmin(1)=tnetmin(1)-immobil
        tminup(1)=tminup(1)+immobil
      end if
c  coarse root
      if(scrswde(2,1,nf).gt.0..and.scrswdc(2,nf).gt.0.)then
        rcesubstr=scrswdc(2,nf)/scrswde(2,1,nf)
        call declig(2,nf,nveg,3,scrswdc(2,nf),scrswde(2,1,nf),
     -  sminerl(2,1,nf),ssom1ci(2,nf),ssom1e(2,1,nf),ssom2ci(nf),
     -  ssom2e(1,nf), defac(2),.25,decodt,grmin,immobil,rcesubstr,
     -  co2los1,co2los2)
        tsoilresp(2)=tsoilresp(2)+co2los1+co2los2
        grossmin(2)=grossmin(2)+grmin
        tnetmin(2)=tnetmin(2)-immobil
        tminup(2)=tminup(2)+immobil
      end if

c .....................................................................
c section pertaining to N gains and losses from system
c if off, then all N is retained, none added
      if(inlossgn.eq.1)then
c remember all state variables are g/m2 subarea, not facet
c so need to convert deposition inputs to g/m2 subarea
c losses are OK since they are rates based on g/m2 subarea state variables

c       tminerl=sminerl(1,1,nf)+sminerl(2,1,nf)+sminerl(3,1,nf)

c volitization - as in Century, prop to gross N mineraliz
        do l=1,2
          volitn(l)=vlossg*grossmin(l)
          volex=vlosse*sminerl(l,1,nf)*decodt
          volitn(l)=volitn(l)+volex
          volitn(l)=amin1(volitn(l),sminerl(l,1,nf))
          volitn(l)=amax1(0.,volitn(l))
          sminerl(l,1,nf)=sminerl(l,1,nf)-volitn(l)
          if(lgc_onn.ne.0)call lgcb(lgc_nvol+l-1,volitn(l),nf)
        end do

c fixation - deposition as in Century simple annual method
c intercept is a yearly rate, slope is based on mm of precip
c pptnfxa is like epnfa in Century but units of slope here are mm not cm precip
c note using precip after redistribution on landscape
        dtyr=dtmn/365.
        dtmon=1./float(ndtmn)
        fixa=pptnfxa(1)*dtyr  + pptnfxa(2)*pptdt(narea)
    
        fixa=amax1(0.,fixa)

c symbiotic fixation based on plant biomass
c as in century but no effect of N/P ratio - is rarely used
c use only if know P is high
c fxmca fxmcb fxmxs are parms in century
        if(iplantfx.eq.1)then
c prop to herb plus non-evergreen woody biomass
          tbio=0
          do nsp=1,nspmx
            nspt=nspec(nsp,nf)
            if(nspt.gt.0)then
              if(nwdysp(nspt).eq.0.or.
     -          (nwdysp(nspt).gt.0.and.ievrgrn(nspt).eq.0))then
                tbio=tbio+gbiom(nsp,nf)+dedb(nsp,nf)
              end if
            end if
          end do
          tbioc=tbio*.4

c phosphorous limitation - turn off for now
c          iphosph=0
c          if(iphosph.gt.0)then
c            rmnpl1=sminerl(2,1,nf)/sminerl(2,2,nf) * fsfunc
c            if(rmnpl1.gt.0.)then
c pslsrb in Century - slope term which controls the fraction of mineral
c         P  that is in labile. (is =1. mostly, so ignore it)
c sorpmx - the maximum P sorption potential for a soil.
c              fsfunc = sminerl(1,1,nf)/sorpmx(nsoiltp)
c              fsfunc=amax1(fsfunc,.01)
c              fsfunc=amin1(fsfunc,1.)
c              rmnpl1=fsfunc*rmnpl1
c              x=-alog(rnpml1))/7.)-.2)
c              wdfnp=amin1(1.,x)
c            else
c              wdfnp=1.
c            end if
c          else
            wdfnp=1.
c          end if

c fxmca fxmcb fxmxs are fixed parms in century
c fxmca =-.125 ,fxmcb=.005
c THIS CODE DOES NOT MAKE SENSE - there is a comment in Cent 4 
c that fxmca and b should refere to water, not biomass
c what is biof? why 1-biof? dtmon should be mult by fxbiom not biof?
          biof=(fxmca + fxmcb*tbioc) * dtmon
          fxbiom=1-biof
          fxbiom=amin1(1.,fxbiom)
          if(fxbiom.lt.0..or.stemp.lt.7.5)then
            fwdfx=0.
          else
            fwdfx=wdfnp*fxbiom
          end if
          fixs=fxmxs*fwdfx

c symbiotic fixation based on precip
c pptnfxs is like epnfs in century but different units (mm precip)
c also Century will not allow any fixation if annual precip < 1000mm
c but the neg value of the intercept (pptfxs(1)) should take care of this
        else
c         fixs=pptnfxs(1)*dtyr+pptnfxs(2)*pptdt(narea)
          fixs=(pptnfxs(1)+pptnfxs(2)*ppt12m(narea))*dtyr
          fixs=amax1(0.,fixs)
        end if

c inputs due to landscape (water) redistribution
c for now, associate with soil type or veg type
c otherwise need to do watershed-scale N budgets with total input-streamflow loss
c equal to net input, which could be redistributed
c use fixed rate of input per year - redisnin is gN/m2/yr
        if(iredisn.eq.1)then
          if(iredisnmap.eq.1)then
            redisn=redisnin(nsoiltp)*dtyr
          elseif(iredisnmap.eq.2)then
            redisn=redisnin(nveg)*dtyr
          end if

c link to water table water use by plants and N conc. in water - redisnin is gN/gH2O
c gN/m2 = mm H2O * 1kg/mm * 1000g/kg * gN/gH2O
        elseif(iredisn.eq.2)then
          if(iredisnmap.eq.1)then
c MBC2026 S52 (notes/60): was missing the *1000. kg->g factor that the
c iredisnmap=2 sibling two lines below carries, and that the comment above
c states explicitly (gN/m2 = mm H2O * 1kg/mm * 1000g/kg * gN/gH2O). The
c soil-map branch under-supplied water-table N by 1000x. Latent: the deck
c ships iredisn=0.
            redisn=wtbluse(nsub,nfac)*1000.*redisnin(nsoiltp)
          elseif(iredisnmap.eq.2)then
            redisn=wtbluse(nsub,nfac)*1000.*redisnin(nveg)
          end if
        else
          redisn=0.
        end if


c total fixation
        fixnit=fixa+fixs


c convert to g/m2 subarea and add to soil
        fixnit=fixnit*cvr
        sminerl(2,1,nf)=sminerl(2,1,nf)+fixnit
        if(lgc_onn.ne.0)call lgcb(lgc_nfix,fixnit,nf)
        if(lgc_onn.ne.0)call lgcb(lgc_nfxa,fixa*cvr,nf)

c runoff fraction of wet deposition
        runoffn=pptnfxa(2)*arunoff(nsub,nfac)
        runoffn=runoffn*cvr
        sminerl(2,1,nf)=sminerl(2,1,nf)-runoffn
        if(lgc_onn.ne.0)call lgcb(lgc_nrun,runoffn,nf)



c flow accumulators for diagnostic location
        if(nf.eq.nldiag)then
          tnfix=tnfix+fixnit
          tnvol=tnvol+volitn(1)+volitn(2)
          tndrn=tndrn+ runoffn
          twttosl=twttosl+redisn
          tnfixa=tnfixa+fixa
          tnfixs=tnfixs+fixs
        end if

      end if

         
      return
      end


      subroutine nleach(nf,nsub,nfac,narea,cvr)
c N leaching
c this has to be called after swupdate, to get draindt
      include 'arraysiz.inc'
c MBC2026 A-14 (notes/154): ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'watrfl.inc'
      include 'runcon.inc'
      include 'slprm.inc'
      include 'grdvar2.inc'
      include 'csom.inc'
      include 'nflows.inc'
      include 'sparfx.inc'
      real drnit(3)
      real leachint
      data drnconc/15./

      if(inlossgn.eq.1)then

        nsoiltp=nstp(nsub,narea)



c leaching - do not consider layer 1 (surface litter) as it is equil. with layer 2 in nupdate
        do l=2,nlay
          drnw=adrng(nsub,nfac,l)+draindt(nsub,nfac,l)
c 180mm/mo where 18cm/mo is the minlch parm in century (drain rate for leaching intensity of 1)
          dtmon=1./float(ndtmn)
          xdrmn=180.*dtmon
c         leachint= 1. - (1.-drnw/xdrmn)
          leachint=drnw/xdrmn
          leachint=amin1(leachint,1.)
          leachint=amax1(leachint,0.)
c no N leaching if a water table - N would be maintained in soil in the water
          drnit(l)=0
c         if(drnw.gt.0..and.wtblwt(l,nfac,nsub).le.0.)then
          if(drnw.gt.0.)then
            if(sminerl(l,1,nf).gt.0.)then
              texeff=.2+.7*sand(l,nsoiltp)

c N available for leaching is that above drnconc gN/m3
              gnfac=sminerl(l,1,nf)/(cvr+1.e-6)
              if(l.eq.2)thck=slthck(1,nsoiltp)+slthck(2,nsoiltp)
              if(l.eq.3)thck=slthck(3,nsoiltp)
              soiln=gnfac/(thck*.001)
              avn=(soiln-drnconc)*cvr*thck*.001
              avn=amax1(0.,avn)
c the .6 is the stormf parm in century
              drnit(l)=texeff*avn*leachint*.6
              sminerl(l,1,nf)=sminerl(l,1,nf)-drnit(l)
              if(l.lt.nlay)sminerl(l+1,1,nf)=sminerl(l+1,1,nf)+drnit(l)
              if(lgc_onn.ne.0)call lgcb(lgc_nlch+l-2,drnit(l),nf)
           
            end if
          end if
        end do

        if(nf.eq.nldiag)then
          tndrn=tndrn+drnit(3)
        end if

      end if

      return
      end


      subroutine partlitr(nl,nf,nveg,flwc,flwnit,frligin,icall)
c partition litter into structural and metabolic
c based on lignin/N ratio
      include 'arraysiz.inc'
c MBC2026 A-13 (notes/153): carbon ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'csom.inc'
      include 'sparfx.inc'
      include 'runcon.inc'
      include 'dectemp.inc'
      real newlig


c turn direct absorbtion on/off 
      idirabs=0

c direct absorbtion of mineral N
c in Century it is from surface mineral N only (even dead roots) why?
c but in savanna mineral N is equilibrated between layers 1 and 2
c no absorbtion in surface litter layer (damr=0 in Century), the .02 is damr(2)
      if(idirabs.eq.1.and.nl.eq.2.and.sminerl(1,1,nf).gt.0.)then
        dirabs=.02*sminerl(1,1,nf)*amax1(flwc/100.,1.)
        if(flwnit+dirabs.gt.0.)then
          rcetot=flwc/(flwnit+dirabs)      
        else
          rcetot=0.
        end if
c the 15 is the damrmn param. in Century (minimum dir. abs. minerl ratio)
        if(rcetot.lt.15.)then
          dirabs=flwc/15. - flwnit
        end if
        dirabs=amax1(0.,dirabs)
c if initializing call, do not limit by mineral N - sminerl may still be 0,
c and would get the wrong n/c and thus initial structural lignin
        if(icall.ne.0)then
          dirabs=amin1(sminerl(1,1,nf),dirabs)
        end if
c in Century, flow dirabs to the biomass that is being transferred to litter now
c here, effectively the same result if flow it to the flwnit (flow of N from donor)
c it will then go to metab and struc. litter
        flwnit=flwnit+dirabs
        sminerl(1,1,nf)=sminerl(1,1,nf)-dirabs
        tnetmin(nl)=tnetmin(nl)-dirabs

      else
        dirabs=0
      end if


c ratio of lignin to nitrogen = Lig:B / N:B
c N content - need biomass basis (hence 2.5 conversion from C)
c equivalent statement to following is  rlnres = (flwc*2.5*frligin)/flwnit
      frn=flwnit/(flwc*2.5+1.e-6)
      rlnres=frligin/(frn+1.e-6)
      rlnres=amax1(0.,rlnres)
c the .85 and .013 are the spl() params in century
      frmet = .85 - .013*rlnres
      frmet=amax1(0.,frmet)
      frstruc=1.-frmet
c ensure  structural fraction not > lignin fraction
      if(frligin.gt.frstruc)then
        frstruc=frligin
        frmet=1.-frstruc
      end if

c max fraction to struct (change to Century 4 1/93)
      if(frstruc.gt.1.)then
        frmet=.0
        frstruc=1.
      end if

c amounts to flow to struc and metab      
      flwstruc= frstruc*flwc
      flwmetab= frmet*flwc

      x=sstrcis(nl,nf)
      sstrcis(nl,nf)=sstrcis(nl,nf)+flwstruc
      if(lgc_onc.ne.0)call lgcb(lgc_plstr+nl-1,flwstruc,nf)
      if(lgc_onc.ne.0.and.sstrcis(nl,nf).lt.0.)
     -  call lgcb(lgc_plk+nl-1,-sstrcis(nl,nf),nf)

      if(sstrcis(nl,nf).lt.0.)sstrcis(nl,nf)=0.
      smetcis(nl,nf)=smetcis(nl,nf)+flwmetab
      if(lgc_onc.ne.0)call lgcb(lgc_plmet+nl-1,flwmetab,nf)
 
      flwstrucn=flwstruc/rcestr(1,nveg)
      if(flwstrucn.gt.flwnit)flwstrucn=flwnit
 
      sstruce(nl,1,nf)=sstruce(nl,1,nf)+ flwstrucn
      if(lgc_onn.ne.0)call lgcb(lgc_nplst+nl-1,flwstrucn,nf)

      flwmetabn=flwnit - flwstrucn
      smetabe(nl,1,nf)=smetabe(nl,1,nf)+ flwmetabn
      if(lgc_onn.ne.0)call lgcb(lgc_nplmt+nl-1,flwmetabn,nf)
c lignin content of structural litter
c MBC2026 S52 (notes/60): the mass-weighted lignin average double-counted the
c incoming structural C. sstrcis was already updated to old+flwstruc at :852, so
c oldlig=strlig*sstrcis used the NEW mass for the "old" lignin term, and the
c denominator sstrcis+flwstruc added flwstruc a SECOND time. The pre-update mass
c was saved in x at :852 precisely for this term (then clobbered here). Use x for
c oldlig and the already-updated pool total for the denominator.
      xlig=strlig(nl,nf)
      oldlig=xlig*x

c while frligin is gB/gB, it is equivalently gC/gC,
c assuming C:B is same for lignin and biomass (which may not be true)
      newlig=frligin*flwc
      strlig(nl,nf)=(oldlig+newlig)/(sstrcis(nl,nf)+1.e-6)

c      if(strlig(nl,nf).gt.1000.)write(39,*)'strlig',strlig(nl,nf),
c     -oldlig,newlig,sstrcis(nl,nf),flwstruc


c initializing call, must have some structural litter to start with,
c but oldstruc and oldlig are 0, so just use newlig
c
c MBC2026 D-112 (notes/60 5.2, notes/63): the same initialising form is needed
c after a WARM start. strlig is written only here and is absent from statesv (a
c headerless positional recl=4 stream -- adding a field would shift every later
c record and orphan every committed state file, so Jonathan's S52 call was to
c reconstruct derived state rather than extend the format). staterd therefore
c restores a spun-up sstrcis while strlig stays 0, giving eflig=exp(-3*0)=1:
c structural litter decomposing at its MAXIMUM rate until the pool turns over,
c with :871-876 damping the recovery because one timestep's newlig is divided by
c the whole restored pool.
c
c On this deck it is the SURFACE layer that is exposed: litter.dat ships
c surflit=-99 for all 15 veg types, so initsoil.f:191 (the icall=2 call) never
c runs and strlig(1,nf) is never initialised. strlig(2,nf) IS set by the icall=0
c call at initsoil.f:181, from the cold-start root pool.
c
c The zero sentinel rather than a new (2,nlocx) first-call flag: no storage, and
c self-limiting (once set non-zero it cannot fire again). It is also a provable
c no-op on a COLD start -- there sstrcis(nl,nf) is 0 before :852, so x=0 makes
c oldlig=0 and the denominator sstrcis+1.e-6 equals flwstruc+1.e-6, i.e. the two
c branches compute the identical value. Only a restored (non-empty) pool carrying
c strlig=0 -- exactly the defect -- takes a different path.
c
c ⚠ The sentinel MUST test the PRE-update fraction (xlig, saved above beside the
c pre-update mass x), not strlig(nl,nf) itself: by this line :876 has already
c overwritten strlig with the new mass-weighted average, so testing it here reads
c the value we just computed and the branch can never fire. The first version of
c this patch made exactly that mistake and produced a byte-identical 30-yr run.
      if(icall.eq.0.or.icall.eq.2.or.xlig.eq.0.)then
        strlig(nl,nf)=newlig/(flwstruc+1.e-6)
      end if


      
      return
      end
     
