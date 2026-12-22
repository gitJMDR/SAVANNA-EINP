      subroutine declig(nl,nf,nveg,ic,woodc,woodn,smin,som1c,som1n,
     - som2c,som2n, defac,frlig,decodt,tndec,smintosom,rcesubstr,
     - co2los1,co2los2)
      include 'arraysiz.inc'
c MBC2026 A-13 (notes/153): carbon ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'sparfx.inc'
      include 'runcon.inc'
      real ps1co2(2)
      data ps1co2/.45,.55/
      data rsplig/.3/

      x=-3.*frlig
      if(x.gt.1.)then
        eflig=1.
      else
        eflig=exp(-3.*frlig)
      end if

      if(ic.eq.0)then
        decrt=dec1(nl)*defac*eflig*decodt
      elseif(ic.eq.1)then
        decrt=decw1*defac*eflig*decodt
      elseif(ic.eq.2)then
        decrt=decw2*defac*eflig*decodt
      else
        decrt=decw3*defac*eflig*decodt
      end if

      tcdec=woodc*decrt


      if(tcdec.gt.0.)then
        tosom2gross=tcdec*frlig
        co2los2=tosom2gross*rsplig
        tosom2net=tosom2gross-co2los2

        tosom1gross=tcdec-tosom2gross
        co2los1=tosom1gross*ps1co2(nl)
        tosom1net=tosom1gross-co2los1

        tndec=tcdec*woodn/(woodc+1.e-6)

        demnsom1=tosom1net/rces1(1,nveg)
        demnsom2=tosom2net/rces2(1,nveg)
        demnt=demnsom1+demnsom2

        if(demnt.gt.tndec)then
          smintosom=demnt-tndec
        else
          smintosom=0
        end if

        if(smintosom.gt.0.)then
          if(smintosom.gt.smin)then
            smin1=amax1(smin,0.)
            fr=smin1/smintosom
            smintosom=smin1
            tcdec=tcdec*fr
            tndec=tndec*fr
            tosom1net=tosom1net*fr
            tosom2net=tosom2net*fr
            co2los1=co2los1*fr
            co2los2=co2los2*fr
          end if
        end if

     
        som1c=som1c+tosom1net
        som2c=som2c+tosom2net
        woodc=woodc-tcdec
        if(lgc_onc.ne.0)
     -    call lgcdlg(ic,nl,nf,tcdec,tosom1net,tosom2net,co2los1,
     -      co2los2)
        demn1=tosom1net/rces1(1,nveg)
        demn2=tosom2net/rces2(1,nveg)

c max allowable release of N - to maintain substrate at its original N/C
c this may correct small numerical inaccuracy due to algorithm above
c only take this action if substrate C/N falls below 95% of proper value
        xx=woodc/(woodn+1.e-6)
        if(xx.lt..95*rcesubstr)then
          xnmn=woodc/(rcesubstr+1.e-6)      
          decmxn=woodn-xnmn
          if(tndec.gt.decmxn)then
            tndec=decmxn
            tndec=amax1(0.,tndec)
c MBC2026 S49 (notes/55): was demn2+demn2 - the demand-proportional som1/som2 split
c needs the TOTAL demand, as the twin at :44 (demnt=demnsom1+demnsom2) does. With
c demn2 doubled, pr1=demn1/tdem could exceed 1 and drive som2n negative at :93.
            tdem=demn1+demn2
            if(tdem.gt.0)then
              pr1=demn1/tdem
              demn1=pr1*tndec
              demn2=(1-pr1)*tndec
            end if
          end if
        end if

        som1n=som1n + demn1
        som2n=som2n + demn2

        woodn=woodn-tndec
        smin=smin-smintosom
        if(lgc_onn.ne.0)call lgcdln(ic,nl,nf,tndec,demn1,demn2,smintosom)

c        xlig=xlig+demn1+demn2-tndec-smintosom
c        write(39,*)'declig',xlig

      end if

      return
      end

