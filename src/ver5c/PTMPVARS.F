      subroutine ptmpvars(nf,nspx)
c  calculate plant variables that do not want to save in memory
c  N:C ratios of active biomass (actvbnc), leaf (plfnb)
c  whole plant (plnc)

c if want to do only for a single species, set nspx to that species,
c otherwize set nspx=0 for all 
      include 'arraysiz.inc'
c MBC2026 A-14 (notes/154): ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'effnpp.inc'
      include 'state.inc'
      include 'plprm.inc'
      include 'runcon.inc'
      include 'species.inc'
      include 'templit.inc'
      include 'wdprm.inc'

      do 1 nsp=1,nspmx
        nspt=nspec(nsp,nf)
        if(nspt.ne.0.and.(nspx.eq.0.or.nsp.eq.nspx))then
c whole plant N:B
          pb=gbiom(nsp,nf)+wood(nsp,nf)+
     -       root(nsp,nf)+woodcrs(nsp,nf)+rootcrs(nsp,nf)+
     -       rsrvs(nsp,nf)+1.e-6
          plnc(nsp)=plantn(nsp,nf)/pb
c coarse root/wood N - above and belowground
          if(nwdysp(nspt).ge.1)then
            crsw=rootcrs(nsp,nf)+woodcrs(nsp,nf) 
            crsn=cwrnc(nspt)*crsw
            if(cwrnc(nspt).gt.plnc(nsp))crsn=plnc(nsp)*crsw
          else
            crsn=0
          end if
c active biomass - leaves+stem/fine branch+fine root, labile carbon
c                (all but coarse wood and root)
c this is the fraction in which N:B is variable
          crsb=rootcrs(nsp,nf)+woodcrs(nsp,nf)
          actvb(nsp)=pb-crsb
          actvn(nsp)=plantn(nsp,nf)-crsn
          actvbnc(nsp)=actvn(nsp)/(actvb(nsp)+1.e-6)
          actvbnc(nsp)=amax1(actvbnc(nsp),0.)

c when very low plant biomass, roundoff error may cause problems
c will just maintain a mean n/b ratio if out of bounds
          if(actvb(nsp).lt..01)then
            if(actvbnc(nsp).lt.actvnbmn(nspt).or.
     -        actvbnc(nsp).gt.actvnbmx(nspt))then
              avnb=(actvnbmn(nspt)+actvnbmx(nspt))/2.
              actvbnc(nsp)=avnb
              if(lgc_onn.ne.0)call lgcpre(plantn(nsp,nf))
              plantn(nsp,nf)=actvb(nsp)*avnb + 
     -         (rootcrs(nsp,nf)+woodcrs(nsp,nf))*cwrnc(nspt)
              if(lgc_onn.ne.0)call lgcinc(lgc_nptmp,plantn(nsp,nf),nf)
              plnc(nsp)=plantn(nsp,nf)/(pb+1.e-6)
            end if
          end if


c leaf age in days - there are always 52 weeks per 365 days here = 7.02 days per week
          agetot=1.e-6
          leafage(nsp)=0.
          do m=1,nlfage
            age=(float(m)-.5)*7.02
            leafage(nsp)=leafage(nsp)+age*ageleaf(nsp,m,nf)
            agetot=agetot+ageleaf(nsp,m,nf)
         end do
          leafage(nsp)=leafage(nsp)/(agetot+1.e-6)

c leaf n:b as f(leafage), with variation due to plant n:b
          plfnb(nsp)=alint(leafage(nsp),leafn_age(1,1,nspt),2)
          rnb=(actvbnc(nsp)-actvnbmn(nspt))/
     -        (actvnbmx(nspt)-actvnbmn(nspt))
          plfnb(nsp)=plfnb(nsp)*alint(rnb,eplnlfn(1,1,nspt),2) 

c green leaf, fine branch+root N
          glfn=plfnb(nsp)*gbiom(nsp,nf)

c N:Bs - for whole plant death
c later may subtract cag N from plantn as well,
c cag N:B is fixed at cagnc
          frtn=rtnb(nspt)*root(nsp,nf)
          fbrnmn=stemnb(nspt)*wood(nsp,nf)
          if(nwdysp(nspt).eq.0)then
            crwnn=crwnnb(nspt)*crown(nsp,nf)
          else
            crwnn=0
          end if

          fbrn=plantn(nsp,nf)-glfn-crsn-frtn-crwnn
          
          if(fbrn.lt.fbrnmn)then
            totnestim=frtn+fbrnmn+glfn+crsn+crwnn
            frtn=(frtn/totnestim)*plantn(nsp,nf)
            fbrn=(fbrnmn/totnestim)*plantn(nsp,nf)
            crwnn=(crwnn/totnestim)*plantn(nsp,nf)
c could recalculate plfnb and actvbnc
c            glfn=(glfn/totnestim)*plantn(nsp,nf)
c            crsn=(crsn/totnestim)*plantn(nsp,nf)
          end if

c MBC2021 - the method for calc fwnc often leads to unrealistic high n/b
c          if(wood(nsp,nf).gt..001)then
c            fwnc(nsp)=fbrn/wood(nsp,nf)
c          else
c            fwnc(nsp)=stemnb(nspt)
c          end if

          fwnc(nsp)=stemnb(nspt)

          if(root(nsp,nf).gt..001)then
            frnc(nsp)=frtn/root(nsp,nf)
          else
            frnc(nsp)=rtnb(nspt)
          end if
          if(nwdysp(nspt).eq.0.and.root(nsp,nf).gt..001)then
            crwnc(nsp)=crwnn/crown(nsp,nf)
          else
            crwnc(nsp)=crwnnb(nspt)
          end if



        end if
1     continue



      return
      end
