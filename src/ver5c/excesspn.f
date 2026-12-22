      subroutine excesspn(nf)
c if the dying plant is exceeding max n/b due to the
c concentration of N by retranslocation, then need to expell
c the excess N - give it to the soil
 

      include 'arraysiz.inc'
c MBC2026 A-14 (notes/154): ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'state.inc'
      include 'plprm.inc'
      include 'effnpp.inc'
      include 'runcon.inc'
      include 'species.inc'
      include 'tvars.inc'
      include 'csom.inc'
      include 'nflows.inc'

      do nsp=1,nspmx
        nspt=nspec(nsp,nf) 
        if(nspt.gt.0)then

            excessn(nsp)=(actvbnc(nsp)-actvnbmx(nspt))*actvb(nsp)
            if(excessn(nsp).gt.0)then
              plantn(nsp,nf)=plantn(nsp,nf)-excessn(nsp)
              sminerl(1,1,nf)=sminerl(1,1,nf)+excessn(nsp)
              if(lgc_onn.ne.0)call lgcb(lgc_nexc,excessn(nsp),nf)
              actvbnc(nsp)=actvnbmx(nspt)
              pb=gbiom(nsp,nf)+wood(nsp,nf)+
     -          root(nsp,nf)+woodcrs(nsp,nf)+rootcrs(nsp,nf)+
     -          rsrvs(nsp,nf)+1.e-6
              plnc(nsp)=plantn(nsp,nf)/pb
            end if

            if(nf.eq.nldiag)then
              if(excessn(nsp).gt.0.)then
                tsltopl=tsltopl-excessn(nsp)
                tsltoplsp(nsp)=tsltoplsp(nsp)-excessn(nsp)
              end if
            end if


        end if

      end do
      return
      end
