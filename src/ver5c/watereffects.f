      subroutine watereffects(nf,nfac,nsub,narea)
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'grdvar2.inc'
      include 'templit.inc'
      include 'laindx.inc'
      include 'slprm.inc'
      include 'plprm.inc'
      include 'species.inc'
      include 'watrfl.inc'
      include 'effnpp.inc'
c MBC2026 S52 (notes/60): rwcdry was a scalar set per layer in the first loop
c but read per layer in the SECOND loop, where it held only the LAST wet layer's
c value -- so every layer's plant water status used the deepest layer's dry rwc.
c Dimension it by layer.
      dimension rwcdry(3)

      nst=nstp(nsub,narea)


c calculate rwc and swp in each layer
      do l=1,3

        rwc(l)=(swtravg(nsub,nfac,l)-wltp(l,nst))/
     -   (fcap(l,nst)-wltp(l,nst))
        rwc(l)=amax1(0.,rwc(l))
        rwc(l)=amin1(1.,rwc(l))
        swv=swtravg(nsub,nfac,l)/slthck(l,nst)
        swv=swtravg(nsub,nfac,l)/slthck(l,nst)
        call claphorn(ntexture(l,nst),swv,swpcm(l),hydrcon(l))
c convert cm water head to bars
        swp(l)=swpcm(l)/1020.

c        if(nf.eq.1.and.l.eq.1)then
c         psim=psicm/100.
c         xx=alog10(-psim)
c         skmps=skunsat/360000.
c         x=alog10(skmps)
c         write(39,*)nyear,month,swv,psibar,psicm,psim,xx,skunsat,x
c       end if
        
        

        if(wtblwt(l,nfac,nsub).gt.0.)then
          rwcdry(l)=rwc(l)
          rwc(l)=rwcdry(l)*(1.-wtblfr(l,nfac,nsub))+
     -     wtblfr(l,nfac,nsub)
          rwc(l)=amin1(rwc(l),1.0)
          swpdry=swp(l)
          swp(l)=swpdry*(1.-wtblfr(l,nfac,nsub))
        end if

      end do

c rwc in top 2 layers 
      rwctop=(rwc(1)*slthck(1,nst)+rwc(2)*slthck(2,nst))/
     -  (slthck(1,nst)+slthck(2,nst))




c species specific effects are weighted by root distributions
      do nsp=1,nspmx
        nspt=nspec(nsp,nf)
  
        if(nspt.gt.0)then

            plrwc(nsp)=0.
             do l=1,3
              if(prootswl(nspt,l,nst).gt.0.)then
                if(wtblwt(l,nfac,nsub).gt.0.)then
                  plrwc(nsp)=plrwc(nsp)+prootswl(nspt,l,nst)*
     -              ( (1.-wtblfr(l,nfac,nsub))*rwcdry(l) +
     -                 wtblfr(l,nfac,nsub))
                else
                  plrwc(nsp)=plrwc(nsp)+rwc(l)*prootswl(nspt,l,nst)
                end if
                plrwc(nsp)=amin1(plrwc(nsp),1.0)
              end if
            end do
c final effects
            wtrlvl(nsp)=plrwc(nsp)
            wtrlvltop(nsp)=rwctop

        end if
      end do

      return
      end