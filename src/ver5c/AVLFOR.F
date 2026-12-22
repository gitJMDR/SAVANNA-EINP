      subroutine avlfor(narea)
c find available forage mass/m2
c palatable species, browse within reach, not covered by snow
      include 'arraysiz.inc'
      include 'plprm.inc'
      include 'consprm.inc'
      include 'state.inc'
      include 'snowdep.inc'
      include 'tvars.inc'
      include 'species.inc'
      include 'runcon.inc'
      include 'grdvar1.inc'
      include 'grdvar3.inc'
      include 'diettemp.inc'
      include 'wdprm.inc'
      include 'cvars.inc'
      include 'statec.inc'
      include 'statew.inc'
      dimension avbrg(6),avbrc(6),avbrw(6),avbrd(6)

      do 1 nscn=1,nspcon
        do 2 nsub=1,nsubar
        if(subcvr(nsub,narea).gt.0.)then

          do nfac=1,nfacet
            nf=nfpnt(nfac,nsub,narea)

            tcrwn=1.e-6
            do nsp=1,nspmx
              nspt=nspec(nsp,nf)
              if(nspt.gt.0)then
                if(nwdysp(nspt).eq.0)then
                  tcrwn=tcrwn+crown(nsp,nf)
                end if
              end if
            end do

            do nsp=1,nspmx
c do not include unpalatable species
              nspt=nspec(nsp,nf)
              prfspg=0.
              if(nspt.ne.0)prfspg=prfsp(nspt,nscn)
              if(nspt.ne.0.and.prfspg.gt.0.)then
                if(nwdysp(nspt).eq.0)then

c ungrazable biomass is split in prop. to basal cover
                  ungb=ungz(nscn)* crown(nsp,nf)/tcrwn


c then leaf vs. stem
                  plf=gbiom(nsp,nf)/(gbiom(nsp,nf)+wood(nsp,nf)+1.e-6)

                  avg=gbiom(nsp,nf)-ungb*plf
                  avg=amax1(0.,avg)

                  avw=wood(nsp,nf)
                  avw=avw-ungb*(1.-plf)
                  avw=amax1(0.,avw)

                  avd=dedb(nsp,nf)
                  avd=amax1(0.,avd)

                  avc=0

                else if(nwdysp(nspt).ge.1)then

                  call wdforav(nscn,nsp,nf,nfac,nsub,avbrg,avbrd,
     -                         avbrc,avbrw)
                  avg=sum(avbrg)
                  avg=avg-ungz(nscn)
                  avg=amax1(0.,avg)
                  avc=sum(avbrc)
                  avc=avc-ungz(nscn)
                  avc=amax1(0.,avc)
                  avd=sum(avbrd)
                  avd=amax1(0.,avd)
                  avw=sum(avbrw)
                  avw=avw-ungz(nscn)
                  avw=amax1(0.,avw)


                end if

c note - do no remove fraction buried by snow
c fraction buried is handled in consume, where an effect of snow is applied
c if pref wts being used, esn also is in dietpatc 


c only including items in diet for calculating diet (pref>0)
                if(prfsp(nspt,nscn).eq.0.)then
                   avg=0.
                   avd=0.
                   avw=0.
                   avc=0.
                end if
c store in an array
                tavg(nscn,nsp,nsub,nfac)=avg

                tavd(nscn,nsp,nsub,nfac)=avd
                tavw(nscn,nsp,nsub,nfac)=avw
                tavc(nscn,nsp,nsub,nfac)=avc

              else
c MBC2026 S52 (notes/60): unpalatable (prfspg=0) or empty (nspt=0) bins never
c reached the stores above, so tav*(nscn,nsp,nsub,nfac) -- per-(herbivore,bin,
c subarea,facet) scratch, NOT per-cell -- kept the PREVIOUS cell's value, read
c downstream by dietpatc.f/consume.f. The (unreachable) prfsp==0 zeroing block
c above shows zero was always the intent for these bins.
                tavg(nscn,nsp,nsub,nfac)=0.
                tavd(nscn,nsp,nsub,nfac)=0.
                tavw(nscn,nsp,nsub,nfac)=0.
                tavc(nscn,nsp,nsub,nfac)=0.

              end if
            end do  
          end do  
        end if
2       continue
1     continue 



      return
      end


