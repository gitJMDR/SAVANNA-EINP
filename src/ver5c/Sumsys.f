      subroutine sumsys

c sum biomass over system, by species and functional group
c an output mask may be applied (maskout) 

      include 'arraysiz.inc'
      include 'sysacc.inc'
      include 'runcon.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'plprm.inc'
      include 'species.inc'
      include 'state.inc'
      include 'csom.inc'
      include 'effnpp.inc'
      include 'vegattr.inc'
      include 'plcellx.inc'
      include 'dectemp.inc'

c first zero out, except flow accumulators
      spplf=0.
      sppwd=0.
      spprt=0.
      sppde=0.
      sppcrw=0.
      sppcg=0.
      sppnl=0.
      sppsd=0.
      spprp=0.
      sppfr=0.
      sppcw=0.
      sppcr=0.
      

      sysstrc=0.
      sysstrn=0.
      sysmetc=0.
      sysmetn=0.
      sysactc=0.
      sysactn=0.
      syssom2c=0.
      syssom2n=0.
      syssom3c=0.
      syssom3n=0.
      syscrsc=0.
      syscrsn=0.
      sysminn=0.
      sysplntn=0.
      


c system-level sums
      do narea=1,nareat
        if(nstp(1,narea).ne.0.and.maskout(narea).ne.0)then

          do nsub=1,nsubar
          if(subcvr(nsub,narea).gt.0.)then

          do nfac=1,nfacet
c output for species on flagged facets/subareas over the system
c note use of plfnb which relies on the call to ptmpvars in this loop
            if( (ifcout.eq.0.or.nfac.eq.ifcout).and.
     -          (isbout.eq.0.or.nsub.eq.isbout))then
              nf=nfpnt(nfac,nsub,narea)
              cvrsub=subcvr(nsub,narea)
              if(ifcout.gt.0.or.isbout.gt.0)cvrsub=1

              do l=1,2
                sysmetc(l)=sysmetc(l)+smetcis(l,nf)*cvrsub
                sysstrc(l)=sysstrc(l)+sstrcis(l,nf)*cvrsub
                sysactc(l)=sysactc(l)+ssom1ci(l,nf)*cvrsub
                syscrsc(l)=syscrsc(l)+scrswdc(l,nf)*cvrsub
                sysmetn(l)=sysmetn(l)+smetabe(l,1,nf)*cvrsub
                sysstrn(l)=sysstrn(l)+sstruce(l,1,nf)*cvrsub
                sysactn(l)=sysactn(l)+ssom1e(l,1,nf)*cvrsub
                syscrsn(l)=syscrsn(l)+scrswde(l,1,nf)*cvrsub
              end do 
c MBC2026 S49 (notes/55): sysminn was the lone soil pool added UNWEIGHTED and then
c scaled by cvrsub at :86 - which re-scaled the whole running accumulator (all
c previously-summed facets/subareas) each iteration, so cover compounded. Weight at
c add time like every sibling (:70-77,:82-85). Summary output only.
              do l=1,3
                sysminn=sysminn+sminerl(l,1,nf)*cvrsub
              end do
              syssom2c=syssom2c+ssom2ci(nf)*cvrsub
              syssom2n=syssom2n+ssom2e(1,nf)*cvrsub
              syssom3c=syssom3c+ssom3ci(nf)*cvrsub
              syssom3n=syssom3n+ssom3e(1,nf)*cvrsub
c MBC2026 S49: the compounding rescale removed - now weighted at add time above.
 
              
              do nsp=1,nspmx
                nspt=nspec(nsp,nf)
                if(nspt.ne.0)then
                  spplf(nspt)=spplf(nspt)+gbiom(nsp,nf)*cvrsub
                  sppwd(nspt)=sppwd(nspt)+wood(nsp,nf)*cvrsub
                  spprt(nspt)=spprt(nspt)+root(nsp,nf)*cvrsub
                  sppcrw(nspt)=sppcrw(nspt)+crown(nsp,nf)*cvrsub
                  sppde(nspt)=sppde(nspt)+dedb(nsp,nf)*cvrsub
                  spprp(nspt)=spprp(nspt)+flowerseed(nsp,nf)*cvrsub
                  sppfr(nspt)=sppfr(nspt)+fruit(nsp,nf)*cvrsub
                  sppsd(nspt)=sppsd(nspt)+seedbank(nsp,nf)*cvrsub
                  sppcw(nspt)=sppcw(nspt)+woodcrs(nsp,nf)*cvrsub
                  sppcr(nspt)=sppcr(nspt)+rootcrs(nsp,nf)*cvrsub

                  sppnl(nspt)=sppnl(nspt)+plantn(nsp,nf)*cvrsub
                  sppcg(nspt)=sppcg(nspt)+cagw(nsp,nf)*cvrsub
c MBC2026 S49 (notes/55): bare '=' OVERWROTE the accumulator each cell and dropped
c the cover weight, so sppcglf held only the last cell's value while every sibling
c (:92-104) accumulates *cvrsub. Feeds spptbio (Svland.f:1033). Summary output only.
                  sppcglf(nspt)=sppcglf(nspt)+amin1(gbiom(nsp,nf),
     -             rlfstcag(nspt)*cagw(nsp,nf))*cvrsub
                  sysplntn=sysplntn+(plantn(nsp,nf)+
     -             dedn(nsp,nf))*cvrsub
                end if
              end do  

            end if

          end do
          end if
          end do
 
        end if
      end do


      sysmetc=sysmetc/nareasout
      sysmetn=sysmetn/nareasout
      sysstrc=sysstrc/nareasout
      syscrsc=syscrsc/nareasout
      sysstrn=sysstrn/nareasout
      sysactc=sysactc/nareasout
      sysactn=sysactn/nareasout
      syscrsn=syscrsn/nareasout
      syssom2c=syssom2c/nareasout
      syssom2n=syssom2n/nareasout
      syssom3c=syssom3c/nareasout
      syssom3n=syssom3n/nareasout
      sysminn=sysminn/nareasout
      sysplntn=sysplntn/nareasout


c calculate means over the cells where species occurs
      do nspt=1,nptyp
        if(plcellspp(nspt).gt.0.)then

          syssap(nspt)=syssap(nspt)/plcellspp(nspt)
          sysscg(nspt)=sysscg(nspt)/plcellspp(nspt)
          syssbp(nspt)=syssbp(nspt)/plcellspp(nspt)
          syssph(nspt)=syssph(nspt)/plcellspp(nspt)
          syssphcag(nspt)=syssphcag(nspt)/plcellspp(nspt)

c yearly accumulators for plant spp - sum monthly accumulators, each month
          yrspanpp(nspt)=yrspanpp(nspt)+syssap(nspt)
          yrspcagr(nspt)=yrspcagr(nspt)+sysscg(nspt)
          yrspbnpp(nspt)=yrspbnpp(nspt)+syssbp(nspt)
          yrspoffw(nspt)=yrspoffw(nspt)+syssph(nspt)
          yrspoffcag(nspt)=yrspoffcag(nspt)+syssphcag(nspt)


          spplf(nspt)=spplf(nspt)/plcellspp(nspt)
          sppwd(nspt)=sppwd(nspt)/plcellspp(nspt)
          spprt(nspt)=spprt(nspt)/plcellspp(nspt)
          sppde(nspt)=sppde(nspt)/plcellspp(nspt)
          sppcrw(nspt)=sppcrw(nspt)/plcellspp(nspt)
          sppcw(nspt)=sppcw(nspt)/plcellspp(nspt)
          sppcr(nspt)=sppcr(nspt)/plcellspp(nspt)
          sppsd(nspt)=sppsd(nspt)/plcellspp(nspt)
          sppfr(nspt)=sppfr(nspt)/plcellspp(nspt)
          spprp(nspt)=spprp(nspt)/plcellspp(nspt)
          sppnl(nspt)=sppnl(nspt)/plcellspp(nspt)
          sppcg(nspt)=sppcg(nspt)/plcellspp(nspt)
c MBC2026 S49 (notes/55): sppcglf must be normalised with its siblings now that it
c accumulates (:105). It was the ONLY spp* pool missing from this block, which is
c why the original used a bare '=' -- an unnormalised assignment kept it roughly
c per-cell. Accumulating without normalising made it a raw domain sum while its
c partner sppcg is a per-cell mean, and spptbio=sppcg+sppcglf (Svland.f:1033, the
c biocons.out column) then blew past its field width for woody species.
          sppcglf(nspt)=sppcglf(nspt)/plcellspp(nspt)

        end if
      end do


c for functional group summary, sum up space-weighted average over the func group


      sysgb=0.
      sysdb=0.
      syscg=0.
      syswd=0.
      sysrt=0.
      syscrw=0.
      syssd=0.
      sysfr=0.
      sysrp=0.
      syscr=0.
      syscw=0.

      yrfganpp=0.
      yrfgbnpp=0.
      yrfgoffw=0.
      yrfgoffcag=0.
      yrfgcagr=0

      do nspt=1,nptyp
        nfg=nwdysp(nspt)+1
c convert the species value from g/m2 where it occurs to g/m2 system
c before summing it into the system wide funct. group value
        pc=plcellspp(nspt)/float(nareasout)
        sysgb(nfg)=sysgb(nfg)+spplf(nspt)*pc
        sysdb(nfg)=sysdb(nfg)+sppde(nspt)*pc
        syscg(nfg)=syscg(nfg)+sppcg(nspt)*pc
        syswd(nfg)=syswd(nfg)+sppwd(nspt)*pc
        sysrt(nfg)=sysrt(nfg)+spprt(nspt)*pc
c MBC2026 S49 (notes/55): syscrw is the system CROWN pool but was fed sppcr (coarse
c ROOT) - the same source :215 correctly uses for syscr. sppcrw (accumulated :99
c from crown) had no consumer at all. Summary output only.
        syscrw(nfg)=syscrw(nfg)+sppcrw(nspt)*pc
        syssd(nfg)=syssd(nfg)+sppsd(nspt)*pc
        sysfr(nfg)=sysfr(nfg)+sppfr(nspt)*pc
        sysrp(nfg)=sysrp(nfg)+spprp(nspt)*pc
        syscr(nfg)=syscr(nfg)+sppcr(nspt)*pc
        syscw(nfg)=syscw(nfg)+sppcw(nspt)*pc

        yrfganpp(nfg)=yrfganpp(nfg)+yrspanpp(nspt)*pc
        yrfgcagr(nfg)=yrfgcagr(nfg)+yrspcagr(nspt)*pc
        yrfgbnpp(nfg)=yrfgbnpp(nfg)+yrspbnpp(nspt)*pc
        yrfgoffw(nfg)=yrfgoffw(nfg)+yrspoffw(nspt)*pc
        yrfgoffcag(nfg)=yrfgoffcag(nfg)+yrspoffcag(nspt)*pc
      end do

      return
      end
