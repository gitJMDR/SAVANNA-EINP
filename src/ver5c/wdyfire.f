      subroutine wdyfire(nsp,nf,nfac,nsub,narea,nsev,
     - scrht,flmht, scrchgb,scrchwd,scrchcw,cfb,burngb,burnwd,burncw,
     - tnewpl,tresprt,fli_kwm)
      include 'arraysiz.inc'
      include 'fireprm.inc'
      include 'wdprm.inc'
      include 'runcon.inc'
      include 'statew.inc'
      include 'plprm.inc'
      include 'species.inc'
      include 'state.inc'
      include 'grdvar3.inc'
      include 'suckprm.inc'

      real scrchwd(npsizx),burnwd(npsizx)
      real scrchgb(npsizx),burngb(npsizx)
      real scrchcw(npsizx),burncw(npsizx)
      real tnewpl(nsppx),tresprt(nsppx)
      real dth(npsizx)

c the normal option to handle woody plant responses

c zero new plants 
      tnewpl(nsp)=0
      tresprt(nsp)=0

      nspt=nspec(nsp,nf)

c store prefire numbers
            do n=1,6
              pfnum(n)=tnum(nsp,n,nf)
            end do


c responses by age/size classs
            do n=1,6
              nsiz=npsize(n,nsp,nfac,nsub)

c fractions of biomass in scorch and flame zones
              scrhtx=amin1(cantop(nsiz,nspt),scrht)
              pscrch=(scrhtx-canbot(nsiz,nspt))/
     -          (cantop(nsiz,nspt)-canbot(nsiz,nspt))

c if flames reach lower canopy, the whole or part of canopy may subsequently burn
c if using fire model, fraction burned is calculated, if not, assume a specified switch

              if(ifiremod.ne.4)then
                if(icrownburn(nspt).eq.0)then
                  flmhtx=amin1(cantop(nsiz,nspt),flmht)
                  pflame=(flmhtx-canbot(nsiz,nspt))/
     -            (cantop(nsiz,nspt)-canbot(nsiz,nspt))
                elseif(icrownburn(nspt).eq.1)then
                  if(flmht.gt.canbot(nsiz,nspt))then
                    pflame=1.
                  else
                    pflame=0.
                  end if
                end if
              end if

              if(ifiremod.eq.4)then
                if(cantop(nsiz,nspt).le.flmht)then
                  pflame=1
                else
                  pflame=cfb
                end if
              end if

              pscrch=pscrch-pflame
              pscrch=amax1(pscrch,0.)
              pscrch=amin1(pscrch,1.)
              pflame=amax1(pflame,0.)
              pflame=amin1(pflame,1.)

c tissues scorched and combusted
c branches are not killed by scorching unless the tree dies
c             scrchwd(n)=fburn(nsev)*pscrch*wdsize(nsp,n,nf)
              scrchwd(n)=0.
c assume coarse branch/bole is not combusted but scorched even if burned
              burnwd(n)=fburn(nsev)*pflame*wdsize(nsp,n,nf)*
     -          pfbrbra(nsiz,nspt)
              
c leaf
              scrchgb(n)=fburn(nsev)*pscrch*gbsize(nsp,n,nf)
              burngb(n)=fburn(nsev)*pflame*gbsize(nsp,n,nf)
c CAG
c             scrchcw(n)=fburn(nsev)*pscrch*cwsize(nsp,n,nf)
              scrchcw(n)=0.
              burncw(n)=fburn(nsev)*pflame*cwsize(nsp,n,nf)

              wdnew1=wdsize(nsp,n,nf)-scrchwd(n)-burnwd(n)
              wdnew1=amax1(0.,wdnew1)
              plsizenew=wdnew1/(tnum(nsp,n,nf)+1.e-6)
              

c topkill (may still be alive due to resprouting)
              pburnsch=amax1(pflame,pscrch)
c the Ryan et al 1993 model 
              if(barkcm(nspt).gt.0)then
                percentburn=pburnsch*100
                bf=6.316*(1.-exp(-.3937*barkcm(nspt)))
                cf=-.000535*percentburn**2
                prdie=1./(1.+exp(-1.941+bf+cf))
c the standard model
              else
                prdie=alint(pburnsch,frdr(1,1,nspt),2)
              end if

              dth(n)=fburn(nsev)*pfnum(n)*prdie
              tnum(nsp,n,nf)=tnum(nsp,n,nf)-dth(n)

c add to scorched wood, the wood from plants that die, that did not already scorch or burn
c MBC2026 S52 (notes/60): this redistribution is DEGENERATE by design and is
c LEFT AS-IS deliberately (Jonathan's call). scrchwd is hard-zeroed at :79 and
c scrchcw at :83 (branches/CAG are burned, not scorched, under ifiremod), so
c rg=scrchgb/(0+1e-6) runs away and rc=0/(0+1e-6)=0. But the amin1 clamps below
c bound the result to "all remaining leaf of the dead plants is scorched" (scrchgb
c -> gbsize-burngb) and "no added CAG scorch" (scrchcw -> 0), which is the
c ecologically sensible outcome. So the arithmetic is vestigial (from a design
c where wood WAS scorched, giving a valid ratio) but the clamped behaviour is
c correct. rc's denominator would be scrchwd, not scrchcw, in a live version --
c also masked to zero. Do NOT "fix" the ratio without re-deriving the whole block
c and re-validating: with scrchwd=0 the clamp is what makes it right.
              wdnew2=tnum(nsp,n,nf)*plsizenew
              if(wdnew1.gt.wdnew2)then
                add=wdnew1-wdnew2
                rg=scrchgb(n)/(scrchwd(n)+1.e-6)
                rc=scrchcw(n)/(scrchcw(n)+1.e-6)
                scrchwd(n)=scrchwd(n)+add
                scrchgb(n)=scrchwd(n)*rg
                scrchcw(n)=scrchwd(n)*rc
                scrchwd(n)=amin1(wdsize(nsp,n,nf)-burnwd(n),scrchwd(n))
                scrchgb(n)=amin1(gbsize(nsp,n,nf)-burngb(n),scrchgb(n))
                scrchcw(n)=amin1(cwsize(nsp,n,nf)-burncw(n),scrchcw(n))
              end if
 
              
c suckering: legacy applies the constant multiplier here.  With isuckmodl=1 it is
c deferred to the modulated pass below, which needs dth() for every size class.
              if(isuckmodl.eq.0)then
                resprt=dth(n)*firesckr(nsiz,nspt)
                tresprt(nsp)=tresprt(nsp)+resprt
              end if

c new seedlings proportional to number of pre-fire trees in burn area
              estab=fburn(nsev)*firegrm(nsiz,nspt)*pfnum(n)
              tnewpl(nsp)=tnewpl(nsp)+estab

            end do


c ---------------------------------------------------------------------------
c D-62: reserve-limited, cover-braked, severity-dependent suckering (suckprm.inc).
c Runs AFTER the size-class loop because the cover brake must see the canopy that
c SURVIVES this fire, not the one it just killed.
c ---------------------------------------------------------------------------
      if(isuckmodl.eq.1)then

c (a) how much of this species' canopy survived the topkill.  Weight each size
c     class by crown area (~cdiam**2); pfnum-dth is the post-topkill stem count.
        tcan0=1.e-6
        tcan1=0.
        do n=1,6
          nsiz=npsize(n,nsp,nfac,nsub)
          wgt=cdiam(nsiz,nspt)**2
          tcan0=tcan0+pfnum(n)*wgt
          tcan1=tcan1+(pfnum(n)-dth(n))*wgt
        end do
        psurv=tcan1/tcan0
        psurv=amax1(0.,amin1(1.,psurv))

c (b) canopy-cover brake, on the RESIDUAL canopy.  Suckering is suppressed by an
c     INTACT overstory (apical dominance + shade) -- which is exactly what a
c     topkilling fire removes.  Evaluating the species' existing, calibrated
c     ewdcvrsck curve on the PRE-fire canopy (as Treepop.f does, where trees die
c     one at a time under a closed canopy) would return ~0 for a closed aspen
c     stand and forbid the flush precisely when real aspen suckers hardest.  The
c     stand's own lost canopy is therefore discounted by psurv; other layers,
c     which the fire did not top-kill, still suppress.
        if(nwdysp(nspt).eq.2)then
          wcvx=shcancvr(nsub,narea)+trcancvr(nsub,narea)*psurv
        elseif(nwdysp(nspt).eq.1.and.nfac.eq.3)then
          wcvx=shcancvr(nsub,narea)*psurv+trcancvr(nsub,narea)
        else
          wcvx=ushcancvr(nsub,narea)*psurv/(wdcvr(nsub,narea)+1.e-6)
        end if
        ewcv=alint(wcvx,ewdcvrsck(1,1,nspt),2)

c (c) root-carbohydrate reserve availability, as a fraction of the pool's own
c     physiological ceiling.  Bupdate.f caps rsrvs at rsrv_shtrt(2,2)*storbio with
c     storbio = root+wood+gbiom, so THAT is what "full reserves" means here; a
c     healthy clone sits at 0.57-1.0 of it (producer.f targets 0.085-0.15 of
c     storbio against a 0.15 ceiling).  Normalizing on root+rootcrs instead pinned
c     rsvfull near 0.13 -- coarse roots dwarf storbio -- so frsv read 0 in 86% of
c     burning cells and the fire flush was silently switched off (notes/39 P2).
c     All three pools are still prefire here (fireresp updates them after this
c     call), so the ceiling is the clone's pre-fire capacity, not a post-topkill
c     remnant.  The drawdown below is what carries memory to the next fire.
        storbio=root(nsp,nf)+wood(nsp,nf)+gbiom(nsp,nf)
        rsvcap=rsrv_shtrt(2,2,nspt)*storbio
        rsvfull=rsrvs(nsp,nf)/(rsvcap+1.e-6)
        rsvfull=amin1(1.,rsvfull)
        rsvfull=amax1(0.,rsvfull)
        frsv=alint(rsvfull,esckrsv(1,1,nspt),2)

c (d) fire-severity response, hump-shaped in fireline intensity (Dawe et al 2025).
c     fli_kwm<0 flags "no fire model" (ifiremod<=3) - no severity modulation.
        if(fli_kwm.ge.0.)then
          fsev=alint(fli_kwm,esckrfli(1,1,nspt),3)
        else
          fsev=1.
        end if

        esck=ewcv*frsv*fsev
        esck=amax1(0.,esck)
        esck=amin1(1.,esck)

        do n=1,6
          nsiz=npsize(n,nsp,nfac,nsub)
          resprt=dth(n)*firesckr(nsiz,nspt)*esck
          tresprt(nsp)=tresprt(nsp)+resprt
        end do

      end if

      end
