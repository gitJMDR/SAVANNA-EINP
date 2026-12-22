      subroutine funcresp
      include 'arraysiz.inc'
      include 'consprm.inc'
      include 'diettemp.inc'
      include 'runcon.inc'
      include 'funcresp.inc'
      common /fresp/efrespgh(nsphx),efrespdh(nsphx),efrespcg(nsphx),
     -efrespwd(nsphx)

c functional response for each forage class in a grid cell
      data itype/1/        

      do nscn=1,nspcon

c Type III
        if(itype.eq.3)then
         forg2=frespforgh(nscn)*frespforgh(nscn)
         efrespgh(nscn)=forg2/(frkmgh(nscn)*frkmgh(nscn)+forg2)
         ford2=frespfordh(nscn)*frespfordh(nscn)
         efrespdh(nscn)=ford2/(frkmdh(nscn)*frkmdh(nscn)+ford2)
         forc2=frespforcg(nscn)*frespforcg(nscn)
         efrespcg(nscn)=forc2/(frkmcg(nscn)*frkmcg(nscn)+forc2)
         forw2=frespforwd(nscn)*frespforwd(nscn)
         efrespwd(nscn)=forw2/(frkmwd(nscn)*frkmwd(nscn)+forw2)
        end if

c Type II
        if(itype.eq.2)then
         efrespgh(nscn)=frespforgh(nscn)/(frkmgh(nscn)+frespforgh(nscn))
         efrespdh(nscn)=frespfordh(nscn)/(frkmdh(nscn)+frespfordh(nscn))
         efrespcg(nscn)=frespforcg(nscn)/(frkmcg(nscn)+frespforcg(nscn))
         efrespwd(nscn)=frespforwd(nscn)/(frkmwd(nscn)+frespforwd(nscn))
        end if

c Type I
        if(itype.eq.1)then

c plain
c        efrespgh(nscn)=frespforgh(nscn)/(frkmgh(nscn)*2.)
c        efrespdh(nscn)=frespfordh(nscn)/(frkmdh(nscn)*2.)
c        efrespcg(nscn)=frespforcg(nscn)/(frkmcg(nscn)*2.)
c        efrespwd(nscn)=frespforwd(nscn)/(frkmwd(nscn)*2.)
c account for selectivity for green or CAG
c fselectg is diff between fraction foraging effort to green herb
c  and fraction forage that is green herb
c use as an index to weight fresp for green only vs total
c if it is 0, no selectivity for green, use total forage for fresp
c it should never approach 1 since pref for green will decrease as green biom decreases

         tfor=frespforgh(nscn)+frespfordh(nscn)+frespforcg(nscn)

c ifuncresp=2 (simcon.prm, default 0) computes the four class responses in
c Michaelis-Menten form instead of the Type I ramp.  The deck's frkm ARE
c Michaelis-Menten half-saturations -- Hudson & Frank 1987 fit R=A*B/(B50+B)
c and their B50 779 kg/ha is the deck's bison 78 exactly -- so this is using
c the deck's own parameters in the form the cited papers fitted them in, not
c a preference between two forms.  The 2* below makes Type I agree with that
c curve at exactly one point, tfor=frkm; the herds operate at tfor/frkm
c 1.5-1.9, where Type I over-feeds by 25-50 %.  Rationale + the refuted
c alternative: funcresp.inc, notes/76 sec 8.4-8.5, notes/77.
c The selectivity blending below is deliberately SHARED and untouched, so the
c two arms differ only in the functional form -- flipping itype to 2 would
c also drop the blending and confound the comparison.  No amin1 is needed
c here: x/(k+x) <= 1 for x,k >= 0, and consume.f checks all five frkm > 0
c when the gate is on.  Off-state is byte-identical: the else arm holds the
c legacy lines verbatim.
         if(ifuncresp.eq.2)then
           efrespt=tfor/(frkmt(nscn)+tfor)
           efrespdh(nscn)=efrespt
           efrespg=frespforgh(nscn)/(frkmgh(nscn)+frespforgh(nscn))
           efrespb=frespforcg(nscn)/(frkmcg(nscn)+frespforcg(nscn))
           efrespwd(nscn)=frespforwd(nscn)/(frkmwd(nscn)+frespforwd(nscn))
         else

         efrespt=tfor/(frkmt(nscn)*2.)
         efrespt=amin1(efrespt,1.)
         efrespdh(nscn)=efrespt

         efrespg=frespforgh(nscn)/(frkmgh(nscn)*2.)
         efrespb=frespforcg(nscn)/(frkmcg(nscn)*2.)
         efrespg=amin1(efrespg,1.)
         efrespb=amin1(efrespb,1.)

         efrespwd(nscn)=frespforwd(nscn)/(frkmwd(nscn)*2.)
         efrespwd(nscn)=amin1(efrespwd(nscn),1.)

         end if

         prhg=thbfor(nscn)/(tfor+1.e-6)
         if(thbprf(nscn).gt.prhg)then
           fselectg=thbprf(nscn)-prhg
           efrespgh(nscn)=efrespg*fselectg + efrespt*(1.-fselectg)
         else
           fselectg=0
           efrespgh(nscn)=efrespt
         end if


         prcg=tcgfor(nscn)/(tfor+1.e-6)
         if(tcgprf(nscn).gt.prcg)then
           fselectb=tcgprf(nscn)-prcg
           efrespcg(nscn)=efrespb*fselectb + efrespt*(1.-fselectb)
         else
           efrespcg(nscn)=efrespt
           fselectb=0
         end if
       
c         efrespgh(nscn)=amin1(efrespgh(nscn),1.)
c         efrespdh(nscn)=amin1(efrespdh(nscn),1.)
c         efrespcg(nscn)=amin1(efrespcg(nscn),1.)

        end if


      end do

      return
      end
