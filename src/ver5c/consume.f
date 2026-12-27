      subroutine consume(init,nf,nfac,nsub,narea)
      include 'arraysiz.inc'
      include 'ENBWK.INC'
      include 'SNWIK.INC'
      include 'consprm.inc'
      include 'funcresp.inc'
      include 'cndprm.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'species.inc'
      include 'statec.inc'
      include 'cvars.inc'
      include 'cdiscnt.inc'
      include 'diettemp.inc'
      include 'plprm.inc'
      include 'fireprm.inc'
      include 'runcon.inc'
c      include 'grdvar1.inc'
      include 'grdvar3.inc'
      include 'grdvar5.inc'
      include 'grdvar7.inc'
      include 'grdvar9.inc'
      include 'names.inc'
      include 'snowdep.inc'
      include 'wdprm.inc'
      include 'pathname.inc'
      include 'filenam.inc'
      include 'effnpp.inc'
      include 'place.inc'
      common /fresp/efrespgh(nsphx),efrespdh(nsphx),efrespcg(nsphx),
     -efrespwd(nsphx)
      integer nhrdchk(nsphx,nsphx,2)


c      real prgt(nsphx),prdt(nsphx),prct(nsphx),prwt(nsphx)
      real brintkg(6),brintkd(6),brintkw(6),brintkc(6)
      real brgintkt(6),brdintkt(6),brwintkt(6),brcintkt(6)
      real prbrwsg(6),prbrwsc(6),prbrwsw(6)
      character*4 endmark
      real nspherd(nsphx)

      real effcond(2,2)
c D-4 (print only): per-tissue sums for snowintk.out (SNWIK.INC)
      real snkdm(4),snko1(4),snko2(4),snkw(4),snke(4),snkb(4),snkl(4)
      data effcond/1.,1.,1.1,1./


      
      if(init.eq.1)then

c diet composition data - preference indices
          if(iomsg.eq.1)write(*,*)'Opening diet.prm'
          open(9,file=adjustl(parmpath//'diet.prm'))
c read number of animal species , number of plant species
          read(9,*)nsppc,npt

          nhrdchk=0
          do nsp=1,nsppc

            read(9,*)nherd
            read(9,*)(nspherd(nh),nh=1,nherd)
            do nh=1,nherd
              nhrdchk(nsp,nh,1)=nspherd(nh)
            end do
c init the first herd/consumer that is this species while reading
c init added herds below
            nscn=nspherd(1)
            if(nscn.gt.nsphx)then
              write(*,*)'Exceed max # anim. spp. on consume.prm',
     -        'species/herd',nsp,nherd
              stop 1
            end if


c plant spp. pref wts and max prop in diet
            do nspt=1,npt
              read(9,*)prfsp(nspt,nscn),prefmax(nspt,nscn)
            end do
c herb tissue pref wts
            read(9,*)prfgr(nscn,1)
            read(9,*)prfdl(nscn,1)
            read(9,*)prfst(nscn,1)
c browse tissue pref wts
            read(9,*)prfgr(nscn,2)
            read(9,*)prfdl(nscn,2)
            read(9,*)prfcg(nscn,2)
            read(9,*)prfbr(nscn,2)


c scale diet plant pref. wts so max value=1
            pmx=1.e-6
            do nspt=1,npt
             pmx=amax1(pmx,prfsp(nspt,nscn))
            end do
            do nspt=1,npt
              prfsp(nspt,nscn)=prfsp(nspt,nscn)/pmx
            end do

c scale diet tissue preference weights so max=1
            do i=1,2
              pmx=amax1(prfgr(nscn,i),prfst(nscn,i),prfdl(nscn,i),
     -          prfcg(nscn,i),prfbr(nscn,i))+1.e-6
              prfgr(nscn,i)=prfgr(nscn,i)/pmx
              prfst(nscn,i)=prfst(nscn,i)/pmx
              prfdl(nscn,i)=prfdl(nscn,i)/pmx
              prfcg(nscn,i)=prfcg(nscn,i)/pmx
              prfbr(nscn,i)=prfbr(nscn,i)/pmx
            end do


c fill in other herds 
            if(nherd.gt.1)then
              do nh=2,nherd
                nscn2=nspherd(nh)    
                do i=1,2
                  prfgr(nscn2,i)=prfgr(nscn,i)
                  prfst(nscn2,i)=prfst(nscn,i)
                  prfcg(nscn2,i)=prfcg(nscn,i)
                  prfdl(nscn2,i)=prfdl(nscn,i)
                  prfbr(nscn2,i)=prfbr(nscn,i)
                end do
                do nspt=1,nptyp
                  prfsp(nspt,nscn2)=prfsp(nspt,nscn)
                  prefmax(nspt,nscn2)=prefmax(nspt,nscn)
                end do
              end do
            end if

          end do

          read(9,221)endmark
221       format(a4)
          if(endmark.ne.'-999')then
            write(*,*)'Wrong end of file for diet.prm '
            write(*,*)'There must be a -999 in cols 1-4 of last line'
            stop 1
          end if
          close(2)


c check
          do nsp=1,nsppc
            nscn=nspherd(1)
            x=0
            do nspt=1,npt
              x=x+prefmax(nspt,nscn)
            end do
            if(x.lt..99)then
              write(*,*)'Sum of prefmax on diet.prm is <1, spec. ',nscn
              stop 1
            end if
          end do

          close(9)


c read consume.prm parameters for each species, using approp herd/consumer index
          if(iomsg.eq.1)write(*,*)'Opening consume.prm'
          open(2,file=adjustl(parmpath//'consume.prm'))

c read number of species 
          read(2,*)nsppc1,npt1
c read number of herds
          read(2,*)nhrd
c read names of herds
          do nscn=1,nhrd
            read(2,*)hbname(nscn)
          end do


          do nsp=1,nsppc1

            read(2,*)nherd
            read(2,*)(nspherd(nh),nh=1,nherd)
            do nh=1,nherd
              nhrdchk(nsp,nh,2)=nspherd(nh)
            end do

c init the first herd/consumer that is this species while reading
c init added herds below
            nscn=nspherd(1)
            if(nscn.gt.nsphx)then
             write(*,*)'Exceed max # anim. spp. on consume.prm',
     -       'species/herd',nsp,nherd
             stop 1
            end if

            do nspt=1,npt1
              read(2,*)crmxsp(nspt,nscn),waste(nspt,nscn)
            end do

            read(2,*)frkmt(nscn),frkmgh(nscn),frkmdh(nscn),frkmcg(nscn),
     -       frkmwd(nscn)

c - if km is at 1/2 max intake then satuation is near 2km
            frespsatgh(nscn)=frkmgh(nscn)*2.
            frespsatdh(nscn)=frkmdh(nscn)*2.
            frespsatcg(nscn)=frkmcg(nscn)*2.
            frespsatwd(nscn)=frkmwd(nscn)*2.

            read(2,*)ungz(nscn)                                 
            read(2,*)((edintk(i,j,nscn),i=1,2),j=1,2)
            read(2,*)((dmdmod(i,j,nscn),i=1,2),j=1,2)
            read(2,*)reachht(nscn)
            read(2,*)((esnwfr(i,j,nscn),i=1,2),j=1,3)
            read(2,*)fcrst(nscn)
            read(2,*)istemcut(nscn)


            do nspt=1,npt1
              if((prfsp(nspt,nscn).eq.0..and.crmxsp(nspt,nscn).gt.0.)
     -         .or.(crmxsp(nspt,nscn).eq.0..and.prfsp(nspt,nscn).gt.0.))
     -           then
                write(*,*)'Warning-'//
     -           'crmxsp=0 while prfsp ne 0 or vice-versa'
                write(*,*)'Animal spp in herd',nscn,' Plant spp. ',nspt
                write(*,*)'crmx prfsp ',crmxsp(nspt,nscn),
     -          prfsp(nspt,nscn)
              end if
            end do

c for each species fill in other subpop param values

            if(nherd.gt.1)then
              do nh=2,nherd
                nscn2=nspherd(nh)    
                ungz(nscn2)=ungz(nscn)
                reachht(nscn2)=reachht(nscn)
                istemcut(nscn2)=istemcut(nscn)
                fcrst(nscn2)=fcrst(nscn)
                frespsatgh(nscn2)=frespsatgh(nscn)
                frespsatdh(nscn2)=frespsatdh(nscn)
                frespsatcg(nscn2)=frespsatcg(nscn)
                frespsatwd(nscn2)=frespsatwd(nscn)
                do i=1,2
                  do j=1,2
                    edintk(i,j,nscn2)=edintk(i,j,nscn)
                    dmdmod(i,j,nscn2)=dmdmod(i,j,nscn)
                  end do                              
                  do j=1,3
                    esnwfr(i,j,nscn2)= esnwfr(i,j,nscn)
                  end do
                end do
                frkmt(nscn2)=frkmt(nscn)
                frkmgh(nscn2)=frkmgh(nscn)
                frkmdh(nscn2)=frkmdh(nscn)
                frkmcg(nscn2)=frkmcg(nscn)
                frkmwd(nscn2)=frkmwd(nscn)
                do nspt=1,nptyp
                  crmxsp(nspt,nscn2)=crmxsp(nspt,nscn)
                  waste(nspt,nscn2)=waste(nspt,nscn)
                end do
              end do
            end if

          end do

          read(2,221)endmark
          if(endmark.ne.'-999')then
            write(*,*)'Wrong end of file for consume.prm '
            write(*,*)'There must be a -999 in cols 1-4 of last line'
            stop 1
          end if
          close(2)

            


c do some checking
          if(nsppc.ne.nsppc1)THEN
            write(*,*)'number anim. species must be same on '
            write(*,*)'consume.prm and diet.prm'
            stop 1
          end if
          if(npt.ne.npt1)then
            write(*,*)'number of plant species must be same on '
            write(*,*)'consume.prm and diet.prm'
            write(*,*)'number on diet.prm and consume.prm',npt1,npt
            stop 1
          end if
          if(npt1.ne.nptyp)then
            write(*,*)'Number of plant species on consume.prm ne. '
     -       //'# on plfile.prm'
            write(*,*)"npt on consume =",npt1,"nptype on plfile=",nptyp
            stop 1
          end if

          do nscn=1,nspcon
            if(frkmt(nscn).eq.0.)then
              write(*,*)'frkmt=0 on consume, herd=',nscn
              write(*,*)'check herd index numbers on consume.prm'
              stop 1
            end if
          end do

c ifuncresp=2 divides by (frkm + forage) rather than by (frkm*2), so a zero
c frkm on any single forage class turns 0/0 into a NaN instead of the Type I
c ramp's clamped 1.  Same startup check as frkmt above, extended to the other
c four -- run ONLY when the gate is on, so the legacy path is untouched and a
c legacy deck keeps whatever it did before.  notes/77.
          if(ifuncresp.eq.2)then
            do nscn=1,nspcon
              if(frkmgh(nscn).eq.0..or.frkmdh(nscn).eq.0..or.
     -           frkmcg(nscn).eq.0..or.frkmwd(nscn).eq.0.)then
                write(*,*)'ifuncresp=2 needs all 5 frkm > 0, herd=',nscn
                write(*,*)'frkm gh,dh,cg,wd =',frkmgh(nscn),frkmdh(nscn),
     -                     frkmcg(nscn),frkmwd(nscn)
                stop 1
              end if
            end do
          end if

          ierr=0
          do nsp=1,nsppc
            do nh=1,nherd
              if(nhrdchk(nsp,nh,1).ne.nhrdchk(nsp,nh,2))then
                write(*,*)'species in herds are not the same in '
     -         //'diet.prm and consume.prm '
                ierr=1 
              end if
            end do
          end do
          if(ierr.eq.1)then
            write(*,*)'nsp  nh  diet  consume'
            do nsp=1,nsppc
              do nh=1,nherd
                write(*,*)nsp,nh,nhrdchk(nsp,nh,1),nhrdchk(nsp,nh,2)
              end do
            end do
          end if


c tree species available browse - based on heights
          do nscn=1,nspcon
            do nspt=1,nptyp
              if(nwdysp(nspt).ne.0)then
                do n=1,6
c nsiz starts out as n (see trninit)
                  nsiz=n
                  avlbr(nsiz,nspt,nscn)=(reachht(nscn)-
     -             canbot(nsiz,nspt)) /
     -             (cantop(nsiz,nspt)-canbot(nsiz,nspt)+.0001)
                  avlbr(nsiz,nspt,nscn)= 
     -              amax1(0.,avlbr(nsiz,nspt,nscn))
                  avlbr(nsiz,nspt,nscn)=
     -              amin1(1.,avlbr(nsiz,nspt,nscn))
                end do
              end if
            end do  
          end do


c F-46, notes/385: preference weights for place alone (place.prm)
          if(iprfpl.eq.1)call placerd

          return
      end if
c end initialization

c not needed - passed in
c     nf=nfpnt(nfac,nsub,narea)

      cvr=cvrfac(nfac,nsub,narea) 
c no cover of this patch type (eg. if no woody cover on the subarea)
      if(cvr.eq.0.)return


c loop over herbivore species

      do 1000 nscn=1,nspcon

c do for all cells in the range of the animal, even if no animals, for habitat selection

        if(ihdfc.eq.1.and.nfmapt(nscn).gt.0.
     -  and.force(nscn,narea).eq.0.)go to 1000

        if(hpopt(nscn).eq.0.)go to 1000





c effect of satiation
        if(cond(nscn).gt.1.)then
          effsat=alint(cond(nscn),effcond,2)
        else
          effsat=1
        end if
c D-1 (print only): effsat for enbudwk.out (ENBWK.INC)
        effsatwk(nscn)=effsat


        xtemp1=0
        xtemp2=0

c loop over plant types in facet
        do 2000 nsp=1,nspmx
          nspt=nspec(nsp,nf)
          if(nspt.ne.0)then

            dgrn=alint(plfnb(nsp),gdigst(1,1,nspt),2)
            efqg=alint(dgrn,edintk(1,1,nscn),2)
            efqd=alint(ddigst(nspt),edintk(1,1,nscn),2)
            efqw=alint(wdigst(nspt),edintk(1,1,nscn),2)
            if(nwdysp(nspt).gt.0)
     -       efqc=alint(cdigst(nspt),edintk(1,1,nscn),2)

c intake rate kg/kg/d - most limiting factor
c no satiation effect yet (need value without it for habitat selection effect)

            if(nwdysp(nspt).eq.0)then
              effs=efsnow(nscn,nsp,nsub,nfac)


              rintkg=crmxsp(nspt,nscn)*amin1(efrespgh(nscn),effs,efqg)

              rintkw=crmxsp(nspt,nscn)*amin1(efrespgh(nscn),effs,efqw)
                                                  
              rintkd=crmxsp(nspt,nscn)*amin1(efrespdh(nscn),effs,efqd)

              rintkc=0.

              efrespt=efrespgh(nscn)*prfg(nscn,nsp,nsub,nfac)+
     -         efrespgh(nscn)*prfw(nscn,nsp,nsub,nfac)+
     -         efrespdh(nscn)*prfd(nscn,nsp,nsub,nfac)

            else

c distribute browse among plant size classes
              call sizebrws(nscn,nsp,nspt,nf,nfac,nsub,prbrwsg,prbrwsc,
     -        prbrwsw)
c MBC2020 all third continuation lines added (*prbrwsg etc)
              do n=1,6
                effs=(1.-fsnwbury(n,nsp,nsub,nfac)) +
     -            fsnwbury(n,nsp,nsub,nfac)*efsnowdep(nscn,nsub,nfac)
                brintkg(n)=crmxsp(nspt,nscn)*
     -           amin1(efrespcg(nscn),effs,efqg)
     -           *prbrwsg(n)
c assume dead leaves distributed among size classes as are green leaves
                brintkd(n)=crmxsp(nspt,nscn)*
     -           amin1(efrespcg(nscn),effs,efqd)
     -           *prbrwsg(n)
                brintkc(n)=crmxsp(nspt,nscn)*
     -           amin1(efrespcg(nscn),effs,efqc)
     -           *prbrwsc(n)
                brintkw(n)=crmxsp(nspt,nscn)*
     -           amin1(efrespwd(nscn),effs,efqw)
     -           *prbrwsw(n)
              end do
              rintkg=sum(brintkg) 
              rintkd=sum(brintkd) 
              rintkw=sum(brintkw) 
              rintkc=sum(brintkc) 

              efrespt=efrespcg(nscn)*prfg(nscn,nsp,nsub,nfac)+
     -         efrespcg(nscn)*prfd(nscn,nsp,nsub,nfac)+
     -         efrespcg(nscn)*prfc(nscn,nsp,nsub,nfac)+
     -         efrespwd(nscn)*prfw(nscn,nsp,nsub,nfac)


            end if




c convert to total g/d = kg/kg/d * 1000g/kg * kgbw/anim * anim#
c hpop()*prfx() is the equiv number of animals or animal-days on a forage
c bring in satiation effect now
c convert to total g/dtmn = g/d * d/dtmn  NOTE!
            crpopdt=1000.*cwtkg(nscn)*hpop(nscn,narea)*effsat*dtmn

            if(nwdysp(nspt).eq.0)then
              gintkt=rintkg*crpopdt * prfg(nscn,nsp,nsub,nfac)
              dintkt=rintkd*crpopdt * prfd(nscn,nsp,nsub,nfac)
              wintkt=rintkw*crpopdt * prfw(nscn,nsp,nsub,nfac)
              cintkt=rintkc*crpopdt * prfc(nscn,nsp,nsub,nfac)
            else
c array operations for woody plants
              brgintkt=brintkg*crpopdt * prfg(nscn,nsp,nsub,nfac)
              brdintkt=brintkd*crpopdt * prfd(nscn,nsp,nsub,nfac)
              brwintkt=brintkw*crpopdt * prfw(nscn,nsp,nsub,nfac)
              brcintkt=brintkc*crpopdt * prfc(nscn,nsp,nsub,nfac)
              gintkt=sum(brgintkt)
              dintkt=sum(brdintkt)
              wintkt=sum(brwintkt)
              cintkt=sum(brcintkt)
            end if
c D-4 (print only): snow terms of each tissue t (1 g, 2 d, 3 w, 4 c) of
c this plant for herd nscn, weighted by the demand formed above, for
c snowintk.out (SNWIK.INC). effs and the snow-limit test (effs < 1 and
c effs <= both other arguments of that tissue's amin1) are recomputed
c from the variables the rate statements use; nothing above reads them.
            snkdp(nscn)=snodep(nsub,nfac)
            if(snkdp(nscn).le.0.)then
              ksnkcl(nscn)=1
            else if(snkdp(nscn).le.15.)then
              ksnkcl(nscn)=2
            else if(snkdp(nscn).le.30.)then
              ksnkcl(nscn)=3
            else if(snkdp(nscn).le.50.)then
              ksnkcl(nscn)=4
            else if(snkdp(nscn).le.65.)then
              ksnkcl(nscn)=5
            else if(snkdp(nscn).le.75.)then
              ksnkcl(nscn)=6
            else if(snkdp(nscn).le.85.)then
              ksnkcl(nscn)=7
            else if(snkdp(nscn).le.100.)then
              ksnkcl(nscn)=8
            else
              ksnkcl(nscn)=9
            end if
            snkw=0.
            snke=0.
            snkb=0.
            snkl=0.
            snko2(1)=efqg
            snko2(2)=efqd
            snko2(3)=efqw
            snko2(4)=efqc
            if(nwdysp(nspt).eq.0)then
              isnkhb(nscn)=1
              nsnkc=1
            else
              isnkhb(nscn)=2
              nsnkc=6
            end if
            do msnk=1,nsnkc
              if(nwdysp(nspt).eq.0)then
c herbaceous: one effs; c has no demand (rintkc=0 above)
                esnk=efsnow(nscn,nsp,nsub,nfac)
                bsnk=fbhsnw(nsp,nsub,nfac)
                snkdm(1)=gintkt
                snkdm(2)=dintkt
                snkdm(3)=wintkt
                snkdm(4)=0.
                snko1(1)=efrespgh(nscn)
                snko1(2)=efrespdh(nscn)
                snko1(3)=efrespgh(nscn)
                snko1(4)=efrespgh(nscn)
              else
c browse: size class msnk, effs as in the size-class loop above
                esnk=(1.-fsnwbury(msnk,nsp,nsub,nfac)) +
     -            fsnwbury(msnk,nsp,nsub,nfac)*efsnowdep(nscn,nsub,nfac)
                bsnk=fsnwbury(msnk,nsp,nsub,nfac)
c no snow here: fsnwbury still holds a value from the last snowy cell
c (SNOWBURY sets it only where snodep > 0), so nothing is buried
                if(snkdp(nscn).le.0.)bsnk=0.
                snkdm(1)=brgintkt(msnk)
                snkdm(2)=brdintkt(msnk)
                snkdm(3)=brwintkt(msnk)
                snkdm(4)=brcintkt(msnk)
                snko1(1)=efrespcg(nscn)
                snko1(2)=efrespcg(nscn)
                snko1(3)=efrespwd(nscn)
                snko1(4)=efrespcg(nscn)
              end if
              do lsnk=1,4
                if(snkdm(lsnk).gt.0.)then
                  snkw(lsnk)=snkw(lsnk)+snkdm(lsnk)
                  snke(lsnk)=snke(lsnk)+snkdm(lsnk)*esnk
                  snkb(lsnk)=snkb(lsnk)+snkdm(lsnk)*bsnk
                  if(esnk.lt.1..and.esnk.le.snko1(lsnk).and.
     -             esnk.le.snko2(lsnk))snkl(lsnk)=snkl(lsnk)+snkdm(lsnk)
                end if
              end do
            end do
            do lsnk=1,4
              if(snkw(lsnk).gt.0.)then
                snkef(lsnk,nscn)=snke(lsnk)/snkw(lsnk)
                snkbu(lsnk,nscn)=snkb(lsnk)/snkw(lsnk)
                snklm(lsnk,nscn)=snkl(lsnk)/snkw(lsnk)
              else
                snkef(lsnk,nscn)=0.
                snkbu(lsnk,nscn)=0.
                snklm(lsnk,nscn)=0.
              end if
            end do


c total foraging time, this plant species and facet
c tpr need not =1 due to time in other facets
            tpr=prfg(nscn,nsp,nsub,nfac)+prfd(nscn,nsp,nsub,nfac)+
     -          prfw(nscn,nsp,nsub,nfac)+prfc(nscn,nsp,nsub,nfac)

c fraction of foraging time on this species on different tissues
            if(tpr.gt.0.)then
              fgr=prfg(nscn,nsp,nsub,nfac)/tpr
              fde=prfd(nscn,nsp,nsub,nfac)/tpr
              fwd=prfw(nscn,nsp,nsub,nfac)/tpr
              fcg=prfc(nscn,nsp,nsub,nfac)/tpr
            end if


c mean intake rate for this plant species, kg/kg/d, 
c weighted by foraging effort to each tissue type
            if(tpr.gt.0.)then
              rintkt=rintkg*fgr + rintkd*fde +
     -               rintkw*fwd + rintkc*fcg 
            else
              rintkt=0
            end if


 
c compute and save intake rate of digestible energy for this grid-cell 
c and final forage pref by species (prop. of foraging effort to each spp.)
c these are used for habitat selection (see svland.f)

c digestible ME energy intake rate MJ/kg/d=kg/kg/d * digestible fraction * MJ ME/kg
            if(tpr.gt.0.)then
              gdig=rintkg*dgrn * fgr
              ddig=rintkd*ddigst(nspt) *fde
              wdig=rintkw*wdigst(nspt) * fwd
              cdig=rintkc*cdigst(nspt) * fcg
              tdigintk= gdig+ddig+wdig+cdig
              cnme =18.5*emetab(nscn)
              tmeintk=tdigintk*cnme

c modifier of IVDMD for animal species
c MBC2026 S52 (notes/60): tdigintk (numerator) weights each class's intake RATE
c by its foraging-effort fraction (gdig=rintkg*dgrn*fgr etc, fgr=prfg/tpr). The
c denominator must carry the SAME f-weights -- and the model already computes
c exactly that as rintkt at :477 (the effort-weighted mean intake rate). As
c written the denominator summed the RAW rates, over-counting classes the animal
c barely forages -> avdig (the IVDMD/dmdmod modifier) biased low, feeding ME
c intake and the energy budget.
              avdig=tdigintk/(1.e-6+rintkt)
              dmdm=alint(avdig,dmdmod(1,1,nscn),2)             
              tmeintk=tmeintk*dmdm

              tmetsum(nscn,1)=tmetsum(nscn,1)+tmeintk                                       
              tmetsum(nscn,2)=tmetsum(nscn,2)+tpr
            end if


c total number of animals (or equiv. animal foraging time) on this plant species, this facet
            popfac=tpr*hpop(nscn,narea)
c D-4 (print only): foraging presence by snow-depth class (SNWIK.INC)
            snkwk(14+ksnkcl(nscn),isnkhb(nscn),nscn)=
     -       snkwk(14+ksnkcl(nscn),isnkhb(nscn),nscn)+popfac
            snkwk(24,isnkhb(nscn),nscn)=snkwk(24,isnkhb(nscn),nscn)+popfac


c accumulators for output of population level intake rate 
            frout(1,nscn)=frout(1,nscn)+popfac
c rintkt doesn't have the effsat applied for the reason noted above
            x=rintkt*effsat
            frout(2,nscn)=frout(2,nscn)+x*popfac
            frout(3,nscn)=frout(3,nscn)+distribfor(nscn)*popfac
            x=tforage(nscn,narea)
            frout(4,nscn)=frout(4,nscn)+x*popfac
            frout(5,nscn)=frout(5,nscn)+efrespt*popfac
            frout(6,nscn)=frout(6,nscn)+effs*popfac


            tfor=frespforgh(nscn)+frespfordh(nscn)+frespforcg(nscn)
            frout(7,nscn)=frout(7,nscn)+tfor*popfac
            frout(8,nscn)=frout(8,nscn)+frespforgh(nscn)*popfac
            frout(9,nscn)=frout(9,nscn)+frespforcg(nscn)*popfac
            frout(10,nscn)=frout(10,nscn)+frespforwd(nscn)*popfac
            frout(11,nscn)=frout(11,nscn)+efrespgh(nscn)*popfac
            frout(12,nscn)=frout(12,nscn)+efrespcg(nscn)*popfac
            frout(13,nscn)=frout(13,nscn)+efrespdh(nscn)*popfac
            frout(14,nscn)=frout(14,nscn)+efrespwd(nscn)*popfac

c calculate actual dead leaf+stem N/B
            dednb=dedn(nsp,nf)/(dedb(nsp,nf)+1.e-6)
c note dwnb is used as the n/b for live stems, not dead

            call consrmv(nscn,nsp,nsub,nfac,nf,narea,
     -      gintkt,dintkt,wintkt,cintkt,
     -      plfnb(nsp),dednb,dwnb(nspt),cagnc(nspt))

          end if

2000    continue


1000  continue

      return
      end


      subroutine consrmv(nscn,nsp,nsub,nfac,nf,narea,
     -gintkt,dintkt,wintkt,cintkt,gnb,dnb,wnb,cnb)

c calculate actual offtake, allowing for availability
c also losses due to plant death

c pass in total grams demanded per dtmn (for whole grid-cell)
c as gintkt,dintkt etc

      include 'arraysiz.inc'
c MBC2026 A-13 (notes/153): carbon ledger hooks in this routine are output only
      include 'lgc.inc'
      include 'consprm.inc'
      include 'cndprm.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'species.inc'
      include 'statec.inc'
      include 'cvars.inc'
      include 'diettemp.inc'
      include 'plprm.inc'
      include 'fireprm.inc'
      include 'runcon.inc'
      include 'grdvar1.inc'
      include 'grdvar3.inc'
      include 'grdvar5.inc'
      include 'grdvar7.inc'
      include 'tvars.inc'
      include 'effnpp.inc'
      include 'filenam.inc'
      include 'wdprm.inc'
      include 'sparfx.inc'
      include 'templit.inc'
      include 'SNWIK.INC'
      include 'OVDRW.INC'

      common /accumkill/prbb(npsizx,nsptx),
     -prbk(npsizx,nsptx),prtk(npsizx,nsptx),numkk(6,nsppx),
     -wdykill(npsizx,nsptx,nsphx),
     -wdyfell(npsizx,nsptx,nsphx)




      real prbrwsg(6),prbrwsc(6),prbrwsw(6),plkill(6),brkill(6)
      real delbtw(6),delbtg(6),delbtc(6),wdth(6),gdth(6),cdth(6)

      nspt=nspec(nsp,nf)

      if(nspt.eq.0)return

c convert total g/dtmn to g/m2subarea/dtmn
c g/m2 = g/dtmn * 1/m2
            aream2=cellsz*subcvr(nsub,narea)*1.e6
            gintk=gintkt/aream2
            dintk=dintkt/aream2
            wintk=wintkt/aream2
            cintk=cintkt/aream2 

           

c calculate removals - intake and wastage (in g/m2subarea)
c convert g/m2 subarea (gintk etc) to g total for grid-cell (gintkt etc)

c if removal in g/m2 subarea exceeds available, reduce intake to that avail


            gwast=gintk*waste(nspt,nscn)
            gremv=gintk+gwast
            if(gremv.gt.tavg(nscn,nsp,nsub,nfac))then
              gwast=tavg(nscn,nsp,nsub,nfac)*waste(nspt,nscn)
              gintk=tavg(nscn,nsp,nsub,nfac)-gwast
              gintkt=gintk*aream2
              gremv=gintk+gwast
            end if

            dwast=dintk*waste(nspt,nscn)
            dremv=dintk+dwast
            if(dremv.gt.tavd(nscn,nsp,nsub,nfac))then
              dwast=tavd(nscn,nsp,nsub,nfac)*waste(nspt,nscn)
              dintk=tavd(nscn,nsp,nsub,nfac)-dwast
              dintkt=dintk*aream2
              dremv=dintk+dwast
            end if

c if a woody, wood intake is fine branch older than CAG
c this is what is included in tavw, no cag (see avlfor and wdforav)
            wwast=wintk*waste(nspt,nscn)
            wremv=wintk+wwast
            if(wremv.gt.tavw(nscn,nsp,nsub,nfac))then
              wwast=tavw(nscn,nsp,nsub,nfac)*waste(nspt,nscn)
              wintk=tavw(nscn,nsp,nsub,nfac)-wwast
              wintkt=wintk*aream2
              wremv=wintk+wwast
            end if



            cwast=cintk*waste(nspt,nscn)
            cremv=cintk+cwast
            if(cremv.gt.tavc(nscn,nsp,nsub,nfac))then
              cwast=tavc(nscn,nsp,nsub,nfac)*waste(nspt,nscn)
              cintk=tavc(nscn,nsp,nsub,nfac)-cwast
              cintkt=cintk*aream2
              cremv=cintk+cwast
            end if


 
c tinspg etc
c accumulate total g intake of this species for diet composition output
c and total offtake calculation over all cells, whole period between
c calls to consrep
c gintkt etc is g/dt, each dt add the g consumed to find total g consumed
            tinspg(nspt,nscn)=tinspg(nspt,nscn)+gintkt
            tinspw(nspt,nscn)=tinspw(nspt,nscn)+wintkt
            tinspd(nspt,nscn)=tinspd(nspt,nscn)+dintkt
            tinspc(nspt,nscn)=tinspc(nspt,nscn)+cintkt


c DMD digestibility of green leaves
            dgrn=alint(gnb,gdigst(1,1,nspt),2)

c grams total biomass, digestible biomass, N, this plant species, this facet
            tinb=gintkt+dintkt+wintkt+cintkt
            tind=gintkt*dgrn + dintkt*ddigst(nspt) +
     -        wintkt*wdigst(nspt) + cintkt*cdigst(nspt)

c modifier of DMD for the animal species - act on composite diet, a function of standard IVDMD
            dmdcomp=tind/(tinb+1.e-6)
c MBC2026 F-42 (notes/381): the multiplier is kept, for the dung below
            xdmd=alint(dmdcomp,dmdmod(1,1,nscn),2)
            tind=tind*xdmd

            tinn=gintkt*gnb + wintkt*wnb + cintkt*cnb
     -        + dintkt*dnb



c summing total grams biomass, digestible biomass and N intakes
c accross all facets in this grid-cell for this time step
c in tcons etc (are zeroed in svland)
c tinb etc are total grams per dtmn for this facet
            tcons(nscn)=tcons(nscn) + tinb
            tconsn(nscn)=tconsn(nscn) + tinn
            tconsd(nscn)=tconsd(nscn) + tind
            spcons(nspt,nscn)=spcons(nspt,nscn)+tinb
            spconsn(nspt,nscn)=spconsn(nspt,nscn)+tinn
            spconsd(nspt,nscn)=spconsd(nspt,nscn)+tind
c D-4 (print only): booked intake tinb of herd nscn by snow-depth class,
c and its intake-weighted snow terms, for snowintk.out (SNWIK.INC);
c gintkt, dintkt, wintkt, cintkt are the intakes as capped above
            jsnk=isnkhb(nscn)
            ksnk=ksnkcl(nscn)
            snkwk(1,jsnk,nscn)=snkwk(1,jsnk,nscn)+tinb
            snkwk(1+ksnk,jsnk,nscn)=snkwk(1+ksnk,jsnk,nscn)+tinb
            snkwk(11,jsnk,nscn)=snkwk(11,jsnk,nscn)+tinb*snkdp(nscn)
            snkwk(12,jsnk,nscn)=snkwk(12,jsnk,nscn)
     -       +gintkt*snkef(1,nscn)+dintkt*snkef(2,nscn)
     -       +wintkt*snkef(3,nscn)+cintkt*snkef(4,nscn)
            snkwk(13,jsnk,nscn)=snkwk(13,jsnk,nscn)
     -       +gintkt*snkbu(1,nscn)+dintkt*snkbu(2,nscn)
     -       +wintkt*snkbu(3,nscn)+cintkt*snkbu(4,nscn)
            snkwk(14,jsnk,nscn)=snkwk(14,jsnk,nscn)
     -       +gintkt*snklm(1,nscn)+dintkt*snklm(2,nscn)
     -       +wintkt*snklm(3,nscn)+cintkt*snklm(4,nscn)


c the variables that store total g/m2subarea removal for each plant type
c for actual removal that occurs in producer model so that producer
c flows operate on actual plant masses at beginning of time step
c wastage transfered to litter below
c we are summing accross animal species here, herbrg etc are zeroed in zflows
            herbrg(nsp)=herbrg(nsp)+gintk
            herbrd(nsp)=herbrd(nsp)+dintk
            herbrw(nsp)=herbrw(nsp)+wintk
            herbrc(nsp)=herbrc(nsp)+cintk
c D-8 (print only): this herd's wastage of each pool, grams, for
c overdraw.out (OVDRW.INC); gwast etc. are g/m2 of subarea, as gintk
            ovdg(6,1,nspt)=ovdg(6,1,nspt)+dble(gwast)*dble(aream2)
            ovdg(6,2,nspt)=ovdg(6,2,nspt)+dble(dwast)*dble(aream2)
            ovdg(6,3,nspt)=ovdg(6,3,nspt)+dble(wwast)*dble(aream2)
            ovdg(6,4,nspt)=ovdg(6,4,nspt)+dble(cwast)*dble(aream2)
            if(lgc_onc.ne.0)call lgcb(lgc_hint,gintk,nf)
            if(lgc_onc.ne.0)call lgcb(lgc_hint,dintk,nf)
            if(lgc_onc.ne.0)call lgcb(lgc_hint,wintk,nf)
            if(lgc_onc.ne.0)call lgcb(lgc_hint,cintk,nf)



c live N consumed for this plant species
c use to update plantn in producer
c wasted and killed N taken off plant below
            herbrn(nsp)=herbrn(nsp) + gintk*gnb + wintk*wnb + cintk*cnb 
c dead N consumed this plant species
c use to update dedn in producer
            herbrm(nsp)= herbrm(nsp) + dintk*dnb 

c flow of undigestible biomass to litter (feces) 
            feces=gintk*(1.-dgrn) + dintk*(1.-ddigst(nspt)) +
     -        wintk*(1.-wdigst(nspt)) + cintk*(1.-cdigst(nspt))
c MBC2026 F-42 (notes/381): dung is what was eaten less what was digested. The
c digested mass (tind) carries the animal's multiplier, so what that adds is
c taken off the dung; at a multiplier of 1 the line above stands to the last bit.
c Not below 0: the multiplier can lift the digested mass above the mass eaten
            if(xdmd.ne.1.)then
              feces=feces - (xdmd-1.)*(gintk*dgrn + dintk*ddigst(nspt) +
     -         wintk*wdigst(nspt) + cintk*cdigst(nspt))
              if(feces.lt.0.)feces=0.
            end if
            herbrf(nsp)=herbrf(nsp) + feces

c accumulate total consumption+wastage g/m2subarea
c this is what goes onto biom2, nppcons, biocons.out
            hrbcon(nscn,nsp,nfac,nsub)=hrbcon(nscn,nsp,nfac,nsub)+
     -       (gremv+dremv+wremv+cremv)


            if(nwdysp(nspt).gt.0)then
              cagcon(nscn,nsp,nfac,nsub)=cagcon(nscn,nsp,nfac,nsub)+
     -        cremv
            end if


c the remaining sections simulate plant death and associated biomass loss
c   and transfer of wastage to litter


c woody species mortality and size reversals

c this is total branch wood consumption in g/m2 subarea
c wintk only included fine branch excluding CAG, so add cintk
            cdemw=cintk+wintk

            trm=cdemw+gintk
            if(nwdysp(nspt).ge.1.and.trm.gt.0.)then

c note biomass removal is already taken care of via wremv
c first calculate distribution of browsing among size classes
              call sizebrws(nscn,nsp,nspt,nf,nfac,nsub,prbrwsg,prbrwsc,
     -         prbrwsw)


              do n=1,6

                if(tnum(nsp,n,nf).gt.0.)then

c amount of biomass to remove from size class - making plant smaller
                  delbtw(n)=prbrwsw(n)*cdemw
                  delbtg(n)=prbrwsg(n)*gintk ! MBC2026 F-76 notes/442
                  delbtc(n)=prbrwsc(n)*cintk

                  delbtw(n)=amin1(delbtw(n),wdsize(nsp,n,nf))
                  delbtg(n)=amin1(delbtg(n),gbsize(nsp,n,nf))
                  delbtc(n)=amin1(delbtc(n),cwsize(nsp,n,nf))

c fraction browsed per time step - wood, cag+leaf, or total

                  frbrwd=delbtw(n)/(wdsize(nsp,n,nf)+1.e-6)
                  frbrcg=delbtc(n)/(cwsize(nsp,n,nf)+1.e-6)
                  frbrlf=delbtg(n)/(gbsize(nsp,n,nf)+1.e-6)


c plant mortality fraction a function of fraction browsed
c  a different response for seedling class
                  if(iplkillwd(nspt).eq.1)frbr=frbrwd
                  if(iplkillwd(nspt).eq.2)frbr=frbrcg+frbrlf
                  if(iplkillwd(nspt).eq.3)frbr=frbrlf

                  if(n.eq.1)then
                    plkill(n)=alint(frbr,seedlingkill(1,1,nspt),2)
                  else
                    plkill(n)=alint(frbr,plkillhb(1,1,nspt),2)
                  end if

c branch mortality a function of fraction browsed
                  brkill(n)=alint(frbr,brkillhb(1,1,nspt),2)

              


c running totals of proportions browsed and killed        
                  prbb(n,nsp)=prbb(n,nsp)+frbr
                  prbk(n,nsp)=prbk(n,nsp)+brkill(n)
                  prtk(n,nsp)=prtk(n,nsp)+plkill(n)
c running total of plants killed- note plkill*tnum = tnkill below
c convert from #/km2 to total # plants over the system = #/km2 * km2/gridcell
                  wdykill(n,nsp,nscn)=wdykill(n,nsp,nscn)+
     -              plkill(n)*tnum(nsp,n,nf)*cellsz

                  numkk(n,nsp)=numkk(n,nsp)+1

                else
                  plkill(n)=0
                  brkill(n)=0
                  delbtw(n)=0
                  delbtg(n)=0
                  delbtc(n)=0
                end if

              end do


              twd=1.e-6
              tcg=1.e-6
              tgb=1.e-6
              do n=1,6
                twd=twd+wdsize(nsp,n,nf)
                tcg=tcg+cwsize(nsp,n,nf)
                tgb=tgb+gbsize(nsp,n,nf)
              end do

c calculate tissues lost to mortality and wastage

              wdiesb=0.
              twood=0.
              do n=1,6
                nsiz=npsize(n,nsp,nfac,nsub)


c plants killed (#/km2)
                tnkill=plkill(n)*tnum(nsp,n,nf)
                tnum(nsp,n,nf)=tnum(nsp,n,nf)-tnkill

c number of replacement sprouts (#/km2)
                tnresp=tnkill*cutsckrt(nsiz,nspt)
                tnum(nsp,1,nf)=tnum(nsp,1,nf)+tnresp


c amount to be transferred to litter along with wastage
                wd=(plkill(n)+brkill(n))*wdsize(nsp,n,nf)
                wd=amax1(wd,0.)
                wdth(n)=wd + wwast*wdsize(nsp,n,nf)/twd
                gd=(plkill(n)+brkill(n))*gbsize(nsp,n,nf)
                gd=amax1(gd,0.)
                gdth(n)=gd + gwast*gbsize(nsp,n,nf)/tgb
                cd=(plkill(n)+brkill(n))*cwsize(nsp,n,nf)
                cd=amax1(cd,0.)
                cdth(n)=cd + cwast*cwsize(nsp,n,nf)/tcg

                pfwd=wood(nsp,nf)/(wood(nsp,nf)+woodcrs(nsp,nf)+1.e-6)
                dthfw(nsp,3)=dthfw(nsp,3)+wdth(n)*pfwd
                dthcw(nsp,3)=dthcw(nsp,3)+wdth(n)*(1.-pfwd)
                dthcg(nsp,3)=dthcg(nsp,3)+cdth(n)
                flbltb(nsp,3)=flbltb(nsp,3)+gdth(n)
                wdiesb=wdiesb+wdth(n)
                twood=twood+wdsize(nsp,n,nf)

c add resprout aboveground back in (subtract from transf to litter)
c g/m2sub = g/plant * plants/km2subarea * km2/m2
c resprouts to be .25 size of size class 1
                wdth(n)=wdth(n)-tnresp*sbsize(1,nspt)*1.e-6 *.25
c root mass of killed plants less root mass of replacement sprouts
                rtmort=(tnkill*rbsize(nsiz,nspt)-
     -               tnresp*rbsize(1,nspt))*1.e-6 *.25
                rtmort=amax1(0.,rtmort)
                dthfr(nsp,3)=dthfr(nsp,3)+rtmort*pfrtrta(nsiz,nspt)
                dthcr(nsp,3)=dthcr(nsp,3)+rtmort*
     -              (1.-pfrtrta(nsiz,nspt))




              end do  
              if(twood.gt.0.)then
                prkill=wdiesb/twood
              else
                prkill=0.
              end if

c root mortality
c MBC2026 S52 (notes/60): was plain '=', which overwrites rather than
c accumulates the k=3 herbivory death slot. ZFLOWS.F zeroes dthfr/dthcr(nsp,3)
c once per CELL, and consrmv is called per herbivore species (do 1000 nscn),
c so a second browsing species overwrote the first's root death. The
c whole-plant-cutter sibling at :955 and the herb path at :993 both use '+='.
              dthfr(nsp,3)=dthfr(nsp,3)+prkill*root(nsp,nf)
              dthcr(nsp,3)=dthcr(nsp,3)+prkill*rootcrs(nsp,nf)
 


c for a whole plant cutter such as beaver, calculate amount of coarse wood
c associated with amount of leaf, cag, or fine wood eaten
c use the max of the 3 to find total amount used (eaten plus wasted)
c reason - need to fell whole stem to get tissues desired

              if(istemcut(nscn).eq.1)then

                do n=1,6
                  nsiz=npsize(n,nsp,nfac,nsub)
                  fw=pfbrbra(nsiz,nspt)*wdsize(nsp,n,nf)
                  cw=wdsize(nsp,n,nf)-fw
                  cw=amax1(cw,1.e-6)
                  cwuse1=delbtg(n)*cw/(gbsize(nsp,n,nf)+1.e-6)
                  cwuse2=delbtc(n)*cw/(cwsize(nsp,n,nf)+1.e-6)
                  cwuse3=delbtw(n)*cw/(wdsize(nsp,n,nf)+1.e-6)
                  cwuse=amax1(cwuse1,cwuse2,cwuse3)
                  gbuse=cwuse*gbsize(nsp,n,nf)/cw
                  cguse=cwuse*cwsize(nsp,n,nf)/cw
                  fbuse=cwuse*fw/cw

c added amount wasted is amount needed to fell, less amount used by eating and normal wastage
                  wastegb=gbuse-delbtg(n)
                  wastegb=amax1(wastegb,0.)
                  gdth(n)=gdth(n)+wastegb

                  wastecg=cguse-delbtc(n)
                  wastecg=amax1(wastecg,0.)
                  cdth(n)=cdth(n)+wastecg
   
c note coarse wood is assumed all wasted - nobody eats it
                  wastefw=fbuse-delbtw(n)
                  wastefw=amax1(wastefw,0.)
                  wdth(n)=wdth(n)+wastefw+cwuse

c add to total offtake+wastage accumulators
     
                  twst= wastegb+wastecg+wastefw+cwuse
                  hrbcon(nscn,nsp,nfac,nsub)=hrbcon(nscn,nsp,nfac,nsub)+
     -             twst

c compute number of plants felled = grams * plant/grams   (#/km2)
                  tnfell=(fbuse+cwuse)/sbsize(nsiz,nspt)
c number of replacement sprouts (#/km2)
                  tnresp=tnfell*cutsckrt(nsiz,nspt)
c update number (#/km2)
                  tnum(nsp,n,nf)=tnum(nsp,n,nf)-tnfell
                  tnum(nsp,1,nf)=tnum(nsp,1,nf)+tnresp

c MBC 2021 accumulate felling by stem cutters
                  wdyfell(n,nsp,nscn)=wdyfell(n,nsp,nscn)+tnfell
                  plkillfell=tnfell/(tnum(nsp,n,nf)+1.e-6)
                  prtk(n,nsp)=prtk(n,nsp)+plkillfell



c aboveground biomass variable (wdsize,gbsize,cagsize) will be reduced
c below, including the wastage
c add resprout aboveground back in (subtract from transf to litter)
c g/m2sub = g/plant * plants/km2subarea * km2/m2
c resprouts to be .25 size of size class 1
                  wdth(n)=wdth(n)-tnresp*sbsize(1,nspt)*1.e-6 *.25
c root mass of felled plants less root mass of replacement sprouts
                  rtmort=(tnfell*rbsize(nsiz,nspt)-
     -               tnresp*rbsize(1,nspt))*1.e-6 *.25
                  rtmort=amax1(0.,rtmort)
                  dthfr(nsp,3)=dthfr(nsp,3)+rtmort*pfrtrta(nsiz,nspt)
                  dthcr(nsp,3)=dthcr(nsp,3)+rtmort*
     -              (1.-pfrtrta(nsiz,nspt))
                 
                
                end do

              end if


c update biomass components
              do n=1,6
                wdsize(nsp,n,nf)=wdsize(nsp,n,nf)-delbtw(n)-wdth(n)
                wdsize(nsp,n,nf)=amax1(0.,wdsize(nsp,n,nf))
                gbsize(nsp,n,nf)=gbsize(nsp,n,nf)-delbtg(n)-gdth(n)
                gbsize(nsp,n,nf)=amax1(0.,gbsize(nsp,n,nf))
                cwsize(nsp,n,nf)=cwsize(nsp,n,nf)-delbtc(n)-cdth(n)
              end do

c if there were root mortality for every bit of wood mortality
c assume not, that wood mortality is incremental, except for stem cutting above
c             frtmort=0
c             crtmort=0
c             do n=1,6
c               nsiz=npsize(n,nsp,nfac,nsub)
c               w0=wdsize(nsp,n,nf)
c               rtmort=delw*rbsize(nspt,nsiz)/sbsize(nspt,nsiz)
c               frtmort=frtmort+rtmort*pfrtrta(n,nsp)
c               crtmort=crtmort+rtmort*(1.-pfrtrta(n,nsp))
c             end do
                           
            end if

c herb species mortality -
            if(nwdysp(nspt).eq.0)then
              bio=gbiom(nsp,nf)+wood(nsp,nf)+dedb(nsp,nf)+1.e-6
              frgr=(gremv+wremv+cremv)/bio
              prkill=alint(frgr,plkillhb(1,1,nspt),2)
c MBC2026 D-119 (notes/63 6): was dthfw(nsp,3) -- the WOODY stem-death slot --
c written from inside the HERB branch. producer.f states the convention twice and
c in words: ":1324 herbaceous stem flows to dead, not litter" (herb sets
c fwbdb and zeroes dthfw at :1035-36; woody does the reverse at :1100), and the
c woody sibling of this very line, :862, writes dthfw correctly. Consequence:
c decomp.f:139 turned this into fine-branch litter C while Bupdate.f:139 -- which
c correctly follows the convention -- debits herb `wood` by fwbdb, which consume.f
c never wrote. So litter GAINED mass the live pool never lost. Every other flow in
c this block is debited by its own accumulator (flbltb->gbiom, dthfr->root,
c dthcrw->crown, dthcg->cagw), which is what makes this one the odd site.
c Measured at 0.37% of all fine-branch litter C over 30 yr (notes/63 6).
              fwbdb(nsp,3)=fwbdb(nsp,3)+prkill*wood(nsp,nf)+wwast
              flbltb(nsp,3)=flbltb(nsp,3)+prkill*gbiom(nsp,nf)+gwast 
              dthcg(nsp,3)=dthcg(nsp,3)+prkill*cagw(nsp,nf)+cwast
              fdbltb(nsp,3)=fdbltb(nsp,3)+dwast
              dthfr(nsp,3)=dthfr(nsp,3)+prkill*root(nsp,nf)
c MBC2026 S52 (notes/60): plain '=' where its five siblings in this block use
c '+='. Same class as :885 -- overwrote the crown/rhizome death of an earlier
c browsing species. Bupdate.f:142 debits crown by dthcrw(nsp,3), so under '='
c only the last herbivore's crown death was applied.
              dthcrw(nsp,3)=dthcrw(nsp,3)+prkill*crown(nsp,nf)
            end if

c nitrogen death, note no retranslocation when a whole plant dies
c coarse wood/root, cag
            if(nwdysp(nspt).ge.1)then
c MBC2026 D-88 (notes/54 F1/F2): was cwrnc(nsp)/cagnc(nsp). These are
c system-plant-type params (nsptx); nsp is the per-location bin. Twins
c Treepop.f:201-2/217 and producer.f:1152-3 use nspt (as does consume.f:543).
              dthncw(nsp,3)=dthcw(nsp,3)*cwrnc(nspt)
              dthncr(nsp,3)=dthcr(nsp,3)*cwrnc(nspt)
              dthncg(nsp,3)=dthcg(nsp,3)*cagnc(nspt)
            end if
c leaves
            flnltn(nsp,3)=flbltb(nsp,3)*plfnb(nsp)
            fdnltn(nsp,3)=fdbltb(nsp,3)*
     -                    dedn(nsp,nf)/(dedb(nsp,nf)+1.e-6)
c fine wood/stem, root
c MBC2026 D-119 (notes/63 6): the N partner must follow the mass. With the herb
c stem flow moved to fwbdb, its N belongs in fwndn (plant->standing dead), not
c dthnfw (plant->litter) -- exactly the split producer.f:1325-1332 makes, with the
c same two comments. Written as an explicit if/else rather than relying on herb
c dthfw(nsp,3) now being identically 0, so the intent is legible at the site.
            if(nwdysp(nspt).eq.0)then
              fwndn(nsp,3)=fwbdb(nsp,3)*fwnc(nsp)
              dthnfw(nsp,3)=0.
            else
              fwndn(nsp,3)=0.
              dthnfw(nsp,3)=dthfw(nsp,3)*fwnc(nsp)
            end if
            dthnfr(nsp,3)=dthfr(nsp,3)*frnc(nsp)
            if(nwdysp(nspt).eq.0)then
               dthncrw(nsp,3)=dthcrw(nsp,3)*crwnc(nsp)
            end if


       return
       end 
