      subroutine plinit
c initialize parameters and variables - producer model
      include 'arraysiz.inc'
      include 'plprm.inc'
      include 'state.inc'
      include 'runcon.inc'
      include 'names.inc'
      include 'species.inc'
      include 'pathname.inc'
      include 'filenam.inc'
      include 'consprm.inc'
      include 'slprm.inc'
      include 'templit.inc'
      real depth(3),smm(3,3),prtsl(3),rdepth(4)
      character*4 endmark
      

      if(nptyp.eq.0)then
        write(*,*)'nptyp has a value of 0 in plinit '
        stop 1
      endif
       
      do 1 n=1,nptyp

      if(iomsg.eq.1)write(*,*)'Opening plant biomass model parm file',
     -' for spp ',n

      open(2,file=adjustl(parmpath//nppfile(n)))
      write(*,*)n,nppfile(n)
c
c name
      read(2,105)plname(n)
105   format(a)



c index of species type will be that of the order on the plfile.prm


c herb,shrub,or tree lifeform
      read(2,*)nwdysp(n)

c if herb, could be annual, woodies assumed to be perrenial
      if(nwdysp(n).eq.0)then
        read(2,*)nannsp(n)
      else
        nannsp(n)=0
      end if

      read(2,*)prgbinit(n)


c if herb, read a root:shoot ratio for initialization from shoot mass
c plant ht, for windspeed and forage avail in snow
      if(nwdysp(n).eq.0)then
        read(2,*)plht(n)
      end if


c root distribution
      read(2,*)(proot(n,l),l=1,3)
      read(2,*)(rzbot(n,l),l=1,3)

c photosynthesis 
      read(2,*)pnetmx(n)
      read(2,*)pslfnb
      read(2,*)csfixa(n),csfixb(n)
      read(2,*)(tcsm(i,n),i=1,3)
      read(2,*)((eco2ps(i,j,n),i=1,2),j=1,3)

c light and leaf area
      read(2,*)splwt(n)
      if(splwt(n).eq.0.)then
        write(*,*)'area splwt=',splwt(n),' species ',n
        stop 1
      end if
      if(nwdysp(n).ge.1)then
        read(2,*)rprojlai(n)
      end if

      if(nwdysp(n).eq.0)then
        read(2,*)spwwt(n)
        if(spwwt(n).eq.0.)then
          write(*,*)'area spwwt=',spwwt(n),' species ',n
          stop 1
        end if
      end if
 
      read(2,*)widlf(n)

      read(2,*)alpha(n)
      read(2,*)radk(n)

c effects on Ps
      read(2,*)((ewgr(i,j,n),i=1,2),j=1,2)
      read(2,*)((esrp(i,j,n),i=1,2),j=1,2)


c respiration
      read(2,*)((resplvs(i,j,n),i=1,2),j=1,3)
      read(2,*)resprts(n)
      read(2,*)respstm(n)
      if(nwdysp(n).ge.1)read(2,*)respwd(n)
      read(2,*)resprtmp(n)
      read(2,*)respmps(n)
      read(2,*)respgr(n)

c allocation to flowers, fruits, seeds for herbs
c woody allocation to reproduction is parameterized in the pop param file
      if(nwdysp(n).eq.0)then
        read(2,*)((prflowerseed(i,j,n),i=1,2),j=1,2)
        read(2,*)prseed(n),prflower(n),prfruit(n)
      end if

c ratio of leaf to stem in CAG  - herbs can be set to 0 
      if(nwdysp(n).ge.1)then
        read(2,*)icagcalc(n)
        read(2,*)rlfstcag(n)
        read(2,*)prlfgcag(n)
        read(2,*)gballocmx(n)
      else
        rlfstcag(n)=0
        prlfgcag(n)=0
        gballocmx(n)=1
      end if

c leaf and root/shoot allocation - herbaceous 
      if(nwdysp(n).eq.0)then
        read(2,*)((prlf(i,j,n),i=1,2),j=1,2)
        read(2,*)((efprlfall(i,j,n),i=1,2),j=1,2)
        read(2,*)shootrt(n)
        read(2,*)stmperr(n)
        read(2,*)((shootalloc(i,j,n),i=1,2),j=1,3)
        read(2,*)((ewal(i,j,n),i=1,2),j=1,2)

        read(2,*)((enal(i,j,n),i=1,2),j=1,2)
        read(2,*)icrowns(n)
        read(2,*)((rtcrwn(i,j,n),i=1,2),j=1,2)



c prop roots that are fine (or not crowns)
c prop stems that is fine branch and bark
c - tree values are derived from pfrtrta , pfbrbra in wdalloc
        pfinert(n)=1.
        pfinewd(n)=1.
      end if

c characteristic leaf/fine branch/root proportions - woody
c only for calculating active N:B 
      if(nwdysp(n).gt.0)then
        read(2,*)prwdlf 
        read(2,*)prwdbr 
        read(2,*)prwdrt 
      end if

c effect of water on root/shoot and leaf/stem alloc of woody plants
c effect of woody canopy cover on plant size increase via wood growth
      if(nwdysp(n).ge.1)then
        read(2,*)((ewal(i,j,n),i=1,2),j=1,2)
        read(2,*)((ewwgr(i,j,n),i=1,2),j=1,2)
        read(2,*)((ewdcvrgr(i,j,n),i=1,2),j=1,4)
      end if

c carbon reserves and upward translocation
      read(2,*)trnmx(n)
      read(2,*)((rsrv_shtrt(i,j,n),i=1,2),j=1,2)
      read(2,*)((rsrv_effgr(i,j,n),i=1,2),j=1,2)

c roots
      read(2,*)rootrad(n)
      read(2,*)splrt(n)

c nitrogen concentrations
      read(2,*)seednb(n),flowernb(n),fruitnb(n)
      read(2,*)((leafn_age(i,j,n),i=1,2),j=1,2)
      read(2,*)((eplnlfn(i,j,n),i=1,2),j=1,2)
      read(2,*)dlnb(n)
      read(2,*)rtnb(n),drnb(n)
      read(2,*)stemnb(n),dwnb(n)
      if(nwdysp(n).eq.0)then
        read(2,*)crwnnb(n),dcrwnnb(n)
      end if
      if(nwdysp(n).ge.1)then 
        read(2,*)cwrnc(n)
        read(2,*)cagnc(n)
      else
        cagnc(n)=0
        cwrnc(n)=0
      end if



      read(2,*)rtrnloss(n)

c N parameters for herbs
      if(nwdysp(n).eq.0)then
        prshootmax=shootrt(n)/(1.+shootrt(n))
        prshootmid=.5*prshootmax
        actvnbmx(n)=prshootmid*prlf(2,2,n)*leafn_age(2,1,n) +
     -         prshootmid*(1.-prlf(2,2,n)-
     -         prflowerseed(2,2,n))*stemnb(n) +
     -         prshootmid*prflowerseed(2,2,n)*seednb(n) +
     -         (1.-prshootmid)*rtnb(n)
        actvnbmn(n)=prshootmax*prlf(2,2,n)*leafn_age(2,2,n) +
     -         prshootmax*(1.-prlf(2,2,n)-prflowerseed(2,2,n))*dwnb(n) +
     -         prshootmax*prflowerseed(2,2,n)*seednb(n) +
     -         (1.-prshootmax)*drnb(n)
      end if
c N parameters for woodies
      if(nwdysp(n).gt.0)then
        actvnbmx(n)=prwdlf*leafn_age(2,1,n) +
     -             prwdbr*stemnb(n) + 
     -             prwdrt*rtnb(n)
        actvnbmn(n)=prwdlf*leafn_age(2,2,n) +
     -             prwdbr*dwnb(n) +
     -             prwdrt*drnb(n)
      end if 

c include the labile carbon pool, pad 15%
      rsrvmn=(rsrv_effgr(2,1,n)+rsrv_effgr(2,2,n))/2.
      actvnbmn(n)=(actvnbmn(n)/(1.+rsrvmn)) *.85
      actvnbmx(n)=(actvnbmx(n)/(1.+rsrvmn)) *1.15


c effect of leaf N on Ps - scaled to specified max Ps rate, leaf N content
      if(pslfnb.gt.0.)then
        slp=pnetmx(n)/pslfnb
        pnmxnb=slp*leafn_age(2,1,n)
        elfnps(1,1,n)=0
        elfnps(2,1,n)=0
        elfnps(1,2,n)=leafn_age(2,1,n)
        elfnps(2,2,n)=pnmxnb/pnetmx(n)
      else
        elfnps(1,1,n)=0
        elfnps(1,2,n)=1
c MBC2026 S49 (notes/55): this is the pslfnb<=0 "no leaf-N effect on Ps" fallback,
c which must be a FLAT multiplier of 1. y1 was leafn_age(1,1,n) -- the leaf-AGE
c x-coordinate from the deck (plgrass '5,.0256,45.,.0152' -> 5.0), not a multiplier.
c Since plfnb (~0.02) << x2=1, alint returned ~5: a ~5x Ps BOOST, the opposite of
c "no effect". y2 is already pinned at 1 on the line below.
        elfnps(2,1,n)=1
        elfnps(2,2,n)=1
      end if

c effect of low plant N:B on Ps
      enps(1,1,n)=actvnbmn(n)
      enps(1,2,n)=actvnbmn(n) + .15*(actvnbmx(n)-actvnbmn(n))

      enps(2,1,n)=0.
      enps(2,2,n)=1.

c check to make sure seed n/b is not below the min n/b for Ps
c with a buffer of 15%
      if(seednb(n).lt.enps(1,2,n))then
         write(*,*)'seed n/b is too low relative to plant n/b '//
     -   'as the outcome leaf, root n/b parameters, species-'
         stop 1
      end if    

c death
      read(2,*)((drwatl(i,j,n),i=1,2),j=1,2)
      read(2,*)((drwats(i,j,n),i=1,2),j=1,2)
      read(2,*)((drwatr(i,j,n),i=1,2),j=1,2)
      if(nwdysp(n).ge.1)then
        read(2,*)((ewcwdth(i,j,n),i=1,2),j=1,2)
        read(2,*)(drcwdsiz(k,n),k=1,6)
      end if
      read(2,*)((drtmpl(i,j,n),i=1,2),j=1,2)
      read(2,*)((drtmps(i,j,n),i=1,2),j=1,2)
      read(2,*)((drtmpr(i,j,n),i=1,2),j=1,2)

      if(nwdysp(n).eq.0)then
        read(2,*)drcrwn(n)
      end if


      if(nwdysp(n).eq.0.and.nannsp(n).eq.1)then
        read(2,*)((drsdsht(i,j,n),i=1,2),j=1,2)
      end if

      read(2,*)drwatrlog(n)

      if(nwdysp(n).ge.1)then
        read(2,*)jdaydorm(1,n),jdaydorm(2,n)
        read(2,*)dayldorm(n)
        read(2,*)drphen(n)
      end if


c deadfall
      read(2,*)falr(n)
      if(nwdysp(n).eq.0)then
        read(2,*)((snowdeadfall(i,j,n),i=1,2),j=1,2)
      end if
      read(2,*)flowerseedfall(n)
c seed and fruit decay
      read(2,*)seeddecay(n),fruitdecay(n)

c digestibility
      read(2,*)((gdigst(i,j,n),i=1,2),j=1,2)
      read(2,*)ddigst(n),cdigst(n),wdigst(n)
c N uptake
      read(2,*)upnkm(n)
      read(2,*)((efwnup(i,j,n),i=1,2),j=1,2)
      read(2,*)((upwtblw(i,j,n),i=1,2),j=1,2)

c initial lignin concentrations
      read(2,*)fltlig(n)
      read(2,*)frtlig(n)

      read(2,*)fbrlig(n)
      read(2,*)cbrlig(n)
      read(2,*)crtlig(n)




      if(nwdysp(n).eq.0)then
        annppt=0
        do m=1,12
          annppt=annppt+pptavg(m)
        end do
c eqns for lignin from century
        if(fltlig(n).lt.0.)fltlig(n)=.02 + .0012*annppt/10.
        if(frtlig(n).lt.0.)frtlig(n)=.26 - .0015*annppt/10.
      end if

      read(2,221)endmark 
221   format(a4)
      if(endmark.ne.'-999')then
        write(*,*)'Wrong end of file for plant parm file spp. ',n
        write(*,*)'There must be a -999 in cols 1-4 of last line'
        write(*,*)'Press Enter'
        read(*,*)
        stop 1
      end if
c
      close(2)
1     continue

      
      open(2,file=adjustl(outpath//'upmx.out'))

      write(2,*)'Estimated N uptake rates  gN/groot/d '
c N parameters
      do n=1,nptyp

c get a crude estimate of what N uptake rate should be to be in balance w. Ps
c g B/gleaf/d = umol/m2/s * m2/gleaf * hr/d * sec/hr * gB/gC * gC/molCO2 * umol/mol
        psbmx=pnetmx(n)*(1./splwt(n))*12.*3600.*2.5*12.*1.e-6
c gN/gleaf/d = gB * N/B
        gnmx=psbmx*actvnbmx(n)
c gN/groot/d = gN/gleaf * gleaf/groot
        if(nwdysp(n).eq.0)then
          upn=gnmx*shootrt(n)*prlf(2,2,n)
        else
c for woodies, estim. leaf/root = 1. - can move code this to get actual values
          upn=gnmx*1
        end if
        write(2,*)'Species',n,'rate-',upn

      end do
      close(2)




c herb population parameters
      do nspt=1,nptyp
        if(nwdysp(nspt).eq.0)then
          if(iomsg.eq.1)write(*,*)'Opening plant pop parm file for spp',
     -    nspt
          open(2,file=adjustl(parmpath//trpopfile(nspt)))
          read(2,*)exog_seed_repro(nspt)
          read(2,*)hbgerm(nspt)
          read(2,*)((ewgrmb(i,j,nspt),i=1,2),j=1,2)
          read(2,*)((ehrbeb(i,j,nspt),i=1,2),j=1,2)
          read(2,*)((elitreb(i,j,nspt),i=1,2),j=1,2)
          read(2,*)((plkillhb(i,j,nspt),i=1,2),j=1,2)
          close(2)
        end if
      end do


c ensure there are shrubs and trees
      nsh=0
      ntr=0
      do n=1,nptyp
        if(nwdysp(n).eq.1)nsh=nsh+1
        if(nwdysp(n).eq.2)ntr=ntr+1
      end do
      if(nfacet.eq.3.and.nsh.eq.0)then
        write(*,*)'No plants defined as shrubs yet a shrub facet ',
     -   'is to be simulated '
        stop 1
      end if
      if(nfacet.ge.2.and.ntr.eq.0)then
        write(*,*)'No plants defined as trees yet a tree facet ',
     -   'is to be simulated '
        stop 1
      end if

      if(iomsg.eq.1)then
        write(*,*)'The following plant types are defined '
        do n=1,nptyp
          if(nwdysp(n).eq.0)write(*,*)plname(n),' herb'
          if(nwdysp(n).eq.1)write(*,*)plname(n),' shrub'
          if(nwdysp(n).eq.2)write(*,*)plname(n),' tree'
        end do
      end if


c map root distribution from root layers into soil layers
      do nst=1,nsoil
        depth(1)=dep1(nst)
        depth(2)=hdep(nst)
        depth(3)=sdepth(nst)
        do nspt=1,nptyp
          rdepth(1)=0
          rdepth(2)=amin1(rzbot(nspt,1),depth(3))
          rdepth(3)=amin1(rzbot(nspt,2),depth(3))
          rdepth(4)=amin1(rzbot(nspt,3),depth(3))
          do nsl=1,3
            if(nsl.eq.1)call inlay(nsl,0.,depth(1),rdepth,smm)
            if(nsl.gt.1)call inlay(nsl,depth(nsl-1),depth(nsl),
     -      rdepth,smm)
          end do
          do nsl=1,3
            prtsl(nsl)=0
            do nrootl=1,3
              if(smm(nsl,nrootl).gt.0.)then
                prtsl(nsl)=prtsl(nsl)+
     -           proot(nspt,nrootl)* smm(nsl,nrootl)/
     -           (rdepth(nrootl+1)-rdepth(nrootl))
               end if
            end do
          end do

          smmt=0
          do nsl=1,3
            smmt=smmt+prtsl(nsl)
          end do

          do nsl=1,3
            prootswl(nspt,nsl,nst)=
     -        prtsl(nsl)/smmt
          end do

        end do
      end do



      return
      end
