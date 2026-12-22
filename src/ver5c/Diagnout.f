      subroutine diagnout(ncel,narea)
c Diagnostic output for selected grid-cells
c Runtime output for selected facet, subarea, species
      include 'arraysiz.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'statec.inc'
      include 'stateh.inc'
      include 'runcon.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'plprm.inc'
      include 'wdprm.inc'
      include 'treegr.inc'
      include 'species.inc'
      include 'effnpp.inc'
      include 'slprm.inc'
      include 'templit.inc'
      include 'watrfl.inc'
      include 'cvars.inc'
      include 'faccum.inc'
      include 'csom.inc'
      include 'laindx.inc'
      include 'dectemp.inc'
      include 'snowdep.inc'
      include 'fuelmoist.inc'
      include 'fireprm.inc'
      include 'tvars.inc'
      real plsize(6),crdiam(6),plntht(6),cagsize(6),stdiam(6)
      real wsize(6),gsize(6)
      real cvrsz(6),prsize(6)
      real sw(3)
      real sht(nsppx)
      real hdensp(4)
      common /swdiags/swdiag(3),nswdiag

      common/pscsavg/psrtavg,cs1avg,csavg,pscsnum,wueavg,
     -pstotavg,rmaintavg,rgrowthavg,exudeavg,totnppavg,
     -totnppavg2,efftavg,effwavg,effnavg,efflavg

      common /diagsv/leafagediag,plncdiag,plfnbdiag,
     -actvbncdiag,wtrlvldiag,wtrlvltopdiag
      real leafagediag

c for now, only the single selected facet
      nf=nldiag
      nfac=nfdiag
      nsub=nsdiag

      nsp=nspdiag
      nspt=nspec(nsp,nf)


c express as g/m2 facet or subarea - also see similar statement in nupdate
      if(idiagcvr.eq.1)then
        cvr=cvrfac(nfac,nsub,nadiag(1))
c express as g/m2 subarea
      else
        cvr=1
      end if


      if(nspt.gt.0)then
        if(nwdysp(nspt).ge.1)then
          dinc=0
c only report dinc at end of year, it is an cumulative annual rate
          if(month.eq.12)then
          tn=1.e-6
          do n=1,6
            dinc= dinc+dincrt(nsp,n,nf)*tnum(nsp,n,nf)
            tn=tn+tnum(nsp,n,nf)
          end do
          dinc=dinc/tn 
          end if
        else
          dinc=0
        end if

        storbio=gbiom(nsp,nf)+root(nsp,nf)+wood(nsp,nf)
        if(storbio.gt.1.e-6)then
          rsv=rsrvs(nsp,nf)/storbio
          trsv=targetrsv(nsp)/storbio
        else
          rsv=0
          trsv=0
        end if

        wdlai=contagn(nspt)*wdylaip(nsub,nfac)+
     -   (1.-contagn(nspt))*wdylais(nsub)
c totlai and wdylaip are on canopy basis
        if(nfac.ge.2)then
          canlai=totlai(nsp,nsub,nfac)
          canwdlai=wdylaip(nsub,nfac)
        else
          canlai=0
          canwdlai=0
          wdlai=0
        end if
      end if

      tsht=gbiom(nsp,nf)+wood(nsp,nf)+dedb(nsp,nf)

      write(30,100)datestr,ppt(narea),gbiom(nsp,nf)/cvr,
     -   wood(nsp,nf)/cvr,dedb(nsp,nf)/cvr,crown(nsp,nf)/cvr,
     -   root(nsp,nf)/cvr,cagw(nsp,nf)/cvr,woodcrs(nsp,nf)/cvr,
     -   rootcrs(nsp,nf)/cvr,
     -   seedbank(nsp,nf)/cvr,flowerseed(nsp,nf)/cvr,
     -   fruit(nsp,nf)/cvr, rsv,

     -   grnlai(nsp,nsub,nfac),stmlai(nsp,nsub,nfac),
     -   dedlai(nsp,nsub,nfac),totlai(nsp,nsub,nfac),canlai,
     -   tsublai(nsp,nsub),
     -   wdylaip(nsub,nfac),canwdlai,wdylais(nsub),wdlai,
     -   wdylaimx(nsub,nfac),patchlai(nsub,nfac),

     -   dinc,wdcvr(nsub,narea),shcvr(nsub,narea),
     -   tsht/cvr,plantn(nsp,nf)/cvr,
     -   effgrw(nsp),shootroot(nsp),
     -   targetrsv1(nsp),targetrsv2(nsp),trsv
100   format(a9,',',12(f9.2,','),f7.3,',',11(f5.2,','),2(f7.4,',')
     -f6.3,',',f6.5,',',f8.2,',',f8.2,',',f6.2,
     -2(',',f7.3),3(',',f7.3))




      dnb=dedn(nsp,nf)/(dedb(nsp,nf)+1.e-6)
      if(dnb.gt.1..or.dnb.lt.0.)then
        dnb=0.
      end if
      nsl=nstp(nsub,narea)

  

c for output purposes, soil water is average of
c post infiltration and time step value (see water.f)
c this also averages over dts/month
      dts=nswdiag
      do l=1,3
        if(nswdiag.gt.0)then
          sw(l)=swdiag(l)/dts
        else
          sw(l)=swatr(l,nf)
        end if
c       if(wtblwt(l,nfac,nsub).gt.0.)sw(l)=sw(l)+wtblwt(l,nfac,nsub)
      end do
      swdiag=0.
      nswdiag=0
      frpaw12=(sw(1)+sw(2)-wltp(1,nsl)-wltp(2,nsl))/
c MBC2026 S49 (notes/55): 2nd term was fcap(2)-wltp(1), mixing layer-2 field
c capacity with layer-1 wilting point. The numerator debits both layers correctly
c and the layer-3 sibling :152 sets the per-layer form. Diagnostic output only.
     -        (fcap(1,nsl)-wltp(1,nsl)+fcap(2,nsl)-wltp(2,nsl))
      frpaw3=(sw(3)-wltp(3,nsl))/(fcap(3,nsl)-wltp(3,nsl))

      write(31,101)datestr,leafagediag,
     -  plncdiag,actvbncdiag,plfnbdiag,dnb,
     -  wtrlvltopdiag,wtrlvldiag,sw(1),sw(2)
     -  ,sw(3),wtblwt(1,nfac,nsub),wtblwt(2,nfac,nsub),
     -  wtblwt(3,nfac,nsub),
     -  snodep(nsub,nfac),snowat(nf),ncrust(narea),pett,frpaw12,
     -  frpaw3,dayln,tday,cldsite,radsite,swrad,par,fm1,fm10,
     -  fm100(narea),fm1000(narea),herbmoist(nsub,nfac)
c MBC2026 S61 (D-125, notes/77): the final field carries herbmoist, which is
c 30.+.9*rwctot (fuelmoistall.f:242) on a 0-100 relative-water-content scale, so
c its true range is 30-120.  f5.2 caps at 99.99, so every timestep with soil
c relative water content above ~78 % -- routine in an EINP spring -- printed
c '*****' (measured: 1055 of 1921 rows, 55 % of the file, on the 1981-2020
c hindcast).  Widened to f6.2.  The other four fields in that group (fm1..fm1000)
c are 0-1 fractions and keep f5.2.
101   format(a9,',',f8.2,',',4(f8.6,','),2(f5.3,','),
     -  8(f6.1,','),i2,',',f5.2,3(',',f5.2),',',
     -  f6.2,',',4(f5.2,','),4(f5.2,','),f6.2,',')

c converting cs from mol to mmol/m2/s
      zip=0.
      if(psrtavg.gt..1)then 
        ratio=cs1avg/ psrtavg
      else
        ratio=0
      end if
c MBC2021 remove totnppavg and totnppavg, zip from output - they don't exist
      write(32,320)datestr,effnavg/pscsnum,efftavg/pscsnum,
     -effwavg/pscsnum,efflavg/pscsnum,
     -csavg*1000./pscsnum,cs1avg*1000./pscsnum,
     -psrtavg/pscsnum,wueavg/pscsnum,cs1avg/(psrtavg+1.e-6),
     -pstotavg/cvr,rmaintavg/cvr,
     -rgrowthavg/cvr,exudeavg/cvr
      psrtavg=0
      cs1avg=0
      csavg=0
      wueavg=0
      pstotavg=0
      rmaintavg=0
      rgrowthavg=0
      exudeavg=0
      effszgsavg=0
      effszgravg=0
      efftavg=0
      effnavg=0
      effwavg=0
      efflavg=0
      pscsnum=0
      
320   format(a9,',',4(f5.3,','),2(f7.2,','),f6.2,',',f7.2,',',e10.3,
     -',',2(f7.2,','),2(f6.3,','))

      do i=1,4
        if(nscdia(i).ne.0)then
          hdensp(i)=hpop(nscdia(i),narea)/cellsz
        else
          hdensp(i)=0.
        end if
      end do
      hdent=0.
      do  nsc=1,nspcon
        hdent=hdent+hpop(nsc,narea)/cellsz
      end do  

c
      tlocanp=0.
      tlocbnp=0.
      tloccon=0.
      tlocsht=0.
      do nsp=1,nspmx
        tlocanp=tlocanp+fsnpp(nsp,nsub,nfac,ncel)
        tlocbnp=tlocbnp+fbnpp(nsp,nsub,nfac,ncel)
        tloccon=tloccon+fcons(nsp,nsub,nfac,ncel)
        tlocsht=tlocsht+gbiom(nsp,nf)+wood(nsp,nf)+dedb(nsp,nf)
      end do   
      nsp=nspdiag
      write(33,102)datestr,fsnpp(nsp,nsub,nfac,ncel)/cvr,
     -  fbnpp(nsp,nsub,nfac,ncel)/cvr,fcons(nsp,nsub,nfac,ncel)/cvr,
     -  tlocanp/cvr,tlocbnp/cvr,tloccon/cvr,fppt(nsub,nfac,ncel),
     -  fssnppt(ncel,1)/cvr,fssnppt(ncel,2)/cvr,fssnppt(ncel,3)/cvr,
     -  fssnppt(ncel,4)/cvr,patchlai(nsub,nfac),tlocsht/cvr,
     -  hdensp(1),hdensp(2),hdensp(3),hdent
102     format(a9,',',11(f7.1,','),f5.2,',',5(f7.1,','))



      if(nspt.gt.0)then

      if(nwdysp(nspt).gt.0)then

        call wdszcl(narea)
        call wdysizes(nsp,nspt,nf,nfac,nsub,plsize,crdiam,plntht,
     -  stdiam)
        do n=1,6
          if(tnum(nsp,n,nf).gt.0)then
c g/plant = g/m2 * m2/km2 * plants/km2
            cagsize(n)=cwsize(nsp,n,nf)*1.e6/tnum(nsp,n,nf)
            wsize(n)=wdsize(nsp,n,nf)*1.e6/tnum(nsp,n,nf)
            gsize(n)=gbsize(nsp,n,nf)*1.e6/tnum(nsp,n,nf)
          else
            cagsize(n)=0
          end if
        end do
c mean sizes
        cdt=0
        htt=0
        cvt=0
        cvtall=0
        do n=1,6
c  weight by canopy area, or just number (set area=1)
          area=3.14*(crdiam(n)/2)**2
c          area=1.
          cdt=cdt+crdiam(n)*tnum(nsp,n,nf)*area
          htt=htt+plntht(n)*tnum(nsp,n,nf)*area
          cvrsz(n)=tnum(nsp,n,nf)*area
          cvt=cvt+cvrsz(n)
          if(plntht(n).ge.2.5)cvtall=cvtall+cvrsz(n)
        end do
        if(cvt.gt.0)then
          cdt=cdt/cvt
          htt=htt/cvt
          prtall=cvtall/cvt
          do n=1,6
            prsize(n)=cvrsz(n)/cvt
c convert to m2/m2 cover
            cvrsz(n)=cvrsz(n)*1.e-6
          end do
        end if
        if(nwdysp(nspt).eq.1)cagcvr=(cagw(nsp,nf)+
     -   gbiom(nsp,nf))/(shcvr(nsub,narea)+1.e-6)
        if(nwdysp(nspt).eq.2)cagcvr=(cagw(nsp,nf)+
     -   gbiom(nsp,nf))/(wdcvr(nsub,narea)+1.e-6)
        write(83,103)datestr,(crdiam(n),n=1,6),(plntht(n),n=1,6),
     -  (tnum(nsp,n,nf)/100.,n=1,6),(cvrsz(n),n=1,6),
     -  (cagsize(n)/1000.,n=1,6),cdt,htt,prtall,cagcvr,
     -  dincr(1,nsp)

        if(month.eq.12.)then
          if(sdiam(1,nspt).gt.0.)then
            write(89,104)datestr,(dincrt(nsp,n,nf),n=1,6),
     -     (stdiam(n),n=1,6)
          else
            write(89,104)datestr,(dincrt(nsp,n,nf),n=1,6),
     -     (crdiam(n),n=1,6)
          end if
 
        end if

103     format(a9,',',12(f6.3,','),6(f9.1,','),6(f6.3,','),6(f6.3,','
     -   ),f5.2,',',f5.2,',',f5.3,',',f7.0,',',f5.2)
104     format(a9,',',6(f7.4,','),6(f7.2,','))
c        write(83,103)datestr,(gsize(n)/1000,n=1,6),
c    -   (cagsize(n)/1000.,n=1,6),(tnum(nsp,n,nf)/100,n=1,6),
c    -   (wsize(n)/1000,n=1,6)

      end if
      end if


      do nsp=1,nspmx
        nspt=nspec(nsp,nf)
        if(nspt.gt.0)then
          sht(nsp)=gbiom(nsp,nf)+dedb(nsp,nf)
          if(nwdysp(nspt).eq.0)sht(nsp)=sht(nsp)+wood(nsp,nf)
        else
          sht(nsp)=0.
        end if
      end do
      write(84,110)datestr,((sht(nsp))/cvr,nsp=1,nspmx),
     - (root(nsp,nf)/cvr,nsp=1,nspmx)
110   format(a9,',',50(f10.2,','))




c decomp model output
c lamto      write(39,*)sstrcis(1,nf),sstrcis(2,nf)
      tlitbio=(smetcis(1,nf)+sstrcis(1,nf)+ssom1ci(1,nf))*2.5
      somcn=(ssom1ci(1,nf)+ssom1ci(2,nf)+ssom2ci(nf)+ssom3ci(nf))/
     - (ssom1e(1,1,nf)+ssom1e(2,1,nf)+ssom2e(1,nf)+ssom3e(1,nf))
      write(77,770)datestr,
     -smetcis(1,nf)/cvr,smetcis(2,nf)/cvr,
     -smetabe(1,1,nf)/cvr,smetabe(2,1,nf)/cvr,
     -sstrcis(1,nf)/cvr,sstrcis(2,nf)/cvr,
     -sstruce(1,1,nf)/cvr,sstruce(2,1,nf)/cvr,
     -ssom1ci(1,nf)/cvr,ssom1ci(2,nf)/cvr,
     -ssom1e(1,1,nf)/cvr,ssom1e(2,1,nf)/cvr,
     -ssom2ci(nf)/cvr, ssom2e(1,nf)/cvr,
     -ssom3ci(nf)/cvr, ssom3e(1,nf)/cvr,
     -scrswdc(1,nf)/cvr,scrswdc(2,nf)/cvr,
     -scrswde(1,1,nf)/cvr,scrswde(2,1,nf)/cvr,
     -strlig(1,nf),strlig(2,nf),
     -tfunct,wfunctsoil,defac(2),tlitbio/cvr,somcn,stemp,effant
      
770   format(a9,',',20(f12.2,','),2(f5.3,','),3(f4.2,','),
     - 3(f10.2,','),f10.2)
   
      return
      end
