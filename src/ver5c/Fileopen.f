
      subroutine fileopen
c open output files and write headers
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'pathname.inc'
      include 'plprm.inc'
      include 'names.inc'
      include 'landhydr.inc'
      include 'anmsk.inc'
      include 'runmult.inc'      
      include 'fireprm.inc'
      include 'pred.inc'

      dimension indxtr(nsptx),indxsh(nsptx),indxhb(nsptx)

      character*3 lab(5)
      character*6 clabel(15),flabel(4)
      character*6 plabel(11),olabel
      character*9 tlabel(2)
      character*250 str1
      character*175 str3
      character*9 slabel(2)
      character*10 dietlab(2)
      character*3 chpop
      character*4 charea
      character*17 datech
c MBC2026 S57: dimensioned 24 (the bio data arrays spplf(24)... in Sysacc.inc)
c so each bio file can label its own 4 species. Absent species (>nptyp) get a
c generic 'SppNN' base. Was nsptx(=15), which forced the header to write only
c species 1..nptyp -- mislabelling the per-file 4-species blocks. See notes/71.
      character*11 plname10(24,11)
      character*5  plbase

 
      integer num(30)
      integer nwsp(nsptx)
      data slabel/'OvSh[Sub]','UnSh[Sub]'/
      data clabel/'Cond-','EnUse-','EnIn- ','ForIn-','Digst-','Forag-',
     -'Esnow','Ebalr','FrespG','FrespC','FrespD','FrespB','SnoDep',
     -'Tmin-','Conges' /
      data flabel/'Total-', 'Hbgrn-','WdCAG-','Wdstm-'/
      data plabel/'Popsz-','Remov-','Birth-','Death-','Nwbnr-',
     -'Jvmlr-','Admlr-','Congest-','Dens-','Sink-','Hold-'/
      data olabel/'HrbSpp'/
      data tlabel/'TrCv[sub]',' Pop[spp]' /
      data lab/'PkB','HDn','HCd','ANP','Con'/
      data chpop/'pop'/,charea/'area'/
      data dietlab/'Herbaceous','Browse'/
      data num/1,2,3,4,5,6,7,8,9,0,1,2,3,4,5,6,7,8,9,0,
     -         1,2,3,4,5,6,7,8,9,0/

      open(2,file=adjustl(outpath//'error.out') )
      write(2,*)
      close(2)

      if(myrsp.ne.' ')then
        if(iprweek.ne.1)then
          datech='Month,Year,'
        else
          datech='Month,Week,Year,'
        end if
      else
        datech='Date,'
      end if


c output for tree-grass workshop
      if(ispatial.eq.0)then
      iwkshop=1
      if(iwkshop.eq.1)then
        open(82,file=adjustl(outpath//'wkshop.out'))
        write(82,*)'time,anpphb,bnpphb,tnpphb,tbiohb,'
     -   //'anpptr,bnpptr,tnpptr,tbiotr,wdbiotr,'
     -   //'basal,trcancvr,'
     -   //'tottrn,totevtr,totppt'
      end if
      end if
c output for selected cells
      if(iruncells.eq.1)then
        if(iwkshop.eq.1)then
          write(*,*)'Cant have wkshop.out and runcells.out in same run'
          stop 1
        end if
        open(82,file=adjustl(outpath//'runcells.txt'))
        write(82,822)(plname(n),n=1,nspmx)
822     format('month,year,narea,vegtyp,trcancvr,shcancvr,wdcvr,shbcvr,'
     - ,50(a10,','))
      end if

c open report output files
      open(11,file=adjustl(outpath//'diagrpt.out'))
      if(ivegacc.eq.2)then
        write(11,*)'nyear,nveg,nsub,nfac,nsp,nspt,tnpp,wuef'
      end if
      open(8,file=adjustl(outpath//'consrpt.out'))
      write(8,*)

c open system level plant biomass output files
      open(12,file=adjustl(outpath//'biom1.out'))
      open(13,file=adjustl(outpath//'biom2.out'))
      open(14,file=adjustl(outpath//'biom3.out'))

c MBC2026 S57: header relabelled to match the data writer (Svland.f:1114):
c yppt + yrfganpp(1:3) + yrfgbnpp(1:3) + yrfgoffw(1:3) + syscon(1:3) = 13 cols.
c The old labels (Acon/Mcon/Tot, 16) were version-drifted -- the data writes an
c offtake group + a consumption group and no totals group.
      str3='Ppt,AnppHrb,AnppShb,AnppWdy,BnppHrb,BnppShb,'
     -//'BnppWdy,OfftkHrb,OfftkShb,OfftkWdy,ConsHrb,ConsShb,ConsWdy'
      write(12,138)datech,str3
138   format(a17,a175)
      str3='Ppt,LeafHrb,LeafShrb,LeafWdy,StemHrb,StemShrb,'
     -//'StemWdy,CagHrb,CagShb,CagWdy,RootHrb,RootShrb,RootWdy,'
     -//'DeadHrb,DeadShb,DeadWdy,StdCrpHrb,Lf&CAGShb,Lf&CAGWdy'
      write(13,138)datech,str3
      write(14,140)datech,(olabel,n,n=1,nspcon)
c MBC2026 S57: 7->20 slots so the nspcon(=10) consumer labels fit one physical
c line (the label list was overflowing the 7-slot repeat onto a 2nd line).
140   format(a17,'BiomHrb,BiomShrb,BiomWdy,BiomTot,',20(a6,i2,','))

      open(51,file=adjustl(outpath//'bio1-4.out'))
      open(52,file=adjustl(outpath//'bio5-8.out'))
      open(53,file=adjustl(outpath//'bio9-12.out'))
      open(54,file=adjustl(outpath//'bio13-16.out'))
      open(55,file=adjustl(outpath//'bio17-20.out'))
      open(56,file=adjustl(outpath//'bio21-24.out'))
      open(72,file=adjustl(outpath//'biocons.out'))
      open(73,file=adjustl(outpath//'nppcons.out'))
      open(76,file=adjustl(outpath//'decomp.out'))
      open(77,file=adjustl(outpath//'diagdec.out'))
      open(85,file=adjustl(outpath//'streamfl.out'))

c just open these once, will not be closed among runs in mainprog
      if((multitype.gt.0.and.numrun.eq.1).or.multitype.eq.0)then
        open(79,file=adjustl(outpath//'multirun1.out'))
        open(80,file=adjustl(outpath//'multirun2.out'))
      end if

c MBC2026 S57: build labels for all 24 data slots. Valid species (<=nptyp) use
c their plname; absent slots (the bio data columns are zeros) get a generic
c 'SppNN' base so each bio file can be fully labelled without an OOB read of
c plname (which is only nsptx=15 long).
      do nspt=1,24
         if(nspt.le.nptyp)then
           plbase=plname(nspt)(1:5)
         else
           write(plbase,'(a3,i2.2)')'Spp',nspt
         end if
         plname10(nspt,1)=plbase//'-leaf'
         plname10(nspt,2)=plbase//'-stem'
         plname10(nspt,3)=plbase//'-dead'
         plname10(nspt,4)=plbase//'-root'
         plname10(nspt,5)=plbase//'-crwn'
         plname10(nspt,6)=plbase//'-crwd'
         plname10(nspt,7)=plbase//'-crrt'
         plname10(nspt,8)=plbase//'-repr'
         plname10(nspt,9)=plbase//'-seed'
         plname10(nspt,10)=plbase//'-frut'
         plname10(nspt,11)=plbase//'-nitr'
      end do

c MBC2026 S57: each bio<N-M>.out (units 51..56) holds species N..M (see the data
c writers Svland.f:1190-1210: nspt=1,4 / 5,8 / ... / 21,24). The header now labels
c THAT file's own 4 species x 11 tissue pools = 44 cols, matching the data. Was
c writing ALL species 1..nptyp to every file (wrong labels) with a buggy //'lf'
c suffix, overflowing the 50-slot format onto extra lines. See notes/71.
      do nunit=51,56
        ns1=4*(nunit-51)+1
        write(nunit,501)datech,
     -    ((plname10(nspt,ntp),ntp=1,11),nspt=ns1,ns1+3)
      end do
c 44 labels fit the original 50-slot a10 format one line (no wrap); a10 prints
c the 10-char 'base-tissue' labels. 501 stays shared with biocons/nppcons.
501   format(a17,50(a10,','))

      write(72,501)datech,(plname(nspt),nspt=1,nptyp),
     - (plname(nspt),nspt=1,nptyp)
      write(73,501)datech,(plname(nspt),nspt=1,nptyp),
     - (plname(nspt),nspt=1,nptyp)

      write(76,*)datech//'metabc1,metabc2,metabn1,metabn2,strucc1,'
     -//'strucc2,strucn1,strucn2,actvc1,actvc2,actvn1,actvn2'
     -//',som2c,som2n,som3c,som3n'
     -//',crswc1,crswc2,crswn1,crswn2,litrbio'
     -//',sysminn,sysplntn,sysorgn,sysnmin,sysdirabs,sysvoln'
     -//',sysfixn,sysdrnn,sysretrn,sysuptkn'
     -//',syscmbsn,syshbtosl'

      write(77,*)datech,'metabc1,metabc2,metabn1,metabn2,strucc1,'
     -//'strucc2,strucn1,strucn2,actvc1,actvc2,actvn1,actvn2'
     -//',som2c,som2n,som3c,som3n'
     -//',crswdc1,crswdc2,crswdn1,crswdn2,strlig1,strlig2,tfunc,wfunc'
     -//',defac,litrbio,somcn,stemp,effant'
      if(istrmflwout.eq.1)then
        write(85,850)datech,(i,i,i=1,nstrmflwout)
850     format(a17,40('Flow',i2,',','AnnFlw',i2,','))
      else
        write(85,851)datech,(i,i=1,nstrmflwout)
851     format(a17,'Month,Week,',20('Flow',i2,','))
      end if
      if((multitype.gt.0.and.numrun.eq.1).or.multitype.eq.0)then
c MBC2026 S57: the data (Svland.f:1517) writes 3 functional-group peak biomasses
c (fgbiopk 1:3), NOT nspmx per-species peaks -- the old 'lab(1)*nspmx' header was
c version-drifted. Now 3 fixed PkB labels + HDn/HCd per herd. notes/71.
        write(79,790)(lab(2),num(nscn),nscn=1,nspcon),
     -  (lab(3),num(nscn),nscn=1,nspcon)
790     format('Run,Year,ppt,hbanpp,shanpp,tranpp,hrbofftk,shofftk,',
     -  'trofftk,PkBHrb,PkBShb,PkBWdy,',40(a3,i1,','))
        write(80,800)(lab(1),num(nsp),nsp=1,nspmx),
     -   (lab(4),num(nsp),nsp=1,nspmx),(lab(5),num(nsp),nsp=1,nspmx),
     -   (lab(2),num(nscn),nscn=1,nspcon)
800     format('Run,Year,ppt,runoff,',60(a3,i1,','))
      end if 

      call valdata(0,0,0,0,0)


c open diagnostic plant output files
c used for single facet/species diagn output - see producer and potnpp
        open(30,file=adjustl(outpath//'diag1.out'))
        open(31,file=adjustl(outpath//'diag2.out'))
        open(32,file=adjustl(outpath//'diag3.out'))
        open(33,file=adjustl(outpath//'diag4.out'))
        open(83,file=adjustl(outpath//'diag5.out'))
        open(84,file=adjustl(outpath//'diag6.out'))
        open(89,file=adjustl(outpath//'diag7.out'))

        open(50,file=adjustl(outpath//'diagn.out'))
        open(78,file=adjustl(outpath//'diagn2.out'))

c MBC2026 S57: relabelled to match the data writer (Diagnout.f:104-120) column
c for column -- 35 cols. The old header (32 labels) was version-drifted and
c mis-ordered from ~position 4 on (the data writes gbiom,wood,dedb,crown,root,
c cagw,woodcrs,rootcrs,... not the old coarsewd/coarsert/seed order). notes/71.
        str1=datech//'ppt,grnbio,wodbio,dedbio,crwnbio,rtbio,'
     -  //'cagw,wodcrs,rtcrs,sdbank,flwrsd,fruit,rsv,'
     -  //'grnlai,stmlai,dedlai,totlai,canlai,sublai,wdlaip,'
     -  //'cnwdlai,wdlais,wdlai,wdlaimx,ptchlai,dinc,'
     -  //'wdcvr,shcvr,tsht,plantn,effgrw,shtroot,'
     -  //'trgrsv1,trgrsv2,trsv'
        write(30,*)str1
        str1(1:250)=' '
c MBC2026 S61 (D-125, notes/77): three of these labels named the wrong variable.
c Diagnout.f:157-164 writes, in these positions, wtrlvltopdiag and wtrlvldiag --
c NOT wtrlvl and plrwc -- and herbmoist, NOT fuelmoist.  The plrwc one was the
c damaging label: it named a water-TABLE level as a plant relative water
c content, and both happen to fall in 0-1 so the data could never reveal it.
c fuelmoist is a genuinely different variable (fuelmoistall.f:249,253 builds it
c and divides by 100, so it is a 0-1 fraction) while herbmoist = 30+.9*rwctot
c spans 30-120.  Field count was and remains 33 = 33; this was mislabelling, not
c misalignment, so no column moved.
        str1=datech//'leafage,pl-n:b,act-n:b,lf-n:b,'
     -  //'ded-n:b,wtrlvltop,wtrlvl,swatr1,swatr2,swatr3,wtblw1,wtblw2,'
     -  //'wtblw3,snodep,snowat,ncrust,pett,frpaw12,'
     -  //'frpaw3,dayln,tday,cldsite,radsite,swrad,'
     -  //'PAR,fm1,fm10,fm100,fm1000,herbmoist'
        write(31,*)str1
        str1(1:250)=' '
        str1=datech//'efpln,eft,efw,efl,cs,csact,psact'
     -  //',wue,cs/ps,pstotdt,rmaintdt,rgrowthdt,'
     -  //'exudedt'
        write(32,*)str1
        str1(1:250)=' '
        str1=datech//'tspanp,tspbnp,tspcon,tlocanp,tlocbnp,'
     -  //'tloccon,totppt,ssn1ppt,ss2ppt,ss3ppt,ss4ppt,patchlai,'
     -  //'shootbio,hdensp1,hdensp2,hdensp3,hdent'
        write(33,*)str1
        str1(1:250)=' '
        str1=datech//'min1,min2,min3,tmtn,tstn,tacn,tsom2n,tsom3n,'
     -  //'tcrsn,tplntn,tdedn,tfacn,tsltopl,tpltode,tpltolt,tdetolt,'
     -  //'tpltohb,thbtosl,tlttosl,tcombus,tpltoex,tnfix,tnvoln,tndrn,'
     -  //'turnvol,trtrnloss,tsltoplsp,twttoplsp'
        write(50,*)str1
        str1(1:200)=' '
        str1=datech//'tfacn1,tfacn2,tfacn3,tsubn'
        write(78,*)str1
        str1(1:250)=' '
        write(83,*)datech//'cdm1,cdm2,cdm3,cdm4,cdm5,cdm6'
     -  //',ht1,ht2,ht3,ht4,ht5,ht6,num1,num2,num3,num4,num5,num6'
     -  //',kg1,kg2,kg3,kg3,kg4,kg5,kg6,cagsz1,cagsz2,cagsz3,cagsz4'
     -  //',cagsz5,cagsz6,avgdiam,avght,prtall'
        str1=datech//'dincr1,dincr2,dincr3,dincr4,dincr5,dincr6,'
     -  //'sdiam1,sdiam2,sdiam3,sdiam4,sdiam5,sdiam6'
        write(89,*)str1
        str1(1:250)=' '
        write(84,840)datech,('plbin',n,'-sht',n=1,nspmx),
     -   ('plbin',n,'-rts',n=1,nspmx)
840     format(a17,50(a5,i2,a4,','))
        
c precip and snow
      open(19,file=adjustl(outpath//'pptsnfire.out'))
c MBC2026 S57: inserted 'Ypet' -- the data (Svland.f:1146) writes yppt,sysppt,
c ypet,syspet,... but the header omitted the ypet label, shifting every fire
c column one to the left.
      write(19,*)Datech//'Yppt,SysPpt,Ypet,SysPet,Ppt3m,Ppt12m,Snodep,'
     - //'SnoWat,Avgcrst,BurnArea,Firenum,FireSize'
c Woody cover file
      open(15,file=adjustl(outpath//'wdycvr.out'))
      nwdy=0
      do nspt=1,nptyp
        if(nwdysp(nspt).gt.0)then
          nwdy=nwdy+1
          nwsp(nwdy)=nspt
        end if
      end do
      write(15,2000)datech,(tlabel(1),nsub,nsub=1,nsubar),
     -(slabel(1),nsub,nsub=1,nsubar),(slabel(2),nsub,nsub=1,nsubar),
     -('CovWdySp',nwsp(n),n=1,nwdy)
2000  format(a17,'TreeCvr,ShrbCvr,UShbCvr,TreeCan,ShrbCan,UShbCan,',
     -'TreeRtCvr,ShrbRtCvr,UShrubRtCvr,TotCvr,OshCvr,',20(a9,i2,','))


c woody pop output file
      open(16,file=adjustl(outpath//'woodypop.out'))
    
      write(16,2003)datech,(plname(nwsp(n))(1:5),n=1,nwdy)
2003  format(a17,'Shrubs,Trees,',25(a5,','))


c array of herb, tree and shrub indices
      nherb=0
      nshrb=0
      ntree=0
      do nspt=1,nptyp
        if(nwdysp(nspt).eq.0)then
          nherb=nherb+1
          indxhb(nherb)=nspt
        elseif(nwdysp(nspt).eq.1)then
          nshrb=nshrb+1
          indxsh(nshrb)=nspt
        elseif(nwdysp(nspt).eq.2)then
          ntree=ntree+1
          indxtr(ntree)=nspt
        end if
      end do



c plant size class distrib files
      open(17,file=adjustl(outpath//'shrubsiz.out'))
      write(17,2002)datech,((plname(indxsh(nsh))(1:4),n,n=1,6),
     -nsh=1,nshrb)
     -,((plname(indxsh(nsh))(1:4),n,n=1,6),nsh=1,nshrb)
      open(18,file=adjustl(outpath//'treesiz.out'))
      write(18,2002)datech,
     -((plname(indxtr(ntr))(1:4),n,n=1,6),ntr=1,ntree)
     -,((plname(indxtr(ntr))(1:4),n,n=1,6),ntr=1,ntree)
c MBC2026 S57: 40->120 slots (matches the data format 102 in Trsysout.f) so the
c 12*nshrb / 12*ntree size-class labels fit one line instead of wrapping.
2002  format(a17,120(a4,i1,','))


c consumer impacts on trees
      open(97,file=adjustl(outpath//'prtreekill.out'))
      write(97,*)'Proportions killed by age/size class'
      write(97,*)'mon yr  spp  label        n1       n2      n3'
     -//'      n4      n5      n6 '  

      open(98,file=adjustl(outpath//'treekilltot.out'))
      write(98,*)'Plants killed by age/size class'
      write(98,*)'mon yr  spp  label        n1          n2         n3'
     -//'         n4         n5         n6        total'  


c      open(98,file=adjustl(outpath//'treekill.out'))
c      write(98,*)'inactive code for now in svland.f'
c      write(98,*)
c      write(98,*)'Total trees killed'
c      write(98,*)'          total killed      killed per eleph'
c     -//'   by species'
c      write(98,*)'mo year   immat   mature    immat   mature'
c     -//'     sp4      sp5      sp6      sp7      sp8       sp9'
c     -//'       sp10'    

c      open(99,file=adjustl(outpath//'prtreesppkill.out'))
c      write(99,*)'inactive code for now in svland.f'
c      write(99,*)

c      write(99,*)'Percentages killed total and by species'
c      write(99,*)'           mature                       '
c     -//'                             immature'
c      write(99,*)'mo  year   total  sp4    sp5    sp6    sp7'
c     -//'    sp8    sp9    sp10     total  sp4    sp5    sp6'
c     -//'    sp7    sp8    sp9   sp10 '

c diversity
      open(100,file=adjustl(outpath//'diversity.out'))


c consumer condition output files
      open(10,file=adjustl(outpath//'enbudgt.out'))
c D-1 (print only): weekly energy budget by herd, one row per weekly step
c and herd, written in Svland.f after condindx (ENBWK.INC)
      open(151,file=adjustl(outpath//'enbudwk.out'))
      write(151,'(a)')'year,month,week,herd,wsum,fme,rqenm_first,effc,'
     - //'effi,etrvf,etrvh,etrvv,elac,gescos,grwcos,thermcos,rqenm,'
     - //'delwt_preclamp,delwt,dmi_kg_d,digest,rnemem,temper,effsat,'
     - //'cwtkg_start,cwtkg_plusdel,cwtkg_clamped,cwtkg_final,delwtdt,'
     - //'bwtexp,bwmn,bwmx,bwst,cond,hpopt'
c D-4 (print only): weekly intake by snow depth of the facet eaten in, one
c row per weekly step and herd, written in Svland.f after the enbudwk.out
c rows (SNWIK.INC). hb_ herbaceous, br_ browse. _g columns: grams dry
c matter per weekly step, herd total. depth_cm, effs, bury: intake-weighted
c means. pf_ columns: foraging presence popfac (animal-equivalents x share
c of foraging effort, summed over cells and plants), a weight, not intake.
      open(152,file=adjustl(outpath//'snowintk.out'))
      write(152,'(a)')'year,month,week,herd,'
     - //'hb_intake_g,hb_g_d0,hb_g_d0_15,hb_g_d15_30,hb_g_d30_50,'
     - //'hb_g_d50_65,hb_g_d65_75,hb_g_d75_85,hb_g_d85_100,hb_g_dgt100,'
     - //'hb_depth_cm,hb_effs,hb_bury,hb_snowlim_g,'
     - //'hb_pf_d0,hb_pf_d0_15,hb_pf_d15_30,hb_pf_d30_50,hb_pf_d50_65,'
     - //'hb_pf_d65_75,hb_pf_d75_85,hb_pf_d85_100,hb_pf_dgt100,'
     - //'hb_pf_total,'
     - //'br_intake_g,br_g_d0,br_g_d0_15,br_g_d15_30,br_g_d30_50,'
     - //'br_g_d50_65,br_g_d65_75,br_g_d75_85,br_g_d85_100,br_g_dgt100,'
     - //'br_depth_cm,br_effs,br_bury,br_snowlim_g,'
     - //'br_pf_d0,br_pf_d0_15,br_pf_d15_30,br_pf_d30_50,br_pf_d50_65,'
     - //'br_pf_d65_75,br_pf_d75_85,br_pf_d85_100,br_pf_dgt100,'
     - //'br_pf_total,total_intake_g'
c D-8 (print only): the shared-stock overdraw, one row per weekly step and
c plant type, written in Svland.f after the cell loop (OVDRW.INC). Grams
c over the park (g/m2 of subarea x cellsz*subcvr*1e6). Pools g green, d
c dead, w wood, c current annual growth. rem booked removal; exc negative
c part of the pool after its herbivory debit; flr negative part before the
c floor; flrh flr where that pool's removal > 0; pre removal beyond the pool
c before the debit; wst wastage; n* facet counts; n_fac facets counted.
c Woody types: flr_w is the shortfall the floor makes back (H-9 E2); w and c overlap
c (herbrc is in both); see OVDRW.INC.
      open(153,file=adjustl(outpath//'overdraw.out'))
      write(153,'(a)')'year,month,week,ptype,n_fac,'
     - //'rem_g,exc_g,flr_g,flrh_g,pre_g,wst_g,nrem_g,nexc_g,nflr_g,npre_g,'
     - //'rem_d,exc_d,flr_d,flrh_d,pre_d,wst_d,nrem_d,nexc_d,nflr_d,npre_d,'
     - //'rem_w,exc_w,flr_w,flrh_w,pre_w,wst_w,nrem_w,nexc_w,nflr_w,npre_w,'
     - //'rem_c,exc_c,flr_c,flrh_c,pre_c,wst_c,nrem_c,nexc_c,nflr_c,npre_c'
      open(22,file=adjustl(outpath//'intake.out'))
      open(36,file=adjustl(outpath//'consfrc.out'))
      write(10,1001)datech,(clabel(1),n,clabel(15),n,clabel(8),n,
     - clabel(2),n,clabel(3),n,n=1,nspcon)
1001  format(a17,50(a6,i1,','))
      write(22,1006)datech,(clabel(4),n,clabel(5),n,clabel(6),n,
     - clabel(7),n,clabel(9),n,clabel(10),n,clabel(11),n,clabel(12),
     - n,n=1,nspcon)
1006  format(a17,120(a6,i1,','))
      open(81,file=adjustl(outpath//'forage.out'))
      write(81,1006)datech,(flabel(1),n,flabel(2),n,flabel(3),n,
     - flabel(4),n, n=1,nspcon)

c consumer population output files
      open(21,file=adjustl(outpath//'pop.out'))
      write(21,502)datech,(plabel(1),n,n=1,nspcon),
     -(plabel(2),n,n=1,nspcon),
     -(plabel(9),n,n=1,nspcon),(plabel(10),n,n=1,nspcon),
     -(plabel(11),n,n=1,nspcon)
     
502   format(a17,60(a6,i2,','))

      open(36,file=adjustl(outpath//'ratios.out'))
      write(36,502)datech,(plabel(5),n,plabel(6),n,
     -plabel(7),n,n=1,nspcon)

      open(23,file=adjustl(outpath//'diagpop.out'))
c MBC2026 S57: header tail relabelled to match the data (popout.f:57): after
c conges the data writes calf:cow (ans1/ans4), snowanimal, crustanimal,
c tminanimal, tmaxanimal -- the old tail (snowdep,tmin) was missing calfcow,
c crust and tmax, so those columns were mislabelled/unlabelled.
      write(23,*)datech//'age1,age2,age3,age4,age5,hpopt,hpoptoff'
     -//',births,age1dth,age2dth,age3dth,age4dth,age5dth,totdth'
     -//',cullt,cond,conges,calfcow,snowdep,crust,tmin,tmax'

      open(68,file=adjustl(outpath//'diet1.out'))
      write(68,680)datech,(plname(nspt),nspt=1,nptyp),dietlab(1),
     - dietlab(2),(plname(nspt),nspt=1,nptyp),dietlab(1),dietlab(2),
     - (plname(nspt),nspt=1,nptyp),dietlab(1),dietlab(2),
     - (plname(nspt),nspt=1,nptyp),dietlab(1),dietlab(2)
      open(69,file=adjustl(outpath//'diet2.out'))
      write(69,680)datech,(plname(nspt),nspt=1,nptyp),dietlab(1),
     - dietlab(2),(plname(nspt),nspt=1,nptyp),dietlab(1),dietlab(2),
     - (plname(nspt),nspt=1,nptyp),dietlab(1),dietlab(2),
     - (plname(nspt),nspt=1,nptyp),dietlab(1),dietlab(2)
680   format(a17,100(a10,','))



c predator output files
        open(90,file=adjustl(outpath//'diagpred.out'))
c MBC2026 S57: rebuilt to match the data row (predator.F fmt 100) exactly.
c Was three bugs at once: (1) datech prefix (as predator.out above); (2) the
c label list (55 items) overflowed the 30-slot format, spilling onto a 2nd
c physical line; (3) it omitted the tmasskillprey block the data writes. Now
c fixed 'Month,Year' prefix + all 6 per-prey blocks + a 65-slot format = one
c line, 74 cols aligned with the data. See notes/71.
        write(90,350)('preyd',n,n=1,nspcon),
     -   ('prkil',n,n=1,nspcon),
     -   ('tkill',n,n=1,nspcon),('tmass',n,n=1,nspcon),
     -   ('taddm',n,n=1,nspcon),('hunta',n,n=1,nspcon),
     -   'pryng',nscdia(1),'prfem',nscdia(1),'prmal',nscdia(1),'poldf',
     -    nscdia(1),'poldm',nscdia(1)
350     format('Month,Year,density,number,r,lambda,K,preybioden,',
     -  'conskg,',65(a5,i1,','))
        open(35,file=adjustl(outpath//'predator.out'))
c MBC2026 S57: predator.out data (predator.F fmt 101) writes month,nyear only
c -- a fixed 2-col monthly prefix -- but the header used the iprweek-adaptive
c datech, which is 'Month,Week,Year' when iprweek=1 (the shipped default),
c shifting every prey label +1 vs the data. Header now uses a fixed 'Month,Year,'
c to match the always-monthly data. Data bytes unchanged. See notes/71.
        write(35,351)
     -  (('Pred',n,m,m=1,ngroups(nspprd)),n=1,nspprd),
     -  (('PreyB',n,m,m=1,ngroups(nspprd)),n=1,nspprd),
     -  (('Conskg',n,m,m=1,ngroups(nspprd)),n=1,nspprd),
     -  (('Kill',n,m,m=1,nspcon),n=1,nspprd)
351     format('Month,Year,',30(a7,i1,'-',i1,',') )


c output for a single cell
      if(nrpop.gt.0)then
        open(71,file=adjustl(outpath//'popcell.out'))
      end if



c image files
      lenrc=(nlcol-nfcol+1)*2
      open(61,file=adjustl(outpath//'image1.img'),access='direct',
     -status='replace',err=35,recl=lenrc)
      open(62,file=adjustl(outpath//'image2.img'),access='direct',
     -status='replace',recl=lenrc)
      open(63,file=adjustl(outpath//'image3.img'),access='direct',
     -status='replace',recl=lenrc)
      if(idistrd.eq.1)then
        open(64,file=adjustl(outpath//'image3in.img'),access='direct',
     -  recl=lenrc)
      end if
      open(65,file=adjustl(outpath//'image4.img'),access='direct',
     -status='replace',recl=lenrc)
      open(94,file=adjustl(outpath//'image5.img'),access='direct',
     -status='replace',recl=2)
c F3 inc-2d: per-cell fireline-intensity map -- only when fire maps are on AND the
c fire-behaviour model is active (so an off-state run never even creates the file)
      if(imgfire.eq.1.and.ifiremod.eq.4)then
        open(96,file=adjustl(outpath//'image6.img'),access='direct',
     -  status='replace',recl=lenrc)
      end if



      go to 36
35    write(*,*)
      write(*,*)'Error opening image file - check if SMS is using it'
      stop 1
36    continue

      open(70,file=adjustl(outpath//'conhisto.out'))

      open(88,file=adjustl(outpath//'anmask.out'))
      if(ioutanmask.eq.2)then
        if(idtanmask.eq.1)then
          write(88,880)(chpop,nmskpop(ncat),charea,nmskarea(ncat),
     -    ncat=1, nanmskcats)
880       format('Month,Year,',200(a4,i1,a4,i1,','))
        elseif(idtanmask.eq.2)then
          write(88,881)(chpop,nmskpop(ncat),charea,nmskarea(ncat),
     -    ncat=1, nanmskcats)
881       format('Month,Week,Year',200(a4,i1,a4,i1,','))
        end if
      end if


c diag fire 
      if(ifiremod.gt.0)open(66,file=adjustl(outpath//'diagfire.out'))

c annual NPP and precip by grid cell
      open(93,file=adjustl(outpath//'nppcell.out'))




      return
      end
