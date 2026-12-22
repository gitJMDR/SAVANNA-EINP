      subroutine consrep
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'cvars.inc'
      include 'cndprm.inc'
      include 'consprm.inc'
      include 'names.inc'
      include 'species.inc'
      include 'sysacc.inc'
      include 'plprm.inc'
      include 'plcellx.inc'
      real tingr(nsphx),tkghat(nsptx)
      real tkghag(nsptx),tkghaw(nsptx),tkghad(nsptx),tkghac(nsptx)
      real tgrg(nsptx),tgrd(nsptx),tgrc(nsptx),tgrw(nsptx)
      real dietg(nsptx,nsphx),dietd(nsptx,nsphx),dietc(nsptx,nsphx),
     -dietw(nsptx,nsphx),diett(nsptx,nsphx)
      real herb(nsphx),brws(nsphx)
      real tintakekgha(nsptx,nsphx),twastekgha(nsptx,nsphx)
      character*200 recbuf


c normalize accumulators
      do nscn=1,nspcon
        do k=2,10
           rqtot(k,nscn)=rqtot(k,nscn)/(rqtot(1,nscn)+1.e-6)
        end do
      end do


      write(8,*)'-------------------------------------------------------
     ------------------------'
      write(8,*)
      sha=simkm2*100.
      write(8,430)month,nyear,ndyacc,sha
430   format('Period Ending ',i2,'/',i4,3x,i5,' Days',3x,f10.1,' ha in S
     -imulated Area')
      write(8,*)
      write(8,*)'Species   Number  Body Wt  DM Intake E Intake  Digest
     -ForgME  Offtake'
      write(8,*)'          Animals  kg/an    kg/kg/d  MJ/an/d   MJ/MJ
     -MJ/kg   kg/ha/period'

        do nscn=1,nspcon

c         tintk accumulated grams/animal/d, avin will be kg/animal/d
          avin=tintk(2,nscn)*1.e-3/(tintk(1,nscn)+1.e-6)
c         avpkg is kg/kg/d
          avpkg=avin/cwtkg(nscn)
c         hdenha is animals/ha
          hdenha=hpopt(nscn)/sha
c         avkgha is kg consumed/ha/period = kg/anim/d * anim/ha * d/period
          avkgha=avin*hdenha*float(ndyacc)
c mean digestibility can be computed 2 ways
c kg digested/kg intake = MJ metabolized/animal *  animal/kg intake *  MJ digested/MJ metabolized * kg/18.8 MJ
c         if(avin.gt.0.)then
c           dgst1=rqtot(7,nscn) * (1./avin) * (1./emetab(nscn) * 18.5)
c         end if
c kg digested/kg intake
          if(tintk(2,nscn).gt.0)then
            dgst=tintk(4,nscn)/tintk(2,nscn)
          else
            dgst=0.
          end if


          if(hpopt(nscn).gt.0.and.hpopt(nscn).lt.1.)then
            write(8,341)hbname(nscn),hpopt(nscn),cwtkg(nscn),avpkg,
     -     rqtot(7,nscn),dgst,emetab(nscn),avkgha
          else
            write(8,340)hbname(nscn),hpopt(nscn),cwtkg(nscn),avpkg,
     -     rqtot(7,nscn),dgst,emetab(nscn),avkgha
          end if
340       format(a6,2x,        f8.1,2x, f5.1,5x,  f6.4,4x,    f6.2,3x,
     -    f5.3,3x,  f5.2, 3x,f9.2)
341       format(a6,3x,        f7.2,2x, f5.1,5x,  f6.4,4x,    f6.2,3x,
     -    f5.3,3x,  f5.2, 3x,f9.2)

        end do  

        write(8,*)
        write(8,*)
     -   '____________MJ/animal/d Over Period________________________'
        write(8,*)
     -   'Species   Treqt   Travel  Lactate    Gest.   Growth  Thermrg Intake'
     -   //'    %Rq.Met  kms-Travld  kms to H2O'

        do nscn=1,nspcon

c percent ME energy requirements met = MJ/d intake  /  MJ/d required
          preq=rqtot(7,nscn)/(rqtot(2,nscn)+1.e-6)*100.
c MJ/d required, travel, lactate, intake; % ;  kms traveled, kms to water
          write(8,151)hbname(nscn),(rqtot(k,nscn),k=2,4),
     -    rqtot(8,nscn),rqtot(9,nscn),rqtot(10,nscn),rqtot(7,nscn),
     -    preq,rqtot(5,nscn),rqtot(6,nscn)
151       format(a6,2x,6(f8.3,1x),f6.2,2x,3x,f6.2,3x,f5.2,5x,f5.2)

        end do  

        rqtot=0.
c sum up total g intake over plant types
        tgrg=0.
        tgrd=0.
        tgrw=0.
        tgrc=0.
        tingr=1.e-6
c tinsp_ is g intake over whole system - see consum.for
        do nspt=1,nptyp
          do nscn=1,nspcon
            tgrg(nspt)=tgrg(nspt)+tinspg(nspt,nscn)
            tgrd(nspt)=tgrd(nspt)+tinspd(nspt,nscn)
            tgrw(nspt)=tgrw(nspt)+tinspw(nspt,nscn)
            tgrc(nspt)=tgrc(nspt)+tinspc(nspt,nscn)
            tingr(nscn)=tingr(nscn)+tinspg(nspt,nscn)+tinspd(nspt,nscn)+
     -       tinspw(nspt,nscn)+tinspc(nspt,nscn)
          end do
        end do


        write(8,*)
        write(8,*)'Total intake by plant type/tissue - kg/ha'
     -  //' since last maccumcon|'
     -  //'       since last maccum '
        write(8,*)'Species     Green     Dead     Cagw     Wood        '
     -  //' Intk     |        Intk+Waste   ANPP '

c convert total g intake of whole population to kg/ha = g * 1/m2 * 10
        simm2=simkm2*1.e6
        tkghat=0
        do nspt=1,nptyp
          tkghag(nspt)=tgrg(nspt)/simm2 *10
          tkghad(nspt)=tgrd(nspt)/simm2 *10
          tkghaw(nspt)=tgrw(nspt)/simm2 *10
          tkghac(nspt)=tgrc(nspt)/simm2 *10
          tkgha=tkghag(nspt)+tkghad(nspt)+tkghaw(nspt)+tkghac(nspt)
          tkghat(nspt)=tkghat(nspt)+tkgha
c converting g/m2system to kg/ha  - kg/ha = g/m2 * 10000m2/ha * 1kg/1000g
c note tkghah includes wastage, tkgha does not
c yrspanpp and yrspoffw are g/m2 where plant occurs, not over whole system
c convert to whole system using cellsz (km2) and plcellbin
          sparea=plcellspp(nspt)*cellsz
          sysanp=yrspanpp(nspt)*sparea/simkm2
          sysoff=yrspoffw(nspt)*sparea/simkm2
          tkghap=sysanp*10.
          tkghah=sysoff*10.
          write(8,161)plname(nspt),tkghag(nspt),tkghad(nspt),
     -      tkghac(nspt),tkghaw(nspt),tkgha,tkghah,tkghap
161         format(a7,3x,4(f6.1,3x),5x,f6.1,6x,'|',6x,f6.1,3x,f7.1)

        end do

        write(8,*)
        write(8,*)'Total wastage by herd and plant group kg/ha '
        write(8,1201)(plname(nspt),nspt=1,nptyp)
1201    format(8x,20(a7,1x))
        do nscn=1,nspcon
          do nspt=1,nptyp
            twastekgha(nspt,nscn)=(tinspg(nspt,nscn)+tinspd(nspt,nscn)+
     -      tinspc(nspt,nscn)+tinspw(nspt,nscn))*waste(nspt,nscn)
            twastekgha(nspt,nscn)=twastekgha(nspt,nscn)/simm2 *10.
          end do
c MBC2026 A-5 (notes/139): the wastage record goes through recbuf the same way
c as the intake record below (fallback format 171: f6.1, same column layout;
c status 1 if a field still overflows). A record that fits is written as before.
          write(recbuf,170)hbname(nscn),(twastekgha(nspt,nscn),
     -     nspt=1,nptyp)
          if(index(recbuf,'*').gt.0)then
            write(recbuf,171)hbname(nscn),(twastekgha(nspt,nscn),
     -       nspt=1,nptyp)
            if(index(recbuf,'*').gt.0)then
              write(*,*)'ERROR: a consrpt.out wastage field overflows ',
     -         'f6.1, period ending ',month,nyear
              write(*,*)trim(recbuf)
              stop 1
            end if
          end if
          write(8,'(a)')trim(recbuf)
170       format(a7,1x,20(f6.2,2x))
        end do
        write(8,*)
        write(8,*)'Total intake by herd and plant group kg/ha '
        write(8,1201)(plname(nspt),nspt=1,nptyp)
        do nscn=1,nspcon
          do nspt=1,nptyp
            tintakekgha(nspt,nscn)=tinspg(nspt,nscn)+tinspd(nspt,nscn)+
     -      tinspc(nspt,nscn)+tinspw(nspt,nscn)
            tintakekgha(nspt,nscn)=tintakekgha(nspt,nscn)/simm2 *10.
          end do
c MBC2026 A-5 (notes/139): the record is formatted into recbuf first. An intake
c of 1000 kg/ha or more does not fit f6.2 and prints as asterisks; the record is
c then rewritten with f6.1 fields, which keeps the column layout of this
c space-aligned report, and if a field still overflows the run stops with
c status 1. A record that fits is written as before.
          write(recbuf,170)hbname(nscn),(tintakekgha(nspt,nscn),
     -     nspt=1,nptyp)
          if(index(recbuf,'*').gt.0)then
            write(recbuf,171)hbname(nscn),(tintakekgha(nspt,nscn),
     -       nspt=1,nptyp)
            if(index(recbuf,'*').gt.0)then
              write(*,*)'ERROR: a consrpt.out intake field overflows f6.1,',
     -         ' period ending ',month,nyear
              write(*,*)trim(recbuf)
              stop 1
            end if
          end if
          write(8,'(a)')trim(recbuf)
171       format(a7,1x,20(f6.1,2x))
        end do

        write(8,*)
        write(8,*)'Diet Composition ---'
        do nscn=1,nspcon
          tkg=tingr(nscn)/simm2*10
          write(8,191)nscn,hbname(nscn),tkg
191       format('Consumer Species-',i2,3x,a7,'   Total kg/ha intake-',
     -    f7.2)
          do nspt=1,nptyp
            dietg(nspt,nscn)=tinspg(nspt,nscn)/tingr(nscn)
            dietw(nspt,nscn)=tinspw(nspt,nscn)/tingr(nscn)
            dietd(nspt,nscn)=tinspd(nspt,nscn)/tingr(nscn)
            dietc(nspt,nscn)=tinspc(nspt,nscn)/tingr(nscn)
            diett(nspt,nscn)=dietg(nspt,nscn)+dietw(nspt,nscn)+
     -        dietd(nspt,nscn)+dietc(nspt,nscn)
          end do  
          write(8,1200)(plname(nspt),nspt=1,nptyp)
1200      format(6x,20(a7,1x))
          write(8,130)(dietg(nspt,nscn),nspt=1,nptyp)
          write(8,132)(dietd(nspt,nscn),nspt=1,nptyp)
          write(8,133)(dietc(nspt,nscn),nspt=1,nptyp)
          write(8,131)(dietw(nspt,nscn),nspt=1,nptyp)
          write(8,134)(diett(nspt,nscn),nspt=1,nptyp)
130       format('GrnLf ',20(f6.3,2x))
132       format('Dead  ',20(f6.3,2x))
133       format('CAG   ',20(f6.3,2x))
131       format('Stem  ',20(f6.3,2x))
134       format('Total ',20(f6.3,2x))


        end do


        write(8,*)
        write(8,*)'Diet Digestibility and N Contents-- '
        do nscn=1,nspcon
          tkg=tingr(nscn)/simm2*10
          write(8,391)nscn,hbname(nscn)
391       format('Consumer Species-',i2,3x,a7)
          do nspt=1,nptyp
            if(spcons(nspt,nscn).gt.0.)then
              spconsd(nspt,nscn)=spconsd(nspt,nscn)/spcons(nspt,nscn)
              spconsn(nspt,nscn)=spconsn(nspt,nscn)/spcons(nspt,nscn)
            else
              spconsd(nspt,nscn)=0
              spconsn(nspt,nscn)=0
            end if
          end do  
          write(8,1200)(plname(nspt),nspt=1,nptyp)
          write(8,330)(spconsd(nspt,nscn),nspt=1,nptyp)
          write(8,332)(spconsn(nspt,nscn),nspt=1,nptyp)
330       format('Digst ',20(f6.4,2x))
332       format('N/B   ',20(f6.4,2x))

        end do  

      write(8,*)

c reset long-term intake accumulators
      tintk=0.

c output diet comps for diagn. spp
      herb=0
      brws=0
      do nscn=1,nspcon
        do nspt=1,nptyp
c note use of nsp here assumes functional groups are same for nsp even if nspt changes
          if(nwdysp(nspt).eq.0)then
            herb(nscn)=herb(nscn)+diett(nspt,nscn)
           else
            brws(nscn)=brws(nscn)+diett(nspt,nscn)
          end if
        end do
      end do

      if(month.eq.mondietout(1))then    
        write(68,135)datestr
     -  ,(diett(nspt,nscdia(1)),nspt=1,nptyp),herb(nscdia(1)),
     -  brws(nscdia(1))
     - ,(diett(nspt,nscdia(2)),nspt=1,nptyp),herb(nscdia(2)),
     -  brws(nscdia(2))
     - ,(diett(nspt,nscdia(3)),nspt=1,nptyp),herb(nscdia(3)),
     -  brws(nscdia(3))
     - ,(diett(nspt,nscdia(4)),nspt=1,nptyp),herb(nscdia(4)),
     -  brws(nscdia(4))

      end if
      if(month.eq.mondietout(2))then    
        write(69,135)datestr
     -  ,(diett(nspt,nscdia(1)),nspt=1,nptyp),herb(nscdia(1)),
     -  brws(nscdia(1))
     - ,(diett(nspt,nscdia(2)),nspt=1,nptyp),herb(nscdia(2)),
     -  brws(nscdia(2))
     - ,(diett(nspt,nscdia(3)),nspt=1,nptyp),herb(nscdia(3)),
     -  brws(nscdia(3))
     - ,(diett(nspt,nscdia(4)),nspt=1,nptyp),herb(nscdia(4)),
     -  brws(nscdia(4))

      end if


135   format(a9,',',80(f5.3,','))
 
      return
      end
