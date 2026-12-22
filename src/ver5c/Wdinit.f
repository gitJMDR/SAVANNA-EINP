      subroutine wdinit
c initialize woody populations based on woody canopy cover and
c size class distribution
c the population consists of 2 young and 1 mature class,
c seedlings (<1m) are treated as a herbage species in the nonwooded facet


      include 'arraysiz.inc'
      include 'state.inc'
      include 'runcon.inc'
      include 'wdprm.inc'
      include 'plprm.inc'
      include 'statew.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'species.inc'
      include 'sppmix.inc'
      include 'filenam.inc'
      include 'grdvar6.inc'
      include 'names.inc'
      include 'pathname.inc'
      real bleaf(npsizx),frsize(npsizx),fbsize(npsizx)
      real breprod(npsizx),rplfratio(npsizx)
      character*4 endmark
      integer iflgn(6)


c tree/shrub parameters
      open(9,file=adjustl(outpath//'wdybio.out'))
      write(9,*)'AREAS AND BIOMASS DENSITIES FOR WOODY PLANTS '
      write(9,*)
      write(9,*)'Note - root area will be set to crown area if root '//
     -' diam<crwn diam'

      do 1 nspt=1,nptyp
        if(nwdysp(nspt).gt.0)then
          write(9,*)
          write(9,45)nspt,plname(nspt)
45        format('Species - ',i2,2x,a10)
          if(iomsg.eq.1)write(*,*)'Opening plant pop parm file for ',
     -    'species ',nspt
          open(2,file=adjustl(parmpath//trpopfile(nspt)))
c species type index
c must = an index specified in a biomass model parameter file
          if(nwdysp(nspt).eq.0)then
            write(*,*)'A woody species indexed as ',nspt
            write(*,*)'on pop-- parameter file ',trpopfile(nspt)
            write(*,*)'was identified as herbaceous on a pl-- file'
            stop 1
          end if


          read(2,*)ievrgrn(nspt)
c population process parameters
          read(2,*)(germrt(n,nspt),n=1,6)
          read(2,*)(sckrt(n,nspt),n=1,6)
          read(2,*)(cutsckrt(n,nspt),n=1,6)
          read(2,*)((ewdcvrsck(i,j,nspt),i=1,2),j=1,2)
          read(2,*)((etgrmt(i,j,nspt),i=1,2),j=1,2)
          read(2,*)((ewgrmt(i,j,nspt),i=1,2),j=1,2)
          read(2,*)((ewdlaigrm(i,j,nspt),i=1,2),j=1,2)
          read(2,*)((ewdcvrgrm(i,j,nspt),i=1,2),j=1,3)
          read(2,*)((ehrbet(i,j,nspt),i=1,2),j=1,2)
          read(2,*)(drintr(n,nspt),n=1,6)
          read(2,*)dincrmn(nspt)
          read(2,*)drslowgr(nspt)
          read(2,*)((drwatw(i,j,nspt),i=1,2),j=1,2)
          read(2,*)((drtmpsd(i,j,nspt),i=1,2),j=1,2)
          read(2,*)iplkillwd(nspt)
          read(2,*)((plkillhb(i,j,nspt),i=1,2),j=1,2)
          read(2,*)((seedlingkill(i,j,nspt),i=1,2),j=1,2)
          read(2,*)((brkillhb(i,j,nspt),i=1,2),j=1,2)
c morphological parameters
          read(2,*)(cantop(n,nspt),n=1,6)
          read(2,*)(canbot(n,nspt),n=1,6)
          read(2,*)(cdiam(n,nspt),n=1,6)
          read(2,*)(rtbiodens(n,nspt),n=1,6)
          read(2,*)(rdiam(n,nspt),n=1,6)
          read(2,*)(rtcrrat(n,nspt),n=1,6)
          read(2,*)(sdiam(n,nspt),n=1,6)
          read(2,*)(dincrmx(n,nspt),n=1,6)
          read(2,*)(sbsize(n,nspt),n=1,6)
          read(2,*)(rbsize(n,nspt),n=1,6)
          read(2,*)sbsizesdlg(nspt),rbsizesdlg(nspt)
          read(2,*)sbsizersprt(nspt),rbsizersprt(nspt)
          read(2,*)(bleaf(n),n=1,6)
          read(2,*)(fbsize(n),n=1,6)
          read(2,*)(frsize(n),n=1,6)
          read(2,*)(brnchlai(n,nspt),n=1,6)
          read(2,*)(spbrwt(n,nspt),n=1,6)

          read(2,*)(rplfratio(n),n=1,6)
          do n=1,6
            breprod(n)=rplfratio(n)*bleaf(n)
          end do
c MBC2026 D-90 (notes/54 F6): was prseed(n),prfruit(n),prflower(n). `n` is the
c leftover counter from the do n=1,6 loop above (=7), so every woody type's
c prseed/prflower/prfruit stayed 0 and slot 7 (dogwood) was clobbered. Also the
c file layout (popaspen.prm:38 //prseed,prflower,prfruit; matches plinit.f:112)
c is seed,flower,fruit -- the old read transposed flower and fruit.
          read(2,*)prseed(nspt),prflower(nspt),prfruit(nspt)


          read(2,*)canoverlap(nspt)
          read(2,*)contagn(nspt)
          read(2,*)prsapwd(nspt)
          read(2,*)nform(nspt)
          read(2,*)ageint
          nageint(nspt)=nint(ageint)
          read(2,*)iwdagesiz(nspt)
          read(2,*)icntnage1(nspt)

          nageyr(nspt)=0
          read(2,221)endmark
221       format(a4)
          if(endmark.ne.'-999')then
c MBC2026 A-16 (notes/158, S88-5): a real stop (was a message and "Press
c Enter", then the run went on with the file possibly misread)
            write(*,'(a,i0,4a)')' ERROR: woody species ',nspt,' (',
     -       trim(plname(nspt)),'): ',trim(adjustl(trpopfile(nspt)))
            write(*,*)' does not end where expected: the line after',
     -       ' the last parameter must hold -999 in columns 1-4.'
            stop 1
          end if

 
c
c convert everything to grams
          do n=1,6
            sbsize(n,nspt)=sbsize(n,nspt)*1000.
            rbsize(n,nspt)=rbsize(n,nspt)*1000.
            bleaf(n)=bleaf(n)*1000.
            fbsize(n)=fbsize(n)*1000.
            frsize(n)=frsize(n)*1000.
            breprod(n)=breprod(n)*1000.

c calculate wood mass per mm stem diam, 
c or wood per m crown diameter (if sdiam initialized<0)
            if(sdiam(n,nspt).gt.0.)then
              wdpmm(n,nspt)=sbsize(n,nspt)/sdiam(n,nspt)
            else
              wdpmm(n,nspt)=sbsize(n,nspt)/cdiam(n,nspt)
            end if
          end do

         sbsizesdlg(nspt)=sbsizesdlg(nspt)*1000.
         rbsizesdlg(nspt)=rbsizesdlg(nspt)*1000.
         sbsizersprt(nspt)=sbsizersprt(nspt)*1000.
         rbsizersprt(nspt)=rbsizersprt(nspt)*1000.

c set the min size as a fraction of sizeclass 1 size (hardcoded for now)
c no plant to be < 1 gram
          sizemn(nspt)=.05*sbsize(1,nspt)
          sizemn(nspt)=amax1(1.,sizemn(nspt))



c do some parameter checking
          do n=1,6
            if(n.gt.1)then
              if((cantop(n,nspt).lt.cantop(n-1,nspt)).or.
     -          (cdiam(n,nspt).lt.cdiam(n-1,nspt)).or.
     -          (sbsize(n,nspt).lt.sbsize(n-1,nspt)).or.
     -          (rbsize(n,nspt).lt.rbsize(n-1,nspt)))then
                write(*,*)'Check morphometric parameters for woody'
                write(*,*)'species ',nspt, 'size class ',n
                write(*,*)'A big tree has <= mass than a smaller tree '
                write(*,*)' or is shorter than a smaller tree '
                write(*,*)'cantop',(cantop(m,nspt),m=1,6)
                write(*,*)'cdiam',(cdiam(m,nspt),m=1,6)
                write(*,*)'sbsize',(sbsize(m,nspt),m=1,6)
                write(*,*)'rbsize',(rbsize(m,nspt),m=1,6)
                stop 1
              end if
            end if
          end do

c ratio of leaf/wood and wood/(wood+stem), fine root/root, fine branch/wood
c the fr- is a misnomer - need to correct sometime, this is a ratio not a proportion
c the pf- are proportions
          iflg1=0
          write(9,*)
          write(9,*)'  Class    fbsize      cagw      sbsize'
          do n=1,6
            ratiolfstm(n,nspt)=bleaf(n)/sbsize(n,nspt)
            ratiorpstm(n,nspt)=breprod(n)/sbsize(n,nspt)
            pfbrbra(n,nspt)=fbsize(n)/sbsize(n,nspt)
            pfrtrta(n,nspt)=frsize(n)/rbsize(n,nspt) 
            if(pfbrbra(n,nspt).gt.1.or.pfrtrta(n,nspt).gt.1.)then
              write(*,*)'Error - fine branch or fine root prop. > 1'
              write(*,*)'woody species-',nspt,' size-',n
              write(*,*)'pfbrbra ',pfbrbra(n,nspt),'pfrtrta ',
     -         pfrtrta(n,nspt)
              write(*,*)'fbsize ',fbsize(n),'sbsize ',sbsize(n,nspt)
              write(*,*)'frsize ',frsize(n),'rbsize ',rbsize(n,nspt)
              write(*,*)'(fbsize cannot exceed sbsize and frsize cannot'
     -          //' exceed rbsize)'
              stop 1
            end if
            if(icagcalc(nspt).eq.1)then
              write(*,*)'icagcalc=1 not supported, plant spp ',nspt
              stop 1
            elseif(icagcalc(nspt).eq.2)then
              prcagw=ratiolfstm(n,nspt)*prlfgcag(nspt)/rlfstcag(nspt)
            end if
            cagwx=prcagw*sbsize(n,nspt)
            if(fbsize(n).lt.cagwx)then
              write(9,*)'Plant species ',nspt,'size/age class ',n
              write(9,*)'Fine branch is < CAG stem '
              write(9,*)'Fixing  '

              fbsize(n)=prcagw*sbsize(n,nspt)
              pfbrbra(n,nspt)=fbsize(n)/sbsize(n,nspt)
            end if
            if(pfbrbra(n,nspt).lt.2.*prcagw)iflg1=1
            write(9,46)n,fbsize(n)/1000.,cagwx/1000.,sbsize(n,nspt)/1000.
46          format(2x,i2,5x,3(f8.3,5x))
          end do
          if(iflg1.eq.1)then
            write(9,*)
            write(9,*)'  Advisory - '//
     -       'fbsize should probably at be at least 2x cagw'
          end if
c
c crown and root zone areas per tree and in a stand - m2
          iflg0=0
          iflgn=0
          write(9,*)
          do n=1,6

c rtbiodens is g fine roots per m2 root zone, rdiam is root zone diam per plant
c rbsize is g total roots per plant

c only one option allowed
c  if both rtbiodens and rdiam given, this is not allowed
            iopt=0
            if(rdiam(n,nspt).gt.0)iopt=iopt+1
            if(rtbiodens(n,nspt).gt.0)iopt=iopt+1
            if(rtcrrat(n,nspt).gt.0.)iopt=iopt+1
          
            if(iopt.gt.1)then
              write(*,*)'Error- only one of rdiam, rtbiodens, rtcrrat'
              write(*,*)'  can be specified - woody species ',n
              stop 1
            end if

c   if rtbiodens given, calculate root zone area from specified root biomass density
            if(rtbiodens(n,nspt).gt.0.)then
              rzarea(n,nspt)=frsize(n)/rtbiodens(n,nspt)

c   if rdiam is given, calculate root zone area from it,
c   and root density from roots/tree and the root zone area per tree
            elseif(rdiam(n,nspt).gt.0.)then
              rzarea(n,nspt)=3.1416*(rdiam(n,nspt)/2.)**2
              rtbiodens(n,nspt)=frsize(n)/rzarea(n,nspt)

c   if rtcrrat is given, calculate rdiam from cdiam, and then rzarea and rtbiodens
            elseif(rtcrrat(n,nspt).gt.0.)then
              rdiam(n,nspt)=cdiam(n,nspt)*rtcrrat(n,nspt)
              rzarea(n,nspt)=3.1416*(rdiam(n,nspt)/2.)**2
              rtbiodens(n,nspt)=frsize(n)/rzarea(n,nspt)

            end if

c crown canopy area

            wcarea(n,nspt)=3.1416*(cdiam(n,nspt)/2.)**2

c do not allow root zone area < projected (visible) canopy area - unrealistic for calculating ET
c LAI is based on root zone area, transp depends on LAI, light energy must be
c limited to that coming into the root zone area
c two ways to fix - set root area = crown area, or set crown area = root area
c best to do former, if do latter, get wrong results in initializing numbers from canopy cover
c and facet leaf area indices will be artificially high for computing light interception
            viscan=wcarea(n,nspt)/(1.+canoverlap(nspt))
            if(rzarea(n,nspt).lt..999*viscan)then
              iflgn(n)=1
              iflg0=1
              rzarea(n,nspt)=viscan
              rtbiodens(n,nspt)=frsize(n)/rzarea(n,nspt)
            end if

            wdens=sbsize(n,nspt)/rzarea(n,nspt)
            iflg2=0
            if(wdens.gt.1000.and.n.eq.1)then
              iflg2=1
              write(9,*)'   Advisory - g/m2 wood class 1 is very high '
            end if

c root zone "diameter" - area may not be a disc, but spokes or tendrils
c actually, defines a volume of soil
            rdiam(n,nspt)=2.*sqrt(rzarea(n,nspt)/3.14156)

          end do

          if(iflg0.eq.1)then          
            write(9,*)'  Advisory - root area was set to '//
     -       '= projected crown area for the following flagged '//
     -       'age/size classes'
            write(9,*)'  because it was parameterized < crown area '
            write(9,*)iflgn
          end if

          if(iflg0.eq.1.or.iflg1.eq.1.or.iflg2.eq.1)then
           write(*,*)'**************************************'
           write(*,*)'Advisory given about woody biomass parameters '
     -       //'in wdybio.out '
           write(*,*)'**************************************'
          end if

c write summary results
          write(9,*)
          write(9,*)'  Size, m2rootz/pl  m2canopy/pl m2visible/pl '
     -    //' rdiam-m    cdiam-m     kg-root/pl '
     -    //' dens #/ha    m2crwn/m2rootz   rtbiodens g/m2  gleaf/m2'
     -    //' g wood/m2 '
          do n=1,6
            den=1/rzarea(n,nspt)*10000
            visarea=wcarea(n,nspt)/(1.+canoverlap(nspt))
            cv=visarea/rzarea(n,nspt)
            write(9,100)n,rzarea(n,nspt),wcarea(n,nspt),visarea,
     -      rdiam(n,nspt),cdiam(n,nspt), rbsize(n,nspt)/1000,den,cv,
     -      rtbiodens(n,nspt),bleaf(n)/rzarea(n,nspt),
     -      sbsize(n,nspt)/rzarea(n,nspt)
100         format(2x,i4,1x,6(f8.3,4x),f8.0,4x,f8.3,3(9x,f7.0),9x)
          end do



c calc. specific weight of branch = g branch/m2 brncharea
c = gbranch/m2crown * m2crown/m2 brncharea
c if brnchlai was read in, otherwise assume spbrwt was read in
          if(spbrwt(1,nspt).lt.0.)then
            do n=1,6
              spbrwt(n,nspt)=(sbsize(n,nspt)/wcarea(n,nspt)) / 
     -         brnchlai(n,nspt)  
            end do
          end if

c calculate projected area of crown use mid-size tree for side and top views
          n=3
          if(nform(nspt).eq.1)then
            wcsidearea(nspt)=
     -       cdiam(n,nspt)*(cantop(n,nspt)-canbot(n,nspt))
          elseif(nform(nspt).eq.2)then
            wcsidearea(nspt)=
     -       .5*cdiam(n,nspt)*(cantop(n,nspt)-canbot(n,nspt))
          end if
c ratio of projected area to leaf area, from top and side
          apatop(nspt)=wcarea(n,nspt)/(bleaf(n)/splwt(nspt))
          apaside(nspt)=wcsidearea(nspt)/(bleaf(n)/splwt(nspt))

c
          close(2)
c
        end if
c
1     continue
      close(9)

c init tree cover, and numbers 
      call trninit

      return
      end
    
