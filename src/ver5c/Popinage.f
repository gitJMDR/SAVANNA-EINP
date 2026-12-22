      subroutine popinage
c initialize detailed animal population model

      include 'arraysiz.inc'
      include 'cvars.inc'
      include 'stateh.inc'
      include 'popagev.inc'
      include 'cndprm.inc'
      include 'runcon.inc'
      include 'pathname.inc'
      include 'filenam.inc'
      real survman(nagex),survfan(nagex),survmmo(nagex),survfmo(nagex)
      real agesex(nagex,2,nsphx)
      character*20 anparmfile(nsphx),aninitfile(nsphx)

     

      ipopsim=0
      do n=1,nspcon
        if(ipopfix(n).eq.0)ipopsim=1
      end do

c read this even if not simulating any populations, to calculate congest for output 
      if(ipopsim.eq.0)then
        if(iomsg.eq.1)write(*,*)'Opening anfiles.prm'
        open(2,file=adjustl(parmpath//'anfiles.prm'))
        read(2,*)nhrd
        do nscn=1,nhrd
          read(2,*)anparmfile(nscn)
          read(2,*)
        end do
        close(2)
        
        do nscn=1,nspcon
          if(iomsg.eq.1)write(*,*)'Opening anim pop model parm file',
     -   ' for spp ',nscn
          open(2,file=adjustl(parmpath//anparmfile(nscn)))
          read(2,*)(monbirth(i,nscn),i=1,2)
          read(2,*)(mongest(m,nscn),m=1,12)
          read(2,*)congestin
          do m=1,12
            congest(m,nscn)=congestin
          end do
          congestav(nscn)=congestin
          close(2)
        end do

        return

      end if


      if(iomsg.eq.1)write(*,*)'Opening anfiles.prm'
      open(2,file=adjustl(parmpath//'anfiles.prm'))
      read(2,*)nhrd
      if(nhrd.ne.nspcon)then
        write(*,*)'Number herds/popul on anfiles ne nspcon on simcon '
        write(*,*)' if a poponly run, nspcon is on poponly.prm '
        stop 1
      end if
c read filenames and
c read props of mature males and females in total popul to include in this subpop (for maternal/nonmaternal subpops)
      do nscn=1,nhrd
        read(2,*)anparmfile(nscn)
        read(2,*)aninitfile(nscn)
      end do
      close(2)


c population params - a file for each herd/population

c read parameters for each species, using approp herd/consumer index
      do nscn=1,nspcon

c read this even if not simulating populations, to calculate congest for output 
      if(iomsg.eq.1)write(*,*)'Opening anim pop model parm file',
     - ' for spp ',nscn,anparmfile(nscn)

      open(2,file=adjustl(parmpath//anparmfile(nscn)))
      read(2,*)(monbirth(i,nscn),i=1,2)
      read(2,*)(mongest(m,nscn),m=1,12)
      read(2,*)congestin
      do m=1,12
        congest(m,nscn)=congestin
      end do
      congestav(nscn)=congestin
      if(ipopfix(nscn).eq.0)then

        read(2,*)ipopinit(nscn)
        read(2,*)idemostoc(nscn)
        read(2,*)((effcbrth(i,j,nscn),i=1,2),j=1,4)
        read(2,*)(srvmult(iage,nscn),iage=1,5)
        read(2,*)((dthcondnewbrn(i,j,nscn),i=1,2),j=1,4)
        read(2,*)((dthcondfemale(i,j,nscn),i=1,2),j=1,4)
        read(2,*)((dthcondmale(i,j,nscn),i=1,2),j=1,4)
        read(2,*)((dthebal(i,j,nscn),i=1,2),J=1,2)
        read(2,*)dthrtstd(nscn)
        read(2,*)pmalebrth(nscn)

        read(2,*)nagemx(nscn)
        if(nagemx(nscn).gt.nagex)then
          write(*,*)'nagemx > ',nagex,'on animal param file '
          write(*,*)'must redimension source - popagev.inc'
          stop 1
        end if
        do nage=1,nagemx(nscn)
          read(2,*)ndum,survfan(nage),survman(nage),brthrtage(nage,nscn)
        end do
        do nage=1,nagemx(nscn)
          do nsex=1,2
            if(nage.ge.3)then
              if(nsex.eq.1)iage=4
              if(nsex.eq.2)iage=5
            elseif(nage.eq.2)then
              if(nsex.eq.1)iage=2
              if(nsex.eq.2)iage=3
            elseif(nage.eq.1)then
              iage=1
            end if
c convert annual survival to monthly  (annual= monthly^12.)
c convert monthly survivorship to monthly death rate
            if(nsex.eq.1)then
              survfmo(nage)=(srvmult(iage,nscn)*survfan(nage))**(1./12.)
              survfmo(nage)=amin1(1.,survfmo(nage))
              dthrtage(nage,1,nscn)=(1.-survfmo(nage))
            else
              survmmo(nage)=(srvmult(iage,nscn)*survman(nage))**(1./12.)
              survmmo(nage)=amin1(1.,survmmo(nage))
              dthrtage(nage,2,nscn)=(1.-survmmo(nage))
            end if
          end do
        end do

        close(2)

        if(iomsg.eq.1)write(*,*)'Opening anim pop init file',
     -  ' for spp ',nscn,aninitfile(nscn)
        open(2,file=adjustl(parmpath//aninitfile(nscn)))
        read(2,*)n
        if(n.ne.nagemx(nscn))then
          write(*,*)'Number of age classes not same'
          write(*,*)'on these files ',anparmfile(nscn),
     -     aninitfile(nscn)
          write(*,*)'Animal species ',nscn
          stop 1
        end if
        tot=0
        do nage=1,nagemx(nscn)
          read(2,*)ndum,agesex(nage,1,nscn),agesex(nage,2,nscn)
          tot=tot+agesex(nage,1,nscn)+agesex(nage,2,nscn)
        end do
        if(tot.gt.1.01)then
          write(*,*)'Warning - sum of agesex props on ',aninitfile(nscn)
          write(*,*)'  > 1 , fixing by normalizing - sum on file =',tot
          write(*,*)'  writing correct values to debug.out'
          write(39,*)'sum on the file =',tot
          write(39,*)'correct agesex data consumer spp',nscn
          do nage=1,nagemx(nscn)
            agesex(nage,1,nscn)=agesex(nage,1,nscn)/tot
            agesex(nage,2,nscn)=agesex(nage,2,nscn)/tot
            write(39,3900)nage,agesex(nage,1,nscn),agesex(nage,2,nscn)
3900        format(i2,2x,f5.3,2x,f5.3)
          end do
        end if

        close(2)

      else
        close(2)
      end if
      end do

c determine population numbers among age/sex classes
      do nscn=1,nspcon
        do nage=1,nagemx(nscn)
          do nsex=1,2
            popage(nage,nsex,nscn)=hpopt(nscn)*
     -        agesex(nage,nsex,nscn)
            if(idemostoc(nscn).eq.1)then
              num=int(popage(nage,nsex,nscn))
              rem=popage(nage,nsex,nscn)-float(num)
              x=rand(0)
            if(x.lt.rem)num=num+1
              popage(nage,nsex,nscn)=float(num)
            end if
          end do
        end do
      end do

c accurately initialize a small population with
c whole numbers, if demog. stoc. is on
c   (1.e-9 is the effective 0 pop size set in popdatin)
      do nscn=1,nspcon
        if(idemostoc(nscn).eq.1)then
          if(hpopt(nscn).le.10.)then

            do nage=1,nagemx(nscn)-1
              if(brthrtage(nage,nscn).le.0..and.
     -          brthrtage(nage+1,nscn).gt.0)nyng=nage
            end do
            nmature=nyng+1
            if(brthrtage(nmature+1,nscn).gt.brthrtage(nmature,nscn))
     -         nmature=nmature+1
            nhpop=int(hpopt(nscn))
c add individuals to youngest sexually mature class until reach data value, starting with females
            ntot=0
            nn=nhpop/2+1
            do n=1,nn
              if(ntot.lt.nhpop)then
                popage(nmature,1,nscn)=popage(nmature,1,nscn)+1
                ntot=ntot+1
                if(ntot.lt.nhpop)then
                  popage(nmature,2,nscn)=popage(nmature,2,nscn)+1
                  ntot=ntot+1
                end if
              end if
            end do

          end if
        end if
      end do


      do nscn=1,nspcon
c find  time since birth at start of simulation (lactation month)
         mdif2=12
        mdif1=month-monbirth(1,nscn)+1
        if(mdif1.le.0)mdif1=mdif1+12
        if(monbirth(2,nscn).gt.0)then
          mdif2=month-monbirth(2,nscn)+1
          if(mdif2.le.0)mdif2=mdif2+12
        end if
        lacmo(nscn)=amin0(mdif1,mdif2)-1
        if(lacmo(nscn).eq.0 )lacmo(nscn)=1
c init lactating females, otherwise until first birth month
c there will be no lactating females for milk
        births(nscn)=0
        do nage=2,nagemx(nscn)
          births(nscn)=births(nscn)+
     -    alint(.8,effcbrth(1,1,nscn),4)*brthrtage(nage,nscn)
c MBC2026 S49 (notes/55): sex index 2 is MALES; births come from females. The
c running birth calc uses popage(nage,1,nscn) (popdage.f:182). Currently nil - this
c births() is overwritten before use - but a real sex inversion.
     -    *popage(nage,1,nscn)
        end do
 
      end do
 

c zero accumulator arrays at start of run
      deatht=0.
      birtht=0.
      cullt=0.


      return
      end
