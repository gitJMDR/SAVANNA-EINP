      subroutine valdata(icall,nsub,nfac,narea,nf)
c specific plant validation data to 4 files
c this is customized to the data avail for the site!
      dimension vdat(10)
      include 'arraysiz.inc'
c      include 'sysacc.inc'
      include 'state.inc'
      include 'effnpp.inc'  
      include 'pathname.inc'
      include 'runcon.inc'
      include 'cvars.inc'
      character*17 datech



      if(myrsp.ne.' ')then
        if(iprweek.ne.1)then
          datech='Month,Year,'
        else
          datech='Month,Week,Year,'
        end if
      else
        datech='Date,'
      end if

      if(icall.eq.0)then
        open(57,file=adjustl(outpath//'val1.out'))
        open(58,file=adjustl(outpath//'val2.out'))
        open(59,file=adjustl(outpath//'val3.out'))
        open(60,file=adjustl(outpath//'val4.out'))
        open(87,file=adjustl(outpath//'val5.out'))

        write(57,*)datech,'North,Pelican,Firehole'
        write(58,*)datech,'Elk'
        write(59,*)datech,' Total (live+dead)'
        write(60,*)datech,',Grass,Forb'
        write(87,*)datech,'Snowater'
        return
      end if
 
c hardcode the specific facet, subarea for the data
      if(nsub.ne.1.or.nfac.ne.1)return
 
      cvr=cvrfac(nfac,nsub,narea)

c g/m2 facet is data = g/m2 subarea * m2sub/m2fac

      if(icall.eq.1)then  

c bison
        vdat(1)=hpopt(1)
        vdat(2)=hpopt(2)
        vdat(3)=hpopt(3)
     
        write(57,1206)datestr,(vdat(i),i=1,3)
c elk
        vdat(1)=hpopt(4)
        write(60,1206)datestr,vdat(1)

      end if

c Snow Water
      if(icall.eq.2)then
        vdat(1)=snowat(nf)
        write(87,1206)datestr,vdat(1)
      end if
 
1206  format(a9,',',5(f7.1,','))
 
      return
      end
