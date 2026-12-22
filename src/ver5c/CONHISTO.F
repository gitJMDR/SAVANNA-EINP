      subroutine conhisto
c output a histogram of percent offtake, by species and total
      dimension fr(10),fracc(10),histlim(11)
      include 'arraysiz.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'grdvar6.inc'
      include 'species.inc'
      include 'runcon.inc'
      include 'pathname.inc'
      include 'names.inc'
      data histlim/0.,.1,.2,.3,.4,.5,.6,.7,.8,.9,1.0/

      write(70,*)
      write(70,*)
      write(70,1200)datestr
1200  format(a9)
      write(70,*)
      write(70,1203)histlim(1)*100,(histlim(i)*100+1,i=2,10)
      write(70,1204)(histlim(i)*100,i=2,11)
1203    format('Lower%',10(f5.0,'-',1x))
1204    format('Upper%',10(f5.0,2x))
      write(70,*)
c
c histogram for each plant species bin
      do nsp=1,nspmx
        do narea=1,nareat

           ipresent=0
           do nsub=1,nsubar
           do nfac=1,nfacet
             nf=nfpnt(nfac,nsub,narea)
             nspt=nspec(nsp,nf)
             if(nspt.gt.0)ipresent=1
           end do
           end do

           if(nstp(1,narea).gt.0.and.maskout(narea).eq.1.
     -      and.ipresent.eq.1)then
c anppimg is saved as kg/ha, hrbvimg is saved as kg/ha*10
             xarray(narea)=(float(hrbvimg(nsp,narea))/10.)/
     -       (float(anppimg(nsp,narea))+.1)
           end if

        end do

        call histo(nsp,histlim,fr,fracc,ntot)
c note nsp=1,nspmx is assumed to contain correct functional groups, irrespective of nspt
        write(70,1202)plname(nsp),ntot
1202    format(a10,' # grid-cells - ',i7)
        write(70,1201)fr
        write(70,1205)fracc
        write(70,*)
1201    format('  %   ',10(f6.2,1x))
1205    format('Cum % ',10(f6.2,1x))
      end do  
c
c histogram for total
      do narea=1,nareat
        if(nstp(1,narea).gt.0)then
          tcons=0.
          tnpp=0.
          do  nsp=1,nspmx
c anppimg is saved as kg/ha, hrbvimg is saved as kg/ha*10
            tcons=tcons+float(hrbvimg(nsp,narea))/10.
            tnpp=tnpp+anppimg(nsp,narea)
          end do  
          xarray(narea)=tcons/(tnpp+.1)
        end if
      end do 
      call histo(0,histlim,fr,fracc,ntot)
      write(70,*)' Total '
      write(70,1201)fr
      write(70,1201)fracc
c
      
c
      return
      end
c
