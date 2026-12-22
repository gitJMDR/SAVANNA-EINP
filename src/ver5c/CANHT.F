       subroutine canht(nf,nfac,nsub,htcan,htsub,widlfav)
c calculate canopy heights for windspeed       
       include 'arraysiz.inc'
       include 'state.inc'
       include 'statew.inc'
       include 'plprm.inc'
       include 'wdprm.inc'
       include 'grdvar3.inc'
       include 'species.inc'
       include 'runcon.inc'

       hthrb=0.
       tcvhb=.001
       htshrb=0
       tcvsh=.001 
       httree=0.
       tcvtr=.001
       wdlfhb=0
       wdlfsh=0
       wdlftr=0

         do nsp=1,nspmx
            nspt=nspec(nsp,nf)
            if(nspt.ne.0)then
             if(nwdysp(nspt).eq.0)then
                shts=gbiom(nsp,nf)+dedb(nsp,nf)+wood(nsp,nf)
                if(tnum(nsp,2,nf).gt.0.)then
                  ht=plht(nspt)*shts/(root(nsp,nf)*shootrt(nspt))
                else
                  ht=.001
                end if
                hthrb=hthrb+ht*shts
                tcvhb=tcvhb+shts
                wdlfhb=wdlfhb+widlf(nspt)*shts
              elseif(nwdysp(nspt).eq.1)then
                do n=1,6
                  nsiz=npsize(n,nsp,nfac,nsub)
                  cv=tnum(nsp,n,nf)*wcarea(nsiz,nspt)
                  htshrb=htshrb+cantop(nsiz,nspt)*cv
                  tcvsh=tcvsh+cv
                  wdlfsh=wdlfsh+widlf(nspt)*cv
                end do      
              elseif(nwdysp(nspt).eq.2)then
                do n=1,6
                  nsiz=npsize(n,nsp,nfac,nsub)
                  cv=tnum(nsp,n,nf)*wcarea(nsiz,nspt)
                  httree=httree+cantop(nsiz,nspt)*cv
                  tcvtr=tcvtr+cv
                  wdlftr=wdlftr+widlf(nspt)*cv
                end do      
              end if
            end if
          end do
      
          httree=httree/tcvtr
          htshrb=htshrb/tcvsh
          hthrb=hthrb/tcvhb
          hthrb=amax1(hthrb,.001)
          wdlfhb=wdlfhb/tcvhb
          wdlfsh=wdlfsh/tcvsh
          wdlftr=wdlftr/tcvtr
          if(nfac.eq.1)then
            htcan=hthrb
            htsub=0.
            widlfav=wdlfhb
          elseif(nfac.eq.2)then
            htcan=amax1(httree,htshrb,hthrb)
            htsub=amax1(hthrb,htshrb)
            widlfav=wdlftr
          elseif(nfac.eq.3)then
            htcan=amax1(htshrb,hthrb)
            htsub=hthrb
            widlfav=wdlfsh
          end if
          if(widlfav.eq.0.)widlfav=.01

        return
        end              
