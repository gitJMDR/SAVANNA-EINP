      subroutine plcohort
      include 'arraysiz.inc'
      include 'statew.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'species.inc'
      include 'runcon.inc'
      include 'wdprm.inc'
      include 'plprm.inc'
      real szcrit(5,nsptx),plsiz(6)
      real wdtmp(6),gbtmp(6),cwtmp(6),tntmp(6)

c iwdagsiz - switch for
c age classes (0)
c size classes - complete transfer(1) 
c size classes - fractional transfer(2)

c move plant cohorts for a species, everywhere

      iageflg=0
      do nspt=1,nptyp
        if(nwdysp(nspt).gt.0)then
          nageyr(nspt)=nageyr(nspt)+1
          if(nageyr(nspt).eq.nageint(nspt))then
            nageyr(nspt)=0
            iageflg=1
          end if
          if(iwdagesiz(nspt).ge.1)then
            do n=1,5
              szcrit(n,nspt)=(sbsize(n,nspt)+sbsize(n+1,nspt))/2
            end do
          end if
        end if
      end do


c no ageing to occur now for any species
      if(iageflg.eq.0)return


      do narea=1,nareat
        if(nstp(1,narea).gt.0)then
          do nsub=1,nsubar
            if(subcvr(nsub,narea).gt.0.)then
              do nfac=2,nfacet
                nf=nfpnt(nfac,nsub,narea)
                do nsp=1,nspmx
                  nspt=nspec(nsp,nf)
                  if(nspt.gt.0)then
c only age if nageyr=0, ie time to age

                    if(nwdysp(nspt).gt.0.and.nageyr(nspt).eq.0)then
 
                      if(iwdagesiz(nspt).ge.1)then
                        do n=1,6
                          if(tnum(nsp,n,nf).gt.0.)then
                            plsiz(n)=wdsize(nsp,n,nf)*1.e6/
     -                         tnum(nsp,n,nf)
                          else
                            plsiz(n)=0
                          end if
                        end do
                      end if
    
c                     chk1=0
c                     chk2=0
c                     do n=1,6
c                       chk1=chk1+tnum(nsp,n,nf)
c                       chk2=chk2+wdsize(nsp,n,nf)
c                     end do

                      if(icntnage1(nspt).eq.1)nfcl=3
                      if(icntnage1(nspt).eq.0)nfcl=2

                      if(iwdagesiz(nspt).eq.1.or.iwdagesiz(nspt).eq.2)
     -                then
                        do n=6,nfcl,-1

                          frtr=0.

                          if(iwdagesiz(nspt).eq.2)then
c with this formula,
c the fraction transferred will be 1 if size of plants in class n-1 
c is >= normal size of plants in class n
c It will be 0 if plant size in class n-1 is <= normal
c size of plants in class n-1
                            if(plsiz(n-1).gt.sbsize(n-1,nspt))then
c MBC2026 S49: was sbsize(n,nsp) - sbsize is (npsizx,nsptx), 2nd dim is TYPE;
c the other sbsize on this line + :87,:89 use nspt. Latent: iwdagesiz size path
c off. notes/55.
                              szdiff=sbsize(n,nspt)-sbsize(n-1,nspt)
                              frtr=(plsiz(n-1)-sbsize(n-1,nspt))/szdiff
                              frtr=amin1(1.,frtr)
                            else
                              frtr=0
                            end if
                          end if

                          if(iwdagesiz(nspt).eq.1)Then
                            if(plsiz(n-1).ge.szcrit(n-1,nspt))then
                              frtr=1.
                            else
                              frtr=0.
                            end if
                          end if

                          if(frtr.gt.0.)then

                            trn=tnum(nsp,n-1,nf)*frtr
                            tnum(nsp,n,nf)=tnum(nsp,n,nf)+trn
                            tnum(nsp,n-1,nf)=tnum(nsp,n-1,nf)-trn
         

c g/m2 = pl/km2 * g/pl * km2/m2
                            trw=wdsize(nsp,n-1,nf)*frtr
                            wdsize(nsp,n,nf)=wdsize(nsp,n,nf)+trw
                            wdsize(nsp,n-1,nf)=wdsize(nsp,n-1,nf)-trw
            
                            trg=gbsize(nsp,n-1,nf)*frtr
                            gbsize(nsp,n,nf)=gbsize(nsp,n,nf)+trg
                            gbsize(nsp,n-1,nf)=gbsize(nsp,n-1,nf)-trg
                   
                            trc=cwsize(nsp,n-1,nf)*frtr
                            cwsize(nsp,n,nf)=cwsize(nsp,n,nf)+trc
                            cwsize(nsp,n-1,nf)=cwsize(nsp,n-1,nf)-trc

                          end if
                        end do

c ageing only
                      elseif(iwdagesiz(nspt).eq.0)then
                        do n=6,nfcl,-1
                          wdsize(nsp,n,nf)=wdsize(nsp,n,nf)+
     -                      wdsize(nsp,n-1,nf)
                          gbsize(nsp,n,nf)=gbsize(nsp,n,nf)+
     -                      gbsize(nsp,n-1,nf)
                          cwsize(nsp,n,nf)=cwsize(nsp,n,nf)+
     -                      cwsize(nsp,n-1,nf)
                          tnum(nsp,n,nf)=tnum(nsp,n,nf)+tnum(nsp,n-1,nf)
                          wdsize(nsp,n-1,nf)=0
                          gbsize(nsp,n-1,nf)=0
                          cwsize(nsp,n-1,nf)=0
                          tnum(nsp,n-1,nf)=0
                        end do

c sizes
                      elseif(iwdagesiz(nspt).eq.3)then 

                         tntmp=0
                        wdtmp=0
                        cwtmp=0
                        gbtmp=0
                        do n=1,6
                          m=n
                          do nn=2,5
                            if(plsiz(n).ge.szcrit(nn-1,nspt).and.
     -                        plsiz(n).lt.szcrit(nn,nspt))then
                              m=nn
                            end if
                          end do
                          if(plsiz(n).ge.szcrit(5,nspt))m=6
                          if(m.ne.n)then
                            tntmp(m)=tntmp(m)+tnum(nsp,n,nf)
                            wdtmp(m)=wdtmp(m)+wdsize(nsp,n,nf)
                            gbtmp(m)=gbtmp(m)+gbsize(nsp,n,nf)
                            cwtmp(m)=cwtmp(m)+cwsize(nsp,n,nf)
                            tnum(nsp,n,nf)=0
                            wdsize(nsp,n,nf)=0
                            gbsize(nsp,n,nf)=0
                            cwsize(nsp,n,nf)=0
                          end if                           
                        end do
                        do n=1,6
                          if(tntmp(n).gt.0.)then
                            tnum(nsp,n,nf)=tnum(nsp,n,nf)+tntmp(n)
                            wdsize(nsp,n,nf)=wdsize(nsp,n,nf)+wdtmp(n)
                            gbsize(nsp,n,nf)=gbsize(nsp,n,nf)+gbtmp(n)
                            cwsize(nsp,n,nf)=cwsize(nsp,n,nf)+cwtmp(n)
                          end if
                        end do


                          

                      end if
              
c                     xchk1=0
c                     xchk2=0
c                     do n=1,6
c                       xchk1=xchk1+tnum(nsp,n,nf)
c                       xchk2=xchk2+wdsize(nsp,n,nf)
c                     end do
c                     write(39,*)'chk',chk1,chk2,xchk1,xchk2
    
                    end if
                  end if
                end do
              end do
            end if
          end do

          call wdszcl(narea)

        end if
      end do
      return
      end

