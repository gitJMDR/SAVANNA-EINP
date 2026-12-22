      subroutine logistic(init,nscn,narea,ntim,prob)
c logistic model of distribution based on forage resources     
      include 'arraysiz.inc'
      include 'probdist.inc'
      include 'runcon.inc'
c     include 'wtsub.inc'
      include 'grdvar3.inc'
      include 'species.inc'
      include 'pathname.inc'
      include 'statec.inc'
      include 'diettemp.inc'
      integer seas
      integer iungomn(12)
      dimension res(6)
      
c     
      if(init.eq.1)then      
c       read coefficients to use in logistic regression equations
        open(2,file=adjustl(parmpath//'probdist.prm'),status='unknown')
        read(2,*)nspfile
        if(nspfile.ne.nspcon)then
          write(*,*)'Number of animal spp. on probdist.prm ne. nspcon'
          stop 1
        end if

c       read option to create an output file, and open it
        read(2,*)iungout
        read(2,*)(iungomn(m),m=1,12)
        if(iungout.gt.0)then
          open(67,file=adjustl(outpath//'ungulate.out'))
          write(67,*)'nyear,month,narea,hpop,prob,res1,res2'
          end if
        
        read(2,*)nseas
        do 1 seas = 1,nseas
          read(2,*)strtsea(seas),endsea(seas)
1       continue                       
c
        read(2,*)nptfile 
        if(nptfile.ne.nptyp)then
          write(*,*)'Number of plant types on probdist.prm for keyfor 
     -     ne. nptyp'
          stop 1
        end if
        
c
c read parameter set for each animal species
c models is the number of animals that a model was built for
c ncoeff is the number of coefficients
        do 21 nscn=1,nspcon
          read(2,*)(keyfor(nspt,nscn),nspt=1,nptyp)
          do 22 seas = 1,nseas
            read(2,*)models(seas,nscn),ncoeff(seas,nscn)
            if(models(seas,nscn).gt.20)then
c MBC2026 A-16 (notes/158, S88-5): a real stop (was a message, then the
c coefficient arrays, dimensioned 20, were written past their end)
              write(*,'(a,i0,a,i0,a,i0,a)')' ERROR: probdist.prm: ',
     -          models(seas,nscn),' models for herd ',nscn,
     -          ', season ',seas,'; at most 20 are allowed.'
              write(*,*)' More would overrun the coefficient arrays',
     -          ' (nmodelx in probdist.inc).'
              stop 1
            end if
            read(2,*)(resvar(seas,ncoef,nscn),
     -        ncoef=1,ncoeff(seas,nscn))
            do 23 nmodel = 1,models(seas,nscn)
              read(2,*)b0coeff(seas,nmodel,nscn),
     -       (coeff(seas,nmodel,ncoef,nscn),ncoef=1,ncoeff(seas,nscn))
23          continue
22        continue                                 
21      continue
        close(2)
        return
      endif
c end of initialization section              
c
c  if month = 0 then distribution model is getting an initial distr
c     but the arrays must have a number > 0
c      
          dlvs = 0.
          dcag = 0.
          do 200 nsub=1,nsubar
            if(subcvr(nsub,narea).gt.0.)then
            cvrsub=subcvr(nsub,narea)
            do 400 nfac=1,nfacet
              nf=nfpnt(nfac,nsub,narea)
              do 300 nsp=1,nspmx
                  nspt=nspec(nsp,nf)
                  if(nspt.gt.0)then
                    if(keyfor(nspt,nscn).eq.1)then
c MBC-added cvrsub to get avg. g/m2 for cell
c MBC-what is the 100 for? I am deleting it 
c                     dlvs=dlvs+tavg(nscn,nsp,nsub,nfac)*cvrsub/100
c                     dcag=dcag+tavc(nscn,nsp,nsub,nfac)*cvrsub/100
c MBC-this sum will be in g/m2 average for the whole grid cell
                      dlvs=dlvs+tavg(nscn,nsp,nsub,nfac) *cvrsub
                      dcag=dcag+tavc(nscn,nsp,nsub,nfac) *cvrsub
                    endif             
                  end if
300           continue                  
400         continue

          end if
200       continue

c     input resource data      
c MBC - This is a hard-wired implementation, only allows leaves and cag
c     - may want to change in the future
      res(1) = dlvs
      res(2) = dcag
      
c     determine the season      
      do 3 i = 1, nseas
        if (strtsea(i).gt.endsea(i))then
           if(month.le.endsea(i).or.month.ge.strtsea(i))seas = i
        end if
        if (month.ge.strtsea(i).and.month.le.endsea(i))seas = i
3     continue
c
c     calculate probabilities
      sumprob = 0.0
      do 4 nmodel = 1, models(seas,nscn)
        sumindep = 0.0
        do 5 ncoef = 1, ncoeff(seas,nscn)
         sumindep=res(resvar(seas,ncoef,nscn))*
     -       coeff(seas,nmodel,ncoef,nscn)  + sumindep
5       continue
c       add on b0 value for each logistic equation
        sumindep = sumindep + b0coeff(seas,nmodel,nscn)
c       calculate probability value for each animal and get a sum of probability values
c       safeguard against overflow of exp function
        if(sumindep.gt.25)sumprob = sumprob + 1.0
        if(sumindep.le.25.and.sumindep.ge.-25)sumprob=exp(sumindep)
     +   /(exp(sumindep)+1) + sumprob
c       if(sumindep.lt.-25)sumprob= sumprob + 0
4     continue      

      prob = sumprob/models(seas,nscn)
      
c output to ungout.out once per month on flagged months
c note hard-wired output of resources 1-2 only
      if(ntim.eq.1.and.nscn.eq.iungout.and.iungomn(month).eq.1)Then
        write(67,670)nyear,month,narea,hpop(nscn,narea),prob,
     -   (res(n),n=1,2)
670     format(i4,',',i2,',',i5,',',f10.2,',',f5.3,',',2(f6.2,','))
      end if
        

      return
      end
