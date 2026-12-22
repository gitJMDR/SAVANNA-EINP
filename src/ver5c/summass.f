       subroutine summass(nsub,narea,icall,ocv,scv,wcv)

c ensure that mass has been conserved on a subarea after 
c mass has been transferred among facets

       include 'arraysiz.inc'
       include 'runcon.inc'
       include 'state.inc'
       include 'statew.inc'
       include 'csom.inc'
       include 'grdvar3.inc'
       include 'plprm.inc'
       include 'species.inc'

       real rtbio(nsptx,3),dedbio(nsptx,3),sdbio(nsptx,3)
       real gbio(nsptx,3),rsvbio(nsptx,3),wdbio(nsptx,3)
       real wdcrsbio(nsptx,3),rtcrsbio(nsptx,3),cagbio(nsptx,3)
       real plnit(nsptx,3),sdnit(nsptx,3),dednit(nsptx,3)
       real crwnbio(nsptx,3)

       real strc(2,3),strn(2,3),smetc(2,3),smetn(2,3)
       real scrsc(2,3),scrsn(2,3),som2c(3),som2n(3),som3c(3),som3n(3)
       real somac(2,3),soman(2,3),sminn(3,3)
       real xstrc(2),xstrn(2),xmetc(2),xmetn(2),xsomac(2),xsoman(2)
       real xsminn(3),xscrsc(2),xscrsn(2)
       real cvf(3)

       real xsplnit(nsptx),xsdednit(nsptx),xsrtbio(nsptx)
       real xsdedbio(nsptx)
       real xscagbio(nsptx),xsgbio(nsptx),xsrsvbio(nsptx),xswdbio(nsptx)
       real xswdcrsbio(nsptx),xsrtcrsbio(nsptx),xscrwnbio(nsptx) 
       

c call this first to save values of all states before the cover change
c then call smasscon to change states so that mass/facet cover remains the same
c this will result in a small change in mass/subarea
c call this again, to calculate the total mass/subarea
c find the difference in total mass
c distribute the difference among the facets in one of 2 ways
c   -in proportion to the new distribution of mass on the facets (lines commented out)
c   -in proportion to the facet covers (which is the method used here)

       i=icall

c set sums to 0

       if(i.eq.1.or.i.eq.3)x=0
       if(i.eq.2)x=1.e-6

       do nspt=1,nptyp
         rtbio(nspt,i)=x
         dedbio(nspt,i)=x
         sdbio(nspt,i)=x
         plnit(nspt,i)=x
         sdnit(nspt,i)=x
         dednit(nspt,i)=x
         gbio(nspt,i)=x
         crwnbio(nspt,i)=x
         rsvbio(nspt,i)=x
         cagbio(nspt,i)=x
         wdbio(nspt,i)=x
         wdcrsbio(nspt,i)=x
         rtcrsbio(nspt,i)=x
       end do       

       do l=1,2
         strc(l,i)=x
         strn(l,i)=x
         smetc(l,i)=x
         smetn(l,i)=x
         somac(l,i)=x
         soman(l,i)=x
         sminn(l,i)=x
         scrsc(l,i)=x
         scrsn(l,i)=x
       end do

       sminn(3,i)=x
       som2c(i)=x
       som2n(i)=x
       som3c(i)=x
       som3n(i)=x

c sum mass over all facets on the subarea and store in array(i), i=1-call 1, i=2-call 2

c for plants, only do species that do not define facet cover
       do nfac=1,nfacet
         nf=nfpnt(nfac,nsub,narea)
         do nsp=1,nspmx
           nspt=nspec(nsp,nf)
           if(nspt.gt.0)then
             if((nwdysp(nspt).eq.0).or.
     -          (nfac.eq.2.and.nwdysp(nspt).eq.1))then
               plnit(nspt,i)=plnit(nspt,i)+plantn(nsp,nf)
               rtbio(nspt,i)=rtbio(nspt,i)+root(nsp,nf)
               gbio(nspt,i)=gbio(nspt,i)+gbiom(nsp,nf)
               rsvbio(nspt,i)=rsvbio(nspt,i)+rsrvs(nsp,nf)
               dedbio(nspt,i)=dedbio(nspt,i)+dedb(nsp,nf)
               sdbio(nspt,i)=sdbio(nspt,i)+flowerseed(nsp,nf)
               dednit(nspt,i)=dednit(nspt,i)+dedn(nsp,nf)
               sdnit(nspt,i)=sdnit(nspt,i)+flowerseedn(nsp,nf)
               crwnbio(nspt,i)=crwnbio(nspt,i)+crown(nsp,nf)
               cagbio(nspt,i)=cagbio(nspt,i)+cagw(nsp,nf)
               wdbio(nspt,i)=wdbio(nspt,i)+wood(nsp,nf)
               if(nwdysp(nspt).eq.1)then
                 wdcrsbio(nspt,i)=wdcrsbio(nspt,i)+woodcrs(nsp,nf)
                 rtcrsbio(nspt,i)=rtcrsbio(nspt,i)+rootcrs(nsp,nf)
               end if
             end if
           end if
         end do

         do l=1,2
           strc(l,i)=strc(l,i)+sstrcis(l,nf)
           smetc(l,i)=smetc(l,i)+smetcis(l,nf)
           somac(l,i)=somac(l,i)+ssom1ci(l,nf)
           scrsc(l,i)=scrsc(l,i)+scrswdc(l,nf)

           strn(l,i)=strn(l,i)+sstruce(l,1,nf)
           smetn(l,i)=smetn(l,i)+smetabe(l,1,nf)
           soman(l,i)=soman(l,i)+ssom1e(l,1,nf)
           scrsn(l,i)=scrsn(l,i)+scrswde(l,1,nf)
           sminn(l,i)=sminn(l,i)+sminerl(l,1,nf)
         end do

         som2c(i)=som2c(i)+ssom2ci(nf)
         som2n(i)=som2n(i)+ssom2e(1,nf)
         som3c(i)=som3c(i)+ssom3ci(nf)
         som3n(i)=som3n(i)+ssom3e(1,nf)
         sminn(3,i)=sminn(3,i)+sminerl(3,1,nf)

       end do


c second call - find total change in mass on the subarea

       if(icall.eq.2)then

         do l=1,2
           xstrc(l)=strc(l,2)-strc(l,1)
           xstrn(l)=strn(l,2)-strn(l,1)
           xmetc(l)=smetc(l,2)-smetc(l,1)
           xmetn(l)=smetn(l,2)-smetn(l,1)
           xsomac(l)=somac(l,2)-somac(l,1)
           xsoman(l)=soman(l,2)-soman(l,1)
           xscrsc(l)=scrsc(l,2)-scrsc(l,1)
           xscrsn(l)=scrsn(l,2)-scrsn(l,1)
           xsminn(l)=sminn(l,2)-sminn(l,1)
         end do
         xsminn(3)=sminn(3,2)-sminn(3,1)
         xsom2c=som2c(2)-som2c(1)
         xsom2n=som2n(2)-som2n(1)
         xsom3c=som3c(2)-som3c(1)
         xsom3n=som3n(2)-som3n(1)

c for plants, only do species that do not define facet cover
       do nfac=1,nfacet
             nf=nfpnt(nfac,nsub,narea)

         do nsp=1,nspmx
           nspt=nspec(nsp,nf)
           if(nspt.gt.0)then
             if((nwdysp(nspt).eq.0).or.
     -          (nfac.eq.2.and.nwdysp(nspt).eq.1))then
               xsplnit(nspt)=plnit(nspt,2)-plnit(nspt,1)
               xsdednit(nspt)=dednit(nspt,2)-dednit(nspt,1)
               xsdedbio(nspt)=dedbio(nspt,2)-dedbio(nspt,1)
               xsrtbio(nspt)=rtbio(nspt,2)-rtbio(nspt,1)
               xscrwnbio(nspt)=crwnbio(nspt,2)-crwnbio(nspt,1)
               xscagbio(nspt)=cagbio(nspt,2)-cagbio(nspt,1)
               xsgbio(nspt)=gbio(nspt,2)-gbio(nspt,1)
               xsrsvbio(nspt)=rsvbio(nspt,2)-rsvbio(nspt,1)
               xswdbio(nspt)=wdbio(nspt,2)-wdbio(nspt,1)
               xswdcrsbio(nspt)=wdcrsbio(nspt,2)-wdcrsbio(nspt,1)
               xsrtcrsbio(nspt)=rtcrsbio(nspt,2)-rtcrsbio(nspt,1)
             end if
           end if
         end do 
                 
       end do       

c total nitrogen and total cover on the subarea
         cvt=0
         do nfac=1,nfacet
           if(nfac.eq.1)cvf(nfac)=ocv
           if(nfac.eq.2)cvf(nfac)=wcv
           if(nfac.eq.3)cvf(nfac)=scv
           nf=nfpnt(nfac,nsub,narea)
           tfn=sstruce(1,1,nf)+sstruce(2,1,nf)+smetabe(1,1,nf)+
     -      smetabe(2,1,nf)+ssom1e(1,1,nf)+ssom1e(2,1,nf)+
     -      ssom2e(1,nf)+ssom3e(1,nf)
           if(tfn.le.0..or.cvf(nfac).le..005)cvf(nfac)=0
           cvt=cvt+cvf(nfac)
         end do

c 
         do nfac=1,nfacet
           nf=nfpnt(nfac,nsub,narea)
           cv=cvf(nfac)
           do nsp=1,nspmx
             nspt=nspec(nsp,nf)
             if(nspt.gt.0)then
               if((nwdysp(nspt).eq.0).or.
     -            (nfac.eq.2.and.nwdysp(nspt).eq.1))then


c don't do it if total mass is very low - numerics
                 if(dedn(nsp,nf).gt..005)then
                   dedn(nsp,nf)=dedn(nsp,nf)-
c    -             xsdednit(nspt)*(dedn(nsp,nf)/dednit(nspt,1))
     -             xsdednit(nspt)*cv
                 end if
                 if(dedb(nsp,nf).gt.1.)then
                   dedb(nsp,nf)=dedb(nsp,nf)-
c    -             xsdedbio(nspt)*(dedb(nsp,nf)/dedbio(nspt,1))
     -             xsdedbio(nspt)*cv
                 end if


                 if(root(nsp,nf).gt.1.)then
                     root(nsp,nf)=root(nsp,nf)-
c    -               xsrtbio(nspt)*(root(nsp,nf)/rtbio(nspt,1))
     -               xsrtbio(nspt)*cv
                     rsrvs(nsp,nf)=rsrvs(nsp,nf)-
c    -               xsrsvbio(nspt)*(rsrvs(nsp,nf)/rsvbio(nspt,1))
     -               xsrsvbio(nspt)*cv
                     plantn(nsp,nf)=plantn(nsp,nf)-
c    -               xsplnit(nspt)*(plantn(nsp,nf)/plnit(nspt,1))
     -               xsplnit(nspt)*cv  
                 end if
                 if(gbiom(nsp,nf).gt.1.)then
                   gb1=gbiom(nsp,nf)
                   gbiom(nsp,nf)=gbiom(nsp,nf)-
c    -               xsgbio(nspt)*(gbiom(nsp,nf)/gbio(nspt,1))
     -               xsgbio(nspt)*cv 
                 else
                   gb1=0.
                 end if
                 cg1=cagw(nsp,nf)
                 if(cagw(nsp,nf).gt.1.)then
                   cagw(nsp,nf)=cagw(nsp,nf)-
c                    xscagbio(nspt)*(cagw(nsp,nf)/cagbio(nspt,1))
     -               xscagbio(nspt)*cv
                 end if
                 wd1=wood(nsp,nf)
                 if(wood(nsp,nf).gt.1.)then
                   wood(nsp,nf)=wood(nsp,nf)-
c                    xswdbio(nspt)*(wood(nsp,nf)/wdbio(nspt,1))
     -               xswdbio(nspt)*cv
                 end if
                   
                 if(nwdysp(nspt).eq.0.and.crown(nsp,nf).gt.1.)then
                   crown(nsp,nf)=crown(nsp,nf)-
c    -               xscrwnbio(nspt)*(crown(nsp,nf)/crwnbio(nspt,1))
     -               xscrwnbio(nspt)*cv
                 end if

                 if(nwdysp(nspt).eq.1)then
                   wdc1=woodcrs(nsp,nf)
                   if(woodcrs(nsp,nf).gt.1.)then
                     woodcrs(nsp,nf)=woodcrs(nsp,nf)-
c    -                 xscrsbio(nspt)*(woodcrs(nsp,nf)/crswdbio(nspt,1))
     -                 xswdcrsbio(nspt)*cv
                   end if
                   if(rootcrs(nsp,nf).gt.1.)then
                     rootcrs(nsp,nf)=rootcrs(nsp,nf)-
c    -                 xsrtcrsbio(nspt)*(rootcrs(nsp,nf)/crsrtbio(nspt,1))
     -                 xsrtcrsbio(nspt)*cv 
                   end if

c MBC2021 modified so no value of 0. in denominators
                   wdd1=wd1+wdc1
                   if(wdd1.ge.1.)then
                     wdr=(wood(nsp,nf)+woodcrs(nsp,nf))/wdd1
                   else
                     wdr=1.
                   end if
                   if(gb1.ge.1.)then
                     gbr=gbiom(nsp,nf)/gb1
                   else
                     gbr=1.
                   end if
                   if(cg1.ge.1.)then
                     cgr=cagw(nsp,nf)/cg1
                   else
                     cgr=1.
                   end if
                   do n=1,6
                     wdsize(nsp,n,nf)=wdsize(nsp,n,nf)*wdr
                     gbsize(nsp,n,nf)=gbsize(nsp,n,nf)*gbr
                     cwsize(nsp,n,nf)=cwsize(nsp,n,nf)*cgr
                   end do 
                 end if

               end if
             end if
           end do
           do l=1,2
             sstrcis(l,nf)=sstrcis(l,nf)-
c    -           xstrc(l)*(sstrcis(l,nf)/strc(l,1))
     -           xstrc(l)*cv
             smetcis(l,nf)=smetcis(l,nf)-
c    -           xmetc(l)*(smetcis(l,nf)/smetc(l,1))
     -           xmetc(l)*cv
             sstruce(l,1,nf)=sstruce(l,1,nf)-
c    -           xstrn(l)*(sstruce(l,1,nf)/strn(l,1))
     -           xstrn(l)*cv
             smetabe(l,1,nf)=smetabe(l,1,nf)-
c    -           xmetn(l)*(smetabe(l,1,nf)/smetn(l,1))
     -           xmetn(l)*cv
             ssom1ci(l,nf)=ssom1ci(l,nf)-
c    -           xsomac(l)*(ssom1ci(l,nf)/somac(l,1))
     -           xsomac(l)*cv
             ssom1e(l,1,nf)=ssom1e(l,1,nf)-
c    -           xsoman(l)*(ssom1e(l,1,nf)/soman(l,1))
     -           xsoman(l)*cv
             sminerl(l,1,nf)=sminerl(l,1,nf)-
c    -           xsminn(l)*(sminerl(l,1,nf)/sminn(l,1))
     -           xsminn(l)*cv
             scrswdc(l,nf)=scrswdc(l,nf)-
c    -           xscrsc(l)*(scrswdc(l,nf)/scrsc(l,1))
     -           xscrsc(l)*cv
             scrswde(l,1,nf)=scrswde(l,1,nf)-
c    -           xscrsn(l)*(scrswde(l,1,nf)/scrsn(l,1))
     -           xscrsn(l)*cv
           end do
           sminerl(3,1,nf)=sminerl(3,1,nf)-
c    -         xsminn(3)*(sminerl(3,1,nf)/sminn(3,1))
     -         xsminn(3)*cv
           ssom2ci(nf)=ssom2ci(nf)-
c    -         xsom2c*(ssom2ci(nf)/som2c(1))
     -         xsom2c*cv
           ssom2e(1,nf)=ssom2e(1,nf)-
c    -         xsom2n*(ssom2e(1,nf)/som2n(1))
     -         xsom2n*cv
           ssom3ci(nf)=ssom3ci(nf)-
c    -         xsom3c*(ssom3ci(nf)/som3c(1))
     -         xsom3c*cv
           ssom3e(1,nf)=ssom3e(1,nf)-
c    -         xsom3n*(ssom3e(1,nf)/som3n(1))
     -         xsom3n*cv
         end do
       end if

       if(icall.eq.3)then
         write(39,*)nyear,month
         do l=1,2
           write(39,*)'l=',l
           write(39,*)'litc',strc(l,1),strc(l,3),smetc(l,1),smetc(l,3),
     -     somac(l,1),somac(l,3),som2c(1),som2c(3),som3c(3)
           write(39,*)'litn',strn(l,1),strn(l,3),smetn(l,1),smetn(l,3),
     -     soman(l,1),soman(l,3),som2n(1),som2n(3),som3n(3)
           write(39,*)'smin',sminn(l,1),sminn(l,3)
         end do
         do nspt=1,nptyp
           write(39,*)'plnit,dednit,dedbio',nspt,
     -     plnit(nspt,1),plnit(nspt,3),dednit(nspt,1),dednit(nspt,3),
     -     dedbio(nspt,1),dedbio(nspt,3)
         end do
       end if
        
         

       return
       end

