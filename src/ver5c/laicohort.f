      subroutine laicohort(n,nsp,nspt,nf,nfac,nsub,laicoh)
      include 'arraysiz.inc'
      include 'wdprm.inc'
      include 'plprm.inc'
      include 'statew.inc'

      real laicoh

                nsiz=npsize(n,nsp,nfac,nsub)

c smooth transition of root and canopy areas between size classes
c g/plant = g/m2 * m2/km2 * plants/km2
                if(tnum(nsp,n,nf).gt.0.)then
                  plsiz=wdsize(nsp,n,nf)*1.e6/tnum(nsp,n,nf)
                  if(nsiz.eq.1)then
                    rtzar=xyinter(plsiz,0.,sbsize(nsiz,nspt),
     -               0.,rzarea(nsiz,nspt))
                  else
                    rtzar=xyinter(plsiz,sbsize(nsiz-1,nspt),
     -               sbsize(nsiz,nspt),rzarea(nsiz-1,nspt),
     -               rzarea(nsiz,nspt))
                  end if
                else
                  plsiz=0
                  rtzar=0
                end if

c m2 area/m2 ground = trees/km2 * 1.e-6km2/m2 * m2 area/tree
                rzcvr=tnum(nsp,n,nf)*1.e-6*rtzar


c m2leaf/m2subarea = g/m2subarea / gleaf/m2leaf
                brlai=pfbrbra(nsiz,nspt)*wdsize(nsp,n,nf)/
     -               spwbrwt(nspt,nfac,nsub)
                grlai=gbsize(nsp,n,nf)/splwt(nspt)


c lai m2leaf/m2cover = m2leaf/m2subarea /  m2cover/m2subarea
                if(rzcvr.gt.0.)then
                  grlai=grlai/rzcvr
                  brlai=brlai/rzcvr
                  laicoh=grlai+brlai
                else
                  laicoh=0.
                end if           

       return
       end


       
      
