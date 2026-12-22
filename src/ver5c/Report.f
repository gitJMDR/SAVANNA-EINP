      subroutine report(ncel,narea)
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'state.inc'
      include 'statec.inc'
      include 'slprm.inc'
      include 'tvars.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'faccum.inc'
      include 'species.inc'
      include 'names.inc'
      include 'plprm.inc'
c dimension to 3 functional groups
      character*6 fgname(3)
      dimension spnpp(3),sbnpp(3)
      dimension wdsp(3),rtsp(3),grsp(3),dedsp(3)
      character*200 recbuf
      data fgname/'Herb ','Shrub','Tree '/
 
  
      if(ncel.eq.1)then
        write(11,*)
        write(11,*)'==================================================='
        write(11,201)month,nyear
201     format('End of Month ',i4,' Year ',i4)
      end if
 
c scale up facet accumulators to cell or area level
c
      totdrn=0.
      totrun=0.
      totron=0.
      totbev=0.
      tottrn=0.
      totsnev=0.
      totint=0.
      do nfg=1,3
        spnpp(nfg)=0.
        sbnpp(nfg)=0.
        grsp(nfg)=0.
        dedsp(nfg)=0.
        rtsp(nfg)=0.
        wdsp(nfg)=0.
      end do  

      totppt=fppt(1,1,ncel)
      totblow=fblowsnw(1,1,ncel)

      do nsu=1,nsubar
        if(subcvr(nsu,narea).gt.0.)then

          cvrsub=subcvr(nsu,narea)
          do nfa=1,nfacet
            nf=nfpnt(nfa,nsu,narea)
            cvr=cvrloc(nfa,nsu,narea)
            if(irunof(nsu).eq.1)totrun=totrun+frun(nsu,nfa,ncel)*cvr
            if(irunof(nsu).eq.2)totron=totron+fron(nsu,nfa,ncel)*cvr
            totdrn=totdrn+fdrn(nsu,nfa,ncel)*cvr
            totbev=totbev+fbsev(nsu,nfa,ncel)*cvr
            totsnev=totsnev+fsnwev(nsu,nfa,ncel)*cvr
            tottrn=tottrn+ftran(nsu,nfa,ncel)*cvr
            totint=totint+finterc(nsu,nfa,ncel)*cvr
            do nsp=1,nspmx
              nspt=nspec(nsp,nf)
              if(nspt.ne.0)then
                nfg=nwdysp(nspt)+1
                spnpp(nfg)=spnpp(nfg)+fsnpp(nsp,nsu,nfa,ncel)*cvrsub
                sbnpp(nfg)=sbnpp(nfg)+fbnpp(nsp,nsu,nfa,ncel)*cvrsub
                rtsp(nfg)=rtsp(nfg)+(root(nsp,nf)+rootcrs(nsp,nf))*
     -           cvrsub
                grsp(nfg)=grsp(nfg)+gbiom(nsp,nf)*cvrsub
                wdsp(nfg)=wdsp(nfg)+(wood(nsp,nf)+woodcrs(nsp,nf))*
     -           cvrsub
                dedsp(nfg)=dedsp(nfg)+dedb(nsp,nf)*cvrsub
              end if
            end do
          end do

        end if
      end do  
 
      write(11,*)'---------------------------------------------------'
      write(11,*)' Row ',nrdiag(ncel),' Column ',ncdiag(ncel)
      write(11,*)
 
      write(11,*)'Cell-Level ---- '
      write(11,*)
      write(11,*)'Herbivore Numbers in Cell '
      write(11,1200)(hpop(nscn,narea),nscn=1,nspcon)
1200  format(8(f8.0,1x))
      write(11,*)'Ppt(mm) Bsev Interc Transp  Runoff  Drain SnwEvp'
     -//' SnwBlw '
      write(11,101)totppt,totbev,totint,tottrn,totrun,totdrn,totsnev,
     - totblow

101   format(14(f5.0,2x))
      write(11,*)'Fun. Grp.  ANPP     BNPP     Green    Dead    Wood
     -   Root'
      do 300 nfg=1,3
        write(11,104)fgname(nfg),spnpp(nfg),sbnpp(nfg),grsp(nfg),
     -  dedsp(nfg),wdsp(nfg),rtsp(nfg)
104     format(a,2x,6(f7.1,2x))
300   continue


      write(11,*)
      write(11,*)'Facet-Level Water Balance - Fluxes and Deltas (mm)'
        write(11,*)' Subar Facet  Precip + Runon + SnowBlow ='
     -//' Bsev + Transp + Runoff +Interc +Drain +SnwEv+DelSnow+'
     -//'DelSwatr Wtabltrns = X'
      do nsub=1,nsubar
        if(subcvr(nsub,narea).gt.0.)then
          do nfac=1,nfacet
            nf=nfpnt(nfac,nsub,narea)

            swtot=swatr(1,nf)+swatr(2,nf)+swatr(3,nf)
            delswt=swtot-swtrsv(nsub,nfac,ncel)
            delsnw=snowat(nf)-snwtrsv(nsub,nfac,ncel)
            x=  fbsev(nsub,nfac,ncel)+ftran(nsub,nfac,ncel)+
     -      frun(nsub,nfac,ncel)+
     -      finterc(nsub,nfac,ncel)+fdrn(nsub,nfac,ncel)+
     -      fsnwev(nsub,nfac,ncel)+delsnw+delswt+
     -      fblowsnw(nsub,nfac,ncel)

            write(11,105)sbname(nsub),fcname(nfac),fppt(nsub,nfac,ncel),
     -      fron(nsub,nfac,ncel)+fflwin(nsub,nfac,ncel),
     -      fblowsnw(nsub,nfac,ncel),
     -      fbsev(nsub,nfac,ncel),ftran(nsub,nfac,ncel),
     -      frun(nsub,nfac,ncel),
     -      finterc(nsub,nfac,ncel),fdrn(nsub,nfac,ncel),
     -      fsnwev(nsub,nfac,ncel),delsnw,delswt,
     -      fwtbluse(nsub,nfac,ncel),x
105         format(a6,1x,a6,1x,3(f7.1,1x),2x,11(f7.1,1x))
          end do
        end if
      end do

      write(11,*)
      write(11,*)'Soil Water use by species '
      write(11,301)(adjustl(binname(nsp)),nsp=1,nspmx)
301   format(14x,30(a7,' '))
      do nsub=1,nsubar
        if(subcvr(nsub,narea).gt.0.)then
          do nfac=1,nfacet
            write(11,205)sbname(nsub),fcname(nfac),
     -       (fsptran(nsp,nsub,nfac,ncel),nsp=1,nspmx)
205         format(a6,1x,a6,1x,30(f7.1,1x))
          end do
        end if
      end do

      x=0
      do nsub=1,nsubar
        do nfac=1,nfacet
          do nsp=1,nspmx
            x=x+fspwtbl(nsp,nsub,nfac,ncel)
          end do
        end do
      end do
      if(x.gt.0.)then
        write(11,*)
        write(11,*)'Water table water use by species '
        write(11,301)(adjustl(binname(nsp)),nsp=1,nspmx)
        do nsub=1,nsubar
          if(subcvr(nsub,narea).gt.0.)then
            do nfac=1,nfacet
              write(11,205)sbname(nsub),fcname(nfac),
     -        (fspwtbl(nsp,nsub,nfac,ncel),nsp=1,nspmx)
            end do
          end if
        end do
        write(11,*)
      end if



      write(11,*)
      write(11,*)'Canopy-Patch Plant Biomass g/m2'
      write(11,*)'Subarea    Facet        Species    ANPP   BNPP  '    
     -//'Leaf   Dead  FineWood CrsWood FineRoot CrsRoot Cagw'
      do nsub=1,nsubar
        if(subcvr(nsub,narea).gt.0.)then
          do nfac=1,nfacet
c report as g/m2 facet = g/m2subarea * m2 subarea/m2facet
            cvr=cvrfac(nfac,nsub,narea)
            

            do nsp=1,nspmx
              nf=nfpnt(nfac,nsub,narea)
              ns=nspec(nsp,nf)
              if(ns.gt.0)then

c MBC2026 A-5 (notes/139): the record is formatted into recbuf first. A value
c too wide for its field (for example ANPP of 10000 g/m2 of a small facet)
c prints as asterisks; the record is then rewritten with the same field widths
c and no decimals, which keeps the column layout of this space-aligned report,
c and if a field still overflows the run stops with status 1. A record that
c fits is written as before.
                write(recbuf,110)sbname(nsub),fcname(nfac),plname(ns),
     -          fsnpp(nsp,nsub,nfac,ncel)/cvr,
     -          fbnpp(nsp,nsub,nfac,ncel)/cvr,
     -          gbiom(nsp,nf)/cvr,dedb(nsp,nf)/cvr,
     -          wood(nsp,nf)/cvr,woodcrs(nsp,nf)/cvr,
     -          root(nsp,nf)/cvr,rootcrs(nsp,nf)/cvr,
     -          cagw(nsp,nf)/cvr
                if(index(recbuf,'*').gt.0)then
                  write(recbuf,111)sbname(nsub),fcname(nfac),plname(ns),
     -            fsnpp(nsp,nsub,nfac,ncel)/cvr,
     -            fbnpp(nsp,nsub,nfac,ncel)/cvr,
     -            gbiom(nsp,nf)/cvr,dedb(nsp,nf)/cvr,
     -            wood(nsp,nf)/cvr,woodcrs(nsp,nf)/cvr,
     -            root(nsp,nf)/cvr,rootcrs(nsp,nf)/cvr,
     -            cagw(nsp,nf)/cvr
                  if(index(recbuf,'*').gt.0)then
                    write(*,*)'ERROR: a diagrpt.out field overflows, ',
     -               'month and year ',month,nyear
                    write(*,*)trim(recbuf)
                    stop 1
                  end if
                end if
                write(11,'(a)')trim(recbuf)
110             format(3(a,1x),4(f6.1,1x),4(f7.1,1x),f6.1)
111             format(3(a,1x),4(f6.0,1x),4(f7.0,1x),f6.0)
              end if
            end do
          end do
        end if
      end do 
 
c  write output for tree-grass workshop
      if(ispatial.eq.0)then
      iwkshop=1
      if(iwkshop.eq.1)call wkshopout(totppt,totbev,tottrn,totint)
      end if

      return
      end



