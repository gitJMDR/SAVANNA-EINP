      subroutine bevap(nf,nst,ndymx,avppt,pets,tevap)
c calculate potential bare soil evaporation for a rainy day (storm)
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'slprm.inc'
      include 'state.inc'
      include 'tvars.inc'
      include 'templit.inc'
c
c ndymx - # days to next storm
c avppt - water coming onto site the storm
c pets  - PET rate mm/d
c tevap - returned evaporation for storm in mm
c
c infiltrate to topsoil, accouting for crack flow to subsoil
      swtr=swatr(1,nf)+avppt
      if(icrack.eq.1)then
        rw=(fcap(1,nst)-swatr(1,nf))/(fcap(1,nst)-wltp(1,nst))
        crk=crackmx(1,nst)*rw + crackmn(1,nst)*(1.-rw)
        crkflw=crk*avppt
        swtr=swtr-crkflw
      end if
      if(swtr.gt.fcap(1,nst))swtr=fcap(1,nst)
c available water for evaporation
      aw = swtr-wltp(1,nst)
      if(aw.lt.0.)aw=0.
      aw=aw*edep(nst)/slthck(1,nst)
      tevap=0.
c all days on and subsequent to storm until evap stops (up to 10 days)
      do nd=1,ndymx
        ndd=nd-1
        call evapritch(nst,ndd,aw,pets,es,es1,es2)
        aw=aw-es
c es is per day
        tevap=tevap+es
        if(es.le..01.or.nd.eq.10)exit
      end do
c
      return
      end
