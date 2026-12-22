      subroutine watrtabl(month,nf,nfac,nsub,narea,nldiag)
c compute soil water due to water table in layers
c as amount above that from precip, which is in swatr

c It is done this way instead of adding water to swatr to retain the
c ability to compute soil water content in the unsaturated part of a layer
c with a water table in it. This will also prevent water from flowing into
c the unsaturated part, and will allow unsaturated part of layer to dry down.

      include 'arraysiz.inc'
      include 'state.inc'
      include 'sppmix.inc'
      include 'slprm.inc'
      include 'grdvar2.inc'
      include 'landhydr.inc'
      
      nst=nstp(nsub,narea)
 

c default value for depth for this soil type
      if(iwtable.gt.0)then
        if(iwtablemap.eq.1)then
          ntype=nwtable(nst)
        elseif(iwtablemap.eq.2)then
          ntype=nwtable(vegtype(nsub,narea))
        end if

        if(ntype.eq.0)then
          wtabledep(nfac,nsub)=5000.
          do l=1,3
            wtblwt(l,nfac,nsub)=0
            wtblfr(l,nfac,nsub)=0
          end do
          return
        end if

      end if

c tie to month
      if(iwtable.eq.1)then
        wtabledep(nfac,nsub)=wtable(month,ntype)
      end if

c streamflow dependent value - option
c there will be different functions specified,
c and which function to be used for each hydro unit and soil type
      if(iwtable.eq.2)then
        nunit=nhydunit(narea)
        if(nunit.gt.0)then
          iw=iwtblstrm(ntype,nunit)
c MBC2026 S52 (notes/60): this guard reads iw.gt.1, but Slprm.inc sets
c parameter(nhunit2=1) and Init.f:765 rejects any function number above
c nhunit2, so iw can only ever be 0 or 1 -- the branch below has never
c executed in the model's history and iwtable=2 silently did nothing.
c Jonathan's call (S52): do NOT enable an untested path by relaxing the
c guard; make the unusable selection abort loudly instead. Latent: the deck
c ships iwtable=1.
          if(iw.le.1)then
            write(*,*)'iwtable=2 (streamflow-tied water table) is not '
     -      //'usable in this build: wtablestream is dimensioned '
     -      //'nhunit2=1, so iwtblstrm can only be 0 or 1 and the '
     -      //'iw.gt.1 lookup below can never be reached.'
            write(*,*)'soil type',ntype,' hydro unit',nunit,' iw',iw
            write(*,*)'use iwtable=1, or raise nhunit2 in Slprm.inc '
     -      //'and validate the streamflow-tied path before using it.'
            write(*,*)'stopping'
            stop 1
          end if
          if(iw.gt.1)then
            wtabledep(nfac,nsub)=alint(streamflwrtdt(nunit),
     -      wtablestream(1,1,iw),3)
          end if
        end if
      end if

      bot=0.
      do l=1,3
        if(l.eq.1)top=0.
        if(l.eq.2)top=dep1(nst)
        if(l.eq.3)top=hdep(nst)
        bot=bot+slthck(l,nst)

c water table is above this layer
        if(wtabledep(nfac,nsub).le.top)then
          wtblwt(l,nfac,nsub)=slthck(l,nst)*sm0(l,nst)-swatr(l,nf)
          wtblfr(l,nfac,nsub)=1.
          wtmm=slthck(l,nst)

c water table is in this layer
        elseif(wtabledep(nfac,nsub).gt.top.and.
     -         wtabledep(nfac,nsub).lt.bot)
     -    then
          wtmm=bot-wtabledep(nfac,nsub)
c saturated part of layer is only part of the total layer
          wsat=wtmm*sm0(l,nst)
c fraction of layer saturated
          wtblfr(l,nfac,nsub)=wtmm/slthck(l,nst)
c water table component is that part of saturated zone that is below saturation
          wtblwt(l,nfac,nsub)=wsat-wtblfr(l,nfac,nsub)*swatr(l,nf)

        else
          wtblwt(l,nfac,nsub)=0
          wtblfr(l,nfac,nsub)=0
          wtmm=0
        end if



      end do   

 
      return
      end
