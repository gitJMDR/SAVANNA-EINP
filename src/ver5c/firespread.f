      subroutine firespread(narea)
      include 'arraysiz.inc'
      include 'blockout.inc'
      include 'grdvar2.inc'
      include 'grdvar4.inc'
      include 'runcon.inc'
      include 'fuelmoist.inc'
      include 'flameht.inc'
      include 'fireprm.inc'

      include 'csom.inc'

      integer*2 ix(nrowx,ncolx)

      data ncyclemax/100/


c determine if there is an ignition using fuel moisture

      call fuelmoistall(narea,0)

c ignition rate is a function of ratio of fuel moisture to extinction moisture
c note ignition rate is the inverse of ignition interval
      ratio=fuelmoistcell/extinctm

c no fire if too moist
      if(ratio.ge.1.)return
c if insufficient fuel, no ignition
      if(fueltotcell.lt.100.)return

      rate=ignition_rate(month)*alint(ratio,effmoistig,3)
      if(narea.eq.688)then
c      write(39,*)'fire',month,mtime,narea,ratio,ignition_rate(month),
c     -fuelmoistcell,rate
      end if


c ignition rate is ignitions/week/km2
c convert to ignitions/week/gridcell
      rate=rate*cellsz
c convert rate to interval (weeks)
      b=1./(rate+1.e-6)
 
      x=rand(0)
 
c if working with huge grid cells large enough that spreading among cells will not occur
c sample from the number of fires per time step distribution
c eqn. 12 from Venevsky et al
c note can give fractions, eg. .2 fires per time step    
c but this can be multiplied by fire size to get fire area and fraction burned  
      if(ihugecells.eq.1)then 
        fnumdt=(-1./b)*alog(x)
        burndays=-burndays_avg*alog(x) 
        burnhrs=24.*burndays
        call fireresp(0,narea)
        firenumt=firenumt+fnumdt
        if(iblockout.eq.1)then
          do izb=1,nblk
            if(inblock(narea,izb).eq.1)firenumt_blk(izb)=
     -       firenumt_blk(izb)+fnumdt
          end do
        end if
        return
      end if

c if working at scale where need to spread among cells
c sample from the fire interval distribution (JOhnson and Gutsell)
c p is prob. of ignition per time step (week) per grid cell
c intfire is the interval since last fire for this cell (weeks)
      p=(1/b)*exp(-1./b)
      if(x.lt.p)then
        ifire=1
      else
        ifire=0
      end if

c if an ignition

      if(ifire.eq.1)then

        firenumt=firenumt+1
        if(iblockout.eq.1)then
          do izb=1,nblk
            if(inblock(narea,izb).eq.1)firenumt_blk(izb)=
     -       firenumt_blk(izb)+1
          end do
        end if

c calculate duration of whole fire stochastically
c burndaysavg is average burn days per fire
        x=rand(0)
        burndays=-burndays_avg*alog(x) 
        burnhrs=24.*burndays


         

c determine row and col of ignition cell
        nrstrt=nrcel(narea)
        ncstrt=nccel(narea)

        ix=0
        ix(nrstrt,ncstrt)=1

c if diagn cell, call fuel routine again for output
        if(narea.eq.nadiag(1))then
          call fuelmoistall(narea,1)
        end if

c burn ignition cell
        call fireresp(0,narea)

c use spread rate to calculate a time step in hours
c so about one iteration per cell
        dtfire=cellw/spreadratecell * 3600.


c spread to other cells- burn each cell

        nrmin=nrstrt
        nrmax=nrstrt
        ncmin=ncstrt
        ncmax=ncstrt

        ncycle=0
1       continue
        ncycle=ncycle+1

          if(ncycle.gt.ncyclemax)go to 2
        

          ncyclenext=ncycle+1

          nrmin1=nrow
          nrmax1=0
          ncmin1=ncol
          ncmax1=0

c recalculate the dt based on mean spread rate
          if(ncycle.gt.1.and.ncells.ge.1)then
            spreadrateavg=spreadrateavg/float(ncells)
            dtfire=cellw/spreadrateavg * 3600.
          end if

             
          spreadrateavg=0
          ncells=0

          do nr=nrmin,nrmax
          do nc=ncmin,ncmax

          narea0=idcel(nr,nc)
          if(nstp(1,narea0).gt.0)then


c propagating cell must not have burned in this fire
          if(ix(nr,nc).ge.1)then


c set propagating cell to flag for burned 
            if(ix(nr,nc).ne.ncyclenext)ix(nr,nc)=1

            nr1=nr-1
            nr2=nr+1
            nc1=nc-1
            nc2=nc+1

            if(nr1.lt.1)nr1=1
            if(nr2.gt.nrow)nr2=nrow
            if(nc1.lt.1)nc1=1
            if(nc2.gt.ncol)nc2=ncol

            do nrr=nr1,nr2
            do ncc=nc1,nc2

c candidate cell must be unburned in this fire             
            if(ix(nrr,ncc).eq.0)then

              nareaf=idcel(nrr,ncc)
              if(nareaf.gt.0)then
              if(nstp(1,nareaf).gt.0)then

c prob of spread is prop to fraction of propagating cell that burned
                psprd=burnpercell(narea0)/100.
 
c spread diagnally but at a slower rate
c .33 a number that produces roughly circular spreads, rather than square
c do not spread to a cell that has been burnt this cycle
                idiag=0
                id=abs(nrr-nr)+abs(ncc-nc)
                if(id.eq.2)idiag=1
                if(idiag.ge.1)then
                  psprd=psprd*.33
                end if

c spread to adjacent cells
c do not spread to a cell that has been burnt this cycle
                x=rand(0)
                if(x.lt.psprd)then
                  if(ix(nr,nc).ne.ncyclenext)
     -            ix(nrr,ncc)=ncyclenext
                end if

                if(ix(nrr,ncc).ge.1)then
                  nrmax1=max0(nrr,nrmax1)
                  nrmin1=min0(nrr,nrmin1)
                  ncmax1=max0(ncc,ncmax1)
                  ncmin1=min0(ncc,ncmin1)
                end if 

c new cell that could burn
                if(ix(nrr,ncc).ge.1)then
                  call fuelmoistall(nareaf,1)
                  ratio=fuelmoistcell/extinctm
                  if(ratio.lt.1.and.fueltotcell.gt.100)then
                    call fireresp(0,nareaf)
                    spreadrateavg=spreadrateavg+spreadratecell
                    ncells=ncells+1
                  end if
                end if

              end if

              end if

            end if
            end do
            end do

          end if
          end if
        end do
        end do 

        nrmin=nrmin1 
        nrmax=nrmax1 
        ncmin=ncmin1 
        ncmax=ncmax1   

        burnhrs=burnhrs-dtfire
        if(burnhrs.gt.0.)go to 1

2       continue

      end if

      return
      end