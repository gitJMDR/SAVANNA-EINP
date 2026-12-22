      subroutine vegrept
      include 'arraysiz.inc'
      include 'faccum.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'runcon.inc'
      include 'plprm.inc'
      include 'species.inc'
      include 'sppmix.inc'
      include 'names.inc'
      include 'Vegattr.inc'
      dimension ncellv(nsubx,nvegx)
c D-107 (S51): these four are indexed by nspt (plant TYPE) at :91-94 and read
c 1..nptyp at :101, but were dimensioned nsppx (=12, plant BINS) while nptyp is
c 15 in the EINP deck -- an out-of-bounds read of 3 elements per array whenever
c ivegacc=3. nsptx is the bound that matches the index.
      dimension cellanpp(nsptx),cellbnpp(nsptx),cellwuse(nsptx),
     -cellcons(nsptx)

c report vegetation type output to the diagrpt.out file
c ivegacc=1 - report npp and water balance by veg type, for each facet, species
c         2 - report npp, wue by veg type and facet all on one line per facet/spp
c         3 - report npp, offtake at cell level, not by facet, on one line per spp
c
c find number of cells per veg type
      ncellv=0
      do narea=1,nareat
        if(nstp(1,narea).ne.0)then
          do nsub=1,nsubar
            nveg=vegtype(nsub,narea)
            if(nveg.gt.0)then
              ncellv(nsub,nveg)=ncellv(nsub,nveg)+1
            end if
          end do
        end if
      end do  

      if(ivegacc.eq.1)then
        write(11,103)nyear,month
103     format('Year ',i4,'  Month ',i3)
      end if
c

      do 1 nsub=1,nsubar
        do 3 nveg=1,nvegtype
          if(ivegacc.eq.1)then
            write(11,104)nveg
104         format('Veg. Type ',i3)
          end if
          if(ncellv(nsub,nveg).gt.0)then
            cells=float(ncellv(nsub,nveg))

            cellanpp=0.
            cellbnpp=0.
            cellwuse=0.
            cellcons=0.

            do 4 nfac=1,nfacet
              if(ivegacc.eq.1)then
                write(11,110)
110             format(10x,'Sub Fac  Ncells Ppt     Bsev   Runoff',
     -          '  Drain')
                write(11,100)nsub,nfac,ncellv(nsub,nveg),
     -          fppt(nsub,nfac,nveg)/cells,
     -          fbsev(nsub,nfac,nveg)/cells,frun(nsub,nfac,nveg)/cells,
     -          fdrn(nsub,nfac,nveg)/cells
100             format(10x,2(i2,2x),1x,i4,2x,3(f6.1,2x),f6.2)
              end if
              if(ivegacc.eq.1)then
                write(11,111)
111             format(18x,'Species   nspt  nsp   ANPP    BNPP    TNPP
     -  WUE')
              end if
c
c
              do 5 nsp=1,nspmx
c MBC2026 (notes/63 7.2): nspt=nsp hard-coded bin == type. plfile.prm has
c nspmx=12 bins but nptyp=15 types, so the `nspt` column and the plname(nspt)
c label named the wrong species wherever a deck's bins do not line up with its
c types, and under ivegacc=3 the cell* accumulators were written by BIN number
c (:95-98) but read by TYPE (:105). D-107 fixed the array BOUND; this is the
c index semantics. The bin->type map is plantspp(nsp,nfac,nveg) -- keyed on
c exactly the loop variables already in hand -- which is what Hbinit.f:118/123
c and trninit.f:184/202 use to build nspec.
c
c EXACT ONLY WHILE itreecovtypemap=0: trninit.f:187-191 can override the map per
c CELL from treecovspp(nsp,ntreecov), and under that option no single nspt is
c correct for a (bin,facet,vegtype) aggregate at all. All four mapprm*.prm ship 0.
c
c Latent: Svland.f:1683 calls vegrept only if ivegacc>=1, and simcon.prm ships
c ivegacc=0, so this is byte-identical on the shipped deck.
                nspt=plantspp(nsp,nfac,nveg)
                anpp=fsnpp(nsp,nsub,nfac,nveg)/cells
                bnpp=fbnpp(nsp,nsub,nfac,nveg)/cells
                tnpp=anpp+bnpp
                wtruse=fsptran(nsp,nsub,nfac,nveg)/cells
                wuef=tnpp/(wtruse+1.e-6)
                tcons=fcons(nsp,nsub,nfac,nveg)/cells
c MBC2026 (notes/63 7.2): an empty bin maps to type 0; guard so it can never
c reach plname(0) or cellanpp(0). Belt-and-braces -- an empty bin should carry
c no NPP -- but the old nspt=nsp could not produce 0 and this can.
                if(tnpp.gt.0..and.nspt.gt.0)then
                  if(ivegacc.eq.1)then
                    write(11,101)plname(nspt),nspt,nsp,
     -              anpp,bnpp,tnpp,wuef
101                 format(20x,a6,2x,i3,2x,i3,2x,3(f6.1,2x),f5.2)
                  else if(ivegacc.eq.2)then
                    write(11,200)nyear,month,nveg,nsub,nfac,
     -              nsp,nspt,tnpp,wuef
200                 format(i4,',',6(i2,','),f6.1,',',f5.2)
c                 scale up to cell level, subarea level values have been
c                 multiplied by subarea covers in accum
                  else if(ivegacc.eq.3)then
                    cellanpp(nspt)=cellanpp(nspt)+anpp
                    cellbnpp(nspt)=cellbnpp(nspt)+bnpp
                    cellwuse(nspt)=cellwuse(nspt)+wtruse
                    cellcons(nspt)=cellcons(nspt)+tcons
                  end if
                end if
5             continue
4           continue

            if(ivegacc.eq.3)then
              do 50 nspt=1,nptyp
                wuef=(cellanpp(nspt)+cellbnpp(nspt))/cellwuse(nspt)
                write(11,500)nyear,nveg,nspt,cellanpp(nspt),
     -          cellbnpp(nspt),cellcons(nspt),cellwuse(nspt),wuef
500                 format(i4,',',2(i2,','),4(f6.1,','),f5.2)
50            continue
            end if

          end if
3       continue

1     continue

      return
      end

