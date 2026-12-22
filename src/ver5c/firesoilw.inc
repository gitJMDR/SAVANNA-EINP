c MBC2026 C-24 (notes/252): each cell's own soil water as this week's
c production reads it (swtravg: the mean of the soil water before and
c after the week's storm, Water.f) and water table (wtblwt, wtblfr) of
c soil layers 1-2, by facet, subarea and cell. Those three arrays have
c no cell index. The Svland.f cell loop copies them here after its
c water-table block, and fuelmoistall reads the copies in the fire
c step, which runs after the cell loop. Filled and read in the same
c week: not carried state.
      real firesw(2,nfacx,nsubx,ncellx),firewtw(2,nfacx,nsubx,ncellx),
     -firewtf(2,nfacx,nsubx,ncellx)
      common/firesoilw/firesw,firewtw,firewtf
