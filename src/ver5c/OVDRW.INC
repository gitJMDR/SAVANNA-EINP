c D-8 (print only): the shared-stock overdraw by plant type, written to
c overdraw.out (unit 153) once per weekly step by Svland.f after the cell
c loop. Nothing in the model reads these, so they change no result. Zeroed
c each week in Svland.f beside the D-4 sums. Grams over the park: each
c facet's g/m2 of subarea times aream2 = cellsz*subcvr(nsub,narea)*1.e6
c (the pools and herbr* are held per m2 of subarea: Bupdate.f debits herbr*
c straight from them, and Report.f/Sumsys.f weight them by subcvr only).
c   ovdg(q,k,nspt) double precision, pool k (1 green gbiom, 2 dead dedb,
c                  3 wood wood, 4 current annual growth cagw), plant type nspt:
c     q=1 rem  booked removal by all herds (herbr*, Bupdate.f)
c     q=2 exc  negative part of the pool right after its herbivory debit
c     q=3 flr  negative part of the pool right before the floor
c     q=4 flrh flr where that pool's removal is above zero
c     q=5 pre  removal beyond the pool as it stood before the debit, no
c              growth of the step added (only where that removal > 0)
c     q=6 wst  the herds' wastage of that pool (consume.f consrmv)
c   ovdn(m,k,nspt) integer counts of facets with: m=1 rem>0, 2 exc>0,
c                  3 flr>0, 4 pre>0
c   ovdnf(nspt)    facets in which plant type nspt was updated (denominator)
c Reading notes (numerical review): H-9 E2 removed Bupdate.f's death-flow
c cap dthfw=amin1(wood,dthfw), which had returned a negative wood to 0 before
c the floor read; for WOODY types flr_w is now the whole shortfall (browse and
c the death flows decomp.f had already booked) that the floor makes back, and
c exc_w its browse part. For woody types pre_w/exc_w include the browse
c of current annual growth herbrc, which pre_c/exc_c count too: do not add
c w and c. Counts have no threshold: read them with the gram sums.
      integer novq,novn
      parameter(novq=6,novn=4)
      double precision ovdg
      integer ovdn,ovdnf
      common/ovdrwc/ovdg(novq,4,nsptx),ovdn(novn,4,nsptx),ovdnf(nsptx)
