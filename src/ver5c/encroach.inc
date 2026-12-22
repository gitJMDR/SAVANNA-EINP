c ---------------------------------------------------------------------------
c encroach.inc  --  gated woody clonal-spread ("encroachment") engine
c   (notes/34, notes/36; decision D-53).
c
c SAVANNA establishes woody plants in a cell only in proportion to the trees
c ALREADY in that cell (Wdestab.f), with no propagule pressure between cells, so
c a treeless grassland cell can never be colonised.  This adds a gated lateral
c clonal-spread term: a cell's tree establishment gets a contribution from the
c tree canopy cover of its 8 neighbouring cells (the previous-timestep snapshot
c trcv0, so the term is independent of cell-iteration order), letting aspen creep
c into open grassland from grove edges.
c
c   iencroach   member of the /simcon/ namelist.  0 (default) => the term is
c               never evaluated and the run is byte-identical to legacy.
c   dispfac     clonal-spread RATE (member of /simcon/).  For each tree species,
c               Wdestab.f adds to that cell's per-timestep establishment:
c                 estab += dispfac * (SUM over the 8 neighbour cells of their
c                                     tree canopy cover trcv0) * eff
c               where eff is the local establishment suitability
c               ( ewatr*etemp*min(eherb, ewlai, ewcv) : water, temperature, and
c               the min of herb-competition / woody-LAI shade / woody-cover space).
c               estab is in PLANTS/KM2, so dispfac has units of
c               plants km-2 per unit summed-neighbour-cover per unit suitability.
c               dispfac=0 => term off.  New plants enter size class 1 via the
c               normal wdyestabn pathway; dispfac is CALIBRATED to the observed
c               grassland->woody encroachment rate (notes/36; ~3-5 percentage-
c               points woody cover per decade for EINP).
c   trcv0       start-of-timestep snapshot of trcancvr (tree canopy cover per
c               subarea x cell), filled in svland when iencroach=1.
c
c   dispfacsh   D-157 (notes/105 Layer B): the SHRUB analogue of dispfac.  Same
c               form, same units, but the term fires on shrub species
c               (nwdysp=1) on the SHRUB FACET (nfac=3) and reads shcv0.  Real
c               EINP encroachment goes grassland -> shrub -> aspen; without this
c               the model has no shrub phase at all (D-156).
c               ⚠️ dispfacsh ALSO GATES the shrub half of the D-155 slot
c               persistence in Treepop.f -- see below.  dispfacsh=0 (the
c               default, and what an older deck supplies by omission) => the
c               whole of Layer B is a byte-exact no-op.
c   shcv0       start-of-timestep snapshot of shcancvr, the shrub-FACET canopy
c               cover (Woodycvr.f:83 accumulates it from nfac=3 only; the
c               understory-shrub pool is the separate ushcancvr and is
c               deliberately NOT a source here -- mixing the two would put the
c               term straight into the browse layer that D-35/D-91 calibrate).
c
c ⚠️ CORRECTED S71 (D-155).  This header used to assert: "the aspen species slot
c is already registered on the tree facet of grassland cells (trninit sets nspec
c from the veg-type composition regardless of cover), so tnum=0 cells still
c iterate it."  THE FIRST HALF IS TRUE AND THE CONCLUSION WAS FALSE.  trninit.f
c:202 does grant the slot cover-independently, but Treepop.f:147 then DELETED it
c in month 1 for exactly those tnum=0 cells (tpop <= 1 => extinct), and nothing
c re-grants a slot at runtime -- so Wdestab.f:44's if(nspt.ne.0) skipped the cell
c forever and the term below could never colonise open ground, on any map, at any
c resolution, from v6.0.7 until the D-155 fix.  The same false assumption is
c written down in Wdestab.f:120-124 and notes/36; all three are now corrected.
c Slot persistence is what makes this engine reachable: TREE slots survive
c unconditionally (D-155), SHRUB slots survive only when dispfacsh>0 (D-157).
c
c   dispfacsp   D-164 (notes/111): PER-SPECIES MULTIPLIER on the clonal-spread
c               anchor rate, indexed by PLANT TYPE (1..nsptx), member of
c               /simcon/.  ONE array serves BOTH terms, because a species is
c               either a tree or a shrub and never both (nwdysp is fixed per
c               species in its pl--.prm):
c                   nwdysp=2 (tree)  -> multiplies dispfac
c                   nwdysp=1 (shrub) -> multiplies dispfacsh
c               Herbaceous types (nwdysp=0) never reach either term, so their
c               entries are inert; they are still defaulted to 1 so the array
c               reads uniformly.
c
c               WHY THIS EXISTS.  Before D-164 the rate was a single scalar
c               applied to every tree species, so the value fitted for ASPEN
c               (dispfac=18000, notes/107 sec 4j -- root suckering, where every
c               sucker arrives as an established ramet) also drove BLACK SPRUCE,
c               which popspruce.prm gives sckrt=0 because it does not resprout
c               at all and spreads only by seed and marginal layering.  Measured
c               consequence (notes/111): after the D-155 slot fix, spruce
c               established on the 1355 rich-fen cells the AVI cover raster maps
c               as having ZERO tree cover, roughly doubling woody biomass on the
c               C1 wet-meadow block and taking that gate from passing to
c               failing.
c
c               ⚠️ THE COUPLING IS DELIBERATE AND IS THE POINT (Jonathan's call,
c               S74).  dispfac/dispfacsh remain the ANCHOR rates and the
c               multipliers are RATIOS to them, so re-fitting an anchor rescales
c               every species and PRESERVES the ecological relationship.  The
c               alternative -- independent absolute per-species rates -- would
c               let a future anchor re-fit leave the other species at stale
c               values with nothing in the deck recording that they were ever
c               related, which is the silent drift that produced D-164.
c               dispfacsp=1 for all types => the arithmetic is EXACTLY the
c               pre-D-164 expression (x*1.0 == x in IEEE-754, and gfortran does
c               not reassociate FP without -ffast-math, which this project
c               forbids), so the off-state is byte-identical BY CONSTRUCTION.
c               A deck that does not mention dispfacsp gets 1 from Init.f and is
c               unchanged -- note this is why the parameter is a MULTIPLIER and
c               not a redefinition of dispfac itself: dispfac is a namelist
c               scalar, so making IT the array would make an existing deck's
c               `dispfac = 18000` assign element 1 (grass, not a woody type) and
c               SILENTLY switch the whole engine off.
c               ⚠️ It also gates shrub slot persistence per species in
c               Treepop.f, alongside dispfacsh -- a shrub whose multiplier is 0
c               has no clonal-spread term and therefore no reason to hold a slot.
c
c Included by Init.f (namelist vars), svland.f (snapshots), Wdestab.f (the terms)
c and Treepop.f (the dispfacsh gate on shrub slot persistence).
c Integers and reals in separate commons (avoid mixed-type alignment).
c ⓘ dispfacsp is APPENDED to /encroachr/, never inserted, so no existing member
c changes offset.  nsptx comes from arraysiz.inc, which every file including
c this one already includes first.
c ---------------------------------------------------------------------------
      integer iencroach
      common /encroachi/ iencroach

      real dispfac,trcv0(nsubx,ncellx)
      real dispfacsh,shcv0(nsubx,ncellx)
      real dispfacsp(nsptx)
      common /encroachr/ dispfac,trcv0,dispfacsh,shcv0,dispfacsp
