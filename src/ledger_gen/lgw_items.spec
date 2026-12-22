# A-14 water ledger item table (input to gen_lgc.R; ledger_w.out, notes/154).
# Same columns as lgc_items.spec: param  column_name  kind  src  dst  xc  cv  pw  g  | description
#   kind: T transfer (src->dst), D decrement (src), C increment (dst), U unbooked change (dst),
#         F facet move (dst, signed), X external flux (no pool), I information (no pool)
#   pools: 1 SW1 2 SW2 3 SW3 (swatr 1-3) 4 SNOW (snowat) 5 FLOWIN (flowinmm, lateral inflow in
#          transit) 6 SURF (the surface partition node: not a model variable, its stock is 0;
#          what enters it in water must leave it in swupdate within the same step)
#   xc: coefficient of the item in the external-flux sum used by MODEL
#   cv: w = model amount is mm (x 1)
#   pw: 0 = a depth on the facet, multiplied by the facet's cover and the sub-area cover (cvrfac x subcvr);
#       1 = already a depth over the cell, multiplied by nothing
# Family line:  FAMW param prefix   (one U column per stock pool 1-5, pre-weighted)
#
# --- snow (Water.f, Snow.f)
wsnf   W_SNOWF  C 0 4  1 w 0 0 | snowfall added to the snowpack (pptsnwdt, Water.f)
wints  W_INTS   D 4 0 -1 w 0 0 | snow intercepted and lost (snowint, Water.f; includes the redistributed snow)
wpsnw  W_PSNOW  I 0 0  0 w 0 0 | snowfall from the weather on the facet (pptsnwdt), whether or not the snow branch runs: W_PSNOW - W_SNOWF is snowfall never added
wsnrd  W_SNRD   I 0 0  0 w 0 0 | snow redistribution applied to the cell (snowred; it enters only the interception)
wmelt  W_MELT   T 4 6  0 w 0 0 | snowmelt to the surface (amelt, Snow.f)
wsnev  W_SNEV   D 4 0 -1 w 0 0 | snow evaporation (asnwevap, Snow.f)
wsnk   W_SNK    U 0 4  0 w 0 0 | clamp of the snowpack at 0 (Snow.f)
# --- surface partition (Water.f, swupdate)
wrain  W_RAIN   C 0 6  1 w 0 0 | rain (pptliqdt, Water.f)
wintr  W_INTR   D 6 0 -1 w 0 0 | rain intercepted and lost (rainint, Water.f)
wrnon  W_RUNON  C 0 6  1 w 0 0 | run-on from other sub-areas of the cell (arunon; 0 with one sub-area)
wfdel  W_FLDEL  T 5 6  0 w 0 0 | lateral inflow delivered from transit to the surface (flowinmm, Water.f)
wfkp   W_FLKEEP U 0 5  0 w 0 0 | transit water kept after its delivery: water does not clear flowinmm
wroff  W_ROFF   D 6 0 -1 w 0 0 | runoff leaving the cell (arunoff)
wdrnr  W_DRNR   D 6 0 -1 w 0 0 | water routed through the profile and out of its base in the storm routing (adrng 3); collected for rediswater
winf   W_INF1   T 6 1  0 w 0 0 | infiltration into layer 1 (awinfl, swupdate)
-      W_INF2   T 6 2  0 w 0 0 | infiltration into layer 2 (awinfl, swupdate)
-      W_INF3   T 6 3  0 w 0 0 | infiltration into layer 3 (awinfl, swupdate)
wpgap  W_PGAP   D 6 0  0 w 0 0 | surface water lost in the partition: apostrunwt - infiltration - routed drainage (M-227)
# --- soil water (swupdate, waterdiffuse.f, Svland.f, producer.f)
wtran  W_TRAN1  D 1 0 -1 w 0 0 | transpiration from layer 1 (tranl, swupdate)
-      W_TRAN2  D 2 0 -1 w 0 0 | transpiration from layer 2 (tranl, swupdate)
-      W_TRAN3  D 3 0 -1 w 0 0 | transpiration from layer 3 (tranl, swupdate)
wbsev  W_BSEV   D 1 0 -1 w 0 0 | bare-soil evaporation from layer 1 (bsevdm, swupdate)
wd12   W_D12    T 1 2  0 w 0 0 | drainage from layer 1 to layer 2 (drain, end of swupdate)
wd23   W_D23    T 2 3  0 w 0 0 | drainage from layer 2 to layer 3 (drain, end of swupdate)
wdrn3  W_DRN3   D 3 0 -1 w 0 0 | drainage out of layer 3 (drain, end of swupdate; to the base-flow pool)
wdif   W_DIF12  T 1 2  0 w 0 0 | diffusion from layer 1 to layer 2, signed (waterdiffuse.f)
-      W_DIF23  T 2 3  0 w 0 0 | diffusion from layer 2 to layer 3, signed (waterdiffuse.f)
wwta   W_WTA1   C 0 1  1 w 0 0 | water-table addition to layer 1 (Svland.f, first week of the month)
-      W_WTA2   C 0 2  1 w 0 0 | water-table addition to layer 2 (Svland.f, first week of the month)
-      W_WTA3   C 0 3  1 w 0 0 | water-table addition to layer 3 (Svland.f, first week of the month)
wwtup  W_WTUP   I 0 0  0 w 0 0 | transpiration supplied by the water table (wtblspp, producer.f): an input transpired in the same step, never in a pool
# --- lateral redistribution (rediswater.f), already depths over the cell
wfclr  W_FLCLR  U 0 5  0 w 1 0 | transit water discarded when rediswater overwrites flowinmm (negative)
wfnew  W_FLNEW  C 0 5  1 w 1 0 | lateral inflow set by rediswater from the hydrological unit's runoff bands
wfdrn  W_FLDRN  C 0 5  1 w 1 0 | lateral inflow added by rediswater from redistributed drainage (sink cells)
wrdvl  W_RDVOL  I 0 0  0 w 1 0 | landscape only: the band volumes rediswater distributes (flowinband + drninband), as mm over the simulated area
# --- cover change (woodycvr brackets, including the one inside fireresp; M-150)
FAMW wcov W_COV | cover change at a woodycvr bracket: stock x (cover after - cover before)
