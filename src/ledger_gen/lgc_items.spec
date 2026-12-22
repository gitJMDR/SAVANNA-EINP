# A-13 carbon ledger item table (input to gen_lgc.R; ledger_c.out, notes/153).
# Columns: param  column_name  kind  src  dst  xc  cv  pw  g  | description
#   kind: T transfer (src->dst), D decrement (src), C increment (dst), U unbooked change (dst),
#         F facet move (dst, signed), X external flux (no pool), I information (no pool)
#   pools: 1 LF 2 ST 3 CW 4 FR 5 CR 6 CN 7 RS 8 SD 9 FS 10 FT 11 SB 12 MET1 13 MET2 14 STR1
#          15 STR2 16 SOM1_1 17 SOM1_2 18 SOM2 19 SOM3 20 FBL 21 CWL 22 CRL 23 OR (orphan)
#   xc: coefficient of the item in the external-flux sum used by MODEL
#   cv: b = model amount is biomass (x 0.4), c = model amount is carbon (x 1)
#   pw: 1 = amount is already weighted by sub-area cover (not multiplied again)
#   g:  1 = one column per functional group (_H herb, _S shrub, _T tree)
#   description: after the first |, plain text for the column dictionary (no #)
# Family lines:  FAM param prefix kind [xc]   (11 plant pools; kind U: dst=p; kind O: src=p dst=23;
#                xc, kind U only: the items' xc, default 0; NS is 1 from C-27, notes/258)
#                FAMTS param prefix      (22 pools, kind F, dst=p)
#                PN param prefix         (two I columns prefix_POS, prefix_NEG)
#
# --- photosynthate and growth (producer.f, Bupdate.f), by group
pnet   P_NET    X 0 0  1 b 0 1 | net daytime photosynthate (pstotdt, producer.f); for shrubs and trees, less the wood and coarse-root growth the canopy-cover brake and size-class caps refused and its growth respiration, taken as never fixed (M-116)
prm    P_RM     X 0 0 -1 b 0 1 | maintenance respiration (rmaint, producer.f)
prg    P_RG     X 0 0 -1 b 0 1 | growth respiration (rgrowth, producer.f); for shrubs and trees, on the growth kept after the canopy-cover brake and size-class caps (M-116)
pav    P_AV     I 0 0  0 b 0 1 | photosynthate left for growth (grt, producer.f); for shrubs and trees, less the growth the canopy-cover brake and size-class caps refused (M-116)
glf    G_LF     C 0 1  0 b 0 1 | growth into leaves (glfgr, Bupdate.f)
gst    G_ST     C 0 2  0 b 0 1 | growth into stems and live wood (wdgr, wdgrf, Bupdate.f)
gcw    G_CW     C 0 3  0 b 0 1 | growth into coarse wood (wdgrc, Bupdate.f)
gfr    G_FR     C 0 4  0 b 0 1 | growth into fine roots (rtgr, rtgrf, Bupdate.f)
gcr    G_CR     C 0 5  0 b 0 1 | growth into coarse roots (rtgrc, Bupdate.f)
gcn    G_CN     C 0 6  0 b 0 1 | growth into herb crowns (crgr, Bupdate.f)
grs    G_RS     C 0 7  0 b 0 1 | growth into reserves (rsvgr, Bupdate.f)
gfs    G_FS     C 0 9  0 b 0 1 | growth into flowers and seeds (seedgr, Bupdate.f)
rlf    R_LF     T 7 1  0 b 0 1 | reserves mobilised to leaves (grinrt, Bupdate.f)
rfr    R_FR     T 7 4  0 b 0 1 | reserves mobilised to fine roots (grinrtr, Bupdate.f)
ranpp  REP_ANPP I 0 0  0 b 1 1 | above-ground production as the model reports it (Svland.f)
rbnpp  REP_BNPP I 0 0  0 b 1 1 | below-ground production as the model reports it (Svland.f)
# --- plant-internal transfers (Bupdate.f, Hrbshoot.f)
slfsd  S_LFSD   T 1 8  0 b 0 0 | leaves to standing dead (flbdb, Bupdate.f)
sstsd  S_STSD   T 2 8  0 b 0 0 | herb stems to standing dead (fwbdb, Bupdate.f)
ffsft  F_FSFT   T 9 10 0 b 0 0 | flowers and seeds to fruit (frbfruit, Bupdate.f)
ffssb  F_FSSB   T 9 11 0 b 0 0 | flowers and seeds to the seed bank (frbseed, Bupdate.f)
gelf   GE_LF    T 11 1 0 b 0 0 | germination, seed bank to leaves (shnew, Hrbshoot.f)
gefr   GE_FR    T 11 4 0 b 0 0 | germination, seed bank to fine roots (rtnew, Hrbshoot.f)
gecn   GE_CN    T 11 6 0 b 0 0 | germination, seed bank to crowns (crnew, Hrbshoot.f)
# --- herbivory (Bupdate.f debits; consume.f intake; Nupdate.f faeces)
hlf    H_LF     D 1 0  0 b 0 0 | herbivory debit from leaves (herbrg, Bupdate.f)
hsd    H_SD     D 8 0  0 b 0 0 | herbivory debit from standing dead (herbrd, Bupdate.f)
hst    H_ST     D 2 0  0 b 0 0 | herbivory debit from stems (herbrw, Bupdate.f)
hcag   H_CAG    D 2 0  0 b 0 0 | herbivory debit of current annual growth (herbrc, Bupdate.f)
hint   H_INT    X 0 0 -1 b 0 0 | intake by the herbivores (consume.f consrmv)
fec    FEC      X 0 0  1 c 0 0 | faeces carbon returned to litter (Nupdate.f)
# --- plant -> litter: debits in Bupdate.f (biomass), credits in decomp.f (carbon as passed)
dlf    D_LF     D 1 0  0 b 0 0 | leaves to litter, debit (flbltb, Bupdate.f)
dsd    D_SD     D 8 0  0 b 0 0 | standing dead to litter, debit (fdbltb, Bupdate.f)
dfr    D_FR     D 4 0  0 b 0 0 | fine roots to litter, debit (dthfr, Bupdate.f)
dcn    D_CN     D 6 0  0 b 0 0 | crowns to litter, debit (dthcrw, Bupdate.f)
dst    D_ST     D 2 0  0 b 0 0 | wood to litter, debit (dthfw, Bupdate.f)
dcw    D_CW     D 3 0  0 b 0 0 | coarse wood to litter, debit (dthcw, Bupdate.f)
dcr    D_CR     D 5 0  0 b 0 0 | coarse roots to litter, debit (dthcr, Bupdate.f)
dfs    D_FS     D 9 0  0 b 0 0 | flowers and seeds to litter, debit (frbltb, Bupdate.f)
dft    D_FT     D 10 0 0 b 0 0 | fruit to litter, debit (ffbltb, Bupdate.f)
dsb    D_SB     D 11 0 0 b 0 0 | seed bank to litter, debit (fsbltb, Bupdate.f)
llf    L_LF     I 0 0  0 c 0 0 | leaf litter carbon as passed to partlitr (decomp.f)
lsd    L_SD     I 0 0  0 c 0 0 | standing-dead litter carbon as passed to partlitr (decomp.f)
lfr    L_FR     I 0 0  0 c 0 0 | fine-root litter carbon as passed to partlitr (decomp.f)
lcn    L_CN     I 0 0  0 c 0 0 | crown litter carbon as passed to partlitr (decomp.f)
lfs    L_FS     I 0 0  0 c 0 0 | flower and seed litter carbon as passed to partlitr (decomp.f)
lft    L_FT     I 0 0  0 c 0 0 | fruit litter carbon as passed to partlitr (decomp.f)
lsb    L_SB     I 0 0  0 c 0 0 | seed-bank litter carbon as passed to partlitr (decomp.f)
lfw    L_FW     C 0 20 0 c 0 0 | wood to dead fine branches, credit (decomp.f, x 0.4 of biomass)
lcw    L_CW     C 0 21 0 c 0 0 | coarse wood to coarse wood litter, credit (decomp.f, x 0.4)
lcr    L_CR     C 0 22 0 c 0 0 | coarse roots to dead coarse roots, credit (decomp.f, x 0.4)
# --- partlitr (decomp.f): structural and metabolic increments, clamp
plstr  PL_STR1  C 0 14 0 c 0 0 | partlitr credit to structural litter, surface
-      PL_STR2  C 0 15 0 c 0 0 | partlitr credit to structural litter, soil
plmet  PL_MET1  C 0 12 0 c 0 0 | partlitr credit to metabolic litter, surface
-      PL_MET2  C 0 13 0 c 0 0 | partlitr credit to metabolic litter, soil
plk    PL_K1    U 0 14 0 c 0 0 | partlitr clamp of structural litter at 0, surface
-      PL_K2    U 0 15 0 c 0 0 | partlitr clamp of structural litter at 0, soil
# --- excess reserves (Bupdate.f:127-133, M-198)
xrsd   XRS_D    D 7 0  0 b 0 0 | excess reserves, debit (excessb, Bupdate.f, M-198)
xrsc   XRS_C    C 0 13 0 c 0 0 | excess reserves, credit to metabolic litter as the model makes it, in carbon (excessc, Bupdate.f, M-198, C-5)
# --- reset dead to litter, seed rain, suckering charge
zsdl   Z_SDL    I 0 0  0 c 0 0 | standing dead of a reset perennial sent to litter without being zeroed (Bupdate.f)
srsb   SR_SB    C 0 11 1 b 0 0 | exogenous seed rain into the seed bank (Hrbshoot.f)
crsv   C_RSV    D 7 0  0 b 0 0 | suckering charge to reserves as applied (Fireresp.f)
crsvq  C_RSVREQ I 0 0  0 b 0 0 | suckering charge to reserves as requested (Fireresp.f)
# --- decomposition (decomp.f, declig.f), carbon
ds1    DS1_OUT1 D 16 0 0 c 0 0 | active organic matter decomposed, surface
-      DS1_S2_1 C 0 18 0 c 0 0 | active organic matter to slow, surface
-      DS1_S3_1 C 0 19 0 c 0 0 | active organic matter to passive, surface
-      DS1_CO2_1 X 0 0 -1 c 0 0 | active organic matter respired, surface
-      DS1_OUT2 D 17 0 0 c 0 0 | active organic matter decomposed, soil
-      DS1_S2_2 C 0 18 0 c 0 0 | active organic matter to slow, soil
-      DS1_S3_2 C 0 19 0 c 0 0 | active organic matter to passive, soil
-      DS1_CO2_2 X 0 0 -1 c 0 0 | active organic matter respired, soil
dm     DM_OUT1  D 12 0 0 c 0 0 | metabolic litter decomposed, surface
-      DM_S1_1  C 0 16 0 c 0 0 | metabolic litter to active organic matter, surface
-      DM_CO2_1 X 0 0 -1 c 0 0 | metabolic litter respired, surface
-      DM_OUT2  D 13 0 0 c 0 0 | metabolic litter decomposed, soil
-      DM_S1_2  C 0 17 0 c 0 0 | metabolic litter to active organic matter, soil
-      DM_CO2_2 X 0 0 -1 c 0 0 | metabolic litter respired, soil
dlg    DT_OUT1  D 14 0 0 c 0 0 | structural litter decomposed, surface (declig)
-      DT_S1_1  C 0 16 0 c 0 0 | structural litter to active organic matter, surface
-      DT_S2_1  C 0 18 0 c 0 0 | structural litter to slow organic matter, surface
-      DT_CO2_1 X 0 0 -1 c 0 0 | structural litter respired, surface
-      DT_OUT2  D 15 0 0 c 0 0 | structural litter decomposed, soil (declig)
-      DT_S1_2  C 0 17 0 c 0 0 | structural litter to active organic matter, soil
-      DT_S2_2  C 0 18 0 c 0 0 | structural litter to slow organic matter, soil
-      DT_CO2_2 X 0 0 -1 c 0 0 | structural litter respired, soil
-      DW1_OUT  D 20 0 0 c 0 0 | dead fine branches decomposed (declig)
-      DW1_S1   C 0 16 0 c 0 0 | dead fine branches to active organic matter
-      DW1_S2   C 0 18 0 c 0 0 | dead fine branches to slow organic matter
-      DW1_CO2  X 0 0 -1 c 0 0 | dead fine branches respired
-      DW2_OUT  D 21 0 0 c 0 0 | coarse wood litter decomposed (declig)
-      DW2_S1   C 0 16 0 c 0 0 | coarse wood litter to active organic matter
-      DW2_S2   C 0 18 0 c 0 0 | coarse wood litter to slow organic matter
-      DW2_CO2  X 0 0 -1 c 0 0 | coarse wood litter respired
-      DW3_OUT  D 22 0 0 c 0 0 | dead coarse roots decomposed (declig)
-      DW3_S1   C 0 17 0 c 0 0 | dead coarse roots to active organic matter, soil
-      DW3_S2   C 0 18 0 c 0 0 | dead coarse roots to slow organic matter
-      DW3_CO2  X 0 0 -1 c 0 0 | dead coarse roots respired
d2     D2_OUT   D 18 0 0 c 0 0 | slow organic matter decomposed
-      D2_S1    C 0 17 0 c 0 0 | slow organic matter to active, soil
-      D2_S3    C 0 19 0 c 0 0 | slow organic matter to passive
-      D2_CO2   X 0 0 -1 c 0 0 | slow organic matter respired
d3     D3_OUT   D 19 0 0 c 0 0 | passive organic matter decomposed
-      D3_S1    C 0 17 0 c 0 0 | passive organic matter to active, soil
-      D3_CO2   X 0 0 -1 c 0 0 | passive organic matter respired
inv    INV1     D 14 0 -1 c 0 0 | invertebrate decay of structural litter, surface; respired (M-200, C-5)
-      INV2     D 15 0 -1 c 0 0 | invertebrate decay of structural litter, soil; respired (M-200, C-5)
# --- fire (Fireresp.f)
fbm    FB_MET1  D 12 0 -1 c 0 0 | fire: metabolic litter burnt, surface
fbs    FB_STR1  D 14 0 -1 c 0 0 | fire: structural litter burnt, surface
fbf    FB_FBL   D 20 0 -1 c 0 0 | fire: dead fine branches burnt
fbc    FB_CWL   D 21 0 -1 c 0 0 | fire: coarse wood litter burnt
fclf   FC_LF    D 1 0 -1 b 0 0 | fire: leaves burnt as subtracted (gloss)
fcst   FC_ST    D 2 0 -1 b 0 0 | fire: wood burnt as subtracted (wlossf)
fccw   FC_CW    D 3 0 -1 b 0 0 | fire: coarse wood burnt as subtracted (wlossc)
fcsd   FC_SD    D 8 0 -1 b 0 0 | fire: standing dead burnt as subtracted (dloss)
fslf   FS_LF    D 1 0  0 b 0 0 | fire: leaves scorched to litter, debit
fsst   FS_ST    D 2 0  0 b 0 0 | fire: wood killed to litter, debit
fscw   FS_CW    D 3 0  0 b 0 0 | fire: coarse wood killed to litter, debit
fsfr   FS_FR    D 4 0  0 b 0 0 | fire: fine roots killed to litter, debit
fscr   FS_CR    D 5 0  0 b 0 0 | fire: coarse roots killed to litter, debit
fscn   FS_CN    D 6 0  0 b 0 0 | fire: crowns killed to litter, debit
frrs   FR_RS    D 7 0  0 b 0 0 | fire: dead reserves, debit; goes nowhere
fllf   FL_LF    I 0 0  0 c 0 0 | fire: leaf litter carbon as passed to partlitr
flfr   FL_FR    I 0 0  0 c 0 0 | fire: fine-root litter carbon as passed to partlitr
flcn   FL_CN    I 0 0  0 c 0 0 | fire: crown litter carbon as passed to partlitr
flfs   FL_FS    I 0 0  0 c 0 0 | fire: flower and seed litter carbon as passed to partlitr
flfw   FL_FW    C 0 20 0 c 0 0 | fire: wood to dead fine branches, credit (x 0.4)
flcw   FL_CW    C 0 21 0 c 0 0 | fire: coarse wood to coarse wood litter, credit (x 0.4)
flcr   FL_CR    C 0 22 0 c 0 0 | fire: coarse roots to dead coarse roots, credit (x 0.4)
fash   FASH     C 0 14 1 c 0 0 | fire: ash carbon returned to structural litter
fcint  FC_INT   I 0 0  0 b 0 0 | fire: combustion each species should have lost (M-163)
fsslo  FS_SLOSS I 0 0  0 b 0 0 | fire: flowers and seeds burnt but never subtracted (sloss)
# --- facet transfer (SMASSTR.F)
tssdd  TS_SDD   D 8 0  0 b 0 0 | facet transfer: overstory standing dead sent to the sink facet's litter, debit
tssdl  TS_SDL   I 0 0  0 c 0 0 | facet transfer: the same, carbon as passed to partlitr
tsor   TS_ORPH  C 0 23 0 b 0 0 | facet transfer: mass moved into a bin with no plant type (negative: out of one)
# --- cutting (vegmgmt.f; off in the deck)
cutlf  CUT_LF   D 1 0 -1 b 0 0 | cutting: leaves removed (vegmgmt.f)
cutsd  CUT_SD   D 8 0 -1 b 0 0 | cutting: standing dead removed (vegmgmt.f)
cutst  CUT_ST   D 2 0 -1 b 0 0 | cutting: stems removed (vegmgmt.f)
# --- unbooked-change families (after - before, per plant pool)
FAM fmk  K  U | floors and zeroing in bupdate (Bupdate.f)
FAM fmz  Z  U | reset of a perennial with almost no live biomass (Bupdate.f)
FAM fme  E  U | extinction zeroing in treepop (Treepop.f)
FAM fmns NS U 1 | new seedlings made by newplants
FAM fmnr NR U | resprouts made by newplants
FAM fmfk FK U | fire clamps at zero (Fireresp.f)
FAM fmnv NV U | NDVI overwrite (ndviread; off in the deck)
FAM fmo  O  O | mass orphaned when treepop removes a plant type slot
PN  pnk  K  | K family
PN  pnz  Z  | Z family
PN  pne  E  | E family
PN  pnns NS | NS family
PN  pnnr NR | NR family
PN  pnnv NV | NV family
FAMTS fmts TS | facet transfer after fire (SMASSTR.F), signed per facet
