# A-14 nitrogen ledger item table (input to gen_lgc.R; ledger_n.out, notes/154).
# Same columns as lgc_items.spec: param  column_name  kind  src  dst  xc  cv  pw  g  | description
#   kind: T transfer (src->dst), D decrement (src), C increment (dst), U unbooked change (dst),
#         F facet move (dst, signed), X external flux (no pool), I information (no pool)
#   pools: 1 PN 2 DN 3 FSN 4 FTN 5 SBN (plant: plantn, dedn, flowerseedn, fruitn, seedbankn)
#          6 MIN1 7 MIN2 8 MIN3 (sminerl 1-3) 9 METN1 10 METN2 (smetabe) 11 STRN1 12 STRN2
#          (sstruce) 13 S1N1 14 S1N2 (ssom1e) 15 S2N (ssom2e) 16 S3N (ssom3e) 17 FBLN (sfbrwde)
#          18 CWLN 19 CRLN (scrswde 1, 2) 20 ORN (orphan account)
#   xc: coefficient of the item in the external-flux sum used by MODEL
#   cv: n = model amount is g N (x 1)
#   pw: 1 = amount is already weighted by sub-area cover (not multiplied again)
#   g:  1 = one column per functional group (_H herb, _S shrub, _T tree)
# Family lines as in lgc_items.spec (5 plant pools; FAMTS 19 pools), and
#   NPAIR <carbon family> <nitrogen family> <nitrogen PN pair or ->: the nitrogen family is
#   booked beside the carbon family by lgcdf at the same save-and-difference sites.
# Decomposition is booked "through the mineral pool": the donor's N released is a
# transfer donor -> mineral (_GM, gross mineralisation) and the N the receivers take is a
# transfer mineral -> receiver (_I, immobilisation); where the model's own mineral change
# differs from GM - I (declig), the difference is its own unbooked column (_K).
#
# --- plant uptake (pnuptake.f), by soil layer
nupt   N_UPT1   T 6 1  0 n 0 0 | plant uptake from mineral N, surface litter layer (not used by pnuptake, which takes layers 2-3)
-      N_UPT2   T 7 1  0 n 0 0 | plant uptake from mineral N, top soil layer (tnupl, pnuptake.f)
-      N_UPT3   T 8 1  0 n 0 0 | plant uptake from mineral N, lower soil layer (tnupl, pnuptake.f)
# --- plant N adjustments (PTMPVARS.F, excesspn.f)
nptmp  N_PTMP   U 0 1  0 n 0 0 | plant N reset to the mid-range N:biomass ratio when active biomass < 0.01 (PTMPVARS.F)
nexc   N_EXC    T 1 6  0 n 0 0 | excess plant N returned to surface mineral N (excesspn.f)
# --- nupdate (Nupdate.f): herbivory, urine, retranslocation, plant-internal, debits to litter
nrtl   N_RTL    D 1 0  0 n 0 0 | retranslocation loss: plant N removed with no destination (retranloss)
nhbl   N_HBL    D 1 0 -1 n 0 0 | herbivory: N eaten from the live plant (pltohb)
nhbd   N_HBD    D 2 0 -1 n 0 0 | herbivory: N eaten from standing dead (detohb)
nuri   N_URI    C 0 6  1 n 0 0 | urine N returned to surface mineral N (hbtomn)
nuvol  N_UVOL   D 6 0 -1 n 0 0 | urine N volatilised (uvol)
nfec   N_FEC    X 0 0  1 n 0 0 | faeces N returned to litter through partlitr (hbtofec)
nlde   N_LDE    T 1 2  0 n 0 0 | live plant N to standing dead (pltode)
npsd   N_PSD    T 1 3  0 n 0 0 | live plant N to flowers and seeds (pltosd)
ndpla  N_DPLA   D 1 0  0 n 0 0 | live plant N to above-ground litter, debit (pltoalt)
ndplb  N_DPLB   D 1 0  0 n 0 0 | live plant N to below-ground litter, debit (pltoblt)
ndsdl  N_DSDL   D 2 0  0 n 0 0 | standing dead N to litter, debit (detoalt)
ndfsl  N_DFSL   D 3 0  0 n 0 0 | flower and seed N to litter, debit (rptoalt)
ndsbl  N_DSBL   D 5 0  0 n 0 0 | seed bank N to litter, debit (sbtoalt)
ndftl  N_DFTL   D 4 0  0 n 0 0 | fruit N to litter, debit (frttoalt)
nfsft  N_FSFT   T 3 4  0 n 0 0 | flower and seed N to fruit (rptofruit)
nfssb  N_FSSB   T 3 5  0 n 0 0 | flower and seed N to the seed bank (rptosdbnk)
nfsk   N_FSK    U 0 3  0 n 0 0 | clamp of flower and seed N at 0 (Nupdate.f, M-211)
ndnr   N_DNR    T 2 6  0 n 0 0 | standing dead N above its maximum N:biomass ratio returned to surface mineral N
neq    N_EQ12   T 6 7  0 n 0 0 | mineral N equilibration between the surface litter layer and the top soil (signed)
nmgm   MIN_GROSS_M I 0 0 0 n 0 0 | the model's gross mineralisation diagnostic (grossmin 1 + 2, as nupdate reads it)
nmnm   MIN_NET_M I 0 0 0 n 0 0 | the model's net mineralisation diagnostic (tnetmin 1 + 2, summed into sumnmin)
# --- plant to litter credits (decomp.f): N as passed to partlitr, only when the carbon is positive
nlnfr  LN_FR    I 0 0  0 n 0 0 | fine-root litter N as passed to partlitr (dthnfr)
nlncn  LN_CN    I 0 0  0 n 0 0 | crown litter N as passed to partlitr (dthncrw; never debited, M-192)
nlnsd  LN_SD    I 0 0  0 n 0 0 | standing-dead litter N as passed to partlitr (fdnltn)
nlnlf  LN_LF    I 0 0  0 n 0 0 | leaf litter N as passed to partlitr (flnltn)
nlnfs  LN_FS    I 0 0  0 n 0 0 | flower and seed litter N as passed to partlitr (frnltn)
nlnft  LN_FT    I 0 0  0 n 0 0 | fruit litter N as passed to partlitr (ffnltn)
nlnsb  LN_SB    I 0 0  0 n 0 0 | seed-bank litter N as passed to partlitr (fsnltn)
nlnsk  LN_SKIP  I 0 0  0 n 0 0 | litter N of a flow whose carbon is not positive, so never passed to partlitr
nlnfw  LN_FW    C 0 17 0 n 0 0 | wood N to dead fine-branch N, credit (dthnfw)
nlncw  LN_CW    C 0 18 0 n 0 0 | coarse wood N to coarse wood litter N, credit (dthncw)
nlncr  LN_CR    C 0 19 0 n 0 0 | coarse root N to dead coarse-root N, credit (dthncr)
# --- partlitr (decomp.f): structural and metabolic N increments
nplst  PLN_STR1 C 0 11 0 n 0 0 | partlitr N credit to structural litter, surface (flwstrucn)
-      PLN_STR2 C 0 12 0 n 0 0 | partlitr N credit to structural litter, soil (flwstrucn)
nplmt  PLN_MET1 C 0 9  0 n 0 0 | partlitr N credit to metabolic litter, surface (flwmetabn)
-      PLN_MET2 C 0 10 0 n 0 0 | partlitr N credit to metabolic litter, soil (flwmetabn)
nzsdl  Z_SDLN   I 0 0  0 n 0 0 | standing dead N of a reset perennial sent to litter without being zeroed (Bupdate.f)
# --- seed rain, germination, woody establishment
nsrn   N_SRN    C 0 5  1 n 0 0 | exogenous seed rain N into the seed bank (Hrbshoot.f; not cover-weighted, M-107)
ngerm  N_GERM   T 5 1  0 n 0 0 | germination: seed bank N to live plant N (germn, Hrbshoot.f)
nwest  N_WEST1  D 6 0  0 n 0 0 | woody establishment N taken from mineral N, surface litter layer (wdyestabn.f)
-      N_WEST2  D 7 0  0 n 0 0 | woody establishment N taken from mineral N, top soil layer (wdyestabn.f)
-      N_WEST3  D 8 0  0 n 0 0 | woody establishment N taken from mineral N, lower soil layer (wdyestabn.f)
# --- decomposition, through the mineral pool (decomp.f, declig.f)
ndn1   DN1_GM1  T 13 6 0 n 0 0 | active organic N released (gross mineralisation), surface
-      DN1_I2_1 T 6 15 0 n 0 0 | mineral N into slow organic N with active organic decay, surface
-      DN1_I3_1 T 6 16 0 n 0 0 | mineral N into passive organic N with active organic decay, surface
-      DN1_GM2  T 14 7 0 n 0 0 | active organic N released (gross mineralisation), soil
-      DN1_I2_2 T 7 15 0 n 0 0 | mineral N into slow organic N with active organic decay, soil
-      DN1_I3_2 T 7 16 0 n 0 0 | mineral N into passive organic N with active organic decay, soil
ndm    DMN_GM1  T 9 6  0 n 0 0 | metabolic litter N released (gross mineralisation), surface
-      DMN_I1_1 T 6 13 0 n 0 0 | mineral N into active organic N with metabolic decay, surface
-      DMN_GM2  T 10 7 0 n 0 0 | metabolic litter N released (gross mineralisation), soil
-      DMN_I1_2 T 7 14 0 n 0 0 | mineral N into active organic N with metabolic decay, soil
ndt    DTN_GM1  T 11 6 0 n 0 0 | structural litter N released, surface (declig)
-      DTN_I1_1 T 6 13 0 n 0 0 | mineral N into active organic N with structural decay, surface
-      DTN_I2_1 T 6 15 0 n 0 0 | mineral N into slow organic N with structural decay, surface
-      DTN_K1   U 0 6  0 n 0 0 | declig's unbooked change of mineral N, structural surface: model change - (released - taken)
-      DTN_GM2  T 12 7 0 n 0 0 | structural litter N released, soil (declig)
-      DTN_I1_2 T 7 14 0 n 0 0 | mineral N into active organic N with structural decay, soil
-      DTN_I2_2 T 7 15 0 n 0 0 | mineral N into slow organic N with structural decay, soil
-      DTN_K2   U 0 7  0 n 0 0 | declig's unbooked change of mineral N, structural soil
-      DWN1_GM  T 17 6 0 n 0 0 | dead fine-branch N released (declig)
-      DWN1_I1  T 6 13 0 n 0 0 | mineral N into active organic N with fine-branch decay
-      DWN1_I2  T 6 15 0 n 0 0 | mineral N into slow organic N with fine-branch decay
-      DWN1_K   U 0 6  0 n 0 0 | declig's unbooked change of mineral N, fine branches
-      DWN2_GM  T 18 6 0 n 0 0 | coarse wood litter N released (declig)
-      DWN2_I1  T 6 13 0 n 0 0 | mineral N into active organic N with coarse wood decay
-      DWN2_I2  T 6 15 0 n 0 0 | mineral N into slow organic N with coarse wood decay
-      DWN2_K   U 0 6  0 n 0 0 | declig's unbooked change of mineral N, coarse wood
-      DWN3_GM  T 19 7 0 n 0 0 | dead coarse-root N released (declig)
-      DWN3_I1  T 7 14 0 n 0 0 | mineral N into active organic N with coarse-root decay
-      DWN3_I2  T 7 15 0 n 0 0 | mineral N into slow organic N with coarse-root decay
-      DWN3_K   U 0 7  0 n 0 0 | declig's unbooked change of mineral N, coarse roots
nd2    D2N_GM   T 15 7 0 n 0 0 | slow organic N released (gross mineralisation)
-      D2N_I1   T 7 14 0 n 0 0 | mineral N into active organic N with slow decay, soil
-      D2N_I3   T 7 16 0 n 0 0 | mineral N into passive organic N with slow decay
nd3    D3N_GM   T 16 7 0 n 0 0 | passive organic N released (gross mineralisation)
-      D3N_I1   T 7 14 0 n 0 0 | mineral N into active organic N with passive decay, soil
ninv   N_INV1   T 11 6 0 n 0 0 | invertebrate decay: structural litter N to mineral N, surface
-      N_INV2   T 12 7 0 n 0 0 | invertebrate decay: structural litter N to mineral N, soil
nmgl   MIN_GROSS_L I 0 0 0 n 0 0 | the ledger's gross mineralisation: sum of the _GM columns and N_INV
nmil   MIN_IMM_L I 0 0 0 n 0 0 | the ledger's immobilisation: sum of the _I columns
nmnl   MIN_NET_L I 0 0 0 n 0 0 | the ledger's net mineralisation: the decomposition's net change of mineral N (GM - I + K)
# --- gains and losses (decomp.f, nleach)
nvol   N_VOL1   D 6 0 -1 n 0 0 | volatilisation from mineral N, surface litter layer (volitn)
-      N_VOL2   D 7 0 -1 n 0 0 | volatilisation from mineral N, top soil layer (volitn)
nfix   N_FIX    C 0 7  1 n 0 0 | deposition and fixation into top-soil mineral N (fixnit, scaled by cvrloc)
nfxa   N_FIXA   I 0 0  0 n 0 0 | of which deposition (fixa x cvrloc)
nrun   N_RUNN   D 7 0 -1 n 0 0 | mineral N lost in runoff (runoffn)
nlch   N_LCH2   T 7 8  0 n 0 0 | leaching, top soil to lower soil layer (drnit 2, nleach)
-      N_LCH3   D 8 0 -1 n 0 0 | leaching out of the lower soil layer (drnit 3, nleach)
ndfn   DIFN_MIN1 F 0 6 0 n 0 0 | mineral N diffusion between facets, surface litter layer (diffusemin.f), signed per facet
-      DIFN_MIN2 F 0 7 0 n 0 0 | mineral N diffusion between facets, top soil layer (diffusemin.f), signed per facet
-      DIFN_MIN3 F 0 8 0 n 0 0 | mineral N diffusion between facets, lower soil layer (diffusemin.f), signed per facet
nfert  N_FERT   C 0 6  1 n 0 0 | fertiliser N (vegmgmt.f; off in the deck)
ncutp  N_CUTP   D 1 0 -1 n 0 0 | cutting: live plant N removed (vegmgmt.f; off in the deck)
ncutd  N_CUTD   D 2 0 -1 n 0 0 | cutting: standing dead N removed (vegmgmt.f; off in the deck)
# --- fire (Fireresp.f)
nfbm   FBN_MET1 D 9 0 -1 n 0 0 | fire: metabolic litter N burnt, surface
nfbs   FBN_STR1 D 11 0 -1 n 0 0 | fire: structural litter N burnt, surface
nfbf   FBN_FBL  D 17 0 -1 n 0 0 | fire: dead fine-branch N burnt
nfbc   FBN_CWL  D 18 0 -1 n 0 0 | fire: coarse wood litter N burnt
nfal   FASHN_L  C 0 6  1 n 0 0 | fire: ash N from burnt litter to surface mineral N
nfap   FASHN_P  C 0 6  1 n 0 0 | fire: ash N from burnt plants and standing dead to surface mineral N
nfcp   FCN_PL   D 1 0 -1 n 0 0 | fire: live plant N burnt (cmbsln; includes burnt seed N, never taken from flowerseedn)
nfcd   FCN_SD   D 2 0 -1 n 0 0 | fire: standing dead N burnt (cmbsdn)
nfsp   FSN_PL   D 1 0  0 n 0 0 | fire: live plant N killed to litter, debit (dthncw + dthnfw + flnltn + dthncr + dthnfr)
nfsc   FSN_CN   D 1 0  0 n 0 0 | fire: herb crown N killed to litter, debit (dthncrw)
nflfr  FLN_FR   I 0 0  0 n 0 0 | fire: fine-root litter N as passed to partlitr
nflcn  FLN_CN   I 0 0  0 n 0 0 | fire: crown litter N as passed to partlitr
nfllf  FLN_LF   I 0 0  0 n 0 0 | fire: leaf litter N as passed to partlitr
nflfs  FLN_FS   I 0 0  0 n 0 0 | fire: flower and seed litter N as passed to partlitr (flowerseedn never debited)
nflfw  FLN_FW   C 0 17 0 n 0 0 | fire: wood N to dead fine-branch N, credit
nflcr  FLN_CR   C 0 19 0 n 0 0 | fire: coarse root N to dead coarse-root N, credit
nflcw  FLN_CW   C 0 18 0 n 0 0 | fire: coarse wood N to coarse wood litter N, credit
nfknb  FKN_NB   U 0 1  0 n 0 0 | fire: plant N reset to the mid-range N:biomass ratio when out of bounds (M-210)
nfkdn  FKN_DN   U 0 2  0 n 0 0 | fire: floor of standing dead N at its pre-fire N:biomass ratio
# --- facet transfer (SMASSTR.F)
ntssd  TSN_SDD  D 2 0  0 n 0 0 | facet transfer: overstory standing dead N sent to the sink facet's litter, debit
ntssl  TSN_SDL  I 0 0  0 n 0 0 | facet transfer: the same, N as passed to partlitr
ntsor  TSN_ORPH C 0 20 0 n 0 0 | facet transfer: N moved into a bin with no plant type (negative: out of one)
# --- unbooked-change families (after - before, per plant N pool)
FAM nfk  KN  U | floors and zeroing in bupdate, N (Bupdate.f)
FAM nfz  ZN  U | reset of a perennial with almost no live biomass, N (Bupdate.f)
FAM nfe  EN  U | extinction zeroing in treepop, N (Treepop.f)
FAM nfns NSN U | new seedlings made by newplants, N
FAM nfnr NRN U | resprouts made by newplants, N (charged to nothing when there are no seedlings, M-154)
FAM nfnv NVN U | NDVI overwrite, N (off in the deck)
FAM nfo  ON  O | N orphaned when treepop removes a plant type slot
PN  npnk  KN  | KN family
PN  npnz  ZN  | ZN family
PN  npne  EN  | EN family
PN  npnns NSN | NSN family
PN  npnnr NRN | NRN family
PN  npnnv NVN | NVN family
FAMTS nfts TSN | facet transfer after fire, N (SMASSTR.F), signed per facet
NPAIR fmk  nfk  npnk
NPAIR fmz  nfz  npnz
NPAIR fme  nfe  npne
NPAIR fmns nfns npnns
NPAIR fmnr nfnr npnnr
NPAIR fmnv nfnv npnnv
