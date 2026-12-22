      integer lgc_np,lgc_nst,lgc_nr,lgc_nk,lgc_na
c lgc_np pools and lgc_nst stock entries of the largest account (carbon: 11 plant
c pools x 3 groups, 11 soil, orphan), lgc_nr bracketed routines (numbered as in
c gen_lgc.R ROUTINES), lgc_nk hand-budget cells (the diagnostic cell + 3), lgc_na
c accounts. Arrays with a last index a are per account.
c lgc_dgl / lgc_dgf: bracket diagnostics of the step: 1 largest |pool residual|,
c 2 its routine, 3 its pool, 4 largest residual in units of the single-precision
c rounding of the numbers involved: 2**-24 x (the pool's size, as the sum of the
c magnitudes of its bins' values, lgc_vab / lgc_b0a, + the sum of |amounts|
c booked on it in the bracket, lgc_rab) + 2**-149 x conversion x weight for each
c booking on it (lgc_rfl), i.e. in half-spacings of single-precision numbers,
c which is 2**-24 x |x| for a normal number and the fixed 2**-150 for a
c subnormal one (|x| < 2**-126), 5 its routine, 6 its pool (lgccls, A-14b)
      parameter(lgc_np=23,lgc_nst=45,lgc_nr=22,lgc_nk=4,lgc_na=3)
      double precision lgc_h149
      parameter(lgc_h149=2.d0**(-149))
      double precision lgc_itl,lgc_itf,lgc_stl,lgc_stf,lgc_s0l,lgc_s0f,
     - lgc_bsl,lgc_bsf,lgc_brl,lgc_brf,lgc_dgl,lgc_dgf,lgc_ra,lgc_rab,
     - lgc_b0,lgc_rfl,lgc_vab,lgc_b0a,
     - lgc_wt,lgc_ww,lgc_sv,lgc_svn,lgc_t1,lgc_dvl,lgc_dvf,lgc_fbk
      common/lgcacc/lgc_itl(lgc_ni),lgc_itf(lgc_ni,3,lgc_nk),
     - lgc_stl(lgc_nst,lgc_na),lgc_stf(lgc_nst,3,lgc_nk,lgc_na),
     - lgc_s0l(lgc_np,lgc_na),lgc_s0f(lgc_np,3,lgc_nk,lgc_na),
     - lgc_bsl(lgc_np,lgc_na),lgc_bsf(lgc_np,3,lgc_nk,lgc_na),
     - lgc_brl(lgc_nr,lgc_na),lgc_brf(lgc_nr,3,lgc_nk,lgc_na),
     - lgc_dgl(6,lgc_na),lgc_dgf(6,3,lgc_nk,lgc_na),
     - lgc_ra(lgc_np,3,lgc_na),lgc_rab(lgc_np,3,lgc_na),
     - lgc_b0(lgc_np,3,lgc_na),lgc_wt,lgc_ww(3),
     - lgc_sv(11),lgc_svn(5),lgc_t1,lgc_dvl(lgc_np,lgc_na),
     - lgc_dvf(lgc_np,3,lgc_nk,lgc_na),lgc_fbk(ncellx),
     - lgc_rfl(lgc_np,3,lgc_na),lgc_vab(lgc_nst),
     - lgc_b0a(lgc_np,3,lgc_na)
      integer lgc_on,lgc_rt,lgc_ar,lgc_sb,lgc_fl,lgc_fki,lgc_ex,lgc_nfc,
     - lgc_fcel,lgc_step,lgc_nnan,lgc_nnani,lgc_nbad,lgc_nsv,lgc_aon,
     - lgc_wnf
      integer*2 lgc_foc
      common/lgcctl/lgc_on,lgc_rt(lgc_na),lgc_ar,lgc_sb,lgc_fl(3),
     - lgc_fki,lgc_ex(lgc_na),lgc_nfc,lgc_fcel(lgc_nk),lgc_step,
     - lgc_nnan(lgc_na),lgc_nnani(lgc_na),lgc_nbad(lgc_na),lgc_nsv,
     - lgc_aon(lgc_na),lgc_wnf,lgc_foc(ncellx)
c per-account guards of the hooks in the model sources (A-LGH part 2,
c notes/160): lgc_onc, lgc_onn, lgc_onw = lgc_aon(1), lgc_aon(2), lgc_aon(3)
c while the ledgers run, else 0; lgc_oncn = 1 if the carbon or the nitrogen
c account is on, else 0. Set by lgcini when it switches the ledgers on, cleared
c by lgcrst and lgcini. A hook tests the flag of the account(s) of the items it
c books (src/ledger_gen/README.md); the brackets (lgcopn, lgccls) and the step
c write (lgcstp) test lgc_on, as they serve every account that is on
      integer lgc_onc,lgc_onn,lgc_onw,lgc_oncn
      common/lgcaof/lgc_onc,lgc_onn,lgc_onw,lgc_oncn
c account layout (set by lgcacs, generated): file unit, pools, stock entries,
c plant pools, soil pools, orphan pool (0 none), node pool (0 none), active
c pools, the two subtotals' pool counts, first and last item code, the
c routines bracketed (lgc_rta, in BR_ column order) and as a mask (lgc_rm)
c MBC2026 C-5 (notes/210): and the row layout version written first in
c every row of the account's file (lgc_ver; ACCOUNTS ver in gen_lgc.R)
      integer lgc_unt,lgc_npa,lgc_nsta,lgc_npl,lgc_nso,lgc_nor,lgc_nnd,
     - lgc_nact,lgc_nta,lgc_ntb,lgc_ia1,lgc_ia2,lgc_nrta,lgc_rta,lgc_rm,
     - lgc_ver
      common/lgcacl/lgc_unt(lgc_na),lgc_npa(lgc_na),lgc_nsta(lgc_na),
     - lgc_npl(lgc_na),lgc_nso(lgc_na),lgc_nor(lgc_na),lgc_nnd(lgc_na),
     - lgc_nact(lgc_na),lgc_nta(lgc_na),lgc_ntb(lgc_na),lgc_ia1(lgc_na),
     - lgc_ia2(lgc_na),lgc_nrta(lgc_na),lgc_rta(lgc_nr,lgc_na),
     - lgc_rm(lgc_nr,lgc_na),lgc_ver(lgc_na)
      double precision lgc_cv,lgc_xc,lgc_ua
      integer lgc_isrc,lgc_idst,lgc_pw,lgc_ac
      common/lgcitm/lgc_cv(lgc_ni),lgc_xc(lgc_ni),lgc_ua(lgc_ni),
     - lgc_isrc(lgc_ni),lgc_idst(lgc_ni),lgc_pw(lgc_ni),lgc_ac(lgc_ni)
      character*12 lgc_nm
      character*1 lgc_kd
      common/lgcnam/lgc_nm(lgc_ni),lgc_kd(lgc_ni)
      real lgc_fsv
      common/lgcwfl/lgc_fsv(ncellx)
