c ---------------------------------------------------------------------------
c burden.inc  --  gated "burden" engine state (notes/27 sec 9, decision D-49).
c Un-modeled extra-mortality / reduced-fecundity (disease/parasite/predation,
c e.g. giant liver fluke on moose; also a forage-artifact stand-in) applied to
c specified herds x calendar-year ranges.  iburden is a member of the /simcon/
c namelist (default 0 => burden() is never called => byte-identical off-state).
c Reals and integers kept in separate commons (avoid mixed-type alignment).
c   nburdx     max number of burden entries
c   nburden    number actually read from burden.prm
c   b_herd     target herd index (1-10); applied only if ipopfix(herd)=0
c   b_y0,b_y1  active calendar-year window [b_y0,b_y1]
c   b_mon      month the entry fires (annual pulse)
c   b_mort     fraction of each age/sex class removed at b_mon each active year
c   b_fec      newborn-cohort multiplier applied in the herd's birth month
c ---------------------------------------------------------------------------
      integer nburdx
      parameter (nburdx=64)
      integer iburden,nburden
      integer b_herd(nburdx),b_y0(nburdx),b_y1(nburdx),b_mon(nburdx)
      real b_mort(nburdx),b_fec(nburdx)
      common /burdenr/ b_mort,b_fec
      common /burdeni/ iburden,nburden,b_herd,b_y0,b_y1,b_mon
