c firediag.inc -- F3 fire-behaviour diagnostics (gated by ifiremod=4).
c System-level running sums over burning facets within a timestep, written
c to firediag.out (unit 95) at each print step and reset there.  When the
c fire-behaviour model is off (ifiremod /= 4) these are never touched, so a
c normal run is byte-identical.  Included by fireresp.f (accumulate + open)
c and Svland.f (write + reset).
      common /firediag/ fdsumload,fdsummoist,fdsumflame,fdsumspread,
     -  fdsumfli,fdsumscorch,fdsumflen,fdnfac
      real fdsumload,fdsummoist,fdsumflame,fdsumspread,
     -  fdsumfli,fdsumscorch,fdsumflen
      integer fdnfac
