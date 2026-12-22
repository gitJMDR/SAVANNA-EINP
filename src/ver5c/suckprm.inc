c ---------------------------------------------------------------------------
c suckprm.inc  --  gated reserve-limited fire-suckering engine
c   (notes/39; decisions D-62 .. D-66).
c
c Legacy behaviour (isuckmodl=0): wdyfire.f applies a CONSTANT multiplier,
c   resprt = dth(n)*firesckr(nsiz,nspt)
c i.e. every top-killed woody stem produces a fixed number of suckers, with no
c dependence on stand density, on the clone's carbohydrate reserves, or on fire
c severity.  Because firesckr is a NET recruitment multiplier into the persistent
c stem count tnum(nsp,1,nf) (there is no sucker self-thinning), any value >1 makes
c each fire more than replace the stems it kills => geometric growth under repeated
c fire.  The deck's aspen value was then 2.0, which drove the G19 runaway (grassland
c woody canopy cover 31% -> 113% under a 15-yr burn regime; notes/36 section 7).
c MBC2026 A-17 (notes/159, Opus_5 item 5.29): the deck now sets aspen firesckr = 1.0
c (fireresp.prm; D-69, S37). That value is a STABILITY CAP: the model has no sucker
c self-thinning, so any value above 1 grows stem numbers geometrically under repeated
c fire. It is not an ecological estimate of net replacement, and post-fire sucker
c counts (gross first-year densities, 1e4-1e5/ha, which self-thin about 99 %; D-69)
c must not be used to set it.  With isuckmodl=1 each of the three factors below is
c 0..1 (alint clamps to the curves' end values), so a burnt stem class gets back at
c most as many sucker stems as the fire killed.
c
c With isuckmodl=1 the multiplier is modulated by three 0..1 factors:
c   resprt = dth(n)*firesckr(nsiz,nspt) * ewcv * frsv * fsev
c
c   ewcv   canopy-cover brake.  Computed exactly as the NON-fire suckering path
c          already does (Treepop.f), from the species' existing, calibrated curve
c          ewdcvrsck.  The fire path was the only suckering path in the model
c          without it.  Aspen: full suckering below 50% woody cover, falling
c          linearly to zero at 80%.  No new parameter.
c   frsv   root-carbohydrate reserve availability, alint(rsvfull,esckrsv,2), where
c          rsvfull = rsrvs/(rsrv_shtrt(2,2,nspt)*(root+rootcrs)).  The reserve pool
c          rsrvs already exists, is already carried in statesv, and already has
c          dynamics in producer.f -- so no statesv format change is needed.  It is
c          normalized on the ROOT pool, which survives top-kill (storbio collapses
c          when fire combusts the shoots, which would make reserves look full).
c          Suckers then DRAW THE POOL DOWN (see Fireresp.f), and producer.f regrows
c          it -- limited by the photosynthate of a canopy the fire just removed.
c          This is the missing negative feedback: a clone burned again before its
c          reserves recover suckers far less vigorously, so frequent fire exhausts
c          aspen instead of multiplying it (Anderson & Bailey 1980).
c   fsev   fire-severity response, alint(fli_kwm,esckrfli,3): hump-shaped in
c          fireline intensity (kW/m).  Moderate top-kill maximizes suckering;
c          high-severity fire that heats the shallow root system reduces it
c          (Dawe et al. 2025).  fli_kwm is produced by firemod under ifiremod=4 and
c          threaded down from Fireresp.f.  Under ifiremod<=3 there is no fireline
c          intensity: fli_kwm is passed as -1 and fsev=1 (no modulation).
c
c   isuckmodl   member of the /simcon/ namelist.  0 => none of the above is
c               evaluated and the run is byte-identical to legacy.  The shipped
c               EINP deck sets 1 (D-64: gated, on by default).
c   esckrsv     per-species reserve-availability curve, 2 x-y pairs
c               (x = reserve fullness 0..1, y = suckering multiplier 0..1).
c   esckrfli    per-species severity curve, 3 x-y pairs
c               (x = fireline intensity kW/m, y = suckering multiplier 0..1).
c   fsckrcost   per-species reserve carbon cost, in grams of labile C drawn from
c               rsrvs per gram of sucker shoot biomass (sbsizersprt) created.
c
c All three are read from fireresp.prm ONLY when isuckmodl=1, so a legacy
c fireresp.prm parses unchanged.  Init.f reads the /simcon/ namelist long before
c fireresp(1,0) is called (Mainprog.f), so the flag is available to gate the reads.
c
c isuckmodl=1 also enables two coupled corrections that the mechanism depends on:
c   wdyestabn.f (D-66) resprout nitrogen demand is computed from tresprt, not from
c               estab -- a latent variable-name bug in the as-delivered source that
c               made fire suckers cost zero nitrogen.
c   newplants.f (D-63) the reserve pool is no longer hard-reset to its maximum on
c               every establishment/resprout event.  Seedlings add their own reserve
c               share; resprouts add none, being BUILT from the clone's reserves,
c               which Fireresp.f charges for.  Without this the flush would refill
c               the very pool it should deplete.
c
c Integers and reals in separate commons (avoid mixed-type alignment), as encroach.inc.
c Requires arraysiz.inc (nsptx) to be included first.
c ---------------------------------------------------------------------------
      integer isuckmodl
      common /suckmodli/ isuckmodl

      real esckrsv(2,2,nsptx),esckrfli(2,3,nsptx),fsckrcost(nsptx)
      common /suckmodlr/ esckrsv,esckrfli,fsckrcost
