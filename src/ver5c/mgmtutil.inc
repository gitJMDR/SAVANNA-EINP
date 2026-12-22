c ===========================================================================
c mgmtutil.inc - shared state for management-action state triggers (Phase 3B
c step 4).  Snapshotted in Svland.f (write-only), read in mgmtaction.f.
c Isolated common: nothing outside the mgmt engine reads it, so it is inert
c for the legacy path (imgmt=0) and cannot perturb existing outputs.
c Requires arraysiz.inc (nsptx) to be included before it.
c ===========================================================================
      real utiloff(nsptx),utilbio(nsptx),biocurr(nsptx)
      common /mgmtutil/ utiloff,utilbio,biocurr
