      common/flameht/flamehtfac(nsubx,nfacx),burnfrac(nsubx,nfacx),
     -spreadratecell,spreadratefac(nsubx,nfacx),burndays,burnhrs,
     -fnumdt,burnareat,firenumt,flamehtcell(ncellx),
     -burnpercell(ncellx),flicell(ncellx)
c flicell(narea): per-cell fireline intensity (kW/m, int*2, interval max), set in
c Fireresp.f at ifiremod=4; written to image6.img by imagesv6 (gated imgfire=1).
c Appended at the end of /flameht/ so existing member offsets are unchanged; a run
c with the fire-behaviour map off (imgfire=0) never touches it -> byte-identical.
      integer*2 flamehtcell,burnpercell,flicell