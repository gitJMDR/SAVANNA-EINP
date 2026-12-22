c fireburn.inc -- prescribed-burn-day wind override for the ifiremod=4 fire model.
c burnwind > 0 : use this wind (m/s, ~10-m height) on the burn instead of the
c   mean-monthly wind(month); <= 0 : use wind(month).  Reduced to midflame by the
c   unsheltered wind-adjustment factor in firemod.f.
c Default 0 (absent from the simcon namelist => stays 0 => mean-monthly), so
c legacy decks are unchanged and the off-state (ifiremod /= 4) is byte-identical.
c Member of the /simcon/ namelist; included by Init.f (read) and firemod.f (use).
c fbbulk: woody-facet SURFACE fuel-bed bulk density (g/m3) used to derive the
c   Rothermel surface-bed depth from the surface fuel load (depth = load/fbbulk),
c   replacing the old canopy-height depth that drove Rothermel out of its surface
c   regime. Default set in Init.f (>0); grass facets keep their herbht depth.
c ifiremgmt: master gate for the F4 prescribed-fire action engine (firemgmt.f).
c   1 = read fire_actions.prm + evaluate prescribed-burn actions weekly (requires
c   ifiremod=4); 0 (default, absent from the namelist) = engine never reached, so
c   legacy decks and the off-state are byte-identical.  Member of /simcon/.
c burnfmdead: prescribed-burn-day DEAD fine-fuel moisture (FRACTION, e.g. 0.12)
c   fed to the Rothermel surface model on the burn instead of the model's computed
c   weekly fuelmoist_dead; <=0 (default) = use the computed value.  Lets a
c   prescribed burn be run at its observed/forecast fire-weather dryness (the model
c   analog of an FFMC override) -- it sharpens INTENSITY only; the physical
c   fire-carry/extinction gate still uses the computed moisture, so coverage is
c   unchanged.  Off-state (burnfmdead<=0) is byte-identical.  Member of /simcon/.
      real burnwind,fbbulk,burnfmdead
      integer ifiremgmt
      common /fireburn/ burnwind,fbbulk,burnfmdead,ifiremgmt
