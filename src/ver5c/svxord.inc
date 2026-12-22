c MBC2026 C-13 (notes/218): the weekly rain-order cursor of each
c precipitation domain (Pptevent.f), moved from a static local of pptevent
c into a COMMON so that the saved state can hold it (section 3). It is set
c to 1 once per process by svxordi, called by Mainprog.f before the first
c run of a batch, as its DATA statement did; a batch keeps it from run to
c run, as the saved local did. Needs nregdmx (pptintdom.inc).
      common/svxord/nstordr(nregdmx)
