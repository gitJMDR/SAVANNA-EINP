c place.inc -- F-46, notes/385: a second set of preference weights, for place
c alone.
c
c   iprfpl      member of the /simcon/ namelist.  0 (default, and the value an
c               absent namelist entry leaves) => the weights of diet.prm set
c               both what a herd eats and where it goes; place.prm is not
c               opened.  1 => the forage sum that draws herds between grid
c               cells (distribpref in dietpatc.f, stored in tforage) is formed
c               with the weights below.  Diet, feeding time inside the cell
c               and intake keep diet.prm.
c               Only 0 and 1 are accepted, else the run stops (Init.f).  With
c               1 it also stops where the weights would do nothing: ihdfd not
c               2 (distrib.prm), idistrd = 1 or nspcon = 0 (simcon.prm).
c   plasp(p,n)  weight of plant type p for herd n, largest = 1
c   pla__(n,i)  weights of the tissues for herd n, i = 1 herbs, 2 browse,
c               largest = 1: gr leaf, dl dead, st stem, cg CAG, br branch
c               (as prfsp and prfgr, prfdl, prfst, prfcg, prfbr of consprm.inc)
c
c Two ways by which the weights of the diet still place herds with iprfpl = 1:
c - The energy a herd takes in at a cell (metabintk), formed with the weights
c   of the diet, also enters the suitability of the cell (ihdme in
c   distrib.prm, curve emetintk; distrib.f 926-932).  It does nothing while
c   those curves are flat at 1, as in the deck; with a slope, diet moves
c   herds again.
c - A run that takes its herds from a saved state (ipopstatesv = 1) places
c   them in its first week by the draw stored there, whatever weights made it.
c
c Read from place.prm by placerd (place.f).  Included by Init.f (switch),
c place.f (read), consume.f (call) and dietpatc.f (use).  Include after
c arraysiz.inc.
      integer iprfpl
      real plasp,plagr,pladl,plast,placg,plabr
      common /placei/ iprfpl
      common /placer/ plasp(nsptx,nsphx),plagr(nsphx,2),pladl(nsphx,2),
     -plast(nsphx,2),placg(nsphx,2),plabr(nsphx,2)
