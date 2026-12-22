c MBC2026 C-13 (notes/218, M-255): what a state was made on (section 6 of
c format 2, statesvx.inc). Needs nsubx (arraysiz.inc). Included only by
c Statesv.f. Every name starts with isvx. All zeroed by svxzero at the
c start of every run, before init reads the deck and the maps.
c Map keys (the maps the cold start of the vegetation reads): 1 vegmap,
c 2 treecovtypemap, 3 herbmap, 4 herbundermap, 5 treehtmap, 6 shrubhtmap,
c 7 trcancvmap, 8 shcancvmap. Keys 3 and 4 are one map for all subareas
c (slot nsub=1 only); the others have a map per subarea.
c This run's own values, written into the state it makes:
c   isvxmi, isvxmp  istatesv and ipopstatesv as the deck gave them (svxmk,
c                   right after init read simcon.prm, before mode 5 or 4
c                   change istatesv)
c   isvxin(5)       the state this run restored: format (0 none, 1, 2, 3),
c                   its checksum a and b and its state_end_of year and month
c                   (format 2 or 3 only; zeros otherwise) (svxchk)
c                   (MBC2026 C-13b, notes/248: format 3 added to the list)
c   isvxmf, isvxma, isvxmb (key, subarea): 1 when this run's mapread read
c                   that map, and the checksum a, b of the values it
c                   returned in rarray(1:nareat) as bit patterns (svxmap)
c The restored state's own section 6, kept and compared with nothing:
c   isvxrm(8)       its istatesv, ipopstatesv, cell width, input state (5)
c   isvxrf, isvxra, isvxrb (key, subarea): its map flags and checksums
      parameter(isvxnk=8)
      common/svxpv/isvxmi,isvxmp,isvxin(5),
     -isvxmf(isvxnk,nsubx),isvxma(isvxnk,nsubx),isvxmb(isvxnk,nsubx),
     -isvxrm(8),isvxrf(isvxnk,nsubx),isvxra(isvxnk,nsubx),
     -isvxrb(isvxnk,nsubx)
