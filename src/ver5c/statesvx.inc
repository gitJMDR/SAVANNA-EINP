c MBC2026 C-13 (notes/218, M-248, M-255): saved-state file format 2.
c Included only by Statesv.f, Mainprog.f and Svland.f. A new block: no
c existing COMMON block changes. Every name starts with isvx, which no other
c variable, block or routine of the model uses.
c
c Format 2 = format 1 untouched, plus a trailer. The first N1 records of the
c .bin and the first 8 lines of the .hdr are exactly what format 1 writes, so
c a program that reads format 1 by position reads a format-2 file unchanged.
c Trailer, from record N1+1 (4-byte records, integers as default integers):
c   isvxmg, format version, N1, NT (records in the file),
c   stamp(8): simulated year and month at whose end the state was taken,
c     start year and month of the run, months simulated, iseed, and the
c     content checksum a, b (below),
c   dims(12): nareat nsubar nfacet nspmx nptyp nspcon nlay nlfage, the
c     size-class count 6, nagex, nhydunitmx, nregdmx,
c   nsec, then (section id, record count) for each section,
c   the sections' data in table order, then isvxme and NT again.
c The .bin holds no wall-clock time, so two identical runs write identical
c .bin files. The date and time of writing are in the .hdr only (its
c "written" line), read for the console and compared with nothing: the .hdr
c of two identical runs differs in that one line.
c Checksum (svxcks): over every record of the .bin in order, the two checksum
c records taken as zero; x = the record as a default integer + 2147483648
c (0 to 2**32-1, 8-byte integers), a = mod(a+x,M), b = mod(b+a,M),
c M = 2147483647, a and b starting at 0. The writer seals the finished file
c (svxseal); the reader recomputes it (svxchk) and stops on a difference.
c MBC2026 C-13b (notes/248): corrected (notes/218 discovery 8). The reader
c does not stop on every change: a change of one record whose x moves by a
c multiple of M (2**31-1 or 2**32-2, for example 0.0 overwritten by the bit
c pattern 0x7FFFFFFF) leaves a and b as they were, and changes of several
c records can cancel. Any other change of one record is seen.
c Sections (ids are fixed; their counts come from svxcnt):
c   1 plant bins, per bin in the body's loop order (narea,nsub,nfac,nsp):
c     crown seedbank seedbankn fruit fruitn iseedfall, ageleaf(1..nlfage),
c     dincrt(1..6)
c   2 litter per facet (narea,nsub,nfac): sfbrwdc(1:2) sfbrwde(1:2,1)
c     strlig(1:2)
c   3 run memory: the writing run's ifiremod, then per cell (narea):
c     ncrust ppt3m ppt12m fm100 fm1000, then nstordr(1..nregdmx)
c   4 hydrological units: basewater(1..nhydunitmx), then the three
c     previous-report stores husoilwsv(1:20) husnowsv(1:20) hubasesv(1:20)
c   5 herd memory (round 3): bwtexp(1..nspcon) (cndprm.inc), then
c     tforage(nscn,narea) (grdvar5.inc) per cell narea in the body's order,
c     nscn = 1..nspcon within each cell. Both are read before they are
c     recomputed (CONDINDX.F 15-16 before 25-27; distrib.f 907-912 before
c     dietpatc.f 386-396). Restored only when staterd restores cond and cwtkg
c     in the same pass (ipopstatesv 1, the file's herd count equal to the
c     run's); otherwise skipped. Record count nspcon*(1+nareat). The rest of
c     the herd state stays with the plan's later herd item (its own section)
c   6 provenance, integers only (svxprv.inc): the making run's istatesv and
c     ipopstatesv as its deck gave them, the cell width in whole metres,
c     the state it restored (format 0 none, 1 or 2; for 2 its checksum a, b
c     and state_end_of year and month, zeros otherwise), then for each map
c     key k = 1..8 and each subarea ns (nsubar of them; keys 3 and 4: one):
c     k, ns, flag (1 read by this run), checksum a, b of the values mapread
c     returned. Record count 8 + 5*(6*nsubar+2)
c MBC2026 C-13b (notes/248): format 3 = format 2 unchanged (body, trailer
c head, sections 1 to 6) plus sections 7 to 9 after section 6, before the
c end mark. Reals as their 4-byte records, integers as default integers:
c   7 water in transit: flowinmm(narea) (landhydr.inc), narea = 1..nareat.
c     Record count nareat. Restored on the pass that reads sections 2 to 4
c   8 herd age memory, per herd nscn = 1..nspcon: pagsx(nscn,1..5)
c     (cndprm.inc), then congest(1..24,nscn) (popagev.inc). Record count
c     nspcon*29. Restored under exactly section 5's condition
c   9 woody covers, per cell narea, per subarea nsub = 1..nsubar: wdcvr
c     shcvr shcvru trcancvr shcancvr ushcancvr (grdvar3.inc). Record count
c     nareat*nsubar*6. Restored by svxcv (Mainprog.f, after the cover
c     loop) when istatesv is 2 or 3
c A format-2 file (6 sections, NT less sections 7 to 9 and their 6 table
c records) is still read: its sections 1 to 6 as before, nothing else.
c The section table lists the sections in the order written: ids 1 to 6
c (format 2) or 1 to 9 (format 3).
c Header lines from line 9 repeat the version, the date of writing, the
c stamp, section 6 (with each map's base name, a label only: the checksum
c is the identity), N1, NT, dimensions and the section table as text (no
c folder path, no user name).
c MBC2026 C-13b (notes/248): format 3, 9 sections (were 2 and 6)
      parameter(isvxmg=844650067,isvxme=1163417171,isvxvr=3,isvxns=9)
      parameter(isvxnd=12)
c isvxv  format read by staterd (0 none, 1 or 2); isvxpl, isvxlt, isvxcl,
c isvxfm, isvxhy, isvxhm = 1 when sections 1, 2, 3 (ppt3m ppt12m ncrust
c nstordr), 3 (fm100 fm1000, written by a run with ifiremod=4), 4 and 5
c were restored this run. isvxn1, isvxnt, isvxsr: record counts; isvxsp: stamp;
c isvxdm: dims; isvxps: first record of each section in the file being
c read; isvxwt: date and time of writing (the .hdr's "written" line only).
c All are set to zero by svxzero at the start of every run (Mainprog.f).
c MBC2026 C-13b (notes/248): isvxv is also 3 for a format-3 file; isvxwi,
c isvxag, isvxwc = 1 when sections 7, 8 and 9 were restored this run.
      common/svxst/isvxv,isvxpl,isvxlt,isvxcl,isvxfm,isvxhy,
     -isvxn1,isvxnt,isvxsr(isvxns),isvxsp(8),isvxdm(isvxnd),
     -isvxps(isvxns),isvxwt(2),isvxhm,isvxwi,isvxag,isvxwc
