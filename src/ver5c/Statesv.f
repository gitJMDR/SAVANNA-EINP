C     Last change:  MBC  20 May 2003   12:53 pm
       subroutine statesv(im)
       include 'arraysiz.inc'
       include 'state.inc'
       include 'statew.inc'
       include 'statec.inc'
       include 'stateh.inc'
       include 'species.inc'
       include 'runcon.inc'
       include 'cvars.inc'
       include 'cndprm.inc'
       include 'csom.inc'
       include 'popagev.inc'
       include 'pathname.inc'
       include 'grdvar3.inc'
       include 'wdprm.inc'
c MBC2026 C-13 (notes/218): format 2 = format 1 plus a trailer (statesvx.inc)
       include 'statesvx.inc'
       
c MBC2026 C-13: record counts, dimensions and stamp first, so that the .hdr
c and the .bin carry the same values
       call svxpre

       if(im.eq.0)then
         open(2,file=adjustl(outpath//'statesvout.hdr'))
       else
         open(2,file=adjustl(outpath//'statesvmid.hdr'))
       end if
       write(2,*)nareat
       write(2,*)nrow,ncol
       write(2,*)nfrow,nlrow
       write(2,*)nfcol,nlcol
       write(2,*)nfacet,nsubar
       write(2,*)nspmx
       write(2,*)nspcon
       write(2,*)nlay
       close(2)

       if(im.eq.0)then
         open(2,file=adjustl(outpath//'statesvout.bin'),
     -    status='replace', access='direct',recl=4)
       else
         open(2,file=adjustl(outpath//'statesvmid.bin'),
     -    status='replace', access='direct',recl=4)
       end if

       nrec=0

       do 1 narea=1,nareat
         do 2 nsub=1,nsubar
           do 3 nfac=1,nfacet
             nf=nfpnt(nfac,nsub,narea)
             do 4 nsp=1,nspmx
               nrec=nrec+1
               nn=nspec(nsp,nf)
               write(2,rec=nrec)nn
               nrec=nrec+1
               write(2,rec=nrec)gbiom(nsp,nf)
               nrec=nrec+1
               write(2,rec=nrec)root(nsp,nf)

               nrec=nrec+1
               write(2,rec=nrec)rootcrs(nsp,nf)
               nrec=nrec+1
               write(2,rec=nrec)dedb(nsp,nf)
               nrec=nrec+1
               write(2,rec=nrec)wood(nsp,nf)
               nrec=nrec+1
               write(2,rec=nrec)woodcrs(nsp,nf)
               nrec=nrec+1
               write(2,rec=nrec)plantn(nsp,nf)
               nrec=nrec+1
               write(2,rec=nrec)dedn(nsp,nf)
               nrec=nrec+1
               write(2,rec=nrec)cagw(nsp,nf)
               nrec=nrec+1
               write(2,rec=nrec)rsrvs(nsp,nf)
               nrec=nrec+1
               write(2,rec=nrec)flowerseed(nsp,nf)
               nrec=nrec+1
               write(2,rec=nrec)flowerseedn(nsp,nf)
               do 6 n=1,6
                 nrec=nrec+1
                 write(2,rec=nrec)tnum(nsp,n,nf)
                 nrec=nrec+1
                 write(2,rec=nrec)wdsize(nsp,n,nf)
                 nrec=nrec+1
                 write(2,rec=nrec)gbsize(nsp,n,nf)
                 nrec=nrec+1
                 write(2,rec=nrec)cwsize(nsp,n,nf)
6              continue
4            continue

             do 7 nl=1,2
               nrec=nrec+1
               write(2,rec=nrec)sstrcis(nl,nf)
               nrec=nrec+1
               write(2,rec=nrec)smetcis(nl,nf)
               nrec=nrec+1
               write(2,rec=nrec)ssom1ci(nl,nf)
               nrec=nrec+1
               write(2,rec=nrec)scrswdc(nl,nf)
               nrec=nrec+1
               write(2,rec=nrec)sstruce(nl,1,nf)
               nrec=nrec+1
               write(2,rec=nrec)smetabe(nl,1,nf)
               nrec=nrec+1
               write(2,rec=nrec)ssom1e(nl,1,nf)
               nrec=nrec+1
               write(2,rec=nrec)scrswde(nl,1,nf)
7            continue
             nrec=nrec+1
             write(2,rec=nrec)ssom2ci(nf)
             nrec=nrec+1
             write(2,rec=nrec)ssom2e(1,nf)
             nrec=nrec+1
             write(2,rec=nrec)ssom3ci(nf)
             nrec=nrec+1
             write(2,rec=nrec)ssom3e(1,nf)
             do nl=1,3
               nrec=nrec+1
               write(2,rec=nrec)sminerl(nl,1,nf)
             end do

       
             do 5 nl=1,nlay
               nrec=nrec+1
               write(2,rec=nrec)swatr(nl,nf)
5            continue
             nrec=nrec+1 
             write(2,rec=nrec)snowat(nf)
               
3          continue
2        continue

         do 10 nspc=1,nspcon
           nrec=nrec+1
           write(2,rec=nrec)hpop(nspc,narea)
10       continue

1      continue


       do nspt=1,nptyp
         x=nageyr(nspt)
         nrec=nrec+1
         write(2,rec=nrec)x
       end do
         


       if(nspcon.gt.0)then
       do 20 nscn=1,nspcon
         nrec=nrec+1
         write(2,rec=nrec)hpoptoff(nscn)
         nrec=nrec+1
         write(2,rec=nrec)cond(nscn)
         nrec=nrec+1
         write(2,rec=nrec)cwtkg(nscn)

c ans might be 0 if the species was set with population data
c fill ans with values if so
         numage=0
         do nage=1,5
           numage=numage+ans(nscn,nage)
         end do
         if(numage.eq.0.and.hpopt(nscn).gt.0.)then
           do nage=1,5
             ans(nscn,nage)=hpopt(nscn)*pagsx(nscn,nage)
           end do
         end if

         do 21 nage=1,5
           nrec=nrec+1
           write(2,rec=nrec)ans(nscn,nage)
21       continue
         do nage=1,nagex
           do nsex=1,2
             nrec=nrec+1
             write(2,rec=nrec)popage(nage,nsex,nscn)
           end do
         end do
20     continue
       end if

c MBC2026 C-13: the format-2 trailer after the format-1 body
       call svxbin(2,nrec)

       close(2)

c MBC2026 C-13: seal the finished binary with its content checksum, then
c append the header's lines from line 9 (lines 1 to 8 are written above)
       call svxseal(im)

       return
       end

      subroutine staterd
       include 'arraysiz.inc'
       include 'state.inc'
       include 'statew.inc'
       include 'statec.inc'
       include 'stateh.inc'
       include 'species.inc'
       include 'runcon.inc'
       include 'cvars.inc'
       include 'cndprm.inc'
       include 'csom.inc'
       include 'popagev.inc'
       include 'pathname.inc'
       include 'grdvar3.inc'
       include 'plprm.inc'
       include 'wdprm.inc'
c MBC2026 C-13 (notes/218): format check and format-2 sections (statesvx.inc)
       include 'statesvx.inc'
       
       write(*,*)
       write(*,*)'Reading initial conditions from statesv '
       write(*,*)'Pathname -',statesvpath//'statesvout.bin'
       write(*,*)
       if(istatesv.eq.5)then
         write(*,*)'Except plants '
       end if

       if(istatesv.eq.2.or.istatesv.eq.3.or.istatesv.eq.5)then
         if(statesvpath.eq.outpath)then
           write(*,*)'Statesvpath cannot equal Outpath '
           stop 1
         end if
       end if

       write(*,*)

       open(2,file=adjustl(statesvpath//'statesvout.hdr'))
       read(2,*)inareat
       read(2,*)inrow,incol
       read(2,*)infrow,inlrow
       read(2,*)infcol,inlcol
       read(2,*)infacet,insubar
       read(2,*)innspmx
       read(2,*)inspcon
       read(2,*)inlay
       close(2)

       if(inareat.ne.nareat.or.inrow.ne.nrow.or.incol.ne.ncol.
     -or.infrow.ne.nfrow.or.infcol.ne.nfcol.
     -or.inlrow.ne.nlrow.or.inlcol.ne.nlcol.
     -or.infacet.ne.nfacet.or.insubar.ne.nsubar)then
         write(*,*)'Number of rows, cols, facets, or subareas, or '
         write(*,*)'plant types on statesv file ne. number on parameter'
         write(*,*)'file for this run '
         write(*,*)'Following are current and old values '
         write(*,*)'nareat ',nareat,inareat
         write(*,*)'nrow,ncol ',nrow,ncol,inrow,incol
         write(*,*)'nfrow,nlrow ',nfrow,nlrow,infrow,inlrow
         write(*,*)'nfcol,nlcol ',nfcol,nlcol,infcol,inlcol
         write(*,*)'nfacet,nsubar ',nfacet,nsubar,infacet,insubar
         write(*,*)'Press enter to end run '
         read(*,*)
         stop 1
        end if
        if(nspmx.ne.innspmx.or.nlay.ne.inlay)then
          write(*,*)'Number plant bins, or soil '
     -    //'layers on the statesv file'
          write(*,*)' not equal number on parameter file for this run'
          write(*,*)'Following are current and old values '
          write(*,*)'nspmx innspmx ',nspmx,innspmx
          write(*,*)'nlay inlay ',nlay,inlay
          write(*,*)'Press enter to end run '
          read(*,*)
          stop 1
        endif
        if(nspcon.ne.inspcon)then
          write(*,*)'Number of animal types on the statesv file ne to'
          write(*,*)'number on the current parameter file '
          write(*,*)'nspcon inspcon ',nspcon,inspcon
          if(nspcon.gt.0)then
            if(ipopstatesv.eq.1)then
              write(*,*)'Setting ipopstatesv to 0 '
              ipopstatesv=0
            end if
          end if
           
c          if(inspcon.eq.0.or.(inspcon.gt.0.and.nspcon.eq.0))then
c            write(*,*)'Proceeding with run based on current parameters '
c          elseif(inspcon.gt.0.and.nspcon.gt.0)then
c            write(*,*)'Ending run'
c            pause
c            stop
c          end if
        end if
        
c MBC2026 C-13 (notes/218, M-255): decide the format (1 or 2) and stop aloud
c on a pair that is not a whole file of either format for this run. The
c format-1 records below are read exactly as before for both formats.
       call svxchk(inareat,insubar,infacet,innspmx,inspcon,inlay)
           

       open(2,file=adjustl(statesvpath//'statesvout.bin')
     - ,access='direct',recl=4)

       nrec=0
       do 1 narea=1,nareat
         do 2 nsub=1,nsubar
           do 3 nfac=1,nfacet
             nf=nfpnt(nfac,nsub,narea)

             do 4 nsp=1,nspmx

c do not initial plants with statesv when istatesv=5, except on the first pass
c (when called before main initialization code in order to get the facet covers on the saved run)
               if(istatesv.ne.5)then

                 nrec=nrec+1
                 read(2,rec=nrec)nn
                 nspec(nsp,nf)=nn
                  nrec=nrec+1
                  read(2,rec=nrec)gbiom(nsp,nf)
                 nrec=nrec+1
                  read(2,rec=nrec)root(nsp,nf)
                 nrec=nrec+1
                  read(2,rec=nrec)rootcrs(nsp,nf)
                 nrec=nrec+1
                  read(2,rec=nrec)dedb(nsp,nf)
                 nrec=nrec+1
                  read(2,rec=nrec)wood(nsp,nf)
                 nrec=nrec+1
                  read(2,rec=nrec)woodcrs(nsp,nf)
                 nrec=nrec+1
                  read(2,rec=nrec)plantn(nsp,nf)
                 nrec=nrec+1
                  read(2,rec=nrec)dedn(nsp,nf)
                 nrec=nrec+1
                 read(2,rec=nrec)cagw(nsp,nf)
                 nrec=nrec+1
                  read(2,rec=nrec)rsrvs(nsp,nf)
                 nrec=nrec+1
                  read(2,rec=nrec)flowerseed(nsp,nf)
                 nrec=nrec+1
                  read(2,rec=nrec)flowerseedn(nsp,nf)
                 do n=1,6
                   nrec=nrec+1
                    read(2,rec=nrec)tnum(nsp,n,nf)
                   nrec=nrec+1
                    read(2,rec=nrec)wdsize(nsp,n,nf)
                   nrec=nrec+1
                    read(2,rec=nrec)gbsize(nsp,n,nf)
                   nrec=nrec+1
                    read(2,rec=nrec)cwsize(nsp,n,nf)
                 end do
               
               else
c MBC2026 S49: was nrec+14. The write path (:48-76) and the non-skip read path
c (:296-322) use exactly 13 scalar records per plant bin (nn,gbiom,root,rootcrs,
c dedb,wood,woodcrs,plantn,dedn,cagw,rsrvs,flowerseed,flowerseedn); the do-6 loop
c adds 6*4. The skip must advance 13, not 14, or every later soil/snow/pop read
c drifts +1/bin -> silent istatesv=5 warm-start corruption. Byte-identical:
c the deck uses istatesv=2, so this =5 skip branch never runs. notes/55.
                 nrec=nrec+13
                 nrec=nrec+6*4
               end if


4            continue

             do 7 nl=1,2
               nrec=nrec+1
               read(2,rec=nrec)sstrcis(nl,nf)
               nrec=nrec+1
               read(2,rec=nrec)smetcis(nl,nf)
               nrec=nrec+1
               read(2,rec=nrec)ssom1ci(nl,nf)
               nrec=nrec+1
               read(2,rec=nrec)scrswdc(nl,nf)
               nrec=nrec+1
               read(2,rec=nrec)sstruce(nl,1,nf)
               nrec=nrec+1
               read(2,rec=nrec)smetabe(nl,1,nf)
               nrec=nrec+1
               read(2,rec=nrec)ssom1e(nl,1,nf)
               nrec=nrec+1
               read(2,rec=nrec)scrswde(nl,1,nf)
7            continue
             nrec=nrec+1
             read(2,rec=nrec)ssom2ci(nf)
             nrec=nrec+1
             read(2,rec=nrec)ssom2e(1,nf)
             nrec=nrec+1
             read(2,rec=nrec)ssom3ci(nf)
             nrec=nrec+1
             read(2,rec=nrec)ssom3e(1,nf)
             do nl=1,3
               nrec=nrec+1
               read(2,rec=nrec)sminerl(nl,1,nf)
             end do

             do nl=1,nlay
               nrec=nrec+1
               read(2,rec=nrec)swatr(nl,nf)
             end do  
             nrec=nrec+1 
             read(2,rec=nrec)snowat(nf)
               
3          continue
2        continue

         if(inspcon.gt.0)then
           do nspc=1,inspcon
             nrec=nrec+1
             read(2,rec=nrec)hpop(nspc,narea)
           end do  
         end if

1      continue

       do nspt=1,nptyp
         x=nageyr(nspt)
         nrec=nrec+1
         read(2,rec=nrec)x
         nageyr(nspt)=x
       end do


       if(ipopstatesv.ge.1)then
         write(*,*)'ipopstatesv=',ipopstatesv
         if(ipopstatesv.eq.1)then
           write(*,*)' - Using animal numbers and age-sex distributions'
           write(*,*)'   on statesv input file '
         elseif(ipopstatesv.eq.2)then
           write(*,*)' - Using animalage-sex distribution'
           write(*,*)'   on statesv input file (not numbers)'
         end if 
               
         if(inspcon.gt.0)then
           do 20 nscn=1,inspcon
             nrec=nrec+1
             if(ipopstatesv.eq.1)read(2,rec=nrec)hpoptoff(nscn)
             nrec=nrec+1
             if(ipopstatesv.eq.1)read(2,rec=nrec)cond(nscn)
             nrec=nrec+1
             if(ipopstatesv.eq.1)read(2,rec=nrec)cwtkg(nscn)
             
             tot1=1.e-6
             do nage=1,5
               nrec=nrec+1
               read(2,rec=nrec)ans(nscn,nage)
               tot1=tot1+ans(nscn,nage)
             end do 

             tot2=1.e-6
             do nage=1,nagex
               do nsex=1,2
                 nrec=nrec+1
                 read(2,rec=nrec)popage(nage,nsex,nscn)
                 tot2=tot2+popage(nage,nsex,nscn)
               end do
             end do

             if(ipopstatesv.eq.1)then
               hpopt(nscn)=tot1
             end if

c             write(39,*)'hpopt',nscn,hpopt(nscn),tot1,tot2

c apply age distribution only
             if(ipopstatesv.eq.2)then
               do nage=1,5
                 ans(nscn,nage)=ans(nscn,nage)/tot1 * hpopt(nscn)
               end do
               do nage=1,nagex
                 do nsex=1,2
                   p=popage(nage,nsex,nscn)/tot2
                   popage(nage,nsex,nscn)=p*hpopt(nscn)
c                   write(39,601)nscn,nage,nsex,p
c601                format('agedis ',i3,2x,i3,2x,i2,2x,f5.3,2x,f5.3)
                 end do
               end do
             end if

20         continue
         end if


       else
         write(*,*)'ipopstatesv=0'
         write(*,*)'Using animal population data on population'
         write(*,*)' input files rather that on statesv input'
         write(*,*)
       end if

       write(*,*)
       if(ipredmodl.eq.1)then
       write(*,*)'Note - predator numbers are coming from predator.prm '
       end if

c MBC2026 C-13 (notes/218, M-248): a format-2 file also restores the pools
c of its sections (format 1 leaves them at their initial values); the file's
c herd count goes with it for section 5 (round 3)
c MBC2026 C-13b (notes/248): and a format-3 file (was isvxv.eq.2)
       if(isvxv.ge.2)call svxrd(2,inspcon)
c MBC2026 E-15 (OQ-016, notes/287): compare the stamp with this run and
c warn on the console on a mismatch (not on mode 5's first pass)
       if(istatesv.ne.1)call svxstm

       close(2)

       return
       end


       subroutine stateresync
c MBC2026 S52 (notes/60) -- Task A, the warm-start completeness cluster.
c
c Mainprog runs the cold initialisation (hbinit :300, initsoiln :305) and only
c THEN restores the saved state (staterd :404). Anything derived from a state
c variable during cold init, but not itself written to statesv, is therefore
c left describing the COLD-START landscape while the variable it was derived
c from now holds the SPUN-UP value. Nothing recomputed those quantities, so the
c disagreement persisted for the whole run.
c
c statesv is a headerless positional recl=4 record stream with a running nrec
c counter, so adding the missing fields to it would shift every later record
c and make the committed state files unreadable. Jonathan's call (S52) was to
c resync the DERIVED quantities here instead: no format change, every existing
c state file stays valid, and the fix takes effect immediately rather than
c waiting for a re-spin.
c
c LIMITATION, stated plainly: this is a reconstruction, not a restore. crown is
c rebuilt from the restored root through the same allometric ratio hbinit used,
c so it is consistent with the restored root -- but a genuinely spun-up crown
c may legitimately depart from that ratio, and no reconstruction can recover
c that. It is strictly better than pairing a cold-start crown with a spun-up
c root; it is not equivalent to storing crown.
c
c MBC2026 A-17 (notes/159, M-252): NOT rebuilt here: strlig, the lignin
c fraction of structural litter, which statesv does not hold. Layer 2 keeps the
c cold-start root-litter fraction that initsoiln sets (partlitr(2,..,0) at
c initsoil.f:187) before staterd runs. Layer 1 starts a warm run at 0 (litter.dat
c surflit=-99 skips :197); D-112's zero sentinel sets it at the first surface
c input (decomp.f:971-973), so the whole restored surface pool takes that one
c input's fraction. Later inputs re-average by mass (:929-935), and so do facet
c transfers (SMASSTR.F trnsf; A-17, S90-1). Fire ash (Fireresp.f) does not (D-121).
c
      include 'arraysiz.inc'
      include 'state.inc'
      include 'species.inc'
      include 'runcon.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'plprm.inc'
      include 'landhydr.inc'
c MBC2026 C-13 (notes/218): a format-2 file holds crown and the three
c previous-report stores; a pool read from the file is not rebuilt here
      include 'statesvx.inc'

c ---- crown: rebuild from the RESTORED root, as hbinit.f:167 does from the
c      cold-start root. Only species flagged icrowns=1 carry a crown/rhizome
c      pool; note that includes the herbs (plgrass/plforb/plcattail all set
c      icrowns=1), which is why this matters beyond the woody facets.
c      MBC2026 C-13: only when the file did not supply crown (format 1, or
c      istatesv=5, which takes plants from the cold start)
      if(isvxpl.eq.0)then
      do narea=1,nareat
        do nsub=1,nsubar
          if(nstp(nsub,narea).gt.0)then
            do nfac=1,nfacet
              nf=nfpnt(nfac,nsub,narea)
              if(nf.gt.0)then
                do nsp=1,nspmx
                  nspt=nspec(nsp,nf)
                  if(nspt.gt.0)then
                    if(icrowns(nspt).eq.1.and.rtcrwn(1,1,nspt).gt.0.)then
                      crown(nsp,nf)=root(nsp,nf)/rtcrwn(1,1,nspt)
                    else
                      crown(nsp,nf)=0.
                    end if
                  end if
                end do
              end if
            end do
          end if
        end do
      end do
      end if

c ---- husoilwsv / husnowsv: the previous-step soil-water and snow stores that
c      Svland.f:1582-83 differences to report delsw/delsnw. Init.f:966-981 seeds
c      them from swatr/snowat during cold init; staterd then overwrote swatr and
c      snowat, leaving the seeds describing the cold-start water balance and the
c      first month's reported deltas wrong. Same computation, restored inputs.
c      MBC2026 C-13: only when the file did not supply them (format 1)
      if(isvxhy.eq.0)then
      husnowsv=0
      husoilwsv=0
      do narea=1,nareat
        nunit=nhydunit(narea)
        if(nstp(1,narea).gt.0.and.nunit.gt.0)then
          if(istrmout(nunit).gt.0)then
            n=istrmout(nunit)
            do nsub=1,nsubar
              if(subcvr(nsub,narea).gt.0.)then
                do nfac=1,nfacet
                  nf=nfpnt(nfac,nsub,narea)
                  cvr=cvrloc(nfac,nsub,narea)
                  husoilwsv(n)=husoilwsv(n)+
     -             (swatr(1,nf)+swatr(2,nf)+swatr(3,nf))*cvr
                  husnowsv(n)=husnowsv(n)+snowat(nf)*cvr
                end do
              end if
            end do
          end if
        end if
      end do
      end if

      return
      end

      subroutine stateadjst(nsub,narea,wcv0,shcv0,wcv1,shcv1)
c adjust soil state variables for difference in facet cover between saved run and the current run
c where plants and thus facet covers are not determined from the statesv file but from normal input
c
c MBC2026 C-19 (M-262, notes/244; option (a) of C-15, notes/220): the soil
c restored from the saved run is moved between facets by the model's own rule
c for a change of facet cover (smasstr, SMASSTR.F, as after a fire), soil
c pools only (last argument 1). wcv0/shcv0 are now the SAVED run's tree and
c shrub covers, computed in Mainprog.f from the saved run's woody bins once
c the woody parameters are read; wcv1/shcv1 are the covers of the plants
c built from the maps. The pools are g per m2 of subarea, so moving a share
c of a shrinking facet's pools to a growing facet keeps each subarea's mass,
c and (with C-19's repair of smasstr's two-sink case) each shrinking facet
c keeps its mass per m2 of facet. Equal covers move nothing. Not moved: the
c fine-branch litter a format-2 file restores (sfbrwdc, sfbrwde), which
c smasstr does not move (R-338); C-13 had added it to the rule below.
c Before C-19 this routine multiplied each facet's pools by
c (new cover)/(old cover + 1.e-6), which keeps mass per m2 of facet but not
c the subarea's mass. It was inert to within 1e-6/c of each pool (up to
c 2.0e-4 at the 0.005 cover floor), applied before the ledger opens
c (lgcini), because Mainprog.f took the "old" cover from wdcvr and shcvr
c after the cold initialisation had rebuilt them from the map's plants, so
c the old cover equalled the new (1035 of 1035 subareas, C-15); the first
c pass's covers were also at their floors, since the woody parameters were
c not yet read, but the rule was inert without that.
       ocv0=1.-wcv0-shcv0
       ocv1=1.-wcv1-shcv1
       call smasstr(nsub,narea,ocv0,ocv1,wcv0,wcv1,shcv0,shcv1,0.,0.,1)

       return
       end

      subroutine stswap5(narea,nspsv,tnumsv,wdszsv)
c MBC2026 C-19 (M-262): exchange one cell's woody bins (facets 2 and 3:
c nspec, tnum, wdsize) with the saved run's bins kept at the first pass of
c istatesv=5 (Mainprog.f). Called twice, it restores both sets exactly. The
c saved arrays are allocated in Mainprog.f for the run's nareat cells only.
       include 'arraysiz.inc'
       include 'runcon.inc'
       include 'grdvar3.inc'
       include 'species.inc'
       include 'statew.inc'
       integer (kind=2) nspsv(nsppx,2,nsubx,nareat),nsw5
       real tnumsv(nsppx,npsizx,2,nsubx,nareat)
       real wdszsv(nsppx,npsizx,2,nsubx,nareat)

       do nsub=1,nsubar
         if(subcvr(nsub,narea).gt.0.)then
           do nfac=2,nfacet
             nf=nfpnt(nfac,nsub,narea)
             if(nf.gt.0)then
               do nsp=1,nspmx
                 nsw5=nspec(nsp,nf)
                 nspec(nsp,nf)=nspsv(nsp,nfac-1,nsub,narea)
                 nspsv(nsp,nfac-1,nsub,narea)=nsw5
                 do n=1,6
                   sw5=tnum(nsp,n,nf)
                   tnum(nsp,n,nf)=tnumsv(nsp,n,nfac-1,nsub,narea)
                   tnumsv(nsp,n,nfac-1,nsub,narea)=sw5
                   sw5=wdsize(nsp,n,nf)
                   wdsize(nsp,n,nf)=wdszsv(nsp,n,nfac-1,nsub,narea)
                   wdszsv(nsp,n,nfac-1,nsub,narea)=sw5
                 end do
               end do
             end if
           end do
         end if
       end do

       return
       end


      subroutine svxcnt(nar,nsb,nfc,nsp,npt,nsc,nly,nlf,nag,nhu,nrg,
     - n1,nt,nsr)
c MBC2026 C-13 (notes/218): the record counts of a state file from its
c dimensions. Writer (svxpre) and reader (svxchk) both take them from here,
c so the two cannot drift apart. Layout: statesvx.inc.
      include 'statesvx.inc'
      integer nsr(isvxns)
c format-1 body, as statesv writes it: per facet 13 scalars and 6 size
c classes of 4 per plant bin, 16 litter and soil organic matter records,
c 4 slow and passive, 3 mineral N, nly soil water, 1 snow; per cell the
c facets then nsc herd numbers; npt values of nageyr; per herd 3 scalars,
c 5 age classes and nag x 2 age-sex numbers
      n1=nar*(nsb*nfc*(nsp*(13+6*4)+16+4+3+nly+1)+nsc)+npt
      if(nsc.gt.0)n1=n1+nsc*(3+5+nag*2)
c format-2 sections
      nsr(1)=nar*nsb*nfc*nsp*(6+nlf+6)
      nsr(2)=nar*nsb*nfc*6
      nsr(3)=1+nar*5+nrg
c the three previous-report stores of /husum/ are declared with a literal
c size of 20 in landhydr.inc (no parameter exists for it)
      nsr(4)=nhu+3*20
c section 5 (round 3): herd memory, bwtexp per herd, then tforage per cell
c and herd
      nsr(5)=nsc*(1+nar)
c section 6: provenance, 8 values, then 5 per map slot (six maps per
c subarea, two for the whole cell)
      nsr(6)=8+5*(6*nsb+2)
c MBC2026 C-13b (notes/248): format 3. Section 7: flowinmm per cell;
c section 8: per herd pagsx (5) and congest (24); section 9: per cell and
c subarea the six woody covers. NT below is for 9 sections; svxchk takes
c a format-2 file's NT from it
      nsr(7)=nar
      nsr(8)=nsc*29
      nsr(9)=nar*nsb*6
c trailer head (magic, version, N1, NT, stamp 8, dims, nsec, table) and
c end (magic, NT)
      nt=n1+4+8+isvxnd+1+2*isvxns+2
      do k=1,isvxns
        nt=nt+nsr(k)
      end do
      return
      end


      integer function isvxnrg()
c MBC2026 C-13: nregdmx (pptintdom.inc), the size of the rain-order cursor
      include 'arraysiz.inc'
      include 'pptintdom.inc'
      isvxnrg=nregdmx
      return
      end


      subroutine svxordi
c MBC2026 C-13 (notes/218): once per process (Mainprog.f, before the first
c run): the rain-order cursor of each precipitation domain to 1, as the
c DATA statement of the local it replaces did (Pptevent.f)
      include 'arraysiz.inc'
      include 'pptintdom.inc'
      include 'svxord.inc'
      do k=1,nregdmx
        nstordr(k)=1
      end do
      return
      end


      subroutine svxzero
c MBC2026 C-13 (notes/218): at the start of every run (Mainprog.f, label
c 1000): every flag, count and stamp of /svxst/ to zero, so that nothing a
c previous run of a batch restored is taken as restored by this one
c (round 2: and every value of /svxpv/, before init reads the maps)
      include 'arraysiz.inc'
      include 'statesvx.inc'
      include 'svxprv.inc'
      isvxmi=0
      isvxmp=0
      do k=1,5
        isvxin(k)=0
      end do
      do k=1,8
        isvxrm(k)=0
      end do
      do ns=1,nsubx
        do k=1,isvxnk
          isvxmf(k,ns)=0
          isvxma(k,ns)=0
          isvxmb(k,ns)=0
          isvxrf(k,ns)=0
          isvxra(k,ns)=0
          isvxrb(k,ns)=0
        end do
      end do
      isvxv=0
      isvxpl=0
      isvxlt=0
      isvxcl=0
      isvxfm=0
      isvxhy=0
      isvxhm=0
c MBC2026 C-13b (notes/248): the flags of sections 7 to 9
      isvxwi=0
      isvxag=0
      isvxwc=0
      isvxn1=0
      isvxnt=0
      do k=1,isvxns
        isvxsr(k)=0
        isvxps(k)=0
      end do
      do k=1,8
        isvxsp(k)=0
      end do
      do k=1,isvxnd
        isvxdm(k)=0
      end do
      isvxwt(1)=0
      isvxwt(2)=0
      return
      end


      subroutine svxkey(k,ckx,nsx,nsbx)
c MBC2026 C-13 (notes/218): the name of map key k (svxprv.inc) and the
c number of its slots, nsbx for a map per subarea, 1 for keys 3 and 4
      character*(*) ckx
      character*14 cnkx(8)
      data cnkx/'vegmap','treecovtypemap','herbmap','herbundermap',
     - 'treehtmap','shrubhtmap','trcancvmap','shcancvmap'/
      ckx=cnkx(k)
      nsx=nsbx
      if(k.eq.3.or.k.eq.4)nsx=1
      return
      end


      subroutine svxmapnm(k,ns,cnmx)
c MBC2026 C-13: the deck's file name of map key k for subarea ns (a copy)
      include 'arraysiz.inc'
      include 'filenam.inc'
      character*(*) cnmx
      cnmx=' '
      if(k.eq.1)cnmx=vegmap(ns)
      if(k.eq.2)cnmx=treecovtypemap(ns)
      if(k.eq.3)cnmx=herbmap
      if(k.eq.4)cnmx=herbundermap
      if(k.eq.5)cnmx=treehtmap(ns)
      if(k.eq.6)cnmx=shrubhtmap(ns)
      if(k.eq.7)cnmx=trcancvmap(ns)
      if(k.eq.8)cnmx=shcancvmap(ns)
      return
      end


      subroutine svxbase(cnmx,cbx)
c MBC2026 C-13: a file name without its folders (everything up to the last
c / or backslash removed) and without blanks; for the header only
      character*(*) cnmx,cbx
      character*45 ctx
      ctx=adjustl(cnmx)
      ipx=0
      do i=1,len_trim(ctx)
        if(ctx(i:i).eq.'/'.or.ctx(i:i).eq.char(92))ipx=i
      end do
      cbx=ctx(ipx+1:)
      if(len_trim(cbx).eq.0)cbx='-'
      return
      end


      subroutine svxmk
c MBC2026 C-13 (notes/218): right after init has read simcon.prm (Mainprog.f),
c before mode 5 sets istatesv to 1 for its first pass, mode 4 replaces it
c from statesv.prm, or staterd sets ipopstatesv to 0: keep the deck's values
c for section 6 of the state this run will write
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'svxprv.inc'
      isvxmi=istatesv
      isvxmp=ipopstatesv
      return
      end


      subroutine svxmap(fname)
c MBC2026 C-13 (notes/218, M-255): called by mapread once the values of a
c map are in rarray. Reads only: if fname is the deck's name of one of the
c eight vegetation maps (svxprv.inc), the checksum (the arithmetic of
c svxcks, a and b from zero) of rarray(1:nareat) as bit patterns goes into
c that key's slot with the flag 1. Any other map is ignored.
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'grdvar6.inc'
      include 'svxprv.inc'
      character*(*) fname
      character*45 cnmx
      character*14 ckx
      integer*8 iax8,ibx8,ixx8,imx8
      logical ldnx
      ldnx=.false.
      do k=1,isvxnk
        call svxkey(k,ckx,nsx,nsubar)
        do ns=1,nsx
          call svxmapnm(k,ns,cnmx)
          if(len_trim(cnmx).gt.0)then
            if(trim(adjustl(cnmx)).eq.trim(adjustl(fname)))then
              if(.not.ldnx)then
                imx8=2147483647_8
                iax8=0
                ibx8=0
                do n=1,nareat
                  ixx8=int(transfer(rarray(n),1),8)+2147483648_8
                  iax8=mod(iax8+ixx8,imx8)
                  ibx8=mod(ibx8+iax8,imx8)
                end do
                ldnx=.true.
              end if
              isvxmf(k,ns)=1
              isvxma(k,ns)=int(iax8)
              isvxmb(k,ns)=int(ibx8)
            end if
          end if
        end do
      end do
      return
      end


      subroutine svxordw(iu,nrx)
c MBC2026 C-13: write the rain-order cursor (section 3) after record nrx
      include 'arraysiz.inc'
      include 'pptintdom.inc'
      include 'svxord.inc'
      do k=1,nregdmx
        nrx=nrx+1
        write(iu,rec=nrx)nstordr(k)
      end do
      return
      end


      subroutine svxordr(iu,nrx)
c MBC2026 C-13: read the rain-order cursor (section 3) after record nrx
      include 'arraysiz.inc'
      include 'pptintdom.inc'
      include 'svxord.inc'
      do k=1,nregdmx
        nrx=nrx+1
        read(iu,rec=nrx)nstordr(k)
      end do
      return
      end


      subroutine svxpre
c MBC2026 C-13 (notes/218): before statesv writes, this run's record counts,
c dimensions and stamp, kept in /svxst/ for svxbin, svxseal and svxhdw.
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'landhydr.inc'
      include 'statesvx.inc'
      integer ivsx(8)
      nrgx=isvxnrg()
      call svxcnt(nareat,nsubar,nfacet,nspmx,nptyp,nspcon,nlay,nlfage,
     - nagex,nhydunitmx,nrgx,isvxn1,isvxnt,isvxsr)
c the state belongs to the end of simulated month "month" of year "nyear"
      isvxsp(1)=nyear
      isvxsp(2)=month
      isvxsp(3)=nystrt
      isvxsp(4)=mstrt
      isvxsp(5)=(nyear-nystrt)*12+month-mstrt+1
      isvxsp(6)=iseed
c the checksum is set by svxseal once the file is complete
      isvxsp(7)=0
      isvxsp(8)=0
      isvxdm(1)=nareat
      isvxdm(2)=nsubar
      isvxdm(3)=nfacet
      isvxdm(4)=nspmx
      isvxdm(5)=nptyp
      isvxdm(6)=nspcon
      isvxdm(7)=nlay
      isvxdm(8)=nlfage
      isvxdm(9)=6
      isvxdm(10)=nagex
      isvxdm(11)=nhydunitmx
      isvxdm(12)=nrgx
c wall clock of writing, for the .hdr only (no folder path, no user name)
      call date_and_time(values=ivsx)
      isvxwt(1)=ivsx(1)*10000+ivsx(2)*100+ivsx(3)
      isvxwt(2)=ivsx(5)*10000+ivsx(6)*100+ivsx(7)
      return
      end


      subroutine svxhdw(iu)
c MBC2026 C-13 (notes/218, M-255): header lines from line 9 (format 2), as
c text a person can read; each line starts with its key, then its values.
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'statesvx.inc'
      include 'svxprv.inc'
c MBC2026 C-13b (notes/248): sections 7 to 9 named; 16 characters for
c water_in_transit (csvx was character*14 with ckx)
      character*16 csvx(isvxns)
      character*14 ckx
      character*45 cnmx,cbx
      data csvx/'plant_bins','litter_facets','run_memory',
     - 'hydro_units','herd_memory','provenance',
     - 'water_in_transit','herd_age_memory','woody_covers'/
      write(iu,'(a,i0,a)')' format_version ',isvxvr,
     - '   SAVANNA saved state. Lines 1 to 8 and the first records_body'
     - //' records of the bin file are format 1'
      write(iu,'(a,i8.8,1x,i6.6,a)')' written ',isvxwt(1),isvxwt(2),
     - '   wall-clock date yyyymmdd and time hhmmss of writing. Not in'
     - //' the bin file and compared with nothing'
      write(iu,'(a,i0,1x,i0,a)')' state_end_of ',isvxsp(1),isvxsp(2),
     - '   simulated year and month at whose end the state was taken'
      write(iu,'(a,i0,1x,i0,a)')' run_start ',isvxsp(3),isvxsp(4),
     - '   start year and month of the run that wrote it'
      write(iu,'(a,i0)')' months_simulated ',isvxsp(5)
      write(iu,'(a,i0)')' iseed ',isvxsp(6)
      write(iu,'(a,i0,1x,i0,a)')' checksum ',isvxsp(7),isvxsp(8),
     - '   content checksum a b of the bin file (statesvx.inc)'
c MBC2026 C-13 round 2: section 6, what the state was made on
      write(iu,'(a,i0,1x,i0,a)')' made_by_istatesv ',isvxmi,isvxmp,
     - '   istatesv and ipopstatesv of the run that made it, as its'
     - //' deck gave them'
      write(iu,'(a,i0)')' cell_width_m ',nint(cellw)
      write(iu,'(a,i0,4(1x,i0),a)')' input_state ',(isvxin(k),k=1,5),
     - '   the state that run restored: format (0 none) checksum a b'
     - //' and its state_end_of year month'
      do k=1,isvxnk
        call svxkey(k,ckx,nsx,nsubar)
        do ns=1,nsx
          cbx='-'
          if(isvxmf(k,ns).eq.1)then
            call svxmapnm(k,ns,cnmx)
            call svxbase(cnmx,cbx)
          end if
          write(iu,'(a,a,4(1x,i0),1x,a)')' map ',trim(ckx),ns,
     -     isvxmf(k,ns),isvxma(k,ns),isvxmb(k,ns),trim(cbx)
        end do
      end do
      write(iu,'(a,i0,a)')' records_body ',isvxn1,
     - '   format-1 records of 4 bytes'
      write(iu,'(a,i0,a)')' records_total ',isvxnt,
     - '   records in the bin file with the trailer'
      write(iu,'(a,12(1x,i0),a)')' dimensions',(isvxdm(k),k=1,isvxnd),
     - '   nareat nsubar nfacet nspmx nptyp nspcon nlay nlfage nsizes'
     - //' nagex nhydunitmx nregdmx'
      write(iu,'(a,i0,a)')' sections ',isvxns,
     - '   then one line each: id name records'
      do k=1,isvxns
        write(iu,'(a,i0,1x,a,1x,i0)')' section ',k,
     -   trim(csvx(k)),isvxsr(k)
      end do
      return
      end


      subroutine svxbin(iu,nrec)
c MBC2026 C-13 (notes/218, M-248): after statesv has written the format-1
c body (nrec records on unit iu), write the format-2 trailer, its checksum
c records zero (svxseal fills them). Changes no model variable.
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'grdvar1.inc'
      include 'grdvar3.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'csom.inc'
      include 'fuelmoist.inc'
      include 'fireprm.inc'
      include 'landhydr.inc'
      include 'statesvx.inc'
      include 'svxprv.inc'
      character*14 ckx

      if(nrec.ne.isvxn1)then
        write(*,*)'ERROR: the state writer wrote ',nrec,' format-1 ',
     -   'records where svxcnt counts ',isvxn1,' (Statesv.f)'
        stop 1
      end if

      nrx=nrec
      nrx=nrx+1
      write(iu,rec=nrx)isvxmg
      nrx=nrx+1
      write(iu,rec=nrx)isvxvr
      nrx=nrx+1
      write(iu,rec=nrx)isvxn1
      nrx=nrx+1
      write(iu,rec=nrx)isvxnt
      do k=1,8
        nrx=nrx+1
        write(iu,rec=nrx)isvxsp(k)
      end do
      do k=1,isvxnd
        nrx=nrx+1
        write(iu,rec=nrx)isvxdm(k)
      end do
      nrx=nrx+1
      write(iu,rec=nrx)isvxns
      do k=1,isvxns
        nrx=nrx+1
        write(iu,rec=nrx)k
        nrx=nrx+1
        write(iu,rec=nrx)isvxsr(k)
      end do
      nrxs=nrx

c section 1: plant bins, in the body's loop order
      do narea=1,nareat
        do nsub=1,nsubar
          do nfac=1,nfacet
            nf=nfpnt(nfac,nsub,narea)
            do nsp=1,nspmx
              nrx=nrx+1
              write(iu,rec=nrx)crown(nsp,nf)
              nrx=nrx+1
              write(iu,rec=nrx)seedbank(nsp,nf)
              nrx=nrx+1
              write(iu,rec=nrx)seedbankn(nsp,nf)
              nrx=nrx+1
              write(iu,rec=nrx)fruit(nsp,nf)
              nrx=nrx+1
              write(iu,rec=nrx)fruitn(nsp,nf)
              nrx=nrx+1
              ivx=iseedfall(nsp,nf)
              write(iu,rec=nrx)ivx
              do m=1,nlfage
                nrx=nrx+1
                write(iu,rec=nrx)ageleaf(nsp,m,nf)
              end do
              do n=1,6
                nrx=nrx+1
                write(iu,rec=nrx)dincrt(nsp,n,nf)
              end do
            end do
          end do
        end do
      end do
      call svxend(nrx,nrxs,1)

c section 2: litter per facet
      do narea=1,nareat
        do nsub=1,nsubar
          do nfac=1,nfacet
            nf=nfpnt(nfac,nsub,narea)
            do nl=1,2
              nrx=nrx+1
              write(iu,rec=nrx)sfbrwdc(nl,nf)
            end do
            do nl=1,2
              nrx=nrx+1
              write(iu,rec=nrx)sfbrwde(nl,1,nf)
            end do
            do nl=1,2
              nrx=nrx+1
              write(iu,rec=nrx)strlig(nl,nf)
            end do
          end do
        end do
      end do
      call svxend(nrx,nrxs,2)

c section 3: run memory; first the writing run's ifiremod (fm100 and fm1000
c are computed only with ifiremod=4), then per cell, then the rain-order
c cursor of each precipitation domain
      nrx=nrx+1
      write(iu,rec=nrx)ifiremod
      do narea=1,nareat
        nrx=nrx+1
        ivx=ncrust(narea)
        write(iu,rec=nrx)ivx
        nrx=nrx+1
        ivx=ppt3m(narea)
        write(iu,rec=nrx)ivx
        nrx=nrx+1
        ivx=ppt12m(narea)
        write(iu,rec=nrx)ivx
        nrx=nrx+1
        write(iu,rec=nrx)fm100(narea)
        nrx=nrx+1
        write(iu,rec=nrx)fm1000(narea)
      end do
      call svxordw(iu,nrx)
      call svxend(nrx,nrxs,3)

c section 4: hydrological units
      do nu=1,nhydunitmx
        nrx=nrx+1
        write(iu,rec=nrx)basewater(nu)
      end do
      do n=1,20
        nrx=nrx+1
        write(iu,rec=nrx)husoilwsv(n)
      end do
      do n=1,20
        nrx=nrx+1
        write(iu,rec=nrx)husnowsv(n)
      end do
      do n=1,20
        nrx=nrx+1
        write(iu,rec=nrx)hubasesv(n)
      end do
      call svxend(nrx,nrxs,4)

c section 5 (round 3): herd memory, bwtexp then tforage (svxhm)
      call svxhm(iu,nrx,1)
      call svxend(nrx,nrxs,5)

c section 6: provenance (svxprv.inc)
      nrx=nrx+1
      write(iu,rec=nrx)isvxmi
      nrx=nrx+1
      write(iu,rec=nrx)isvxmp
      nrx=nrx+1
      ivx=nint(cellw)
      write(iu,rec=nrx)ivx
      do k=1,5
        nrx=nrx+1
        write(iu,rec=nrx)isvxin(k)
      end do
      do k=1,isvxnk
        call svxkey(k,ckx,nsx,nsubar)
        do ns=1,nsx
          nrx=nrx+1
          write(iu,rec=nrx)k
          nrx=nrx+1
          write(iu,rec=nrx)ns
          nrx=nrx+1
          write(iu,rec=nrx)isvxmf(k,ns)
          nrx=nrx+1
          write(iu,rec=nrx)isvxma(k,ns)
          nrx=nrx+1
          write(iu,rec=nrx)isvxmb(k,ns)
        end do
      end do
      call svxend(nrx,nrxs,6)

c MBC2026 C-13b (notes/248): format 3, sections 7 to 9 (statesvx.inc)
c section 7: water in transit per cell
      do narea=1,nareat
        nrx=nrx+1
        write(iu,rec=nrx)flowinmm(narea)
      end do
      call svxend(nrx,nrxs,7)
c section 8: herd age memory (svxagm)
      call svxagm(iu,nrx,1)
      call svxend(nrx,nrxs,8)
c section 9: woody covers (svxcvs)
      call svxcvs(iu,nrx,1)
      call svxend(nrx,nrxs,9)

      nrx=nrx+1
      write(iu,rec=nrx)isvxme
      nrx=nrx+1
      write(iu,rec=nrx)isvxnt
      if(nrx.ne.isvxnt)then
        write(*,*)'ERROR: the state writer wrote ',nrx,' records where',
     -   ' svxcnt counts ',isvxnt,' (Statesv.f)'
        stop 1
      end if
      return
      end


      subroutine svxend(nrx,nrxs,ks)
c MBC2026 C-13: after section ks, the record counter must stand where
c svxcnt says the section ends (nrxs = the record before the first section)
      include 'statesvx.inc'
      nexp=nrxs
      do k=1,ks
        nexp=nexp+isvxsr(k)
      end do
      if(nrx.ne.nexp)then
        write(*,*)'ERROR: state file section ',ks,' ends at record ',
     -   nrx,' where svxcnt puts its end at ',nexp,' (Statesv.f)'
        stop 1
      end if
      return
      end


      subroutine svxcks(cfile,nrec,ipa,ipb,ia,ib)
c MBC2026 C-13 (notes/218): the content checksum a, b (statesvx.inc) of the
c first nrec records of the file cfile, with records ipa and ipb taken as
c zero. Read as a stream in blocks; 8-byte integer arithmetic throughout.
      character*(*) cfile
      integer*8 iax8,ibx8,ixx8,imx8
      integer ibufx(65536)
      imx8=2147483647_8
      iax8=0
      ibx8=0
      open(newunit=iux,file=cfile,access='stream',form='unformatted',
     - status='old',action='read')
      ndone=0
      do while(ndone.lt.nrec)
        nbkx=min(65536,nrec-ndone)
        read(iux)(ibufx(j),j=1,nbkx)
        do j=1,nbkx
          krec=ndone+j
          if(krec.eq.ipa.or.krec.eq.ipb)then
            ixx8=2147483648_8
          else
            ixx8=int(ibufx(j),8)+2147483648_8
          end if
          iax8=mod(iax8+ixx8,imx8)
          ibx8=mod(ibx8+iax8,imx8)
        end do
        ndone=ndone+nbkx
      end do
      close(iux)
      ia=int(iax8)
      ib=int(ibx8)
      return
      end


      subroutine svxseal(im)
c MBC2026 C-13 (notes/218): after statesv has closed the finished binary,
c compute its content checksum, write it into the trailer's stamp, and
c append the header's lines from line 9 (format 2) after its 8 lines.
      include 'pathname.inc'
      include 'statesvx.inc'
      character*530 cbx,chx
      if(im.eq.0)then
        cbx=adjustl(outpath//'statesvout.bin')
        chx=adjustl(outpath//'statesvout.hdr')
      else
        cbx=adjustl(outpath//'statesvmid.bin')
        chx=adjustl(outpath//'statesvmid.hdr')
      end if
c the two checksum records: stamp fields 7 and 8
      ipax=isvxn1+4+7
      ipbx=isvxn1+4+8
      call svxcks(trim(cbx),isvxnt,ipax,ipbx,iax,ibx)
      isvxsp(7)=iax
      isvxsp(8)=ibx
      open(2,file=trim(cbx),access='direct',recl=4,status='old')
      write(2,rec=ipax)iax
      write(2,rec=ipbx)ibx
      close(2)
      open(2,file=trim(chx),status='old',position='append')
      call svxhdw(2)
      close(2)
      return
      end


      subroutine svxchk(inar,insb,infc,insp,insc,inly)
c MBC2026 C-13 (notes/218, M-255): called by staterd after it has read the
c eight header lines and before it reads the binary. Decides the format and
c stops the run aloud (stop 1, after a message naming the file, what was
c expected and what was found) on any pair that is not a whole file:
c   format 1: an 8-line statesvout.hdr and a statesvout.bin of exactly N1
c     records, N1 from the header's own counts and this run's nptyp, nagex
c   format 2: the .hdr says 2; the .bin holds the total the .hdr states, has
c     the magic at N1+1, the end magic and NT at the end; both files carry
c     the same stamp, dimensions and section table; the dimensions are this
c     run's (nspcon: the file's own header line 7, which staterd already
c     compares with the run and tolerates, as format 1 does); every section
c     count is what this run's dimensions give; the content checksum
c     recomputed over the .bin equals the trailer's.
c MBC2026 C-13b (notes/248): format 3 is checked the same way, with 9
c sections; a format-2 file with its 6, and its NT without sections 7 to 9.
c A format newer than 3 is refused ("newer than this program").
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'pathname.inc'
      include 'landhydr.inc'
      include 'statesvx.inc'
      include 'svxprv.inc'
      integer*8 isvxbz,iclx0,iclx1,icrx
      integer ihsp(8),ihdm(isvxnd),ihid(isvxns),ihct(isvxns)
      integer nsrx(isvxns),irdm(isvxnd),ihwt(2)
c round 2: section 6 as the header gives it (8 values; per map slot the
c subarea, flag, a, b) and the vegetation map's base name for the console
      integer ihpv(8),ihmv(4,6*nsubx+2)
      character*14 ckx
      character*45 cvgx
      logical lexx
      character*300 lnhx
      character*40 kyhx,cnhx
      character*12 cdmx(isvxnd)
      character*16 cspx(8)
      character*530 cbx
      data cdmx/'nareat','nsubar','nfacet','nspmx','nptyp','nspcon',
     - 'nlay','nlfage','nsizes','nagex','nhydunitmx','nregdmx'/
      data cspx/'state year','state month','start year','start month',
     - 'months simulated','iseed','checksum a','checksum b'/

      isvxv=0
      isvxpl=0
      isvxlt=0
      isvxcl=0
      isvxfm=0
      isvxhy=0
      isvxhm=0

c N1 from the header's own counts (and NT, sections, from this run's)
      nrgx=isvxnrg()
      call svxcnt(inar,insb,infc,insp,nptyp,insc,inly,nlfage,nagex,
     - nhydunitmx,nrgx,n1x,ntx,nsrx)

c the binary's size, in 4-byte records
      cbx=adjustl(statesvpath//'statesvout.bin')
      inquire(file=trim(cbx),exist=lexx,size=isvxbz)
      if(.not.lexx)then
        write(*,*)'ERROR: statesvout.bin was not found in the state ',
     -   'folder (statesvpath)'
        stop 1
      end if
      if(isvxbz.lt.0.or.mod(isvxbz,int(4,8)).ne.0)then
        write(*,*)'ERROR: statesvout.bin is ',isvxbz,' bytes, not a ',
     -   'whole number of 4-byte records'
        stop 1
      end if
      nrfx=int(isvxbz/4)

c the header from line 9: none (format 1), or the format-2 lines
      lnhx=' '
      open(2,file=adjustl(statesvpath//'statesvout.hdr'),status='old')
      do k=1,8
        read(2,'(a)',iostat=iosx)lnhx
        if(iosx.ne.0)then
          write(*,*)'ERROR: statesvout.hdr has fewer than 8 lines'
          stop 1
        end if
      end do
      nlhx=8
      ihv=1
      ih9x=0
      do
        lnhx=' '
        read(2,'(a)',iostat=iosx)lnhx
        if(iosx.ne.0)exit
        nlhx=nlhx+1
        if(len_trim(lnhx).gt.0)then
          ih9x=1
          kyhx=' '
          read(lnhx,*,iostat=iosx)kyhx,ihv
          if(iosx.ne.0.or.kyhx.ne.'format_version')then
            write(*,*)'ERROR: statesvout.hdr line ',nlhx,' should be ',
     -       'its format_version line (format 2) or absent (format 1);',
     -       ' found: ',trim(lnhx)
            stop 1
          end if
          exit
        end if
      end do

      if(ih9x.eq.0)then
c ---- format 1: no line after line 8
        if(nrfx.eq.n1x)then
          close(2)
          isvxv=1
          isvxn1=n1x
c round 2: the lineage of the state this run will write
          isvxin(1)=1
          do k=2,5
            isvxin(k)=0
          end do
          write(*,*)'State file: format 1 (8-line header, ',n1x,
     -     ' records). Pools that a format-1 file does not hold keep'
          write(*,*)'  their initial values (format 2 holds them)'
          return
        end if
        close(2)
        if(nrfx.gt.n1x)then
          open(2,file=trim(cbx),access='direct',recl=4,status='old')
          read(2,rec=n1x+1)ivx
          close(2)
          if(ivx.eq.isvxmg)then
            write(*,*)'ERROR: statesvout.hdr has 8 lines (format 1) but',
     -       ' statesvout.bin carries a format-2 trailer: the header ',
     -       'does not belong to this binary'
            stop 1
          end if
          write(*,*)'ERROR: statesvout.bin holds ',nrfx,' records, ',
     -     'more than the ',n1x,' its 8-line (format 1) header implies'
          stop 1
        end if
        write(*,*)'ERROR: statesvout.bin holds ',nrfx,' records, fewer',
     -   ' than the ',n1x,' its 8-line (format 1) header implies'
        stop 1
      end if

c ---- format 2 or later
      if(ihv.gt.isvxvr)then
        write(*,*)'ERROR: statesvout.hdr says format ',ihv,': the ',
     -   'state file is newer than this program, which reads formats',
     -   ' 1 and ',isvxvr
        stop 1
      end if
c MBC2026 C-13b (notes/248): format 2 or 3 (was isvxvr only)
      if(ihv.ne.2.and.ihv.ne.isvxvr)then
        write(*,*)'ERROR: statesvout.hdr line ',nlhx,' gives format ',
     -   ihv,', which this program does not know (format 1 has no ',
     -   'line 9)'
        stop 1
      end if
c MBC2026 C-13b (notes/248): the sections this file has (nsecx), its NT:
c format 2 has sections 1 to 6 only, so its NT is the format-3 total less
c sections 7 to 9 and their two table records each
      nsecx=isvxns
      if(ihv.eq.2)then
        nsecx=6
        do k=7,isvxns
          ntx=ntx-nsrx(k)-2
        end do
      end if

      call svxln(2,'written',lnhx,nlhx)
      read(lnhx,*,iostat=iosx)kyhx,ihwt(1),ihwt(2)
      call svxlv(iosx,nlhx,lnhx)
      call svxln(2,'state_end_of',lnhx,nlhx)
      read(lnhx,*,iostat=iosx)kyhx,ihsp(1),ihsp(2)
      call svxlv(iosx,nlhx,lnhx)
      call svxln(2,'run_start',lnhx,nlhx)
      read(lnhx,*,iostat=iosx)kyhx,ihsp(3),ihsp(4)
      call svxlv(iosx,nlhx,lnhx)
      call svxln(2,'months_simulated',lnhx,nlhx)
      read(lnhx,*,iostat=iosx)kyhx,ihsp(5)
      call svxlv(iosx,nlhx,lnhx)
      call svxln(2,'iseed',lnhx,nlhx)
      read(lnhx,*,iostat=iosx)kyhx,ihsp(6)
      call svxlv(iosx,nlhx,lnhx)
      call svxln(2,'checksum',lnhx,nlhx)
      read(lnhx,*,iostat=iosx)kyhx,ihsp(7),ihsp(8)
      call svxlv(iosx,nlhx,lnhx)
c round 2: section 6 as text (compared with the binary below)
      call svxln(2,'made_by_istatesv',lnhx,nlhx)
      read(lnhx,*,iostat=iosx)kyhx,ihpv(1),ihpv(2)
      call svxlv(iosx,nlhx,lnhx)
      call svxln(2,'cell_width_m',lnhx,nlhx)
      read(lnhx,*,iostat=iosx)kyhx,ihpv(3)
      call svxlv(iosx,nlhx,lnhx)
      call svxln(2,'input_state',lnhx,nlhx)
      read(lnhx,*,iostat=iosx)kyhx,(ihpv(k),k=4,8)
      call svxlv(iosx,nlhx,lnhx)
      cvgx='-'
      nslx=0
      do k=1,isvxnk
        call svxkey(k,ckx,nsx,nsubar)
        do ns=1,nsx
          nslx=nslx+1
          call svxln(2,'map',lnhx,nlhx)
          read(lnhx,*,iostat=iosx)kyhx,cnhx,(ihmv(j,nslx),j=1,4)
          call svxlv(iosx,nlhx,lnhx)
          if(cnhx.ne.ckx.or.ihmv(1,nslx).ne.ns)then
            write(*,*)'ERROR: statesvout.hdr line ',nlhx,' should be ',
     -       'the map line of ',trim(ckx),' subarea ',ns,'; found: ',
     -       trim(lnhx)
            stop 1
          end if
          if(k.eq.1.and.ns.eq.1)then
            read(lnhx,*,iostat=iosb)kyhx,cnhx,(ivx,j=1,4),cvgx
            if(iosb.ne.0)cvgx='?'
          end if
        end do
      end do
      call svxln(2,'records_body',lnhx,nlhx)
      read(lnhx,*,iostat=iosx)kyhx,ihn1
      call svxlv(iosx,nlhx,lnhx)
      call svxln(2,'records_total',lnhx,nlhx)
      read(lnhx,*,iostat=iosx)kyhx,ihnt
      call svxlv(iosx,nlhx,lnhx)
      call svxln(2,'dimensions',lnhx,nlhx)
      read(lnhx,*,iostat=iosx)kyhx,(ihdm(k),k=1,isvxnd)
      call svxlv(iosx,nlhx,lnhx)
      call svxln(2,'sections',lnhx,nlhx)
      read(lnhx,*,iostat=iosx)kyhx,ihns
      call svxlv(iosx,nlhx,lnhx)
c MBC2026 C-13b (notes/248): nsecx sections (6 or 9), was isvxns (6)
      if(ihns.ne.nsecx)then
        write(*,*)'ERROR: statesvout.hdr lists ',ihns,' sections; ',
     -   'format ',ihv,' has ',nsecx
        stop 1
      end if
      do k=1,nsecx
        call svxln(2,'section',lnhx,nlhx)
        read(lnhx,*,iostat=iosx)kyhx,ihid(k),cnhx,ihct(k)
        call svxlv(iosx,nlhx,lnhx)
      end do
      close(2)

c the header's counts and dimensions against its own first 8 lines and
c against this run
      if(ihn1.ne.n1x)then
        write(*,*)'ERROR: statesvout.hdr gives records_body ',ihn1,
     -   ' where its first 8 lines and this run give N1 = ',n1x
        stop 1
      end if
      irdm(1)=nareat
      irdm(2)=nsubar
      irdm(3)=nfacet
      irdm(4)=nspmx
      irdm(5)=nptyp
      irdm(6)=insc
      irdm(7)=nlay
      irdm(8)=nlfage
      irdm(9)=6
      irdm(10)=nagex
      irdm(11)=nhydunitmx
      irdm(12)=nrgx
      do k=1,isvxnd
        if(ihdm(k).ne.irdm(k))then
          if(k.eq.6)then
            write(*,*)'ERROR: statesvout.hdr dimension nspcon is ',
     -       ihdm(k),'; the header''s line 7 gives ',irdm(k)
          else
            write(*,*)'ERROR: statesvout.hdr dimension ',
     -       trim(cdmx(k)),' is ',ihdm(k),'; this run has ',irdm(k)
          end if
          stop 1
        end if
      end do
c MBC2026 C-13b (notes/248): nsecx, was isvxns
      do k=1,nsecx
        if(ihid(k).ne.k)then
          write(*,*)'ERROR: statesvout.hdr section line ',k,' has id ',
     -     ihid(k),': format ',ihv,' has sections 1 to ',nsecx,
     -     ' in order'
          stop 1
        end if
        if(ihct(k).ne.nsrx(k))then
          write(*,*)'ERROR: statesvout.hdr section ',ihid(k),' has ',
     -     ihct(k),' records; this run''s dimensions give ',nsrx(k)
          stop 1
        end if
      end do
      if(ihnt.ne.ntx)then
        write(*,*)'ERROR: statesvout.hdr gives records_total ',ihnt,
     -   ' where its sections give ',ntx
        stop 1
      end if
c MBC2026 C-13b (notes/248): the header is format 2 or 3 here
      if(nrfx.ne.ihnt)then
        write(*,*)'ERROR: statesvout.bin holds ',nrfx,' records; its ',
     -   'header says ',ihnt
        stop 1
      end if

c the binary's trailer against the header
      open(2,file=trim(cbx),access='direct',recl=4,status='old')
      nrx=n1x+1
      read(2,rec=nrx)ivx
c MBC2026 C-13b (notes/248): format 2 or 3 (was "format 2" only)
      if(ivx.ne.isvxmg)then
        write(*,*)'ERROR: statesvout.bin has no format-2/3 trailer at ',
     -   'record ',nrx,' (found ',ivx,', expected ',isvxmg,') but its',
     -   ' header says format 2 or 3'
        stop 1
      end if
      nrx=nrx+1
      read(2,rec=nrx)ivx
      if(ivx.ne.ihv)call svxbx('format version',ivx,ihv)
      nrx=nrx+1
      read(2,rec=nrx)ivx
      if(ivx.ne.ihn1)call svxbx('records_body',ivx,ihn1)
      nrx=nrx+1
      read(2,rec=nrx)ivx
      if(ivx.ne.ihnt)call svxbx('records_total',ivx,ihnt)
      do k=1,8
        nrx=nrx+1
        read(2,rec=nrx)ibx
        if(ibx.ne.ihsp(k))then
          write(*,*)'ERROR: the stamp differs between statesvout.hdr ',
     -     'and statesvout.bin (',trim(cspx(k)),': ',ihsp(k),' and ',
     -     ibx,')'
          stop 1
        end if
      end do
      do k=1,isvxnd
        nrx=nrx+1
        read(2,rec=nrx)ibx
        if(ibx.ne.ihdm(k))call svxbx(trim(cdmx(k)),ibx,ihdm(k))
      end do
      nrx=nrx+1
      read(2,rec=nrx)ivx
      if(ivx.ne.ihns)call svxbx('number of sections',ivx,ihns)
c MBC2026 C-13b (notes/248): the file's nsecx sections, was isvxns
      do k=1,nsecx
        nrx=nrx+1
        read(2,rec=nrx)ivx
        if(ivx.ne.ihid(k))call svxbx('a section id',ivx,ihid(k))
        nrx=nrx+1
        read(2,rec=nrx)ivx
        if(ivx.ne.ihct(k))call svxbx('a section count',ivx,ihct(k))
      end do
c MBC2026 C-13b (notes/248): the file's nsecx sections, was isvxns
      do k=1,nsecx
        isvxps(k)=nrx+1
        nrx=nrx+ihct(k)
      end do
      nrx=nrx+1
      read(2,rec=nrx)ivx
      if(ivx.ne.isvxme)then
        write(*,*)'ERROR: statesvout.bin has no end mark at record ',
     -   nrx,' (found ',ivx,', expected ',isvxme,')'
        stop 1
      end if
      nrx=nrx+1
      read(2,rec=nrx)ivx
      if(ivx.ne.ihnt.or.nrx.ne.ihnt)
     - call svxbx('the record count at the end',ivx,ihnt)
c round 2: section 6 of the binary against the header's lines for it
      nrx=isvxps(6)-1
      do k=1,8
        nrx=nrx+1
        read(2,rec=nrx)ivx
        if(ivx.ne.ihpv(k))then
          write(*,*)'ERROR: statesvout.hdr and statesvout.bin differ in',
     -     ' section 6 value ',k,' (made_by_istatesv, cell_width_m or',
     -     ' input_state line): ',ihpv(k),' and ',ivx
          stop 1
        end if
      end do
      nslx=0
      do k=1,isvxnk
        call svxkey(k,ckx,nsx,nsubar)
        do ns=1,nsx
          nslx=nslx+1
          do j=0,4
            nrx=nrx+1
            read(2,rec=nrx)ivx
            if(j.eq.0)then
              ihx=k
            else
              ihx=ihmv(j,nslx)
            end if
            if(ivx.ne.ihx)then
              write(*,*)'ERROR: statesvout.hdr and statesvout.bin differ',
     -         ' on the map line of ',trim(ckx),' subarea ',ns,
     -         ' (value ',j+1,' of 5: ',ihx,' and ',ivx,')'
              stop 1
            end if
          end do
        end do
      end do
      close(2)

c the content checksum, recomputed over the whole binary
      call system_clock(iclx0,icrx)
      call svxcks(trim(cbx),ihnt,n1x+4+7,n1x+4+8,iacx,ibcx)
      call system_clock(iclx1)
      if(iacx.ne.ihsp(7).or.ibcx.ne.ihsp(8))then
        write(*,*)'ERROR: statesvout.bin content checksum is ',iacx,
     -   ibcx,'; its trailer says ',ihsp(7),ihsp(8),
     -   ': the file has changed since it was written'
        stop 1
      end if
      secx=real(iclx1-iclx0)/real(max(icrx,int(1,8)))

c MBC2026 C-13b (notes/248): the file's format (2 or 3) and nsecx sections
c (were 2 and isvxns)
      isvxv=ihv
      isvxn1=n1x
      isvxnt=ihnt
      do k=1,8
        isvxsp(k)=ihsp(k)
      end do
      do k=1,nsecx
        isvxsr(k)=ihct(k)
      end do
      write(*,*)'State file: format ',ihv,' (',n1x,' format-1 records, ',
     - nsecx,' sections, ',ihnt,' records), written ',ihwt(1),ihwt(2)
      write(*,*)'  state at the end of month ',ihsp(2),' of ',ihsp(1),
     - ' (run from ',ihsp(4),'/',ihsp(3),', ',ihsp(5),' months, iseed ',
     - ihsp(6),'); checksum verified in ',secx,' s'
c round 2: the lineage of the state this run will write, and how the state
c read was made (printed only: refused on nothing; MBC2026 E-15: svxstm
c compares the stamp with this run and warns on the console)
c MBC2026 C-13b (notes/248): the format read, 2 or 3 (was 2)
      isvxin(1)=ihv
      isvxin(2)=ihsp(7)
      isvxin(3)=ihsp(8)
      isvxin(4)=ihsp(1)
      isvxin(5)=ihsp(2)
      write(*,*)'  made by a run with istatesv ',ihpv(1),' ipopstatesv ',
     - ihpv(2),', cells of ',ihpv(3),' m, from input state format ',
     - ihpv(4),' (',ihpv(5),ihpv(6),', end of ',ihpv(8),'/',ihpv(7),')'
      write(*,*)'  vegetation map of the making run: ',trim(cvgx),
     - ' flag ',ihmv(2,1),' checksum ',ihmv(3,1),ihmv(4,1)
      return
      end


      subroutine svxstm
c MBC2026 E-15 (OQ-016, notes/287): called by staterd once the stamp of
c the state read (svxchk) and its section 6 (svxrd) are in memory, but
c not on mode 5's first pass (istatesv 1). Compares them with this run
c and writes to the console only: a warning line when the run's first
c month is not the month after the state's end, one for each vegetation
c map (svxprv.inc) whose flag or checksum differs from the state's, then
c one summary line. A format-1 file has no stamp: one line says so. The
c run goes on: no stop, and nothing the model computes is changed.
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'statesvx.inc'
      include 'svxprv.inc'
      character*14 ckx
      character*45 cnmx,cbx
      character*7 csmx
c set at every call (-fno-automatic keeps locals between calls)
      ncpx=0
      ndfx=0
      csmx='matches'
      if(isvxv.lt.2)then
        write(*,'(a)')' State stamp: format 1 file, no stamp: start '//
     -   'month and maps not compared'
        return
      end if
c the month after the state's end (December: January of the next year)
      iyex=isvxsp(1)
      imex=isvxsp(2)+1
      if(imex.gt.12)then
        imex=1
        iyex=iyex+1
      end if
      if(nystrt.ne.iyex.or.mstrt.ne.imex)then
        csmx='differs'
        write(*,901)
     -   ' STATE STAMP MISMATCH: start month: the state ends with ',
     -   isvxsp(2),'/',isvxsp(1),', so a run from it starts ',imex,'/',
     -   iyex,'; this run starts ',mstrt,'/',nystrt,'; the run goes on'
      end if
c each map key and slot read by either side: a match is both flags 1 and
c both checksums equal (a different file name alone is not a mismatch)
      do k=1,isvxnk
        call svxkey(k,ckx,nsx,nsubar)
        do ns=1,nsx
          if(isvxrf(k,ns).ne.0.or.isvxmf(k,ns).ne.0)then
            ncpx=ncpx+1
            if(isvxrf(k,ns).ne.1.or.isvxmf(k,ns).ne.1.or.
     -       isvxra(k,ns).ne.isvxma(k,ns).or.
     -       isvxrb(k,ns).ne.isvxmb(k,ns))then
              ndfx=ndfx+1
              cbx='not read by this run'
              if(isvxmf(k,ns).eq.1)then
                call svxmapnm(k,ns,cnmx)
                call svxbase(cnmx,cbx)
              end if
              write(*,902)' STATE STAMP MISMATCH: map ',trim(ckx),
     -         ' subarea ',ns,' (this run: ',trim(cbx),'): state flag ',
     -         isvxrf(k,ns),' checksum ',isvxra(k,ns),isvxrb(k,ns),
     -         '; this run flag ',isvxmf(k,ns),' checksum ',
     -         isvxma(k,ns),isvxmb(k,ns),'; the run goes on'
            end if
          end if
        end do
      end do
      write(*,903)' State stamp compared: start month ',csmx,
     - '; maps compared ',ncpx,', differing ',ndfx
      return
901   format(a,i0,a,i0,a,i0,a,i0,a,i0,a,i0,a)
902   format(a,a,a,i0,a,a,a,i0,a,i0,1x,i0,a,i0,a,i0,1x,i0,a)
903   format(a,a,a,i0,a,i0)
      end


      subroutine svxln(iu,ckey,lnhx,nlhx)
c MBC2026 C-13: read the next line of statesvout.hdr (unit iu); stop aloud
c unless it begins with the key ckey
      character*(*) ckey,lnhx
      character*40 kyhx
      lnhx=' '
      kyhx=' '
      read(iu,'(a)',iostat=iosx)lnhx
      nlhx=nlhx+1
      if(iosx.eq.0)read(lnhx,*,iostat=iosx)kyhx
      if(iosx.ne.0.or.kyhx.ne.ckey)then
        write(*,*)'ERROR: statesvout.hdr line ',nlhx,' should begin ',
     -   'with ',ckey,' (format 2 header); found: ',trim(lnhx)
        stop 1
      end if
      return
      end


      subroutine svxlv(iosx,nlhx,lnhx)
c MBC2026 C-13: stop aloud if the values of a header line could not be read
      character*(*) lnhx
      if(iosx.ne.0)then
        write(*,*)'ERROR: statesvout.hdr line ',nlhx,': its values ',
     -   'cannot be read: ',trim(lnhx)
        stop 1
      end if
      return
      end


      subroutine svxbx(cwhat,ib,ih)
c MBC2026 C-13: a trailer field of statesvout.bin differs from its header
      character*(*) cwhat
      write(*,*)'ERROR: statesvout.bin trailer gives ',cwhat,' = ',ib,
     - '; statesvout.hdr gives ',ih
      stop 1
      end


      subroutine svxrd(iu,insc)
c MBC2026 C-13 (notes/218, M-248): restore the pools of a format-2 file's
c sections, after staterd has read the format-1 body (unit iu is open on
c statesvout.bin). istatesv=5 skips the plant section on its second pass,
c as staterd skips the plant part of the body; on its first pass (staterd
c called with istatesv=1, before the cold initialisation) no section is
c read, because the cold initialisation follows and the second pass reads
c the soil, water and run-memory sections.
c Round 3: section 5 (herd memory) is restored exactly when staterd has just
c restored cond and cwtkg from the same file (its herd block: ipopstatesv 1
c and the file holding herds), and only when the file's herd count insc
c equals this run's. Mode 5's second pass restores cond and cwtkg as modes
c 2 and 3 do, so section 5 follows it there too.
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'grdvar1.inc'
      include 'grdvar3.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'csom.inc'
      include 'fuelmoist.inc'
      include 'landhydr.inc'
      include 'statesvx.inc'
      include 'svxprv.inc'
      character*14 ckx

      if(istatesv.eq.1)then
c MBC2026 C-13b (notes/248): the format read (was the text "format 2")
        write(*,*)'State file format ',isvxv,': sections not read on ',
     -   'this first pass (istatesv=5 reads them on its second pass)'
        return
      end if

c section 1: plant bins
      if(istatesv.ne.5)then
        nrx=isvxps(1)-1
        do narea=1,nareat
          do nsub=1,nsubar
            do nfac=1,nfacet
              nf=nfpnt(nfac,nsub,narea)
              do nsp=1,nspmx
                nrx=nrx+1
                read(iu,rec=nrx)crown(nsp,nf)
                nrx=nrx+1
                read(iu,rec=nrx)seedbank(nsp,nf)
                nrx=nrx+1
                read(iu,rec=nrx)seedbankn(nsp,nf)
                nrx=nrx+1
                read(iu,rec=nrx)fruit(nsp,nf)
                nrx=nrx+1
                read(iu,rec=nrx)fruitn(nsp,nf)
                nrx=nrx+1
                read(iu,rec=nrx)ivx
                iseedfall(nsp,nf)=ivx
                do m=1,nlfage
                  nrx=nrx+1
                  read(iu,rec=nrx)ageleaf(nsp,m,nf)
                end do
                do n=1,6
                  nrx=nrx+1
                  read(iu,rec=nrx)dincrt(nsp,n,nf)
                end do
              end do
            end do
          end do
        end do
        isvxpl=1
      end if

c section 2: litter per facet
      nrx=isvxps(2)-1
      do narea=1,nareat
        do nsub=1,nsubar
          do nfac=1,nfacet
            nf=nfpnt(nfac,nsub,narea)
            do nl=1,2
              nrx=nrx+1
              read(iu,rec=nrx)sfbrwdc(nl,nf)
            end do
            do nl=1,2
              nrx=nrx+1
              read(iu,rec=nrx)sfbrwde(nl,1,nf)
            end do
            do nl=1,2
              nrx=nrx+1
              read(iu,rec=nrx)strlig(nl,nf)
            end do
          end do
        end do
      end do
      isvxlt=1

c section 3: run memory; the fuel moistures only if the writing run
c computed them (ifiremod=4); then the rain-order cursor
      nrx=isvxps(3)
      read(iu,rec=nrx)ifmx
      do narea=1,nareat
        nrx=nrx+1
        read(iu,rec=nrx)ivx
        ncrust(narea)=ivx
        nrx=nrx+1
        read(iu,rec=nrx)ivx
        ppt3m(narea)=ivx
        nrx=nrx+1
        read(iu,rec=nrx)ivx
        ppt12m(narea)=ivx
        nrx=nrx+1
        read(iu,rec=nrx)fmx
        if(ifmx.eq.4)fm100(narea)=fmx
        nrx=nrx+1
        read(iu,rec=nrx)fmx
        if(ifmx.eq.4)fm1000(narea)=fmx
      end do
      call svxordr(iu,nrx)
      isvxcl=1
      if(ifmx.eq.4)isvxfm=1

c section 4: hydrological units
      nrx=isvxps(4)-1
      do nu=1,nhydunitmx
        nrx=nrx+1
        read(iu,rec=nrx)basewater(nu)
      end do
      do n=1,20
        nrx=nrx+1
        read(iu,rec=nrx)husoilwsv(n)
      end do
      do n=1,20
        nrx=nrx+1
        read(iu,rec=nrx)husnowsv(n)
      end do
      do n=1,20
        nrx=nrx+1
        read(iu,rec=nrx)hubasesv(n)
      end do
      isvxhy=1

c section 5 (round 3): herd memory, with cond and cwtkg only
      if(ipopstatesv.eq.1.and.insc.gt.0.and.insc.eq.nspcon)then
        nrx=isvxps(5)-1
        call svxhm(iu,nrx,2)
        isvxhm=1
      end if

c MBC2026 C-13b (notes/248): a format-3 file only. Section 7, the water in
c transit, on this pass (the one that reads sections 2 to 4); section 8,
c the herd age memory (svxagm), under exactly section 5's condition.
c Section 9 is read by svxcv after Mainprog.f's cover loop.
      if(isvxv.eq.3)then
c MBC2026 C-13b (notes/248): section 7 is skipped under istatesv 5 (a
c state put onto other maps), whose water was routed by the writing
c run's maps (the owner's word of 2026-12-05); section 8 as before.
        if(istatesv.ne.5)then
        nrx=isvxps(7)-1
        do narea=1,nareat
          nrx=nrx+1
          read(iu,rec=nrx)flowinmm(narea)
        end do
        isvxwi=1
        end if
        if(ipopstatesv.eq.1.and.insc.gt.0.and.insc.eq.nspcon)then
          nrx=isvxps(8)-1
          call svxagm(iu,nrx,2)
          isvxag=1
        end if
      end if

c section 6 (round 2): how the state read was made, kept apart from this
c run's own provenance (MBC2026 E-15: svxstm compares its map flags and
c checksums with this run's and warns on the console)
      nrx=isvxps(6)-1
      do k=1,8
        nrx=nrx+1
        read(iu,rec=nrx)isvxrm(k)
      end do
      do k=1,isvxnk
        call svxkey(k,ckx,nsx,nsubar)
        do ns=1,nsx
          nrx=nrx+2
          nrx=nrx+1
          read(iu,rec=nrx)isvxrf(k,ns)
          nrx=nrx+1
          read(iu,rec=nrx)isvxra(k,ns)
          nrx=nrx+1
          read(iu,rec=nrx)isvxrb(k,ns)
        end do
      end do

c MBC2026 C-13b (notes/248): the format read and the flags of sections 7 to
c 9 (woody covers is 1 only once svxcv has read section 9, later)
      write(*,*)'State file format ',isvxv,': sections read: plant bins ',
     - isvxpl,', litter ',isvxlt,', run memory ',isvxcl,
     - ' (fuel moisture ',isvxfm,'), hydro units ',isvxhy,
     - ', herd memory ',isvxhm,', water in transit ',isvxwi,
     - ', herd age memory ',isvxag,', woody covers ',isvxwc,
     - ' (0 here; svxcv sets it later for format 3, istatesv 2 or 3)'
      return
      end


      subroutine svxhm(iu,nrx,irwx)
c MBC2026 C-13 round 3 (notes/218): section 5, the herd memory, on unit iu
c after record nrx: irwx 1 writes, 2 reads. bwtexp(1..nspcon) (cndprm.inc),
c then tforage(nscn,narea) for each cell narea = 1..nareat and, within it,
c each herd nscn = 1..nspcon (grdvar5.inc). Reals as their 4-byte records.
c Writing changes no model variable; reading sets only these two arrays.
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'cndprm.inc'
      include 'grdvar5.inc'
      do kscx=1,nspcon
        nrx=nrx+1
        if(irwx.eq.1)write(iu,rec=nrx)bwtexp(kscx)
        if(irwx.eq.2)read(iu,rec=nrx)bwtexp(kscx)
      end do
      do kcax=1,nareat
        do kscx=1,nspcon
          nrx=nrx+1
          if(irwx.eq.1)write(iu,rec=nrx)tforage(kscx,kcax)
          if(irwx.eq.2)read(iu,rec=nrx)tforage(kscx,kcax)
        end do
      end do
      return
      end


      subroutine svxagm(iu,nrx,irwx)
c MBC2026 C-13b (notes/248): section 8 of format 3, the herd age memory, on
c unit iu after record nrx: irwx 1 writes, 2 reads. For each herd nscn =
c 1..nspcon: pagsx(nscn,1..5) (cndprm.inc), then congest(1..24,nscn)
c (popagev.inc), all 24 (Popinage.f and popdage.f set and shift 1 to 12
c only; 13 to 24 are never set and hold 0, and are written so that the
c restore is the whole array). Reals as
c their 4-byte records. Writing changes no model variable; reading sets
c only these two arrays.
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'cndprm.inc'
      include 'popagev.inc'
      do kscx=1,nspcon
        do kagx=1,5
          nrx=nrx+1
          if(irwx.eq.1)write(iu,rec=nrx)pagsx(kscx,kagx)
          if(irwx.eq.2)read(iu,rec=nrx)pagsx(kscx,kagx)
        end do
        do kagx=1,24
          nrx=nrx+1
          if(irwx.eq.1)write(iu,rec=nrx)congest(kagx,kscx)
          if(irwx.eq.2)read(iu,rec=nrx)congest(kagx,kscx)
        end do
      end do
      return
      end


      subroutine svxcvs(iu,nrx,irwx)
c MBC2026 C-13b (notes/248): section 9 of format 3, the woody covers, on
c unit iu after record nrx: irwx 1 writes, 2 reads. For each cell narea =
c 1..nareat and, within it, each subarea nsub = 1..nsubar: wdcvr shcvr
c shcvru trcancvr shcancvr ushcancvr (grdvar3.inc). Reals as their 4-byte
c records. Writing changes no model variable; reading sets only these six.
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'grdvar3.inc'
      do kcax=1,nareat
        do kbx=1,nsubar
          nrx=nrx+1
          if(irwx.eq.1)write(iu,rec=nrx)wdcvr(kbx,kcax)
          if(irwx.eq.2)read(iu,rec=nrx)wdcvr(kbx,kcax)
          nrx=nrx+1
          if(irwx.eq.1)write(iu,rec=nrx)shcvr(kbx,kcax)
          if(irwx.eq.2)read(iu,rec=nrx)shcvr(kbx,kcax)
          nrx=nrx+1
          if(irwx.eq.1)write(iu,rec=nrx)shcvru(kbx,kcax)
          if(irwx.eq.2)read(iu,rec=nrx)shcvru(kbx,kcax)
          nrx=nrx+1
          if(irwx.eq.1)write(iu,rec=nrx)trcancvr(kbx,kcax)
          if(irwx.eq.2)read(iu,rec=nrx)trcancvr(kbx,kcax)
          nrx=nrx+1
          if(irwx.eq.1)write(iu,rec=nrx)shcancvr(kbx,kcax)
          if(irwx.eq.2)read(iu,rec=nrx)shcancvr(kbx,kcax)
          nrx=nrx+1
          if(irwx.eq.1)write(iu,rec=nrx)ushcancvr(kbx,kcax)
          if(irwx.eq.2)read(iu,rec=nrx)ushcancvr(kbx,kcax)
        end do
      end do
      return
      end


      subroutine svxcv
c MBC2026 C-13b (notes/248): restore section 9 of a format-3 file, the six
c woody covers of every subarea of every cell, after Mainprog.f has
c recomputed the covers from the restored plants (its cover loop), so that
c the run starts with the covers the writing run last computed. Called by
c Mainprog.f only for isvxv=3 and istatesv 2 or 3. Re-opens
c statesvout.bin, which svxchk checked earlier in this run; a file changed
c between that check and this read is not guarded. Sets only the six cover
c arrays (svxcvs) and isvxwc.
      include 'arraysiz.inc'
      include 'pathname.inc'
      include 'statesvx.inc'
      character*530 cbx
      cbx=adjustl(statesvpath//'statesvout.bin')
      open(newunit=iux,file=trim(cbx),access='direct',recl=4,
     - status='old',action='read')
      nrx=isvxps(9)-1
      call svxcvs(iux,nrx,2)
      close(iux)
c (no record check here: svxcvs reads nareat x nsubar x 6 records, the
c count svxchk already matched to the file's section table)
      isvxwc=1
      write(*,*)'State file format 3: section 9 read after the cover ',
     - 'recompute: woody covers ',isvxwc
      return
      end
