      subroutine lgczst
c zero the step accumulators and counters of every account
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer i,j,k,p,r,a
      do i=1,lgc_ni
        lgc_itl(i)=0.d0
        do k=1,lgc_nk
          do j=1,3
            lgc_itf(i,j,k)=0.d0
          end do
        end do
      end do
      do a=1,lgc_na
        do p=1,lgc_np
          lgc_bsl(p,a)=0.d0
          do k=1,lgc_nk
            do j=1,3
              lgc_bsf(p,j,k,a)=0.d0
            end do
          end do
        end do
        do r=1,lgc_nr
          lgc_brl(r,a)=0.d0
          do k=1,lgc_nk
            do j=1,3
              lgc_brf(r,j,k,a)=0.d0
            end do
          end do
        end do
        do i=1,6
          lgc_dgl(i,a)=0.d0
          do k=1,lgc_nk
            do j=1,3
              lgc_dgf(i,j,k,a)=0.d0
            end do
          end do
        end do
        lgc_nnan(a)=0
        lgc_nnani(a)=0
        lgc_nbad(a)=0
      end do
      return
      end


      logical function lgcfin(x)
c true if x is a finite number
      double precision x
      lgcfin=(x.eq.x).and.(abs(x).le.huge(x))
      return
      end


      subroutine lgcsl(nf,vg,icnt)
c carbon at one location, by stock entry: plant pool p of group g (1-3) at
c (g-1)*11+p, soil pools at 34-44, orphan at 45; icnt=1 counts non-finite values;
c lgc_vab gets the same entries summed as magnitudes (the BR_ULP scale, lgccls)
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'state.inc'
      include 'csom.inc'
      include 'species.inc'
      include 'plprm.inc'
      include 'lgc.inc'
      integer nf,icnt,i,nsp,ns,ig,ib,p
      double precision vg(lgc_nst),x(11)
      logical lgcfin
      do i=1,lgc_nst
        vg(i)=0.d0
        lgc_vab(i)=0.d0
      end do
      do nsp=1,nspmx
        ns=nspec(nsp,nf)
        x(1)=dble(gbiom(nsp,nf))
        x(2)=dble(wood(nsp,nf))
        x(3)=dble(woodcrs(nsp,nf))
        x(4)=dble(root(nsp,nf))
        x(5)=dble(rootcrs(nsp,nf))
        x(6)=dble(crown(nsp,nf))
        x(7)=dble(rsrvs(nsp,nf))
        x(8)=dble(dedb(nsp,nf))
        x(9)=dble(flowerseed(nsp,nf))
        x(10)=dble(fruit(nsp,nf))
        x(11)=dble(seedbank(nsp,nf))
        if(ns.gt.0)then
          ig=nwdysp(ns)
          if(ig.lt.0.or.ig.gt.2)then
            ig=min(max(ig,0),2)
            if(icnt.eq.1)lgc_nbad(1)=lgc_nbad(1)+1
          end if
          ib=ig*11
        else
          ib=-1
        end if
        do p=1,11
          if(lgcfin(x(p)))then
            if(ib.ge.0)then
              vg(ib+p)=vg(ib+p)+0.4d0*x(p)
              lgc_vab(ib+p)=lgc_vab(ib+p)+abs(0.4d0*x(p))
            else
              vg(45)=vg(45)+0.4d0*x(p)
              lgc_vab(45)=lgc_vab(45)+abs(0.4d0*x(p))
            end if
          else
            if(icnt.eq.1)lgc_nnan(1)=lgc_nnan(1)+1
          end if
        end do
      end do
      x(1)=dble(smetcis(1,nf))
      x(2)=dble(smetcis(2,nf))
      x(3)=dble(sstrcis(1,nf))
      x(4)=dble(sstrcis(2,nf))
      x(5)=dble(ssom1ci(1,nf))
      x(6)=dble(ssom1ci(2,nf))
      x(7)=dble(ssom2ci(nf))
      x(8)=dble(ssom3ci(nf))
      x(9)=dble(sfbrwdc(1,nf))
      x(10)=dble(scrswdc(1,nf))
      x(11)=dble(scrswdc(2,nf))
      do p=1,11
        if(lgcfin(x(p)))then
          vg(33+p)=x(p)
          lgc_vab(33+p)=abs(x(p))
        else
          if(icnt.eq.1)lgc_nnan(1)=lgc_nnan(1)+1
        end if
      end do
      return
      end


      subroutine lgcsln(nf,vg,icnt)
c nitrogen at one location, by stock entry: plant N pool p of group g (1-3) at
c (g-1)*5+p, soil N pools at 16-29, orphan at 30; icnt=1 counts non-finite values;
c lgc_vab gets the same entries summed as magnitudes (the BR_ULP scale, lgccls)
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'state.inc'
      include 'csom.inc'
      include 'species.inc'
      include 'plprm.inc'
      include 'lgc.inc'
      integer nf,icnt,i,nsp,ns,ig,ib,p
      double precision vg(lgc_nst),x(14)
      logical lgcfin
      do i=1,30
        vg(i)=0.d0
        lgc_vab(i)=0.d0
      end do
      do nsp=1,nspmx
        ns=nspec(nsp,nf)
        x(1)=dble(plantn(nsp,nf))
        x(2)=dble(dedn(nsp,nf))
        x(3)=dble(flowerseedn(nsp,nf))
        x(4)=dble(fruitn(nsp,nf))
        x(5)=dble(seedbankn(nsp,nf))
        if(ns.gt.0)then
          ig=nwdysp(ns)
          if(ig.lt.0.or.ig.gt.2)then
            ig=min(max(ig,0),2)
            if(icnt.eq.1)lgc_nbad(2)=lgc_nbad(2)+1
          end if
          ib=ig*5
        else
          ib=-1
        end if
        do p=1,5
          if(lgcfin(x(p)))then
            if(ib.ge.0)then
              vg(ib+p)=vg(ib+p)+x(p)
              lgc_vab(ib+p)=lgc_vab(ib+p)+abs(x(p))
            else
              vg(30)=vg(30)+x(p)
              lgc_vab(30)=lgc_vab(30)+abs(x(p))
            end if
          else
            if(icnt.eq.1)lgc_nnan(2)=lgc_nnan(2)+1
          end if
        end do
      end do
      x(1)=dble(sminerl(1,1,nf))
      x(2)=dble(sminerl(2,1,nf))
      x(3)=dble(sminerl(3,1,nf))
      x(4)=dble(smetabe(1,1,nf))
      x(5)=dble(smetabe(2,1,nf))
      x(6)=dble(sstruce(1,1,nf))
      x(7)=dble(sstruce(2,1,nf))
      x(8)=dble(ssom1e(1,1,nf))
      x(9)=dble(ssom1e(2,1,nf))
      x(10)=dble(ssom2e(1,nf))
      x(11)=dble(ssom3e(1,nf))
      x(12)=dble(sfbrwde(1,1,nf))
      x(13)=dble(scrswde(1,1,nf))
      x(14)=dble(scrswde(2,1,nf))
      do p=1,14
        if(lgcfin(x(p)))then
          vg(15+p)=x(p)
          lgc_vab(15+p)=abs(x(p))
        else
          if(icnt.eq.1)lgc_nnan(2)=lgc_nnan(2)+1
        end if
      end do
      return
      end


      subroutine lgcslw(nfac,nsub,narea,vg,icnt)
c water at one facet, by stock entry (1-3 soil layers, 4 snowpack, 5 lateral
c inflow in transit), each a depth on the facet x the facet's cover (cvrfac);
c the caller multiplies by subcvr; icnt=1 counts non-finite values
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'state.inc'
      include 'landhydr.inc'
      include 'lgc.inc'
      integer nfac,nsub,narea,icnt,nf,p
      double precision vg(lgc_nst),x(5),c
      real cvrfac
      logical lgcfin
      nf=nfpnt(nfac,nsub,narea)
c cvrfac (CVRFAC.F) is the one model function the ledger calls: read-only, it
c writes nothing (src/ledger_gen/README.md, "The one model function")
      c=dble(cvrfac(nfac,nsub,narea))
      x(1)=dble(swatr(1,nf))
      x(2)=dble(swatr(2,nf))
      x(3)=dble(swatr(3,nf))
      x(4)=dble(snowat(nf))
      x(5)=dble(flowinmm(narea))
      do p=1,5
        vg(p)=0.d0
        lgc_vab(p)=0.d0
        if(lgcfin(x(p)))then
          vg(p)=x(p)*c
          lgc_vab(p)=abs(vg(p))
        else
          if(icnt.eq.1)lgc_nnan(3)=lgc_nnan(3)+1
        end if
      end do
      return
      end


      subroutine lgcsla(a,nfac,nf,vg,icnt)
c the stock entries of account a at facet nfac (location nf) of the cell in
c context (lgc_sb, lgc_ar)
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer a,nfac,nf,icnt
      double precision vg(lgc_nst)
      if(a.eq.1)then
        call lgcsl(nf,vg,icnt)
      elseif(a.eq.2)then
        call lgcsln(nf,vg,icnt)
      else
        call lgcslw(nfac,lgc_sb,lgc_ar,vg,icnt)
      end if
      return
      end


      subroutine lgcpl(a,vg,v)
c stock entries of account a to its pools (plant pools summed over groups;
c the orphan account from the last entry; the node pool is 0)
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer a,p,npl,nso
      double precision vg(lgc_nst),v(lgc_np)
      npl=lgc_npl(a)
      nso=lgc_nso(a)
      do p=1,npl
        v(p)=vg(p)+vg(npl+p)+vg(2*npl+p)
      end do
      do p=npl+1,npl+nso
        v(p)=vg(2*npl+p)
      end do
      if(lgc_nor(a).gt.0)v(lgc_nor(a))=vg(lgc_nsta(a))
      if(lgc_nnd(a).gt.0)v(lgc_nnd(a))=0.d0
      return
      end


      subroutine lgcsnp(icnt)
c stocks of the landscape and of the hand-budget cells' facets, now, for
c every account that is on
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'lgc.inc'
      integer icnt,narea,nsub,nfac,nf,i,j,k,a
      double precision vg(lgc_nst),w
      do a=1,lgc_na
        do i=1,lgc_nst
          lgc_stl(i,a)=0.d0
          do k=1,lgc_nk
            do j=1,3
              lgc_stf(i,j,k,a)=0.d0
            end do
          end do
        end do
      end do
      do narea=1,nareat
        if(nstp(1,narea).ne.0)then
          k=lgc_foc(narea)
          do nsub=1,nsubar
            if(subcvr(nsub,narea).gt.0.)then
              w=dble(subcvr(nsub,narea))
              do nfac=1,nfacet
                nf=nfpnt(nfac,nsub,narea)
                do a=1,lgc_na
                  if(lgc_aon(a).ne.0)then
                    if(a.eq.1)call lgcsl(nf,vg,icnt)
                    if(a.eq.2)call lgcsln(nf,vg,icnt)
                    if(a.eq.3)call lgcslw(nfac,nsub,narea,vg,icnt)
                    do i=1,lgc_nsta(a)
                      lgc_stl(i,a)=lgc_stl(i,a)+vg(i)*w
                      if(k.gt.0)lgc_stf(i,nfac,k,a)=lgc_stf(i,nfac,k,a)+
     -                 vg(i)*w
                    end do
                  end if
                end do
              end do
            end if
          end do
        end if
      end do
      return
      end


      subroutine lgcstp(ntim)
c end of a weekly step (Svland.f, after firemgmt): stocks, residuals, rows
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer ntim
      if(lgc_on.eq.0)return
      lgc_step=lgc_step+1
      call lgcsnp(1)
      call lgcwra(ntim,0)
      call lgczst
      return
      end


      subroutine lgcwra(ntim,init)
c write the step's rows of every account that is on: landscape, then for each
c hand-budget cell its three facets and the cell; init=1 (step 0) first sets
c the start stocks to now
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'grdvar3.inc'
      include 'grdvar4.inc'
      include 'lgc.inc'
      integer ntim,init,k,f,i,p,r,na,nr4,nc4,lgcrc,a
      double precision v(lgc_np),vgc(lgc_nst),s0c(lgc_np),itc(lgc_ni),
     - bsc(lgc_np),brc(lgc_nr),dgc(6),cov,sc
      do a=1,lgc_na
      if(lgc_aon(a).ne.0)then
      if(init.eq.1)then
        call lgcpl(a,lgc_stl(1,a),lgc_s0l(1,a))
        do k=1,lgc_nfc
          do f=1,3
            call lgcpl(a,lgc_stf(1,f,k,a),lgc_s0f(1,f,k,a))
          end do
        end do
      end if
      sc=1.d0/dble(max(nareas,1))
      call lgcrow(a,ntim,0,0,0,0,0,sc,1.d0,lgc_stl(1,a),lgc_s0l(1,a),
     - lgc_itl,lgc_bsl(1,a),lgc_brl(1,a),lgc_dgl(1,a))
      call lgcpl(a,lgc_stl(1,a),v)
      do p=1,lgc_npa(a)
        lgc_s0l(p,a)=v(p)
      end do
      do k=1,lgc_nfc
        na=lgc_fcel(k)
        nr4=lgcrc(na,1)
        nc4=lgcrc(na,2)
        do i=1,lgc_nst
          vgc(i)=0.d0
        end do
        do p=1,lgc_np
          s0c(p)=0.d0
          bsc(p)=0.d0
        end do
        do i=1,lgc_ni
          itc(i)=0.d0
        end do
        do r=1,lgc_nr
          brc(r)=0.d0
        end do
        do i=1,6
          dgc(i)=0.d0
        end do
        do f=1,3
          if(f.eq.1)cov=1.d0-dble(wdcvr(1,na))-dble(shcvr(1,na))
          if(f.eq.2)cov=dble(wdcvr(1,na))
          if(f.eq.3)cov=dble(shcvr(1,na))
          cov=cov*dble(subcvr(1,na))
          call lgcrow(a,ntim,k,f,na,nr4,nc4,1.d0,cov,
     -     lgc_stf(1,f,k,a),lgc_s0f(1,f,k,a),lgc_itf(1,f,k),
     -     lgc_bsf(1,f,k,a),lgc_brf(1,f,k,a),lgc_dgf(1,f,k,a))
          do i=1,lgc_nst
            vgc(i)=vgc(i)+lgc_stf(i,f,k,a)
          end do
          do p=1,lgc_np
            s0c(p)=s0c(p)+lgc_s0f(p,f,k,a)
            bsc(p)=bsc(p)+lgc_bsf(p,f,k,a)
          end do
          do i=1,lgc_ni
            itc(i)=itc(i)+lgc_itf(i,f,k)
          end do
          do r=1,lgc_nr
            brc(r)=brc(r)+lgc_brf(r,f,k,a)
          end do
          if(lgc_dgf(1,f,k,a).gt.dgc(1))then
            do i=1,3
              dgc(i)=lgc_dgf(i,f,k,a)
            end do
          end if
          if(lgc_dgf(4,f,k,a).gt.dgc(4))then
            do i=4,6
              dgc(i)=lgc_dgf(i,f,k,a)
            end do
          end if
          call lgcpl(a,lgc_stf(1,f,k,a),v)
          do p=1,lgc_npa(a)
            lgc_s0f(p,f,k,a)=v(p)
          end do
        end do
        cov=dble(subcvr(1,na))
        call lgcrow(a,ntim,k,0,na,nr4,nc4,1.d0,cov,vgc,s0c,itc,bsc,brc,
     -   dgc)
      end do
      end if
      end do
      return
      end


      subroutine lgcrow(a,ntim,iscope,ifac,na,irow,icol,sc,cov,vg,s0,it,
     - bs,br,dg)
c one record of account a: ifac = 1-3 for a facet row, 0 for the cell or the
c landscape; sc scales every amount (1/nareas for the landscape). The column
c order is the generated header's (lgchdr; src/ledger_gen/columns_*.csv)
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'lgc.inc'
      integer a,ntim,iscope,ifac,na,irow,icol,i,p,j,is,id,np,nact,nta,
     - ntb,k
      double precision sc,cov,vg(lgc_nst),s0(lgc_np),it(lgc_ni),
     - bs(lgc_np),br(lgc_nr),dg(6)
      double precision v(lgc_np),eff(lgc_np),rv(lgc_nrvmx),ds,cpl,
     - cmx,cl,cla,clm,xm,un,splant,ssoil
      np=lgc_npa(a)
      nact=lgc_nact(a)
      nta=lgc_nta(a)
      ntb=lgc_ntb(a)
      call lgcpl(a,vg,v)
      do p=1,np
        eff(p)=0.d0
      end do
      xm=0.d0
      un=0.d0
      do i=lgc_ia1(a),lgc_ia2(a)
        is=lgc_isrc(i)
        id=lgc_idst(i)
        if(is.gt.0)eff(is)=eff(is)-it(i)
        if(id.gt.0)eff(id)=eff(id)+it(i)
        xm=xm+lgc_xc(i)*it(i)
        un=un+lgc_ua(i)*it(i)
      end do
      cpl=0.d0
      cmx=0.d0
      cl=0.d0
      cla=0.d0
      clm=0.d0
      ds=0.d0
      do p=1,np
        cpl=cpl+(v(p)-s0(p)-bs(p))
        cmx=max(cmx,abs(v(p)-s0(p)-bs(p)))
        cl=cl+(v(p)-s0(p)-eff(p))
        if(p.le.nact)then
          cla=cla+(v(p)-s0(p)-eff(p))
          ds=ds+(v(p)-s0(p))
        end if
        clm=max(clm,abs(v(p)-s0(p)-eff(p)))
      end do
      splant=0.d0
      ssoil=0.d0
      do p=1,nta
        splant=splant+v(p)
      end do
      do p=nta+1,nta+ntb
        ssoil=ssoil+v(p)
      end do
      rv(1)=cov
      j=1
      do i=1,lgc_nsta(a)
        j=j+1
        rv(j)=vg(i)*sc
      end do
      if(lgc_nor(a).gt.0)then
c carbon and nitrogen: PLANT, SOIL, SYS, SYS_OR, PLANT0, SOIL0, OR0
        rv(j+1)=splant*sc
        rv(j+2)=ssoil*sc
        rv(j+3)=(splant+ssoil)*sc
        rv(j+4)=(splant+ssoil+v(lgc_nor(a)))*sc
        rv(j+5)=0.d0
        rv(j+6)=0.d0
        do p=1,nta
          rv(j+5)=rv(j+5)+s0(p)*sc
        end do
        do p=nta+1,nta+ntb
          rv(j+6)=rv(j+6)+s0(p)*sc
        end do
        rv(j+7)=s0(lgc_nor(a))*sc
        j=j+7
      else
c water: SOIL, SURFACE, SYS, SOIL0, SURFACE0
        rv(j+1)=splant*sc
        rv(j+2)=ssoil*sc
        rv(j+3)=(splant+ssoil)*sc
        rv(j+4)=0.d0
        rv(j+5)=0.d0
        do p=1,nta
          rv(j+4)=rv(j+4)+s0(p)*sc
        end do
        do p=nta+1,nta+ntb
          rv(j+5)=rv(j+5)+s0(p)*sc
        end do
        j=j+5
      end if
      do i=lgc_ia1(a),lgc_ia2(a)
        j=j+1
        rv(j)=it(i)*sc
      end do
      rv(j+1)=cpl*sc
      rv(j+2)=cmx*sc
      rv(j+3)=cl*sc
      rv(j+4)=cla*sc
      rv(j+5)=clm*sc
      rv(j+6)=(ds-xm)*sc
      rv(j+7)=un*sc
      j=j+7
      do k=1,lgc_nrta(a)
        j=j+1
        rv(j)=br(lgc_rta(k,a))*sc
      end do
      do i=1,6
        rv(j+i)=dg(i)
      end do
      rv(j+7)=dble(lgc_nnan(a))
      rv(j+8)=dble(lgc_nnani(a))
      rv(j+9)=dble(lgc_nbad(a))
      j=j+9
c MBC2026 C-5 (notes/210): the first field is the account's row layout
c version, lgc_ver(a) (set by lgcacs from gen_lgc.R), no longer the
c literal 1 for every account
      write(lgc_unt(a),700)lgc_ver(a),nyear,month,ntim,lgc_step,iscope,
     - na,irow,icol,ifac,(rv(i),i=1,j)
700   format(i0,9(',',i0),*(:',',es17.9e3))
      return
      end


      subroutine lgcbk(it,xd,nf)
c book amount xd (model units) of item it at location nf: x conversion
c (0.4 for biomass), x weight (sub-area cover; for water also the booking
c facet's cover, lgc_ww), to the landscape, to the hand-budget facet, and to
c the open bracket's per-pool sums of the item's account
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer it,nf,ifc,f,is,id,a
      double precision xd,v,wf,fl
      logical lgcfin
      a=lgc_ac(it)
      if(lgc_aon(a).eq.0)return
      if(.not.lgcfin(xd))then
        lgc_nnani(a)=lgc_nnani(a)+1
        return
      end if
      ifc=0
      do f=1,3
        if(lgc_fl(f).eq.nf)ifc=f
      end do
      if(ifc.eq.0)lgc_nbad(a)=lgc_nbad(a)+1
      v=xd*lgc_cv(it)
      wf=1.d0
      if(lgc_pw(it).eq.0)then
        if(a.eq.3.and.ifc.gt.0)then
          v=v*lgc_ww(ifc)
          wf=lgc_ww(ifc)
        else
          v=v*lgc_wt
          wf=lgc_wt
        end if
      end if
      lgc_itl(it)=lgc_itl(it)+v
      if(ifc.gt.0)then
        if(lgc_fki.gt.0)lgc_itf(it,ifc,lgc_fki)=
     -   lgc_itf(it,ifc,lgc_fki)+v
        if(lgc_rt(a).gt.0.and.lgc_rt(a).ne.21)then
          is=lgc_isrc(it)
          id=lgc_idst(it)
          if(is.gt.0)lgc_ra(is,ifc,a)=lgc_ra(is,ifc,a)-v
          if(id.gt.0)lgc_ra(id,ifc,a)=lgc_ra(id,ifc,a)+v
          if(is.gt.0)lgc_rab(is,ifc,a)=lgc_rab(is,ifc,a)+abs(v)
          if(id.gt.0)lgc_rab(id,ifc,a)=lgc_rab(id,ifc,a)+abs(v)
c the subnormal floor of the rounding this booking can carry: its amount and
c the pool's update are each single-precision results, each off by at most
c half the subnormal spacing 2**-150, in ledger units x conversion x weight
          fl=lgc_h149*lgc_cv(it)*wf
          if(is.gt.0)lgc_rfl(is,ifc,a)=lgc_rfl(is,ifc,a)+fl
          if(id.gt.0)lgc_rfl(id,ifc,a)=lgc_rfl(id,ifc,a)+fl
        end if
      end if
      return
      end


      subroutine lgcb(it,x,nf)
c book a single-precision model amount
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer it,nf
      real x
      if(lgc_on.eq.0)return
      call lgcbk(it,dble(x),nf)
      return
      end


      subroutine lgcbd(it,xd,nf)
c book a double-precision amount
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer it,nf
      double precision xd
      if(lgc_on.eq.0)return
      call lgcbk(it,xd,nf)
      return
      end


      subroutine lgcbg(it,x,nf,nspt)
c book a group-split item: column it (herb), it+1 (shrub) or it+2 (tree)
      include 'arraysiz.inc'
      include 'plprm.inc'
      include 'lgc.inc'
      integer it,nf,nspt,ig,a
      real x
      if(lgc_on.eq.0)return
      a=lgc_ac(it)
      ig=0
      if(nspt.gt.0)ig=nwdysp(nspt)
      if(ig.lt.0.or.ig.gt.2)then
        if(lgc_aon(a).ne.0)lgc_nbad(a)=lgc_nbad(a)+1
        ig=min(max(ig,0),2)
      end if
      call lgcbk(it+ig,dble(x),nf)
      return
      end


      subroutine lgcopn(ir,narea,nsub,nf)
c open the bracket of routine ir around a call: context (cell, facets, weights,
c hand-budget index), then for every account that is on and brackets routine
c ir, the before-snapshot of facet nf, or of every facet of the cell if nf=0
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'grdvar3.inc'
      include 'lgc.inc'
      integer ir,narea,nsub,nf,f,p,a,iex
      double precision vg(lgc_nst),v(lgc_np),va(lgc_np)
      real cvrfac
      if(lgc_on.eq.0)return
      lgc_ar=narea
      lgc_sb=nsub
      do f=1,3
        lgc_fl(f)=nfpnt(f,nsub,narea)
      end do
      lgc_wt=dble(subcvr(nsub,narea))
      lgc_fki=lgc_foc(narea)
      if(lgc_aon(3).ne.0)then
        do f=1,3
          lgc_ww(f)=0.d0
c cvrfac (CVRFAC.F) is the one model function the ledger calls: read-only, it
c writes nothing (src/ledger_gen/README.md, "The one model function")
          if(f.le.nfacet)lgc_ww(f)=dble(cvrfac(f,nsub,narea))*lgc_wt
        end do
      end if
      iex=0
      if(nf.gt.0)then
        do f=1,3
          if(lgc_fl(f).eq.nf)iex=f
        end do
      end if
      do a=1,lgc_na
        if(lgc_aon(a).ne.0.and.lgc_rm(ir,a).ne.0)then
          if(lgc_rt(a).ne.0)lgc_nbad(a)=lgc_nbad(a)+1
          if(nf.gt.0.and.iex.eq.0)lgc_nbad(a)=lgc_nbad(a)+1
          lgc_rt(a)=ir
          lgc_ex(a)=iex
          do f=1,3
            do p=1,lgc_np
              lgc_ra(p,f,a)=0.d0
              lgc_rab(p,f,a)=0.d0
              lgc_rfl(p,f,a)=0.d0
              lgc_b0(p,f,a)=0.d0
              lgc_b0a(p,f,a)=0.d0
            end do
            if(f.le.nfacet.and.(iex.eq.0.or.iex.eq.f))then
              call lgcsla(a,f,lgc_fl(f),vg,0)
              call lgcpl(a,vg,v)
              call lgcpl(a,lgc_vab,va)
              do p=1,lgc_npa(a)
                lgc_b0(p,f,a)=v(p)
                lgc_b0a(p,f,a)=va(p)
              end do
            end if
          end do
        end if
      end do
      return
      end


      subroutine lgccls(ir)
c close the bracket: for each account in it, the measured change of each pool
c (after - before) goes to the COMPLETE sums; minus the items booked inside it
c gives BR_<ir>. Water at a cover recalculation (fireresp 10, woodycvr 11):
c the measured change is the cover-change item W_COV_<pool> (M-150)
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'lgc.inc'
      integer ir,f,p,a,nnd
      double precision vg(lgc_nst),v(lgc_np),va(lgc_np),d,rs,rm,rsum,ru,
     - rf,rmu
      integer imp,imu
      if(lgc_on.eq.0)return
      do a=1,lgc_na
      if(lgc_aon(a).ne.0.and.lgc_rm(ir,a).ne.0)then
      if(lgc_rt(a).ne.ir)then
        lgc_nbad(a)=lgc_nbad(a)+1
        lgc_rt(a)=0
      else
      nnd=lgc_nnd(a)
      do f=1,3
        rsum=0.d0
        rm=0.d0
        rmu=0.d0
        imp=0
        imu=0
        if(f.le.nfacet.and.(lgc_ex(a).eq.0.or.lgc_ex(a).eq.f))then
          call lgcsla(a,f,lgc_fl(f),vg,0)
          call lgcpl(a,vg,v)
          call lgcpl(a,lgc_vab,va)
          do p=1,lgc_npa(a)
            if(p.ne.nnd)then
            d=(v(p)-lgc_b0(p,f,a))*lgc_wt
            if(a.eq.3.and.(ir.eq.10.or.ir.eq.11).and.d.ne.0.d0)
     -       call lgcwcv(p,f,d)
            lgc_bsl(p,a)=lgc_bsl(p,a)+d
            if(lgc_fki.gt.0)lgc_bsf(p,f,lgc_fki,a)=
     -       lgc_bsf(p,f,lgc_fki,a)+d
            rs=d-lgc_ra(p,f,a)
            rsum=rsum+rs
            if(abs(rs).gt.rm)then
              rm=abs(rs)
              imp=p
            end if
c the residual in half-spacings of the single-precision numbers involved:
c half the spacing near x is at most 2**-24 x |x| (5.96e-8) for a normal number
c and exactly 2**-150 for a subnormal one (|x| < 2**-126), so the scale is
c 2**-24 x (pool size + booked amounts) + 2**-149 per booking on the pool
c (lgc_rfl: its amount and the pool's update, one subnormal half-spacing each).
c The pool's size is the sum of the magnitudes of its bins' values (va,
c lgc_b0a), not the magnitude of their sum: each bin is rounded at its own size,
c and bins of opposite sign (negative fruit and seed-bank N) cancel in the sum
            rf=max(va(p),lgc_b0a(p,f,a))*lgc_wt+lgc_rab(p,f,a)
            ru=abs(rs)/(rf*5.9604644775390625d-8+lgc_rfl(p,f,a)+
     -       1.d-300)
            if(abs(rs).gt.0.d0.and.ru.gt.rmu)then
              rmu=ru
              imu=p
            end if
            end if
          end do
        else
          do p=1,lgc_npa(a)
            if(p.ne.nnd.and.lgc_ra(p,f,a).ne.0.d0)then
              lgc_nbad(a)=lgc_nbad(a)+1
              rsum=rsum-lgc_ra(p,f,a)
              if(abs(lgc_ra(p,f,a)).gt.rm)then
                rm=abs(lgc_ra(p,f,a))
                imp=p
              end if
            end if
          end do
        end if
        lgc_brl(ir,a)=lgc_brl(ir,a)+rsum
        call lgcdgu(lgc_dgl(1,a),rm,ir,imp,rmu,imu)
        if(lgc_fki.gt.0)then
          lgc_brf(ir,f,lgc_fki,a)=lgc_brf(ir,f,lgc_fki,a)+rsum
          call lgcdgu(lgc_dgf(1,f,lgc_fki,a),rm,ir,imp,rmu,imu)
        end if
      end do
      lgc_rt(a)=0
      end if
      end if
      end do
      return
      end


      subroutine lgcdgu(dg,rm,ir,imp,rmu,imu)
c keep the step's largest bracket residual and largest half-ulp ratio
      double precision dg(6),rm,rmu
      integer ir,imp,imu
      if(rm.gt.dg(1))then
        dg(1)=rm
        dg(2)=dble(ir)
        dg(3)=dble(imp)
      end if
      if(rmu.gt.dg(4))then
        dg(4)=rmu
        dg(5)=dble(ir)
        dg(6)=dble(imu)
      end if
      return
      end


      subroutine lgcsv(nsp,nf)
c save one bin's plant pools (biomass and N) before a block of clamps or resets
      include 'arraysiz.inc'
      include 'state.inc'
      include 'lgc.inc'
      integer nsp,nf
      if(lgc_on.eq.0)return
      lgc_sv(1)=dble(gbiom(nsp,nf))
      lgc_sv(2)=dble(wood(nsp,nf))
      lgc_sv(3)=dble(woodcrs(nsp,nf))
      lgc_sv(4)=dble(root(nsp,nf))
      lgc_sv(5)=dble(rootcrs(nsp,nf))
      lgc_sv(6)=dble(crown(nsp,nf))
      lgc_sv(7)=dble(rsrvs(nsp,nf))
      lgc_sv(8)=dble(dedb(nsp,nf))
      lgc_sv(9)=dble(flowerseed(nsp,nf))
      lgc_sv(10)=dble(fruit(nsp,nf))
      lgc_sv(11)=dble(seedbank(nsp,nf))
      lgc_svn(1)=dble(plantn(nsp,nf))
      lgc_svn(2)=dble(dedn(nsp,nf))
      lgc_svn(3)=dble(flowerseedn(nsp,nf))
      lgc_svn(4)=dble(fruitn(nsp,nf))
      lgc_svn(5)=dble(seedbankn(nsp,nf))
      return
      end


      subroutine lgcdf(ifam,ipn,nsp,nf)
c book (after - before) of each plant pool of the bin as family ifam (U items,
c one per pool), and the positive and negative parts as ipn, ipn+1; then the
c same for the bin's plant N pools as the nitrogen family paired with ifam
      include 'arraysiz.inc'
      include 'state.inc'
      include 'species.inc'
      include 'lgc.inc'
      integer ifam,ipn,nsp,nf,p,jfam,jpn
      double precision x(11),d
      if(lgc_on.eq.0)return
      if(lgc_aon(1).ne.0)then
      if(nspec(nsp,nf).eq.0)lgc_nbad(1)=lgc_nbad(1)+1
      x(1)=dble(gbiom(nsp,nf))
      x(2)=dble(wood(nsp,nf))
      x(3)=dble(woodcrs(nsp,nf))
      x(4)=dble(root(nsp,nf))
      x(5)=dble(rootcrs(nsp,nf))
      x(6)=dble(crown(nsp,nf))
      x(7)=dble(rsrvs(nsp,nf))
      x(8)=dble(dedb(nsp,nf))
      x(9)=dble(flowerseed(nsp,nf))
      x(10)=dble(fruit(nsp,nf))
      x(11)=dble(seedbank(nsp,nf))
      do p=1,11
        d=x(p)-lgc_sv(p)
        if(d.ne.0.d0)then
          call lgcbk(ifam+p-1,d,nf)
          if(ipn.gt.0)then
            if(d.gt.0.d0)then
              call lgcbk(ipn,d,nf)
            else
              call lgcbk(ipn+1,d,nf)
            end if
          end if
        end if
      end do
      end if
      if(lgc_aon(2).ne.0)then
        call lgcnfm(ifam,jfam,jpn)
        if(jfam.gt.0)then
          if(nspec(nsp,nf).eq.0)lgc_nbad(2)=lgc_nbad(2)+1
          x(1)=dble(plantn(nsp,nf))
          x(2)=dble(dedn(nsp,nf))
          x(3)=dble(flowerseedn(nsp,nf))
          x(4)=dble(fruitn(nsp,nf))
          x(5)=dble(seedbankn(nsp,nf))
          do p=1,5
            d=x(p)-lgc_svn(p)
            if(d.ne.0.d0)then
              call lgcbk(jfam+p-1,d,nf)
              if(jpn.gt.0)then
                if(d.gt.0.d0)then
                  call lgcbk(jpn,d,nf)
                else
                  call lgcbk(jpn+1,d,nf)
                end if
              end if
            end if
          end do
        end if
      end if
      return
      end


      subroutine lgcpre(x)
c note a value before a statement that may clamp or reset it
      include 'arraysiz.inc'
      include 'lgc.inc'
      real x
      if(lgc_on.eq.0)return
      lgc_t1=dble(x)
      return
      end


      subroutine lgcdec(it,x,nf)
c book (noted value - x) as item it: the amount a statement took off
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer it,nf
      real x
      if(lgc_on.eq.0)return
      call lgcbk(it,lgc_t1-dble(x),nf)
      return
      end


      subroutine lgcinc(it,x,nf)
c book (x - noted value) as item it: the amount a statement added (or, if
c negative, took off)
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer it,nf
      real x
      if(lgc_on.eq.0)return
      call lgcbk(it,dble(x)-lgc_t1,nf)
      return
      end


      subroutine lgcns1(nsp,nf)
c note a bin's species slot before Treepop.f may remove it
      include 'arraysiz.inc'
      include 'species.inc'
      include 'lgc.inc'
      integer nsp,nf
      if(lgc_on.eq.0)return
      lgc_nsv=nspec(nsp,nf)
      return
      end


      subroutine lgcns2(nsp,nf)
c if the slot was just removed, what the bin still holds (carbon and N)
c becomes orphaned
      include 'arraysiz.inc'
      include 'state.inc'
      include 'species.inc'
      include 'lgc.inc'
      integer nsp,nf
      if(lgc_on.eq.0)return
      if(lgc_nsv.ne.0.and.nspec(nsp,nf).eq.0)then
        call lgcbk(lgc_fmo,dble(gbiom(nsp,nf)),nf)
        call lgcbk(lgc_fmo+1,dble(wood(nsp,nf)),nf)
        call lgcbk(lgc_fmo+2,dble(woodcrs(nsp,nf)),nf)
        call lgcbk(lgc_fmo+3,dble(root(nsp,nf)),nf)
        call lgcbk(lgc_fmo+4,dble(rootcrs(nsp,nf)),nf)
        call lgcbk(lgc_fmo+5,dble(crown(nsp,nf)),nf)
        call lgcbk(lgc_fmo+6,dble(rsrvs(nsp,nf)),nf)
        call lgcbk(lgc_fmo+7,dble(dedb(nsp,nf)),nf)
        call lgcbk(lgc_fmo+8,dble(flowerseed(nsp,nf)),nf)
        call lgcbk(lgc_fmo+9,dble(fruit(nsp,nf)),nf)
        call lgcbk(lgc_fmo+10,dble(seedbank(nsp,nf)),nf)
        call lgcbk(lgc_nfo,dble(plantn(nsp,nf)),nf)
        call lgcbk(lgc_nfo+1,dble(dedn(nsp,nf)),nf)
        call lgcbk(lgc_nfo+2,dble(flowerseedn(nsp,nf)),nf)
        call lgcbk(lgc_nfo+3,dble(fruitn(nsp,nf)),nf)
        call lgcbk(lgc_nfo+4,dble(seedbankn(nsp,nf)),nf)
      end if
      lgc_nsv=0
      return
      end


      subroutine lgcts(ip,flw,nsp,nfsrc,nfsnk)
c SMASSTR.F: plant pool ip moved from location nfsrc to the same bin at nfsnk;
c out of the orphan account if the source bin has no species slot, into it if
c the sink bin has none
      include 'arraysiz.inc'
      include 'species.inc'
      include 'lgc.inc'
      integer ip,nsp,nfsrc,nfsnk
      real flw
      if(lgc_on.eq.0)return
      if(nspec(nsp,nfsrc).gt.0)then
        call lgcbk(lgc_fmts+ip-1,-dble(flw),nfsrc)
      else
        call lgcbk(lgc_tsor,-dble(flw),nfsrc)
      end if
      if(nspec(nsp,nfsnk).gt.0)then
        call lgcbk(lgc_fmts+ip-1,dble(flw),nfsnk)
      else
        call lgcbk(lgc_tsor,dble(flw),nfsnk)
      end if
      return
      end


      subroutine lgctss(ip,flw,nfsrc,nfsnk)
c SMASSTR.F: soil pool ip (12-22) moved from location nfsrc to nfsnk
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer ip,nfsrc,nfsnk
      real flw
      if(lgc_on.eq.0)return
      call lgcbk(lgc_fmts+ip-1,-dble(flw),nfsrc)
      call lgcbk(lgc_fmts+ip-1,dble(flw),nfsnk)
      return
      end


      subroutine lgctsn(ip,flw,nsp,nfsrc,nfsnk)
c SMASSTR.F: plant N pool ip (1-5) moved from location nfsrc to the same bin at
c nfsnk; out of / into the orphan account as in lgcts
      include 'arraysiz.inc'
      include 'species.inc'
      include 'lgc.inc'
      integer ip,nsp,nfsrc,nfsnk
      real flw
      if(lgc_on.eq.0)return
      if(nspec(nsp,nfsrc).gt.0)then
        call lgcbk(lgc_nfts+ip-1,-dble(flw),nfsrc)
      else
        call lgcbk(lgc_ntsor,-dble(flw),nfsrc)
      end if
      if(nspec(nsp,nfsnk).gt.0)then
        call lgcbk(lgc_nfts+ip-1,dble(flw),nfsnk)
      else
        call lgcbk(lgc_ntsor,dble(flw),nfsnk)
      end if
      return
      end


      subroutine lgctsm(ip,flw,nfsrc,nfsnk)
c SMASSTR.F: soil N pool ip (6-19) moved from location nfsrc to nfsnk
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer ip,nfsrc,nfsnk
      real flw
      if(lgc_on.eq.0)return
      call lgcbk(lgc_nfts+ip-1,-dble(flw),nfsrc)
      call lgcbk(lgc_nfts+ip-1,dble(flw),nfsnk)
      return
      end


      subroutine lgcd4(ib,nf,out,r1,r2,co2)
c a decomposition step with two receivers: donor loss, receivers, CO2
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer ib,nf
      real out,r1,r2,co2
      if(lgc_on.eq.0)return
      call lgcbk(ib,dble(out),nf)
      call lgcbk(ib+1,dble(r1),nf)
      call lgcbk(ib+2,dble(r2),nf)
      call lgcbk(ib+3,dble(co2),nf)
      return
      end


      subroutine lgcd3(ib,nf,out,r1,co2)
c a decomposition step with one receiver
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer ib,nf
      real out,r1,co2
      if(lgc_on.eq.0)return
      call lgcbk(ib,dble(out),nf)
      call lgcbk(ib+1,dble(r1),nf)
      call lgcbk(ib+2,dble(co2),nf)
      return
      end


      subroutine lgcdlg(ic,nl,nf,out,r1,r2,c1,c2)
c declig.f: ic=0 structural litter of layer nl, 1 fine branches, 2 coarse wood,
c 3 coarse roots; CO2 = co2los1 + co2los2
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer ic,nl,nf,js,ib
      real out,r1,r2,c1,c2
      if(lgc_on.eq.0)return
      if(ic.eq.0)then
        js=nl
      else
        js=ic+2
      end if
      if(js.lt.1.or.js.gt.5)then
        if(lgc_aon(1).ne.0)lgc_nbad(1)=lgc_nbad(1)+1
        return
      end if
      ib=lgc_dlg+(js-1)*4
      call lgcbk(ib,dble(out),nf)
      call lgcbk(ib+1,dble(r1),nf)
      call lgcbk(ib+2,dble(r2),nf)
      call lgcbk(ib+3,dble(c1)+dble(c2),nf)
      return
      end


      subroutine lgcnmn(nf,gm,ai,dnet)
c the ledger's own mineralisation sums: gross (gm), immobilised (ai), and the
c decomposition's net change of mineral N (dnet)
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer nf
      double precision gm,ai,dnet
      call lgcbk(lgc_nmgl,gm,nf)
      call lgcbk(lgc_nmil,ai,nf)
      call lgcbk(lgc_nmnl,dnet,nf)
      return
      end


      subroutine lgcn1(l,nf,tndec,d2,d3,smn,sim)
c decomp.f, active organic N of layer l: released tndec to mineral N, d2 and
c d3 taken into slow and passive organic N; the model's mineral change is
c smn - sim
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer l,nf,ib
      real tndec,d2,d3,smn,sim
      if(lgc_on.eq.0)return
      if(lgc_aon(2).eq.0)return
      ib=lgc_ndn1+(l-1)*3
      call lgcbk(ib,dble(tndec),nf)
      call lgcbk(ib+1,dble(d2),nf)
      call lgcbk(ib+2,dble(d3),nf)
      call lgcnmn(nf,dble(tndec),dble(d2)+dble(d3),dble(smn)-dble(sim))
      return
      end


      subroutine lgcn2(l,nf,tndec,d1,smn,sim)
c decomp.f, metabolic litter N of layer l: released tndec, d1 taken into
c active organic N
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer l,nf,ib
      real tndec,d1,smn,sim
      if(lgc_on.eq.0)return
      if(lgc_aon(2).eq.0)return
      ib=lgc_ndm+(l-1)*2
      call lgcbk(ib,dble(tndec),nf)
      call lgcbk(ib+1,dble(d1),nf)
      call lgcnmn(nf,dble(tndec),dble(d1),dble(smn)-dble(sim))
      return
      end


      subroutine lgcn3(nf,tndec,d1,d3,smn,sim)
c decomp.f, slow organic N (soil layer): released tndec, d1 and d3 taken into
c active and passive organic N
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer nf
      real tndec,d1,d3,smn,sim
      if(lgc_on.eq.0)return
      if(lgc_aon(2).eq.0)return
      call lgcbk(lgc_nd2,dble(tndec),nf)
      call lgcbk(lgc_nd2+1,dble(d1),nf)
      call lgcbk(lgc_nd2+2,dble(d3),nf)
      call lgcnmn(nf,dble(tndec),dble(d1)+dble(d3),dble(smn)-dble(sim))
      return
      end


      subroutine lgcn4(nf,tndec,d1,smn)
c decomp.f, passive organic N (soil layer): released tndec, d1 taken into
c active organic N; the model adds smn = tndec - d1 to mineral N
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer nf
      real tndec,d1,smn
      if(lgc_on.eq.0)return
      if(lgc_aon(2).eq.0)return
      call lgcbk(lgc_nd3,dble(tndec),nf)
      call lgcbk(lgc_nd3+1,dble(d1),nf)
      call lgcnmn(nf,dble(tndec),dble(d1),dble(smn))
      return
      end


      subroutine lgcniv(l,nf,decn)
c decomp.f, invertebrate decay: structural litter N of layer l to mineral N
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer l,nf
      real decn
      if(lgc_on.eq.0)return
      if(lgc_aon(2).eq.0)return
      call lgcbk(lgc_ninv+l-1,dble(decn),nf)
      call lgcnmn(nf,dble(decn),0.d0,dble(decn))
      return
      end


      subroutine lgcdln(ic,nl,nf,tndec,d1,d2,sim)
c declig.f, nitrogen: the donor's N released tndec, d1 and d2 taken into
c active and slow organic N, the model's mineral change -sim; the unbooked
c rest of the mineral change is _K = -sim - (tndec - d1 - d2)
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer ic,nl,nf,js,ib
      real tndec,d1,d2,sim
      double precision xk
      if(lgc_on.eq.0)return
      if(lgc_aon(2).eq.0)return
      if(ic.eq.0)then
        js=nl
      else
        js=ic+2
      end if
      if(js.lt.1.or.js.gt.5)then
        lgc_nbad(2)=lgc_nbad(2)+1
        return
      end if
      ib=lgc_ndt+(js-1)*4
      xk=-dble(sim)-(dble(tndec)-dble(d1)-dble(d2))
      call lgcbk(ib,dble(tndec),nf)
      call lgcbk(ib+1,dble(d1),nf)
      call lgcbk(ib+2,dble(d2),nf)
      call lgcbk(ib+3,xk,nf)
      call lgcnmn(nf,dble(tndec),dble(d1)+dble(d2),-dble(sim))
      return
      end


      subroutine lgcln(it,dthc,dthn,nf)
c decomp.f, plant N to litter: N as passed to partlitr (item it) when the
c carbon is positive, else LN_SKIP (the N is never passed)
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer it,nf
      real dthc,dthn
      if(lgc_on.eq.0)return
      if(dthc.gt.0.)then
        call lgcbk(it,dble(dthn),nf)
      elseif(dthn.ne.0.)then
        call lgcbk(lgc_nlnsk,dble(dthn),nf)
      end if
      return
      end


      subroutine lgcwnf(nf)
c Water.f: the location of the snowpack about to be updated by snowpak
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer nf
      if(lgc_on.eq.0)return
      lgc_wnf=nf
      return
      end


      subroutine lgcwsk(x)
c Snow.f: book (snowpack after the clamp - before) as W_SNK
      include 'arraysiz.inc'
      include 'lgc.inc'
      real x
      if(lgc_on.eq.0)return
      call lgcbk(lgc_wsnk,dble(x)-lgc_t1,lgc_wnf)
      return
      end


      subroutine lgcwpg(nsub,nfac,nf)
c swupdate: the surface water lost in the partition, apostrunwt - sum of the
c infiltration - the routed drainage (M-227), as W_PGAP
      include 'arraysiz.inc'
      include 'watrfl.inc'
      include 'lgc.inc'
      integer nsub,nfac,nf,l
      double precision g
      if(lgc_on.eq.0)return
c MBC2026 C-8a (notes/230): the routed drainage before the frozen-soil
c diversion (apostrunwt x pdrain 3), so diverted water is booked once
      g=dble(apostrunwt(nsub,nfac))-dble(apostrunwt(nsub,nfac)*
     - pdrain(nsub,nfac,3))
      do l=1,3
        g=g-dble(awinfl(nsub,nfac,l))
      end do
      call lgcbk(lgc_wpgap,g,nf)
      return
      end


      subroutine lgcwdr(drn,nf)
c swupdate: drainage after the update, layer 1 to 2, 2 to 3, out of 3
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer nf
      real drn(3)
      if(lgc_on.eq.0)return
      call lgcbk(lgc_wd12,dble(drn(1)),nf)
      call lgcbk(lgc_wd23,dble(drn(2)),nf)
      call lgcbk(lgc_wdrn3,dble(drn(3)),nf)
      return
      end


      subroutine lgcwcv(p,f,d)
c lgccls, water at a cover recalculation: the measured change d of pool p at
c facet f is booked as the cover-change item W_COV_<pool> (already weighted)
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer p,f,it
      double precision d
      it=lgc_wcov+p-1
      lgc_itl(it)=lgc_itl(it)+d
      if(lgc_fki.gt.0)lgc_itf(it,f,lgc_fki)=lgc_itf(it,f,lgc_fki)+d
      lgc_ra(p,f,3)=lgc_ra(p,f,3)+d
      lgc_rab(p,f,3)=lgc_rab(p,f,3)+abs(d)
      return
      end


      subroutine lgcwro
c Svland.f, before rediswater: open the landscape bracket of the water
c account (routine 21); note every cell's lateral inflow in transit
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'grdvar2.inc'
      include 'landhydr.inc'
      include 'lgc.inc'
      integer narea
      if(lgc_on.eq.0)return
      if(lgc_aon(3).eq.0)return
      if(lgc_rt(3).ne.0)lgc_nbad(3)=lgc_nbad(3)+1
      lgc_rt(3)=21
      do narea=1,nareat
        lgc_fsv(narea)=flowinmm(narea)
        lgc_fbk(narea)=0.d0
      end do
      return
      end


      subroutine lgcwrc
c Svland.f, after rediswater: close the landscape bracket: each simulated
c cell's measured change of the transit pool (spread over its facets by cover)
c to the COMPLETE sums, minus the amounts booked for that cell to BR_rediswater
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'landhydr.inc'
      include 'lgc.inc'
      integer narea,f,k
      double precision d,bk,w,df,rs,rf,ru,rm,rmu
      real cvrfac
      if(lgc_on.eq.0)return
      if(lgc_aon(3).eq.0)return
      if(lgc_rt(3).ne.21)then
        lgc_nbad(3)=lgc_nbad(3)+1
        lgc_rt(3)=0
        return
      end if
      do narea=1,nareat
        if(nstp(1,narea).ne.0)then
          d=dble(flowinmm(narea))-dble(lgc_fsv(narea))
          bk=lgc_fbk(narea)
          if(d.ne.0.d0.or.bk.ne.0.d0)then
            k=lgc_foc(narea)
            do f=1,nfacet
c cvrfac (CVRFAC.F) is the one model function the ledger calls: read-only, it
c writes nothing (src/ledger_gen/README.md, "The one model function")
              w=dble(cvrfac(f,1,narea))*dble(subcvr(1,narea))
              df=d*w
              rs=(d-bk)*w
              lgc_bsl(5,3)=lgc_bsl(5,3)+df
              lgc_brl(21,3)=lgc_brl(21,3)+rs
              rm=abs(rs)
              rf=(max(abs(dble(flowinmm(narea))),
     -         abs(dble(lgc_fsv(narea))))+abs(bk))*w
c as in lgccls; at most two statements set a cell's flowinmm (rediswater.f:70,
c :123), each off by at most the subnormal half-spacing 2**-150: floor 2**-149 x w
              ru=rm/(rf*5.9604644775390625d-8+lgc_h149*w+1.d-300)
              rmu=0.d0
              if(rm.gt.0.d0)rmu=ru
              call lgcdgu(lgc_dgl(1,3),rm,21,5,rmu,5)
              if(k.gt.0)then
                lgc_bsf(5,f,k,3)=lgc_bsf(5,f,k,3)+df
                lgc_brf(21,f,k,3)=lgc_brf(21,f,k,3)+rs
                call lgcdgu(lgc_dgf(1,f,k,3),rm,21,5,rmu,5)
              end if
            end do
          end if
        end if
      end do
      lgc_rt(3)=0
      return
      end


      subroutine lgcwf0(narea)
c rediswater.f: note the cell's lateral inflow before a statement sets it
      include 'arraysiz.inc'
      include 'landhydr.inc'
      include 'lgc.inc'
      integer narea
      if(lgc_on.eq.0)return
      lgc_t1=dble(flowinmm(narea))
      return
      end


      subroutine lgcwf1(narea,iw)
c rediswater.f: after the statement, book for the cell, spread over its facets
c by cover: iw=1 (overwrite, rediswater.f:70) W_FLCLR = -before and
c W_FLNEW = after; iw=2 (drainage added, :123) W_FLDRN = after - before
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'landhydr.inc'
      include 'lgc.inc'
      integer narea,iw,f
      double precision x,w
      real cvrfac
      if(lgc_on.eq.0)return
      if(lgc_aon(3).eq.0)return
      x=dble(flowinmm(narea))
      lgc_ar=narea
      lgc_sb=1
      do f=1,3
        lgc_fl(f)=nfpnt(f,1,narea)
      end do
      lgc_wt=dble(subcvr(1,narea))
      lgc_fki=lgc_foc(narea)
      do f=1,nfacet
c cvrfac (CVRFAC.F) is the one model function the ledger calls: read-only, it
c writes nothing (src/ledger_gen/README.md, "The one model function")
        w=dble(cvrfac(f,1,narea))*lgc_wt
        if(iw.eq.1)then
          call lgcbk(lgc_wfclr,-lgc_t1*w,lgc_fl(f))
          call lgcbk(lgc_wfnew,x*w,lgc_fl(f))
        else
          call lgcbk(lgc_wfdrn,(x-lgc_t1)*w,lgc_fl(f))
        end if
      end do
      lgc_fbk(narea)=lgc_fbk(narea)+(x-lgc_t1)
      return
      end


      subroutine lgcwrv(fib,dib)
c rediswater.f: the band volumes it distributes this step (m3), as mm over
c the simulated area (landscape only; W_RDVOL)
      include 'arraysiz.inc'
      include 'runcon.inc'
      include 'landhydr.inc'
      include 'lgc.inc'
      real fib(3,nhunit),dib(3,nhunit)
      integer nunit,b
      double precision v
      if(lgc_on.eq.0)return
      if(lgc_aon(3).eq.0)return
      v=0.d0
      do nunit=1,nhydunitmx
        if(ncellhydunit(nunit).gt.0)then
          do b=1,nbandsunit(nunit)
            v=v+dble(fib(b,nunit))+dble(dib(b,nunit))
          end do
        end if
      end do
      lgc_itl(lgc_wrdvl)=lgc_itl(lgc_wrdvl)+v/(dble(cellsz)*1.d3)
      return
      end


      subroutine lgcndv(iop)
c around ndviread (Svland.f, monthly, only if ndvigrn=1): the landscape-wide
c overwrite of plant pools, booked as NV_<pool> (carbon) and NVN_<pool>
c (nitrogen) = after - before; any other pool's change goes to BR_ndvi
      include 'arraysiz.inc'
      include 'lgc.inc'
      integer iop,p,k,f,a,ifm,ipn
      double precision v(lgc_np),d
      if(lgc_on.eq.0)return
      if(iop.eq.1)then
        call lgcsnp(0)
        do a=1,2
          call lgcpl(a,lgc_stl(1,a),lgc_dvl(1,a))
          do k=1,lgc_nfc
            do f=1,3
              call lgcpl(a,lgc_stf(1,f,k,a),lgc_dvf(1,f,k,a))
            end do
          end do
        end do
        return
      end if
      call lgcsnp(0)
      do a=1,2
      if(lgc_aon(a).ne.0)then
      if(a.eq.1)then
        ifm=lgc_fmnv
        ipn=lgc_pnnv
      else
        ifm=lgc_nfnv
        ipn=lgc_npnnv
      end if
      call lgcpl(a,lgc_stl(1,a),v)
      do p=1,lgc_npa(a)
        d=v(p)-lgc_dvl(p,a)
        lgc_bsl(p,a)=lgc_bsl(p,a)+d
        if(p.le.lgc_npl(a))then
          lgc_itl(ifm+p-1)=lgc_itl(ifm+p-1)+d
          if(d.gt.0.d0)lgc_itl(ipn)=lgc_itl(ipn)+d
          if(d.lt.0.d0)lgc_itl(ipn+1)=lgc_itl(ipn+1)+d
        else
          lgc_brl(12,a)=lgc_brl(12,a)+d
        end if
      end do
      do k=1,lgc_nfc
        do f=1,3
          call lgcpl(a,lgc_stf(1,f,k,a),v)
          do p=1,lgc_npa(a)
            d=v(p)-lgc_dvf(p,f,k,a)
            lgc_bsf(p,f,k,a)=lgc_bsf(p,f,k,a)+d
            if(p.le.lgc_npl(a))then
              lgc_itf(ifm+p-1,f,k)=lgc_itf(ifm+p-1,f,k)+d
            else
              lgc_brf(12,f,k,a)=lgc_brf(12,f,k,a)+d
            end if
          end do
        end do
      end do
      end if
      end do
      return
      end
