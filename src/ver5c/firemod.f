      subroutine firemod(nf,nfac,nsub,narea,scorchht_wind, flameht2,
     - spreadrate_m,cfb,rsc,ros,icrown,fli_kwm,flen_m)
c interface savanna model with fire model

      include 'arraysiz.inc'
      include 'templit.inc'
      include 'grdvar1.inc'
      include 'grdvar2.inc'
      include 'grdvar3.inc'
      include 'species.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'csom.inc'
      include 'wdprm.inc'
      include 'plprm.inc'
      include 'watrfl.inc'
      include 'slprm.inc'
      include 'runcon.inc'
      include 'fuelmoist.inc'
      include 'pathname.inc'
      include 'fireburn.inc'
      common/temp/nsub1,nfac1,narea1



      if(nfac.gt.1)then

        totnum=0
        totht=0
        totbr=0
        totlf=0
        canbotmin=100000
        canbotavg=0
        do nsp=1,nspmx
          nspt=nspec(nsp,nf)
          if(nspt.gt.0)then
            if(nwdysp(nspt).ge.1)then
 
              do n=1,6
                nsiz=npsize(n,nsp,nfac,nsub)
c  canopy bulk density - include tree size plants only
                if(cantop(nsiz,nspt).gt.2.)then
c MBC2026 S49: was cdiam(n,nspt) - the 1st dim is the SIZE CLASS nsiz (=npsize(n,
c ..) at :40), not the raw cohort counter n; twin Treerep.f:59 + this routine's
c cantop/canbot(nsiz,nspt) use nsiz. Latent: crown-fire (ifiremod=4) off. notes/55.
                  area=3.14*(cdiam(nsiz,nspt)/2.)**2
                  totnum=totnum+tnum(nsp,n,nf)*area

                  canbotmin=amin1(canbotmin,canbot(nsiz,nspt))
                  canbotavg=canbotavg+canbot(nsiz,nspt)*area

                  totb=wdsize(nsp,n,nf)*pfbrbra(nsiz,nspt)
                  if(sdiam(nsiz,nspt).gt.76.2)then
                    totbr=totbr+wdsize(nsp,n,nf)*(1.-pfbrbra(nsiz,nspt))
                  else
                    if(cantop(nsiz,nspt).le.3.)fr100=.5
                    if(cantop(nsiz,nspt).gt.3.)fr100=.25
                    totbr=totbr+fr100*wdsize(nsp,n,nf)*
     -               (1.-pfbrbra(nsiz,nspt))
                  end if
                  totl=gbsize(nsp,n,nf)
                  if(nform(nspt).eq.2)then
                    totl=totl*2.
                    totb=totb*2
                  end if
                  totlf=totlf+totl
                  totbr=totbr+totb
c MBC2026 S49: was cantop(n,nspt) - 1st dim is the size class nsiz, not n. notes/55.
                totht=totht+cantop(nsiz,nspt)*tnum(nsp,n,nf)*area
                end if
              end do
            end if
          end if
        end do
c convert biomass from g/m2 subarea to g/m2 facet
        cvr=cvrfac(nfac,nsub,narea)+1.e-6
        totlf=totlf/cvr
        totbr=totbr/cvr

c average height of bottom and top of canopy, weighted by area
        canbotavg=canbotavg/(totnum+1.e-6)
        cantopavg=totht/(totnum+1.e-6)
c crown bulk density kg/m3
        avght=totht/(totnum+1.e-6)
c volume of 1m2 to the avg ht = avght*1
        crownbd=(totbr+totlf)/(avght+1.e-6)
        crownbdkg=crownbd/1000.

      else
        canbotavg=0
        crownbdkg=0
      end if



c fueltot - fuel mass (lb/ft2)
      fueltot_lb=fueltotfac(nsub,nfac)/4880.7

c fuel depth (ft
      fueldep_ft=fueldep(nsub,nfac)*3.281



c call surface fire model
      slopedeg=slope(narea)
c burn-window wind: use the prescribed-burn-day wind (burnwind, m/s) if set,
c else the mean-monthly wind(month). Then reduce the 10-m wind to midflame via
c the unsheltered wind-adjustment factor (Andrews 2018) -- Rothermel needs the
c midflame wind (~0.4 for open grass; clamped 0.1-1.0).
      wind10=wind(month)
      if(burnwind.gt.0.)wind10=burnwind
      waf=1.83/alog((20.+1.18*fueldep_ft)/(0.43*fueldep_ft+1.e-6))
      waf=amin1(amax1(waf,0.1),1.0)
      windspeed_m=wind10*waf
     
      narea1=narea
      nsub1=nsub
      nfac1=nfac
c burn-day dead fine-fuel moisture override: feed Rothermel the prescribed
c burn-day dryness (burnfmdead, fraction) if set, else the model's computed
c weekly dead-fuel moisture. Intensity-only -- the fire-carry/extinction gate
c (Fireresp.f, via firecarry from fuelmoistall) still uses the computed value,
c so burn coverage is unchanged.
      fmd_burn=fuelmoist_dead(nsub,nfac)
      if(burnfmdead.gt.0.)fmd_burn=burnfmdead
      call firebehavior(windspeed_m,temper,slopedeg,
     -  fueltot_lb,fmd_burn,fueldep_ft,sav(nsub,nfac),
     -  extinctm,spreadrate_m,scorchht_still,scorchht_wind,
     -   flameht1,flameht2,fli_kwm,flen_m)


c call crown fire model
      if(nfac.gt.1)then
c F2-c/Q2: ISI from 10-m wind + fine dead-fuel moisture (CFFDRS Initial Spread
c Index) instead of the hard-coded si=10. wind10 (m/s) set above; fm1 = fine
c dead-fuel moisture % (from fuelmoist common). EINP burn-day ~ ISI 8.
        fwisi=exp(0.05039*wind10*3.6)
        ffisi=91.9*exp(-0.1386*fm1)*(1.+fm1**5.31/4.93e7)
        si=0.208*ffisi*fwisi
        fueltot_kg=fueltotfac(nsub,nfac)/1000.
        canbotmid=(canbotmin+canbotavg)/2.
        call crownfire(woodymoist(nsub,nfac),canbotmid,fueltot_kg,
     -  spreadrate_m,si,crownbdkg,cantopavg,cfb,rsc,ros,icrown)
       end if

      if(narea.eq.nadiag(1))then
        write(66,*)
        write(66,*)'Time ',month,nyear,' Facet ',nfac,
     -'Fuel ',fueltotfac(nsub,nfac)
        write(66,*)'surface fire ',spreadrate_m,scorchht_wind,flameht2
        if(nfac.gt.1)then
          if(icrown.eq.1)then
            write(66,*)'crown fire',cfb,rsc,ros,crownbdkg,icrown
          else
            write(66,*)'no crown fire'
          end if
        end if   
      end if


      return

      end



      subroutine firebehavior(windspeed_m,airtemp,slopedeg,
     - fueltot,fuelmoist,fueldep,sav,extinctm,
     - spreadrate_m,scorchht_still,scorchht_wind, flameht1,flameht2,
     - fireline_intensity,flamelength_m)

c calculate fire behaviorbased on fuel conditions
c using Rothermel and other models

c Inputs
c fueltot - fuel mass (lb/ft2)
c fuelmoist - fuel moisture as a fraction
c fueldep - fuel depth in ft
c sav - surface to volume ratio of fuel (1/ft)
c extinctm- extinction moisture content (%)

c windspeed_ft - wind speed in ft/s
c airtemp - air temperature C
c slope - slope in degrees


c Outputs
c spreadrate_m - spreadrate in m/s
c schorcht_still, schochht_wind - schorch heights (m), still air and accounting for wind
c flameht1,flameht2 - estimates of flame height from 2 different models


c fixed parameters
      data heatcont/8000./,fuelmin/.05550/,fuelmineff/.01/
      data partdens/32./

c unit conversions of inputs

c climate inputs 

c windspeed ft/min
       windspeed_ft = windspeed_m*196.88


c calculate packing ratio
       bulkdens=fueltot/fueldep
       packratio=bulkdens/partdens
c this is needed due to numerical inaccuracies when fuel loads get very small (eg <1.e-2 lbs/ft2)
       packratio=amin1(packratio,0.15)

c call the core model
       call rothermel(fueltot,fueldep,sav,heatcont,
     -  packratio,fuelmoist,fuelmin,fuelmineff,windspeed_ft,
     -  slopedeg,extinctm,react_intensity,spreadrate)



c convert rate of spread to m/s
c H-9 candidate C (F10, R-718): the constant of the wind conversion above
c (1 ft/min = 1/196.85 m/s); was 192.6
       spreadrate_m= spreadrate/196.88

c convert reaction intensity to KJ/m2/s
       react_intensity_j=react_intensity*.189


c convert fuel to kg/m2
       fueltot_kg=fueltot*4.882

c fireline intensity kJ/m/s = kW/m - Byram eqn
       fireline_intensity=17500.*spreadrate_m*fueltot_kg
c convert to kcal/m/s
       fireline_intensity_cal=fireline_intensity/4.184
  

c flame length in m - Byram eqn
       flamelength_m=0.0775*fireline_intensity**.46

c scorch height (m) - Van Wagner 1973
c eqn with temperature only - still air eqn 9
       scorchht_still=11.61*fireline_intensity_cal**.66/(60.-airtemp)
c eqn with temperature and wind -  eqn 10
       z= (.107*fireline_intensity_cal+windspeed_m**3)**.5
       scorchht_wind=3.94*fireline_intensity_cal**1.167/
     -  (z* (60.-airtemp))


c Froud number - dimensionless
       f=windspeed_m**2/(9.8*flamelength_m)
c tangent flame angle - Putnam 1965 model (in Weise and Biging 1996 eqn 3)
       tana1=1.4*f**.5
c tangent flame angle - Weise and Bigeng 1996 eqn 9 
       tana2=2.67*f**.57
c flame tilt angles from verticle - radians
       fang1=atan(tana1)
       fang2=atan(tana2)
c degrees
       fang1d=fang1/.0175
       fang2d=fang2/.0175           
c flame height
       flameht1=flamelength_m*cos(fang1)
       flameht2=flamelength_m*cos(fang2)

c conversions
c convert to btu/ft/s
c      fireline_intensity_btu=fireline_intensity*.289
c flame length in ft
c      flamelength_ft=flamelength_m*3.281



        

       return
       end