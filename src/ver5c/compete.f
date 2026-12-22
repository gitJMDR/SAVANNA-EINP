      subroutine compete(itype,nsppx,nspmx,supply,biomass,demand)


c allocation of a soil resource among competing species based on root biomass
c inputs - biomass=fine root biomass, supply=total resource supply,
c          demand for resource by each species
c return new resource allocation in demand

c implicit in this is that a portion of the resource can diffuse from the root volume of
c one species to that of another during the time step of the model
c ie the next time step, the species compete for the remaining common pool of resource
c as opposed to each species having its own exclusive resource pool
c to some extent the time step of the model matters, ie the diffusion will be complete during the time step
c
c if two plant species are widely separated in space, this will be inaccurate
c thus it may be necessary to add facets for each dominant woody species, where the resources are separated

c ways to allocate - based on demand and based on biomass
c demand-  if 2 plants equal root mass, the one with bigger sink will get more
c           competitive advantage may compound
c biomass - premption of soil volume
c           severe competitive disadvantage to low biomass spp., and annuals
c demand*biomass - integrates effects of both


c uptake rate of water based - also affects N competition due to mass flow
c use min of prop based on uptake rate and prop based on demand

c itype 1-biomass, 2-demand, 3-product of biomass*demand, 4-min of biomass,demand, 5-average


       real biomass(nsppx),demand(nsppx)
       real prbiom(nsppx),prdem(nsppx),prdemb(nsppx)
       real upmax(nsppx)


      supply=amax1(0.,supply)

      ibio=0
      idem=0
      if(itype.eq.1.or.itype.ge.4)ibio=1
      if(itype.eq.2.or.itype.ge.4)idem=1

       
c biomass weighted 
      if(itype.eq.1)then
        totb=1.e-10
        do nsp=1,nspmx
          totb=totb+biomass(nsp)
        end do
        do nsp=1,nspmx
          prbiom(nsp)=biomass(nsp)/totb 
        end do
        do nsp=1,nspmx
         upmax(nsp)=prbiom(nsp)*supply
        end do
      end if


c demand weighted
      if(itype.eq.2)then
        totdem=1.e-10
        do nsp=1,nspmx
          totdem=totdem+demand(nsp)
        end do
        do nsp=1,nspmx
          prdem(nsp)=demand(nsp)/totdem
        end do
        do nsp=1,nspmx
          upmax(nsp)=prdem(nsp)*supply
        end do
      end if


c biomass*demand weighted
      if(itype.eq.3)then
        totdemb=1.e-10
        do nsp=1,nspmx
          prdemb(nsp)=demand(nsp)*biomass(nsp)
          totdemb=totdemb+prdemb(nsp)
        end do
        do nsp=1,nspmx
          prdemb(nsp)=prdemb(nsp)/totdemb
        end do
        do nsp=1,nspmx
          upmax(nsp)=prdemb(nsp)*supply
        end do
      end if


c min of prop biomass and prop demand
      if(itype.eq.4)then
        totdem=1.e-10
        do nsp=1,nspmx
          totdem=totdem+demand(nsp)
        end do
        do nsp=1,nspmx
          prdem(nsp)=demand(nsp)/totdem
        end do
        totb=1.e-10
        do nsp=1,nspmx
          totb=totb+biomass(nsp)
        end do
        do nsp=1,nspmx
          prbiom(nsp)=biomass(nsp)/totb 
        end do

        totdemb=1.e-10
        do nsp=1,nspmx
          prdemb(nsp)=amin1(prdem(nsp),prbiom(nsp))
          totdemb=totdemb+prdemb(nsp)
        end do
        do nsp=1,nspmx
          prdemb(nsp)=prdemb(nsp)/totdemb
        end do
        do nsp=1,nspmx
          upmax(nsp)=prdemb(nsp)*supply
        end do
      end if

c average of biomass and demand
      if(itype.eq.5)then
        totdem=1.e-10
        do nsp=1,nspmx
          totdem=totdem+demand(nsp)
        end do
        do nsp=1,nspmx
          prdem(nsp)=demand(nsp)/totdem
        end do
        totb=1.e-10
        do nsp=1,nspmx
          totb=totb+biomass(nsp)
        end do
        do nsp=1,nspmx
          prbiom(nsp)=biomass(nsp)/totb 
        end do

        totdemb=1.e-10
        do nsp=1,nspmx
          prdemb(nsp)=.5*prdem(nsp)+.5*prbiom(nsp)
          totdemb=totdemb+prdemb(nsp)
        end do
        do nsp=1,nspmx
          prdemb(nsp)=prdemb(nsp)/totdemb
        end do
        do nsp=1,nspmx
          upmax(nsp)=prdemb(nsp)*supply
        end do
      end if






c final use not to exceed original demand
       do nsp=1,nspmx
         demand(nsp)=amin1(upmax(nsp),demand(nsp))
       end do

       return

       end

