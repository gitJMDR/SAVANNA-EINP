      subroutine zstate
      include 'arraysiz.inc'
      include 'state.inc'
      include 'statew.inc'
      include 'species.inc'

c zero array of species 
        nspec=0.
c zero biomass and population state arrays
        gbiom=0.
        dedb=0.
        dedn=0.
        root=0.
        wood=0.
        cagw=0.
        tnum=0.
c MBC2026 C-25 notes/254, C-15 notes/220: mode 5 reads plants before the
c cold initialisation, to learn the saved run's covers (Mainprog.f:272-320).
c No init routine sets flowerseed or flowerseedn, so without these lines the
c rebuilt plants started with the saved run's flower-and-seed pools.
        flowerseed=0.
        flowerseedn=0.

        return
        end
        
