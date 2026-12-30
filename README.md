# SAVANNA for Elk Island National Park: model and run tools

**Work in progress.** This repository holds the working version of an ecosystem model that is being
prepared for a first public release (version 7). Results made with it are not final, have not been
reviewed outside the project, and are not a position of Parks Canada.

SAVANNA simulates plants, soil, water, fire and grazing animals across a landscape, week by week. The
model was developed by Michael B. Coughenour (Colorado State University). This version is set up for
the bison, elk, moose and deer of Elk Island National Park, Alberta, and is used to compare ways of
managing the herds.

| Folder | What it holds |
|---|---|
| `src/` | the Fortran source |
| `parm/` | the parameter files, weather and herd records a run reads |
| `gis/` | the maps those files name (Idrisi rasters, 100 m and 500 m) |
| `statesv/` | the start states, compressed |
| `R_pkg/` | the R package that stages, runs and reads the model |
| `tools/gh/`, `.github/` | the scripts that run the model on GitHub's machines |

## Weather and climate data: sources and credits

The files named here hold data of others. **They stay under the terms of their sources, not under the
`LICENSE` of this repository.** If you pass them on, name the sources. Every one of these files was
changed by us, as the table says. None of the sources has checked or endorsed this work.

| File | Where the values come from | What we changed |
|---|---|---|
| `parm/weather1901-2025.dat` (monthly rain and snow, lowest and highest temperature) | ClimateNA's monthly series 1901-2025 for one point | put into the model's layout. The precipitation of 2021, 2022, 2024 and 2025 (48 months; in 45 of them the value differs from ClimateNA's) was worked out by us from the daily readings of two gauges of Environment and Climate Change Canada (see below): the mean of the two by month, multiplied by about 0.875 (April to October) or 0.818 (November to March) and rounded to whole millimetres |
| `parm/weather1950-2020.dat` | ClimateNA's monthly series 1950-2020 for one point | put into the model's layout |
| `parm/weather1983-2020.dat` | records of weather stations. One description names three stations of Environment and Climate Change Canada, averaged, with gaps filled by estimates; the report of the model's developer names one, at Elk Island National Park. Its terms are not settled. No present run reads it | averaged and filled, by the first description |
| `parm/weather.prm` | long-term monthly means for Elk Island; for wind, of the park's station. The file does not name the source of the others | wind converted to m/s at 2 m |
| `tools/gh/setup/*weather*.dat`, in some `gh-run/...` branches | years taken out of `parm/weather1901-2025.dat`, so its two sources | years picked and given new dates |
| `tools/gh/setup/I21_climate.csv`, in the branch `gh-run/I21` | ClimateNA, for the climate models ACCESS-ESM1-5 and EC-Earth3, scenario SSP5-8.5, 2071-2100 | monthly changes worked out from its values: ratios for precipitation, differences for temperature |

A run can also draw its weather from the years of `parm/weather1901-2025.dat`; the same credits hold
for what it then writes.

**ClimateNA** (<https://climatena.ca>): data generated with ClimateNA, given out by its makers under
"CC-BY". Please cite:

- Wang, Hamann, Spittlehouse and Carroll (2016). PLOS ONE 11(6): e0156720.
  <https://doi.org/10.1371/journal.pone.0156720>
- for past years: Wang, Hamann and Sang (2025). International Journal of Climatology 45(3): e8726.
  <https://doi.org/10.1002/joc.8726>
- for future climate: Mahony, Wang, Hamann and Cannon (2022). International Journal of
  Climatology 42(11): 5871-5891. <https://doi.org/10.1002/joc.7566>

**The climate models.** Both sets of model output were made for phase 6 of the Coupled Model
Intercomparison Project (CMIP6) and are under CC BY 4.0
(<https://creativecommons.org/licenses/by/4.0/>):

- ACCESS-ESM1-5, scenario runs (Ziehn et al. 2019): <https://doi.org/10.22033/ESGF/CMIP6.2291>
- EC-Earth3, scenario runs (EC-Earth Consortium 2019): <https://doi.org/10.22033/ESGF/CMIP6.251>

We thank the World Climate Research Programme, which coordinated CMIP6, the two modelling groups, which
made their output and share it, and the Earth System Grid Federation, which stores it and gives access.

**The gauges.** Environment and Climate Change Canada, data set "Daily Climate Observations"
(<https://open.canada.ca/data/en/dataset/5f963c2d-d4ed-5a79-8a31-c9c582ca5098>). Contains information
licensed under the Open Government Licence – Canada
(<https://open.canada.ca/en/open-government-licence-canada>). The monthly values in our file were worked
out and scaled by us; they are not official figures.

## Branches

`dev` follows the working version. The branches named `gh-run/...` come and go: each is one batch of
model runs. A `main` branch will hold the release when there is one. Notes, analyses and field data are
kept elsewhere and are not part of this repository. Issues and pull requests are not monitored yet.
