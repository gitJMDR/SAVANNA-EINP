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
| `statesv/` | the start states (Git LFS) |
| `R_pkg/` | the R package that stages, runs and reads the model |
| `tools/gh/`, `.github/` | the scripts that run the model on GitHub's machines |

The branches named `gh-run/...` come and go: each is one batch of model runs. `dev` follows the working
version; `main` changes only when the project's lead decides. Notes, analyses and field data are kept
elsewhere and are not part of this repository. Issues and pull requests are not monitored yet.
