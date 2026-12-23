## Test environments
* local macOS 27.0.1 install, Apple Silicon chip, R 4.6.2
* Windows, R-devel (via win-builder)
* Ubuntu 26.04, R-devel (via Github Actions)
* Ubuntu 26.04, R 4.6.2 (via Github Actions)
* Ubuntu 26.04, R 4.5.3 (via Github Actions)

## R CMD check results

0 ERRORs, 0 WARNINGs, 0 NOTEs.

## Changes in this version

This version contains major improvements to how errors are thrown in `poems`. Error messages are much more informative about which function, timestep, and replicate failed, with more information as to why. These messages are thrown live in the console, and are also written to log files when run in `SimulationManager`.

## Other notes

Several examples are given the `@examplesIf` tag from `roxygen2` because they run
for too long. They have all been tested locally and run without error.

## revdepcheck results

I checked 2 reverse dependencies, comparing R CMD check results across CRAN and dev versions of this package.

── CHECK ─────────────────────────────────────────────────── 2 packages ──
✔ epizootic 2.1.0                        ── E: 0     | W: 0     | N: 0    
✔ paleopop 2.1.7                         ── E: 0     | W: 0     | N: 0    
OK: 2
BROKEN: 0