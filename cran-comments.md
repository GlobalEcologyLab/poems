## Test environments
* local macOS 27.0.1 install, Apple Silicon chip, R 4.6.2
* Windows, R-devel (via win-builder)
* macOS 26, Apple silicon chip, R 4.6.2 (via Github Actions)
* Ubuntu 26.04, R-devel (via Github Actions)
* Ubuntu 26.04, R 4.6.2 (via Github Actions)
* Ubuntu 26.04, R 4.5.3 (via Github Actions)

## R CMD check results

0 ERRORs, 0 WARNINGs, 0 NOTEs.

## Changes in this version

- Fixed a bug where if neither distance classes or maximum dispersal distance were set in `DispersalGenerator` it would start an infinite recursion between the getters for those values.
- Fixed a bug where `DispersalGenerator` would fail if there were no cells out-of-range of dispersal.
- Fixed a bug where attached attribute names that didn't point toward any real value, or that were set to `NA` when they needed to have a real value, would pass through silently without any messages or errors. This issue now brings up useful reminders and error messages. There is an option to set whether these should be messages, warnings, or errors (`poems.unused_attributes`).
- The vignette PDFs were years out of date; vignettes are all refreshed now.
- There was an issue with parallelism on Windows where a cluster would get spun up even if the number of cores was set to 1. This has now been fixed so that everything runs sequentially on Windows if `parallel_cores == 1`. 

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