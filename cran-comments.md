## Submission

This is a new submission.

GeoEpiRUC provides functions and a 'Shiny' application for spatial
epidemiology and disease mapping (rates, standardised incidence ratios,
spatial autocorrelation, Kulldorff scan statistic, empirical Bayes and BYM2
smoothing). The documentation and the application are in French
(`Language: fr`); the DESCRIPTION is in English.

## Test environments

* Local Windows 11, R 4.5.3
* Ubuntu (R 4.4), local check
* win-builder (R-devel)
* R-universe builds: Windows, macOS and Linux, R 4.5 to R-devel

## R CMD check results

0 errors | 0 warnings | 1 note

* New submission.

## Notes for the CRAN team

* 'INLA' is in Suggests and is not on CRAN; it is declared in
  `Additional_repositories`. Every use of 'INLA' is conditional on
  `requireNamespace("INLA", quietly = TRUE)` (see `ge_inla_disponible()`),
  and tests and examples that need it are skipped when it is absent.
* `ge_gadm()` downloads administrative boundaries from the internet. Its
  example runs only in interactive sessions and writes to `tempdir()`.
  By default the cache uses `tools::R_user_dir("GeoEpiRUC", "cache")`.
* `lancer_geoepi()` starts a 'Shiny' application; its example runs only in
  interactive sessions.
