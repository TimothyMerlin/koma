## Submission

This is an update from koma 0.4.0. Version 0.4.1 was uploaded in October
2026 but never reached the CRAN queue; its changes are part of this release.

It fixes bugs that silently gave wrong results, e.g. an exogenous variable
that appears in an equation only lagged was also estimated with its
contemporaneous value, and adds new features. See NEWS.md for details.

## Test environments

* local: macOS Tahoe 26.7.1 (aarch64-apple-darwin23), R 4.6.1
* R-hub (R Consortium runners):
  * linux: Ubuntu 26.04, R-devel (2026-12-17 r91109)
  * macos-arm64: R-devel
* win-builder: R-devel (2026-12-17 r91109 ucrt)

## R CMD check results

0 errors | 0 warnings | 0 notes

* If flagged, "Rathke" and "Sarferaz" in the DESCRIPTION are proper names
  (surnames of the authors of the referenced forthcoming paper) and are
  spelled correctly.

## Reverse dependencies

koma has no reverse dependencies on CRAN.
