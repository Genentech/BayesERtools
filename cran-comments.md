## Submission notes

This release fixes the test failures reported on CRAN's r-devel-linux
(debian-clang, debian-gcc, fedora-clang) and r-release-windows checks. They
followed the StanHeaders 2.39.2 / rstan 2.39.1 releases: once rstanarm was
rebuilt against the new headers, the MCMC draws changed, and so did the exact
values that some tests compared against.

The expected values are updated to the new rstanarm builds. Because the exact
MCMC values depend on the StanHeaders version that rstanarm was compiled
against, and CRAN platforms currently differ there, those checks are now
skipped on CRAN with `skip_on_cran()`. They still run in our GitHub Actions
checks on Windows, macOS and Linux. The other tests are unchanged and run on
CRAN as before.

## Test environments

* local macOS install, R 4.6.1 (rstanarm built from source against
  StanHeaders 2.39.2)
* Windows, macOS, Ubuntu 22.04 on GitHub Actions (release)
* win-builder (devel and release)


## R CMD check results

0 errors | 0 warnings | 0 note


## Note

