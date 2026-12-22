## Test environments

- GitHub Actions: Ubuntu, R-release
- GitHub Actions: Ubuntu, R-devel
- GitHub Actions: Windows, R-release
- GitHub Actions: Windows, R-oldrel-1
- Win-builder: Windows, R-devel (2026-12-21 r91136)

## R CMD check results

Win-builder: 0 errors, 0 warnings, 1 NOTE.

The NOTE concerns the initial submission of a new package and the possibly misspelled word "Restartable" in the DESCRIPTION title.

"Restartable" is intentional and describes the ability to resume interrupted bootstrap computations from persistent checkpoints.

All examples, package tests, and documentation checks passed on Win-builder.

## Submission

This is the initial submission of resampleflow to CRAN.

The package provides infrastructure for reproducible parallel bootstrap computation, persistent checkpointing, recovery of interrupted computations, and explicit failure reporting.
