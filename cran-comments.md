## R CMD check results

0 errors | 0 warnings | 0 notes

This release fixes the test failures in the valgrindExtra additional issue
for 2.1.0, where `NA` came back as `NaN` under valgrind.

## Test environments

* local macOS 27.2.1, R 4.6.2, 2026-12-04, on this tarball:
  `R CMD check --as-cran`, and `devtools::check(manual = TRUE)`, which also
  runs the tests that skip on CRAN.
* local reproduction of the linux-arm64 additional check, 2026-12-04: Docker
  on Apple Silicon, `aarch64-unknown-linux-gnu`, R 4.6.1, OpenBLAS 0.3.33.
  `Status: OK` on this tarball.
* win-builder, R-devel on Windows (2026-11-17 r90926 ucrt), 2026-12-04, on
  this tarball: `Status: OK`.
* GitHub Actions: macOS/release, windows/release, ubuntu/devel,
  ubuntu/release, ubuntu/oldrel-1

## Downstream dependencies

None on CRAN.
