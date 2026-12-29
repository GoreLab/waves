## Test environments
* local Apple Silicon (M1), macOS 26.7.3 Tahoe, R 4.6.0
* GitHub Actions CI:
  - ubuntu-24.04 (release, devel)
  - windows-latest (release)
  - macOS-latest (release)
* R-hub
  - linux (R-devel)
  - macos (R-devel)
  - windows (R-devel)

## R CMD check results
0 errors | 0 warnings | 0 notes

## Comments
This is a maintenance release that fixes bugs in performance statistics,
cross-validation schemes, and prediction, and corrects related documentation:

* `RMSEcv` and `R2cv` were calculated on the training data for PLS models
* `cv.scheme` was ignored in performance statistics when `test.data` was also
  supplied; this combination is now an error
* Cross-validation schemes could add a duplicate training row, sample genotypes
  incorrectly, or ignore `seed`
* Deprecated function names ignored most user-supplied arguments
* `predict_spectra()` returned incorrect PLS predictions if spectral columns
  were in a different order than in the training data

Some results will change because they were previously calculated incorrectly.
All changes are described in NEWS.md.

## Downstream dependencies
There are currently no downstream dependencies for this package.
