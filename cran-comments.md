## Submission

This is a new submission.

## Test environments

* Ubuntu (local), R 4.6.0
* TODO: win-builder, R-devel
* TODO: GitHub Actions (macOS, Windows and Ubuntu)

## R CMD check results

0 errors | 0 warnings | 1 note

* New submission

## Notes for reviewers

* `simulate()` masks `stats::simulate()` when the package is attached. The name
  is kept so that existing users' code still works, and the help page says how to
  use the stats version.
* `parse.parmtable()` is an ordinary function, not an S3 method.
* Functions only write files to paths given by the user. Examples and tests
  write to `tempfile()` and tidy up.
