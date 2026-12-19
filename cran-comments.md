## Test environments

* local: replace with your OS and R version
* GitHub Actions: ubuntu-latest (R release, R devel, R oldrel-1),
  windows-latest (R release), macOS-latest (R release)
* win-builder: R-devel and R-release (run `devtools::check_win_devel()`)

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

## Notes

The package has no hard dependencies beyond base R and utils. It performs no
network access, writes no files, and uses no compiled code.
