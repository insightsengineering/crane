## R CMD check results

0 errors | 0 warnings | 1 note

* This is a maintainer change: Davide Garolini <davide.garolini@roche.com> takes over from
  Joe Zhu <joe.zhu@roche.com>, who will confirm by email.

## Reverse dependencies

We checked the 2 reverse dependencies (cardinalfda, autoslider.core), comparing R CMD check
results with the CRAN version of crane (0.3.2) and with this version.

* We saw 0 new problems.
* We failed to check 0 packages.

## Additional comments

* This version fixes the issues on the CRAN check page of 0.3.2: 'scales' listed twice in
  Imports (the r-devel NOTE), and the error in the `tbl_roche_subgroups()` example when the
  `\donttest{}` examples run.
* Thank you for your time!
