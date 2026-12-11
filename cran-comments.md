## Submission

This is the first CRAN submission of metapropul (version 1.0.0).

## Test environments

* Local: macOS 27.0.1 (aarch64), R 4.6.0 — `R CMD check --as-cran` with
  `_R_CHECK_CRAN_INCOMING_REMOTE_=TRUE` and the PDF manual.
* win-builder, R-devel: [REPLACE with the result from the win-builder e-mail
  before submitting, e.g. "0 errors | 0 warnings | 1 note (new submission)"].

## R CMD check results

0 errors | 0 warnings | 1 note

* "New submission" — expected for a first release.

The local check also reports "Skipping checking HTML validation: 'tidy'
doesn't look like recent enough HTML Tidy", a limitation of the macOS HTML
Tidy binary rather than of the package; the manual builds and passes the PDF
check. The installed size (6.8 MB, of which `doc` is 5.2 MB) comes from eight
HTML vignettes with self-contained figures at 72 dpi; they are the package's
primary documentation.

## Notes for the reviewers

* The package performs no network access in examples, tests or vignettes.
* Five table tests are skipped when the suggested package 'webshot2' is not
  installed; everything else runs on CRAN.
* Umbrella-review functions preserve the meta-analysis estimates reported by
  the included reviews and do not pool results across reviews.
* 'Egger' and 'Begg' in the Description are the surnames of the authors of
  the two funnel-plot asymmetry tests, not misspellings.
* Words flagged by the spell checker (CASP, JBI, NOS, RevMan, IQWiG, GLMMs,
  RCT) are instrument names, package names or standard abbreviations
  in evidence synthesis and are listed in inst/WORDLIST.
