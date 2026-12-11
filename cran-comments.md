## Submission

This is the first CRAN submission of metapropul (version 1.0.0).

## Test environments

* Local: macOS 27.0.1 (aarch64), R 4.6.0: `R CMD check --as-cran`.
* win-builder: R-devel (2026-12-10 r91053 ucrt).

## R CMD check results

0 errors | 0 warnings | 1 note

* "New submission": expected for a first release.
* "Possibly misspelled words in DESCRIPTION" (win-builder): Begg, Doi,
  Duval, Egger, Furuya, Hartung, Kanamori, Mazumdar, Tweedie and Rücker
  ("cker") are surnames of the authors cited, "et al." belongs to those
  citations, and LFK is the name of the Doi plot's asymmetry index.

The local check additionally reports "Skipping checking HTML validation:
'tidy' doesn't look like recent enough HTML Tidy". This comes from the HTML
Tidy binary shipped with macOS on the test machine, not from the package;
HTML validation of the manual is run on CRAN's own check systems.

The installed size is about 6.9 MB, of which 5.2 MB is `doc`: eight HTML
vignettes with rendered figures, which are the package's main documentation.

## Notes for the reviewers

* The package performs no network access in examples, tests or vignettes.
* Five table tests are skipped when the suggested package 'webshot2' is not
  installed; everything else runs on CRAN. The interactive Shiny
  interface tests use `skip_on_cran()`.
* Umbrella-review functions preserve the meta-analysis estimates reported by
  the included reviews and do not pool results across reviews.
* Words flagged by the spell checker (CASP, JBI, NOS, RevMan, IQWiG, GLMMs,
  RCT) are instrument names, package names or standard abbreviations
  in evidence synthesis and are listed in inst/WORDLIST.
