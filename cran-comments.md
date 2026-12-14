## Test environment

- Ubuntu 26.04, R 4.5.2
- Local source build and `R CMD check --as-cran`, with remote checks disabled
- Windows, macOS, and R-devel checks are pending

## R CMD check results

- All 17,740 assertions passed, including the 965 local real-export archives.
- The full check reported zero errors and warnings. Its only note was that
  the system clock could not be verified online.
- An offline rerun of the package checks with the network clock check
  disabled reported zero errors, warnings, and notes.

## Release summary

WhatsR 1.1.0 adds localized Android and iPhone group export parsing,
directed mention and activity networks, the Shiny Chat Explorer, and
searchable HTML export. The Java requirement was removed.

The full real-export corpus is kept outside the package. The source
package bundles small test fixtures for the standard test suite.
