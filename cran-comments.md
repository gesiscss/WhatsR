## WhatsR 1.1.1

Since the previous CRAN release (1.0.6), WhatsR has added localized
Android and iPhone export formats, group chats, mention networks,
a Shiny chat explorer and searchable HTML transcripts. The package now
requires R 4.3.0 or later and no longer requires Java.

`parse_chat()` now interprets timestamps in `Europe/Berlin` by default.
Users can specify the phone's time zone at export or set `tz = "UTC"`
to reproduce the previous interpretation. This release also fixes a
12-hour shift in some Android exports.

## R CMD check results

Both runs used the same source archive on Ubuntu 26.04.1 LTS (x86_64)
with R 4.5.2. The examples and PDF manual passed in both runs.

- Standard `R CMD check --as-cran` with network access reported 0 errors,
  0 warnings and 1 note. HTML validation was skipped because the system
  lacked HTML Tidy. The suite passed 4,002 assertions and skipped the
  three tests that require external export archives.
- An extended run with remote incoming checks disabled passed 17,795
  assertions with no skips, errors or warnings. In addition to the HTML
  Tidy note, the offline run could not verify the system clock. The
  online check verified it successfully.

The extended suite uses 965 local exports (328 Android, 155 iPhone and
482 group chats). These archives are excluded from the source package.
The standard suite includes smaller test fixtures.

Windows, macOS and R-devel checks are pending.
