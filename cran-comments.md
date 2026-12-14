## Release preparation for metaUI 0.2.0.9053

This is a development build. Choose the release version, consolidate the
development entries in NEWS and repeat the checks on the release tarball
before submission.

## Local checks

On Ubuntu 24.04.4 LTS, x86_64, R 4.6.1, the 14 December 2026 check completed
with 0 errors, 0 warnings and 1 note. The source build includes both vignettes.
The local `R CMD check --as-cran` run includes the PDF manual, HTML validation
and the examples marked `\donttest`.

Chromium exercised the standalone app, including the light and dark designs,
mobile outlier controls, filters, workbook uploads and Reset. Downloaded R
scripts reproduced the displayed Summary in fresh sessions for selections
from both the original data and an uploaded workbook.

The default static export ran in Chromium with outside connections blocked.
Filtering, Reset, workbook and ZIP downloads worked. The R script in the ZIP
reproduced all five Summary rows. The exporter reported different local and
webR versions of writexl and rbibutils.

## Notes for submission

- The incoming check reports a new submission and the development version
  component. Two original source links in the documentation of the internal
  p-curve helper return HTTP 406 to automated requests. The links credit the
  P-curve supplement and the code for version 4.052. The package, examples
  and vignettes do not fetch them.
- Packages needed only by generated apps are listed in Suggests. The builder
  checks the required set for each app and gives an installation command for
  missing packages. Generated apps check again at startup.
- `inst/COPYRIGHTS` and `DESCRIPTION` document the bundled code, fonts and data.

## Remaining checks

Verify the release build on Windows, macOS and Linux, including the previous
R release. Check the two p-curve links again at submission.
