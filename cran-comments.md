## Test Environments

* Local macOS 27.2.1 install, R 4.6.2
* Local macOS 27.2.1 install, R 4.6.2, with `_R_CHECK_DEPENDS_ONLY_=true` (only Depends/Imports available)
* win-builder, R-devel (2026-12-15 r91103 ucrt)
* GitHub Actions:
  * macos-latest,   r: 'release'
  * windows-latest, r: 'release'
  * ubuntu-latest,  r: 'devel', http-user-agent: 'release'
  * ubuntu-latest,  r: 'release'
  * ubuntu-latest,  r: 'oldrel-1'

## R CMD check results

0 errors ✔ | 0 warnings ✔ | 0 notes ✔


## Submission

This is a patch version of a package already on CRAN.

It fixes the examples failing in the reverse-dependency checks of `ggtime` when suggested packages are not installed. Examples now run only if the suggested packages they need (`fable`, `fable.intermittent`) are available, and the vignette is evaluated only if `fable`, `ggplot2` and `scales` are available.

Changes NEWS.md:

* Examples and vignette are now only run when the required suggested packages (`fable`, `fable.intermittent`, `ggplot2`, `scales`) are installed. This fixes failures in CRAN reverse-dependency checks (#12).
