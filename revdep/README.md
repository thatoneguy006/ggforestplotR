# Reverse dependency checks for ggforestplotR 1.0.0

Checked on November 29, 2026, using R 4.6.2 on Windows 11 x64.

The CRAN source package index listed one direct reverse dependency across
Depends, Imports, LinkingTo, Suggests, and Enhances. The package
`essential8` suggests `ggforestplotR` for its forest plots.

| CRAN downstream package | ggforestplotR 0.6.0 (CRAN) | ggforestplotR 1.0.0 (candidate) |
| --- | --- | --- |
| essential8 0.9.1 | OK | OK |

Both runs used the same downstream source tarball, R installation, and
supporting packages. Each run installed its version of ggforestplotR in a
separate library and ran `R CMD check --no-manual` on essential8. This
included examples, tests, and vignette rebuilding. All 1,070 downstream
expectations passed in each run, with zero skips.
