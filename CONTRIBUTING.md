# Contributing to plyxp

Thank you for your interest in improving *plyxp*. Contributions of all
kinds are welcome, including bug reports, documentation fixes, and new
features.

## Reporting issues and asking questions

Please use the [GitHub issue
tracker](https://github.com/jtlandis/plyxp/issues) for bug reports and
feature requests. For usage questions, please open a
[discussion](https://github.com/jtlandis/plyxp/discussions/landing).
When reporting a bug, include:

- a minimal reproducible example (the
  [reprex](https://reprex.tidyverse.org/) package is helpful), ideally
  using a small `SummarizedExperiment`;
- the output of
  [`sessionInfo()`](https://rdrr.io/r/utils/sessionInfo.html);
- what you expected to happen and what happened instead.

Usage questions may also be asked on the [Bioconductor support
site](https://support.bioconductor.org/) using the `plyxp` tag.

## Development setup

*plyxp* follows Bioconductor’s release model. New work targets the
`devel` branch, which corresponds to Bioconductor devel.

\
`# install development dependencies`\
[`install.packages`](https://rdrr.io/r/utils/install.packages.html)`(`[`c`](https://rdrr.io/r/base/c.html)`(``"devtools"``, ``"BiocManager"``)``)`\
`BiocManager``::`[`install`](https://bioconductor.github.io/BiocManager/reference/install.html)`(``version ``=`` ``"devel"``)`\
\
`# from the root of your clone`\
`devtools``::`[`install_dev_deps`](https://devtools.r-lib.org/reference/install_deps.html)`(``)`\
`devtools``::`[`load_all`](https://devtools.r-lib.org/reference/load_all.html)`(``)`

## Running tests and checks

Tests use [testthat](https://testthat.r-lib.org/) and live in
`tests/testthat/`.

\
`devtools``::`[`test`](https://devtools.r-lib.org/reference/test.html)`(``)``      ``# run the test suite`\
`devtools``::`[`document`](https://devtools.r-lib.org/reference/document.html)`(``)``  ``# regenerate documentation after editing roxygen comments`\
`devtools``::`[`check`](https://devtools.r-lib.org/reference/check.html)`(``)``     ``# full R CMD check`\
`BiocCheck``::`[`BiocCheck`](https://rdrr.io/pkg/BiocCheck/man/BiocCheck.html)`(``"."``)``  ``# Bioconductor-specific checks`

Continuous integration (`.github/workflows/check-bioc.yml`) runs these
checks on every push and pull request.

## Submitting changes

1.  Fork the repository and create a feature branch from `devel`.
2.  Make your change, adding tests for new behavior or fixed bugs.
3.  Document user-facing changes with roxygen and add an entry to
    `NEWS`.
4.  Bump the patch version in `DESCRIPTION` (e.g., `1.7.4` to `1.7.5`),
    as required by Bioconductor for changes to be propagated.
5.  Ensure
    [`devtools::test()`](https://devtools.r-lib.org/reference/test.html)
    and
    [`devtools::check()`](https://devtools.r-lib.org/reference/check.html)
    pass.
6.  Open a pull request against `devel` describing the motivation for
    the change and linking any related issues.

For larger changes, please open an issue first to discuss the design.

## Code of conduct

Please be respectful and constructive. This project follows the
[Bioconductor Code of
Conduct](https://bioconductor.org/about/code-of-conduct/).
