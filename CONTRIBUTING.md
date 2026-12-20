# Contributing to koma

Thanks for your interest in contributing! This outlines how to propose a
change.

## Small fixes

Typos, broken links, and small documentation fixes can go straight to a pull
request.

## Bigger changes

For anything larger (new features, behavior changes, bug fixes that touch
estimation/forecasting logic), please open an
[issue](https://github.com/TimothyMerlin/koma/issues) first to discuss the
approach before investing time in a PR.

## Development setup

```r
# Fork the repo on GitHub, then clone your fork, then:
pak::pak(dependencies = TRUE)
devtools::load_all()
```

To work with the package versions in `renv.lock` instead, activate renv once:

```r
renv::activate()
renv::restore()
```

This creates a local `.Rprofile`, which git ignores.

## Making changes

- Document exported functions with roxygen2 (markdown syntax is enabled);
  run `devtools::document()` after editing `@param`/`@return`/etc. and commit
  the regenerated files in `man/` and `NAMESPACE`.
- Add or update tests in `tests/testthat/` for any behavior change. Tests use
  testthat 3e; wrap slow/full MCMC end-to-end tests with `skip_on_cran()`.
  Also use `skip_on_cran()` for tests that compare seeded draws with stored
  numbers: the draws depend on the BLAS/LAPACK implementation.
- Add a bullet to the top (unreleased) section of `NEWS.md` describing the
  change from a user's perspective. Flag any breaking change explicitly.

## Before opening a pull request

```r
devtools::test()
devtools::check()
```

`R CMD check` should report 0 errors and 0 warnings (the CI workflow
`R-CMD-check.yaml` runs the same check on push/PR).

## Commit messages

This repo follows [Conventional Commits](https://www.conventionalcommits.org/):

```
<type>(<scope>): <summary> [#<issue>]
```

- `type` is one of `feat`, `fix`, `perf`, `docs`, `test`, `refactor`, `chore`.
- `scope` is the affected area (e.g. `estimate`, `forecast`, `readme`).
- `[#<issue>]` is optional, for changes tied to a tracked issue.

Examples from the history: `fix(estimate): support identity equations in
any position [#137]`, `perf(matrix-construction): use crossprod()/solve(A,B)
in Gibbs-sampler [#21]`, `docs(readme): use pak::pak() for dev install`.

## Pull requests

Describe what changed and why, link any related issue, and make sure CI
(R CMD check, test coverage) passes. Squash or clean up the commit history
if it accumulated a lot of "wip" commits along the way.

## Use of generative AI

Claude Code (Anthropic) was used as a coding assistant for code, including the
sampler, as well as tests, documentation and code review. AI-assisted and
hand-written changes are mixed and not marked in the git history. The
statistical method follows Rathke and Sarferaz; the model class, the design of
the package and its interface are the authors' decisions. The authors reviewed
all AI-assisted changes, checked them with the test suite and `R CMD check`,
and take full responsibility for the package.

## Release process (maintainers)

1. `usethis::use_version()` to bump the version in `DESCRIPTION`.
2. Commit: `git commit -m "Incrementing version to x.x.x"`.
3. Tag the release and move the movable `latest` tag:
   ```bash
   git tag x.x.x
   git tag -f latest
   ```
4. Push commits and tags: `git push && git push origin --tags`.

### Checks before a CRAN submission

Push the release branch, then run the checks on these platforms and list them
in `cran-comments.md`:

```r
rhub::rhub_check(platforms = c("linux", "macos-arm64", "gcc16", "blis", "mkl"))
devtools::check_win_devel()
```

`gcc16` (OpenBLAS), `blis` and `mkl` cover the BLAS/LAPACK implementations of
CRAN's [additional checks](https://www.stats.ox.ac.uk/pub/bdr/Rblas/README.txt),
which CRAN runs only after a package is accepted.
