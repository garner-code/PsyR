# Contributing to PsyR

PsyR lives at <https://github.com/psyr-project/PsyR>. Its website
(<https://psyr-project.github.io/PsyR/>) is rebuilt automatically from
`main`. This guide covers how to make a change and how to cut a CRAN
release. `AGENTS.md` has the coding style and testing conventions.

## One-time setup

``` r

install.packages(c("devtools", "usethis", "pkgdown", "pak"))
```

``` sh
git clone https://github.com/psyr-project/PsyR.git
```

Open `PsyR.Rproj` in RStudio (or start R in the repo folder).

## Making a change

1.  Start from an up-to-date `main` and create a branch:
    `git switch main`, `git pull`, `git switch -c my-change`.

2.  Edit code in `R/`. Document functions with roxygen comments, never
    by editing `man/` or `NAMESPACE` directly.

3.  While working:

    ``` r

    devtools::load_all()   # load the package
    devtools::document()   # regenerate man/ and NAMESPACE
    devtools::test()       # run the tests
    ```

4.  Add or update tests in `tests/testthat/` for any change in
    behaviour.

5.  Add a bullet to the top section of `NEWS.md` describing the change.

6.  If you edited `README.Rmd`, re-knit it with
    `devtools::build_readme()`.

7.  Run the full check and aim for 0 errors, 0 warnings, 0 notes:

    ``` r

    devtools::check()
    ```

8.  Push the branch and open a pull request against `main`. GitHub
    Actions runs R CMD check on Windows, macOS and Linux; merge only
    when it is green.

## Versions

- Released versions use three numbers, e.g. `0.1.0`.
- After a release, `main` carries a development version (`0.1.0.9000`),
  set with `usethis::use_dev_version()`. `NEWS.md` then starts with a
  `# PsyR (development version)` heading.
- Bump the patch number for bug fixes (`0.1.1`), the minor number for
  new features (`0.2.0`) and the major number for breaking changes
  (`1.0.0`).

## Releasing to CRAN

1.  Run `usethis::use_release_issue()`. It opens a GitHub issue with the
    full, current release checklist; work through it in order.
2.  In short, that checklist covers:
    - `usethis::use_version()` to set the release version, and tidy
      `NEWS.md`.
    - `devtools::check(remote = TRUE, manual = TRUE)`.
    - `devtools::check_win_devel()` (results arrive by email to the
      maintainer).
    - `rhub::rhub_check()` for other platforms.
    - `urlchecker::url_check()` and `spelling::spell_check_package()`.
    - Update `cran-comments.md` with the results.
    - `devtools::submit_cran()`, then confirm via the email CRAN sends
      the maintainer.
3.  After CRAN accepts: `usethis::use_github_release()` to tag the
    release, then `usethis::use_dev_version()` and push.

The maintainer (the `cre` in `DESCRIPTION`) receives all CRAN email and
must keep that address working. To change maintainer, the current
maintainer must confirm the change to CRAN by email when the next
version is submitted.

## Reporting bugs

Open an issue at <https://github.com/psyr-project/PsyR/issues> with a
minimal reproducible example.
