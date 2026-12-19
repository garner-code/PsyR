# Design sources

Editable Inkscape sources for the PsyR artwork. This folder is excluded from
the package build (`.Rbuildignore`).

- `psyr-logo.svg`: hex logo. The package uses a 400 px wide PNG export at
  `man/figures/logo.png` (README, vignettes, pkgdown site, help page).
- `psyr-cheatsheet.svg`: cheat sheet. The PDF export ships at
  `inst/doc/psyr-cheatsheet.pdf` and is linked from the README and pkgdown navbar.

After editing a source, re-export it to those paths so the package picks it up.
