# Fonts shipped with the app

The figure uses these fonts on screen and in every exported file, so the
text looks the same on any computer.

| Font | Files | Looks like |
| --- | --- | --- |
| Liberation Sans | `LiberationSans-Regular.ttf`, `LiberationSans-Bold.ttf`, `LiberationSans-Italic.ttf` | Arial (same letter widths) |
| Liberation Serif | `LiberationSerif-Regular.ttf`, `LiberationSerif-Bold.ttf`, `LiberationSerif-Italic.ttf` | Times New Roman (same letter widths) |

**Source:** Liberation Fonts 2.00.1, copied from the R package fontLiberation
0.1.0 (CRAN). Project: <https://github.com/liberationfonts/liberation-fonts>.

**License:** SIL Open Font License 1.1, see `LICENSE`; authors in `AUTHORS`.
The fonts may be shipped with software; figures made with them can be used
freely.

The fonts are registered when the package loads (`R/utils_fonts.R`).
`fonts.css` lets the browser load the same files for the figure on screen
(`font_dependency()`).
