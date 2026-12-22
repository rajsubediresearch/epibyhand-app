# epibyhand in the browser

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25343746.svg)](https://doi.org/10.5281/zenodo.25343746)

A web app for the [epibyhand](https://cran.r-project.org/package=epibyhand) R
package. Enter your numbers, choose a measure, and see the complete worked
derivation: every intermediate quantity, the formula, and the formula with
your numbers substituted in, typeset.

**Open the app:** https://rajsubediresearch.github.io/epibyhand-app/

Nothing to install. The app runs R entirely in your browser through
[webR](https://docs.r-wasm.org/webr/latest/) and
[shinylive](https://posit-dev.github.io/r-shinylive/); your numbers never leave
your computer. The first load takes a little while as R downloads; after that
it is quick.

## What it covers

| Tab | Measures |
|---|---|
| 2 × 2 table | Risk ratio, risk difference, odds ratio, attributable fractions |
| Stratified | Mantel-Haenszel odds ratio and risk ratio, Breslow-Day homogeneity test |
| Screening | Positive and negative predictive values, at any prevalence |
| Rates | Incidence rates (exact Poisson interval), rate ratio, rate difference |
| Stratified rates | Mantel-Haenszel rate ratio |
| Standardization | Direct standardization, comparative mortality figure, SMR |
| YPLL | Years of potential life lost, and the YPLL rate |

For every result you can:

* choose how much working to show (full working, formulas only, or the answer),
  as typeset mathematics or as R console output;
* **check a hand calculation**: type the number you got, and the app tells you
  whether it matches, or which step it does match, so you can see where you
  stopped or slipped;
* see the **R code** that gives the same result, to run in R yourself;
* download the worked solution as **LaTeX** (compiles on its own) or
  **Markdown**.

## For instructors

The app needs no accounts and no installation: students need only a
current browser on a computer, tablet or phone (see [Browsers](#browsers)). The
downloadable LaTeX is a convenient way to produce answer keys. The R code shown under each result is the bridge from the
app to the package itself, and the
[epibyhand tutorial](https://github.com/rajsubediresearch/epibyhand-tutorial)
covers every function in depth.

## Browsers

Use a current version of **Chrome, Edge, Firefox or Safari.** The app also works
on iPhone, iPad and Android. On narrow screens the tabs are in the ☰ menu at
the top.

## If the page stays blank or shows a 404

* **Close the browser completely and open the app again.** This clears an
  occasional "404 File not found" message in Safari, seen on an iPad.
* **Give the first visit up to a minute.** R itself is downloading into the
  browser; later visits are much faster.
* **Use a normal browser window.** The app relies on a service worker, which
  private or incognito windows (in Firefox especially), Brave's shields, some
  privacy extensions, and the browsers built into other apps can block.
* **After an update, reload with Cmd + Shift + R** (Ctrl + Shift + R on
  Windows) so the browser does not keep an older version. In Safari, quit and
  reopen the browser instead: a forced reload there can itself show a 404.

If it is still blank, open the browser's console (in Chrome: View → Developer
→ JavaScript Console) and include the red error lines in an
[issue](https://github.com/rajsubediresearch/epibyhand-app/issues).

## Running it locally

```r
install.packages(c("shiny", "bslib", "epibyhand"))
shiny::runApp("app")
```

## How it is published

On every push to `main`, a GitHub Action exports the app with
`shinylive::export()` and publishes the result to GitHub Pages. The app uses
the current CRAN release of epibyhand, as built for WebAssembly by
[R-universe](https://cran.r-universe.dev/epibyhand), so it always matches a
released version of the package. The version in use is shown at the bottom of
the sidebar.

## Citing

To cite the calculations, cite the epibyhand package: `citation("epibyhand")`
in R, or DOI [10.5281/zenodo.21808842](https://doi.org/10.5281/zenodo.21808842).
To cite the app itself: DOI
[10.5281/zenodo.25343746](https://doi.org/10.5281/zenodo.25343746) (all
versions; the v1.0.0 release is
[10.5281/zenodo.25343747](https://doi.org/10.5281/zenodo.25343747)), or
GitHub's "Cite this repository" button.

## License

MIT © Raj Subedi
