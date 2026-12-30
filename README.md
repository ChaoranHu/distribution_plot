# Distribution Explorer

An R Shiny app for exploring probability distributions.

Live app: <https://huchaoran.shinyapps.io/pdf_plot/>.

## Features

**Univariate tab**

* 14 continuous distributions: normal, Student t, Cauchy, logistic, Laplace, uniform,
  log-normal, exponential, gamma, inverse gamma, chi-squared, F, beta, Weibull.
* 6 discrete distributions: binomial, Poisson, geometric, negative binomial,
  hypergeometric, discrete uniform.
* Six views: density or mass function, CDF, density and CDF side by side, survival
  function, hazard function and quantile function.
* Compare up to 9 curves (8 pinned curves plus the current curve). Pinning the
  current curve preserves its active shading and sample overlay. Valid pinned
  curves remain visible if the current parameters are invalid.
* Set axis limits manually or freeze the displayed axes. Each view retains its
  own y limits. The quantile probability axis has separate settings from the
  sample value axis. In the paired view, Freeze captures both panels.
* Shade $P(a \le X \le b)$ and read its value, including a single integer for
  discrete distributions. Here $X$ is the random variable and $a$ and $b$ are
  the interval bounds. Wide discrete plots retain the mode and indicate
  reduced resolution when not every integer is drawn.
* Stable tail calculations for interval probabilities, survival and hazard.
* Overlay a random sample histogram in the density view. Automatic density
  limits include histogram heights.
* A summary table with the mean, standard deviation, median and shaded
  probability of every curve.
* LaTeX formulas for the pdf or pmf, mean and variance, including conditions
  for undefined or infinite moments and explanations of the notation.
* Export the current view as PNG. The paired density and CDF view exports both
  plots in one image.

**Bivariate 3-D tab**

* Bivariate normal, bivariate Student t, Dirichlet with 3 components, and a
  mixture of two bivariate normals.
* Rotatable 3-D density surface (Plotly) or contour map, with an optional random
  sample drawn on the contour map.
* Fixed or frozen axes, colour scale and grid resolution. The density display
  ceiling does not modify the underlying density values.
* Compare up to 6 surfaces (5 pinned surfaces plus the current surface), with a
  table of their means, standard deviations and correlations.
* Density, mean vector and covariance formulas, plus numerical moments and
  correlation when defined.

**Mobile support**

* Both plotting tabs have collapsible controls and larger touch targets for
  sliders and pin removal.
* Paired plots, summaries and formulas stack on narrow screens. The Controls
  button opens the sidebar on phones.

## Running locally

From the repository root, in R:

```r
install.packages(c("shiny", "bslib", "ggplot2", "plotly", "mvtnorm"))
shiny::runApp()
```

## Testing

Install the app dependencies above and the additional test packages, then run
the regression suite from the repository root:

```r
install.packages(c("testthat", "png"))
testthat::test_dir("tests/testthat", stop_on_failure = TRUE)
```

The suite covers default distribution parameters, tail probabilities, discrete
support, moments, density grids, pinned overlays, axis settings and single
and paired PNG export files. GitHub Actions runs these tests on pull requests
and pushes to main.

### Browser smoke test

Before release, check the running app in a desktop browser and on a phone.
A narrow Chromium viewport is useful, but does not replace a real iPhone
Safari check.

* Open and close Controls on both tabs; drag sliders and remove pins.
* Check that a pinned curve retains its shading and histogram when active,
  and that invalid current parameters do not hide valid pins.
* Freeze axes in the paired and quantile views, switch views, and change
  parameters. Confirm that each view retains its limits.
* Download PNGs from a single plot and the paired view. Open the files and
  verify that the expected panels and labels are present.
* On a narrow screen, verify that paired plots and formula cards stack,
  the summary table scrolls if needed, and MathJax formulas are readable.
* Rotate the bivariate surface, switch to the contour view, and check touch
  interactions on a real phone.

## Deployment

The GitHub Actions workflow in .github/workflows/deploy.yml manages production
deployment to the existing shinyapps.io app, account huchaoran, app name
pdf_plot.

* Pull requests run tests without deploying.
* Pushes to main run tests automatically. Changes outside Markdown
  documentation and the tests directory deploy automatically after all tests
  pass. Changes limited to those files run tests but skip deployment.
* A manual workflow run from main can also deploy after tests pass. A manual
  run from another branch cannot deploy production.
* Failed tests block deployment.

The repository must have the SHINYAPPS_TOKEN and SHINYAPPS_SECRET Actions
secrets configured. Do not commit credentials. The tests directory is excluded
from the deployment bundle via .rscignore.

Check the Actions run and the live app after an application release.
The deployed bundle can be older than the latest main commit when only
documentation or tests have changed.

## Layout

* app.R: user interface and server.
* R/distributions.R: univariate distribution registry.
* R/univariate_plot.R: ggplot2 plotting and PNG export.
* R/multivariate.R: bivariate distribution registry.
* www/styles.css: styling and mobile layout.
* tests/testthat/: regression tests.
* .github/workflows/deploy.yml: automated testing and deployment.

To add a distribution, add an entry to the relevant registry and extend the
regression tests. The controls, plots and formula panel use these registries.

## License

This app is licensed under the
[MIT + No Capture License (MITNC-1.1)](LICENSE).
